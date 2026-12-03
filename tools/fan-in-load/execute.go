package main

import (
	"context"
	"errors"
	"flag"
	"fmt"
	"io"
	"net/http"
	"os"
	"path/filepath"
	"strings"
	"sync"
	"time"
)

func executeCommand(flags *flag.FlagSet) func(context.Context) error {
	readyTimeout := flags.Duration("ready-timeout", 2*time.Minute, "time to wait for all workers to synchronize")
	drainTimeout := flags.Duration("drain-timeout", time.Minute, "time to wait for expected deliveries")
	timeout := flags.Duration("timeout", 30*time.Minute, "time limit for the entire workload")
	workerMetrics := flags.String("worker-metrics", "", "JSON list of fan-in worker metrics targets")
	return func(ctx context.Context) error {
		directory := os.Getenv("RUN_DIR")
		if directory == "" || *readyTimeout <= 0 || *drainTimeout <= 0 || *timeout <= 0 {
			return errors.New("execute requires RUN_DIR and positive timeouts")
		}
		var targets []metricsTarget
		if *workerMetrics != "" {
			if err := readJSON(*workerMetrics, &targets); err != nil {
				return err
			}
			seen := make(map[string]bool)
			for _, target := range targets {
				if !strings.HasPrefix(target.Name, "fan-in-worker-") || filepath.Base(target.Name) != target.Name || seen[target.Name] {
					return fmt.Errorf("invalid or duplicate metrics target name %q", target.Name)
				}
				if _, err := newAPI(target.URL); err != nil {
					return fmt.Errorf("metrics target %s: %w", target.Name, err)
				}
				seen[target.Name] = true
			}
		}
		ctx, cancel := context.WithTimeout(ctx, *timeout)
		defer cancel()
		return executeRun(ctx, directory, *readyTimeout, *drainTimeout, targets)
	}
}

type workloadPhase struct {
	producer roleManifest
	workers  []roleManifest
}

type metricsTarget struct {
	Name string `json:"name"`
	URL  string `json:"url"`
}

func executeRun(ctx context.Context, directory string, readyTimeout, drainTimeout time.Duration, workerTargets []metricsTarget) error {
	var report roleManifest
	if err := readJSON(filepath.Join(directory, "report.manifest.json"), &report); err != nil {
		return err
	}
	if report.Role != "report" || report.Topology == nil || report.Report == nil ||
		len(report.Report.Producers) < 1 || len(report.Report.Producers) > 2 || report.Output != "report.json" {
		return errors.New("invalid workload report manifest")
	}
	m := *report.Topology
	if err := m.validate(); err != nil {
		return err
	}
	phases := make([]workloadPhase, len(report.Report.Producers))
	for i, input := range report.Report.Producers {
		phase, workerPrefix := "online", "online"
		if i == 1 {
			phase, workerPrefix = "offline", "catch-up"
		}
		p := &phases[i]
		if err := readJSON(filepath.Join(directory, phase+"-producer.json"), &p.producer); err != nil {
			return err
		}
		job := p.producer
		if input.File != phase+".jsonl" || job.Role != "producer" || job.Output != input.File ||
			job.Producer == nil || job.Topology == nil || job.Topology.RunID != m.RunID ||
			job.Producer.Offline != (i == 1) {
			return fmt.Errorf("invalid %s producer manifest", phase)
		}
		for shard := range m.Shards {
			prefix := fmt.Sprintf("%s-worker-%d.json", workerPrefix, shard)
			var worker roleManifest
			if err := readJSON(filepath.Join(directory, prefix), &worker); err != nil {
				return err
			}
			if worker.Role != "worker" || worker.Worker == nil || worker.Worker.RunID != m.RunID ||
				worker.Worker.Shard != shard || worker.Output != fmt.Sprintf("%s-%d.jsonl", workerPrefix, shard) {
				return fmt.Errorf("invalid worker manifest %s", prefix)
			}
			p.workers = append(p.workers, worker)
		}
	}

	cannons := []string{phases[0].producer.Producer.Cannon}
	seenCannons := map[string]bool{cannons[0]: true}
	for _, phase := range phases {
		for _, worker := range phase.workers {
			origin := worker.Worker.Cannon
			if !seenCannons[origin] {
				cannons = append(cannons, origin)
				seenCannons[origin] = true
			}
		}
	}
	targets := make([]metricsTarget, 0, len(cannons)+len(workerTargets))
	for i, origin := range cannons {
		name := "cannon"
		if i > 0 {
			name = fmt.Sprintf("cannon-%d", i)
		}
		targets = append(targets, metricsTarget{Name: name, URL: origin})
	}
	targets = append(targets, workerTargets...)
	var runErr, metricsErr error
	for i, phase := range phases {
		before := func() {}
		if i == 0 {
			before = func() {
				metricsErr = captureMetrics(ctx, directory, "before", targets)
			}
		}
		if err := executePhase(ctx, directory, m, phase, readyTimeout, drainTimeout, before); err != nil {
			runErr = err
			break
		}
	}

	// Preserve diagnostics even when the workload timed out or failed.
	afterErr := captureMetrics(context.WithoutCancel(ctx), directory, "after", targets)
	reportErr := runReportTask(context.WithoutCancel(ctx), m, *report.Report, directory, filepath.Join(directory, report.Output))
	return errors.Join(runErr, metricsErr, afterErr, reportErr)
}

func executePhase(ctx context.Context, directory string, m manifest, phase workloadPhase, readyTimeout, drainTimeout time.Duration, before func()) (result error) {
	t := &deliveryTracker{accepted: make(map[string]int), seen: make(map[string]map[int]bool)}
	job := phase.producer
	task := *job.Producer
	task.Options.Offline = task.Offline
	publish := func() error {
		return runProducer(ctx, m, task.Options, task.Gundeck, task.Cannon, filepath.Join(directory, job.Output), t.record)
	}

	// Publish the offline phase before opening the catch-up sockets.
	if task.Offline {
		result = publish()
	}
	workerCtx, cancel := context.WithCancel(ctx)
	ready := make(chan struct{}, len(phase.workers))
	done := make(chan error, len(phase.workers))
	for _, job := range phase.workers {
		go func() {
			done <- runWorker(workerCtx, *job.Worker, 0, filepath.Join(directory, job.Output), func() {
				ready <- struct{}{}
			}, t.record)
		}()
	}
	remaining := len(phase.workers)
	defer func() {
		cancel()
		for range remaining {
			result = errors.Join(result, <-done)
		}
	}()
	deadline := time.NewTimer(readyTimeout)
	defer deadline.Stop()
	for range phase.workers {
		select {
		case <-ready:
		case err := <-done:
			remaining--
			return errors.Join(result, errors.New("worker exited before the run was ready"), err)
		case <-deadline.C:
			return errors.Join(result, errors.New("timed out waiting for worker synchronization"))
		case <-ctx.Done():
			return errors.Join(result, ctx.Err())
		}
	}
	before()
	if !task.Offline {
		result = publish()
	}

	drain, stop := context.WithTimeout(ctx, drainTimeout)
	defer stop()
	tick := time.NewTicker(250 * time.Millisecond)
	defer tick.Stop()
	for {
		missing := t.missing(m)
		if missing == 0 {
			fmt.Fprintln(os.Stderr, "expected deliveries received and ACK frames sent")
			return result
		}
		select {
		case <-tick.C:
		case err := <-done:
			remaining--
			return errors.Join(result, errors.New("worker exited during delivery drain"), err)
		case <-drain.Done():
			return errors.Join(result, fmt.Errorf("delivery drain ended with %d pending deliveries: %w", missing, drain.Err()))
		}
	}
}

type deliveryTracker struct {
	mu       sync.Mutex
	accepted map[string]int
	seen     map[string]map[int]bool
}

func (t *deliveryTracker) record(r record) {
	t.mu.Lock()
	defer t.mu.Unlock()
	switch r.Type {
	case "publish", "wake_error":
		t.accepted[r.Event] = r.Stream
	case "delivery":
		if !r.AckFailed {
			if t.seen[r.Event] == nil {
				t.seen[r.Event] = make(map[int]bool)
			}
			t.seen[r.Event][r.Device] = true
		}
	}
}

func (t *deliveryTracker) missing(m manifest) int {
	t.mu.Lock()
	defer t.mu.Unlock()
	missing := 0
	for event, stream := range t.accepted {
		for _, device := range m.Streams[stream].Devices {
			if !t.seen[event][device] {
				missing++
			}
		}
	}
	return missing
}

func captureMetrics(ctx context.Context, directory, stage string, targets []metricsTarget) error {
	ctx, cancel := context.WithTimeout(ctx, 15*time.Second)
	defer cancel()
	results := make(chan error, len(targets))
	for _, target := range targets {
		go func() {
			path := filepath.Join(directory, target.Name+"."+stage+".prom")
			results <- saveMetrics(ctx, target.URL, path)
		}()
	}
	var result error
	for range targets {
		result = errors.Join(result, <-results)
	}
	return result
}

func saveMetrics(ctx context.Context, origin, path string) error {
	api, err := newAPI(origin)
	if err != nil {
		return err
	}
	req, err := http.NewRequestWithContext(ctx, "GET", api.base+"/i/metrics", nil)
	if err != nil {
		return err
	}
	response, err := api.client.Do(req)
	if err != nil {
		return fmt.Errorf("capture %s: %w", path, err)
	}
	defer response.Body.Close()
	if response.StatusCode != http.StatusOK {
		return fmt.Errorf("capture %s: metrics endpoint returned HTTP %d", path, response.StatusCode)
	}
	file, err := newOutput(path)
	if err != nil {
		return err
	}
	_, err = io.Copy(file, response.Body)
	return errors.Join(err, file.Close())
}
