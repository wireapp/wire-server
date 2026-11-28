package main

import (
	"context"
	"encoding/json"
	"errors"
	"fmt"
	"os"
	"path/filepath"
)

type execution struct {
	LegacyDirectory string          `json:"directory,omitempty"`
	Brig            string          `json:"brig"`
	Gundeck         string          `json:"gundeck"`
	Cannon          string          `json:"cannon"`
	WorkerCannon    []string        `json:"worker_cannon,omitempty"`
	ConnectParallel int             `json:"connect_parallel,omitempty"`
	AckMultiple     bool            `json:"ack_multiple,omitempty"`
	AckDelayMS      int64           `json:"ack_delay_ms,omitempty"`
	Online          publishOptions  `json:"online"`
	Offline         *publishOptions `json:"offline,omitempty"`
}

type roleManifest struct {
	Role     string        `json:"role"`
	Output   string        `json:"output"`
	Topology *manifest     `json:"topology,omitempty"`
	Worker   *workerTask   `json:"worker,omitempty"`
	Producer *producerTask `json:"producer,omitempty"`
	Report   *reportTask   `json:"report,omitempty"`
}

type producerTask struct {
	Gundeck string         `json:"gundeck"`
	Cannon  string         `json:"cannon,omitempty"`
	Offline bool           `json:"offline,omitempty"`
	Options publishOptions `json:"options"`
}

type phaseJournal struct {
	File        string `json:"file"`
	Events      int    `json:"events"`
	IdleSeconds int    `json:"idle_seconds,omitempty"`
}

type reportTask struct {
	Producers []phaseJournal `json:"producers"`
	Consumers []string       `json:"consumers"`
}

func prepareRun(ctx context.Context, config scenario) error {
	run := *config.Run
	directory := os.Getenv("RUN_DIR")
	if directory == "" {
		directory = run.LegacyDirectory
	}
	if directory == "" {
		return errors.New("set RUN_DIR to a new run directory")
	}
	if len(run.WorkerCannon) != 0 && len(run.WorkerCannon) != config.Shards {
		return errors.New("provide one worker_cannon address per shard")
	}
	if run.ConnectParallel == 0 {
		run.ConnectParallel = 32
	}
	if run.ConnectParallel < 1 || run.ConnectParallel > 2048 {
		return errors.New("invalid connect_parallel")
	}
	if err := validateAckDelay(run.AckDelayMS, run.AckMultiple); err != nil {
		return err
	}
	if run.Offline != nil {
		run.Offline.Offline = true
	}
	for _, options := range []*publishOptions{&run.Online, run.Offline} {
		if options == nil {
			continue
		}
		if options.Lanes == 0 {
			options.Lanes = 4
		}
		if err := options.validate(); err != nil {
			return err
		}
	}
	for _, address := range append([]string{run.Cannon}, run.WorkerCannon...) {
		if _, err := newAPI(address); err != nil {
			return fmt.Errorf("cannon: %w", err)
		}
	}
	brig, err := newAPI(run.Brig)
	if err != nil {
		return fmt.Errorf("brig: %w", err)
	}
	gundeck, err := newAPI(run.Gundeck)
	if err != nil {
		return fmt.Errorf("gundeck: %w", err)
	}

	if err := os.MkdirAll(filepath.Dir(directory), 0700); err != nil {
		return err
	}
	if err := os.Mkdir(directory, 0700); err != nil {
		return err
	}
	m, err := setup(ctx, config, brig, gundeck)
	if err != nil {
		_ = os.Remove(directory)
		return err
	}
	if err := writeRunManifests(directory, run, m); err != nil {
		return err
	}
	fmt.Fprintf(os.Stderr, "wrote run manifests to %s\n", directory)
	return nil
}

func writeRunManifests(directory string, run execution, m manifest) error {
	report := reportTask{}
	writeProducer := func(phase string, options publishOptions, offline bool) error {
		journal := phase + ".jsonl"
		report.Producers = append(report.Producers, phaseJournal{File: journal, Events: options.Events, IdleSeconds: options.IdleSeconds})
		task := producerTask{Gundeck: run.Gundeck, Offline: offline, Options: options}
		if !offline {
			task.Cannon = run.Cannon
		}
		return writeJSON(filepath.Join(directory, phase+"-producer.json"), roleManifest{
			Role: "producer", Output: journal, Topology: &m, Producer: &task,
		})
	}
	writeWorkers := func(phase string) error {
		for shard := range m.Shards {
			cannon := run.Cannon
			if len(run.WorkerCannon) != 0 {
				cannon = run.WorkerCannon[shard]
			}
			task := m.worker(shard, cannon, run.ConnectParallel)
			task.AckMultiple = run.AckMultiple
			task.AckDelayMS = run.AckDelayMS
			journal := fmt.Sprintf("%s-%d.jsonl", phase, shard)
			report.Consumers = append(report.Consumers, journal)
			path := filepath.Join(directory, fmt.Sprintf("%s-worker-%d.json", phase, shard))
			if err := writeJSON(path, roleManifest{Role: "worker", Output: journal, Worker: &task}); err != nil {
				return err
			}
		}
		return nil
	}
	if err := writeProducer("online", run.Online, false); err != nil {
		return err
	}
	if err := writeWorkers("online"); err != nil {
		return err
	}
	if run.Offline != nil {
		if err := writeProducer("offline", *run.Offline, true); err != nil {
			return err
		}
		if err := writeWorkers("catch-up"); err != nil {
			return err
		}
	}
	return writeJSON(filepath.Join(directory, "report.manifest.json"), roleManifest{
		Role: "report", Output: "report.json", Topology: &m, Report: &report,
	})
}

func writeJSON(path string, value any) error {
	file, err := newOutput(path)
	if err != nil {
		return err
	}
	return encodeJSON(file, value)
}

func encodeJSON(file *os.File, value any) error {
	encoder := json.NewEncoder(file)
	encoder.SetIndent("", "  ")
	return errors.Join(encoder.Encode(value), file.Close())
}

func runRole(ctx context.Context, path string) error {
	var job roleManifest
	if err := readJSON(path, &job); err != nil {
		return err
	}
	directory := filepath.Dir(path)
	output, err := runFile(directory, job.Output)
	if err != nil {
		return err
	}
	if job.Topology != nil {
		if err := job.Topology.validate(); err != nil {
			return err
		}
	}
	switch job.Role {
	case "worker":
		if job.Worker != nil {
			return runWorker(ctx, *job.Worker, 0, output, nil, nil)
		}
	case "producer":
		if job.Topology != nil && job.Producer != nil {
			task := job.Producer
			task.Options.Offline = task.Offline
			return runProducer(ctx, *job.Topology, task.Options, task.Gundeck, task.Cannon, output, nil)
		}
	case "report":
		if job.Topology != nil && job.Report != nil {
			return runReportTask(ctx, *job.Topology, *job.Report, directory, output)
		}
	}
	return fmt.Errorf("invalid %q role manifest", job.Role)
}

func runFile(directory, name string) (string, error) {
	if name == "" || name == "." || name == ".." || filepath.Base(name) != name {
		return "", fmt.Errorf("expected a filename within the run directory, got %q", name)
	}
	return filepath.Join(directory, name), nil
}

func runReportTask(ctx context.Context, m manifest, task reportTask, directory, output string) error {
	if len(task.Producers) == 0 || len(task.Consumers) == 0 {
		return errors.New("report manifest requires producer and worker logs")
	}
	var journalErrors error
	resolve := func(name string) string {
		path, err := runFile(directory, name)
		if err == nil {
			_, err = os.Stat(path)
		}
		journalErrors = errors.Join(journalErrors, err)
		return path
	}
	var producers, consumers []string
	for _, phase := range task.Producers {
		producers = append(producers, resolve(phase.File))
	}
	for _, file := range task.Consumers {
		consumers = append(consumers, resolve(file))
	}
	if journalErrors != nil {
		return journalErrors
	}
	result, err := buildReport(ctx, m, producers, consumers)
	if err != nil {
		return err
	}
	for i, phase := range task.Producers {
		if result.Phases[i].Attempts != phase.Events {
			err = errors.Join(err, fmt.Errorf("%s: expected %d attempts, journal has %d", phase.File, phase.Events, result.Phases[i].Attempts))
		}
		if result.Phases[i].IdleSeconds != phase.IdleSeconds {
			err = errors.Join(err, fmt.Errorf("%s: expected %d idle seconds, journal has %d", phase.File, phase.IdleSeconds, result.Phases[i].IdleSeconds))
		}
	}
	if writeErr := writeJSON(output, result); writeErr != nil {
		return errors.Join(err, writeErr)
	}
	fmt.Fprintf(os.Stderr, "saved report to %s\n", output)
	return errors.Join(err, result.validate())
}
