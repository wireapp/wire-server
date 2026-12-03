package main

import (
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"strconv"
	"strings"

	"github.com/google/uuid"
)

func cleanRun(directory string) error {
	if directory == "" {
		return errors.New("set RUN_DIR to an existing run directory")
	}
	const reportFile = "report.manifest.json"
	reportPath := filepath.Join(directory, reportFile)
	var report roleManifest
	if err := readJSON(reportPath, &report); err != nil {
		return err
	}
	if report.Role != "report" || report.Output != "report.json" ||
		report.Topology == nil || report.Report == nil ||
		len(report.Report.Producers) == 0 || len(report.Report.Consumers) == 0 {
		return fmt.Errorf("%s: invalid run report manifest", reportPath)
	}
	if err := report.Topology.validate(); err != nil {
		return fmt.Errorf("%s: %w", reportPath, err)
	}

	jobs := make(map[string]roleManifest)
	outputs := map[string]bool{report.Output: true}
	loadJob := func(name, role, output string, validate func(roleManifest) bool) error {
		path := filepath.Join(directory, name)
		var job roleManifest
		if err := readJSON(path, &job); err != nil {
			return err
		}
		if job.Role != role || job.Output != output || outputs[output] || !validate(job) {
			return fmt.Errorf("%s: does not match the run report manifest", path)
		}
		jobs[path] = job
		outputs[output] = true
		return nil
	}
	for _, producer := range report.Report.Producers {
		phase, _ := strings.CutSuffix(producer.File, ".jsonl")
		if producer.File != "online.jsonl" && producer.File != "offline.jsonl" {
			return fmt.Errorf("invalid producer journal %q", producer.File)
		}
		if err := loadJob(phase+"-producer.json", "producer", producer.File, func(job roleManifest) bool {
			return job.Topology != nil && job.Producer != nil && job.Producer.Offline == (phase == "offline")
		}); err != nil {
			return err
		}
	}
	for _, output := range report.Report.Consumers {
		phase, shard, err := parseWorkerJournal(output, report.Topology.Shards)
		if err != nil {
			return err
		}
		name := fmt.Sprintf("%s-worker-%d.json", phase, shard)
		if err := loadJob(name, "worker", output, func(job roleManifest) bool {
			return job.Worker != nil && job.Worker.Shard == shard && job.Worker.Shards == report.Topology.Shards
		}); err != nil {
			return err
		}
	}
	for output := range outputs {
		path := filepath.Join(directory, output)
		info, err := os.Lstat(path)
		if errors.Is(err, os.ErrNotExist) {
			continue
		}
		if err != nil {
			return err
		}
		if !info.Mode().IsRegular() {
			return fmt.Errorf("expected a regular output file: %s", path)
		}
	}

	runID, err := uuid.NewRandom()
	if err != nil {
		return err
	}
	jobs[reportPath] = report
	for path, job := range jobs {
		if job.Topology != nil {
			job.Topology.RunID = runID.String()
		}
		if job.Worker != nil {
			job.Worker.RunID = runID.String()
		}
		if err := replaceManifest(path, job); err != nil {
			return err
		}
	}
	for output := range outputs {
		if err := os.Remove(filepath.Join(directory, output)); err != nil && !errors.Is(err, os.ErrNotExist) {
			return err
		}
	}
	fmt.Fprintf(os.Stderr, "cleared run outputs in %s, new run ID %s\n", directory, runID)
	return nil
}

func parseWorkerJournal(name string, shards int) (string, int, error) {
	stem, ok := strings.CutSuffix(name, ".jsonl")
	separator := strings.LastIndexByte(stem, '-')
	if ok && separator >= 0 {
		phase := stem[:separator]
		shard, err := strconv.Atoi(stem[separator+1:])
		if err == nil && shard >= 0 && shard < shards && (phase == "online" || phase == "catch-up") &&
			name == fmt.Sprintf("%s-%d.jsonl", phase, shard) {
			return phase, shard, nil
		}
	}
	return "", 0, fmt.Errorf("invalid worker journal %q", name)
}

func replaceManifest(path string, job roleManifest) error {
	file, err := os.CreateTemp(filepath.Dir(path), ".manifest-*")
	if err != nil {
		return err
	}
	defer os.Remove(file.Name())
	if err := encodeJSON(file, job); err != nil {
		return err
	}
	return os.Rename(file.Name(), path)
}
