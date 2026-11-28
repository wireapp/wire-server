package main

import (
	"context"
	"encoding/json"
	"errors"
	"os"
	"path/filepath"
	"reflect"
	"strings"
	"testing"
	"time"
)

func TestRunManifests(t *testing.T) {
	directory := t.TempDir()
	m := manifest{
		RunID: "fixture", Shards: 2,
		Devices: []device{{"user-0", "0"}, {"user-1", "1"}},
		Streams: []stream{{Kind: "team", ID: "team", Devices: []int{0, 1}}},
	}
	settings := execution{
		Cannon:       "http://cannon:8080",
		WorkerCannon: []string{"http://localhost:18085", "http://localhost:28085"},
		AckMultiple:  true,
		Online:       publishOptions{Events: 1}, Offline: &publishOptions{Events: 1},
	}
	if err := writeRunManifests(directory, settings, m); err != nil {
		t.Fatal(err)
	}

	var worker roleManifest
	if err := readJSON(filepath.Join(directory, "catch-up-worker-1.json"), &worker); err != nil {
		t.Fatal(err)
	}
	if worker.Worker == nil || worker.Topology != nil || len(worker.Worker.Devices) != 1 ||
		worker.Worker.Devices[0] != (indexedDevice{1, m.Devices[1]}) ||
		worker.Worker.Cannon != settings.WorkerCannon[1] || !worker.Worker.AckMultiple || worker.Output != "catch-up-1.jsonl" {
		t.Fatalf("unexpected worker manifest: %+v", worker)
	}
	var producer roleManifest
	if err := readJSON(filepath.Join(directory, "offline-producer.json"), &producer); err != nil {
		t.Fatal(err)
	}
	if producer.Producer == nil || !producer.Producer.Offline || producer.Producer.Cannon != "" ||
		producer.Topology == nil || producer.Topology.RunID != m.RunID {
		t.Fatalf("unexpected offline producer manifest: %+v", producer)
	}

	reportPath := filepath.Join(directory, "report.manifest.json")
	ctx := context.Background()
	if err := run(ctx, []string{"run", reportPath}); err == nil ||
		!strings.Contains(err.Error(), "offline.jsonl") || !strings.Contains(err.Error(), "catch-up-1.jsonl") {
		t.Fatalf("expected missing phase and shard journals: %v", err)
	}

	now := time.Now()
	writeRecord := func(path string, row record) {
		t.Helper()
		encoded, err := json.Marshal(row)
		if err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(filepath.Join(directory, path), append(encoded, '\n'), 0600); err != nil {
			t.Fatal(err)
		}
	}
	writeRecord("online.jsonl", record{Type: "publish", RunID: m.RunID, Event: "online", At: now})
	writeRecord("offline.jsonl", record{Type: "publish", RunID: m.RunID, Event: "offline", At: now, Offline: true})
	for i, path := range []string{"online-0.jsonl", "online-1.jsonl"} {
		writeRecord(path, record{Type: "delivery", RunID: m.RunID, Device: i, Shard: i, Event: "online", At: now})
	}
	for i, path := range []string{"catch-up-0.jsonl", "catch-up-1.jsonl"} {
		writeRecord(path, record{Type: "delivery", RunID: m.RunID, Device: i, Shard: i, Event: "offline", At: now})
	}
	if err := run(ctx, []string{"run", reportPath}); err != nil {
		t.Fatal(err)
	}
	var report runReport
	if err := readJSON(filepath.Join(directory, "report.json"), &report); err != nil {
		t.Fatal(err)
	}
	if report.Expected != 4 || report.Missing != 0 || report.OfflineRecovered != 2 {
		t.Fatalf("unexpected report: %+v", report)
	}

	t.Setenv("RUN_DIR", directory)
	files, err := filepath.Glob(filepath.Join(directory, "*.json"))
	if err != nil {
		t.Fatal(err)
	}
	jobs := make(map[string]roleManifest)
	for _, path := range files {
		if filepath.Base(path) == "report.json" {
			continue
		}
		var job roleManifest
		if err := readJSON(path, &job); err != nil {
			t.Fatal(err)
		}
		jobs[path] = job
	}
	unrelated := filepath.Join(directory, "cannon.before.prom")
	if err := os.WriteFile(unrelated, []byte("snapshot"), 0600); err != nil {
		t.Fatal(err)
	}
	if err := run(ctx, []string{"clean"}); err != nil {
		t.Fatal(err)
	}
	for _, name := range []string{
		"report.json", "online.jsonl", "offline.jsonl",
		"online-0.jsonl", "online-1.jsonl", "catch-up-0.jsonl", "catch-up-1.jsonl",
	} {
		if _, err := os.Stat(filepath.Join(directory, name)); !errors.Is(err, os.ErrNotExist) {
			t.Fatalf("expected %s to be removed, stat returned %v", name, err)
		}
	}
	if contents, err := os.ReadFile(unrelated); err != nil || string(contents) != "snapshot" {
		t.Fatalf("unrelated file was changed: %v", err)
	}
	var refreshedReport roleManifest
	if err := readJSON(reportPath, &refreshedReport); err != nil {
		t.Fatal(err)
	}
	id := refreshedReport.Topology.RunID
	if id == "" || id == m.RunID {
		t.Fatalf("expected a fresh run ID, got %q", id)
	}
	for path, want := range jobs {
		if want.Topology != nil {
			want.Topology.RunID = id
		}
		if want.Worker != nil {
			want.Worker.RunID = id
		}
		var got roleManifest
		if err := readJSON(path, &got); err != nil {
			t.Fatal(err)
		}
		if !reflect.DeepEqual(got, want) {
			t.Fatalf("clean changed settings or fixture IDs in %s", path)
		}
	}
	if err := run(ctx, []string{"clean"}); err != nil {
		t.Fatalf("clean cannot be repeated after outputs are removed: %v", err)
	}
}
