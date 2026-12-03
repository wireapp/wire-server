package main

import (
	"context"
	"encoding/json"
	"net/http"
	"net/http/httptest"
	"os"
	"path/filepath"
	"sync"
	"testing"
	"time"

	"github.com/coder/websocket"
)

func TestExecuteWaitsForDeliveryAndSavesResults(t *testing.T) {
	for _, name := range []string{"success", "timeout", "idle"} {
		dropDelivery := name == "timeout"
		idle := name == "idle"
		t.Run(name, func(t *testing.T) {
			ctx, cancel := context.WithTimeout(context.Background(), 10*time.Second)
			defer cancel()

			ready := make(chan struct{})
			var readyOnce sync.Once
			pending := make(chan push, 1)
			server := httptest.NewServer(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
				switch r.URL.Path {
				case "/i/metrics":
					_, _ = w.Write([]byte("wire_cannon_fan_in_test 1\n"))
				case "/i/fan-in/push":
					if idle {
						t.Error("idle phase published an event")
					}
					select {
					case <-ready:
						w.WriteHeader(http.StatusNoContent)
					default:
						t.Error("published before the worker synchronized")
						w.WriteHeader(http.StatusServiceUnavailable)
					}
				case "/i/fan-in":
					var wake struct{ Push push }
					if err := json.NewDecoder(r.Body).Decode(&wake); err != nil {
						t.Error(err)
						w.WriteHeader(http.StatusBadRequest)
						return
					}
					if !dropDelivery {
						pending <- wake.Push
					}
					w.WriteHeader(http.StatusNoContent)
				case "/v20/events":
					conn, err := websocket.Accept(w, r, nil)
					if err != nil {
						t.Error(err)
						return
					}
					defer conn.CloseNow()
					readyOnce.Do(func() { close(ready) })
					if err := conn.Write(ctx, websocket.MessageBinary, []byte(`{"type":"synchronization"}`)); err != nil {
						t.Error(err)
						return
					}
					if dropDelivery || idle {
						_, _, _ = conn.Read(ctx)
						return
					}
					select {
					case p := <-pending:
						data, err := json.Marshal(map[string]any{
							"type": "event",
							"data": map[string]any{
								"event":        map[string]any{"id": p.NotificationID, "payload": []any{p.Payload}},
								"delivery_tag": 1,
							},
						})
						if err != nil {
							t.Error(err)
							return
						}
						if err := conn.Write(ctx, websocket.MessageBinary, data); err != nil {
							t.Error(err)
							return
						}
						if _, ack, err := conn.Read(ctx); err != nil || string(ack) != `{"type":"ack","delivery_tag":1}` {
							t.Errorf("missing acknowledgement: %s (%v)", ack, err)
							return
						}
						_, _, _ = conn.Read(ctx)
					case <-ctx.Done():
						t.Error(ctx.Err())
					}
				default:
					w.WriteHeader(http.StatusNotFound)
				}
			}))
			defer server.Close()

			dir := t.TempDir()
			m := manifest{
				RunID: "execute-test", Shards: 1,
				Devices: []device{{"test-user", "1"}},
				Streams: []stream{{Kind: "team", ID: "test-team", Devices: []int{0}}},
			}
			run := execution{
				Cannon: server.URL, Gundeck: server.URL, ConnectParallel: 1,
				Online: publishOptions{Events: 1, Rate: 100, Lanes: 1},
			}
			wantDeliveries := 1
			metrics := map[string]string{
				"cannon.before.prom": "wire_cannon_fan_in_test 1\n",
				"cannon.after.prom":  "wire_cannon_fan_in_test 1\n",
			}
			if idle {
				second := httptest.NewServer(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
					if r.URL.Path == "/i/metrics" {
						_, _ = w.Write([]byte("wire_cannon_fan_in_test 2\n"))
						return
					}
					server.Config.Handler.ServeHTTP(w, r)
				}))
				defer second.Close()
				m.Shards = 2
				m.Devices = append(m.Devices, device{"second-user", "2"})
				run.WorkerCannon = []string{server.URL, second.URL}
				run.Online = publishOptions{IdleSeconds: 1}
				wantDeliveries = 0
				metrics["cannon-1.before.prom"] = "wire_cannon_fan_in_test 2\n"
				metrics["cannon-1.after.prom"] = "wire_cannon_fan_in_test 2\n"
			}
			if err := writeRunManifests(dir, run, m); err != nil {
				t.Fatal(err)
			}
			workerMetrics := []metricsTarget{{Name: "fan-in-worker-test", URL: server.URL}}
			metrics["fan-in-worker-test.before.prom"] = "wire_cannon_fan_in_test 1\n"
			metrics["fan-in-worker-test.after.prom"] = "wire_cannon_fan_in_test 1\n"
			err := executeRun(ctx, dir, 2*time.Second, 2*time.Second, workerMetrics)
			if (err != nil) != dropDelivery {
				t.Fatalf("unexpected execute result: %v", err)
			}
			var report runReport
			if err := readJSON(filepath.Join(dir, "report.json"), &report); err != nil {
				t.Fatal(err)
			}
			if report.Expected != wantDeliveries || (report.IdleSeconds == 1) != idle || (report.Missing == 1) != dropDelivery || report.Duplicate != 0 {
				t.Fatalf("unexpected report: %+v", report)
			}
			for name, want := range metrics {
				data, err := os.ReadFile(filepath.Join(dir, name))
				if err != nil || string(data) != want {
					t.Fatalf("missing %s: %q %v", name, data, err)
				}
			}
		})
	}
}
