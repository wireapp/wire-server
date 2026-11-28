package main

import (
	"context"
	"encoding/json"
	"fmt"
	"net/http"
	"net/http/httptest"
	"os"
	"path/filepath"
	"slices"
	"testing"
	"time"

	"github.com/coder/websocket"
)

func TestOnlineAndOfflineDelivery(t *testing.T) {
	ctx, cancel := context.WithTimeout(context.Background(), 10*time.Second)
	defer cancel()
	m := manifest{
		RunID: "fixture", Shards: 2,
		Devices: []device{{"user-0", "0"}, {"user-1", "1"}},
		Streams: []stream{{Kind: "team", ID: "team", Devices: []int{0, 1}}},
	}
	inboxes := []chan push{make(chan push, 2), make(chan push, 2)}
	acks := make(chan string, 4)
	server := httptest.NewServer(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		switch r.URL.Path {
		case "/i/fan-in/push":
			var events []push
			if err := json.NewDecoder(r.Body).Decode(&events); err != nil || len(events) != 1 || events[0].Targets[0].Tag != "FanInTargetTeam" {
				t.Error("invalid publish request")
				w.WriteHeader(400)
				return
			}
			w.WriteHeader(204)
		case "/i/fan-in":
			var message struct {
				Recipients []device `json:"recipients"`
				Push       push     `json:"push"`
			}
			if err := json.NewDecoder(r.Body).Decode(&message); err != nil || len(message.Recipients) != 2 {
				t.Error("invalid Cannon wake-up")
				w.WriteHeader(400)
				return
			}
			for _, inbox := range inboxes {
				inbox <- message.Push
			}
			w.WriteHeader(204)
		case "/v20/events":
			client := r.URL.Query().Get("client")
			if client != "0" && client != "1" || r.Header.Get("Z-User") != "user-"+client {
				t.Error("invalid device identity")
				w.WriteHeader(401)
				return
			}
			conn, err := websocket.Accept(w, r, nil)
			if err != nil {
				t.Error(err)
				return
			}
			defer conn.CloseNow()
			inbox := inboxes[int(client[0]-'0')]
			deliver := func(event push) error {
				message, err := json.Marshal(map[string]any{"type": "event", "data": map[string]any{
					"event":        map[string]any{"id": event.NotificationID, "payload": []any{event.Payload}},
					"delivery_tag": 17,
				}})
				if err != nil {
					return err
				}
				if err := conn.Write(ctx, websocket.MessageBinary, message); err != nil {
					return err
				}
				kind, ack, err := conn.Read(ctx)
				if err != nil {
					return err
				}
				if kind != websocket.MessageBinary || string(ack) != `{"type":"ack","delivery_tag":17,"multiple":false}` {
					return fmt.Errorf("incorrect acknowledgement: %s", ack)
				}
				acks <- event.NotificationID
				return nil
			}
			select {
			case event := <-inbox:
				if err := deliver(event); err != nil {
					t.Error(err)
					return
				}
			default:
			}
			if err := conn.Write(ctx, websocket.MessageBinary, []byte(`{"type":"synchronization"}`)); err != nil {
				t.Error(err)
				return
			}
			select {
			case event := <-inbox:
				if err := deliver(event); err != nil {
					t.Error(err)
					return
				}
			case <-ctx.Done():
			}
			_, _, _ = conn.Read(ctx)
		default:
			w.WriteHeader(404)
		}
	}))
	defer server.Close()
	api, err := newAPI(server.URL)
	if err != nil {
		t.Fatal(err)
	}

	var consumerPaths []string
	start := func(phase string) (context.CancelFunc, <-chan error) {
		sessionCtx, stop := context.WithCancel(ctx)
		ready := make(chan struct{}, 2)
		done := make(chan error, 2)
		for i := range m.Devices {
			path := filepath.Join(t.TempDir(), phase)
			file, err := newOutput(path)
			if err != nil {
				t.Fatal(err)
			}
			consumerPaths = append(consumerPaths, path)
			go func() {
				log := newJournal(file)
				err := consumeDevice(sessionCtx, workerTask{RunID: m.RunID, Shard: i}, indexedDevice{i, m.Devices[i]}, api, make(chan struct{}, 1), ready, log)
				if flush := log.flush(); err == nil {
					err = flush
				}
				file.Close()
				done <- err
			}()
		}
		for range m.Devices {
			select {
			case <-ready:
			case err := <-done:
				t.Fatalf("consumer exited before synchronization: %v", err)
			case <-ctx.Done():
				t.Fatal(ctx.Err())
			}
		}
		return stop, done
	}
	waitAcks := func(id string) {
		for range m.Devices {
			select {
			case ack := <-acks:
				if ack != id {
					t.Fatalf("acknowledged %s, expected %s", ack, id)
				}
			case <-ctx.Done():
				t.Fatal(ctx.Err())
			}
		}
	}
	stopWorkers := func(stop context.CancelFunc, done <-chan error) {
		stop()
		for range m.Devices {
			if err := <-done; err != nil {
				t.Fatal(err)
			}
		}
	}
	stop, done := start("online")
	online := publish(ctx, m, 0, false, "", api, api)
	if online.Type != "publish" {
		t.Fatal(online.Error)
	}
	waitAcks(online.Event)
	stopWorkers(stop, done)

	offline := publish(ctx, m, 0, true, "", api, api)
	if offline.Type != "publish" {
		t.Fatal(offline.Error)
	}
	for _, inbox := range inboxes {
		inbox <- push{NotificationID: offline.Event, Payload: map[string]string{"run_id": m.RunID}}
	}
	stop, done = start("catch-up")
	waitAcks(offline.Event)
	stopWorkers(stop, done)

	path := filepath.Join(t.TempDir(), "producer.jsonl")
	file, err := newOutput(path)
	if err != nil {
		t.Fatal(err)
	}
	encoder := json.NewEncoder(file)
	for _, event := range []record{online, offline} {
		if err := encoder.Encode(event); err != nil {
			t.Fatal(err)
		}
	}
	file.Close()
	report, err := buildReport(ctx, m, []string{path}, consumerPaths)
	if err != nil {
		t.Fatal(err)
	}
	if report.Expected != 4 || report.OfflineRecovered != 2 || report.Missing != 0 || report.Duplicate != 0 || report.Unexpected != 0 ||
		report.AckFrames != 4 || report.AckedEvents != 4 {
		t.Fatalf("unexpected report: %+v", report)
	}
	report, err = buildReport(ctx, m, []string{path}, []string{consumerPaths[0], consumerPaths[0]})
	if err != nil {
		t.Fatal(err)
	}
	if report.Missing != 3 || report.Duplicate != 1 {
		t.Fatalf("expected three missing deliveries and one duplicate: %+v", report)
	}
}

func TestAckFlush(t *testing.T) {
	for _, tc := range []struct {
		name       string
		bursts     [][]int // ACK sizes expected after each burst of events.
		wait       time.Duration
		multiple   bool
		ackDelayMS int64
	}{
		{name: "batch size", bursts: [][]int{{maxAckBatchSize}}, wait: time.Hour, multiple: true},
		{name: "deadline", bursts: [][]int{{1}, {1}}, wait: maxAckBatchWait, multiple: true},
		{name: "delayed single ACKs", bursts: [][]int{{1, 1}}, ackDelayMS: 10},
	} {
		t.Run(tc.name, func(t *testing.T) {
			ctx, cancel := context.WithTimeout(context.Background(), 5*time.Second)
			defer cancel()
			serverResult := make(chan error, 1)
			server := httptest.NewServer(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
				serverResult <- func() error {
					conn, err := websocket.Accept(w, r, nil)
					if err != nil {
						return err
					}
					defer conn.CloseNow()
					sent, acknowledged := 0, 0
					for _, burst := range tc.bursts {
						end := sent
						for _, size := range burst {
							end += size
						}
						for sent < end {
							sent++
							frame := fmt.Appendf(nil, `{"type":"event","data":{"delivery_tag":%d,"event":{"id":"event-%d","payload":[{"run_id":"fixture"}]}}}`, sent, sent)
							if err := conn.Write(ctx, websocket.MessageBinary, frame); err != nil {
								return err
							}
						}
						for _, size := range burst {
							acknowledged += size
							kind, ack, err := conn.Read(ctx)
							if err != nil {
								return err
							}
							if kind != websocket.MessageBinary ||
								string(ack) != fmt.Sprintf(`{"type":"ack","delivery_tag":%d,"multiple":%t}`, acknowledged, tc.multiple) {
								return fmt.Errorf("unexpected ACK: %s", ack)
							}
						}
					}
					return conn.Close(websocket.StatusNormalClosure, "")
				}()
			}))
			defer server.Close()
			conn, _, err := websocket.Dial(ctx, "ws"+server.URL[len("http"):], nil)
			if err != nil {
				t.Fatal(err)
			}
			defer conn.CloseNow()
			file, err := os.CreateTemp(t.TempDir(), "journal")
			if err != nil {
				t.Fatal(err)
			}
			defer file.Close()
			log := newJournal(file)
			var batches []int
			var sentAcks, receivedEvents []time.Time
			log.observe = func(r record) {
				switch r.Type {
				case "ack":
					batches = append(batches, r.AckEvents)
					sentAcks = append(sentAcks, r.At)
				case "delivery":
					receivedEvents = append(receivedEvents, r.At)
				}
			}
			task := workerTask{RunID: "fixture", AckMultiple: tc.multiple, AckDelayMS: tc.ackDelayMS}
			err = readSocket(ctx, conn, task, 0, time.Now(), log, tc.wait, func() {})
			if websocket.CloseStatus(err) != websocket.StatusNormalClosure {
				t.Fatalf("expected normal peer shutdown, got %v", err)
			}
			if err := <-serverResult; err != nil {
				t.Fatal(err)
			}
			wantBatches := slices.Concat(tc.bursts...)
			if !slices.Equal(batches, wantBatches) {
				t.Fatalf("recorded ACK batch sizes %v, want %v", batches, wantBatches)
			}
			if tc.ackDelayMS > 0 {
				if len(receivedEvents) != len(sentAcks) {
					t.Fatalf("got %d deliveries and %d single ACKs", len(receivedEvents), len(sentAcks))
				}
				for i, at := range receivedEvents {
					if delay := sentAcks[i].Sub(at); delay < time.Duration(tc.ackDelayMS)*time.Millisecond {
						t.Errorf("ACK %d sent too early after %v", i+1, delay)
					}
				}
			}
		})
	}
}
