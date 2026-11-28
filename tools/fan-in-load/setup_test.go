package main

import (
	"context"
	"encoding/base64"
	"encoding/json"
	"net/http"
	"net/http/httptest"
	"path/filepath"
	"slices"
	"testing"
)

func TestSetupPopulatesSharedManifest(t *testing.T) {
	brig := httptest.NewServer(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		var response any
		switch r.URL.Path {
		case "/i/users":
			response = map[string]any{"id": "owner", "team": "team"}
		case "/v20/teams/team/invitations":
			response = map[string]string{"id": "invitation"}
		case "/i/teams/invitation-code":
			if r.URL.Query().Get("team") != "team" || r.URL.Query().Get("invitation_id") != "invitation" {
				t.Error("incorrect invitation lookup")
			}
			response = map[string]string{"code": "join"}
		case "/v20/register":
			var request map[string]string
			if err := json.NewDecoder(r.Body).Decode(&request); err != nil || request["team_code"] != "join" {
				t.Error("registration did not use the invitation")
			}
			response = map[string]string{"id": "member"}
		case "/v20/clients":
			response = map[string]string{"id": "abcd"}
		default:
			w.WriteHeader(404)
			return
		}
		_ = json.NewEncoder(w).Encode(response)
	}))
	defer brig.Close()
	groups := make(chan string, 1)
	gundeck := httptest.NewServer(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		var request struct {
			GroupID string   `json:"groupId"`
			Epoch   int      `json:"epoch"`
			Members []device `json:"members"`
		}
		if r.Method != "PUT" || r.URL.Path != "/i/fan-in/membership" ||
			json.NewDecoder(r.Body).Decode(&request) != nil || request.GroupID == "" || request.Epoch != 1 ||
			len(request.Members) != 2 || request.Members[0].UserID == request.Members[1].UserID {
			t.Error("incorrect epoch membership")
			w.WriteHeader(400)
			return
		}
		groups <- request.GroupID
		w.WriteHeader(204)
	}))
	defer gundeck.Close()
	directory := t.TempDir()
	runDirectory := filepath.Join(directory, "results", "run-from-env")
	t.Setenv("RUN_DIR", runDirectory)
	config := filepath.Join(directory, "scenario.json")
	err := writeJSON(config, scenario{
		Teams: 1, MembersPerTeam: 2, DevicesPerMember: 1, ConversationsPerTeam: 1,
		ConversationSizes: []int{2}, Shards: 2,
		Run: &execution{
			Brig: brig.URL, Gundeck: gundeck.URL, Cannon: gundeck.URL,
			AckDelayMS: 10, Online: publishOptions{Events: 1, Rate: 1},
		},
	})
	if err != nil {
		t.Fatal(err)
	}
	if err := run(context.Background(), []string{"setup", "-scenario", config}); err != nil {
		t.Fatal(err)
	}
	var worker roleManifest
	if err := readJSON(filepath.Join(runDirectory, "online-worker-0.json"), &worker); err != nil {
		t.Fatal(err)
	}
	if worker.Worker == nil || worker.Worker.AckDelayMS != 10 || worker.Worker.AckMultiple {
		t.Fatalf("expected a worker with delayed single ACKs: %+v", worker.Worker)
	}
	var report roleManifest
	if err := readJSON(filepath.Join(runDirectory, "report.manifest.json"), &report); err != nil {
		t.Fatal(err)
	}
	m := report.Topology
	group := <-groups
	decodedGroup, err := base64.StdEncoding.DecodeString(group)
	if err != nil || len(decodedGroup) != 16 {
		t.Fatalf("invalid synthetic group ID %q", group)
	}
	if len(m.Streams) != 2 || m.Streams[0].Kind != "team" ||
		m.Streams[1].Kind != "conversation" || m.Streams[1].ID != group || m.Streams[1].ConversationID != "" ||
		!slices.Equal(m.deviceIndices(0), []int{0}) || !slices.Equal(m.deviceIndices(1), []int{1}) {
		t.Fatalf("unexpected manifest: %+v", m)
	}
}
