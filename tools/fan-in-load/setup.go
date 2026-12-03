package main

import (
	"bytes"
	"context"
	"crypto/ed25519"
	"crypto/rand"
	"encoding/base64"
	"encoding/json"
	"errors"
	"flag"
	"fmt"
	mathrand "math/rand/v2"
	"net/http"
	"net/url"
	"os"
	"strings"
	"time"

	"github.com/google/uuid"
)

type scenario struct {
	Seed                 uint64     `json:"seed"`
	Teams                int        `json:"teams"`
	MembersPerTeam       int        `json:"members_per_team"`
	DevicesPerMember     int        `json:"devices_per_member"`
	ConversationsPerTeam int        `json:"conversations_per_team"`
	ConversationSizes    []int      `json:"conversation_sizes"`
	Shards               int        `json:"shards"`
	Run                  *execution `json:"run,omitempty"`
}

type manifest struct {
	RunID   string   `json:"run_id"`
	Seed    uint64   `json:"seed"`
	Shards  int      `json:"shards"`
	Devices []device `json:"devices"`
	Streams []stream `json:"streams"`
}

type device struct {
	UserID   string `json:"userId"`
	ClientID string `json:"clientId"`
}

type stream struct {
	Kind           string `json:"kind"`
	ID             string `json:"id"`
	ConversationID string `json:"conversation_id,omitempty"` // Accepted for manifests from the earlier fixture setup.
	Devices        []int  `json:"devices"`
}

func loadManifest(path string) (manifest, error) {
	var m manifest
	if err := readJSON(path, &m); err != nil {
		return m, err
	}
	return m, m.validate()
}

func (m manifest) validate() error {
	if m.RunID == "" || len(m.Streams) == 0 || m.Shards < 1 || m.Shards > len(m.Devices) {
		return errors.New("invalid run manifest")
	}
	devices := make(map[device]bool, len(m.Devices))
	for _, d := range m.Devices {
		if d.UserID == "" || d.ClientID == "" || devices[d] {
			return errors.New("manifest device identities must be nonempty and unique")
		}
		devices[d] = true
	}
	for _, s := range m.Streams {
		if s.ID == "" || (s.Kind != "team" && s.Kind != "conversation") || len(s.Devices) == 0 {
			return errors.New("invalid stream in manifest")
		}
		seen := make(map[int]bool, len(s.Devices))
		for _, index := range s.Devices {
			if index < 0 || index >= len(m.Devices) || seen[index] {
				return errors.New("manifest stream has an invalid or duplicate device index")
			}
			seen[index] = true
		}
	}
	return nil
}

func (s scenario) validate() error {
	if s.Teams < 1 || s.MembersPerTeam < 1 || s.DevicesPerMember < 1 || s.Shards < 1 ||
		s.ConversationsPerTeam < 0 || s.Teams > 10000 || s.MembersPerTeam > 10000 ||
		s.DevicesPerMember > 7 || s.ConversationsPerTeam > 10000 {
		return errors.New("invalid fixture counts (teams and members: 1–10000, devices per member: 1–7, conversations per team: 0–10000)")
	}
	if s.Shards > s.Teams*s.MembersPerTeam*s.DevicesPerMember {
		return errors.New("shards must not exceed the device count")
	}
	if s.ConversationsPerTeam > 0 && len(s.ConversationSizes) == 0 {
		return errors.New("at least one conversation size is required")
	}
	for _, size := range s.ConversationSizes {
		if size < 1 || size > s.MembersPerTeam {
			return errors.New("conversation sizes must be between one and members_per_team")
		}
	}
	return nil
}

type api struct {
	base   string
	client *http.Client
}

func newAPI(base string) (api, error) {
	u, err := url.Parse(base)
	if err != nil || u.Host == "" || (u.Scheme != "http" && u.Scheme != "https") ||
		u.User != nil || u.RawQuery != "" || u.Fragment != "" || (u.Path != "" && u.Path != "/") {
		return api{}, errors.New("expected an HTTP(S) service origin, for example http://127.0.0.1:8080")
	}
	return api{
		base: strings.TrimRight(base, "/"),
		client: &http.Client{
			Timeout: 30 * time.Second,
			CheckRedirect: func(*http.Request, []*http.Request) error {
				return http.ErrUseLastResponse
			},
		},
	}, nil
}

func (a api) request(ctx context.Context, method, path, user string, body, result any) error {
	var buffer bytes.Buffer
	if body != nil {
		if err := json.NewEncoder(&buffer).Encode(body); err != nil {
			return err
		}
	}
	req, err := http.NewRequestWithContext(ctx, method, a.base+path, &buffer)
	if err != nil {
		return err
	}
	if body != nil {
		req.Header.Set("Content-Type", "application/json")
	}
	req.Header.Set("X-Forwarded-For", "127.0.0.42")
	if user != "" {
		req.Header.Set("Z-User", user)
		req.Header.Set("Z-Connection", "fan-in-load")
	}
	res, err := a.client.Do(req)
	if err != nil {
		return fmt.Errorf("%s %s: %w", method, req.URL.Path, err)
	}
	defer res.Body.Close()
	if res.StatusCode < 200 || res.StatusCode >= 300 {
		var detail struct {
			Label string `json:"label"`
		}
		_ = json.NewDecoder(res.Body).Decode(&detail)
		return fmt.Errorf("%s %s: HTTP %d (%s)", method, req.URL.Path, res.StatusCode, detail.Label)
	}
	if result != nil {
		if err := json.NewDecoder(res.Body).Decode(result); err != nil {
			return fmt.Errorf("%s %s: %w", method, req.URL.Path, err)
		}
	}
	return nil
}

func setupCommand(flags *flag.FlagSet) func(context.Context) error {
	scenarioPath := flags.String("scenario", "scenario.json", "scenario JSON file")
	out := flags.String("out", "manifest.json", "new manifest JSON file")
	brigURL := flags.String("brig", "", "private Brig HTTP origin")
	gundeckURL := flags.String("gundeck", "", "private Gundeck HTTP origin")
	return func(ctx context.Context) error {
		var config scenario
		if err := readJSON(*scenarioPath, &config); err != nil {
			return err
		}
		if err := config.validate(); err != nil {
			return err
		}
		if config.Run != nil {
			var legacyFlag string
			flags.Visit(func(f *flag.Flag) {
				if f.Name != "scenario" {
					legacyFlag = f.Name
				}
			})
			if legacyFlag != "" {
				return fmt.Errorf("-%s is for single-manifest setup; configure endpoints in scenario.run and set RUN_DIR", legacyFlag)
			}
			return prepareRun(ctx, config)
		}
		brig, err := newAPI(*brigURL)
		if err != nil {
			return fmt.Errorf("-brig: %w", err)
		}
		gundeck, err := newAPI(*gundeckURL)
		if err != nil {
			return fmt.Errorf("-gundeck: %w", err)
		}
		file, err := newOutput(*out)
		if err != nil {
			return err
		}
		defer file.Close()
		m, err := setup(ctx, config, brig, gundeck)
		if err != nil {
			file.Close()
			os.Remove(*out)
			return err
		}
		encoder := json.NewEncoder(file)
		encoder.SetIndent("", "  ")
		if err := encoder.Encode(m); err != nil {
			return err
		}
		return file.Close()
	}
}

type user struct {
	ID   string `json:"id"`
	Team string `json:"team"`
}

func setup(ctx context.Context, s scenario, brig, gundeck api) (manifest, error) {
	m := manifest{RunID: uuid.NewString(), Seed: s.Seed, Shards: s.Shards}
	rng := mathrand.New(mathrand.NewPCG(s.Seed, 0))
	password := uuid.NewString()
	for teamIndex := range s.Teams {
		ownerEmail := fmt.Sprintf("load-%s-%d-owner@example.com", m.RunID, teamIndex)
		var owner user
		err := brig.request(ctx, "POST", "/i/users", "", map[string]any{
			"name": "Fan-in load test owner", "email": ownerEmail, "password": password, "icon": "default",
			"team": map[string]string{"name": fmt.Sprintf("Fan-in load %s team %d", m.RunID, teamIndex), "icon": "default"},
		}, &owner)
		if err != nil {
			return m, fmt.Errorf("team %d: %w", teamIndex, err)
		}
		if owner.Team == "" || owner.ID == "" {
			return m, errors.New("Brig response omitted the owner or team ID")
		}
		members := []user{owner}
		for memberIndex := 1; memberIndex < s.MembersPerTeam; memberIndex++ {
			email := fmt.Sprintf("load-%s-%d-%d@example.com", m.RunID, teamIndex, memberIndex)
			member, err := inviteMember(ctx, brig, owner, email, password)
			if err != nil {
				return m, fmt.Errorf("team %d member %d: %w", teamIndex, memberIndex, err)
			}
			members = append(members, member)
		}
		team := stream{Kind: "team", ID: owner.Team}
		byMember := make([][]int, len(members))
		for i, member := range members {
			for range s.DevicesPerMember {
				d, err := registerDevice(ctx, brig, member.ID, password)
				if err != nil {
					return m, fmt.Errorf("team %d member %d device: %w", teamIndex, i, err)
				}
				byMember[i] = append(byMember[i], len(m.Devices))
				team.Devices = append(team.Devices, len(m.Devices))
				m.Devices = append(m.Devices, d)
			}
		}
		m.Streams = append(m.Streams, team)
		for conversationIndex := range s.ConversationsPerTeam {
			size := s.ConversationSizes[conversationIndex%len(s.ConversationSizes)]
			indices := rng.Perm(len(members))[:size]
			conversation, err := createEpochStream(ctx, gundeck, byMember, indices, m.Devices)
			if err != nil {
				return m, fmt.Errorf("team %d conversation %d: %w", teamIndex, conversationIndex, err)
			}
			m.Streams = append(m.Streams, conversation)
		}
		fmt.Fprintf(os.Stderr, "provisioned team %d/%d (%d devices total)\n", teamIndex+1, s.Teams, len(m.Devices))
	}
	return m, nil
}

func inviteMember(ctx context.Context, brig api, owner user, email, password string) (user, error) {
	var invitation struct{ ID string }
	path := "/v20/teams/" + url.PathEscape(owner.Team) + "/invitations"
	if err := brig.request(ctx, "POST", path, owner.ID, map[string]string{"email": email, "role": "member"}, &invitation); err != nil {
		return user{}, err
	}
	var code struct{ Code string }
	query := url.Values{"team": {owner.Team}, "invitation_id": {invitation.ID}}
	if err := brig.request(ctx, "GET", "/i/teams/invitation-code?"+query.Encode(), owner.ID, nil, &code); err != nil {
		return user{}, err
	}
	var member user
	err := brig.request(ctx, "POST", "/v20/register", "", map[string]string{
		"name": "Fan-in load test member", "email": email, "password": password, "team_code": code.Code,
	}, &member)
	if err == nil && member.ID == "" {
		err = errors.New("Brig response omitted the new member ID")
	}
	return member, err
}

func registerDevice(ctx context.Context, brig api, userID, password string) (device, error) {
	key, err := prekey(1)
	if err != nil {
		return device{}, err
	}
	last, err := prekey(65535)
	if err != nil {
		return device{}, err
	}
	var response struct{ ID string }
	err = brig.request(ctx, "POST", "/v20/clients", userID, map[string]any{
		"prekeys": []any{key}, "lastkey": last, "type": "permanent",
		"label": "Fan-in load test", "model": "Load driver", "password": password,
		"capabilities": []string{"legalhold-implicit-consent"},
	}, &response)
	if err == nil && response.ID == "" {
		err = errors.New("Brig response omitted the client ID")
	}
	return device{UserID: userID, ClientID: response.ID}, err
}

// Use the same unsigned Proteus prekey format as the integration fixtures.
// Only the public keys are sent because the workload never encrypts messages.
func prekey(id uint16) (map[string]any, error) {
	key, _, err := ed25519.GenerateKey(rand.Reader)
	if err != nil {
		return nil, err
	}
	identity, _, err := ed25519.GenerateKey(rand.Reader)
	if err != nil {
		return nil, err
	}
	cbor := []byte{0xa5, 0, 1, 1}
	if id < 24 {
		cbor = append(cbor, byte(id))
	} else {
		cbor = append(cbor, 0x19, byte(id>>8), byte(id))
	}
	cbor = append(cbor, 2, 0xa1, 0, 0x58, 32)
	cbor = append(cbor, key...)
	cbor = append(cbor, 3, 0xa1, 0, 0xa1, 0, 0x58, 32)
	cbor = append(cbor, identity...)
	cbor = append(cbor, 4, 0xf6)
	return map[string]any{"id": id, "key": base64.StdEncoding.EncodeToString(cbor)}, nil
}

func createEpochStream(ctx context.Context, gundeck api, byMember [][]int, indices []int, devices []device) (stream, error) {
	var recipients []int
	for _, index := range indices {
		recipients = append(recipients, byMember[index]...)
	}
	groupID, err := uuid.NewRandom()
	if err != nil {
		return stream{}, err
	}
	group := base64.StdEncoding.EncodeToString(groupID[:])
	members := make([]device, len(recipients))
	for i, index := range recipients {
		members[i] = devices[index]
	}
	err = gundeck.request(ctx, "PUT", "/i/fan-in/membership", members[0].UserID, map[string]any{
		"groupId": group, "epoch": 1, "members": members,
	}, nil)
	return stream{Kind: "conversation", ID: group, Devices: recipients}, err
}

func (m manifest) deviceIndices(shard int) []int {
	var indices []int
	for i := shard; i < len(m.Devices); i += m.Shards {
		indices = append(indices, i)
	}
	return indices
}

func (d device) query() string {
	return "client=" + url.QueryEscape(d.ClientID)
}

func (m manifest) checkShard(shard int) error {
	if shard < 0 || shard >= m.Shards {
		return fmt.Errorf("shard must be between 0 and %d", m.Shards-1)
	}
	return nil
}
