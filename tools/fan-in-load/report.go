package main

import (
	"bufio"
	"context"
	"encoding/json"
	"errors"
	"flag"
	"fmt"
	"os"
	"slices"
	"time"
)

type paths []string

func (p *paths) String() string { return fmt.Sprint([]string(*p)) }

func (p *paths) Set(path string) error {
	*p = append(*p, path)
	return nil
}

type latency struct {
	Samples int   `json:"samples"`
	P50US   int64 `json:"p50_us"`
	P95US   int64 `json:"p95_us"`
	P99US   int64 `json:"p99_us"`
}

func summarize(values []int64) latency {
	if len(values) == 0 {
		return latency{}
	}
	slices.Sort(values)
	percentile := func(p int) int64 { return values[(len(values)*p+99)/100-1] }
	return latency{len(values), percentile(50), percentile(95), percentile(99)}
}

type shardReport struct {
	Expected     int     `json:"expected"`
	Received     int     `json:"received"`
	Missing      int     `json:"missing"`
	Duplicate    int     `json:"duplicate"`
	SocketErrors int     `json:"socket_errors"`
	AckFailures  int     `json:"ack_send_errors"`
	AckFrames    int     `json:"ack_frames_sent,omitempty"`
	AckedEvents  int     `json:"events_acked,omitempty"`
	FatalErrors  int     `json:"fatal_errors"`
	Delivery     latency `json:"online_delivery"`
	CatchUp      latency `json:"offline_catch_up"`
	Sync         latency `json:"synchronization"`
	deliveryUS   []int64
	catchUpUS    []int64
	syncUS       []int64
}

type runReport struct {
	RunID            string        `json:"run_id"`
	PublishAccepted  int           `json:"publish_accepted"`
	PublishErrors    int           `json:"publish_errors"`
	WakeErrors       int           `json:"wake_errors"`
	Expected         int           `json:"expected_deliveries"`
	Missing          int           `json:"missing_deliveries"`
	OfflineExpected  int           `json:"offline_expected_deliveries"`
	OfflineRecovered int           `json:"offline_recovered_deliveries"`
	Duplicate        int           `json:"duplicate_deliveries"`
	Unexpected       int           `json:"unexpected_deliveries"`
	ClockSkew        int           `json:"negative_delivery_latency_samples"`
	FatalErrors      int           `json:"fatal_consumer_errors"`
	AckFailures      int           `json:"ack_send_errors"`
	AckFrames        int           `json:"ack_frames_sent,omitempty"`
	AckedEvents      int           `json:"events_acked,omitempty"`
	IdleSeconds      int           `json:"idle_seconds,omitempty"`
	IdleSocketErrors int           `json:"idle_socket_errors,omitempty"`
	Phases           []phaseReport `json:"producer_phases"`
	Publish          latency       `json:"publish"`
	Wake             latency       `json:"wake"`
	Shards           []shardReport `json:"shards"`
}

type phaseReport struct {
	Journal        string  `json:"journal"`
	Attempts       int     `json:"attempts"`
	Accepted       int     `json:"accepted"`
	AttemptsPerSec float64 `json:"attempts_per_second"`
	IdleSeconds    int     `json:"idle_seconds,omitempty"`
}

func reportCommand(flags *flag.FlagSet) func(context.Context) error {
	path := flags.String("manifest", "manifest.json", "run manifest")
	var producers, consumers paths
	flags.Var(&producers, "producer", "producer journal, repeat for multiple phases")
	flags.Var(&consumers, "consumer", "consumer journal, repeat for each shard and phase")
	return func(ctx context.Context) error {
		if len(producers) == 0 || len(consumers) == 0 {
			return errors.New("report requires at least one -producer and one -consumer journal")
		}
		m, err := loadManifest(*path)
		if err != nil {
			return err
		}
		report, err := buildReport(ctx, m, producers, consumers)
		if err != nil {
			return err
		}
		encoder := json.NewEncoder(os.Stdout)
		encoder.SetIndent("", "  ")
		if err := encoder.Encode(report); err != nil {
			return err
		}
		return report.validate()
	}
}

func (report runReport) validate() error {
	if report.IdleSocketErrors > 0 {
		return fmt.Errorf("%d socket errors during the idle phase", report.IdleSocketErrors)
	}
	if (report.PublishAccepted == 0 && report.IdleSeconds == 0) || report.PublishErrors+report.WakeErrors+report.Missing+report.Unexpected+report.Duplicate+report.FatalErrors+report.AckFailures > 0 {
		return errors.New("run did not deliver exactly the expected events")
	}
	return nil
}

func scanJournal(ctx context.Context, path string, process func(record) error) error {
	file, err := os.Open(path)
	if err != nil {
		return err
	}
	defer file.Close()
	scanner := bufio.NewScanner(file)
	for line := 1; scanner.Scan(); line++ {
		if err := ctx.Err(); err != nil {
			return err
		}
		var row record
		if err := json.Unmarshal(scanner.Bytes(), &row); err != nil {
			return fmt.Errorf("%s:%d: %w", path, line, err)
		}
		if err := process(row); err != nil {
			return fmt.Errorf("%s:%d: %w", path, line, err)
		}
	}
	return scanner.Err()
}

type expectedEvent struct {
	offer record
	seen  map[int]struct{}
}

func buildReport(ctx context.Context, m manifest, producerPaths, consumerPaths []string) (runReport, error) {
	result := runReport{RunID: m.RunID, Shards: make([]shardReport, m.Shards)}
	events := make(map[string]*expectedEvent)
	streamMembers := make([]map[int]struct{}, len(m.Streams))
	for i, stream := range m.Streams {
		streamMembers[i] = make(map[int]struct{}, len(stream.Devices))
		for _, index := range stream.Devices {
			streamMembers[i][index] = struct{}{}
		}
	}
	var publishUS, wakeUS []int64
	var idleStart, idleEnd time.Time
	for _, path := range producerPaths {
		phase := phaseReport{Journal: path}
		var first, last time.Time
		err := scanJournal(ctx, path, func(row record) error {
			if row.RunID != m.RunID || row.Stream < 0 || row.Stream >= len(m.Streams) {
				return errors.New("producer entry does not match the run manifest")
			}
			if row.Type == "idle_complete" {
				if !idleStart.IsZero() || row.At.IsZero() || row.IdleSeconds <= 0 ||
					int64(row.IdleSeconds) > int64((1<<63-1)/time.Second) {
					return errors.New("invalid or duplicate idle completion")
				}
				idleStart = row.At
				idleEnd = row.At.Add(time.Duration(row.IdleSeconds) * time.Second)
				phase.IdleSeconds = row.IdleSeconds
				result.IdleSeconds = row.IdleSeconds
				return nil
			}
			phase.Attempts++
			if first.IsZero() || row.At.Before(first) {
				first = row.At
			}
			if row.At.After(last) {
				last = row.At
			}
			switch row.Type {
			case "publish_error":
				result.PublishErrors++
				return nil
			case "wake_error":
				result.WakeErrors++
			case "publish":
			default:
				return fmt.Errorf("unexpected producer entry %q", row.Type)
			}
			if row.Event == "" || events[row.Event] != nil {
				return errors.New("missing or duplicate published event ID")
			}
			events[row.Event] = &expectedEvent{offer: row}
			phase.Accepted++
			result.PublishAccepted++
			publishUS = append(publishUS, row.PublishUS)
			if !row.Offline && row.Type == "publish" {
				wakeUS = append(wakeUS, row.WakeUS)
			}
			for _, i := range m.Streams[row.Stream].Devices {
				result.Shards[i%m.Shards].Expected++
				result.Expected++
				if row.Offline {
					result.OfflineExpected++
				}
			}
			return nil
		})
		if err != nil {
			return result, err
		}
		if elapsed := last.Sub(first).Seconds(); phase.Attempts > 1 && elapsed > 0 {
			phase.AttemptsPerSec = float64(phase.Attempts-1) / elapsed
		}
		result.Phases = append(result.Phases, phase)
	}

	for _, path := range consumerPaths {
		err := scanJournal(ctx, path, func(row record) error {
			if row.RunID != m.RunID || row.Device < 0 || row.Device >= len(m.Devices) || row.Shard != row.Device%m.Shards {
				return errors.New("consumer entry does not match the run manifest or shard")
			}
			shard := &result.Shards[row.Shard]
			switch row.Type {
			case "consumer_device":
				return nil
			case "ack":
				// Prior load runs could record up to 32 events in one frame.
				if row.AckEvents < 1 || row.AckEvents > 32 {
					return errors.New("invalid ACK event count in consumer journal")
				}
				shard.AckFrames++
				shard.AckedEvents += row.AckEvents
				result.AckFrames++
				result.AckedEvents += row.AckEvents
				return nil
			case "synchronized":
				shard.syncUS = append(shard.syncUS, row.ReconnectUS)
				return nil
			case "socket_error":
				shard.SocketErrors++
				if !row.At.Before(idleStart) && row.At.Before(idleEnd) {
					result.IdleSocketErrors++
				}
				return nil
			case "socket_fatal":
				shard.FatalErrors++
				result.FatalErrors++
				return nil
			case "delivery":
				if row.AckFailed {
					shard.AckFailures++
					result.AckFailures++
				}
			default:
				return fmt.Errorf("unexpected consumer entry %q", row.Type)
			}
			event := events[row.Event]
			if event == nil {
				result.Unexpected++
				return nil
			}
			if _, expected := streamMembers[event.offer.Stream][row.Device]; !expected {
				result.Unexpected++
				return nil
			}
			if _, duplicate := event.seen[row.Device]; duplicate {
				shard.Duplicate++
				result.Duplicate++
				return nil
			}
			if event.seen == nil {
				event.seen = make(map[int]struct{})
			}
			event.seen[row.Device] = struct{}{}
			shard.Received++
			if event.offer.Offline {
				result.OfflineRecovered++
				shard.catchUpUS = append(shard.catchUpUS, row.ReconnectUS)
			} else if elapsed := row.At.Sub(event.offer.At); elapsed >= 0 {
				shard.deliveryUS = append(shard.deliveryUS, elapsed.Microseconds())
			} else {
				result.ClockSkew++
			}
			return nil
		})
		if err != nil {
			return result, err
		}
	}
	for i := range result.Shards {
		shard := &result.Shards[i]
		shard.Missing = shard.Expected - shard.Received
		result.Missing += shard.Missing
		shard.Delivery = summarize(shard.deliveryUS)
		shard.CatchUp = summarize(shard.catchUpUS)
		shard.Sync = summarize(shard.syncUS)
	}
	result.Publish = summarize(publishUS)
	result.Wake = summarize(wakeUS)
	return result, nil
}
