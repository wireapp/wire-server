package main

import (
	"bufio"
	"context"
	"encoding/json"
	"errors"
	"flag"
	"fmt"
	"math"
	"math/rand/v2"
	"net/http"
	"os"
	"sort"
	"strings"
	"sync"
	"time"

	"github.com/coder/websocket"
	"github.com/google/uuid"
)

type record struct {
	Type        string    `json:"type"`
	RunID       string    `json:"run_id,omitempty"`
	Shard       int       `json:"shard"`
	Event       string    `json:"event,omitempty"`
	Stream      int       `json:"stream"`
	Device      int       `json:"device"`
	At          time.Time `json:"at"`
	PublishUS   int64     `json:"publish_us,omitempty"`
	WakeUS      int64     `json:"wake_us,omitempty"`
	Offline     bool      `json:"offline,omitempty"`
	AckFailed   bool      `json:"ack_failed,omitempty"`
	AckEvents   int       `json:"ack_events,omitempty"`
	ReconnectUS int64     `json:"reconnect_us,omitempty"`
	IdleSeconds int       `json:"idle_seconds,omitempty"`
	Error       string    `json:"error,omitempty"`
}

type journal struct {
	mu          sync.Mutex
	writer      *bufio.Writer
	encoder     *json.Encoder
	counts      map[string]int
	ackFailures int
	observe     func(record)
}

func newJournal(file *os.File) *journal {
	writer := bufio.NewWriterSize(file, 256*1024)
	return &journal{writer: writer, encoder: json.NewEncoder(writer), counts: make(map[string]int)}
}

func (j *journal) write(r record) error {
	j.mu.Lock()
	defer j.mu.Unlock()
	if err := j.encoder.Encode(r); err != nil {
		return err
	}
	j.counts[r.Type]++
	if r.AckFailed {
		j.ackFailures++
	}
	if j.observe != nil {
		j.observe(r)
	}
	return nil
}

func (j *journal) flush() error {
	j.mu.Lock()
	defer j.mu.Unlock()
	return j.writer.Flush()
}

// Print progress on stderr so journals and report JSON remain machine-readable.
func (j *journal) progress(label string, summary func(map[string]int, int) string) func() {
	stop, stopped := make(chan struct{}), make(chan struct{})
	started := time.Now()
	printStatus := func(status string) {
		j.mu.Lock()
		message := summary(j.counts, j.ackFailures)
		j.mu.Unlock()
		fmt.Fprintf(os.Stderr, "%s %s (%s): %s\n", label, status, time.Since(started).Round(time.Second), message)
	}
	printStatus("started")
	go func() {
		defer close(stopped)
		ticker := time.NewTicker(5 * time.Second)
		defer ticker.Stop()
		for {
			select {
			case <-ticker.C:
				printStatus("progress")
			case <-stop:
				return
			}
		}
	}()
	return func() {
		close(stop)
		<-stopped
		printStatus("finished")
	}
}

type publishOptions struct {
	IdleSeconds      int    `json:"idle_seconds,omitempty"`
	Events           int    `json:"events"`
	Rate             int    `json:"rate"`
	Lanes            int    `json:"lanes"`
	PayloadBytes     int    `json:"payload_bytes"`
	TeamPercent      int    `json:"team_percent"`
	HotConversations int    `json:"hot_conversations"`
	HotPercent       int    `json:"hot_percent"`
	Seed             uint64 `json:"seed"`
	Offline          bool   `json:"-"`
}

func produceCommand(flags *flag.FlagSet) func(context.Context) error {
	manifestPath := flags.String("manifest", "manifest.json", "run manifest")
	path := flags.String("out", "producer.jsonl", "new producer journal")
	gundeckURL := flags.String("gundeck", "", "private Gundeck HTTP origin")
	cannonURL := flags.String("cannon", "", "private Cannon HTTP origin")
	options := publishOptions{}
	flags.IntVar(&options.Events, "events", 100, "events to attempt")
	flags.IntVar(&options.Rate, "rate", 10, "target total events per second")
	flags.IntVar(&options.Lanes, "lanes", 4, "maximum concurrent publishers across streams")
	flags.IntVar(&options.PayloadBytes, "payload-bytes", 1024, "bytes of synthetic payload padding")
	flags.IntVar(&options.TeamPercent, "team-percent", 10, "percentage of events targeting team streams")
	flags.IntVar(&options.HotConversations, "hot-conversations", 0, "number of largest conversations to favor")
	flags.IntVar(&options.HotPercent, "hot-percent", 50, "percentage of conversation traffic sent to hot conversations")
	flags.Uint64Var(&options.Seed, "seed", 0, "traffic seed combined with the fixture seed")
	flags.BoolVar(&options.Offline, "offline", false, "store events without sending a Cannon wake-up")
	return func(ctx context.Context) error {
		m, err := loadManifest(*manifestPath)
		if err != nil {
			return err
		}
		return runProducer(ctx, m, options, *gundeckURL, *cannonURL, *path, nil)
	}
}

func (options publishOptions) validate() error {
	if options.IdleSeconds != 0 {
		if options.IdleSeconds < 0 || int64(options.IdleSeconds) > int64((1<<63-1)/time.Second) ||
			options.Events != 0 || options.Rate != 0 || options.Offline {
			return errors.New("idle_seconds requires a positive duration, zero events and rate, and an online phase")
		}
		return nil
	}
	if options.Events < 1 || options.Rate < 1 || options.Rate > 100000 || options.Lanes < 1 ||
		options.Lanes > 128 || options.PayloadBytes < 0 || options.PayloadBytes > 1024*1024 ||
		options.TeamPercent < 0 || options.TeamPercent > 100 || options.HotConversations < 0 ||
		options.HotPercent < 0 || options.HotPercent > 100 {
		return errors.New("invalid producer rate, event count, lanes, payload size or team percentage")
	}
	return nil
}

func runProducer(ctx context.Context, m manifest, options publishOptions, gundeckURL, cannonURL, path string, observe func(record)) error {
	if err := options.validate(); err != nil {
		return err
	}
	if options.IdleSeconds > 0 {
		file, err := newOutput(path)
		if err != nil {
			return err
		}
		defer file.Close()
		duration := time.Duration(options.IdleSeconds) * time.Second
		fmt.Fprintf(os.Stderr, "Keeping workers connected for %s without publishing\n", duration)
		started := time.Now()
		timer := time.NewTimer(duration)
		defer timer.Stop()
		select {
		case <-ctx.Done():
			return ctx.Err()
		case <-timer.C:
			return json.NewEncoder(file).Encode(record{
				Type: "idle_complete", RunID: m.RunID, At: started, IdleSeconds: options.IdleSeconds,
			})
		}
	}
	gundeck, err := newAPI(gundeckURL)
	if err != nil {
		return fmt.Errorf("-gundeck: %w", err)
	}
	var cannon api
	if !options.Offline {
		cannon, err = newAPI(cannonURL)
		if err != nil {
			return fmt.Errorf("-cannon: %w", err)
		}
	}
	file, err := newOutput(path)
	if err != nil {
		return err
	}
	defer file.Close()
	log := newJournal(file)
	log.observe = observe
	finish := log.progress("producer", func(counts map[string]int, _ int) string {
		accepted := counts["publish"] + counts["wake_error"]
		return fmt.Sprintf("%d/%d complete, %d accepted, %d publish errors, %d wake-up errors",
			accepted+counts["publish_error"], options.Events, accepted, counts["publish_error"], counts["wake_error"])
	})
	defer finish()
	return errors.Join(produce(ctx, m, options, gundeck, cannon, log), log.flush())
}

type target struct {
	Tag      string `json:"tag"`
	Contents any    `json:"contents"`
}

type push struct {
	NotificationID string            `json:"notificationId"`
	Targets        []target          `json:"targets"`
	Route          string            `json:"route"`
	Payload        map[string]string `json:"json"`
	Transient      bool              `json:"transient"`
	CellsEvent     bool              `json:"isCellsEvent"`
}

func (s stream) target() target {
	if s.Kind == "team" {
		return target{"FanInTargetTeam", s.ID}
	}
	return target{"FanInTargetEpoch", []any{s.ID, 1}}
}

func publish(ctx context.Context, m manifest, streamIndex int, offline bool, padding string, gundeck, cannon api) record {
	s := m.Streams[streamIndex]
	r := record{Type: "publish", RunID: m.RunID, Stream: streamIndex, Offline: offline, At: time.Now()}
	id, err := uuid.NewV7()
	if err != nil {
		r.Type, r.Error = "publish_error", err.Error()
		return r
	}
	r.Event = id.String()
	event := push{
		NotificationID: r.Event, Targets: []target{s.target()}, Route: "any",
		Payload: map[string]string{"type": "fan-in.load", "run_id": m.RunID, "padding": padding},
	}
	err = gundeck.request(ctx, "POST", "/i/fan-in/push", "", []push{event}, nil)
	r.PublishUS = time.Since(r.At).Microseconds()
	if err != nil {
		r.Type, r.Error = "publish_error", err.Error()
		return r
	}
	if offline {
		return r
	}
	recipients := make([]device, len(s.Devices))
	for i, index := range s.Devices {
		recipients[i] = m.Devices[index]
	}
	wakeStart := time.Now()
	err = cannon.request(ctx, "POST", "/i/fan-in", "", struct {
		Recipients []device `json:"recipients"`
		Push       push     `json:"push"`
	}{recipients, event}, nil)
	r.WakeUS = time.Since(wakeStart).Microseconds()
	if err != nil {
		r.Type, r.Error = "wake_error", err.Error()
	}
	return r
}

func produce(ctx context.Context, m manifest, opts publishOptions, gundeck, cannon api, log *journal) error {
	var teams, conversations []int
	for i, s := range m.Streams {
		if s.Kind == "team" {
			teams = append(teams, i)
		} else {
			conversations = append(conversations, i)
		}
	}
	var hot []int
	if opts.HotConversations > 0 {
		sort.SliceStable(conversations, func(i, j int) bool {
			return len(m.Streams[conversations[i]].Devices) > len(m.Streams[conversations[j]].Devices)
		})
		split := min(opts.HotConversations, len(conversations))
		hot, conversations = conversations[:split], conversations[split:]
	}
	padding := strings.Repeat("x", opts.PayloadBytes)
	ticker := time.NewTicker(time.Second / time.Duration(opts.Rate))
	defer ticker.Stop()
	rng := rand.New(rand.NewPCG(m.Seed, opts.Seed))
	jobs := make([]chan int, min(opts.Lanes, len(m.Streams)))
	var workers sync.WaitGroup
	workerErrors := make(chan error, len(jobs))
	for i := range jobs {
		jobs[i] = make(chan int)
		workers.Add(1)
		go func(lane <-chan int) {
			defer workers.Done()
			var firstError error
			for streamIndex := range lane {
				result := publish(ctx, m, streamIndex, opts.Offline, padding, gundeck, cannon)
				if result.Error != "" && firstError == nil {
					firstError = errors.New(result.Error)
				}
				if err := log.write(result); err != nil && firstError == nil {
					firstError = err
				}
			}
			workerErrors <- firstError
		}(jobs[i])
	}
	// A stream always uses the same lane. No concurrent writes race its UUIDv7 cursor.
schedule:
	for range opts.Events {
		select {
		case <-ticker.C:
		case <-ctx.Done():
			break schedule
		}
		pool := teams
		if len(teams) == 0 || (len(conversations)+len(hot) > 0 && rng.IntN(100) >= opts.TeamPercent) {
			pool = conversations
			if len(conversations) == 0 || (len(hot) > 0 && rng.IntN(100) < opts.HotPercent) {
				pool = hot
			}
		}
		streamIndex := pool[rng.IntN(len(pool))]
		select {
		case jobs[streamIndex%len(jobs)] <- streamIndex:
		case <-ctx.Done():
			break schedule
		}
	}
	for _, lane := range jobs {
		close(lane)
	}
	workers.Wait()
	close(workerErrors)
	var result error
	for err := range workerErrors {
		result = errors.Join(result, err)
	}
	return errors.Join(result, ctx.Err())
}

type fanInMessage struct {
	Type string `json:"type"`
	Data struct {
		Event struct {
			ID      string `json:"id"`
			Payload []struct {
				RunID string `json:"run_id"`
			} `json:"payload"`
		} `json:"event"`
		DeliveryTag uint64 `json:"delivery_tag"`
	} `json:"data"`
}

func consumeCommand(flags *flag.FlagSet) func(context.Context) error {
	path := flags.String("manifest", "manifest.json", "run manifest")
	out := flags.String("out", "", "new consumer journal")
	cannonURL := flags.String("cannon", "", "private Cannon HTTP(S) origin")
	shard := flags.Int("shard", 0, "zero-based device shard")
	duration := flags.Duration("duration", 0, "stop after this duration (zero runs until interrupted)")
	connections := flags.Int("connect-parallel", 32, "maximum initial or retry handshakes at once")
	return func(ctx context.Context) error {
		m, err := loadManifest(*path)
		if err != nil {
			return err
		}
		return runWorker(ctx, m.worker(*shard, *cannonURL, *connections), *duration, *out, nil, nil)
	}
}

type indexedDevice struct {
	Index int `json:"index"`
	device
}

type workerTask struct {
	RunID           string          `json:"run_id"`
	Shard           int             `json:"shard"`
	Shards          int             `json:"shards"`
	Cannon          string          `json:"cannon"`
	ConnectParallel int             `json:"connect_parallel"`
	AckMultiple     bool            `json:"ack_multiple,omitempty"`
	AckDelayMS      int64           `json:"ack_delay_ms,omitempty"`
	Devices         []indexedDevice `json:"devices"`
}

func validateAckDelay(delayMS int64, multiple bool) error {
	if delayMS < 0 || delayMS > math.MaxInt64/int64(time.Millisecond) {
		return errors.New("ack_delay_ms must be a nonnegative duration in milliseconds")
	}
	if multiple && delayMS != 0 {
		return errors.New("ack_delay_ms requires ack_multiple to be false")
	}
	return nil
}

func (m manifest) worker(shard int, cannon string, parallel int) workerTask {
	task := workerTask{RunID: m.RunID, Shard: shard, Shards: m.Shards, Cannon: cannon, ConnectParallel: parallel}
	if m.checkShard(shard) == nil {
		for _, i := range m.deviceIndices(shard) {
			task.Devices = append(task.Devices, indexedDevice{i, m.Devices[i]})
		}
	}
	return task
}

func runWorker(ctx context.Context, task workerTask, duration time.Duration, out string, ready func(), observe func(record)) error {
	if out == "" || duration < 0 || task.ConnectParallel < 1 || task.ConnectParallel > 2048 {
		return errors.New("specify an output, a nonnegative duration, and valid handshake parallelism")
	}
	if err := validateAckDelay(task.AckDelayMS, task.AckMultiple); err != nil {
		return err
	}
	if task.RunID == "" || task.Shard < 0 || task.Shard >= task.Shards || len(task.Devices) == 0 {
		return errors.New("invalid worker run or shard assignment")
	}
	seen := make(map[int]bool, len(task.Devices))
	identities := make(map[device]bool, len(task.Devices))
	for _, d := range task.Devices {
		if d.Index < 0 || d.Index%task.Shards != task.Shard || seen[d.Index] ||
			d.ClientID == "" || d.UserID == "" || identities[d.device] {
			return errors.New("invalid or duplicate worker device assignment")
		}
		seen[d.Index] = true
		identities[d.device] = true
	}
	cannon, err := newAPI(task.Cannon)
	if err != nil {
		return fmt.Errorf("cannon: %w", err)
	}
	file, err := newOutput(out)
	if err != nil {
		return err
	}
	log := newJournal(file)
	log.observe = observe
	if duration > 0 {
		var cancel context.CancelFunc
		ctx, cancel = context.WithTimeout(ctx, duration)
		defer cancel()
	}
	label := fmt.Sprintf("worker shard %d (%d devices)", task.Shard, len(task.Devices))
	finish := log.progress(label, func(counts map[string]int, ackFailures int) string {
		return fmt.Sprintf("%d syncs, %d deliveries, %d ACK frames, %d ack send errors, %d socket errors, %d fatal errors",
			counts["synchronized"], counts["delivery"], counts["ack"], ackFailures, counts["socket_error"], counts["socket_fatal"])
	})
	defer finish()
	return errors.Join(consume(ctx, task, cannon, log, ready), log.flush(), file.Close())
}

func consume(ctx context.Context, task workerTask, cannon api, log *journal, ready func()) error {
	shard := task.Shard

	handshakes := make(chan struct{}, task.ConnectParallel)
	initialized := make(chan struct{}, len(task.Devices))
	exits := make(chan error, len(task.Devices))
	ctx, cancel := context.WithCancel(ctx)
	defer cancel()
	var workers sync.WaitGroup
	for _, d := range task.Devices {
		workers.Add(1)
		go func() {
			defer workers.Done()
			exits <- consumeDevice(ctx, task, d, cannon, handshakes, initialized, log)
		}()
	}
	go func() {
		workers.Wait()
		close(initialized)
		close(exits)
	}()
	var result error
	remaining := len(task.Devices)
	for initialized != nil || exits != nil {
		select {
		case _, ok := <-initialized:
			if !ok {
				initialized = nil
				continue
			}
			remaining--
			if remaining == 0 && ctx.Err() == nil {
				fmt.Fprintf(os.Stderr, "ready: shard %d synchronized %d devices\n", shard, len(task.Devices))
				if ready != nil {
					ready()
				}
			}
		case err, ok := <-exits:
			if !ok {
				exits = nil
				continue
			}
			if err != nil {
				result = errors.Join(result, err)
				cancel()
			}
		}
	}
	if remaining > 0 {
		return errors.Join(result, fmt.Errorf("shard %d did not finish initial synchronization", shard))
	}
	return result
}

func consumeDevice(ctx context.Context, task workerTask, d indexedDevice, api api, limit chan struct{}, initialized chan<- struct{}, log *journal) (result error) {
	runID, shard := task.RunID, task.Shard
	defer func() {
		if result != nil {
			result = errors.Join(result, log.write(record{Type: "socket_fatal", RunID: runID, Shard: shard, Device: d.Index, At: time.Now(), Error: result.Error()}))
		}
	}()
	if err := log.write(record{Type: "consumer_device", RunID: runID, Shard: shard, Device: d.Index, At: time.Now()}); err != nil {
		return err
	}
	ready := false
	delay := time.Second
	for ctx.Err() == nil {
		select {
		case limit <- struct{}{}:
		case <-ctx.Done():
			return nil
		}
		header := http.Header{}
		header.Set("Z-User", d.UserID)
		started := time.Now()
		dialCtx, cancel := context.WithTimeout(ctx, 15*time.Second)
		conn, response, err := websocket.Dial(dialCtx, api.base+"/v20/events?"+d.query(), &websocket.DialOptions{
			HTTPClient: api.client,
			HTTPHeader: header,
		})
		cancel()
		<-limit
		if err == nil {
			conn.SetReadLimit(4 * 1024 * 1024)
			err = readSocket(ctx, conn, task, d.Index, started, log, maxAckBatchWait, func() {
				if !ready {
					ready = true
					initialized <- struct{}{}
				}
				delay = time.Second
			})
			conn.CloseNow()
		}
		if ctx.Err() != nil {
			return nil
		}
		if response != nil && response.StatusCode >= 400 && response.StatusCode < 500 && response.StatusCode != 429 {
			return fmt.Errorf("device %d: WebSocket rejected with HTTP %d", d.Index, response.StatusCode)
		}
		var protocolErr socketProtocolError
		if errors.As(err, &protocolErr) {
			return fmt.Errorf("device %d: %w", d.Index, err)
		}
		if err := log.write(record{Type: "socket_error", RunID: runID, Shard: shard, Device: d.Index, At: time.Now(), Error: err.Error()}); err != nil {
			return err
		}
		timer := time.NewTimer(delay + time.Duration(d.Index%100)*time.Millisecond)
		select {
		case <-timer.C:
			delay = min(2*delay, 30*time.Second)
		case <-ctx.Done():
			timer.Stop()
		}
	}
	return nil
}

type socketProtocolError struct{ message string }

func (err socketProtocolError) Error() string { return err.message }

const (
	maxAckBatchSize = 32
	maxAckBatchWait = 10 * time.Millisecond
)

type socketFrame struct {
	data []byte
	at   time.Time
	err  error
}

// Keep the WebSocket reader independent of ACK writes and the batch deadline.
func receiveFrames(ctx context.Context, conn *websocket.Conn) <-chan socketFrame {
	frames := make(chan socketFrame)
	go func() {
		defer close(frames)
		for {
			_, data, err := conn.Read(ctx)
			frame := socketFrame{data: data, at: time.Now(), err: err}
			select {
			case frames <- frame:
			case <-ctx.Done():
				return
			}
			if frame.err != nil {
				return
			}
		}
	}()
	return frames
}

func readSocket(ctx context.Context, conn *websocket.Conn, task workerTask, index int, started time.Time, log *journal, batchWait time.Duration, ready func()) (result error) {
	ackDelay := time.Duration(task.AckDelayMS) * time.Millisecond
	socketCtx := context.WithoutCancel(ctx)
	readCtx, cancelRead := context.WithCancel(socketCtx)
	defer cancelRead()
	frames := receiveFrames(readCtx, conn)

	var tag uint64
	var count int
	var timer *time.Timer
	var deadline <-chan time.Time
	var deliveries []record
	base := record{RunID: task.RunID, Shard: task.Shard, Device: index}
	writeDeliveries := func(ackFailed bool) error {
		defer func() { deliveries = deliveries[:0] }()
		for _, row := range deliveries {
			row.AckFailed = ackFailed
			if err := log.write(row); err != nil {
				return socketProtocolError{err.Error()}
			}
		}
		return nil
	}
	defer func() {
		if timer != nil {
			timer.Stop()
		}
		// A broken connection can leave a batch of received events unacknowledged.
		result = errors.Join(result, writeDeliveries(true))
	}()
	flush := func() error {
		if count == 0 {
			return nil
		}
		if timer != nil {
			timer.Stop()
			deadline = nil
		}
		ack, err := json.Marshal(struct {
			Type        string `json:"type"`
			DeliveryTag uint64 `json:"delivery_tag"`
			Multiple    bool   `json:"multiple"`
		}{"ack", tag, task.AckMultiple})
		if err != nil {
			return socketProtocolError{err.Error()}
		}
		ackCtx, cancel := context.WithTimeout(socketCtx, 10*time.Second)
		err = conn.Write(ackCtx, websocket.MessageBinary, ack)
		cancel()
		if err == nil {
			row := base
			row.Type, row.At, row.AckEvents = "ack", time.Now(), count
			if logErr := log.write(row); logErr != nil {
				return socketProtocolError{logErr.Error()}
			}
		}
		count = 0
		return errors.Join(err, writeDeliveries(err != nil))
	}

	for {
		var frame socketFrame
		select {
		case <-ctx.Done():
			// Flush received frames before starting the close handshake.
			return errors.Join(flush(), conn.Close(websocket.StatusNormalClosure, ""))
		case <-deadline:
			if err := flush(); err != nil {
				return err
			}
			continue
		case frame = <-frames:
		}
		if frame.err != nil {
			return frame.err
		}
		var msg fanInMessage
		if err := json.Unmarshal(frame.data, &msg); err != nil {
			return socketProtocolError{"invalid fan-in WebSocket JSON"}
		}
		switch msg.Type {
		case "synchronization":
			if err := flush(); err != nil {
				return err
			}
			ready()
			row := base
			row.Type, row.At, row.ReconnectUS = "synchronized", frame.at, frame.at.Sub(started).Microseconds()
			if err := log.write(row); err != nil {
				return socketProtocolError{err.Error()}
			}
		case "event":
			if msg.Data.DeliveryTag == 0 || msg.Data.Event.ID == "" {
				return socketProtocolError{"event omitted its ID or delivery tag"}
			}
			// A cumulative ACK must never cover a delivery the worker missed.
			if task.AckMultiple && msg.Data.DeliveryTag != tag+1 {
				return socketProtocolError{"non-contiguous delivery tags in cumulative ACK mode"}
			}
			tag = msg.Data.DeliveryTag
			count++
			for _, item := range msg.Data.Event.Payload {
				if item.RunID == task.RunID {
					row := base
					row.Type, row.Event, row.At = "delivery", msg.Data.Event.ID, frame.at
					row.ReconnectUS = frame.at.Sub(started).Microseconds()
					deliveries = append(deliveries, row)
					break
				}
			}
			if !task.AckMultiple || count >= maxAckBatchSize {
				if ackDelay > 0 {
					// Time spent waiting for an earlier ACK counts toward this delay.
					if remaining := time.Until(frame.at.Add(ackDelay)); remaining > 0 {
						wait := time.NewTimer(remaining)
						select {
						case <-wait.C:
						case <-ctx.Done():
							wait.Stop()
						}
					}
				}
				if err := flush(); err != nil {
					return err
				}
			} else if count == 1 {
				if timer == nil {
					timer = time.NewTimer(batchWait)
				} else {
					timer.Reset(batchWait)
				}
				deadline = timer.C
			}
		case "notifications_missed":
			return socketProtocolError{"Cannon reported notifications_missed"}
		default:
			return socketProtocolError{fmt.Sprintf("unexpected fan-in frame type %q", msg.Type)}
		}
	}
}
