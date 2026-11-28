# Notification fan-in paths

The fan-in design stores a persistent team or MLS epoch notification once
in the addressed stream. Cannon brings the streams a device can read together
on its WebSocket. PostgreSQL holds the events and durable acknowledgement
positions. A wake-up tells Cannon that there may be more events to read.

The overview follows the approved RFC. Dotted arrows show planned wiring.
Solid arrows show paths exercised by the current implementation.
[Notification fan-in RFC](https://wearezeta.atlassian.net/wiki/spaces/PAD/pages/2774597689/2026-04-14+RFC+Notification+fan-in)

```mermaid
flowchart LR
    Origin["Brig, Galley, or another event source"]
    Driver["Load driver or integration test"]
    Gundeck["Gundeck"]
    DB[("Fan-in PostgreSQL")]
    Jobs["RabbitMQ background jobs"]
    Worker["Notification worker"]
    Presence["Presence API"]
    Cannon["Cannon"]
    SNS["SNS native push"]
    Client["Client"]

    Origin -.->|Publish an event to a stream| Gundeck
    Driver -->|POST /i/fan-in/push| Gundeck
    Gundeck -->|Store events and update stream heads| DB
    Gundeck -.->|Schedule recipient resolution| Jobs
    Jobs -.-> Worker
    Worker -.->|Find connected clients by Cannon instance| Presence
    Cannon -.->|Register live fan-in connections| Presence
    Worker -.->|One wake-up per relevant instance| Cannon
    Worker -.->|Notify eligible mobile clients| SNS
    SNS -.->|Something new is available| Client
    Driver -->|Explicit POST /i/fan-in wake-up| Cannon
    Cannon <-->|Read streams and write ack cursors| DB
    Cannon <-->|/v20/events WebSocket| Client
```

## Find a path

| Scenario | Follow |
| --- | --- |
| A notification is created for a team or an MLS conversation | [Publish and wake a connected client](#publish-and-wake-a-connected-client) and [Choose the stream](#choose-the-stream) |
| The client was disconnected or lost its socket | [Reconnect and catch up](#reconnect-and-catch-up) |
| The client acks an event, or receives it again | [Delivery tags and durable acknowledgements](#delivery-tags-and-durable-acknowledgements) |
| The client was offline long enough for its cursor to expire | [Recover after a retention gap](#recover-after-a-retention-gap) |
| A transient event or a legacy client takes a different path | [Transient events and legacy delivery](#transient-events-and-legacy-delivery) |

## Publish and wake a connected client

For example, a team event targets its team ID. Gundeck appends one event to
the team stream even when that team has many devices. For a persistent
notification, Cannon uses the wake-up to resume incremental sync, reading
the backlog from PostgreSQL. The read can deliver earlier pending events as
well as the one that prompted the wake-up.

```mermaid
sequenceDiagram
    participant P as Publisher
    participant G as Gundeck
    participant D as Fan-in PostgreSQL
    participant W as Background worker
    participant C as Cannon instance
    participant R as Connected client

    Note over P,G: The load driver publishes directly. Brig and Galley wiring is pending.
    P->>G: POST /i/fan-in/push with UUIDv7, payload, and target
    G->>G: Validate persistent event and choose stream
    G->>D: Append event and advance last notification ID
    G-->>P: 204 after persistence
    alt RFC wake-up path
        G--)W: Schedule background job via RabbitMQ
        W->>W: Resolve target devices and group by Presence
        W->>C: Notify relevant sessions on this instance
    else Load test path
        P->>C: POST /i/fan-in with recipients and push envelope
    end
    C->>C: Mark matching local sessions ready for a backlog read
    C->>D: Read eligible streams after the session cursors
    D-->>C: Ordered pages within each stream
    C-->>R: event with notification ID, payload, and delivery tag
    R->>C: ack with delivery tag
    C->>D: Advance acknowledged prefix for that stream
```

In the RFC, the background worker also sends low-latency SNS hints to devices
with native push tokens. A device can respond by reconnecting and resuming its
WebSocket. In the current load test, the driver supplies the recipients and
calls the same Cannon instance that holds the sockets. Fan-in sessions
currently use Cannon's local registry. Background scheduling, fan-in Presence,
and SNS integration remain to be wired. [RFC wake-up design](https://wearezeta.atlassian.net/wiki/spaces/PAD/pages/2774597689/2026-04-14+RFC+Notification+fan-in#Logic-for-the-background-job) · [Load-driver publish](traffic.go) · [Cannon socket adapter](../../services/cannon/src/Cannon/NotificationFanIn.hs)

## Choose the stream

| Target | Event table and key | Cannon delivery eligibility |
| --- | --- | --- |
| User | `user_notifications`, user ID | The authenticated user |
| Specific clients | `client_notifications`, user ID and client ID | The addressed device, owned by the authenticated user |
| Team | `team_notifications`, team ID | Current team membership |
| MLS conversation epoch | `epoch_notifications`, group ID and epoch | Device membership in that epoch |
| Local connection | `local_connection_notifications`, author user ID | A mutually accepted local connection to the author |
| Remote connection | `remote_connection_notifications`, author domain and user ID | Storage exists. Delivery awaits reverse authorization over federation. |

For an MLS epoch, the membership update goes through
`PUT /i/fan-in/membership`. It records the new device set and archives the
superseded membership so a device can catch up on epochs it used to belong
to. The load driver seeds synthetic memberships through that endpoint.
Galley calling it when processing MLS commits is planned. Team and local
connection access is checked again during delivery, so a removed member or
blocked connection loses access to that shared stream. [Ingestion](../../services/gundeck/src/Gundeck/NotificationFanIn/Ingestion.hs) · [Stream selection](../../libs/wire-subsystems/src/Wire/FanInDeliverySubsystem/Interpreter.hs) · [Eligibility RPCs](../../libs/wire-subsystems/src/Wire/FanInDeliveryAccess/Rpc.hs)

## Reconnect and catch up

An offline client's event is already in the same stream as an online
client's event. The client can reconnect to any Cannon instance sharing
the database. The benchmark triggers that reconnect manually.

```mermaid
sequenceDiagram
    participant R as Reconnecting client
    participant C as Cannon
    participant B as Brig and Galley
    participant D as Fan-in PostgreSQL

    R->>C: Open GET /v20/events with optional client ID
    C->>B: Check owned devices, teams, and accepted connections
    C->>D: Resolve epoch membership and read stream heads and acks
    opt First access to a stream
        C->>D: Initialize the cursor at its head or an empty-stream boundary
    end
    alt Any eligible stream has a gap in retained history
        C-->>R: notifications_missed
        R->>R: Perform full client sync
        R->>C: ack_full_sync
        C->>D: Advance to current stream heads
        C-->>R: Resume incremental delivery
    else All eligible cursors can resume
        C->>D: Fetch retained events after each ack cursor
        D-->>C: Pending events in stream order
        C-->>R: Deliver pending events, replaying unacknowledged ones
        C-->>R: synchronization when backlog is drained
    end
```

Cursor initialization applies per stream. The current wire protocol sends one
session-level `notifications_missed` frame if it detects a gap in any
eligible stream. A first connection with no saved cursor starts at the
current head, so a reconnect test first establishes the device's cursors
before publishing offline events. The RFC also calls for initializing
cursors on client creation, team join, and connection acceptance. Those
hooks are pending in the current implementation. [Delivery interpreter](../../libs/wire-subsystems/src/Wire/FanInDeliverySubsystem/Interpreter.hs) · [Mixed-stream reconnect test](../../integration/test/Test/FanInNotifications.hs)

## Delivery tags and durable acknowledgements

- An event's `id` is stable. Its `delivery_tag` is assigned by the current
  WebSocket session and maps back to a stream and event ID.
- The client can ack a tag individually or send `multiple: true` to ack
  through that tag. Cannon persists only the contiguous acknowledged prefix
  within each stream, even when messages from separate streams interleave.
- On reconnect, Cannon uses PostgreSQL acknowledgement positions.
  A delivery whose acknowledgement was never persisted can replay. The
  `synchronization` message carries no delivery tag and needs no ack.
- Ordering is per stream. A client can receive a conversation event before
  an older team event.

[Cannon client API](../../libs/wire-api/src/Wire/API/Routes/Public/Cannon.hs) · [Acknowledgement handling](../../libs/wire-subsystems/src/Wire/FanInDeliverySubsystem/Interpreter.hs)

## Recover after a retention gap

Daily `pg_partman` partitions expire events and superseded epoch membership
under the current 28-day policy. A stream's last published ID outlives
its event rows. Cannon compares the cursor with that head, then checks
whether the cursor's event or empty-stream boundary is still retained.
If it detects a gap, the full-sync branch above lets the client resume from
current heads after it has recovered application state. [PostgreSQL schema](../../services/gundeck/postgres-migrations/20261116120000-fan-in-schema.sql) · [Gap detection](../../libs/wire-subsystems/src/Wire/FanInDeliverySubsystem/Interpreter.hs)

## Transient events and legacy delivery

- **Transient events.** The RFC's worker forwards the payload to Cannon for
  currently connected recipients. Cannon has a direct transient branch.
  Gundeck currently rejects transient fan-in ingestion, so the full publish
  path is pending.
- **Legacy clients.** The RFC calls for coexistence with legacy WebSocket
  and REST APIs and proposes a cursor migration endpoint. The current
  fan-in slice serves `/v20/events` alongside the existing legacy paths.
  Legacy migration is deferred. The RabbitMQ jobs in the RFC carry work
  to notify devices and Cannon instances. Persistent `/events` payloads
  come from the shared PostgreSQL streams.

[RFC migration](https://wearezeta.atlassian.net/wiki/spaces/PAD/pages/2774597689/2026-04-14+RFC+Notification+fan-in#Migration) · [Gundeck publish validation](../../libs/wire-subsystems/src/Wire/FanInNotificationSubsystem/Interpreter.hs)
