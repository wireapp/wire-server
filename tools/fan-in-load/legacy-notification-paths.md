# Legacy notification paths

The legacy notification system uses Gundeck's **per-user Cassandra inbox** for
durable catch-up and Cannon's **`/await` WebSocket** for live events. The
publishing service supplies a list of users and optional client IDs.
Gundeck writes inbox entries, then tries live delivery and native push.
This reference covers the Cassandra-backed legacy APIs.

```mermaid
flowchart LR
    Origin["Brig, Galley, or another event source"]
    Gundeck["Gundeck"]
    Inbox[("Cassandra<br/>Per-user notification inbox")]
    Presence[("Redis<br/>Presence records")]
    Cannon["Cannon"]
    SNS["SNS / mobile push service"]
    Client["Client"]

    Origin -->|POST /i/push/v2 with recipients| Gundeck
    Gundeck -->|Write persistent inbox entries| Inbox
    Client -->|Open /await WebSocket| Cannon
    Cannon -->|Register presence via Gundeck| Presence
    Gundeck -->|Lookup live connections| Presence
    Gundeck -->|HTTP /i/bulkpush with payload| Cannon
    Cannon -->|Send notification frame| Client
    Gundeck -->|Send a notice to eligible devices| SNS
    SNS -->|Notice with notification ID| Client
    Client -->|GET /notifications with saved cursor| Gundeck
    Inbox -->|Return retained events| Gundeck
```

## Find a path

| Scenario | Follow |
| --- | --- |
| A server event is created and a client is online | [Publish and deliver online](#publish-and-deliver-online) |
| A device is offline, or Cannon reports the socket gone | [Native push and REST catch-up](#native-push-and-rest-catch-up) |
| A client reconnects or its saved notification ID has expired | [Recover from a gap](#recover-from-a-gap) |
| The event is transient | [Transient events](#transient-events) |
| A new member joins a large team | [The team member-join queue](#the-team-member-join-queue) |

## Publish and deliver online

The producer knows the affected users. For a conversation event, Galley
constructs the recipients from the relevant members and clients. The push
envelope can address all of a user's clients or an explicit subset.
Gundeck allocates a time-based notification ID and writes durable events
before starting live delivery in the background.
[Notification subsystem](../../libs/wire-subsystems/src/Wire/NotificationSubsystem/Interpreter.hs) · [Gundeck API client](../../libs/wire-subsystems/src/Wire/GundeckAPIAccess.hs) · [Gundeck delivery](../../services/gundeck/src/Gundeck/Push.hs)

```mermaid
sequenceDiagram
    participant P as Publishing service
    participant G as Gundeck
    participant D as Cassandra inbox
    participant S as Redis Presence
    participant C as Cannon
    participant R as Client

    R->>C: Open /await with a connection ID and optional client ID
    C->>C: Register the socket under user and connection
    C->>G: POST /i/presences with the Cannon address
    G->>S: Store presence
    P->>G: POST /i/push/v2 with payload and explicit recipients
    G->>G: Allocate notification ID
    opt Persistent event
        G->>D: Write one TTL inbox row per target user
    end
    G-->>P: 204 while live delivery proceeds in background
    G->>S: Lookup each target user's present connections
    G->>G: Filter and group connections by Cannon instance
    G->>C: POST /i/bulkpush with notifications and target connections
    C-->>R: Send notification ID and payload over WebSocket
    C-->>G: Report successful or gone sockets
```

- **Storage fan-out.** A single target gets an inline payload in its
  `notifications` row. For multiple target users, Gundeck writes the
  payload once in `notification_payload` and writes a reference in each
  user's inbox row. Each inbox row carries the allowed client IDs and a
  TTL. The number of inbox writes grows with the recipient list.
  [Inbox writes](../../services/gundeck/src/Gundeck/Notification/Data.hs)
- **Live fan-out.** Gundeck uses Redis presences to find each Cannon
  instance. It filters recipient clients and skips the originating
  connection when identified. Cannon looks up the local socket by user
  and connection and writes the supplied payload. The bulk HTTP response
  describes Cannon's send result. The legacy client keeps its last
  processed notification ID locally.
  [Cannon presence registration](../../services/cannon/src/Cannon/WS.hs) · [HTTP bulk delivery](../../services/gundeck/src/Gundeck/Push/Websocket.hs) · [Cannon handler](../../services/cannon/src/Cannon/API/Internal.hs)

## Native push and REST catch-up

After the WebSocket attempt, Gundeck can send native push notices to
eligible clients it did not already reach through WebSocket. Eligibility
depends on the registered push token, addressed client IDs, origin rules,
and whether the push permits native delivery. The notice carries the
notification ID. The client can fetch the event or catch up using its
local cursor. The durable inbox still supports catch-up when no native
push is available.
[Push eligibility](../../services/gundeck/src/Gundeck/Push.hs) · [SNS publish](../../services/gundeck/src/Gundeck/Push/Native.hs) · [Notice payload](../../services/gundeck/src/Gundeck/Push/Native/Serialise.hs)

```mermaid
sequenceDiagram
    participant G as Gundeck
    participant S as SNS / mobile push
    participant R as Client
    participant D as Cassandra inbox
    participant C as Cannon

    Note over G,D: The persistent event was already written to the user's inbox
    opt Eligible device with a native push token
        G->>S: Publish notice with notification ID
        S-->>R: Deliver notice
    end
    Note over R: Client resumes or decides to catch up
    R->>G: GET /notifications with since and optional client ID
    G->>D: Read this user's inbox after the saved ID
    D-->>G: Eligible ordered page and any payload references
    G-->>R: Events and has_more
    R->>R: Process events and advance the local cursor
    opt Reestablish live delivery
        R->>C: Open /await
    end
```

Opening `/await` registers a live socket. Catch-up is a separate REST
request to Gundeck. The client supplies its most recent processed ID as
`since` and pages until `has_more` is false. It can also fetch
`GET /notifications/{id}` or `GET /notifications/last`, both with an
optional client filter.
[Legacy REST routes](../../libs/wire-api/src/Wire/API/Routes/Public/Gundeck.hs) · [Cannon WebSocket setup](../../services/cannon/src/Cannon/App.hs)

## Recover from a gap

When a supplied `since` ID is missing from the retained user inbox,
`GET /notifications` signals a gap. API v3 and later return 404
`not-found`. The older v2 response can return the available
page with status 404. The client can then recover its application state
and establish a new notification cursor.
[REST gap handling](../../services/gundeck/src/Gundeck/API/Public.hs)

## Transient events

Gundeck skips the inbox write for a transient event and attempts WebSocket
delivery to matching live connections. The native fallback skips these
events. A disconnected client has no durable copy to fetch after
reconnecting.
[Legacy push implementation](../../services/gundeck/src/Gundeck/Push.hs)

## The team member-join queue

Galley also maintains a **separate Cassandra queue by team**
(`team_notifications`). This handles `member-join` at large team sizes
without writing a Gundeck inbox row for every member.

```mermaid
flowchart LR
    Join["A member joins a team"]
    Galley["Galley"]
    Queue[("Cassandra<br/>Team member-join queue")]
    Gundeck["Gundeck"]
    Cannon["Cannon"]
    Member["Team member"]

    Join --> Galley
    Galley -->|Store one join event for the team| Queue
    Galley -->|Transient push to selected recipients| Gundeck
    Gundeck -->|Live HTTP bulk push| Cannon
    Cannon -->|WebSocket event| Member
    Member -->|GET /teams/notifications| Galley
    Queue -->|Page of team join events| Galley
    Galley -->|Return the page| Member
```

Galley adds one join event to the team queue and separately sends a
transient real-time notification to selected recipients, including the
joining user, admins, and apps. To read the queue, team members call
`GET /teams/notifications`. Galley looks up the caller's team and reads
its queue. Entries have a 28-day TTL. The response includes `since`
when that entry still exists and returns 200 with retained data if the
cursor has expired.
[Team-member creation](../../services/galley/src/Galley/API/Teams.hs) · [Team queue API](../../libs/wire-api/src/Wire/API/Routes/Public/Galley/TeamNotification.hs) · [Cassandra team store](../../libs/wire-subsystems/src/Wire/TeamNotificationStore/Cassandra.hs)

[Notification fan-in path reference](notification-paths.md)
