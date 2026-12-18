<a id="user-searchability"></a>

# User Searchability

This page explains which users a Wire user can find with the user search, and which settings control the result. The first part covers searches on the same backend. The second part covers searches on federated backends.

## Terms

- **Searcher**: the user who types the query.
- **Target**: a user who can appear in the result.
- **Exact-handle search**: the query is exactly the handle of the target. The query `mc` finds `@mc`, but not `@mccaine`. The result contains zero or one user.
- **Full-text search**: the query matches the beginning of a word in the display name or the handle of the target. The query `mar` finds `Marco C`, `Dr. Marina` and `@marek`, but not `Omar` or `@amaro`.
- **Outbound setting**: a setting that controls whom a searcher can find.
- **Inbound setting**: a setting that controls who can find a target.

Clients search with one endpoint, `GET /search/contacts`. For each query, the backend runs an exact-handle search and a full-text search, and returns the combined result. The settings on this page change which users the backend returns. Clients do not need to know the settings.

## Settings at a glance

| Setting | Direction | Applies to | Where to set it | Values |
|---|---|---|---|---|
| Team role | Who can search | One user | Team member API, SCIM `roles`, team invitation | `owner`, `admin` and `member` can search. `partner` cannot search. |
| `setSearchSameTeamOnly` | Outbound | Whole backend | brig configuration | `false` (default), `true` |
| Team search visibility | Outbound | One team | `PUT /teams/{tid}/search-visibility` | `standard` (default), `no-name-outside-team` |
| `searchVisibility` team feature | Allows a team admin to change the team search visibility | One team | Team feature API. Instance default: galley configuration key `teamSearchVisibility` | `enabled`, `disabled` (default). `lockStatus`: `unlocked` (default), `locked` |
| `searchVisibilityInbound` team feature | Inbound | One team | Team feature API. Instance default: galley configuration | `disabled` (default), `enabled`. `config.visibility`: `handle-and-name` (default), `handle-only`, `none`. `lockStatus`: `unlocked` (default), `locked` |
| Per-user searchability | Inbound | One team member | `POST /users/{uid}/searchable` | `true` (default), `false` |
| `search_policy` | Inbound, federated searches only | One remote backend | brig federation configuration | `no_search`, `exact_handle_search`, `full_search` |

#### NOTE
The team search visibility and the `searchVisibility` team feature are two different settings. The team search visibility is the value that restricts the search (`standard` or `no-name-outside-team`). The `searchVisibility` team feature only decides whether a team admin is allowed to change that value.

## Who can search

A team member can search if the team role allows it. The roles `owner`, `admin` and `member` allow search. The role `partner` (External Partner) does not allow search: `GET /search/contacts` returns HTTP 403 to a partner. This applies to searches on the same backend and to federated searches. The permission to search is part of the role. To remove it from one user, change the role of that user to `partner`.

A user who is not a member of a team can always search. The results for such a user are different. Refer to [Outcomes on the same backend](#outcomes-on-the-same-backend).

<a id="whom-a-searcher-can-find-outbound"></a>

## Whom a searcher can find (outbound)

### Team search visibility

A team admin or owner sets the team search visibility. The value applies to all members of the team when they search.

```default
GET /teams/{tid}/search-visibility
PUT /teams/{tid}/search-visibility

{"search_visibility": "no-name-outside-team"}
```

- `standard`: full-text search finds members of the own team, users who are not members of a team, and members of other teams that allow inbound search (refer to [`searchVisibilityInbound`](#searchvisibilityinbound-team-feature)).
- `no-name-outside-team`: full-text search finds members of the own team only.

The team search visibility does not change the exact-handle search. With both values, a searcher finds users of other teams by their exact handle, unless the `searchVisibilityInbound` team feature of the target's team has the visibility `none` (refer to [`searchVisibilityInbound`](#searchvisibilityinbound-team-feature)).

A team admin can change the team search visibility only if the `searchVisibility` team feature is enabled for the team. If the feature is disabled, the `PUT` request fails with HTTP 403 and the error label `team-search-visibility-not-enabled`. When the feature is disabled for a team, the team search visibility of that team is reset to `standard`.

If the `searchVisibility` team feature is locked for the team (per team, or via the instance-wide default), the `PUT` request fails with HTTP 409 and the error label `feature-locked`, and the value does not change. The lock is the operator's way to make the value tamper-proof against team admins. The internal endpoint `PUT /i/teams/{tid}/search-visibility` ignores the lock: an operator can still set the value of a locked team, as long as the feature is enabled. Refer to [Locking the search features](#locking-the-search-features).

A team admin enables the feature for the team with the team feature API:

```default
PUT /teams/{tid}/features/searchVisibility

{"status": "enabled"}
```

The default of the `searchVisibility` team feature for all teams is set in the galley configuration with the key `teamSearchVisibility`. Both the historic string values and the object format work (the object format can also lock the feature instance-wide):

```yaml
galley:
  config:
    settings:
      featureFlags:
        teamSearchVisibility: disabled-by-default # or enabled-by-default
        # or, in the object format:
        # teamSearchVisibility:
        #   defaults:
        #     status: enabled # or disabled
        #     lockStatus: unlocked # optional, "unlocked" or "locked"
```

This configuration key sets the default of the `searchVisibility` team feature. It does not set a default team search visibility. The default team search visibility is always `standard`. A missing `lockStatus` is `unlocked`. Teams without their own lock status inherit the lock from these defaults; refer to [Locking the search features](#locking-the-search-features) for which teams that are.

### Backend-wide restriction: `setSearchSameTeamOnly`

If `setSearchSameTeamOnly` is `true`, each searcher on the backend finds only members of the own team. This applies to the exact-handle search and to the full-text search. A searcher who is not a member of a team finds only other users who are not members of a team.

The setting overrides the team search visibility of all teams. The backend applies it when it runs the search. It does not change the stored team search visibility of any team. If the setting is changed back to `false`, the team search visibility of each team applies again.

`setSearchSameTeamOnly` is stricter than `no-name-outside-team`. It also restricts the exact-handle search and the handle lookup (refer to [Handle lookup](#handle-lookup)).

To change the setting, edit the `values.yaml.gotmpl` file of the wire-server chart:

```yaml
brig:
  # ...
  config:
    # ...
    optSettings:
      # ...
      setSearchSameTeamOnly: true
```

## Who can find a user (inbound)

<a id="searchvisibilityinbound-team-feature"></a>

### `searchVisibilityInbound` team feature

The `searchVisibilityInbound` team feature controls how visible the members of a team are to users outside the team. The status and the optional `config.visibility` together give the **effective visibility** of the team:

| `status` | `config.visibility` | Effective visibility |
|---|---|---|
| `disabled` (default) | Ignored | `handle-only` |
| `enabled` | `handle-and-name` (default, also if `config` is missing) | `handle-and-name` |
| `enabled` | `handle-only` | `handle-only` |
| `enabled` | `none` | `none` |

The effective visibility has these results:

- `handle-and-name`: members of other teams find the members of this team with full-text search, if the outbound settings of the searcher allow it, and with the exact-handle search.
- `handle-only`: only members of the same team find the members of this team with full-text search. Users outside the team still find them with the exact-handle search and the handle lookup endpoints. This is the historic behavior of `disabled`.
- `none`: only members of the same team find the members of this team, with full-text search, with the exact-handle search and with the handle lookup endpoints (refer to [Handle lookup](#handle-lookup)). Users outside the team cannot resolve a handle of a member of this team to a user. The handle availability checks still report the handle as in use, because handles are unique across all teams (refer to [Handle lookup](#handle-lookup)).

`handle-and-name` and `handle-only` only change the full-text search. `none` also changes the exact-handle search and the handle lookup endpoints. Members of the same team always find each other.

The feature is inbound only: it controls who finds the members of the team, not whom the members of the team find. A member of a team with `none` still finds users outside the team, as the outbound settings of the searcher allow (refer to [Whom a searcher can find (outbound)](#whom-a-searcher-can-find-outbound)). This applies to searches on the same backend and to federated searches.

A team admin sets the value for the team with the team feature API. `config` is optional. If `config` is missing, the visibility is `handle-and-name`:

```default
PUT /teams/{tid}/features/searchVisibilityInbound

{"status": "enabled"}
{"status": "enabled", "config": {"visibility": "none"}}
```

#### WARNING
A `PUT` without `config` does not keep the stored visibility: it sets the visibility to `handle-and-name`. For example, if a team has `none` and a client that does not know `config` sends `{"status": "enabled"}`, the members of the team become visible to other teams again. Always send `config` with `PUT`. The internal `PATCH /i/teams/{tid}/features/searchVisibilityInbound` keeps the stored `config` if the request has no `config`.

`GET /teams/{tid}/features/searchVisibilityInbound` always returns `config`, also for teams that never set it:

```default
{"status": "enabled", "lockStatus": "unlocked", "config": {"visibility": "handle-and-name"}, "ttl": "unlimited"}
```

The default for all teams is set in the galley configuration:

```yaml
galley:
  config:
    settings:
      featureFlags:
        searchVisibilityInbound:
          defaults:
            status: enabled # or "disabled" (default is "disabled")
            lockStatus: unlocked # or "locked"
            config: # optional
              visibility: handle-and-name # or "handle-only", "none"
```

A missing `lockStatus` is `unlocked`. With `lockStatus: locked`, teams without their own lock status inherit the lock, and team admins cannot change the feature (HTTP 409 `feature-locked`). Refer to [Locking the search features](#locking-the-search-features).

#### NOTE
For the full-text search, the backend stores the value with each user in the search index: whether the effective visibility is `handle-and-name` or not. A change of the default in the galley configuration does not update users that already exist. To apply a value to the existing members of a team, set the value for that team with the team feature API or the internal API. Each such request updates the search index entries of all members of the team.

An operator can read and set the value for a team with the internal galley API. Forward a local port to a galley pod:

```sh
kubectl -n wire get pods   # find the name of a galley pod
kubectl port-forward -n wire <galley-pod> 9000:8080
```

In a second terminal, read the current value:

```sh
curl -XGET http://localhost:9000/i/teams/<team-id>/features/searchVisibilityInbound
# {"lockStatus":"unlocked","status":"disabled"}
```

Set the value:

```sh
curl -XPUT -H 'Content-Type: application/json' -d '{"status": "enabled"}' \
  http://localhost:9000/i/teams/<team-id>/features/searchVisibilityInbound

# or, to hide the team completely from other teams:
curl -XPUT -H 'Content-Type: application/json' \
  -d '{"status": "enabled", "config": {"visibility": "none"}}' \
  http://localhost:9000/i/teams/<team-id>/features/searchVisibilityInbound
```

The handle checks for `none` do not use the search index: the backend reads the feature from galley for each request. A change to or from `none` applies to the exact-handle search and to the handle lookup endpoints immediately.

The team ID is a UUID, for example `dcbedf9a-af2a-4f43-9fd5-525953a919e1`. The team settings app shows it.

<a id="locking-the-search-features"></a>

### Locking the search features

Both search features support a lock. The lock is only relevant for team admins: it stops them from changing the feature (or the team search visibility value) for their team. The operator changes a locked team with the internal `PATCH /i/teams/{tid}/features/{feature}` endpoint (feature status and lock) and the internal `PUT /i/teams/{tid}/search-visibility` endpoint (team search visibility value). Both ignore the lock. On a locked team, a `status` sent with `PATCH` is stored, but only takes effect after the team is unlocked: while locked, the team gets the status of the instance-wide default. The internal `PUT /i/teams/{tid}/features/{feature}` endpoint does check the lock: on a locked team it responds with HTTP 409 `feature-locked`.

| Setting | Effect of the lock on team admins |
|---|---|
| `searchVisibility` locked | `PUT /teams/{tid}/search-visibility` responds with HTTP 409 `feature-locked`; the team search visibility value does not change. |
| `searchVisibilityInbound` locked | `PUT /teams/{tid}/features/searchVisibilityInbound` responds with HTTP 409 `feature-locked`. |

An operator sets the lock in one of two ways:

- Per team, with the internal feature API. The `PATCH` endpoint applies the lock without checking it, so it also works on a team that is already locked:

  ```sh
  curl -XPATCH -H 'Content-Type: application/json' \
    -d '{"lockStatus": "locked"}' \
    http://localhost:9000/i/teams/<team-id>/features/searchVisibility
  ```

  While a team is locked, it gets the status (and configuration) of the instance-wide default, not its own status. With the default `disabled-by-default`, a per-team lock therefore results in a disabled, locked feature, even if the `PATCH` request sets `"status": "enabled"`. To give teams an enabled, locked feature, set the instance-wide default (below).

  To unlock a team, send `{"lockStatus": "unlocked"}`. A per-team setting overrides the instance-wide default, so this also works when the lock comes from the galley configuration. After the unlock, the team uses its own status again, and team admins can change the feature. You can unlock and enable in one request: `{"lockStatus": "unlocked", "status": "enabled"}`.

  Locking or unlocking a team with `PATCH` applies the side effects of the resulting status: for `searchVisibilityInbound`, the backend updates the search index entries of all members of the team; for `searchVisibility`, a resulting `disabled` status resets the team search visibility to `standard`. The previous team search visibility is not restored after an unlock: set it again with `PUT /teams/{tid}/search-visibility` or the internal endpoint.

  The backend stores the new feature status before it applies these side effects. If the request fails (for example, because brig is not reachable), the status may already be stored: repeat the request.

- Instance-wide, with the galley configuration. Every team without its own lock status inherits the lock from these defaults (and, while locked, also the status):

  ```yaml
  galley:
    config:
      settings:
        featureFlags:
          teamSearchVisibility:
            defaults:
              status: enabled
              lockStatus: locked
          searchVisibilityInbound:
            defaults:
              status: enabled
              lockStatus: locked
  ```

  The historic string values (`enabled-by-default`, `disabled-by-default`) and existing configurations keep working; they behave as `unlocked`.

  **Teams that already have their own lock status do not inherit the lock.** The backend stores a lock status for a team whenever the feature is set for that team with a `PUT` request (public or internal, for example when a team admin enabled the feature) or with a `PATCH` request that contains `lockStatus`. Such a team keeps its own lock status (usually `unlocked`) after you lock the defaults. To lock these teams, send `{"lockStatus": "locked"}` with the internal `PATCH` endpoint for each of them.

  **A change of the defaults does not apply side effects to existing teams.** The backend applies the side effects of a status change (search index update, reset of the team search visibility) only when the status is set with a request to the API, not when the defaults in the galley configuration change. After you change the defaults:

  - `searchVisibilityInbound`: the search index entries of existing users keep the previous status (refer to the note in the `searchVisibilityInbound` section).
  - `searchVisibility`: if the status changes from enabled to disabled, teams that set the team search visibility to `no-name-outside-team` keep this value, and a reindex does not change it.

  To apply the new status to an existing team, send it with the internal `PATCH` endpoint, for example `{"status": "disabled"}`. This also stores the status for the team.

An operator can still change the team search visibility value of a locked team with the internal endpoint (the feature must be enabled):

```sh
curl -XPUT -H 'Content-Type: application/json' \
  -d '{"search_visibility": "no-name-outside-team"}' \
  http://localhost:9000/i/teams/<team-id>/search-visibility
```

#### Example: client teams that only search inside their own team

A support team can search all users by name, while each client team only finds its own members by name. Admins of the client teams cannot revert any of it.

1. Set the instance-wide defaults of `searchVisibility` and `searchVisibilityInbound` to `status: enabled` and `lockStatus: locked` (see above).
2. For each existing client team, send `{"status": "enabled", "lockStatus": "locked"}` with the internal `PATCH` endpoint for both features. This locks teams that already have their own lock status. For `searchVisibilityInbound`, it also updates the search index entries of the existing members of the team (see the note in the `searchVisibilityInbound` section).
3. For each client team, set the team search visibility to `no-name-outside-team` with the internal `PUT /i/teams/{tid}/search-visibility` endpoint.

The support team keeps the team search visibility `standard`, so its members find the client teams by name.

### Per-user searchability

A team admin or owner can hide one member of the team from the search:

```default
POST /users/{uid}/searchable

{"set_searchable": false}
```

This endpoint is available from API version 12. It applies only to users who are members of a team.

If per-user searchability is `false`, `GET /search/contacts` does not return the user to any searcher. This includes members of the same team, and it applies to the exact-handle search and to the full-text search. Team admins still see the user in the team member list (`GET /teams/{tid}/search`, with the optional filter `searchable=false`).

The `stealthUsers` team feature tells clients whether to offer this option. The endpoint itself does not check the feature.

<a id="outcomes-on-the-same-backend"></a>

## Outcomes on the same backend

User `uA` searches for user `uB`. The table assumes that the role of `uA` allows search. The `searchVisibilityInbound` column shows the effective visibility of `uB`'s team (refer to [`searchVisibilityInbound`](#searchvisibilityinbound-team-feature)). The `searchVisibilityInbound` team feature of `uA`'s team is irrelevant for all rows.

| Searcher `uA` | Target `uB` | `setSearchSameTeamOnly` | Team search visibility of `uA`'s team | `searchVisibilityInbound` of `uB`'s team | Exact-handle search | Full-text search |
|---|---|---|---|---|---|---|
| **Same team** | | | | | | |
| In team `tA` | In team `tA` | Irrelevant | Irrelevant | Irrelevant | Found | Found |
| **Per-user searchability `false`** | | | | | | |
| Any | Per-user searchability `false`, in any team | Irrelevant | Irrelevant | Irrelevant | Not found | Not found |
| **Target in another team** | | | | | | |
| In team `tA` | In team `tB` | `false` | `standard` | `handle-and-name` | Found | Found |
| In team `tA` | In team `tB` | `false` | `standard` | `handle-only` | Found | Not found |
| In team `tA` | In team `tB` | `false` | `no-name-outside-team` | Not `none` | Found | Not found |
| In team `tA` | In team `tB` | `false` | Irrelevant | `none` | Not found | Not found |
| In team `tA` | In team `tB` | `true` | Irrelevant | Irrelevant | Not found | Not found |
| **Target not in a team** | | | | | | |
| In team `tA` | Not in a team | `false` | `standard` | Not applicable | Found | Found |
| In team `tA` | Not in a team | `false` | `no-name-outside-team` | Not applicable | Found | Not found |
| In team `tA` | Not in a team | `true` | Irrelevant | Not applicable | Not found | Not found |
| **Searcher not in a team** | | | | | | |
| Not in a team | Not in a team | Irrelevant | Not applicable | Not applicable | Found | Found |
| Not in a team | In team `tB` | `false` | Not applicable | Not `none` | Found | Not found |
| Not in a team | In team `tB` | `false` | Not applicable | `none` | Not found | Not found |
| Not in a team | In team `tB` | `true` | Not applicable | Irrelevant | Not found | Not found |

If the role of `uA` is `partner`, the search fails with HTTP 403 for all targets.

<a id="handle-lookup"></a>

## Handle lookup

These endpoints resolve a handle outside of `GET /search/contacts`.

`POST /list-users` with `qualified_handles` returns the profiles of up to four users by their handles. The profile contains the user ID. The deprecated endpoints `GET /users?handles=...`, `GET /users/by-handle/{domain}/{handle}` and `GET /users/handles/{handle}` (API versions before 2) work the same way. These endpoints do not check the team role of the searcher or the team search visibility. Two settings restrict them:

- `setSearchSameTeamOnly`: if the setting is `true` and the searcher is a member of a team, the endpoints return only members of the searcher's team.
- `searchVisibilityInbound` with the effective visibility `none`: the endpoints do not return a user of another team if the target's team has the effective visibility `none`. A user who is not a member of a team is not protected. The visibilities `handle-and-name` and `handle-only` do not restrict these endpoints. If galley does not know the target's team (for example, because the team was just deleted), the backend handles the team as if it had the effective visibility `none`. This applies to every path that honours `none`: these endpoints, the exact-handle search of `GET /search/contacts` and the federated handle lookups.

`HEAD /handles/{handle}` only tells whether a handle is in use (HTTP 200) or free (HTTP 404). `POST /handles` returns the handles of a list that are free. Before API version 7, the paths are `HEAD /users/handles/{handle}` and `POST /users/handles`. These endpoints return no user data, and no search setting applies to them: they always report a handle that is in use as in use, also if the owner's team has the effective visibility `none`. Handles are unique across all teams, so a user could not take a hidden handle anyway (`PUT /self/handle` fails with HTTP 409 `handle-exists`). These endpoints show only that a handle exists, not who owns it.

## Test a change

The backend uses a changed setting for the next search request. A change to the `searchVisibilityInbound` team feature (the status or `config.visibility`) updates the search index entries of all members of the team. The search index can need some seconds before the new value is visible in full-text search results. The handle lookups for the visibility `none` do not use the search index and apply immediately.

Clients keep a local cache of users that they already know, for example from earlier searches, connections and conversations. A client can show these users in the search UI, also when the backend does not return them. Thus a test in a client can show results that do not agree with the settings. To test a change, use one of these methods:

- Log in with a new client that has no local data, for example a private browser window with the web app.
- Send `GET /search/contacts` directly to the backend with the access token of the searcher.

## What these settings do not control

- **Search inside the own team.** Members of a team always find each other, unless the target has per-user searchability `false` or the searcher has the role `partner`.
- **Connections and conversations.** The settings on this page change only which users a search or a handle lookup returns. They do not prevent a connection request or a conversation with a user whose user ID is known.
- **The team member list for admins.** `GET /teams/{tid}/search` is available to team admins and lists all members of the team.

<a id="searching-users-on-another-federated-backend"></a>

## Searching users on another federated backend

User `uA` on backend A searches for user `uB` in team `tB` on backend B. Backend B decides which results to return:

- The `search_policy` that backend B has configured for backend A sets which kinds of search are allowed. An operator sets it with the internal brig API (refer to [Configure federation strategy (whom to federate with) in brig](configure-federation.md#configure-federation-strategy-in-brig)).
- The effective visibility of the `searchVisibilityInbound` team feature of team `tB` applies to the full-text search. The visibility `none` also applies to the exact-handle search and to the federated handle lookup (`GET /users/by-handle/{domain}/{handle}` for a remote domain).

The team role of `uA` applies: a searcher with the role `partner` cannot search. The outbound settings on backend A (`setSearchSameTeamOnly` and the team search visibility) do not apply to federated searches.

Two users on different backends are always in different teams, because a team cannot span more than one backend.

For a team to be found by full-text search from a federated backend, both conditions must be true:

- Backend B has set `search_policy` to `full_search` for backend A.
- Team `tB` has the effective visibility `handle-and-name`.

As on the same backend, only the team of the target `uB` counts. The `searchVisibilityInbound` team feature of the team of `uA` on backend A does not apply.

### Table of possible outcomes

| `search_policy` of backend B for backend A | `searchVisibilityInbound` of team `tB` | Exact-handle search | Full-text search |
|---|---|---|---|
| `no_search` | Irrelevant | Not found | Not found |
| `exact_handle_search` | Not `none` | Found | Not found |
| `full_search` | `handle-only` | Found | Not found |
| `full_search` | `handle-and-name` | Found | Found |
| `exact_handle_search` or `full_search` | `none` | Not found | Not found |

## Names in the code

This page uses the names of the API and of the configuration. The table maps them to the names in the source code.

| Name on this page | Name in the code |
|---|---|
| Permission to search | Hidden permission `SearchContacts`, derived from the team role |
| `setSearchSameTeamOnly` | `searchSameTeamOnly` (brig `Opts`, `UserSubsystemConfig`) |
| Team search visibility `standard`, `no-name-outside-team` | `TeamSearchVisibility`: `SearchVisibilityStandard`, `SearchVisibilityNoNameOutsideTeam` |
| `searchVisibility` team feature | `SearchVisibilityAvailableConfig`. Defaults in the galley configuration: `SearchVisibilityAvailableDefaults` over `LockableFeature SearchVisibilityAvailableConfig`; historic strings `enabled-by-default` / `disabled-by-default` |
| `searchVisibilityInbound` `disabled`, `enabled` | `SearchVisibilityInboundConfig`, stored in the search index as `SearchableByOwnTeam` (`searchable-by-own-team`), `SearchableByAllTeams` (`searchable-by-all-teams`). Only the effective visibility `handle-and-name` is stored as `SearchableByAllTeams` |
| `searchVisibilityInbound` `config.visibility` `none`, `handle-only`, `handle-and-name` | `InboundVisibility`: `InboundVisibilityNone`, `InboundVisibilityHandleOnly`, `InboundVisibilityHandleAndName` |
| Effective visibility | `effectiveInboundVisibility` (`Wire.API.Team.Feature`). Handle checks: `Wire.HandleVisibility` |
| Per-user searchability | User field `searchable`, request body `SetSearchable`, team feature `StealthUsersConfig` |
| `search_policy` | `FederatedUserSearchPolicy`: `NoSearch`, `ExactHandleSearch`, `FullSearch` |
