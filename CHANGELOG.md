# [2026-12-17] (Chart Release 5.40.0)

## Release notes

* **Action required for operators: back up Brig’s PostgreSQL database, even if you have not migrated any data from Cassandra.** Brig now stores SCIM invitation email reservations exclusively in PostgreSQL. There is no Cassandra copy. Make sure Brig’s PostgreSQL schema is up to date, and add this database to your regular backups and restore procedures alongside Cassandra.

  PostgreSQL outages can interrupt invitation-backed SCIM creates. Losing reservations does not delete or corrupt existing Cassandra-backed accounts or invitations. Later SCIM creates can produce duplicate invitations, email addresses, and pending accounts, but not a second activated account for that address. Duplicate invitations can be revoked or left to expire.

  Brig runs a new background job that removes expired reservations. It runs as often as the pending-account cleanup, configured by `brig.config.optSettings.setExpiredUserCleanupTimeout` (default: 24 hours).

  Brig and spar can be upgraded in any order. Until both run the new version, two concurrent SCIM creates of users without SAML (email invitations) that use the same handle can both send an invitation, as before this release. (#5762)
* nginz now accepts request bodies up to 4 MB on `/mls/key-packages`, because a batch of 100 ML-DSA key packages is larger than the 512 KB default. (#5738)
* Galley accepts optional ML-DSA removal keys, `galley.secrets.mlsPrivateKeys.removal.mldsa44`, `mldsa65` and `mldsa87` in the wire-server chart, as PEM-encoded PKCS#8 private keys (seed, expanded key or both, as written by OpenSSL 3.5 or later, e.g. `openssl genpkey -algorithm ML-DSA-65`). Without them galley cannot remove clients from groups that use an ML-DSA cipher suite, and `GET /mls/public-keys` does not list ML-DSA keys. The JWK format of that endpoint never includes ML-DSA keys. (#5775)
* Do not roll back below this release once clients use the post-quantum MLS cipher suites. Older brig versions cannot read ML-DSA client keys (`mldsa44`, `mldsa65`, `mldsa87`), so client lookups for affected users fail. Older galley versions cannot read conversations or subconversations that use any cipher suite from 0x0010 to 0x0017 or 0x0020 to 0x0022, including the ones with classical signature keys. During a rolling upgrade, old instances also fail requests involving these cipher suites or signature schemes. The post-quantum suites are new in API version 20, and clients need a core-crypto version that uses the draft-07 codepoints (core-crypto releases up to 12.0.0 use 0xF001 to 0xF00B, which this release does not accept in MLS data). So neither operators (in the galley MLS feature defaults) nor team admins (in the team MLS feature config) should put them in `allowedCipherSuites` or `defaultCipherSuite` until all clients use API version 20 and such a core-crypto. (#5738 #5775)
* A Postgres data migration disables Cells on existing meeting conversations. Files already stored in Cells for these conversations are not removed. (#5776)
* The `meetingsPremium` team feature flag is restored and now gates meeting join-by-link (`invitation_links`), meeting emails (`emails_sending`), and calendar integration (`calendars_integration`) per team, bounded by the deployment license (`license_content.meetings`). It defaults to **disabled, locked, and all attributes `false`**.

  Impact on upgrade:

  - On licensed deployments, join-by-link, meeting emails, and calendar-managed meeting creation stop working for all teams until the flag is enabled (existing join links start returning `403 id-feature-error`). To keep the previous server-wide behaviour, set the galley Helm default before or with the upgrade:

    ```yaml
    settings:
      featureFlags:
        meetingsPremium:
          defaults:
            status: enabled
            lockStatus: locked
            config:
              invitation_links: true
              emails_sending: true
              calendars_integration: true
    ```

  - Because the default lock status is `locked`, team admins cannot enable the flag themselves; use Helm defaults, the internal API, or Stern.
  - Personal (non-team) users lose meeting emails and join-by-link permanently, regardless of the flag.
  - All reads are clamped against the live license; writes (`PUT`/`PATCH`) that exceed the license are rejected with `403 id-feature-error`, and a `PATCH` persists the license-clamped state. A status-only `PUT` payload resets all three attributes to `false`. (#5792)
* wire-server is moving towards PostgreSQL as its only database. As part of this effort, gundeck can now connect to PostgreSQL: the optional `gundeck.config.postgresql` setting and, when it is set, the required `gundeck.config.postgresqlPool` setting (and the `gundeck.secrets.pgPassword` secret) enable it. When `postgresql` is not set, gundeck neither connects to PostgreSQL nor runs schema migrations; the chart ships no default for it. The shared `galley.config.postgresMigration` block (also rendered into gundeck's config, where it is optional) now requires a `notifications` key (the chart's `values.yaml` ships `notifications: cassandra`; custom charts must provide it). (#5663 #5777)

## API changes

* `PUT /teams/{tid}/search-visibility` now responds with 409 `feature-locked`
  if the `searchVisibility` team feature is locked for the team. Previously
  the lock was ignored by this endpoint.

  Administration notes: team admins of locked teams lose the ability to
  change the team search visibility (they could previously use the endpoint to
  circumvent the lock). Operators can still set the value with the internal
  endpoint `PUT /i/teams/{tid}/search-visibility`. The internal endpoint still
  requires the `searchVisibility` feature to be enabled for the team (HTTP 403
  `team-search-visibility-not-enabled` otherwise). (#5781)
* Add an optional `virtual_background` asset to the self user. Set it with `PUT /self` (`null` removes it) and read it with `GET /self`. It is only visible to the user themselves. (#5779)
* Restore the `meetingsPremium` team feature flag with `invitation_links`, `emails_sending`, and `calendars_integration` attributes bounded by the deployment license, replacing the server-level license gates for join-by-link, meeting emails, and calendar integration. (#5792)

## Features

* Brig and galley accept the eleven post-quantum MLS cipher suites from draft-ietf-mls-pq-ciphersuites, under the codepoints from table 2 of draft-07 (0x0010 to 0x0017 and 0x0020 to 0x0022). They are new in API version 20: below that, the key package endpoints and commit bundles reject them as unknown. Responses are not versioned, so a conversation or team feature config that uses a post-quantum suite shows its codepoint on every API version, and federation requests accept them. The private-use codepoints 0xF001 to 0xF00B, which unreleased builds used for these suites, are rejected in MLS data; values stored with them, including in team feature configs, are read as the matching draft-07 suite. Brig and galley verify ML-DSA-44, ML-DSA-65 and ML-DSA-87 signatures on key packages and leaf nodes with crypton. Galley signs remove proposals in groups that use an ML-DSA cipher suite with the optional ML-DSA removal keys (see the release notes). (#5738 #5775)
* Meeting visibility now depends on the `meetings` feature of the meeting's owning team instead of the caller's team (`GET /meetings/list`, `GET /meetings/{domain}/{id}`). (#5743)
* Meeting emails: configurable `From:` address via brig `emailSMS.general.meeting.sender` (defaults to `emailSender`) (#5755)
* Meeting emails (invitation, update, join link changed, cancellation) are also sent to registered conversation members with a verified email; users added to a meeting conversation receive an invitation email, and users removed from it a cancellation email. Recipient addresses are compared case-insensitively. (#5766)
* The `searchVisibility` and `searchVisibilityInbound` team features can now be
  locked centrally via the galley `featureFlags` defaults:

  ```yaml
  settings:
    featureFlags:
      teamSearchVisibility:
        defaults:
          status: enabled
          lockStatus: unlocked
      searchVisibilityInbound:
        defaults:
          status: enabled
          lockStatus: unlocked
  ```

  The default remains `unlocked`, existing configurations are not affected.
  Exception: a `lockStatus` that is already present in the `searchVisibilityInbound`
  defaults was ignored so far and now takes effect.

  Teams without their own lock status inherit the lock from these defaults.
  Teams that already have their own lock status
  keep it; lock them with the internal `PATCH /i/teams/{tid}/features/{feature}`
  endpoint.

  Changing the lock status of these features with the internal
  `PATCH /i/teams/{tid}/features/{feature}` endpoint now applies the side effects
  of the resulting status: the search index is updated for
  `searchVisibilityInbound`, and the team search visibility is reset to
  `standard` when `searchVisibility` becomes disabled. Previously, these side
  effects used the team's own status and ignored the lock. (#5781)

## Bug fixes and other updates

* Fix MLS commit validation so that adding a client for an existing conversation member requires the client's registration to be verified. (#5796)
* Race conditions in scim user provisioning. (#5762)
* Adding or replacing a meeting's invited emails now returns 404 meeting-not-found, without sending emails or changing state, when the meeting's conversation is missing or its owning team has meetings disabled (removing invited emails stays possible). Updating a meeting whose conversation is missing no longer modifies the stored meeting before returning 404. (#5746)
* Updating a meeting and refreshing its join link now return 404 meeting-not-found, without writes, events or emails, when the meeting's owning team has meetings disabled, consistently with getting, listing and joining it. Deleting such a meeting stays possible for its creator. (#5748)
* Meeting conversations are no longer created with Cells (Wire Drive) enabled; existing meeting conversations are migrated to have Cells disabled. (#5776)
* Expose public api end-point for team search-visibility. (#5751)

## Documentation

* Fix the broken build instructions link in the README. (#5709)

## Internal changes

* Migration of team metadata from cassandra to postgres (#5631)
* Add a PostgreSQL implementation of the team store (teams, team members including their legal hold status, user -> team index), selected with the new required `postgresMigration.teamStore` setting in galley, brig and background-worker (`migration-to-postgresql` is rejected at startup by galley and background-worker). There is no migration of existing team data: only use a PostgreSQL setting on installations without team data in Cassandra.

  In PostgreSQL the user → team index is an index on `team_member`, and billing members / team admins are derived from the permission columns instead of being stored in their own tables (as they are in Cassandra). The team store setting rendered by the helm templates maps `migration-to-postgresql` to `cassandra`. (#5631)
* Brig can store OAuth authorization codes in PostgreSQL (`oauth_auth_code` table), selected by `postgresMigration.oauthAuthCode` (`cassandra`, `migration-to-postgresql` or `postgresql`). There is no data migration: `migration-to-postgresql` behaves like `postgresql`, so codes issued before switching away from `cassandra` are lost; as codes are valid for a few minutes only, affected clients just restart the authorization flow. Expired rows are removed by the `expire-oauth-auth-code` periodic job of background-worker (Arbiter `expirations` queue). (#5622)
* Make sure SSO accounts are blocked from password for authentication

  - Reject password change requests if SAML credentials are available.
  - Atomically remove the stored password hash when assigning a SAML identity in both Cassandra and PostgreSQL. Unlinking SAML does not restore the removed password, so password recovery is required. (Rationale: SAML identity and password authentication are mutually exclusive, and passwords should only be stored when needed.) (#5731)
* Migration of client store from cassandra to postgres (#5647)
* Migration of session cookies from cassandra to postgres (#5644)
* Implementation of alternative postgres store for user properties. Data migration is not supported yet: brig refuses to start with `postgresMigration.properties: migration-to-postgresql`. (#5643)
* New installations can store MLS key packages in PostgreSQL by setting `postgresMigration.mlsKeyPackages` to `postgresql`. Keep `cassandra` on existing Cassandra installations until a data migration is available. Brig rejects `migration-to-postgresql` for this store. PostgreSQL claims consume packages atomically across Brig instances. (#5646)
* Support Galley's PostgreSQL client index on new installations when postgresMigration.clients is postgresql. (#5648)
* A workflow prepares the next development cycle after a GA: a pull request with the changelog of the release, the release files reset for the next version, and the anchor tag of the next minor after an X.Y.0. (#5797)
* The release workflows use wire-rm-actions v0.2.0. The jobs that push to Quay (dev builds and release candidates) run in the `quay-publication` environment, and publication keeps running in `release-publication`, so the Quay robot trusts two fixed subjects instead of one per branch. The release manager URLs are now read from secrets, and a publication without them stops before anything is published. (#5780)
* Bump crypton to 2.2.7 for ML-DSA. Update crypton-x509 to 1.10 and tls to 2.5 because they require crypton 2.x. (#5737)
* Add an integration test that creates and uses an MLS conversation for every supported cipher suite, including the post-quantum ones, and bump mls-test-cli to 0.16.0 for post-quantum support. (#5775)
* Preparing a release no longer fails when a release was tagged after the dev build of the source commit was made, for instance a GA cut on the commit of the last alpha. The dev build is now found by its commit, whatever version it was given when Concourse built it. (#5753)
* Expired `oauth_auth_code` rows in PostgreSQL are now deleted by the `expire-oauth-auth-code` periodic job of background-worker (Arbiter `expirations` queue) instead of pg_cron. The pg_cron job of the same name is removed on every boot of brig, galley and gundeck where pg_cron is installed and the job was scheduled by the same role in the same database (best effort: a failure is logged as a warning); if the job runs from another database or was scheduled by another role, remove it there (as that role) with `SELECT cron.unschedule('expire-oauth-auth-code')`. (#5788)
* Expired `user_cookies` rows in PostgreSQL are now deleted by the `expire-user-cookies` periodic job of background-worker (Arbiter `expirations` queue). (#5785)
* Fix `make es-reindex`: drop the `--pg-pool-aging-timeout` flag, which `brig-index reindex` does not accept. (#5752)
* Pin Dev build charts in wire-builds by OCI repository and digest, and remove wire-builds updates from Publish release. (#5757)
* Refactor federation domain config store into subsystem and store with better separation of concerns. (#5624)
* Integration tests: reset the Postgres federation remotes tables when starting a pooled dynamic backend, so remotes added by an earlier test no longer leak into later ones. (#5800)
* Integration tests no longer run against the static federation API v0-v2 backends by default. Re-enable via the integration Helm chart value `enabledLegacyFederationVersions` or locally via `ENABLE_FEDERATION_V0..2=1`. (#5778)

## Federation changes

* Federation API `V5` is finalized and enabled by default; `V6` is the new
  development version (disabled by default). Added a pinned `V4` (wire-server
  release `5.36.0`) federation backend for local and CI compatibility tests.
  Federation endpoints for targeted and transient MLS messages
  (`send-mls-targeted-message`, `on-mls-targeted-message-sent`,
  `send-mls-transient-message`, `on-mls-transient-message-sent`) are only
  available from `V6`. They were shifted up from `V5`, because we don't consider
  them production ready, yet. (#5769)

# [2026-11-24] (Chart Release 5.39.0)

## Release notes

* The `ldap-scim-bridge` Helm chart is no longer published from wire-server. It now lives in [wireapp/ldap-scim-bridge](https://github.com/wireapp/ldap-scim-bridge/tree/dev/charts/ldap-scim-bridge) and is released with an independant version (6.0.0 onwards) at `oci://quay.io/wire/charts/stable/ldap-scim-bridge`. The 5.x charts already published stay available. The `openldap` test chart moved to `examples/openldap` in the same repository. (#5680)
* <!-- Related issue: WPB-29361 -->

  The meeting join-code backfill is now a one-off transactional SQL data migration (`20261019090000-meeting-join-code-backfill.sql`) that runs once per database at service startup and gives every meeting without a live join code a canonical one, so every meeting exposes a join `link`. Existing join codes and links are never rotated. The previous periodic galley background pass is removed.

  Operators must run with `postgresMigration.conversationCodes: postgresql` (or `migration-to-postgresql`) and have a join-link URI configured (`settings.conversationCodeURI`, or the user's domain in the `multiIngress` map); otherwise meetings without a live join code (pre-link-feature rows) return `500 link-unavailable` on reads across all API versions (legacy V15–V18 shapes included; their response *shapes* are unchanged) until the migration has run at startup, and meeting creation fails with `500 link-unavailable` in misconfigured deployments. (#5597)
* Meeting join links are now gated behind the deployment's licence. To enable them, set the optional top-level `license` Helm value to a licence payload that covers invitation links. Unset, or if it does not cover invitation links, the meeting join-by-link endpoints return `403 id-feature-error`.
  Licence payloads follow the 2026-10-08 RFC: `license_content` with `entitlements`, and `schema_version` 1 is the only accepted version. (#5661)
* Calendar-managed meetings now require the calendar integration's OAuth client to be configured: set `galley.config.settings.meetings.calendarOAuthClients` to the OAuth client id(s) of the calendar integration. Until it is set, no caller can create or mutate externally-managed meetings. OAuth access tokens issued before this release carry no client id and must be refreshed. Upgrade nginz before setting `calendarOAuthClients`: galley trusts the `Z-OAuth-Client` header, which only the new nginz sets from the verified token and strips from client requests; an ingress path to galley that does not strip it would let any OAuth app claim to be the calendar integration. (#5682)

## API changes

* Add mock authenticator-app management endpoints for TOTP (RFC 6238), available
  from API V19:

  - `POST /self/totp`: begin enrolment; return a shared secret, an `otpauth://`
    URI, credential metadata and server time. Clients render the QR code from
    the URI. The response carries `Cache-Control: no-store`.
  - `POST /self/totp/{id}/activate`: submit an authenticator code and client time;
    return recovery codes.
  - `GET /self/totp`: list credential metadata, without shared secrets.
  - `PUT /self/totp/{id}`: rename a credential.
  - `DELETE /self/totp/{id}`: remove a credential.

  **These endpoints are mocks for client integration, not working second-factor
  protection.** Request bodies are parsed but ignored, responses are generated,
  and nothing is stored. In particular, listing credentials does not reflect
  previous enrolments, and passwords and codes are not checked. The enrolment
  URI is consistent with the secret and parameters in its own response. (#5653)
* The following endpoints now accept an optional `totp_code` field in their
  JSON request body, preparing clients for authenticator-app and recovery-code
  support:

  - `POST /login`
  - `DELETE /self`
  - `PUT /self/password`
  - `PUT /access/self/email`
  - `POST /password-reset/complete`
  - `POST /clients` (including the existing versioned request bodies)
  - `DELETE /clients/{client}`
  - `POST /teams/invitations/accept` (an existing personal or team account joining another team)
  - `POST /teams/{tid}/apps`
  - `DELETE /oauth/applications/{id}/sessions` (revoke all sessions)
  - `DELETE /oauth/applications/{id}/sessions/{tokenId}` (revoke one session)
  - `DELETE /teams/{tid}`
  - `DELETE /teams/{tid}/members/{uid}`
  - `DELETE /teams/{tid}/legalhold/settings`
  - `DELETE /teams/{tid}/legalhold/{uid}`
  - `PUT /teams/{tid}/legalhold/{uid}/approve`
  - `POST /auth-tokens` (SCIM-token creation, including the V7 request body)

  The field is a prefixed string: `totp:123456` for an authenticator-app code
  (6–9 digits), or `recovery:xxxx-xxxx-xxxx-xxxx` for a recovery code. A bare,
  unprefixed code is not accepted. Existing clients may omit the field.

  **Second-factor checking is not yet enforced.** The field is parsed and
  validated for format but otherwise ignored; existing authentication and
  authorisation requirements remain unchanged. Galley and Spar forward supplied
  codes to Brig for re-authentication, but Brig does not verify them yet. (#5669)
* Federation error responses now include `federation_domain` to identify the requested peer. When an SRV target is available, they also include `srv_target` and, when parseable, `srv_target_domain`. Existing `domain` and `path` fields are unchanged. (#5651)
* Meeting invitation/update/cancel email rendering and transport moved from galley to brig: configure brig's `emailSMS` instead of the legacy `galley.config.settings.meetings.email` block. For backward compatibility the legacy galley block is still honored: its presence enables meeting emails and its `replyTo` feeds brig's `emailSMS.general.meeting.replyTo`; transport/sender/branding keys under it (`from`, `useSES`, `aws.*`, `smtp.*`, `templateDir`, `branding`) are ignored. The new keys are `galley.config.settings.meetings.emailsEnabled` and `brig.config.emailSMS.general.meeting.replyTo`. (#5606)
* Add `PUT /teams/{tid}/members/{uid}/verification-email` endpoint allowing team admins to resend the email verification for members with a pending unverified email address. (#5681)
* Meetings now always expose a `link` field on the V19 API shape: every meeting is guaranteed a canonical join link derived from a live join code in the PostgreSQL code store.

  Refreshing a meeting link reports `has_password` according to the password supplied with the refresh request. (#5597)
* New authenticated endpoint `GET /license` (V19) returning the deployment's meetings licensing flags (`invitation_links`, `emails_sending`, `calendars_integration`), all false when the deployment has no valid license. (#5671)
* Finalize API version v19 and create development version v20. (#5734)
* V19 meetings can be externally managed: `POST /meetings` takes an optional `externally_managed_by` plus `externally_calendar_event_id`/`externally_calendar_id`, and externally-managed meetings can only be created/mutated by the calendar integration, i.e. OAuth access tokens issued to an OAuth client listed in galley's `settings.meetings.calendarOAuthClients` (wire clients get `403 externally-managed-by-calendar`; other callers and inconsistent pairing `400 invalid-op`; unlicensed create `403 id-feature-error`). The calendar integration cannot mutate wire-managed meetings.
  Externally-managed meetings send no emails through Wire. (#5682)

## Features

* `contact_status` in `POST /list-users?include-contact-status=true` now covers
  federated users. The requester's backend sends its context (MLS availability,
  allowed cipher suites) in one batched call per remote domain; the remote
  backend evaluates the rule on its own users.

  **Administration notes:** Requests to backends on federation version `< V5` log
  an error on level `Warn` (because the request cannot be fulfilled). This will
  be resolved once the remote backend is upgraded. (#5693)
* Meeting invitation, update and cancellation emails now attach an RFC 5545 .ics calendar file, and the Add to calendar link references the attachment. (#5609)
* Add logging analyzer endpoint to the api (#5722)
* Meeting join links are now licensed: `POST /meeting/{domain}/{key}/{code}/join` and `GET /meeting/{domain}/{key}/{code}/code-check` return `403 id-feature-error` unless the deployment's license covers invitation links. (#5661)
* Added the `totp` team feature flag, for now because totp is only a mock, the feature flag is dummy only for enable testing on UI. (#5689)
* Kicked meeting participants now receive a `meeting.delete` event, so their clients remove the meeting as soon as they are excluded from the meeting conversation. (#5694)
* The backoffice chart has new settings `config.ibisPort` and `config.galebPort` for the ports stern uses to reach ibis and galeb. Both default to 8080, so existing installations are not affected. Set them to 8081 to call these services on their admin port. (#5741)

## Bug fixes and other updates

* Exclude legacy team 1:1 conversations from adminless group prevention. (#5686)
* Fix: changing a team collaborator's permissions no longer removes them from conversations. (#5581)
* Fix: remove collaborators from MLS 1:1 conversations with team members when the collaboration ends, unless the two users can still reach each other in another way. (#5581)
* Prevent team admins from changing SCIM-managed users’ team roles and prevent users from deleting their SCIM-managed email addresses. Fix SCIM role reads and updates for pending invitations, preserving the assigned role on acceptance. Expand integration test coverage for SCIM-managed account protections and document the corresponding errors in OpenAPI. (#5723)
* Fix a race where re-joining an MLS group with an external commit could drop the re-joining client from the backend's member list, silently stopping message delivery to that client. (#5677)
* Fix MLS timestamp mismatches that break reply quotes. Federated sends require federation API V5 on both backends. (#5712)
* Prevent legacy Proteus team 1:1 conversations from being migrated in place as MLS groups, which could split messages between the migrated group and the canonical MLS 1:1 conversation. (#5710)

## Documentation

* Auto-resolve DYLD_LIBRARY_PATH for nginz on Apple Silicon (arm64) macOS dev setups. `.envrc` now locates nginx's compiled-in zauth dylib in the Nix store and exports DYLD_LIBRARY_PATH automatically (cached against the dev-env rebuild), so `direnv allow` + `make cr` starts nginz without manual steps. See docs/src/developer/developer/running-locally-macos-arm64.md for the full local macOS dev setup. (#5676)
* Rewrite the user searchability page: use API and configuration names consistently, separate the team search visibility from the `searchVisibility` team feature that allows changing it, and document the team role, per-user searchability, searchers without a team, and handle lookup. (#5578)

## Internal changes

* Gundeck: new Prometheus metrics about stored notifications, notification fetches and websocket deliveries.

  - wire_push_stored_targets: histogram of the number of targets of each stored push
  - wire_push_stored_targets_all_clients: stored push targets that address all clients of a user
  - wire_push_stored_targets_some_clients: stored push targets that address specific clients of a user
  - wire_push_stored_target_clients: histogram of the number of clients of each stored push target that addresses specific clients
  - wire_push_stored_payload_bytes: histogram of the size of the encoded payload of each stored push
  - wire_notification_fetch: notification fetches
  - wire_notification_fetch_without_client: notification fetches without a client
  - wire_notification_fetch_without_since: notification fetches without a starting notification id
  - wire_notification_fetch_gap: notification fetches whose starting notification id was not found
  - wire_notification_fetch_has_more: notification fetches that have more notifications to fetch
  - wire_notification_fetch_returned: histogram of the number of notifications returned by each fetch
  - wire_push_ws_delivered_presences: websocket presences that were successfully pushed to (including transient pushes)
  - wire_push_ws_delivered_presences_transient: websocket presences that were successfully pushed to with a transient push (#5683)
* Revert nginz config of local federation-v0/v1/v2 test backends to `oauth_scope`
  (pinned images do not support `oauth_scopes` from commit 7efe9b4 / PR #5542).
* Migration of brig nonce (DPoP replay) store from cassandra to postgres (#5675)
* Dev shell: provide haskell-language-server 2.15 (was 2.13). HLS and its dependencies are pinned to Hackage versions in `nix/overlay.nix`; the pins affect only HLS. (#5692)
* Add vscode config to gitignore
* Federation error logs now include the requested peer domain and discovered SRV target. (#5651)
* Migration of connections from cassandra to postgres (#5626)
* Migration of budget store from cassandra to postgres (#5619)
* Meeting invitation, update and cancellation emails are now sent to invited email addresses when a meeting is created, edited, its join link refreshed or it is deleted. Galley only triggers them (`settings.meetings.emailsEnabled` + the deployment license covering meeting emails); brig renders them from its `emailSMS` templates (branding, sender, SES/SMTP transport) and sends them, with an optional `emailSMS.general.meeting.replyTo` Reply-To header. (#5606)
* Avoid repeated client MLS public-key lookups when validating key-package uploads. The key is now loaded at most once per signature scheme per request. (#5717)
* Migration of custom backend store from cassandra to postgres (#5633)
* A release published from `develop` also feeds the S3 Helm repositories and wire-builds, besides Quay and the release managers. A pre-release pushes its charts to `charts-develop` and pins them in the `dev` branch of wire-builds. A GA pushes them to `charts` and pins them in the `main` branch only, `dev` is left alone. A pin never moves backwards: `dev` is not changed when it already pins a newer commit, and `main` refuses a version lower than the one it pins. Every chart of the release is packaged when the candidate is prepared and checked against its checksum before anything is published. If the S3 or wire-builds step fails, the `Publish legacy channels` workflow runs it again for the published release. A release from a `release/X.Y` branch only goes to Quay and the release managers. (#5745)
* OAuth access tokens carry the OAuth client they were issued to (`client_id` claim, RFC 9068); nginz forwards it to the services as `Z-OAuth-Client` and strips caller-supplied values. (#5682)

## Federation changes

* Added `get-users-contact-status` to the Brig federation API (development version V5). Batch request per domain; the remote backend rejects more than 1000 users with HTTP 400. (#5693)
* Remove exposure of internal federator endpoints and only leave paths with /federation prefixes exposed. (#5355)

# [2026-10-23] (Chart Release 5.38.0)

## Release notes


* **[Only relevant if you have overwritten `oauth_scope` directives in
  your nginx config]** The nginz route configuration syntax changed:
  `oauth_scope` (a bare scope base, e.g. `conversations_code`) is
  deprecated in favor of `oauth_scopes` (whole scopes,
  e.g. `["read:conversations_code", "write-only:conversations_code"]`).

  If you override nginz routes in your own values, migrate each
  `oauth_scope` entry to the equivalent `oauth_scopes` list;
  `oauth_scopes` wins where a route has both. If you use the bundled
  chart, there is nothing to do, it is already updated.

  The old directive and old oauth tokens remain valid with new
  wire-server, but we will remove the deprecated functionality in some
  future release.

  See docs/src/developer/reference/config-options.md,
  https://docs.wire.com/latest/developer/reference/oauth.html for more
  context. (#5542)


## API changes


* Remove deprecated field `profilePict` from UserProfile. (#5538)

* Meeting responses on V19 endpoints (create, get, list, update, link refresh) expose a `has_password` field indicating whether the meeting's join link is password-protected. (#5595)

* Disentangle oauth scopes (write access should not imply read access).
  `{PUT,DELETE} /meetings/<domain>/<id>` are now OAuth-accessible via `write-only:meetings` / `delete-only:meetings`. (#5542)

* #5590 API changes

  - Added `GET /calls/config/v3` serving TURN credentials in coturn's native
    long-term credential format instead of zauth: `username` is `<unix-expiry>:<uid>`
    and `credential` is the base64-encoded HMAC-SHA1 of the username keyed with the
    coturn `static-auth-secret`. The endpoint is enabled by the new optional brig
    option `turn.coturnSecret` (path to the file containing the coturn
    static-auth-secret); while unset, `/calls/config/v3` responds with `500`.
    Enabling `turn.coturnSecret` requires the entire advertised TURN fleet to
    validate coturn native long-term credentials; `turn.secret` (zauth) remains
    authoritative for `/calls/config` and `/calls/config/v2`.

* The meetings endpoints (POST /meetings, PUT /meetings/{domain}/{id}, GET /meetings/{domain}/{id}, GET /meetings/list) expose a `link` field on the meeting object starting at API version V19: an https join link carrying the meeting's live join code as `key`/`code` query parameters (`<base>/meeting-join/?key=<codeKey>&code=<codeValue>&domain=<domain>`). The field is present only when the meeting has a live join code; it is omitted otherwise (e.g. meetings created before this change, deployments whose code store cannot hold meeting codes, or multi-ingress deployments with no join-link URI configured for the user's domain). The V15-V18 endpoint shapes are unchanged. (#5559)

* Added the `POST /mls/messages/targeted` endpoint for persistent targeted MLS messages. (#5570, #5634)

* Added `POST /mls/messages/transient-targeted` for submitting batches of transient targeted MLS messages. Messages are delivered to the specified recipient clients and are not persisted. (#5599, #5634)

* Added `POST /mls/messages/transient` for submitting a single transient broadcast MLS message. Messages are delivered to connected group members and are not persisted. (#5601, #5634)

* The meeting `type` is no longer accepted on `PUT /meetings/{domain}/{id}`.

  `"recurrence": null` in an update body is now honored as "unset the recurrence" on all API versions (V15–V19); previously it was rejected with a 400 decode error. (#5577)

* POST /meetings (V19) accepts an optional `password` field to password-protect the meeting's join link/code at creation time. (#5588)

* Meeting join links are now capability-bearing query-parameter URLs (`<base>/meeting-join/?key=<codeKey>&code=<codeValue>&domain=<domain>`), mirroring conversation join links. The join endpoints are `POST /meeting/{domain}/{key}/{code}/join?password=…` and the unauthenticated `GET /meeting/{domain}/{key}/{code}/code-check?password=…`: the stable `key` addresses the code row and the rotating `code` value is the capability, so refreshing a link invalidates every previously issued URL. (#5559)

* Add `GET /meeting/{domain}/{key}/{code}/code-check?password=…`, which works without authentication and returns the metadata (title, time, recurrence) of the meeting a join link resolves to (`404 meeting-not-found` for unknown, stale, or expired codes and for keys addressing a conversation code; `403 invalid-meeting-password` when the link is password-protected and the password query param is missing or wrong). Add `POST /meeting/{domain}/{key}/{code}/join?password=…` for authenticated users, which joins the meeting's conversation like `POST /conversations/join` via the link's code access (re-joining is a no-op) and returns the meeting with its conversation view. Both replace the pre-release `GET|POST /meeting-join?key=…&code=…` routes. Known trade-off: the optional `password` travels as a query parameter, so it can appear in access logs and browser history (nginz masks `password=` in its sanitized access log); it only gates joining a single meeting, not an account. (#5560)


## Features


* Added persistent targeted MLS messages. (#5570, #5634)

* Add support for transient targeted MLS messages. (#5599, #5634)

* Added transient broadcast MLS messaging, including delivery to connected members of federated conversations. (#5601, #5634)

* SCIM: Allow calling /Users without a filter when the user store is backed by PostgreSQL. (#5627)

* charts/wire-ingress: New `gateway.allowedListenerNamespaces` admits ListenerSets of companion charts (e.g. step-certificates) from other namespaces to the chart's Gateway; the release namespace is always admitted. With `FIPS_202205_tls_profile`, the patch now also covers attached ListenerSets that have no `ClientTrafficPolicy`. The README recommends the `XDSNameSchemeV2` runtime flag on Envoy Gateway 1.9 (with `gateway.patchPolicies.xdsNameSchemeV2: true`), because legacy listener names depend on ListenerSet creation order. The README no longer marks the chart as not ready for production. (#5600)

* charts/wire-ingress: The Envoy proxy fleet created by this chart now defaults to 3 replicas with advisory node/availability-zone spread. Adds a default PDB (except if replicas is set to 1). Default `gateway.zoneAwareRouting.enabled` makes Envoy prefer backend pods in its own availability zone, cutting inter-AZ traffic cost on multi-zone clusters. New `gateway.annotations` and `gateway.infrastructure.labels`. See the wire-ingress README. (#5574)


## Bug fixes and other updates


* Remove nginz exposure of `/i/federation-status`. (#5614)

* Stealth users are no longer returned by exact-handle searches, including
  federated search and `POST /list-users` with `qualified_handles`. (#5596)

* Fix suspended users blocking MLS messages and recovery. (#5608)

* fake-aws-s3 chart: minio and mc images now default to
  `quay.io/wire/mirror-images/minio/{minio,mc}`. As the original repository
  sources are gone, this avoids manual overrides in Helm values. (#5592)

* legalhold chart: postgresql subchart now pulls
  `bitnamilegacy/postgresql:11.10.0` (`docker.io/bitnami` was deprovisioned).
  Fixes image pull failures. (#5592)

* Detect silent postgresql connection failures and discard connections. (#5547)


## Documentation


* Fix broken curl example and update link to versioned link (#5602)


## Internal changes


* Create new backoffice endpoint to export active users by TeamID (#5594)

* Galley conversation subsystem: throw `ConversationSubsystemError` constructors
  directly instead of relying on `mapErrors` for a set of standalone exceptions
  (`ChannelsNotEnabled`, `NotAnMlsConversation`, `MLSNonEmptyMemberList`,
  `NoBindingTeamMembers`, `BroadcastLimitExceeded`,
  `MLSFederatedOne2OneNotSupported`, `CreateConversationCodeConflict`,
  `InvalidTarget`, `MLSClientMismatch`, `MLSInvalidLeafNodeIndex`,
  `MLSUnsupportedProposal`, `MLSFederatedResetNotSupported`,
  `InvalidConversationPassword`, `AdminlessConversation`). The corresponding
  `ErrorS`/`Error` entries and `mapError` lines are removed from
  `Wire.ConversationSubsystem.Errors`. No API, schema, or config change; the
  mapped error responses are observationally identical.
  Galley conversation subsystem: complete the ErrorS → ConversationSubsystemError migration. All remaining internal throws (conversation actions, MLS message path, OTR messages, codes/guest links, sub-conversations, NotConnected/MLSNotEnabled) now throw `ConversationSubsystemError` constructors directly; federation boundaries map via total `cseToGalleyError`/`galleyErrorToCSE`. Dead `ErrorS` chains (`TooManyMembers`, `GroupIdVersionNotSupported`), the per-tag `HasConversationActionGalleyErrors` family, and a stray generated `libs/wire-subsystems/config` are removed. No API, schema, or config change.
  Remaining `ErrorS` throws in `Wire.ConversationSubsystem` are migrated to
  `ConversationSubsystemError` (MLSSubConvUnsupportedConvType, MLS message path,
  conversation delete, cells state, conversation-code URI, conversation creation,
  MLS proposal failures). TeamSubsystem/TeamStore boundary functions
  (`permissionCheck`, `lookupBindingTeam`) are wrapped by local CSE variants
  (`permissionCheckCSE`, `lookupBindingTeamCSE`). The `ErrorS` machinery
  (`ConversationSubsystemErrorEffects` entries, `mapError` lines,
  `RethrowErrors`/`ToGalleyRuntimeError` instances, dead `getMember`, and
  `Update.hs`'s `-Wno-redundant-constraints`) is removed, including the last
  four dead `ErrorS` rows in `ConversationSubsystemErrorEffects` and
  `UpdateConversationAccessEffects`.
  No API, schema, or config change. (#5348)

* Updated email templates to v1.0.160 (#5572)

* Add meeting invitation, update and cancellation email operations to the email subsystem (#5605)

* added tests for basic federation use cases across Fed API versions (#5589)

* Envoy-mode integration tests: teardown and `hack/bin/integration-cleanup.sh` now delete the Envoy Gateway proxies and federation Services that test runs create in `envoy-gateway-system` (deleting the test namespaces alone leaked them), and setup waits until all Gateways are programmed, as helmfile does not wait for the Envoy proxies. (#5630)

* Add HIP-0015 `helm.sh/images` annotations to internal charts; `hack/bin/set-wire-server-image-version.sh` stamps the `:do-not-use` placeholder with the release version. (#5603)

* wire-ingress: Use ListenerSets for application listeners and traffic policies.
  Requires Envoy Gateway >= 1.9; for 1.9, use Kubernetes 1.33–1.36 and Gateway API 1.6.1 standard CRDs plus matching Envoy Gateway extension CRDs.
  Federation requires `extensionApis.enableLua: true` in the controller configuration. (#5591)

* SBOM generation: add placeholder Helm values so charts render without errors in
  `hack/bin/create-helm-sboms.sh`. (#5592)


## Federation changes


* Added the targeted MLS message notification to development Federation API V5. The recipient backend forwards each message only to the specified recipient client. (#5570, #5634)

* Federated transient targeted MLS messages through the targeted MLS message notification in development Federation API V5. Receiving backends deliver them only to the specified recipient clients and do not persist them. (#5599, #5634)

* Added transient MLS broadcast message notifications to development Federation API V5. Receiving backends deliver them only to connected local clients and do not persist them. (#5601, #5634)

* Federation now has a runtime-controlled development API version. It is disabled by default.
  Runtime disabling is supported for V2 and newer versions; legacy V0 and V1 cannot be disabled. (#5582)

* Added a pinned Federation API V3 backend fixture and integration-test setup for local and Kubernetes CI testing. (#5583)


# [2026-10-05] (Chart Release 5.37.0)

## Release notes


* Brig's `emailSMS.general.emailSender` now rejects domains whose final label starts with a digit, aligning validation with AWS SES requirements. (#5550)


## API changes


* The meetings endpoints (POST /meetings, PUT /meetings/{domain}/{id}, GET /meetings/{domain}/{id}, GET /meetings/list) expose a `type` field (`"immediate"` or `"scheduled"`) on the meeting object starting at API version V19: required on create, optional on update (omitting it keeps the stored type). Meetings created via V15–V18 endpoints and all pre-existing meetings are `scheduled`. The V17/V18 endpoint shapes are unchanged. (#5556)

* The meetings endpoints (POST /meetings, PUT /meetings/{domain}/{id}, GET /meetings/{domain}/{id}, GET /meetings/list) expose a `link` field on the meeting object starting at API version V19: an https join link whose final path segment is the meeting's UUID. The field is present only when the meeting has a live join code; it is omitted otherwise (e.g. meetings created before this change, deployments whose code store cannot hold meeting codes, or multi-ingress deployments with no join-link URI configured for the user's domain). The V15-V18 endpoint shapes are unchanged. (#5558)


## Features


* Adminless group protection and automatic admin promotion now apply to channels as well as regular group conversations. (#5579)

* charts/wire-ingress: Set more secure TLS defaults (minimum TLS 1.3, allow post-quantum key exchange). Add support for a new `FIPS_202205_tls_profile` variable, which overrides TLS settings and can help with (but is alone not sufficient for) BSI's TR-02102-2 conformance. See the wire-ingress README for more details. (#5480)


## Bug fixes and other updates


* Check whether old passwords are shorter than 8 characters, and warn users, if they are. (#5543)

* An IdP could no longer be deleted once its issuer had been updated via the
  IdP management API (deletion failed with 404). (#5548)

* Return an invalid-email error instead of a 500 response when SES rejects an activation email because of an invalid domain. (#5550)

* Fix: always send MLS remove proposals when removing users from team conversations.

  This reproduces and fixes two related issues:

  1. Add collaborator A to team T, add A to conversation C, remove A from T, then add A back to T and to C.  Problem: removal from T did not issue the MLS remove proposal, leaving inconsistent group state on the server and a silent failure to re-add the collaborator to the conversation.
  2. Remove a regular team member from its team.  Their conversation membership was deleted before the step that issues remove proposals could see it, so the remaining members got the member-leave event but their MLS group kept the removed member's leaf. (#5555)

* Enable passing cspExtraConnectSrc value to nginx-ingress-services when working with multi-ingresses (renderCSPInIngress=True). It would be required for webapp to connect to third party sft servers. (#5236)

* Tolerate invalid assets when migrating users to postgresql. These assets are simply ignored. (#5569)


## Documentation


* Document multi-ingress config settings for account-pages and improve the
  existing documentation of the webapp. Add a section for team-settings,
  explaining that it doesn't support multi-ingress (yet). (#5568)


## Internal changes


* brig: migrate blacklist (BlockListStore) from Cassandra to PostgreSQL (#5409)

* Add diagnostic logging for rejected MLS commit bundles, including proposal type, target and held clients, group ID, and epoch. (#5566)

* Replace minio with garagehq in ./deploy/dockerephemeral/. (#5567)

* ~~Fix broken test setup due to unavailable minio image (#5575)~~ (overwritten by #5567)

* Galley now publishes team events to the FIFO queue using the team ID as the message group, preserving ordering within each team while allowing events from different teams to be processed concurrently. (#5580)

* Migration of password reset from cassandra to postgres (#5412)

* The `nginz` image was missing from `nix-docker-*` SBOMs since it's built as a
  standalone flake derivation (`#nginz`) and not part of `#wireServer.images*`.
  The related SBOM script now takes any flake attrpath (attrset or single
  derivation) and gets called for both.

* ~~Our local development setups (docker-compose environments) rely on
  `minio/minio` images. These were removed from Docker Hub. As they are still
  available from the official quay.io account, we're now sourcing them from
  there. (#5551)~~ (overwritten by #5567)


# [2026-09-18] (Chart Release 5.36.0)

## Release notes


* `preventAdminlessGroups` is unlocked by default (#5496)


## API changes


* Finalize API version v18 and create development version v19. (#5531, #5536)


## Features


* Add federation support for `preventAdminlessGroups` system notifications, with capability-aware handling for older remote backends. (#5525, #5540)

* Add `ssoIdpChangeDetectionEnabled` to `GET /system/settings`. (#5527)

* Change the default value of totalLimitBytes from one terrabyte to unlimited (#5519)

* Meeting events (`meeting.create`, `meeting.update`, `meeting.delete`, `meeting.member-add`) are now delivered to all push channels, including native push (APNs/FCM), so offline or backgrounded clients learn about meeting changes via native push instead of waiting for the next foreground sync. (#5537)

* Support migrating user data to postgresql from cassandra (#5324)


## Bug fixes and other updates


* Revoking a pending SCIM invitation now removes the associated Brig account and
  Spar SCIM metadata synchronously, allowing the same SCIM user to be invited
  again. (#5510)

* MLS message validation has been hardened. (#5517)

* Account pages now use the correct backend URL and CSP header on each multi-ingress domain. This applies to both ingress charts: `nginx-ingress-services` no longer includes the account-pages host in its generic CSP snippet, and `wire-ingress` (envoy-gateway) no longer injects a Content-Security-Policy response header on the account-pages route. The same fix is applied to the webapp route in `wire-ingress`, which had the same problem (`nginx-ingress-services` already skipped it). (#5534)

* Deleted SCIM users could still have pending team invitations. These are now
  deleted (invalidated) with the SCIM user. (#5492)

* Postgresql connection strings with mismatched host/port counts in service
  configurations now lead to immediate failure with a clear error message instead
  of silently producing an erroneous connection. (#5494)


## Documentation


* Remove cabal update from build steps and fix some typos in developer docs (#5523)


## Internal changes


* Script listing all commits and releases in which given files have been touched. (#5509)

* MLS commit-bundles are processed with less sequential I/O: proposal references are resolved from a single store read, client and client-store updates fan out concurrently, and welcome pushes no longer block the response. (#5528)

* Add diagnostic logging for failed MLS commit-bundle operations, including typed failures and exceptions during commit-lock handling. (#5544)


## Federation changes


* Add an opt-in policy for dropping queued federation notifications when the target backend supports no compatible API version. (#5501)

* Remove stale local memberships when a remote conversation is definitively reported as not found. (#5504)


# [2026-08-27] (Chart Release 5.35.0)

## Release notes


* The PostgreSQL connection pool implementation was switched to `hasql-resource-pool`.
  The `agingTimeout` setting is now ignored and should be treated as deprecated.
  Pool metrics now include acquisition/session latency. (#5323)

* Background-worker now runs additional jobs and has new settings. The `jobs` settings configure the dispatcher, worker, retry, shutdown, and reaper behavior, with defaults matching the existing behavior. The initial queues are `meetings` and `conversations`, with one worker pool assigned to each queue.

  Operators should size the background-worker PostgreSQL pool and PostgreSQL `max_connections` for this workload and the transient connection used while acquiring the migration lock; that connection is closed after migrations complete. `jobs.workerThreads` defaults to `1`.

  Both worker pools use the same PostgreSQL pool. Connections are borrowed for active job transactions and short-lived worker operations, rather than being reserved permanently per pool. LISTEN/NOTIFY is disabled, so the job runner does not open an additional listener connection.

  The Helm chart sets `background-worker.terminationGracePeriodSeconds` to `40`, providing a margin over the default `jobs.gracefulShutdownTimeout` of `30s`. Adjust both settings together if changing the shutdown timeout. (#5289)

* * The `backgroundEffects` team feature flag is **deprecated** (WPB-27912). Its
    default is now **enabled and locked**, and the Helm configuration override for
    `backgroundEffects` has been removed from `charts/wire-server`. The flag's
    data type and its public/internal HTTP endpoints are retained for backward
    compatibility; any Helm overrides for `backgroundEffects` are now ignored and
    can be removed. The public/internal HTTP endpoints return 404 at API version
    v17 and remain available through v16; the flag type remains deprecated. The
    aggregate `GET /feature-configs` and `GET /teams/:tid/features` endpoints
    continue to include `backgroundEffects` at all API versions, including v17. (#5431)

* Make SCIM error responses comply with RFC7644.  Any code that processes SCIM error responses must be changed to follow the standard, instead of the previous Wire implementation.

  Previous schema (incompatible with RFC):

  ```
  {
    "code": 400,
    "label": "scim-error",
    "message": "{\"detail\":\"[...]\",\"schemas\":[\"urn:ietf:params:scim:api:messages:2.0:Error\"],\"scimType\":\"invalidValue\",\"status\":\"400\"}"
  }
  ```

  New schema (RFC-compliant):

  ```
  {
    "schemas": ["urn:ietf:params:scim:api:messages:2.0:Error"],
    "status": "400"
    "scimType": "invalidValue",
    "detail": "[...]",
  }
  ``` (#5439)

* SCIM: Make role and entitlements fields in user schema comply with RFC.  Any code that processes SCIM users must be changed to follow the standard, instead of the previous Wire implementation.

  Previous User schema (incompatible with RFC):

  ```
  {
    ...
    "roles": ["member"],
    "entitlements": ["some entitlement"],
    ...
  }
  ```

  New schema (RFC-compliant):

  ```
  {
    ...
    "roles": [{"value" : "member"}],
    "entitlements": [{"value" : "some entitlement"}],
    ...
  }
  ```

  For backwards compatibility, both fields still accept the old bare-string form on input. (#5440)

* Added a new galley setting `settings.meetings.pastEditPeriod` (default 24h): how far into the past `PUT /meetings/{domain}/{id}` may move a meeting's `start_time`/`end_time`, so past and ongoing meetings can be corrected after the fact. Previously any start time in the past (beyond a 60s tolerance) was rejected while a meeting was still upcoming. Galley refuses to start if `pastEditPeriod` is negative or greater than `settings.meetings.validityPeriod`. (#5451)

* Update meeting conversations from `{private, invite}` to `{invite, code}` so meetings can be joined by code. (#5464)

* The _prevent adminless groups_ feature has known bugs. Disable and lock it by
  Helm configuration for now. Development of this feature will continue, it
  should just not be used in production as-is. (#5472)

* The `reaper` chart no longer grants itself `cluster-admin` and no longer uses an
  unmaintained container image. Upgrading is a drop-in `helm upgrade`; no manual steps.

  Two cases need action:

  * If you override `image` in your values, update the override: the default changed from
    `docker.io/bitnamilegacy/kubectl:1.32.4` to `docker.io/alpine/kubectl:1.36.3`. The
    image must contain a POSIX shell at `/bin/sh` — distroless kubectl images do not work.
  * If you mirror images into a private registry (airgapped installs), add the new image.

  See `charts/reaper/README.md` for the image settings, the RBAC the chart now creates,
  and the rest of the changes. (#5444)

* * The `meetingsPremium` team feature flag is **deprecated** (WPB-26771). It no
    longer affects meeting behaviour: team meetings are always non-trial
    regardless of its value. Its default is now **enabled and locked**, and the
    Helm configuration override for `meetingsPremium` has been removed from
    `charts/wire-server`. The flag's data type and its public/internal HTTP
    endpoints are retained for backward compatibility but have no behavioural
    effect; any Helm overrides for `meetingsPremium` are now ignored and can be
    removed. The public/internal HTTP endpoints now return 404 at API version v17
    and remain available through v16; the flag type remains deprecated. The aggregate `GET /feature-configs` and `GET /teams/:tid/features` endpoints continue to include `meetingsPremium` at all API versions, including v17. (#5326)

* * Galley has a new optional `settings.meetings.email` configuration block
    (WPB-27175) for sending meeting-invitation emails to invited external
    addresses. It takes a required `from` sender, an optional `replyTo` address,
    and a `transport` that selects AWS SES or SMTP (the same shape Brig uses).
    When the block is unset, meeting invitation emails are disabled. For SMTP,
    set `galley.secrets.smtpPassword` (mounted at
    `/etc/wire/galley/secrets/smtp-password.txt`) and point
    `settings.meetings.email.smtp.passwordFile` at that path; the Galley ConfigMap
    injects it into `transport.smtpCredentials.smtpPassword`, the same pattern
    Brig uses for `smtp.passwordFile`. This change adds the
    configuration plumbing only; email sending itself lands in a follow-up. (#5346)

* Starting at API version V17, the `Meeting` type returned and accepted by the
  meetings endpoints carries `tzid` (IANA time zone) and drops the deprecated
  `trial` field; `end_time` is retained on both V17 and V16. The operator config
  `galley.config.settings.meetings.legacyTimeZone` (default `Europe/Berlin`) now
  applies only to meetings created by legacy clients (API < V17); reads no longer
  need it, as `tzid` is persisted `NOT NULL` (backfilled to `Europe/Berlin`). (#5391)


## API changes


* SCIM user resources returned by spar now include `type` on stored email
  addresses. Previously spar persisted no `type`, so SCIM PATCH operations with a
  value-path filter like `emails[type eq "work"].value` (as sent by Microsoft
  Entra ID) never matched the stored entry and silently appended a duplicate
  email instead of updating the address in place. Clients that compare full SCIM
  user payloads rather than individual fields (e.g. strict equality on the
  `emails` array) will see the additional `type` member. (WPB-23434) (#5419)

* Introduced meeting-specific conversation lifecycle events: `conversation.create-meeting` and `conversation.delete-meeting`. When a conversation of type meeting (`group_conv_type: "meeting"`) is created or deleted, clients receive these instead of `conversation.create` / `conversation.delete`. The payloads are identical to their non-meeting counterparts (`conversation.delete-meeting`, like `conversation.delete`, carries no `data`); only the event `type` differs, so clients can handle meetings distinctly. (WPB-26626) (#5421)

* `POST /meetings` (create) and `PUT /meetings/{domain}/{id}` (update) now return a full `conversation` object alongside the existing meeting fields. The legacy `qualified_conversation` field is retained for backward compatibility. (#5301)

* Roll back: do *not* include collaborator apps in get-apps end-point. (#5402)

* The `backgroundEffects` team feature endpoints are deprecated and return 404 for
  clients on API version v17: the public `GET`/`PUT /teams/:tid/features/backgroundEffects`
  and the internal legacy lock `PUT /i/teams/:tid/features/backgroundEffects/(un)?locked`.
  They remain available through v16. The aggregate endpoints
  `GET /feature-configs` and `GET /teams/:tid/features` are unaffected and continue
  to include `backgroundEffects` at all API versions: the aggregate feature list is
  version-agnostic, like other version-gated features such as MLS. (#5431)

* Make scim error responses comply with RFC7644. (#5439)

* SCIM: advertise all schemas used in User (fixes RFC compliance issue). (#5441)

* SCIM: Make role and entitlements fields in user schema comply with RFC. (#5440)

* The `mlsMigration` team feature config now includes an `allowManualMigration`
  boolean field (default `false`) that controls whether clients are permitted to
  perform single-group (manual) MLS migrations. The field only steers client
  behaviour (e.g. if a migration button is shown or not). It does not enforce
  checks in the backend. (#5456)

* New oauth scopes for meetings for calendar integration. (#5462)

* Meeting endpoints (`POST /meetings`, `PUT/DELETE /meetings/:domain/:id`, meeting invitation endpoints): errors have dedicated descriptions. (#5455)

* `PUT /meetings/{domain}/{id}` now accepts an optional `tzid` field to update a
  meeting's IANA time zone. (#5479)

* Finalize api version 17. (#5482)

* To prevent security-relevant configuration mistakes, make configuration of
  allowed IdP certificate fingerprints (`idpCertFingerprintAllowlist`) mandatory for
  multi-ingress SSO. **This will break existing multi-ingress SSO flows until
  `idpCertFingerprintAllowlist` is configured!** This breakage is unfortunately
  necessary, because we're getting more lenient regarding the IdPs a user can use
  to log in ("auto IdP migration"). Regular (non-multi-ingress) use cases are
  unaffected. (#5327)

* +`GET /conversations/{domain}/{id}` and the legacy `GET /conversations/{id}` now return 404 (`no-conversation`) when the conversation is a meeting, on API versions prior to V16, instead of returning the conversation with `group_conv_type: null`. The legacy batch endpoint `GET /conversations?ids=…` — itself removed at V3, so only ever available on V1–V2 — likewise omits meeting conversations from its results. Meeting conversations remain fully accessible from V16 onwards. (WPB-26626) (#5382)

* The `meetingsPremium` team feature endpoints are deprecated and return 404 for
  clients on API version v17: the public `GET`/`PUT /teams/:tid/features/meetingsPremium`
  and the internal legacy lock `PUT /i/teams/:tid/features/meetingsPremium/(un)?locked`.
  They remain available through v16. The flag has had no behavioural effect since
  WPB-26771 (team meetings are always non-trial). The aggregate endpoints
  `GET /feature-configs` and `GET /teams/:tid/features` are unaffected and continue
  to include `meetingsPremium` at all API versions: the aggregate feature list is
  version-agnostic, like other version-gated features such as MLS. (WPB-26771) (#5364)

* Reject meeting creation and update when the start time is in the past (with a 60-second tolerance for clock skew). Previously, meetings could be created with arbitrary past start times. (#5325)

* GET /meetings/list and GET /meetings/{domain}/{id} no longer return 403 invalid-op when the caller's team has the `meetings` feature disabled. The read endpoints now treat a disabled feature as "no meetings": GET /meetings/list returns 200 [], and GET /meetings/{domain}/{id} returns 404 meeting-not-found. Write operations (create, update, delete, invitation mutations) still return 403 invalid-op when the feature is disabled. Previously these read endpoints returned an undocumented 403 invalid-op for members of teams with the meetings feature disabled. (#5353)

* The meetings endpoints (POST /meetings, PUT /meetings/{domain}/{id}, GET /meetings/{domain}/{id}, GET /meetings/list) drop the deprecated `trial` field from the `Meeting` response starting at API version V17. On V15–V16 the field is still present but always returns `false` (team meetings are never trial; see WPB-26771). The underlying storage is unchanged. (#5363)

* PUT /meetings/{domain}/{id} can now edit a meeting that has already started (an ongoing meeting). The start-time-not-in-the-past validation added by WPB-26773 previously rejected any update whose start_time was in the past, which also blocked legitimate edits to ongoing meetings — whose start time is naturally in the past; the check now applies only to meetings that have not started yet. Creating a meeting with a past start time, and moving an upcoming meeting's start time into the past, remain rejected (WPB-27465). (#5373)

* Starting at API version V17, the `Meeting` type carries a `tzid` (IANA time
  zone) and drops the deprecated `trial` field; `end_time` is retained on both V17
  and V16. A V17 update that supplies only `start_time` leaves `end_time`
  unchanged — pass `end_time` to reschedule the end. (#5391)


## Features


* Manual team invitations now conflict when a matching pending SCIM invitation already exists for the same team and email address. (#5400)

* Add user contact-status enrichment to user listings based on available Proteus and MLS contact methods. (#5371)

* Introduce schedulable background jobs, migrate meetings cleanup to the new job runner, and add the initial adminless reminder and deletion jobs. (#5289)

* Skip senderless prevent-adminless deletion for federated conversations with remote members to prevent remote state drift. (#5425)

* Add adminless-group reconciliation, teardown, and system events for member updates, reminders, and deletion. (#5357, #5390)

* Filter Wire Meetings lifecycle events only on the originating client connection. (#5428)

* When a team uses multiple SAML IdPs (one per ingress domain) in a multi-ingress
  setup, users can now authenticate via any of the team's IdPs even if their
  account was originally provisioned under a different one. Spar resolves the
  correct account by email-based NameID lookup across all team IdPs and migrates
  the user's SSO identity to the authenticating IdP transparently.

  **Important:** Email addresses (`NameID`s) must be unique across configured
  IdPs! Otherwise, users may be logged into wrong accounts!

  Please refer to the documentation for further information. (#5212)

* * Added meeting lifecycle events: `meeting.create`, `meeting.update`, and
    `meeting.delete` (WPB-26705). These websocket notifications are pushed to all
    local members of the meeting's conversation on every successful create, update,
    and delete operation. Each payload carries the event `type`, the meeting's
    qualified ID in the top-level `qualified_id` field, the
    `qualified_conversation`, `qualified_from`, `via`, `time`, and optional `team`.
    Meeting events use a dedicated event envelope (not the conversation event
    envelope). (#5330)

* Added `meeting.member-add` websocket event (WPB-27620). When a user becomes a
  member of an MLS meeting conversation, a `meeting.member-add` lifecycle event is
  pushed to the newly-added local members, alongside the existing `meeting.create`,
  `meeting.update`, and `meeting.delete` events. The payload uses the same meeting
  event structure as the other meeting lifecycle events. (#5383)


## Bug fixes and other updates


* When a user is put under SCIM control, any pending email-address update is now invalidated (the unvalidated email and its activation token are removed). Previously, team settings kept offering a "resend verification" action that could not succeed (failing with `403 managed-by-scim`), and a stale activation link could still change a SCIM-managed user's email outside of SCIM. (#5333)

* Release a handle claimed after a SCIM invitation expired, before cleanup, preventing a subsequent team invitation from using that handle. (#5400)

* SCIM PATCH now supports the `emails` multi-valued attribute (e.g. Entra's
  `emails[type eq "work"].value`), so user emails can be updated via SCIM. Identity
  providers that previously hit a `can not lens into multi-valued attributes yet`
  error when provisioning emails now succeed. (#5419)

* SCIM email metadata is now persisted and echoed verbatim. spar stores the
  `type` and `primary` sub-attributes of the SCIM email entry it keeps (in
  `spar.scim_user_times`) and echoes them back on GET/POST/PATCH exactly as the
  IdP sent them, instead of synthesizing a hardcoded `type` of `"work"` (email
  `type` values are limited to 64 characters). As a result, PATCH value-path
  filters like Entra's `emails[type eq "work"].value` and Okta's
  `emails[primary eq true].value` match the stored entry for an in-place update
  when (and only when) the IdP actually supplied that metadata at provisioning
  time; users provisioned without it echo neither field. Since per RFC 7644
  §3.5.2 an `Add` on a non-existing target creates it, a type-filter PATCH
  against a user whose stored email carries no such metadata appends a new
  entry (which the single-email reduction collapses back to the old address,
  i.e. no visible change), while a primary-filter PATCH is a complete no-op. (#5419)

* SCIM user provisioning now rejects requests (HTTP 400) that mark more than one
  email as `primary`, an RFC 7643 §2.4 violation. Previously spar silently picked
  one primary and dropped the rest, masking client-side misconfiguration. Requests
  with zero or one primary email are unchanged. (#5419)

* Fixed asset uploads with non-ASCII filenames when audit logging is enabled. Audit-log metadata is now percent-encoded before being stored in S3 metadata headers and decoded when read back. (#5359)

* Fix nginz routes for delete / update collaborator.  Move collaborator CRUD api to galley. (#5334)

* Users marked non-searchable are no longer returned across federation. (#5282)

* If apps are re-enabled in the team, DO NOT re-activate any apps in the team. (#5347)

* Wire Meetings lifecycle events (meeting.create, meeting.update, meeting.delete) are no longer delivered to the user who triggered the action, consistent with how other event types avoid echoing back to the originator. Previously the creator/updater/deleter received their own meeting event. (#5426)

* Allow team admin to remove bot from all conversations, instead of crashing.  (This is how it's already done in 'finishDeleteService'.) (#5450)

* Fix openapi3 docs for oauth scopes. (#5457)

* Enable claiming key packages for ephemeral users (#5339)

* The federator internal listener's /i/status health check now correctly verifies the external listener is ready instead of checking itself, so readiness no longer reports up before the external federation listener is bound. (#5403)

* Reorder SSO nginx locations to enforce correct rate limiting:
  `/sso/get-by-email` needs to appear before `/sso` in nginx's config, because
  regex locations are matched in order (first-match), not by specificity. In
  previous order `/sso` caught before `/sso/get-by-email` applied the specific
  5r/m rate limit, leaving it on the generic 50r/s limit. (#5341)

* Fixed Content Security Policy header scoping in multi-ingress Kubernetes configuration. CSP headers set via the Ingress nginx configuration-snippet are now properly scoped to exclude the webapp domain, preventing conflicts with the webapp's own CSP headers that are set independently. (#5432)

* SCIM: Avoid assigning an already claimed handle to a user.

  Before this if SCIM created a user with a handle already claimed by another user
  the handle would get stored for the user even if the overall SCIM call fails. (#5475)

* SCIM PATCH on `emails` now handles the email `type` and `primary`
  sub-attributes per RFC 7644 §3.5.2.2 and RFC 7643 §2.5:
  `remove emails[type eq "work"].type` (or `.primary`) unassigns just that
  sub-attribute and keeps the entry (including the address and the other
  sub-attribute) instead of deleting the whole record; `replace`/`add` with an
  explicit `"value": null` unassigns the sub-attribute the same way; and a
  filterless `remove emails` clears all email entries. Removing or nulling the
  `.value` sub-attribute is rejected with a 400 pointing at whole-entry removal,
  since the address is the record's identity. As a consequence of preserving
  explicit `null` values in PATCH operations, `replace` with `null` on
  `displayName`/`externalId`/`active` now unassigns the attribute (RFC 7643 §2.5)
  like the corresponding `remove` already did, instead of failing with
  "No value was provided". (#5419)

* Fixed a discrepancy between the canonical `searchVisibility` feature key used in runtime JSON and the legacy `teamSearchVisibility` key used in YAML configuration. Both names are now accepted; no configuration changes or other operator actions are required. (#5338)


## Internal changes


* Fix integration test cleanup on federation instance V2. (#5447)

* Update postgres schema dump. (#5461)

* Move email template completeness tests from brig to wire-subsystems. (#5429)

* Rename `Wire.ScimUserTimesStore` to `Wire.ScimUserMetaStore` (`ScimUserTimes` -> `ScimUserMeta`); the store also holds SCIM email metadata now. The Cassandra table `spar.scim_user_times` is unchanged. (#5419)

* Move `Spar.Sem.Reporter` to `Wire.Reporter` (#5377)

* Move `Spar.Sem.SamlProtocolSettings` to `Wire.SamlProtocolSettings` (#5377)

* Move `Brig.Effects.JwtTools` in `Wire.JwtTools`. (#5396)

* Move `Brig.Budget` in `Wire.BudgetStore`. (#5397)

* Move `Galley.Effects.Queue` in `Wire.BoundedQueue`. (#5398)

* Move `Spar.Sem.ScimUserTimesStore` to `Wire.ScimUserTimesStore`. (#5378)

* Move `Spar.Sem.DefaultSsoCode` in `Wire.DefaultSsoStore` (#5379)

* Move `Spar.Sem.IdPRawMetadataStore` to `Wire.IdPRawMetadataStore`. (#5380)

* Move `Spar.Sem.VerdictFormatStore` in `Wire.VerdictFormatStore`. (#5388)

* Move `Spar.Sem.ScimExternalIdStore` in `Wire.ScimExternalIdStore`. (#5392, #5423)

* Read the DPoP public key bundle once at startup and cache it, instead of
  re-reading the file on every request; the `PublicKeyBundle` effect is removed. (#5393)

* Move `Brig.Effects.UserPendingActivationStore` in `Wire.UserPendingActivationStore`. (#5394)

* Move `Brig.Effects.SFT` in `Wire.SFT`. (#5395)

* In multi-domain (multi-ingress) mode, the `wire-ingress` chart now applies the
  `httpRoute.annotations` passthrough to every per-domain HTTPRoute, so external-dns
  weighted-record annotations (set-identifier/aws-weight) work across all backend
  domains. The `service.create` toggle also applies in multi-domain deployments. (#5307)

* Extract MLS key-package handling into a subsystem and split Cassandra access into a dedicated store. (#5368)

* Added partial indexes and rewrote the meetings cleanup query so the background
  worker stays fully index-backed as the `meetings` table grows:
  - `idx_meetings_recurrence_eff_end` on `GREATEST(end_time, recurrence_until)`
    for bounded recurring meetings (covers the recurring branches of the list and
    cleanup queries).
  - `idx_meetings_end_time_nonrecurring` on `end_time` for non-recurring meetings,
    so cleanup can find expired non-recurring meetings without scanning
    not-yet-expired recurring rows whose original slot is long past.
  `getOldMeetingsImpl` now issues one bounded, index-backed query per meeting kind
  and merges the two batches. (#5328)

* Added a `meetings_recurrence_consistency` CHECK constraint so the recurrence
  columns can never be left in a partially-set state (frequency is the master
  switch; interval is required when set; recurrence_until stays optional for
  open-ended recurring meetings). (#5328)

* The wire-ingress and nginx-ingress-services charts now expose annotation
  passthroughs (`httpRoute.annotations` on the HTTPRoutes, `ingress.annotations` on
  the Ingresses), so external-dns weighted records (set-identifier/aws-weight) can
  be attached to both routers for a zero-downtime nginx-to-Envoy DNS cutover.
  wire-ingress also gains a `service.create` toggle (default true) to reuse the
  backend Services owned by nginx-ingress-services while both run in parallel. (#5358)

* Make haddocks more readable. (#5446)

* When using the wire-ingress provided EnvoyProxy, ensure the request path's query string is removed from the logs, to ensure access_tokens passed as query string are not logged. Browsers are required to pass them on a query string on some endpoints such as /await. (#5361)

* Moved the following endpoints from development version V17 to the new development version V18: `PUT /conversations/:domain/:cnv/members` (rejection of replacements that would leave a group adminless), `PUT /teams/:tid/features/preventAdminlessGroups` (duration-string request body), and `POST /register` (403 for SCIM-managed users changing their name). V17 behaves like V16 for these endpoints. API version V18 was created as a development version; V17 remains a development version until finalized. The changelog entry for the moved members endpoint is parked in `changelog.d/99-pending/`, which `mk-changelog.sh` and `mk-cleanup.sh` now skip. (#5468)

* Automate license header updates in treefmt. (#5481)

* Cannon now logs an error when registering a client's remote presence with
  Gundeck fails, so operators can tell this apart from an actual
  websocket/network issue (e.g. `PongTimeout` caused by Gundeck losing its Redis
  connection). (#5454)

* The alpine base images used by the `cannon-configurator` initContainer (`wire-server`
  chart) and the `job-done` container (`cassandra-migrations` chart) are no longer
  hard-coded. They can now be set via `cannon.configuratorImage.{repository,tag,pullPolicy}`
  in the `wire-server` chart and `jobDoneImage.{repository,tag}` in the
  `cassandra-migrations` chart.

  The default was bumped from `alpine:3.21.3` to `alpine:3.24.1`, since alpine 3.21
  reaches end-of-support on 2026-11-01. The local integration stack's `init_vhosts`
  container also moved from `alpine/curl:3.14` (an Alpine 3.14 image last published
  in 2021) to `alpine/curl:8.21.0`.

  Operators who mirror images into a private registry should make sure the new
  `alpine:3.24.1` tag is cached, or override `repository` to point at their mirror.

  The chart release tooling (`hack/bin/set-wire-server-image-version.sh`,
  `hack/bin/set-chart-image-version.sh`) now anchors its version stamping to
  `repository: quay.io/wire/` lines instead of matching `tag:` by indentation, so
  third-party image tags in `values.yaml` are no longer overwritten with the
  wire-server release version. (#5408)

* Updated email templates to v1.0.155 (#5344)

* Fix `#sbom` Nix env / sbomnix usage by upgrading to latest stable version of
  the latter. The issue was introduced by upgrading `nixpkgs` to 26.05.

* brig: Remove /i/users/rich-info (#5384)

* remove sftd_disco (now lives in wireapp/wire-avs-service) (#5056)

* Use wire image mirror for integration tests as `public.ecr.aws/bitnami/` is no
  longer available
  (https://aws.amazon.com/blogs/containers/bitnami-image-removal-from-ecr-public/).
  Docker Hub has strict rate-limiting. So, in lieu of better options, we now use
  our own image cache at `quay.io/wire/mirror-images`. (#5360)

* Internal: `meetings.tzid` is now `NOT NULL`, backfilled to `Europe/Berlin`.
  `end_time` is the source of truth (there are no `duration`/`duration_original`
  columns). (WPB-27553) (#5391)

* The `Z-Host` header has been treated as domain, but used as `Text`.
  De-serializing and thus using it as `Domain` increases type-safety and ensures
  domain related semantics; e.g. case insensitivity in equality checks.
  This solves a `FUTUREWORK` remark which was around for quite some time. (#5320)


## Federation changes


* `deeplink.json` now contains a new optional field `supportEmail` that may be used by clients. (#5351)


# [2026-07-07] (Chart Release 5.34.0)

## Release notes


* Breaking change: the `meetings` team feature flag is now disabled and locked by default. (#5292)


## API changes


* `cellsInternal` in API version `v17` now exposes storage quotas as `totalLimitBytes` and `perUserQuotaBytes`. `totalLimitBytes` is optional for backward compatibility with existing records, any negative value for either field is accepted as unlimited, and unlimited values are returned as `-1`. (#5271)

* - In API version v17 `POST /register` may now return a new `403 managed-by-scim` error when a SCIM-managed pending user changes the display name during registration
  - The `GET /teams/invitations/info?code=...` response may now include the optional `managed_by` field (#5268)

* In API version `v17`, `preventAdminlessGroups` feature config updates should use
  duration string fields `deletionTimeoutDuration` and `reminderTimeoutDurations`.
  Feature config responses include both the new duration fields and the legacy
  day-based `deletionTimeout` and `reminderTimeouts` fields for backwards
  compatibility. API versions before `v17` continue to accept the legacy
  day-based fields. (#5308)

* Added `PUT /meetings/:domain/:id/invitations` to replace the full list of invited emails of a meeting. (#5285)

* Added `MeetingConversation` as a new `GroupConvType`. Conversations can now be
  created with `group_conv_type: "meeting"`. (#5296)

* Previously, `POST /sso/get-by-email` and `GET /sso/initiate-login` endpoints
  treated an IdP as globally configured for all domains when there was only one
  for a team. This led to information leakage and confusion. Now, these endpoints
  always treat IdPs as bound to a domain when multi-ingress is configured. I.e.
  IdP domain and request domain must match, otherwise an error is returned.

  To align with the others, this check is also added to the `HEAD /sso/initiate-login`
  pre-check endpoint. (#5291)


## Features


* Prevent adminless groups (#5254, #5256, #5260)

* Changed the `backgroundEffects` team feature flag to be disabled by default (still unlocked). (#5269)

* Add `idpCertFingerprintAllowlist` configuration to restrict IdP certificates by
  fingerprint. This setting only changes the behaviour of wire-server if
  configured. So, no e.g. migration or action is required as long as this feature
  is not intended to be used. (#5272)


## Bug fixes and other updates


* Do not allow changing the profile name during registration for SCIM users (#5268)

* Fix recurring meetings disappearing from `GET /meetings/list` (and
  `GET/PUT/DELETE /meetings/{id}`, the invitation endpoints, and the background
  cleanup worker) once the original time slot passed. Expiry and cleanup now
  account for `recurrence.until`; open-ended recurring meetings (no `until`) never
  auto-expire. (#5309)

* Bugfix: backgroundEffects feature flag was not configurable at the helm chart level. Now it is. (#5300)

* Fix MLS participant adds on meeting conversations by granting `InviteAccess`
  alongside `PrivateAccess` when creating the underlying conversation. Without
  `InviteAccess`, Galley rejects member joins after MLS commits with 403
  `access-denied`. (#5305)

* Fix CSP headers for SAML endpoints. These were falsely emitted for *versioned* SAML endpoints. (#5288)


## Internal changes


* Fixed flaky cross-domain integration tests by pre-warming the static federation path (domain1 <-> domain2) once in test setup (#5312)

* Added logging on stale MLS commits in subconversations (#5251)

* Extend the conversation Code store to support meeting access codes in addition to conversation codes. Adds a backwards-compatible `target` column to the `conversation_codes` Postgres table (defaults to `'conv'`); the Cassandra store continues to serve conversation codes only. Foundational work for meeting access codes. (#5281)

* Background worker now builds conversation subsystem config from the loaded Galley config and no longer fetches it over internal Galley RPC. (#5313)


# [2026-06-12] (Chart Release 5.33.0)

## Release notes


* The background-worker migration timeout configuration was renamed from `migrateConversationsOptions` to `migrationOptions`. The old key is no longer read, so update any custom Helm overrides to the new name to avoid unexpected defaults. (#5244)

* Add public `/meetings` endpoints to galley nginz routing (WPB-26338). (#5258)

* Support for the kyber based hybrid post quantum ciphersuite was removed, because it is not supported by wire branch of openmls. (#5224)


## API changes


* In API version V16 `DELETE /conversations/:domain/:cid/members/:domain/:uid` may return a new error 403 `adminless-conversation` (#5254)

* Remove redundant "get-app" end-point (use `POST /list-users` instead). (#PR_NOT_FOUND)

* Finalize API version v16 and create new dev version v17. (#5257)


## Features


* Enforced history client invariants for conversation history sharing: enabled requires exactly one history client, disabled requires none. (#5217)

* Prevent adminless groups (#5254, #5256)

* Added a team feature to configure adminless group prevention. (#5233)

* Added a team feature flag for background effects. (#5246)

* nginx-ingress-services: allow a federator-only cert-manager issuer (e.g. AWS Private CA via AWSPCAClusterIssuer) by setting federator.tls.issuer.{name,kind,group} without having to enable the global tls.useCertManager flag. The wildcard-backed federator-certificate-secret is suppressed in that case so cert-manager can own the secret. (#5249)

* Allow storing user data in PostgreSQL.

  This is currently not the default and is experimental. The migration path from Cassandra is yet to be implemented.

  However, new installations can use this by configuring the wire-server Helm chart like this:

  ```yaml
  galley:
    config:
      postgresqlMigration:
        user: postgresql
  ```

  (#4951)


## Bug fixes and other updates


* Reset the MLS group info on conversation reset (#5229)

* Refresh ES index after app update, emit event. (#5231)

* Allow team members with role `Member` to browse collaborators. (#PR_NOT_FOUND)

* Make migration locks release safely on failure (#5238)

* Reduce connection usage and number of SQL queries for checking for pending PostgreSQL migration cleanup. (#5234)

* Reconnect and retry queries when the PostgreSQL server restarts (#5216)


## Internal changes


* Add meeting cleaner job in `background-worker`. (#5207)

* Integration test comparing different team-search end-points. (#5230)

* Add timeout and duration metrics to Cassandra-to-PostgreSQL migration options (#5244)

* Internal `/i/domain-registration` API made available for testing (#5245)

* Bump wire-server-enterprise submodule (introduces gitignoreSource Nix fix) (#5253)

* Fix SBOM generation scripts: stop merging stderr into stdout, which polluted the devShell and image name lists with nix warnings (#5264)

* wire-ingress chart: Add a ALPN ClienTrafficPolicy (#5228)


# [2026-05-12] (Chart Release 5.32.0)

## Release notes


* - `postgresMigration` now has a single source of truth in the Galley chart values. Galley, Brig, and background-worker all read their PostgreSQL migration settings from there.
  - To migrate domain registration data to PostgreSQL, set `postgresMigration.domainRegistration` to `migration-to-postgresql`, run the background-worker migration with `migrateDomainRegistration: true`, and switch the setting to `postgresql` after completion.
  - The domain registration migration covers these Cassandra tables:
    `domain_registration`, `domain_registration_by_team`, and `domain_registration_challenge`. (#5195)


## API changes


* Discontinue redundant end-point for fetching user clients. (#5222)


## Documentation


* Improve swagger API docs. (#5220)


## Internal changes


* New `wire-ingress` Helm chart — Gateway API / Envoy Gateway replacement for `nginx-ingress-services`. Not yet production-ready. (#5150)


# [2026-05-08] (Chart Release 5.31.0)

## API changes


* `GET /teams/:tid/size` response body lists `teamSizeRegulars`, `teamSizeApps`. (#5213)


## Features


* `DELETE /meetings/:domain/:meetingId` for deleting meetings. (#5066)


## Bug fixes and other updates


* Fix: Inconsistent removal messages across local and federated conversation members (#5210)

* Do not count apps as paying users. (#5213)

* brig-index: Continue indexing even when an invalid user is found in the DB (#4839)

* Postgres: Index the parent_conv column in the conversation table (#5205, #5209, #5205)


## Internal changes


* Consolidate brig/galley api access effects from spar into wire-subsystems.

  NB: calls to internal galley end-points were *sometimes* propagating unexpected errors (eg. 400) to the client, sometimes they were turned into a fixed 5xx error.  we now consistently do the latter, which is more accurate (we don't want this to ever happen). (#5189)

* Using a random-generated index name to stabilize `testSearchNoExtraResults` (`brig-integration`). (#5198)

* Move conversation-related operations into a unified Polysemy `ConversationSubsystem` effect across the wire-server codebase. (#5126)

* Move meetings feature check from galley service layer into the MeetingsSubsystem interpreter, ensuring the check is enforced consistently within the subsystem. (#5214)

* Add tools/mlsstats to the Docker images to be built in CI runs.
  mlsstats Helm chart now supports pod identity: ServiceAccount with configurable annotations is created and referenced by the CronJob pod, enabling OIDC-based AWS credential injection instead of static keys. AWS_EC2_METADATA_DISABLED is set so the AWS SDK uses web identity tokens on non-EC2 nodes. Secret creation is skipped when no static credentials are provided. (#5200)

* Add zone-level topologySpreadConstraints to nginz deployment so pods are spread evenly across availability zones, ensuring traffic reaches all AZs when zone-aware routing is in use.
  topologySpreadConstraints are now configurable via values.yaml (defaulting to zone + hostname spreading), allowing chart users to customise pod scheduling without patching the chart. (#5208)


# [2026-04-20] (Chart Release 5.30.0)

## Release notes

* Since 5.29 was broken and you should have skipped it, you are about to upgrade from 5.28 to 5.30 in one step.  This has been tested and should work.  Please consult the release notes from both 5.29 and 5.30 for changes w.r.t. 5.28.

* `background-worker` now reuses `galley`'s configmap and secrets for cassandra, postgres and federation domain settings. This removes redundant settings and keeps the two services aligned. No operator action is strictly required; however, we advise removing the `background-worker` value overrides for galley's cassandra, postgres, and federation domain settings, as they are duplicated and no longer needed:

    - background-worker.config.cassandraGalley
    - background-worker.config.postgresql
    - background-worker.secrets.pgPassword
    - background-worker.config.federationDomain (#5180)

* Operators upgrading from the previous wire-server chart release, where the service charts were consolidated into the umbrella chart, must now set `tags.proxy` explicitly again.

  If your currently installed values no longer contain a `proxy` tag because of that consolidation, add one before upgrading to this release and set it to the intended state:
  - `tags.proxy: true` to deploy the `proxy` chart
  - `tags.proxy: false` to keep the `proxy` chart disabled (#5161)

* The Restund helm chart and code stops being supported and shipped. If you have not already, please migrate to coturn which continues to be supported. (#5162)


## Features


* Send team.member-join to all apps in team. (#5187)


## Bug fixes and other updates


* Remove the Server response header value for entire API. (#5179)

* Integration tests for user events when user type is app.  Replace redundant app-created event with team.member-join. (#5139)

* (Un-)suspend apps if en-/disabled in the team. (#5177)

* Apps from outside own team do not appear in contact search. (#5173)

* Fix: apps cannot form connections accross teams.  Integration test for cross-team conversations working with apps as expected. (#5171)

* Prevent password reset for SAML users (#5191)

* Remove apps from conversations when apps are disabled in conversation. (#5176)

* Fix: allow removal of bots from conversation after switching it to MLS. (#5186)

* Hotfix: handle NULL in brig-cassandra:user.user_type. (#5193)

* Fix bug where the mls-users tool would crash for users with null `supported_protocols` (#5190)


## Documentation


* Make schema-profunctor schema names derived and avoid name clashes between scopes. (#5151)


## Internal changes


* Propagate error from brig on stern API call `GET i/domain-registration/:domain` (#5179)

* The status code for rate limit responses from nginz and cannon is now configurable and set to 420 per default (#5154)

* Moved code from galley to ClientSubsystem (#5154, #5147, #5157, #5156, #5165, #5168)

* The defaults in k8ssandra-test-cluster should now work for both a fresh cassandra 4.1 pod as well as an upgrade of an existing previous k8ssandra-test-cluster deployment. We assume k8ssandra-operator helm chart version 1.20.2. (#5091)

* Use sbomnix to generate SBOMs for Nix-built Docker images and devShells. Adjust Helm chart values for inlined wire-server chart. (#5167)

* Remove tom-bombadil SBOM creation targets from `Makefile`. There's a better approach to create SBOMs in place (in `Makefile` and CI). (#5181)


# ~~[2026-03-24] (Chart Release 5.29.0)~~


## This release is broken. Please upgrade from 5.28 directly to 5.30!


## Release notes


* Helm chart refactoring: several core services were migrated from wire-server subcharts into the umbrella chart templates (`charts/wire-server/templates`).

  Moved as core services:
  - `background-worker`
  - `brig`
  - `cannon`
  - `cargohold`
  - `galley`
  - `gundeck`
  - `proxy`
  - `spar`

  As a result, dependency tags for moved services are obsolete for the current wire-server chart, because these services are no longer resolved through `requirements.yaml` dependencies. In particular, `tags.brig`, `tags.galley`, `tags.cannon`, `tags.cargohold`, `tags.gundeck`, `tags.proxy`, and `tags.spar` are no longer needed for wire-server deployments.

  Operator note: during upgrade, rendered manifests will show metadata/source changes (for example chart labels and template source paths). This is expected from the inlining refactor and may trigger a one-time rollout due to checksum annotation changes.

  Compatibility note: for standard wire-server deployments this is not expected to be breaking, because the moved core services were not toggled off via tags in default/in-repo environments. However, this is a breaking change for custom deployments that previously disabled any of these services via wire-server dependency tags (`tags.<service>: false`), because those tags are now obsolete after inlining. (#5085)

* Rate-limit status codes in `nginz` and cannon's embedded `nginz` are now configurable via Helm values.

  Compatibility note: the default remains `420`, so this does not change behavior for existing deployments and requires no direct operator action. (#5124)

* Remove the old `metallb` wrapper chart. This hasn't been published or updated
  for quite some time. Even the Docker images weren't available anymore. (#5111)


## API changes


* Require admin password for refreshing app cookies (`POST /teams/:tid/apps/:uid/cookies`). (#5129)

* Add `"app"` attribute to `GET /list-users`, `GET /users/:dom/:uid`; make `GET /teams/:tid/apps`, `GET /teams/:tid/apps/:uid` return same schema as `GET /list-users`. (#5070)

* `GET /teams/:tid/search` response contains user types now (app or regular). (#5074)

* - remove pict attribute from GetApp
  - remove metadata attribute from GetApp
  - inline GetApp fields into NewApp
  - make CreatedApp.user contain UserProfile (which includes app info)
  - rename GetApp to AppInfo
  - remove AppInfo.{name,assets,accentId} (redundant user data) (#5115)

* Create new API version V16 and finalize API version V15. (#5121)


## Features


* Add meetings listings endpoint `/meetings/list`. (#5109)

* Add Wire Meetings add invitation endpoint `POST /meetings/:domain/:id/invitations` (#5132)

* Add Wire Meetings delete invitation endpoint `POST /meetings/:domain/:id/invitations/delete` (#5136)


## Bug fixes and other updates


* Claiming key packages for a deleted user now returns a client error instead of a server error (#5113)

* backoffice/stern: fix Swagger UI for comma-separated list query parameters (#5108)

* Streamlined and fixed team feature config `validateSAMLemails` (#5114)

* When the admin creates a new app cookie, all previous ones must be revoked. (#5149)

* charts/elasticsearch-index: Allow configuring postgresql (#5092)

* charts/wire-server: Fix nil pointer errors in merged subchart templates when optional values (brig.turn, rabbitmq TLS, cassandraBrig/cassandraGalley) are not provided (#5112)

* Improve error message when failing to parse group ID (#5089)


## Documentation


* Updated docs for the team feature `validateSAMLemails` (#5118)


## Internal changes


* The status code for rate limit responses from nginz and cannon is now configurable and set to 420 per default (#5124)

* Add curl to integration test failure reports. (#5048)

* Add `UserType` fields in various data types. (#5074)

* Progressively move away from singletons to type class to allow progressive migration to `wire-subsystems` of Galley's actions.
  Drop `Galley.Intra.Util`,`Galley.Effects`,  `Galley.API.MLS.Commit`, and `Galley.API.Push`.
  Break dependencies to `Opts`/`Env`.
  Split `ConversationSubsystem.Interpreter` `Galley.API.Federation` (#5075, #5081, #5086, #5087, #5098, #5101, #5102, #5103, #5104, #5110, #5145, #5148)

* Logging Wire-Client, Wire-Client-Version and Wire-Config-Hash headers in nginz (#5123)

* Refactor scripts to alleviate SonarQube warnings (#5097)

* Consumable notifications are now disabled (#5116)

* The fields `code`, `label`, and `message` where added to the inconsistent group state error response of `POST /mls/commit-bundels` (#PR_NOT_FOUND)

* Refactor Category: from ADT to Text. (#5120)

* Moved TeamVisibilityStore operations into TeamStore (#5137)

* Moved TeamNotificationStore to wire-subsystems (#5138)

* Moved CustomBackendStore to wire-subsystems (#5135)

* Moved TeamMemberStore, interpreter, and ListItems interpreters for Team to wire-subsystems (#5140)

* `sbomqs` has been unused for years now. Thus, dropping it from our Nix env. (#5144)

* Adjust the `default` Nix flake `devShell` such that `nix develop` is usable. (#5127)

* Create and upload SBOMs for Helmfile, docker-compose and Helm charts. (#5122)


# [2026-03-03] (Chart Release 5.28.0)

## Release notes


* The following Helm charts changed in this branch:
  - `charts/demo-smtp`
  - `charts/fake-aws-ses`
  - `charts/fake-aws-sns`
  - `charts/legalhold`

  Image field overrides are supported via split values (`repository` + `tag`) in the changed charts.
  There are backward incompatibilities if old string-style image overrides are still used. (#5015)

* Cassandra (`brig.user`) now keeps track of user types, only for newly created users.  **Read this paragraph if you have already created apps before their official support:** For existing users and bots, the user type is inferred, but existing apps will show as regular users.  Please remove those users from your team and create them again. (#5022)

* Starting in this version, wire-server is tested against cassandra (4.1.x). The codebase is compatible with cassandra 3.11, 4.0, and 4.1. But going forward, only 4.1 or newer will get tested. We recommend you eventually upgrade cassandra to 4.1.x. (#5062)


## API changes


* `PUT /teams/:tid/apps/:uid` for app metadata update. (#5053)

* `GET /teams/:tid/apps` now includes app ids in response. (#5057)


## Features


* Add Meetings API for creating and managing scheduled meetings.

  New endpoints:
  - `POST /meetings` - Create a meeting with title, start/end times, recurrence patterns (daily, weekly, etc.), and invited emails. Each meeting creates an associated MLS conversation.
  - `GET /meetings/:domain/:meetingId` - Retrieve a meeting by ID. Accessible to the meeting creator or any conversation member.

  Features:
  - Recurring meeting support with configurable patterns and end dates
  - Trial status: personal users receive trial meetings, paying team members receive non-trial meetings
  - Meeting expiration: old meetings are automatically filtered based on a configurable validity period (#4918)

* `PUT /meetings/:domain/:meetingId` for updating meetings.

  Supported fields:
  - `startTime`, `endTime` - update meeting time (must be valid: start < end)
  - `title` - update meeting title
  - `recurrence` - update recurrence pattern

  Authorization: only the meeting creator can update the meeting. (#5065)

* Ephemeral users are now allowed to upload and download files (#5016)

* Pass optional cookie label on initiating the SSO login flow (#5049)


* Revoke cookie with same label on login (#5055)

* Emit new event `user.session-refresh-suggested` on cookie revocation (#5060)

* New public system setting for nomad profiles support (#5077)

* Print better error logs even when errors are overwritten to be hidden from the users (#5000)

* Add history metadata support to channels. Channels now have a new field `history` which can be set on creation and updated by admins. (#4991)

* Send an email to team admins and owners when an IdP is changed via API (create,
  update, delete). This behaviour is for now only enabled for multi-ingress
  setups. (#4987)

* Add `/sso/get-by-email` endpoint to retrieve SSO codes by user email address.
  This will enable clients to fetch SSO codes and not have to ask the user for
  them.

  This feature is turned off by default and can be enabled in `spar` by setting
  the `enableIdPByEmailDiscovery` flag. Multi-ingress domains are taken into
  account to find the right SSO code to use. Users must have been created via
  SCIM; non-SCIM users are ignored. Please refer to the documentation for further
  information. (#5024)


## Bug fixes and other updates


* Delete app when removing a user from a team. (#5046)

* Listing users never excludes apps on grounds of not having an identity. (#5029)

* cannon: Do not report status code 500 when websocket is closed due to client
  errors (#5045)

* Remove ModifyConversationHistory permission (#5027)

* The backend is now able to accept commits in the presence of duplicated remove proposals (#4999)

* Repair user key inconsistency when inviting user (#5031)

* Repair user key inconsistency on registration
   (#5050)


## Internal changes


* Made hard coded images in helm charts configurable (#5015)

* Fix: create team members for apps in galley, not just brig users. (#4970)

* Change `GET /i/users` on brig to never return users with status `Deleted`.

  This shouldn't change backend behavior, except for avoiding some race
  conditions involving user deletion and fetching. (#5052)

* Request-Id is now correctly propagated in `cannon` and `cargohold` (#5073)

* Integration tests: test lib now supports `shouldMatchShape` for json schema assertions. (#5057)

*  # Move conversation creation logic to wire-subsystems

   - Moved conversation creation logic from `Galley.API.Create` to `Wire.ConversationSubsystem.Interpreter`
   - Relocated utility modules:
     - `Galley.API.Error` → `Galley.Types.Error`
     - `Galley.API.One2One` → `Wire.ConversationSubsystem.One2One`
     - `Galley.API.Util` → `Wire.ConversationSubsystem.Util`
     - `Galley.Effects.UserClientIndexStore` → `Wire.Effects.UserClientIndexStore`
   - Removed `Galley.Validation` module (functionality moved to interpreter)
   - Updated `background-worker` configmap:
     - Added `galley` endpoint configuration to template
     - Added `galleyEndpoint` field to environment
     - Updated `Registry` to call `getConfiguredFeatureFlags` and provide flags via `runInputSem`
   - Added roundtrip and golden tests for:
     - `ConversationSubsystemConfig`
     - FeatureDefaults types: LegalholdConfig, SSOConfig, SearchVisibilityAvailableConfig


* cannon chart: allow optional extra command line args to pass to the cannon process (#5023)

* cannon chart: add scheduling options for node selector, affinity, and tolerations (#5020)

* Updated email templates to v1.0.148 (#5003)

* Federator helm chart: by default remove the CPU limit (and throttling). A limit can still be specified. (#5076)

* Move `IdPConfigStore` to `wire-subsystems`. This will enable using it in other effects. (#5011)

* Upgrade wire-server's Nix env. Switch to nixpkgs `nixos-25.11` (the release branch). (#5032)

* Update `libzauth-c`'s dependencies. (#5039)


## Federation changes


* Support external cert-manager issuers (e.g. AWS PCA) for federation TLS by adding optional `group` field to `federator.tls.issuer` and making certificate `duration`/`renewBefore` configurable via `federator.tls.duration` and `federator.tls.renewBefore` in nginx-ingress-services chart. (#5025)


# [2026-02-04] (Chart Release 5.27.0)

## Release notes


* Team features can now be migrated from Cassandra to Postgres. To migrate:
  - Set galley `postgresMigration.teamFeatures` to `migration-to-postgresql`.
  - Enable the background-worker flag `migrateTeamFeatures=true` to run the backfill.
  - Monitor the `wire_team_features_migration_finished` metric to confirm completion.
  - Switch `postgresMigration.teamFeatures` to `postgresql` and restart Galley and background-worker.
  - Once fully cut over, drop the Cassandra `team_features_dyn` table. (#4979)


## API changes


* Filter user search by type: `GET /search/contacts?q=...&type=regular,app` (#4986)


## Bug fixes and other updates


* Fix Brig's emails templates fetch script. (#4878)

* Add mls-duplicate-public-key error to swagger (#4996)

* Set idle timeout on HTTP connections to 30s. Set ping interval to 15s in cannon,
  missing two pings will cause the connection to close. This also removes ability
  for the client to control the ping interval. (#4992, #4992)


## Internal changes


* Migration from Cassandra to Postgres of Team Features (#4982, #4983, #4979)

* Add an `AGENTS.md` file to provide basic information about the project to AI
  tools. (#4993)

* Add net_connections condition to liveness probe of brig pod (#4990)

* cannon: Add /websocket endpoint which is the same as /await (#5001)


# [2026-01-26] (Chart Release 5.26.0)

## Release notes


* User search provides information about user type (regular, app, legacy bot) now.  Also, Elasticsearch re-indexing requires postgres access now.  If you run `brig-index` directly anywhere, make sure to add the relevant settings.  The Elasticsearch index must be refilled from Cassandra in order for the changes to the search results to take effect.  See https://docs.wire.com/latest/developer/reference/elastic-search.html?h=index#refill-es-documents-from-cassandra (#4913, #4957)

* Conversation codes can now be migrated to PostgreSQL. For existing installations:
  - Set `postgresMigration.conversationCodes: migration-to-postgresql` in both `galley` and `background-worker`.
  - Run the backfill with `migrateConversationCodes: true`.
  - Wait for `wire_conv_codes_migration_finished` to reach `1.0`.
  - Switch to `postgresMigration.conversationCodes: postgresql` and disable `migrateConversationCodes`. (#4961)

* The background-worker defaults for the postgres migration now match galley and point to cassandra (previously postgres). This currenlty only affects the background job, which is not expected to run before postgres is in use. However, if you relied on the defaults after migrating to postgres, please update your config to keep using postgres. (#4965)

* Drop support for kubernetes versions below 1.27 (#4969)


## API changes


* New end-point `GET /teams/:tid/apps` listing all team apps. (#4960)

* Add `type` field to search results received from `GET /search/contacts` (#4913)


## Features


* nginx-ingress-services: Add `federator.tls.issuer` option to use a separate ClusterIssuer for federation mTLS certificates. (#4964)

* Log changes to IdP configurations made via the IdP REST API to syslog. (#4935)

* Allow commit bundles to contain one application message. The message must be for the epoch *after* the commit, and it gets sent after the commit has been accepted. (#4929)


## Bug fixes and other updates


* `background-worker`'s default settings for `postgresMigration` have been correctly set to `cassandra`. (#4965)


## Internal changes


* Circumvent potential performance issue with `TVar (Map ...)` (#4948)

* Migration of conversation codes from cassandra to postgres (#4959, #4961)

* - Test for team and user email templates added
  - Refactoring to make email rendering testable
  - Removed SMS and call templates (#4699)

* Drop `cryptobox`, handle prekey in pure Haskell. (#4719)

* Move Feature Flags read to `wire-subsystems`. (#4918, #4974)

* Federator: Replace Linux-only hinotify with cross-platform fsnotify library
  for certificate file monitoring. This enables native file system watching
  on both Linux and macOS, removing the need for platform-specific stubs. (#4955)

* Simplify and modernize the Nix setup of `rusty-jwt-tools`. This includes
  updating to version `0.14.0`. (#4952)


# [2026-01-13] (Chart Release 5.25.0)

## Release notes


* Operators: if you override `galley.settings.featureFlags.cells` in your Helm values, update your override to include the newly required cells config fields (channels/groups/one2one/users/collabora/publicLinks/storage/metadata); if you use the chart defaults, no action is needed. (#4903)


## API changes


* Create new API version V15 and finalize API version V14 (#4942)

* The `PUT /teams/:tid/features/cells` endpoint has changed in API version V14 and requires additional config values. (#4903)

* Add new fields to apps: category, description, creator (#4879)

* Add "get app" endpoint to Brig (`GET /teams/:tid/apps/:id`) (#4879)

* Add [pagination to SCIM groups](https://datatracker.ietf.org/doc/html/rfc7644#section-3.4.2.4) in Spar /scim/v2/Groups


## Features


* Add `meetingsPremium` feature flag to distinguish premium teams from trial teams. Meetings created by premium team members are marked as non-trial. Public endpoints: GET/PUT /teams/:tid/features/meetingsPremium. Internal endpoints: GET/PUT/PATCH /i/teams/:tid/features/meetingsPremium and lock status management.

  Add `meetings` feature flag to control access to the meetings API. When disabled, all meetings endpoints return 403 Forbidden. The feature is enabled and unlocked by default. Public endpoints: GET/PUT /teams/:tid/features/meetings. Internal endpoints: GET/PUT/PATCH /i/teams/:tid/features/meetings and lock status management. (#4915)

* New team feature config `cellsInternal` (#4889, #4907, #4940)

* The `cells` feature flag now contains a set of additional configuration values (#4903)

* nginx-ingress-services chart: Add support for cert-manager Certificate
  privateKey rotation policy configuration. This allows preserving private
  keys across certificate renewals for client key pinning scenarios.

  Configuration options:
  - `tls.privateKey.rotationPolicy` - for ingress certificates
  - `federator.tls.privateKey.rotationPolicy` - for federator certificate

  Setting rotationPolicy to "Never" preserves the private key, enabling
  scenarios where clients pin the server's public key rather than the
  certificate itself. (#4945)

* Allow configuring page size and parallelism for conversation migration to
  PostgreSQL. This can be configured like this:

  ```yaml
  background-worker:
    config:
      migrateConversationsOptions:
        pageSize: 10000
        parallelism: 2
  ```
  (#4904)

* Introduce new metrics for better tracking of conversation migration to postgresql:
  1. `wire_local_convs_migration_failed`
  2. `wire_user_remote_convs_migration_failed`

  If any of these become `1`, it means the migration has failed. The logs would
  contain the error. In order to restart the migration, the background-worker must
  be restarted. (#4891)

* Commits with a broken group info are now let through if the group was already broken (#4883)

* When a SAML IdP is created on a multi-ingress domain (implying that
  multi-ingress domains are configured in Spar) the domain is added as `domain`
  field to that IdP's `extraInfo` (`WireIdP` type in Haskell.) To avoid confusion
  in later lookups, at most one IdP can be configured per multi-ingress domain.
  If multi-ingress is not configured or it's not configured for the specific
  domain, no `domain` field gets added to the IdP. This guards against creating
  multiple IdPs and then assigning them to multi-ingress domains. Thus, users who
  don't use multi-ingress don't observe any change. This feature only opens the
  door to later provide an IdP for a multi-ingress domain. (#4778)


## Bug fixes and other updates


* Fixed notification endpoint returning an empty page with `hasMore=true` (#4871)

* Fix SCIM groups endpoint to only return SCIM-managed groups, not wire-managed groups (#4906)

* Fixed: change user idp, external_id  or emails via scim (scim user update / patch failed to update parts of `ValidScimId`). (#4887)

* Add `<?xml version="1.0" encoding="UTF-8"?>` to SAML/XML output. (#4898)

* Make Swagger schema instances for `GET /search/results` and `GET /teams/{tid}/search` distinct (#4921)

* Fix swagger docs for `GET` and `POST` on `/conversations/{cnv}/code` to show
  that the response will always include the `uri` field. (#4911)

* Reduce gc_grace_period for all conversation related tables to 1 day. This will
  help restart the postgresql migration after a day, if it fails mid way. Lowering
  it too much runs the risk of offline nodes resurrecting deleted data. (#4899)

* Make underlying users for apps findable from `GET /search/contacts` (#4920)

* Reject messages in MLS groups while in epoch 0. (#4811)

* Optimize Postgresql queries for getting conversation members (#4896, #4896)

* Since 5.23.23 (5866babe26f6b49511320dedb5b58a289ddcdbd4) RabbitMQ settings are
  mandatory for Brig in both, federated and non-federated setups. Unfortunately,
  this wasn't reflected in Brig's Helm chart. So, non-federated deployments were
  failing. (#4886)


## Internal changes


* Upgrade nixpkgs and dependencies (icluding GHC from 9.8 to 9.10) (#4909)

* Upgrade ormolu to match GHC 9.10. (#4923)

* Fix postgres migrations on CI test runs (#4931)

* Add `mls-users` tool to list all active users that don't support MLS. (#4888)

* Add a golden test for `IdP` (de-) serialization to ensure the format doesn't change due to future developments. (#4927)

* Explain MultiIngressSSO test helper functions a bit better. (#4882)

* Use nix flakes instead of niv and manually pinned git dependencies (#4933)


# [2025-11-26] (Chart Release 5.24.0)

## Release notes


* Background-worker configuration: required values when supplying your own Helm values

  Add the following fields under `background-worker`:

  - `config.federationDomain`
  - `config.postgresql`
  - `config.cassandraBrig`
  - `config.cassandraGalley`
  - `secrets.pgPassword`

  Notes
  - `config.cassandra` (for gundeck) already exists; no change needed.
  - `config.backgroundJobs` and `config.postgresqlPool` have defaults; override only if needed.
  - `config.postgresMigration.conversation` defaults to `postgresql`; change only if migrating conversations to PostgreSQL.
  - `config.brig` and `config.gundeck` endpoints have in-cluster defaults; override only if your service DNS/ports differ.

  PostgreSQL migration note
  - Conversation migration settings have to be aligned across galley and background-worker.
    See `docs/src/developer/reference/config-options.md` for the full migration steps and configuration details.

  (#4797)

* Starting this release, existing deployments can migrate the conversation data to
  PostgreSQL from Cassandra. This is necessary for channel search and management
  of channels from the team-management UI. It is highly recommended to take a
  backup of the Galley Cassandra before triggering the migration.

  The migration needs to happen in 3 steps:

  1. Prepare wire-server for migration.

     This step make sure that wire-server keep working as expected during the
     migration. To do this deploy wire-server with this config change:

     ```yaml
     galley:
       config:
         postgresMigration:
           conversation: migration-to-postgresql
     background-worker:
       config:
         migrateConversations: false
         postgresMigration:
           conversation: migration-to-postgresql
     ```

     Once set to `migration-to-postgresql`, do not switch back to `cassandra`.

     This change should restart all the galley pods, any new conversations will
     now be written to PostgreSQL.

  2. Trigger the migration and wait.

     This step will actually carry out the migration. To do this deploy
     wire-server with this config change:

     ```yaml
     background-worker:
       config:
         migrateConversations: true
         postgresMigration:
           conversation: migration-to-postgresql
     ```

     This change should restart the background-worker pods. It is recommended to
     watch the logs and wait for both of these two metrics to report `1.0`:
     `wire_local_convs_migration_finished` and `wire_user_remote_convs_migration_finished`.
     This can take a long time depending on number of conversations in the DB.

  3. Configure wire-server to only use PostgreSQL for conversations.

     This will be the configuration which must be used from now on for every new
     release.

     ```yaml
     galley:
       config:
         postgresMigration:
           conversation: postgresql
     background-worker:
       config:
         migrateConversations: false
         postgresMigration:
           conversation: postgresql
     ```

  (#4810)

* This release introduces a **breaking change** in the `databases-ephemeral` and `redis-ephemeral` Helm charts.

  The upstream Helm chart used for `redis-ephemeral` has been replaced to enable an upgrade to **Redis 7.4.6** (previously based on the Bitnami chart). As a result, the Redis service hostname has changed from
  `{{ .Release.Name }}-master` → `{{ .Release.Name }}`.

  Please update the `gundeck.config.redis.host` value in the `wire-server` configuration accordingly.

  The updated Helm chart only supports standalone deployments.

  If you are providing custom values to the `databases-ephemeral` or `redis-ephemeral` releases, make sure to review the documentation for `redis-ephemeral` and its upstream Helm chart to ensure compatibility with this update. (#4845)


## API changes


* Change `federation-not-implemented` error status from 500 to 422. (#4855)

* Create new API version V14 and finalize API version V13 (#4860)

* All events of type `conversation.*` would also contain a field `via` which can
  either be `"user"` or `"scim"`. When the value is `"scim"`, the `from` and
  `qualified_from` fields must be ignored. They exist only for backwards
  compatibility. (#4797)


## Features


* Allow collaborator permissions to be updated in a team. (#4697)

* Add support for SCIM managed UserGroup deletion. (#4833)

* Add `PUT /conversations/:domain/:conv_id/members` endpoint to atomically replace conversation members. (#4819,#4838)

* Add users of user groups to a channel in asynchronous background worker job (#4797)

* Add `GET /teams/:tid/channels/search` endpoint for listing and searching channels (#4821, #4836)

* Support migration of all conversation data to Postgresql. (#4810)

* Get scim groups by id with scim. (#4831)

* Return informative diagnostics on group info mismatch (#4788)

* Add field to mls feature for enabling group info diagnostics per team (#4788)

* Allow configuring postgresql pool paramters. In brig and galley helm charts, the paramters can be configured like this:

  ```yaml
  postgresqlPool:
    size: 100
    acquisitionTimeout: 10s
    agingTimeout: 1d
    idlenessTimeout: 10m
  ```

  (#4828)

* New metrics on postgres connection pool health.  Example:

  ```
  $ curl -s http://localhost:8082/i/metrics | grep wire_hasql_pool_session_count
  wire_hasql_pool_session_count 118.0
  ```

  Grep output for hasql to see all gauges and counters. (#4834)

* Add configurable `large_client_header_buffers` to nginz helm chart for handling large SAML SSO responses (#4816)

* Return an error when receiving a message or commit bundle for a conversation that is out of sync (#4854)

* Create user groups with SCIM. (#4848)

* Get scim groups by substring of displayName. (#4853)

* Return group members as part of the search result in SCIM groups. (#4859)

* Update / (de-)populate SCIM groups with SCIM. (#4829)


## Bug fixes and other updates


* Filter out non-searchable team members in `GET /teams/:tid/members` (#4826)

* Fixed: team admin attempting to manage a channel received 403 errors when they were also a member of that channel with `conversation_role` `wire_member` (#4847)

* The result of `GET /teams/:tid/channels/search` is now ordered case-insensitively (#4870)

* Make emails visible for team admin under `POST /list-users` (#4852)

* Fix kubectl image tag in reaper and restund charts to use correct version. v1.32.4 is the last tag of the 1.32 series. (#4827)

* Move `searchable` field matching from boost to filter part of the Elastic Search query. (This is a non-functional change, it only improves clarity.) (#4849)

* Disable out of sync MLS error on older backends (#4869)


## Documentation


* Updated OpenAPI docs for the `PUT /conversations/:domain/:id/members` endpoint (#4861)

* Add troubleshooting documentation for "414 Request-URI Too Large" errors during SAML SSO login (#4816)


## Internal changes


* Move /services/brig/deb/opt/brig/templates => libs/wire-subsystems/templates.

  (because it'll be needed in galley any moment now.) (#4830)

* Fix: Inappropriate 500 errors removed from BrigAPIAccess interpreter (#4865)

* Fix the `add-license` Makefile target and add missing license headers. (#4851)

* Keep track of out of sync mls groups (#4837)

* Remove unused `redis-cluster` chart (#4846)

* In the past, we built wire-server with Stack. Now, we’re using Cabal. Some traces of stack were still around in our project setup. These have been removed them to decrease build times and avoid confusion. (#4850)


# [2025-10-21] (Chart Release 5.23.0)

## Release notes


* Team user search role filter has been fixed and results now include each member's team role. Note: existing search index documents will only show roles after a reindex or when users get updated; newly created or updated users populate their role automatically. (#4728)

* Elasticsearch/OpenSearch mapping updated for team user search to support filtering by unverified email addresses. For the new filter `email=verified|unverified` on `GET /teams/{tid}/search` to work as intended, it is necessary to create a new index and re-index the data either by [migrating to a new index](https://docs.wire.com/latest/developer/reference/elastic-search.html?h=#migrate-to-a-new-index) or by [recreating the index](https://docs.wire.com/latest/developer/reference/elastic-search.html?h=#recreate-an-index-requires-downtime).

* Allow storing conversation data in postgres.

  This is currently not the default and is experimental.
  The migration path from Cassandra is yet to be programmed.

  However, new installations can use this by configuring the wire-server helm
  chart like this:

  ```yaml
  galley:
    config:
      postgresqlMigration:
        conversation: postgresql
  ``` (#4764)


## API changes


* Stub endpoints for enterprise provisioning (only in V13) (#4743)

* Finalize API Version V12, start new develop version V13. (#4817)

* The blocked domains feature
  (`optSettings.setCustomerExtensions.domainsBlockedForRegistration`) is now
  more strict: It is not only forbidden to register users with these domains in
  their email addresses, but also to change a user's email address to one of
  these domains.

  This affects the endpoints:
  - `/register` (as before)
  - `/activate/send`
  - `/users/{uid}/email`
  - `/i/self/email` (internal endpoint)
  - `/access/self/email`
  - `/i/teams/{tid}/invitations` (internal endpoint)
  - `/teams/{tid}/invitations` (#4624)


## Features


* Allow collaborator to be removed from a team. (#4694)

* Add PodDisruptionBudget for Backoffice (#4751)

* Implement user-groups channels association (`/user-groups/{gid}/channels`). (#4783)

* Implement `channels` and `channelsCount` in `user-groups` endpoints. (#4776)

* Add `enterprise-provisioning`, a CLI to batch provision various entities, currently, creates and associate channels to existing user-groups. (#4790)

* Brig: Add optional `email` query parameter to `GET /teams/{tid}/search` ("browse-team"). (#4774)

* Add feature flag for "simplified user connection requests" QR codes
  (`simplifiedUserConnectionRequestQRCode`). As it has been implicitly enabled
  before - there was no way to turn it off - it's enabled by default. (#4763)

* Added user group endpoints to nginz config (#4744)

* New endpoint to update the users of a user group (#4768)

* Include total count in user group list/search responses (#4773)

* Allow updates of SCIM users by SCIM even if E2EID is enabled (#4772)

* Add global `AssetAuditLog` feature flag (#4779)

* cargohold: add asset audit logging (#4782, #4784, #4787)

* Add `searchable` field to users, users who have it set to `false` won't be found by the public endpoint.
  Add `POST /users/:uid/searchable` endpoint where team admin can change it for user.
  Add `/teams/:tid/search?searchable=false`, where the query parameter makes it return only non-searchable users. (#4786)

* Add user group ids to team member search result (#4809)

* Add endpoint for a team admin to get a new app cookie (#4769)

* Introduce apps and the corresponding creation endpoint `POST /teams/:tid/apps`. (#4696)

* Add `stealthUsers` feature flag (#4803)

* Remove user from all user groups on deletion (#4781)

* Add `type` field to user profiles. The possible values are "regular" for regular users, "bot" for services and "app" for apps. (#4758)


## Bug fixes and other updates


* The role filter of the team search is fixed (#4728)

* Changed Swagger data type `Pict` from `{}` which is interpreted as `string` to
  `{"type":"object"}`. Also, static Swagger specifications of earlier API versions
  have been adapted. (#4785)

* Added nginz rules for missing endpoints (#4808)


## Documentation


* add documentation on setting up federated calling (#4796)

* Update multi-ingress deeplink documentation to have a better example (#4807)


## Internal changes


* Add a preStopHook to gundeck helm chart to avoid spurious 500s on gundeck restarts. (#4730)

* Add `hls.json` to `.gitignore`. It's only useful in specific editor setups. (#4747)

* New make rule and python script for creating `/postgres-schema.sql`. (not hooked into CI yet) (#4760)

* Add postgres dynamic query builder (#4812)

* charts/{redis-ephemeral,reaper}: switch away from non-working bitnami registry (#4792)

* Update kubectl, restund, redis-cluster, and rabbitmq images to use bitnamilegacy registry (#4791)

* Switch reaper and restund kubectl images to bitnamilegacy registry to ensure shell access compatibility (#4801)


# [2025-09-02] (Chart Release 5.22.0)

## Release notes


* Increase the default of `setChallengeTTL` from 2 to 7 days in Brig's Helm chart. (#4737)


## Features


* Introduce `galley.conversation.parent_conv` to support shadow conversations. (#4708)

* Add an endpoint to allow team admins to bulk add users to user groups. (#4712)

* Add member count to user group list endpoint. (#4714)


## Bug fixes and other updates


* Fix bug in reset logic for one2one conversations (#4735)


## Internal changes


* Refactoring of store effects in galley as a prerequisite for the postgres migration (#4732, #4738, #4740)


* Unused UserGroup User events were removed (#4734)

* Update `nixpkgs` (source of dependencies) to [latest of `unstable`
  channel](https://github.com/NixOS/nixpkgs/commits/c53baa6685261e5253a1c355a1b322f82674a824).
  This has no specific reason other than preventing tech-debt. (#4733)


# [2025-08-25] (Chart Release 5.21.0)

## API changes


* Create new API version V12 and finalize V11 (#4724)


## Features


* New team feature config for chat bubbles (#4711)

* New team feature config for apps (#4715)


## Internal changes


* Fix race condition during postgres migrations in integration tests (#4723)

* Improve logging on RabbitMQ connection (#4716)

* Add PodDisruptionBudgets to service charts; render only when replicas > 1 (#4720)

* charts/nginz: Make k8s dns resolver service configurable for nginz (#4726)


# [2025-08-08] (Chart Release 5.20.0)

## Release notes


* The wire-server now uses quorum queues for user notifications, communicating
  with cells and for watching dead lettered user-notifications. These were
  previously declared without any type making them "classic" RabbitMQ queues.

  The transition is unfortunately not automatic. There are no official clients of
  wire-server which use these queues, so in most cases there should only be two
  queues which need to moved over:
  1. cells_events
  2. dead-user-notifications

  If there are no other classic queues and no cells server is deployed, the steps
  of upgrade are very simple:

  1. Delete these queues
  2. Deploy the new version of wire-server

  Please note that rolling back this deployment would not be possible unless these
  queues are deleted again.

  In case there are other classic queues of format
  `user-notifications.<user-id>.<client-id>` or if a cells server is configured,
  then this ugprade would require some downtime. The steps are documented on
  RabbitMQ blog:
  https://www.rabbitmq.com/blog/2023/03/02/quorum-queues-migration#in-place-migration


## API changes


* New end-point `GET /user-groups?...` for filtering, sorting, and pagination. (#4607)


## Features


* Allow team collaborators with `implicit_connection` permission to create and query a One2One conversation with a team member. (#4692)

* Introduce new feature config `consumableNotifications`, it should be used by
  clients to determine whether they should use the consumable-notifications
  feature. This will not be enforced by the server. (#4689)

* Do not deliver client specific notifications to temporary clients. (#4703)


## Bug fixes and other updates


* Fix bug where reset action was returning "invalid-op" for non-group conversations (#4702)


## Internal changes


* Move user creation to UserStore (#4695)

* Fixed 504 errors when trying to reach services in other namespaces. (#4701)

* charts/nginz: remove nginz_disco script and sidecar container, and replace outside upstreams.txt file by an inline block, making use of 'resolve' keyword to directly reference DNS names inside the kubernetes cluster. (#4663)


# [2025-07-28] (Chart Release 5.19.0)

## Release notes


* Galley now requires a connection to PostgreSQL. This can be configured similar to brig using configs `galley.config.postgresql` and `galley.secrets.pgPassword`. Galley must use the same PostgreSQL instance as brig. (#4677)


## API changes


* Create new API version V11 and finalize V10 (#4510, #4684)


## Features


* New immutable feature config `allowedGlobalOperations` with MLS conversation reset option (#4671)

* Add endpoints to add team collaborators ("bots") and query all for a team. (#4659)

* Add option to check group info consistency on every MLS commit (#4670)

* Allow team collaborators to create team conversations. (#4677)


## Bug fixes and other updates


* Prevent typing indicator notification being send to own clients (#4658)

* background-worker: Set metric gauge `wire_background_worker_running_workers` to 1 when a worker is running instead of 0. (#4662)


## Internal changes


* The chart for `nginx-ingress-controller` has been removed (#4675)

* Do not log KilledByHttp2ThreadManager error thrown by http2 client (#4672)

* A rate limit error from an internal call to `i/users/:uid/reauthenticate` will now be propagated to the external caller (#4673)

* Dedicated error label for MLS leaf node signature validation failure (#4665)

* Include the new group ID in the MLS conversation reset event (#4669)

* Log AMQP consumer cancellations in backend notification pusher. (#4634)

* Decrease `backendNotificationPusher.remotesRefreshInterval` for local
  integration tests to give it a better chance to run between test executions. (#4634)

* Make `make devtest` make rule work for other packages. (#4667)


# [2025-07-11] (Chart Release 5.18.0)

## Release notes


* charts/cannon: There is a new configuration value called
  `config.notificationTTL`, this defaults to the same value as gundeck. If it is
  overriden in gundeck, it must also be overriden in cannon. (#4631)


## API changes


* Finalize API version V9 (#4645)

* Add the `TeamId` to the payload of `conversation.delete` events. The field's
  path is `team`. (#4618)


## Features


* Allow team admin to query channel data (#4633, #4635)

* Brig setting to en-/disable ephemeral user creation (#4630)

* Allow team admin to remove members from a channel (#4620)

* background-worker: New gauge metric `wire_background_worker_running_workers`,
  contains label `worker` for each worker. Set to `1` when the worker is running,
  set to `0` when the worker is not running. (#4652)

* cannon: Replace message count mechanism with detecting the end of initial sync (#4631)

* The /events websocket will close a connection when it detects client inactivity. The inactivity behaviour can be controlled by setting the cannon options `wsOpts.activityTimeout` and `wsOpts.pongTimeout`. After `wsOpts.activityTimeout` microseconds of client inactivity (including no pings), the server sends a ping, and waits for a corresponding pong for `wsOpts.pongTimeout` microseconds. If no pong is received within this time window, the connection is terminated. (#4636)


## Bug fixes and other updates


* Team name removed from team invitation email template (#4654)

* gundeck: Send push notifications to clients with `consumable-notifications` capability (#4626)

* Avoid returning duplicate user search results when handle matches exactly  (#4656)

* background-worker/dead-user-notifs-watcher: Reconnect when connection with RabbitMQ is broken (#4652)

* Generated Swagger docs differed from the ratified ones for versions up to V9
  regarding the `get-all-registered-domains`
  (`/teams/{teamId}/registered-domains`) endpoint: The `backend_url` became part
  of the `backend` object which should be introduced with V10. As teams do not
  set backend redirects this should not be seen in practice. (#4647)


## Documentation


* Add documentation on self-deleting messages and setting custom time-frames for operators (#4650)


## Internal changes


* Upgrade RabbitMQ to version 4.x locally and on CI (#4639)

* No ack for `message_count` event (#4625)

* More test on validation of scim-provisioned emails.  Cleanup of code and internal APIs. (#4617)

* Fix false positive warning of members not being present in remote conversations. (#4644)

* Updated email templates to v1.0.130 (#4648)

* Updated email templates to v1.0.133 (#4655)

* Limit the amount of unacknowledged messages the RabbitMQ notifications consumer
  receives to `100`. Beyond this limit, received messages have to be acknowledged
  to receive new ones.  This prevents overloading the consumer with new messages. (#4615)

* Timestamps for failing integration tests. (#4638)


# [2025-06-16] (Chart Release 5.17.0)

## Release notes


* Behavior of email validation in the context of SCIM user provisioning has changed: if your users receive a validation email on address change, you need to do nothing.  If they don't, the behavior changes: before this release, the email address was only used as SCIM external_id, not to send emails to the user, because there was no validation step.  With this release, the default behavior is that SCIM has the authority to auto-validate email addresses, and no further user action is needed.

  Consider changing the `validateSAMLEmails` feature flag value for some teams, or the default for your instance accordingly.

  The old behavior for `validateSAMLEmails == disabled` (no validation email, but also no valid email address) is not supported any more.  We suggest you use something as `external_id` that is not an email address if you want that.  (#4612)


## API changes


* Add a new endpoint `/mls/reset-conversation` which can be used to restore an MLS group that ended up in an invalid state for any reason. After resetting, the conversation has the same users, but the corresponding MLS group gets a new group ID and resets to epoch 0 with no clients.

  Users on backends that don't support reset are kicked out of the conversation upon reset, and no such user can join afterwards.

  A new event type `conversation.mls-reset` has been added, and is sent to all members of a conversation when it is reset. (#4558)


## Features


* Auto activate SAML emails if validateSAMLEmails feature is disabled (#4612)

* Add update, delete, add/remove users to UserGroups. (#4600, #4604, #4605)

* Send notifications on user group updates (#4600)

* Team admin can add user to a channel (#4574)

* Allow team admin to change the name of a channel (#4584)

* Endpoint to get the current server time (#4606)

* Add support for AWS Signature V4 authentication header to ZAuth (#4593)


## Bug fixes and other updates


* Do not allow ephemeral users to search for contacts (#4609)


## Internal changes


* Send cells notification when cells feature is updated (#4614)

* Send message count to websocket on connect (#4608)

* Add `proxy_connect_timeout` to nginz's configuration. Otherwise, not answering
  services (e.g. due to network issues) can delay requests/response for a very
  long time. (#4610)

* nginz: Set `Z-Timestamp` header when proxying requests (#4593, #4611)


# [2025-05-30] (Chart Release 5.16.0)

## Release notes


* With this commit a dependency to postgres is introduced. Postgres must be available in the deployment environment and brig must be configured with the correct connection credentials. (#4545)

* Remove `initialConfig` setting for the `mls` feature flag (#4585)


## Features


* API to create and get a User Group (#4545)

* New endpoint to get the self member of a conversation (#4592)


## Bug fixes and other updates


* Unicode support: the last release contained a work-around for an issue with the hxt library.  It turned out the issue was in wire-server all along, and hxt just did things in an unexpected, but sound way.  This release removes the work-around and provides a proper fix. (#4587)


## Internal changes


* Additional handlers for (un-)locking features via backoffice/stern (#4588)

* Fixed internal team feature patch (#4588)

* Support Redis >= 7.0 (#4598)

* galley: Make servant calls to brig/spar with requestId header and retries (#4589)

* Add tool to find users with unparseable emails (#4578)

* Upgrade nixpkgs to
  https://github.com/NixOS/nixpkgs/commits/b3582c75c7f21ce0b429898980eddbbf05c68e55
  . This not only updates our Haskell dependencies to a current state, but also
  leads to an implicit upgrade of the used GHC to version 9.8. (#4569)


# [2025-05-16] (Chart Release 5.15.0)

## API changes


* From API version V10 on, the `POST /domain-verification/{domain}/backend` and
  `POST /get-domain-registration` endpoints are adjusted to also carry the
  `webapp_url` in their payloads. The structure of these payloads changes as
  well: The former `backend_url` and the new `webapp_url` are now combined in one
  object in the `backend` field:

  ```json
  {
  ...
    "backend": {
      "config_url": "{url}",
      "webapp_url": "{url}"
    }
  }
  ```

  The same change is applied to the internal endpoints `PUT
  /i/domain-registration` and `GET /i/domain-registration`. (#4559)


## Features


* Team admins can create a channel without joining (#4527, #4553)

* Add adminHost setting for rabbitmq admin interface (#4581)


## Bug fixes and other updates


* Only forward one conversation create event to pydio (#4535, #4551)

* Fixed channel permissions for external partners. They are allowed to add members if they are channel admins or if add-permissions are set to everyone. (#4534)

* gundeck: Send notifications to temp clients only when there are no rabbitmq clients in the recipient list.  Before this, it was wrongly sending the notification to all recipients. (#4556)

* hxt doesn't support all of unicode (it decodes utf8-encoded bytestrings as ascii-encoded using LBS.unpack).  the related code and fix are now in saml2-web-sso. (#4577)

* charts/{cannon,nginz}: Add the events endpoint to nginz config (#4540, #4540)

* Lazy streams were broken due to
  https://github.com/haskell-servant/servant/pull/1781 . So, in specific cases,
  the playload of a streamed response was realised in the application's memory
  instead of streaming it piecewise. (#4538)

* Use [multipart upload](https://docs.aws.amazon.com/AmazonS3/latest/userguide/mpuoverview.html) to S3 for all assets (#4548)


## Internal changes


* Remove wai-routes, wai-predicates deps from proxy and translate routing table and handlers to servant.  New integration tests for proxy featuring mock services. (#4525)

* Include untouched base64-encoded authentication response from http request body in error messages, not some intermediate parse result. (#4570)

* Move zauth logic from brig to wire-subsystems (part 1: Brig.ZAuth, simplify implementation) (#4479)

* Fix Redis replication in our docker-compose env (used to run integration tests
  locally): We allow only TLS connections to the Redis nodes. Thus, replication
  has to use TLS as well (by default it doesn't.) (#4566)

* Bump redis version used by redis-ephemeral to 6.2.16 (#4524)

* The backend now verifies that new leaf nodes occurring in an MLS commit match the signature key registered by the corresponding client (#4531)


## Federation changes


* Federation API version V2 is finalized. (#4546)


# [2025-04-07] (Chart Release 5.14.0)

## Release notes


* Update the Docker (container) image of `ldap-scim-bridge` to the latest release (0.4 -> 0.10.4) in the corresponding Helm chart. (#4451)


## API changes


* Freeze API version 8, create new dev version 9. (#4510, #4522)

* Add a new team feature for Cells support (#4473)

* The request body of `POST /conversation` can now contain a boolean field `cells`, which defaults to `false`, and determines whether Cells should be enabled for the new conversation. (#4503)


## Features


* Added team feature to configure channels (#4471)

* Creating channels via the conversation API (#4489)

* The `nginz` chart now configures nginx to configure deeplink for each domain in multi-ingress setup. Check out `nginx_conf.multi_ingress_deeplink`. (#PR_NOT_FOUND)

* Team admins have conversation admin permissions in channels (#4500)

* New permission for channels to allow members to add users (#4504, #4518)

* Allow multiple SAML ServiceProviders (SP) to be configured in spar. The idea is
  to have one SP per multi-ingress domain/endpoint. (#4490)

* Cells integration. Conversations now have a new field "cells_state", which defaults to "disabled", but can be set to "pending" and "ready". When set to "pending" or "ready", events relevant for tracking conversation members and metadata are forwarded to a RabbitMQ queue, which can be configured in gundeck. (#4442)

* Read receipts are now automatically disabled for MLS conversations and cannot be enabled. (#4508)


## Bug fixes and other updates


* Handle login flow for Backend and SSO domains when the user already exists (#4493)

* Emulate IdP-initiated login with a redirect. (#4513)

* Allow setting domain_redirect for team registered domains (#4496)

* Make saml2-web-sso library more robust against forged authentication responses.

  - only process *signed* xml data from authentication requests (to the extent permitted by the standards)
  - compare issuer in stored authentication request with issuer(s) from assertions.

  neither of these changes fix any known vulnerabilities, but the changes make the code more defensive in case other weaknesses are still lurking. (#4497)

* Dedicated endpoint for teams to verify domain registration challenge (#4501)

* Channels default feature flag can be configured for server (#4498)

* Prevent duplicate clients from being added to a conversation (#4519)

* When `fakeS3` is enabled, `nginx-ingress-services` creates an ingress for
  Minio. This ingress' name is now configurable to allow multiple of them
  ("multi-ingress".) (#4516)

* Fix issue with the (redis/cannon) reaper chart, which was sometimes killing cannon pods for no good reasons during transient networking errors. (#4499)


## Documentation


* Migration from sphinx based documentation to mkdocs and moving the documentation to wire-docs repository and enabling versioning on the documentation (#4464)

* Fix pregenerated Swagger URL for v7 (#4495)


## Internal changes


* Improve cassandra dump script (#4514)

* Remove legacy team feature storage support (#4470)

* Reduce the log level of "federation denied" errors to Warn (#4511)

* Move the `saml2-web-sso` library into this project / git repository. According
  to the Github search, this library is only used by wire-server anyways. Stopping
  to pretend that it's of general usage, gives us opportunities to write Wire
  specific code in a better way and simplifies CI processes. (#4492)


# [2025-03-07] (Chart Release 5.13.0)

## Release notes


* Fix logging of skipped entries in feature migration tool (#4485)


# [2025-03-06] (Chart Release 5.12.0)

## Release notes


* This release is compatible to ElasticSearch 6.8 and OpenSearch 1.3. It is meant
  as a migration release to switch to the newer OpenSearch 1.3 index search.
  Later releases may drop support of ElasticSearch 6.8. (#4444)

* This release introduces a new data storage format for team features and a corresponding migration. To migrate to the new format, a new tool called `migrate-features` has been added. This tool needs to be run after deployment of this release, and before deploying the next release. (#4459)

  While the migration tool is running, team features are going to operate in read-only mode for the team that is currently being migrated. After migration, the new storage is going to be used. No other action should be required on the part of instance operators besides running the migration tool.

  This tool can be run in kubernetes using a job like this:

  ```yaml
  apiVersion: batch/v1
  kind: Job
  metadata:
    name: migrate-features
    namespace: <namespace>
  spec:
    template:
      spec:
        containers:
          - name: migrate-features
            image: quay.io/wire/migrate-features:5.12.0
            args:
              [
                --cassandra-host-galley,
                <galley-host>,
                --cassandra-port-galley,
                "9042",
                --cassandra-keyspace-galley,
                galley,
              ]
        restartPolicy: Never
    backoffLimit: 4
  ```


## Features


* Enforce no activation for email domains that are registered for another team or backend (#4455)

* For SAML authenticated users: Do not require email verification for registered email domains. (#4466)

* Enforce that users cannot use emails from domains which are registered for a particular team or another backend (#4452)

* Rate limit password hashing operations (#4353)


## Bug fixes and other updates


* Allow transition of the domain redirect value to and from `no-registration` and `backend`. (#4465)

* Fixed CVEs in sftd_disco image (#4416)

* Ignore MLS self conversation while requesting LH device (#4480)

* Prevent removal of MLS protocol support (#4478)

* Prevent guest users from migrating to teams (#4477)

* Prevent SAML issuer from being deleted on IdP update (#4481)

* Return HTTP status 400 in case of interrupted file uploads. Previously, the AWS
  S3 error due to the wrong "content length" was interpreted as application error
  (HTTP status 500.) This led to false alerts in monitoring systems. (#4458)


## Internal changes


* Alpine version bump to v3.21.3 for cassandra-migrations and cannon helm charts (#4457)

* Avoid rehashing Scrypt hashed passwords if the backend config is to keep passwords as Scrypt hashed. (#4353)

* Use ElasticSearch 6.8.23 in our local dev setups (`docker-compose`.) This is the version we use on CI, staging and prod. (#4446)

* Fix issue with cleanup of resources after integration tests, namely fix 'helmfile destroy' (#4450)

* For internal CI: Cleanup nginx ingress class objects after running integration tests. (#4449)

* OpenSearch 1.3 has been added to the local and CI integration test setup. (#4444)

* Introduce a new feature table in Cassandra: `team_features_dyn`. This table has a fixed number of fields, as opposed to the ever-growing collection of all the fields of all the features that we were using before. (#4459)

* update fake-aws-sqs chart / elasticmq-native from v1.5.2 to v1.6.11 (#4463)

* reaper helm chart: bump bitnami/kubectl docker image from 1.24.12 to 1.32.2 (#4462)

* Update redis-ephemeral helm chart to use the latest 6.2.X (6.2.7) image of redis. Note that this changes the default hostname of the redis kubernetes service from `redis-ephemeral-master` to `databases-ephemeral-redis-ephemeral-master` (if installing through the databases-ephemeral chart). (#4440)

* Use Nix flake (tom-bombadil) to create and upload SBOM files in CI. (#4448)


# [2025-02-07] (Chart Release 5.11.0)

## API changes


* New endpoints for domain registration and verification (#4389, #4422, #4433, #4434, #4438)
    - POST /domain-verification/:domain/team
    - POST /domain-verification/:domain/backend
    - POST /domain-verification/:domain/challenges
    - POST /domain-verification/:domain/challenges/:challengeId
    - POST /domain-verification/:domain/authorize-team
    - POST /get-domain-registration
    - GET /teams/:tid/registered-domains
    - DELETE /teams/:tid/registered-domains/:domain

* Deprecated API endpoints were removed from API version V8. (#4407)

* Add a flag to the response body of `POST /get-domain-registration` to indicate
  whether `domain_redirect` is set to `none` due to the existence of a registered
  account. This makes it possible for clients to let a user log in with an
  existing cloud account even if a redirection to an on-prem backend is set up
  for their domain. (#4441)


## Features


* Team feature config for domain registration (#4429)


## Bug fixes and other updates


* Fix 503 on user registration when the enterprise service is disabled (#4421)

* Fix 503 on team invitation when wire-server-enterprise is disabled (#4439)

* Fix bug in nginz: `/consent/<foo>` requests not correctly forwarded to `galeb`. (#4376)

* MLS: when recreating external (backend) proposals, these are now propagated to
  the clients only after the corresponding external commit has been forwarded to
  the clients. (#4412)

* MLS group info is now saved with the commit lock held. This prevents a bug where group info on a later commit was overwritten by an earlier group info, leading to out-of-sync MLS state between backends and clients. (#4436)


## Internal changes


* Internal spar endpoint to retrieve the team's identity providers (#4417)

* Adjust existing onboarding flow to new domain registration constraints.

  Endpoints:

  - POST /teams/{id}/invitations
  - POST /register (#4409)

* federator: Install signal handlers for SIGINT and SIGTERM, close sockets when receiving these signals (#4398)

* /i/index/refresh now uses the correct URL for additional indices. Thus, the
  refreshed indices can reside on different ElasticSearch instances. This
  endpoint is exclusively called from tests. (#4413)

* Test single consumer behaviour of notifications (#4443)


# [2025-01-28] (Chart Release 5.10.0)

## Release notes


This is a hotfix release to re-enable adding and removing bots to conversations. (#4424, #4425, #4426)


# [2024-12-30] (Chart Release 5.9.0)

## Release notes


* POST /scim/auth-token request body allows you to choose an IdP UUID to associate with.  If none is given, do not associate.

  **WARNING:** the new behavior differs from the old one when first creating a unique SAML IdP and then the SCIM token: before this release, this request would associate the two, now it doesn't. (#4349)

* We changed the default MLS cipher suite from

  - MLS_128_DHKEMX25519_AES128GCM_SHA256_Ed25519

  to

  - MLS_128_DHKEMP256_AES128GCM_SHA256_P256

  and the allowed MLS cipher suites from only

  - MLS_128_DHKEMX25519_AES128GCM_SHA256_Ed25519

  to _only_

  - MLS_128_DHKEMP256_AES128GCM_SHA256_P256.

  ATTENTION: This breaks your MLS clients if they used the previous defaults before. This is even true if you allow several cipher suites, since current MLS clients only support _one_ cipher suite at a time.

  [Adjust the defaults in the server configuration](https://github.com/wireapp/wire-server/blob/develop/docs/src/developer/reference/config-options.md#mls) to switch the values of `defaultCipherSuite` and `allowedCipherSuites` back to the previous defaults, `1` and `[1]`, respectively. Once MLS clients support several cipher suites, you could even use `[1,2]` or a list of other cipher suites in `allowedCipherSuites`. Make sure that this list contains the currently used cipher suite! (#4373)

* This release contains a new Git submodule: `wire-server-enterprise`. This module represents a service which contains all non-open-source features. Wire can still be deployed and run without this service. Building it without `wire-server-enterprise` is currently not documented, but Wire will keep providing the artefacts.

  The service can be deployed with a dedicated Helm chart (`charts/wire-server-enterprise`.) The required service image is not freely available (the registry is password protected.) (#4357)


## API changes


* The `client_id` query parameter of the `GET /events` endpoint is now optional. When not provided, events are returned from a temporary queue that's not bound to any specific client. The queue is deleted when the websocket disconnects. (#4360)


## Features


* You can now create both multiple SCIM peers and multiple SAML IdPs, and freely associate them with each other (team management app implementation pending). (#4349)

* Internal API and backoffice support for managing email domains for enterprise login (#4364)


## Bug fixes and other updates


* Fix `gzip filter failed to use preallocated memory` alerts in nginz by upgrading (#4365)

* Send team active event in personal user to team flow (#4380)

* Add profile name to new team owner welcome mail (#4378)


## Internal changes


* Delete federation V0 and V1 queues after integration tests (#4374)

* Stabilize `index migration` tests by fixing a race on index names. (#4382)

* Adjust the existing Ormolu script to format the wire-server-enterprise submodule
  as well. (#4377)

* Revive and translate old integration test (#4387, #4386)

* Translate integration test to new suite. (#4384)


# [2024-12-11] (Chart Release 5.8.0)

## Release notes


* [RabbitMQ events] Notifications are now also sent via RabbitMQ. Therefore RabbitMQ is now a required dependency for Cannon and Gundeck.  Cassandra is now a required dependency for Cannon and Background-Worker.  Both of them need access to the Gundeck keyspace.  These are breaking changes for Charts. (#4272, #4358, #4340)

* If brig's server values config has the field `emailSMS.team`, the correct value for the personal user to team invitation URL must be set under `emailSMS.team.tExistingUserInvitationUrl`. Otherwise the URL will point to a path under the account pages and therefore a value for `externalUrls.accountPages` is required. (#4341)


## API changes


* The endpoint `POST /teams/:tid/invitations` gained a new optional field `allow_existing`, which controls whether an existing personal user should be invited to the team (#4336)


## Features


* Welcome email for new team owner. (#4333)

* Added inviter's email to `GET /teams/invitation/info` endpoint. (#4332)


## Bug fixes and other updates


* Updated `nginz` config for personal user to team flow (#4334)

* Freeze API version 7, create new dev version 8.  Also update checklist. (#4356, #4356)

* Fixed config for personal user to team invitation URL template. (#4341)

* Fixed search index after personal user creates team (#4362)


## Documentation


* Add a few more swagger descriptions and examples. (#4323)


## Internal changes


* `charts/wire-server-enterprise` is a Helm chart to run the `wire-server-enterprise`
  service. This service can only be deployed with an image pull secret (the
  registry is not open to public.) (#4359)

* [Polysemy] Move email update and remove operations to effects (#4316, #4316)

* Log uncaught IO exceptions in cargohold (#4352)

* Updated email templates to v1.0.124 (#4328)

* charts/galley: Make missing mls keys a templating error. Update MLS docs. (#4369)

* [RabbitMQ events] New endpoint `GET /events` for consuming events is added (in API V8).

  - When a client misses notifications because it was offline for too long, it needs to know this information so it can do a full synchronisation. This appears as the first notification in `GET /events` endpoint whenever the system detects this happening. The next acknowledgement of the message makes this notification not appear anymore until the next notification is missed. (#4272)
  - New internal endpoint `POST /i/users/:uid/clients/:cid/consumable-notifications` is added (#4272)
  - Connection pooling in cannon (#4348)
  - Add consumers to the draining step on Cannon, in case of termination. (#4342)
  - List queues more efficiently. (#4351)


# [2024-11-04] (Chart Release 5.7.0)

## Bug fixes and other updates


* galley: Use bulk query when getting all feature configs for a team user (#4325)


## Internal changes


* Block access to assets.*/minio/ path for public access. (#4297)

* galley: Delete unused endpoint for getting feature status for multiple teams (#4326)

* Fix shellcheck problems in all shell scripts (#4220)


# [2024-10-30] (Chart Release 5.6.0)

## Release notes


* To remove phone keys from brig's `user_keys` table an ad hoc data-migration can be run. See PR https://github.com/wireapp/wire-server/pull/4146 which contains the implementation. (#4130)

* Because the `phone` column is deleted from Brig's `user` table in a schema
  migration, temporarily there might be 5xx errors during deployment if Wire
  server 5.4.0 was not deployed previously. To avoid these errors, please deploy
  the Wire server 5.4.0 release first. (#4130)

* With this release it will be possible to invite personal users to teams. In `brig`'s config, `emailSMS.team.tExistingUserInvitationUrl` is required to be set to a value that points to the correct teams/account page.
  If `emailSMS.team` is not defined at all in the current environment, the value of `externalUrls.teamSettings` (or, if not present, `externalUrls.nginz`) will be used to construct the correct url, and no configuration change is necessary. (#4229)

* charts/wire-server: There is a new config value called `background-worker.config.enableFederation` which defaults to `false`. This must be kept in sync with `tags.federation`. (#4243)

* If you are mapping an email address to the `externalId` field in the
  scim schema, please check the following list for items that apply to
  you and recommended steps before/during/after upgrade.

  - **Situation:** the `emails` field of in your scim user records is
      empty.

    **What you need to do:** change your schema mapping to contain the
      same address in `externalId` and (as a record with one element) in
      `emails`.

  - **Situation:** the `emails` field of your scim user records is
      non-empty.

    **What you need to do:** make sure `emails` contains exactly one
      entry, which is the email from `externalId`.  If there is a
      discrepancy, the address from `emails` will become the new
      (unvalidated) address of the user, and the user will receive an
      email to validate it.  If the email cannot be sent or is ignored
      by the recipient, the *valid* address will not be changed. (#4221)

* A schema migration drops column 'phone' from Brig's 'team_invitation' table. Previous releases were still reading this column. As there is no Team Settings UI action to enter a phone number, this reading will not miss to read actual phone numbers. Therefore, during deployment this will lead to benign 5xx errors. (#4149)

* Password hashing can now be done using argon2id instead of scrypt. The argon2id parameters can be configured using these options:

  ```yaml
  brig:
    optSettings:
      setPasswordHashingOptions:
        algorithm: argon2id
        iterations: ...
        memory: ... # memory needed in KiB
        parallelism: ...
  galley:
    settings:
      passwordHashingOptions:
        algorithm: argon2id
        iterations: ...
        memory: ... # memory needed in KiB
        parallelism: ...
  ```

  The default option is still to use scrypt as moving to argon2id might require
  allocating more resources according to configured parameters.

  When configured to use argon2id, the DB will be migrated slowly over time as the
  users enter their passwords (either to login or to do other operations which
  require explicit password entry). This migration is **NOT** done in reverse,
  i.e., if a deployment started with argon2id as the algorithm then chose to move
  to scrypt, the passwords will not get rehashed automatically, instead the users
  will have to reset their passwords if that is desired.

  **NOTE** It is highly recommended to move to argon2id as it will be made the
    only available choice for the `algorithm` config option in future.

  (#4291, #4291)

* Config value `gundeck.config.bulkPush` has been removed. This is purely an
  internal change, in case the value was overriden to `false`, operators might see
  more spiky usage of CPU and memory from gundeck due to bulk processing. (#4290)


## API changes


* A new endpoint `POST /teams/invitations/accept` allows a non-team user to accept an invitation to join a team (#4229)

* Services allowlist are blocked by 409 (mls-services-not-allowed) for teams with default protocol MLS. (#4266)

* The `POST /clients` and `PUT /clients/:cid` endpoints support a new capability "consume-notifications" (#4259)

* New variant in API version 7 of endpoints for creating and listing SCIM tokens that support a `name` field. New endpoint in version 7 for updating a SCIM token name. (#4307)

* All the phone number-based functionality is removed from the client API v6 (#4149)

* The team CSV export endpoint has gained two extra columns: `last_active` and `status`. The streaming behaviour has also been improved. (#4293)

* The changes to the `capabilities` field of the `Client` structure, introduced in v6, have now been postponed to v7 (#4179)

* Finalise version 6 and introduce new development version 7 (#4179, #4179)

* From API version 7 the `GET /mls/public-key` and `GET  /conversations/one2one/:domain/:uid` endpoints now take a `format` query parameter which can be either `raw` (default, for raw base64-encoded keys) or `jwk` (for JWK keys) (#4216, #4224)

* `GET /conversations/one2one/:domain/:uid` now returns `public_keys` along with the conversation containing all MLS public keys for the backend which will host this conversation (since v6). (#4224)

* Remove the ability to set the TTL of a feature flag. Existing TTLs are still retrieved and returned as before. Note that this only applies to the conferenceCalling feature, as none of the others supported TTL anyway. (#4164)

* Add useSFTForOneToOneCalls as a config option for the Conference Calling feature flag and make its lock status explicit. (#4164)

* Add endpoint to upgrade a personal user to a team owner (#4251)


## Features


* DB migration for dropping `phone` column from `user` table (#4130)

* A text status field was added to user and user profile (#4155)

* Allow an existing non-team user to migrate to a team (#4229, #4268, #4315)

* Makes it impossible for a user to join an MLS conversation while already under legalhold (at least pending)

  This implies two things:
  1. If a user is under legalhold they cannot ever join an MLS conversation, not even an MLS self conversation.
  2. A user has to reject to be put under legalhold when they want to join an MLS conversation (ignoring the request to be put under legalhold is not enough). (#4242)

* Email template for inviting a personal user to a team added (#4310)

* Clients can declare to be supporting a capability for consuming notifications (#4259)

* New endpoint to revoke an OAuth session (#4213)

* Adds a field which contains a list of all active sessions to each OAuth application in the response of `GET /oauth/applications` (#4211)

* SCIM's emails field is now handled and the external ID is not restricted to being an email anymore (#4221)

* Added human readable names for SCIM tokens (#4307)

* allow subconversations for MLS 1-1 conversations (#4133)

* Allow choosing hashing algorithm and configuring argon2id parameters (#4291, #4291)

* Deny requests for a legalhold device for users who are part of any MLS conversations (#4245)

* Allow setting of Kubernetes annotations for the `coturn` Service. (#4189)

* Add `initialConfig` setting for the `mls` feature flag (#4262)

* Add `federationProtocols` setting to galley, which can be used to disable the creation of federated conversations with a given protocol (#4278)

* added open telemetry instrumentation for brig, galley, gundeck and cannon (#3901)

* Send confirmation email after adding a personal user to a new team (#4253)

* The SFT and turn usernames returned by `/calls/config/v2` are now deterministically computed from the user ID (#4156)

* Use latest stable RabbitMQ version (`3.13.7`) and Helm chart (`14.6.9`). Please
  note that this minor RabbitMQ version upgrade (`3.11.x` to `3.13.x`) may need
  special treatment regarding existing RabbitMQ instances. See
  https://www.rabbitmq.com/docs/upgrade#rabbitmq-version-upgradability . The major
  Helm chart version upgrade may (depending on your setup/values) need attention
  as well: https://github.com/bitnami/charts/tree/main/bitnami/rabbitmq#upgrading (#4227)


## Bug fixes and other updates


* Fixed API version check. It has now precedence over other checks like e.g. method check. (#4152)

* Fix handling of defaults of `mlsE2EID` feature config (#4233)

* Match cipher suite tag in query parameters against key packages on replacing key packages (#4158)

* Users with SAML-SSO are allowed to delete their email address on the rest api. If they do that, the search indices are not updated correctly, and finding the user by the removed email address is still possible. (#4260)

* Re-add accidentally removed add-bot@v6 route in nginz, fixes #4302 (#4318)

* Exclude exception message from error response (#4153)

* Return HTTP 400 instead of 500 when property key is not printable ASCII (#4148)

* move cipher suite updates into the commit lock (#4151)

* Fix feature flag default calculation for `mlsMigration` and `enforceFileDownloadLocation` (#4265)

* Allow setting existing properties even if we have max properties (#4148)

* removed spam from nginx (nginz) by using the new style http/2 directive (#3901)

* brig: Make `GET /services/tags` work again (#4250)

* Process bounce and complaint notifications from SES correctly.  (#4301)


## Documentation


* Call graph of federated endpoints was removed from the docs (#4299)

* Restored LegalHold internal API swagger as part of Brig. (#4191)

* Fix: show openapi docs for blocked versions (#4309)

* Move docs from docs.wire.com to generated helper page served by brig (#4311)

* Deleted proteus-specific test documentation tags and added some new tags to MLS tests (#4240)

* Fix openapi validation errors (#4295, #4295)

* Re-introduce test case tags for BSI audit (revert #4041) (#4192)


## Internal changes


* Introduced API versioning and version negotiation for external LegalHold Service supporting `v0` and `v1` (#4284)

* Read sftTokenSecret from secrets.yaml and mount to /etc/wire/brig/secrets/sftTokenSecret by default (#4214)

* Added node based topology constraint to ensure pods are distributed uniformly on all nodes. (#4222)

* Move smallstep-accomp` helm charts to `wireapp/helm-charts` (#4204)

* Remove coturn helm chart. It is moved to `wireapp/coturn`. (#4209)

* Additional test for password reset, port tests to new integration test suite (#4249)

* Remove unused invitation tables from brig. (#4263)

* Improve abstraction in the invitation store and hide DB interaction-specific internal types from the application code. (#4280)

* Move some invitation handling from brig to wire-subsystems.

  - introduce cyclically dependent effects: UserSubsystem, AuthenticationSubsystem (see Brig.CanonicalInterpreter).
  - introduce TeamInvitationSubsystem with operations inviteUser, internalCreateInvitation.
  - add verifyPassword to AuthenticationSubsystem.
  - add sendInvitationMail, sendInvitationMailPersonalUser to EmailSubsystem.
  - add getTeamSize to IndexedUserStore (this is morally internal to wire-subsystems, and making another ES subsystem would mean adding a lot of code everywhere).
  - add updateUserTeam to UserStore.
  - add acceptTeamInvitation, internalFindTeamInvitation to UserSubsystem.
  - make a few small rest api handlers in brig polysemic (Handler -> Sem). (#4264)

* tools/db/team-info: collects last login times of all team members (#4274)

* Introduce length-preserving function mapRange to replace Functor instance for Range data type. (#4279)

* TransitiveAnns compiler plugin was removed (#4299)

* Servantify internal routing table for proxy. (#4296)

* Servantify gundeck internal api (#4246)

* Removed `indexReindex` and `indexReindexIfSameOrNewer` from internal Brig/SearchIndex. (#4188)

* Introduced ElasticSearch effects related to user search. (#4188)

* Brig was refactored by pulling out email block-listing into a wire subsystems effect, and its actions are exposed via the user subsystem. (#4167)

* charts/wire-server: Deploy background-worker even when tags.federation is `false` (#4342, #4248)

* Updated email templates to v1.0.122 (#4308)

* Refactor feature flags
  - Improved naming slightly. Features types are now called `Feature`, `LockableFeature` and `LockableFeaturePatch`
  - Turned `AllFeatures` into an extensible record type
  - Removed `WithStatusBase` barbie.
  - Deleted obsolete `computeFeatureConfigForTeamUser`
  - Abstracted `getFeature` and `setFeature`
  - Abstracted getAllTeamFeatures (#4181)

* Clean up and reorganise feature flag endpoints (#4193)

* Clean up feature default configuration code (#4196)

* Add federation-v1 environment for testing compatibility of the federation API with version 1 (#4125)

* Fix overlapping paths errors in galley's internal API (#4313)

* Local integration tests of federation version V1 fixed (#4320)

* nginz/local-conf: Update list of endpoints (#4176)

* Expose gundeck internal API on swagger.  Mv some types and routes to wire-api. (#4247)

* dockerephemeral: Use inbucket for SMTP (#4176)

* Makefile: Add target `crm` to run services tuned for manual usage (#4176)

* Postgresql helm chart is removed from charts/ directory and migrated to wireapp/helm-charts repo (#4208)

* Simplify NewTeam and related types and remove lenses (#4257)

* Add openapi validation test to integration (#4302)

* Optimize getting a lot of users by concurrently getting target users (#4140)

* charts/{brig,galley}: Allow setting a preStop hook for the deployments (#4200)

* Introduce proeprty subsytem (#4148)

* Factored out our Email type in favour of EmailAddress from email-validate. (#4206)

* Move CSV export test to integration (#4292)

* add the TODO pattern and the todo function to Imports (#4198)

* Refactor user feature logic (#4178)

* Remove `UserAccount` and `ExtendedUserAccount` and their fields to the `User` type (#4275)

* Started weeding out dead code. (#4170)

* New user subsystem operation `getAccountsBy` for complex account lookups. (#4218)

* Added warning when deploying wire-server helm chart with User/Team creation over internet enabled. (#4212)


# [2024-07-09] (Chart Release 5.5.0)

## Bug fixes and other updates


* Fix names of metrics so they do not contain any dots (#4134)


# [2024-07-08] (Chart Release 5.4.0)

## Release notes


* Phone registration and login is not supported anymore. All API endpoints dealing with phone numbers and phone activation codes now fail with a 400 error. Brig options related to phone number support have now been deleted, namely:
   - `setTwilio`
   - `setNexmo`
   - `setAllowlistPhonePrefixes`. (#4045)


## API changes


* Internal API endpoints related to phone numbers have been removed.

  In brig:
  - `iGetPhonePrefix`
  - `iDeletePhonePrefix`
  - `iPostPhonePrefix`.

  In stern:
  - `get-users-by-phone`
  - `put-phone`. (#4045)


## Features


* charts/coturn: support putting coturn into 'drain' mode when terminating pods, denying new incoming client connections. This speeds up graceful coturn restarts significantly. (#4098)

* Set SFT usernames's `shared` field according to team settings (#4117)

* Updated the `mlsE2EId` feature config with two additional fields `crlProxy` and `useProxyOnMobile` (#4051)

* reject MLS messages for future epochs (#4110)

* Introduce more configuration options to the `coturn` helm chart (#4083)

* Update email templates to v1.0.121. (#4064)

* Support connecting to RabbitMQ over TLS. See "Configure RabbitMQ" section in the documentation for details. (#4094)

* Support connecting to Redis over TLS

  It can be enabled by setting these options on the wire-server helm chart:

  ```yaml
  gundeck:
    config:
      redis:
        enableTls: true

        # When custom CAs are required, one of these must be set:
        tlsCa: <PEM encoded CA certificates>
        tlsCaSecretRef:
          name: <Name of the secret>
          key: <Key in the secret containing pem encoded CA Cert>

        # When TLS needs to be used without verification:
        insecureSkipVerifyTls: true
  ```
  (#4016)


## Bug fixes and other updates


* fixed stern endpoint `/i/users/meta-info` (#4101)

* Log password reset errors instead of propagating them (#4114)

* Log request ids in brig. (#4086)

* Do not set update origin "scim" in public brig api. (#4072)

* Disabling legalhold before user's approval doesn't result in an error  (#4104)

* Make scim-delete-user idempotent. Hide information about existing users (make delete idempotent) (#4120)

* Expose /providers/assets via nginz (#4082)

* federator: Expect a client certificate to be the certificate chain

  Without this openssl doesn't forward to whole chain causing mTLS to not succeed. (#4089)

* Only resend proposals once after external commit (#4103)

* gundeck: Better tolerance for redis-cluster restarts (#4084)

* GHC does not support repeated --with-rtsopts options, and it simply applies the last one. This means many of the baked-in options were actually not being passed, including -N for some of the services and -T for cannon. (#4118)

* Ensure that a Request ID is logged whenever unexpected errors are caught in any service (#4059)

* charts/coturn: use allowed dir to write PID file (#4098)

* Make pending LH requests (with no LH devices listening yet) not throw LH policy errors.  This helps eg. in cases where a LH request is issued to the wrong user by accident, and the user can clear up the mistake. (#4056)


## Documentation


* Adjust documentation for migrated helm charts (#4058)


## Internal changes


* Adapt EJPD data to current requirements. (#3945)

* Port team feature tests to the `integration` package (#4063)

* Ported flaky legalhold test to the new integration test suite (#4057)

* Added profile update operations to the user subsystem. (#4046)

* Introduce authentication subsystem with password reset. (#4086)

* update nixpkgs and hence GHC version as well as some other tooling. (#4071)

* nginz: Added `allowlisted_fqdn_origins` to `nginx_conf` value (#4087)

* Add weeder for dead code elimination. (#4088)

* Introduce email subsystem (#4111)

* replace cabal.project.local template and update cabal.project (#4119)

* Add HTTP proxy in the local setup for elasticsearch in federation-v0. This makes it possible to use a single elasticsearch instance for both the main backends and federation-v0. (#4062)

* federator: Add metrics for garbage collections and unexpected errors that were caught (#4085)

* federator: Simplify polysemy setup to make it similar to other services so the
  interpreter is only used for hoisting the servant application and not explicitly
  inside handler of an endpoint (#4059)

* Added prometheus enable and datacenter size variables for k8ssandra-test-cluster helm chart. (#4011)

* Make `Handle` type abstract to guarantee it always contains *valid* Handles. (#4076)

* metrics-core: Delete `Data.Metrics` in favour of defining metrics closer to where they are being emitted (#4085)

* add more metadata into the meta attribute of all nix derivations produced locally (#4069)

* Do not log anything when warp kills a worker thread. (#4112)

* Introduce VerificationCodSubsystem (#4121)

* add tests for bots that use self-signed certs and add documentation on why we cannot test the bots to work with PKI (#4027)


# [2024-05-21] (Chart Release 5.3.0)

## API changes


* /mls/keys use JWK instead of bare keys as MLS removal keys (#3548)

* The `cipher_suite` field is not present anymore in objects corresponding to newly created conversations (#4009)


## Features


* Upgrade `rusty-jwt-tools` to support `ecdsa_secp256r1_sha256` (#4035)

* gundeck: Delete all APNS_VOIP and APNS_VOIP_SANDBOX push tokens (#4044)


## Bug fixes and other updates


* gundeck: Fix parsing errors for SNS ARN for VOIP Tokens (#4040)

* Fix hardcoded ciphersuite when switching to mixed (#4048)


## Internal changes


* Add tool to determine number of phone-only users (#4024)

* Log federator request ID on exceptions (#4037)

* Update mls-test-cli to version 0.12 (#4039)

* Remove inbucket helm chart. (#4032)

* Finish servantifying galley and remove wai-routing dependency (#4018)

* New subsystem for user management. (#3977)

* Clean up syntax of test cases that occur in BSI audit. (#4041)


# [2024-04-26] (Chart Release 4.43.0)

## Bug fixes and other updates


* charts/brig: Fix template for settings ES CA certs (#4022)


# [2024-04-25] (Chart Release 4.42.0)

## Release notes


* There is a new optional Boolean in Brig's Helm chart, `config.multiSFT.enabled`,
  signalling whether calls between federated SFT servers are allowed.

  IMPORTANT: The value of this new option needs be set to the value of
  `multiSFT.enabled` in SFT's Helm chart. Otherwise federated SFT servers won't
  work.

  If provided, the field `is_federating` in the response of `/calls/config/v2`
  will reflect `multiSFT.enabled`'s value.

  Example:

  ```
  # [brig/values.yaml]
  multiSFT:
    enabled: true
  ```

  Also, the optional object `sftToken` with its fields `ttl` and `secret` define
  whether an SFT credential would be rendered in the response of
  `/calls/config/v2`. The field `ttl` determines the seconds for the credential to
  be valid and `secret` is the path to the secret shared with SFT to create
  credentials.

  Example:

  ```
  # [brig.yaml]
  sft:
    sftBaseDomain: sft.wire.example.com
    sftSRVServiceName: sft
    sftDiscoveryIntervalSeconds: 10
    sftListLength: 20
    sftToken:
      ttl: 120
      secret: /path/to/secret
  ``` (#3915)

* The "addClient" internal endpoint of galley has been changed. This can cause temporary failures during upgrades if brig attempts to use this endpoint on a different version of galley. (#3904)

* Removed the deprecated and unused field `geoDb` from Brig's config. (#3975)

* Added support for 3 more MLS ciphersuites. To enable MLS, all supported signature schemes (ed25519 and the three ecdsa variants) now need to have private keys specified in galley's configuration file. (#3964)


## API changes


* Create version 6 of client-related endpoints, fixing an oddity in the serialisation of capabilities. (#3904)

* Add gzip request support to spar and proxy (#4013)


## Features


* Backend validates display name during DPoP challenge (#3890)

* Add Helm chart `smallstep-accomp` that provides a CRL endpoint proxy for federated E2EI (#3896)

* Support for Elasticsearch password authentication (#6717, #7283)

* Support unblocking a user in an MLS 1-to-1 conversation (#3940)

* Add E2EI configuration setup to smallstep-accomp chart (#3944)

* Remove Helm migrated charts webapp, team-settings, account-pages, sftd (#3927)

* charts/nginz: Rate limiting claiming MLS key-pacakges by requesting and target user (#3918)

* Support connecting to Elasticsearch over TLS

  It can be enabled by setting these options on the wire-server helm chart:

  ```yaml
  brig:
    config:
      elasticsearch:
        scheme: https

        # When custom CAs are required, one of these must be set:
        tlsCa: <PEM encoded CA certificates>
        tlsCaSecretRef:
          name: <Name of the secret>
          key: <Key in the secret containing pem encoded CA Cert>

        # When TLS needs to be used without verification:
        insecureSkipVerifyTls: true

  elasticsearch-index:
    elasticsearch:
      scheme: https

      # When custom CAs are required, one of these must be set:
      tlsCa: <PEM encoded CA certificates>
      tlsCaSecretRef:
        name: <Name of the secret>
        key: <Key in the secret containing pem encoded CA Cert>

      # When TLS needs to be used without verification:
      insecureSkipVerifyTls: true
  ``` (#3989)

* Make gundeck's notificationTTL configurable. The value defines how long
  notifications are (at most) stored in the database. Decreasing this value e.g.
  helps to safe database space on test environments. (#3960)

* charts/nginz: Allow 3000 reqs/min on /conversations/one2one/:user_domain/:user (#3918)

* Support authenticating to redis (#3971)


## Bug fixes and other updates


* Send connection cancelled event to local pending connection when user gets deleted (#3861)

* Optional `apiProxy` attribute added to `deeplink.json` in nginz chart (#3933)

* coturn cert-reloader sidecar config: process name should not contain the path (helm chart) (#3916)

* Prevent conflict on subsequent tries to provision a SCIM user (#3914)

* Avoid IO Exception when querying

    GET /converations/{cnv_domain}/{cnv}/groupinfo

  with public group state not set in galley.converation. (#3939)

* Return an actual list of other users in a remote MLS 1-to-1 conversation (#3998)

* charts/background-worker: Fix name of the service monitor (#3913)

* Fix crash when enqueing an empty list of notifications and federation is disabled (#PR_NOT_FOUND)

* Add the request ID to the request's execution environment in gundeck, such that it can be logged. (#3903)

* The AWS SNS ARN was parsed by accumulating the environment name up to the first
  dash ('-') such that parts of this name spilled over into the app name. Now, we
  accumulate up to the last dash. (#3894)

* Fix bug where welcome notifications were generated for each client instead of for each user (#3907)

* Do not deliver MLS one-to-one conversation messages to a user that blocked the sender (#3889, #3906)

*  Optimize getting all feature configs (#4002)


## Documentation


* adds new coding-conventions.md and talks about the decision we made for `cs` (#4006)

* Distinguish UTCTime and UTCTimeMillis in swagger (#3899)

* Patch hole in scim docs regarding wire team role manipulation. (#3897)


## Internal changes


* Create a new script (`Sbom.hs`) to generate the wire-server sbom (bill of material) file. (#3942)

* port flaking LH tests to new integration and improve the ergonomics of our testing library (#3876)

* some small refactorings to make it more clear in code what is happening when registering a scim token and an IdP (#3966)

* In order for the CRL-proxy to function correctly, it needs to have CORS headers set.
  We are now setting the CORS headers on the ingress level. (#3956)

* drop cs in all production code and from Imports (#4001)

* Galley's internal `DELETE /i/client/:clientID` now early-exits before visiting all conversations if the client is already gone.
  Galley now reports debug logs for every call to Cassandra. (#3985)

* move formatting and linting of haskell files to treefmt, remove some of the now unneeded rules (#4000)

* Integration test cases for strangely behaving feature config settings. (#4007)

* Add ldap-scim-bridge chart to the wire-server release (#3999)

* Disable `integration` subchart of `wire-server` by default (#3682)

* Provide password as value in `elasticsearch-ephemeral`. This way we can use
  different passwords on our test systems. Ensuring that the password is really
  configurable (and not accidentally hardcoded somewhere.) (#3994)

* Upgraded fluent-bit chart to version 0.46.2
  Added example values for fluent-bit helm chart for output to syslog server (#4012)

* Ported 2FA tests to the new integration test suite (#3986)

* To ensure certificate revocations get active in a short time frame, disable
  caching of proxy results on client side by setting respective HTTP headers. (#3952)

* Ensure that targets of the smallstep nginx proxy are resolved at runtime via the
  configured DNS server. This has two benefits: The target gets adjusted when it's
  changed at the DNS server. And, nginx doesn't fail to start when the target
  doesn't exist yet. (#3947)

* Use schema-profunctor for user event serialisation and introduce golden tests (#3912)

* Setup federation-v0 environment for use in integration tests:
   - add federation-v0 domain to test environment
   - provision integration certificates with cert-manager (#3849, #3898)

* Add assets to output of ejpd-info end-point in stern; also:

  - [brig] now talks to carghold for profile picture extraction;
  - [integration] migrate ejpd tests;
  - [integration] enhanced `shouldMatch` shows a diff on failure now;
  - [integration] added `shouldMatchLeniently` for rule-based canonicalization of arguments (#3875)

* Bump hsaml2, saml2-web-sso dependencies. (#3995)

* Remove support for push token transport types APNSVoIP, APNSVoIPSandbox from gundeck. (#3967)

* Include remote domain in federator error logs (#3919)

* Remove remaining splinters of wai-routing, wai-predicate from brig. (#3996)


## Federation changes


* The on-conversation-updated notification is now queued instead of being sent directly. A new version of the notification has been introduced with a different JSON format for the body, mostly for testing purposes of the versioning system.

  Since the notification is now sent asynchronously, some error conditions in case of unreachable backends cannot be triggered anymore. (#3831)

* Versioning of backend to backend notifications. Notifications are now stored in "bundles" containing a serialised payload for each supported version. The background worker then dynamically selects the best version to use and sends only the notification corresponding to that version.
   (#3831)


# [2024-02-13] (Chart Release 4.41.0)

# [2024-02-12] (Chart Release 4.40.0)

## Release notes


* The settings `setDisabledAPIVersions` (brig) and `disabledAPIVersions` (in cannon, cargohold, galley, gundeck, proxy, and spar) are now required.
  The default defined in `charts/<service>/values.yaml` is set to `[ development ]` and disables all development API versions.
  For more information see <https://docs.wire.com/developer/reference/config-options.html#disabling-api-versions> (#3772)

* The mls team feature now has a lock status. If the current installation has default settings defined in wire-server's `values.yaml`, the `lockStatus` has to be added, e.g.:

  ```yaml
  mls:
    defaults:
      status: enabled
      config:
        protocolToggleUsers: []
        defaultProtocol: mls
        allowedCipherSuites: [1]
        defaultCipherSuite: 1
        supportedProtocols: [proteus, mls] # must contain defaultProtocol
      lockStatus: locked
  ``` (#3681)

* * Replace fake-sqs with ElasticMQ

  ElasticMQ is an actively maintained project, fake-sqs hasn't seen a commit since
  2018. This is not expected to have any noticeable effect on deployments that
  don't have any extra configurations for the SQS queues. If the fake-aws-sqs
  chart had configured custom queue names, they have couple of extra limitations:
  - The queue names must only contain alphanumeric characters and hyphens.
  - The FIFO queue names must end in `.fifo`. (#3750)

* Upgrade team-settings version to 4.15.1-v0.31.19-0-ee1dbce (#2180)

* Upgrade webapp to 2023-12-11-production.0-v0.31.17-0-1e91445

  Beside using up-to-date versions in Helm charts is generally beneficial,
  this version also provides multi-ingress support. (#3803)

* Upgrade webapp version to 2024-01-22-production.1-v0.31.17-0-7f83dbe (#2302)


## API changes


* Un-verified users can no longer upload assets (#3604)

* * Remove IP request header from add-client endpoint.
  * Remove longitude and latitude response fields from add-client, list-clients, and get-client endpoints.

  These are not considered breaking changes, since clients are not using this information. (#3792)

* Create new API version V6 and finalize V5 (#3815)

* Block changes of userDisplayName, userHandle in mlsE2EI-enabled teams on the backend without SCIM; report `"managed_by" == "scim"` in `GET /self`, but only there (#3827)

* The federation API can now be versioned. Multiple versions of an RPC can be defined on the same path. After version negotiation, the federation client now sets the `X-Wire-API-Version` header, and federator propagates it to the destination service. (#3762)

* Improved formatting of federation errors. No extra copy of the response body, and nested errors are now part of the JSON structure, not quoted inside the message. (#3742)

* New endpoint for replacing MLS key packages in bulk: `PUT /mls/key-packages/self/:client`. It replaces all existing key packages that match the given ciphersuites with the new key packages provided in the body. (#3654)


## Features


* The lifetime of conversation guest links is now configurable (#3796)

* Events for a member update, join and leave are not sent to everyone in the team any longer. Only team admins get them. (#3703)

* Allowlist for who on cloud can connect to on-prem:
  - Internal API to configure allowlist
  - Restrict federated user search according to team federation policy
  (#3697, #3732, #3758)

* The mls team feature now has a lock status (#3681)

* add a uniform timeout to the integration test-suite set by the environment variable TEST_TIMEOUT_SECONDS with a default of 10 seconds if the variable isn't set (#3692)

* Apply team-level federation policies when establishing and updating user connections (#3774)

* Introduce a feature flag that controls whether the limited event fanout should be used when a team member is deleted (#3797)

* Send a `conversation.member-leave` event to team admins for each conversation the deleted team member used to be part of (#3790)

* Allow the configuration of TLS-secured connections to Cassandra. TLS is used
  when a certificate is provided. This is either done with
  `--tls-ca-certificate-file` for cli commands or the configuration attribute
  `cassandra.tlsCa` for services. In Helm charts, the certificate is provided as
  literal PEM string; either as attribute `cassandra.tlsCa` (analog to service
  configuration) or by a reference to a secret (`cassandra.tlsCaSecretRef`.) (#3587)

* [SFT chart] Add option to enable serviceMonitor to scrape prometheus metrics (#3770)


## Bug fixes and other updates


* galley's DB migrations fixed (#3680)

* The X509 client identity parser supports a new format: `wireapp://{userid}!{deviceid}@{host}` (#3808)

* Updated `demo-smtp` Helm chart from deprecated docker image namshi/smtp to ixdotai/smtp (#3791)

* External partners search restriction enforced by backend (#3708)

* File upload size is now limited to 100 MiB (#3752)

* Fix a bug where non-team conversation members that are remote would not get a `conversation.member-leave` event (#3745, #3764)

* Enforce external partner permissions on the backend (#3788)

* Various improvements around LH policy conflict detection:
  * Fix LH policy conflict detection logic when posting messages
  * Better policy conflict error messages (distinguish between old clients and missing consent)
  * Add first LH scaffolding and tests to `/integration`
  * Annotate some API functions in `/integration` with links to openapi3 docs (#3773)

* Do not match on the `Accept` header for service provider endpoints with no response body (#3766)

* Guests should not be added to conversations that are under legalhold (#3853)

* Intra-service calls from brig to galley's public API are now aware of disabled API versions (#3863)

* fix Helm pretty-printer for disabledAPIVersions (#3877)

* Adjust the requested memory and upper bound limit of `nginz` pods in the related Helm chart. (We experienced OOM errors with the old settings.) (#3821)

* don't use shell when communicating with mls-test-cli, move flaking brig tests over to new integration testsuite (#3701)

*  set notificationTimeOut to 28 days, make it legible (#3714)

* Update coturn image with bugfix to its prestop-hook from https://github.com/wireapp/coturn/pull/10 to allow coturn pods to terminate once their traffic has drained. (#3872)

* Extra remove proposals were being sent when a user was removed from a conversation (#3672)

* Remove client check for subconversations (#3677)

* Ensure that SCIM can find users even after the team admin has changed the SAML issuer for the user. (#3747)

* addClient used the internal brig API in the integration testsuite when it should use the public one (#3869)

* Ensure that HTTP 1.1 connections are grafully closed

  To fix this warp had to be patched to fix the bug upstream: https://github.com/yesodweb/wai/pull/958 (#3775)


## Documentation


* Fix missing code sections on docs.wire.com, notably on "configuring TLS" page. (#3839)

* Swagger generation no longer adds tags containing information about federation calls.

  Added the federation calling graph to the Federation API Conventions page. (#3674)

* Backend-to-backend OpenApi Docs added (#3666)

* Documentation for creating a new API version updated (#3817)

* Update documentation of MLS group ID (#3705)

* Turn long summaries in openapi documentation into descriptions (#3706)

* update the build instructions for wire-server (#3854)


## Internal changes


* stern/backoffice `PUT /teams/{teamId}/features/conferenceCalling` fixed (#3723)

* Removed client ID conversion round trip (#3727)

* Migrate to Servant the Galley conversation internal endpoints (#3718)

* The development API version is now disabled by default (#3772)

* Attempt to fix flaky integration test `provider.service.delete` (#3689)

* The fedcalls tool no longer walks the Swagger/OpenAPI structure when generating call graphs. These graphs are now generated directly from the Servant API types. (#3674, #3691)

* Increased ingress payload size from 256k to 512k (#3756)

* Request tracing across federated requests (#3765)

* upgrade nixpkgs to upgrade haskell-language-server (#3650)

* upgrade the GHC version to GHC 9.4 (#3679)

* Removed APNS_VOIP code. (APNS_VOIP is a native push notification channel which we aren't using anymore.) (#3695)

* Improve error logs (#3782)

* Migrating tests for Cargohold to the new `integration` test suite. (#3741)

* Fix calendar integration setting in backoffice / stern (#3761)

* `Reply-Nonce` is added to `Access-Control-Expose-Headers` (#3729)

* Add custom feature flag; only supported for some on-prem installations; locked & disabled by default (#3779)

* Improved how tests are automatically extracted from the `integration` test suite.

  The test extractor parser has been improved to handle block comments, and to more strictly check for Haddock documentation for each test. (#3749)

* Additional logging on user/team suspension (#3795)

* cleanup the haskell-pins
  - remove many pins
  - remove many overrides
  - restructure the files such that it's easier to see what is going on (#3814)

* Version of rusty-jwt-tools bumped to v0.8.0 (#3805)

* Feature enforceFileDownloadLocation lockstatus can be set with basic auth on staging (#3802)

* Version of rusty-jwt-tools bumped to v0.8.5 (#3820)

* Translate integration tests: manually add / delete LH device (#3830)

* adds a new executable, hs-run, to quickly run haskell scripts (#3716)

* Represent client IDs as Word64 internally (#3713)

* Allow to install the coturn chart multiple times in multiple namespaces on the same cluster. (#3698)

* For some rust packages (cryptobox and libzauth-c), we now use crate2nix as a build tool, rather than the more coarse and FOD-based nixpkgs `rustPlatform.buildRustPackage` approach. (#3686)

* Delete `shell.nix`. It has been broken for quite some time. The supported way to get a development nix environment is to use direnv. (#3726)

* Deploy a backend with federation API V0 while setting up services for local testing (#3719)

* Improve integration test coverage (#3757)

* Increase timeout for waiting for SQS notifications in galley's integration tests (#3699)

* Simplify process spawning of dynamic backends in integration tests (#3759)

* More robust consuming of MLS messages: the behaviour of `sendAndConsumeMessage` and `sendAndConsumeCommitBundle` is changed to actually wait for those messages on the client's websocket (#3671)

* Update group state after application message (#3678)

* bump the nixpkgs version to allow updating curl (#3781)

* Simplify the definition of the servant notification API (#3685)

* Start refactoring code into subsystems, first subsystem being the NotificationSubsystem. (#3786)

* Remove apply-refact from CI image

  This gets rid of GHC in the image, making the image smaller. (#3712)

* Refactor getOptions (#3707)

* Restored Brig memory quota to 512mb down from 1gb. (prev bump #3751) (#3806)

* Add tool to analyse test results in junit/ant xml format (#3652)

* updated annotation for enabling Topology Aware Routing to service.kubernetes.io/topology-mode for k8s 1.27+ (#3878)

* replace runAsNonRoot with runAsUser and runAsGroup 1000 (#3826)

* Update SFTD default to 4.0.10 and its nginx to 1.25.3. (#3768)

* add a Makefile target to make it possible to upload a bom of all services to s3 on every CI run (#3744)

* Upload bill-of-material (BOM) files directly to the Dependency Tracker via REST.
  This eases the life of the security team and prevents cluttering our release
  artifact page. (#3810)

* Passively migrate user passwords from scrypt to argon2id.

  By passively we mean that whenever a user re-enters their passwords, if it was hashed using scrypt, it is then rehashed using argon2id and stored as such.
  If that user has a legacy short password (under 8 characters in length), it does not migrate to argon2id. (#3720)


## Federation changes


* Define a few tests for adding members to an MLS conversation when unreachable backends are involved (#3673)

* Make sure that remote users can be added to both a Proteus and an MLS conversation when other users are unreachable (#3688)


# [2023-10-23] (Chart Release 4.39.0)

## Release notes


* New field for Supported protocols in Galley's MLS feature config

  Galley will refuse to start if the list `supportedProtocols` does not contain
  the value of the field `defaultProtocol`. Galley will also refuse to start if
  MLS migration is enabled and MLS is not part of `supportedProtocols`.

  The default value for `supportedProtocols` is:
  ```
  [proteus, mls]
  ``` (#3374)


## API changes


* The JSON schema of `NonConnectedBackends` has changed to have its single field now called `non_connected_backends`. (#3518)

* Remove de-federation (to avoid a scalability issue). (#3582)

* Replace the placeholder self conversation id with the qualified conversation id for welcome events. (#3335)

* Add new endpoint `DELETE /mls/key-packages/self/:client` (#3295)

* Introduce an endpoint for deleting a subconversation (#2956, #3119, #3123)

* Remove MLS endpoints from API v4 and finalise it (#3545)

* Add new endpoint `GET /conversations/one2one/:domain/:uid` to fetch the MLS 1-1 conversation with another user (#3345)

* Introduce a subconversation GET endpoint (#2869, #2995)

* Add `GET /conversations/:domain/:cid/subconversations/:id/groupinfo` endpoint to fetch the group info object for a subconversation (#2932)

* Introduce v5 development version (#3527)

* It is now possible to use `PUT /conversation/:domain/:id/protocol` to transition from Mixed to MLS (#3334)

* Report a failure to add remote users to an MLS conversation (#3304)

* The key package API has gained a `ciphersuite` query parameter, which should be the hexadecimal value of an MLS ciphersuite, defaulting to `0x0001`. The `ciphersuite` parameter is used by the claim and count endpoints. For uploads, the API is unchanged, and the ciphersuite is taken directly from the uploaded key package. (#3454)

* Add MLS migration feature config (#3299)

* Switch to MLS draft 20. The following endpoints are affected by the change:

   - All endpoints with `message/mls` content type now expect and return draft-20 MLS structures.
   - `POST /conversations` does not require `creator_client` anymore.
   - `POST /mls/commit-bundles` now expects a "stream" of MLS messages, i.e. a sequence of TLS-serialised messages, one after the other, in any order. Its protobuf interface has been removed.
   - `POST /mls/welcome` has been removed. Welcome messages can now only be sent as part of a commit bundle.
   - `POST /mls/message` does not accept commit messages anymore. All commit messages must be sent as part of a commit bundle. (#3172)

* Key packages and leaf nodes with x509 credentials are now supported (#3532)


## Features


* Add reason field to conversation.member-leave (#3640)

* Support deleting a remote subconversation (#2964)

* Introduce support for resetting a subconversation (#2956)

* Introduce a "mixed" conversation protocol type. A conversation of "mixed" protocol functions as a Proteus converation as well as a MLS conversations. It's intended to be used for migrating conversations from Proteus to MLS. (#3258)

* Added support for post-quantum ciphersuite 0xf031. Correspondingly, MLS groups with a non-default ciphersuite are now supported. The first commit in a group determines the group ciphersuite. (#3454)

* Remove conversation size limit for MLS conversations (#3468)

* Added support for MSL 1-1 conversations (#3360)

* MLS application messages for older epochs are now rejected (#3438)

* The public key in an x509 credential is now checked against that of the client (#3542)

* Add federated endpoints to get subconversations (#2952)

* Add Helm chart (`rabbitmq-external`) to interface RabbitMQ instances outside of the Kubernetes cluster. (#3626)

* Removing or kicking a user from a conversation also removes the user's clients from any subconversation. (#2942)

* Add support for subconversations in `POST /mls/commit-bundles` (#2932)

* Implement endpoint for leaving a subconversation (#2969, #3080, #3085, #3107)


## Bug fixes and other updates


* Fix nix derivations for rust packages (#3628)

* Ensure benchmarking dependencies are provided by nix development environment (#3628)

* Disable a guest user from creating a group conversation (#3622)

* Adding users to a conversation now enforces that all federation domains that will be in the conversation are federated with each other. (#3514)

* Fix ES migration script. (#3558)

* Fixed add user to conversation when one of the other participating backends is offline (#3585)

* Create a new http2 connection in every federator client request instead of using a shared connection. (#3602)

* list-clients returns with partial success even if one of the remote backends is unreachable (#3611)

* Defederation notifications, federation.delete and federation.connectionRemoved, now deduplicate the user list so that we don't send them more notifications than required. (#3515)

* Fix memory and TCP connection leak in brig, galley, caroghold and background-worker. (#3663)

* Fix bug where notifications for MLS messages were not showing up in all notification streams of clients (#3610)

* Map the MLS self-conversation creator's key package reference in Brig (#3055)

* This fixes a bug where a remote member is removed from a conversation while their backend is unreachable, and the backend does not receive the removal notification once it is reachable again. (#3537)

* Welcome messages are not sent anymore to the creator of an MLS group on the first commit (#3392)


## Documentation


* Fix: support api versions other than v0 in swagger docs. (#3619)

* Updating the route documentation from Swagger 2 to OpenAPI 3. (#3570)

* Elaborate on internal user creation in prod (#3596)

* Adding a testing config entry to the PR guidelines. (#3624)


## Internal changes


* remove leaving clients immediately from subconversations (#3096)

* Servantify internal end-points: brig/teams (#3634)

* add conversation type to group ID serialisation (#3344)

* Do not cache federation remote configs on non-brig services (#3612)

* JSON derived schemas have been changed to no longer pre-process record fields to drop prefixes that were required to disambiguate fields.
  Prefix processing still exists to drop leading underscores from field names, as we are using prefixed field names with `makeLenses`.
  Code has been updated to use `OverloadedRecordDot` with the changed field names. (#3518)

* Updating the route documentation library from swagger2 to openapi3.

  This also introduced a breaking change in how we track what federation calls each route makes.
  The openapi3 library doesn't support extension fields, and as such tags are being used instead in a similar way. (#3570)

* - Extending the information returned in errors for Federator. Paths and response bodies, if available, are included in error logs.
  - Prometheus metrics for outgoing and incoming federation requests added. They can be enabled by setting `metrics.serviceMonitor.enabled`, like in other charts. (#3556)

* CLI tool to consume messages from a RabbitMQ queue (#3589, #3655)

* Removed user and client threshold fields from mls migration feature. (#3364)

* Include timestamp in s3 upload path for test logs (#3621)

* Migrating the following routes to the Servant API form.

  POST /provider/services
  GET /provider/services
  GET /provider/services/:sid
  PUT /provider/services/:sid
  PUT /provider/services/:sid/connection
  DELETE /provider/services/:sid
  GET /providers/:pid/services
  GET /providers/:pid/services/:sid
  GET /services
  GET /services/tags
  GET /teams/:tid/services/whitelisted
  POST /teams/:tid/services/whitelist (#3554)

* Provider API has been migrated to servant (#3547)

* background-worker: Get list of domains from RabbitMQ instead of brig for pushing backend notifications (#3588)

* Avoid including MLS application messages in the sender client's event stream. (#3379)

* Avoid empty pushes when chunking pushes in galley (#PR_NOT_FOUND)

* Introduce a Galley DB table for subconversations (#2869)

* Support mapping MLS group IDs to subconversations (#2869)

* change version and conversation type to 16 bit in group ID serialisation (#3353)

* Brig does not perform key package ref mapping anymore. Claimed key packages are simply removed from the `mls_key_packages` table. The `mls_key_package_refs` table is now unused, and will be removed in the future. (#3172)

* Add intermediate "mixed" protocol for migrating from Proteus to MLS (#3292)

* - Do not perform client checks for add and remove proposals in mixed conversations
  - Restrict protocol updates to team conversations
  - Disallow MLS application messages in mixed conversations
  - Send remove proposals when users leave mixed conversations (#3303)

* New cron job to save data usable to watch the progress of the Proteus to MLS migration in S3 bucket.

  **IMPORTANT:** This cron job is _not_ meant for general use! It can leak data about one team to other teams. (#3579)

* Subconversations are now created on their first commit (#3355)

* Propagate messages in MLS subconversations (#2937)

* Move some MLS tests to new integration suite (#3286)

* Check validity of notification IDs in the notification API (#3550)

* stern: Optimize RAM usage of /i/users/meta-info (#3522)

* Additional integration test for federated connections (#3538)

* The bot API is now migrated to servant (#3540)

* `rusty-jwt-tools` is upgraded to version 0.5.0 (#3572)

* Refactored schema version tracking from manually managed to automatic. (#3643)

* Avoid unnecessary error logs on service shutdown (#3592)

* Introduce an effect for subconversations (#2869)

* Via the update path update the key package of the committer in epoch 0 of a subconversation (#2975)

* Add more tests for joining a subconversation (#2974)

* Added `/tools/db/repair-brig-clients-table` to clean up after the fix in #3504 (#3507)

* Distinguish between update and upsert cassandra commands (follow-up to #3504) (#3513)

* Truncate `galley.mls_group_member_client` table and drop `galley.member_client` table.

  The data in `mls_group_member_client` could contain nulls from client testing in prod. So, its OK to truncate it.
  The `member_client` table is unused. (#3648)

* All integration tests can generate XML reports.

  To generate the report in brig-integration, galley-integration,
  cargohold-integration, gundeck-integration, stern-integration and the new
  integration suite pass `--xml=<outfile>` to generate the XML file.

  For spar-integration and federator-integration pass `-f junit` and set
  `JUNIT_OUTPUT_DIRECTORY` and `JUNIT_SUITE_NAME` environment variables. The XML
  report will be generated at `$JUNIT_OUTPUT_DIRECTORY/junit.xml`.

  (#3568, #3633)


## Federation changes


* Add subconversation ID to onMLSMessageSent request payload. (#3270)

* Derive group ID from qualified conversation ID and, if applicable,
  subconversation ID.

  Retire mapping from group IDs to conversation IDs. (group_id_conv_id)

  Remove federation endpoints
  - on-new-remote-conversation,
  - on-new-remote-subconversation, and
  - on-delete-mls-conversation
  which were used to synchronise the group to conversation mapping. (#3309)

* Reorganise the federation API such that queueing notification endpoints are separate from synchronous endpoints. Also simplify queueing federation notification endpoints. (#3647)

* Introduce an endpoint for resetting a remote subconversation (#2964)

* Split federation endpoint into on-new-remote-conversation and on-new-remote-subconversation
  Call on-new-remote-subconversation when a new subconversation is created
  Call on-new-remote-subconversation for all existing subconversations when a new backend gets involved
  Call on-new-remote-subconversation when a subconversation is reset (#2997)

* federator: Allow setting TCP connection timeout for HTTP2 requests

  The helm chart defaults it to 5s which should be best for most installations. (#3595)

* Constrain which federation endpoints can be used via the queueing federation client (#3629)

* There is a breaking change in the "on-mls-message-sent" federation endpoint due to queueing. Now that there is retrying because of queueing, the endpoint can no longer respond with a list of unreachable users. (#3629)

* Remote MLS messages get queued via RabbitMQ (#PR_NOT_FOUND)


# [2023-08-16] (Chart Release 4.38.0)

## Bug fixes and other updates

* Fix syntax error in cassandra update to `brig.client`. (#3508)


# [2023-08-16] (Chart Release 4.37.0)

## API changes


* Conversation creation endpoints can now return `unreachable_backends` error responses with status code 533 if any of the involved backends are unreachable. The conversation is not created in that case. (#3486)


## Bug fixes and other updates


* Make sure cassandra updates do not re-introduce removed content. (#3504)


## Federation changes


* Return `unreachable_backends` error when some backends of newly added users to a conversation are not reachable (#3496)


# [2023-08-11] (Chart Release 4.36.0)

## Release notes


* **federation only** Introduce background-worker

  This release introduces a new component: background-worker. This is currently
  only used to federation-related tasks. Enabling federation in
  the wire-server helm chart automatically installs this component.

  When federation is enabled, wire-server will require running RabbitMQ. The helm
  chart in `rabbitmq` can be used to install RabbitMQ. Please refer to the
  documentation at https://docs.wire.com to install RabbitMQ in Kubernetes. These
  new configurations are required:

  ```yaml
  brig:
    config:
      rabbitmq:
        host: rabbitmq
        port: 5672
        vHost: /
    secrets:
      rabbitmq:
        username: <YOUR_USERNAME>
        password: <YOUR_PASSWORD>
  galley:
    config:
      rabbitmq:
        host: rabbitmq
        port: 5672
        vHost: /
    secrets:
      rabbitmq:
        username: <YOUR_USERNAME>
        password: <YOUR_PASSWORD>
  background-worker:
    config:
      rabbitmq:
        host: rabbitmq
        port: 5672
        vHost: /
        adminPort: 15672
    secrets:
      rabbitmq:
        username: <YOUR_USERNAME>
        password: <YOUR_PASSWORD>
  ```

  The above are the default values (except for secrets, which do not have
  defaults), if they work they are not required to be configured.
  (#3276, #3314, #3333, #3366, #3383, #3391)

* **Federation only** A few helm values related to federation have been renamed, no action is required if federation was disabled.
  If federation was enabled these values must be renamed in the wire-server chart:
  - tags.federator -> tags.federation
  - brig.enableFederator -> brig.enableFederation
  - galley.enableFederator -> galley.enableFederation
  - cargohold.enableFederator -> galley.enableFederation

  So, an old config which looked like this:

  ```yaml
  tags:
    federator: true
  brig:
    enableFederator: true
  galley:
    enableFederator: true
  cargohold:
    enableFederator: true
  ```

  would now look like this:

  ```yaml
  tags:
    federation: true
  brig:
    enableFederation: true
  galley:
    enableFederation: true
  cargohold:
    enableFederation: true
  ```
   (#3236)

* **Federation only** From this release on, remote connections can be configured via an
  internal REST API; the remote connections configured in the
  values.yaml file(s) will be honored for a transition period, but will
  be ignored starting in some future release.

  YOU NEED TO UPDATE YOUR BRIG HELM VALUES BEFORE DEPLOYING THIS RELEASE.

  Add the following to brig:

  ```
  brig:
    config:
      optSettings:
        setFederationStrategy: allowNone # [allowAll | allowDynamic | allowNone]
        setFederationDomainConfigsUpdateFreq: 10 # seconds
  ```

  `allowNone` is equivalent to `allowList` with empty list; `allowAll`
  remains the same as before; `allowDynamic` is `allowList`, but the
  list is now stored in cassandra, not the config file.

  If your federator config values contain something like this:

  ```
      federationStrategy:
        allowedDomains:
        - red.example.com
        - blue.example.com
  ```

  you need to make sure that the following lines are part of your brig
  config (after the upgrade and until you have loaded the data into
  casssandra, federation with those domains won't possible if you forget
  this):

  ```
  brig:
    config:
      optSettings:
        setFederationDomainConfigs:
        - domain: red.example.com
          search_policy: full_search
        - domain: blue.example.com
          search_policy: no_search
  ```

  The search policy for a remote backend can be:
  - `no_search`: No users are returned by federated searches. default.
  - `exact_handle_search`: Only users where the handle exactly matches are returned.
  - `full_search`: Additionally to exact_handle_search, users are found by a freetext search on handle and display name.

  Once the new release is deployed, you need to copy all the data from
  the config files into `brig.federation_remotes` in cassandra [internal
  CRUD
  API](https://staging-nginz-https.zinfra.io/api-internal/swagger-ui/brig/);
  look for `/i/federation/remotes`).

  Once the upgrade has been deployed *and* cassandra has been filled
  with the temporary contents of
  `brig.config.optSettings.setFederationDomainConfigs`, it is safe to
  remove the latter and the above lines from the federator config.

  [See also.](http://docs.wire.com/understand/configure-federation.html#if-your-instance-has-been-federating-before) (#3260, #3384, #3389)

* Upgrade team-settings version to 4.15.0-v0.31.16-0-8138d2e (#2180)

* Upgrade webapp version to 2023-07-13-production.0-v0.31.16-0-a9b67c6 (#2302)

* Update email templates from https://github.com/wireapp/wire-emails (#3386)

* Removed brig configuration value from gundeck. (#3404)


## API changes


* Updating conversation meta-data APIs to be fault tolerant of unavailable federation servers. (#3229)

* Adding users in Proteus will only succeed if all federated backends hosting the
  users are available. Otherwise, the endpoint will fail with a Federation error,
  enumerating all unavailable domains. (#3449)

* Added a new notification event type, "federation.delete". (#3397)
  This event contains a single domain for a remote server that the local server is de-federating from.
  This notification is sent twice during de-federation. Once before and once after cleaning up and removing references to the remote server from the local database.

* list unavailable backends as JSON on federation-unreachable-domains-error
  - extend `federation-unreachable-domains-error` by `FederationErrorData`
  - add `domains` field in `FederationErrorData`, containing the list of failing
    domains
  - deprecate `domain` field in `FederationErrorData` which now contains the first
    element of `domains` (#3407)

* Throw when remote users to be added to an MLS conversation are unreachable (#3322)

* The `connection-update` internal Brig endpoint now has a different JSON format for its request body. See the swagger documentation for details. (#3458)

* Client objects have gained an optional `last_active` field. Whenever a client fetches notifications via `GET /notifications`, as long as it provides a client parameter, the `last_active` field of that client is updated, and set to the current timestamp, rounded to the next multiple of a week. (#3409)

* The `POST /conversations` endpoint now in case of the Proteus protocol gives a 503 error response listing unreachable backends in case there were any, instead of a 2xx response by adding only members from reachable backends. (#3479)

* User objects have gained a `supported_protocols` field. Users can set it to any subset of `["proteus", "mls"]` using `PUT /self/supported-protocols`. There is also a new endpoint `GET /users/:domain/:id/supported-protocols`. The backend does not assign any semantics to this field, but it is intended to be used to coordinate migration to MLS across the clients of a user, as well as between two users participating in a 1-1 conversation. (#3326)

* Several federation Galley endpoints have a breaking change in their response types: "leave-conversation", "update-conversation" and "send-mls-message". They have been extended with information related to unreachable users. (#3248)


## Features


* Add federation options to the `coturn` Helm chart including DTLS support. The options themselves are strongly inspired by the `restund` Helm chart. (#3283)

* Let cargohold redirect to different s3 download endpoints according to a `multiIngress` configuration. This is part of a larger multi-ingress story where one backend can pretend to be multiple ones by using different domains for different users. (#3264)

* Introduce `nginx_conf.additional_external_env_domains` (*nginz* and *cannon*) setting to configure CORS headers for multiple domains. (#3368)

* Add configuration options to setup instances of the `nginx-ingress-services` chart to act as additional ingresses (with sourrounding infrastructure) to provide additional domains for the same backend. (#3375)

* Nonce base 64 encoding is now unpadded (#3255)

* `MlsE2EIdConfig` does now contain an ACME discovery URL and `verificationExpiration` is now a duration. (#3237, #3244)

* Functionality to determine the federation status between federating remote backends (#3290)

* Prevent conversation creation if any two federated backends are not connected to each other (#3382)

* Improve gundeck performance: notifications to multiple recipients are stored in a normalized manner. (#3403)

* When a proteus message is send and a remote user's backend is offline, the message will be enqueued and reported as `failed_to_confirm_clients` (#3460, #3474)

* Check if remote backends are connected on adding conversation members (#3483)

* In a setting where remote participants are included in a freshly created Proteus conversation, the backend now sends a conversation.create and a conversation.member-join event per user once all remote participants are confirmed.  This fixes a bug where remote conv members would get false entries in the member lists in these events. (#3359)

* Enable indexed billing members by default and remove the feature flag (#3434)

* stern/backoffice: read, update, delete domain login redirects to custom backends (#3471)


## Bug fixes and other updates


* If role is not set ([], null, or field missing) in scim-put-user, do not change role to default in brig (#3488)

* Do not accept federation traffic from not-federating backends (#3484)

* Bump coturn default image to upstream coturn 4.6.2 + custom Wire code including a bugfix for a bug that resulted in unstable operation during higher load. (#3250)

* Get the correct domain for DPoP access token generation (#3255)

* Correct http host is passed to proxy request (#3263)

* Use backend domain for DPoP access token request (#3267)

* The DPoP access token is now base64 encoded (once) (#3269)

* Fix `nginx.conf` for local integration tests (#3362)

* Fix cross domain user search (#3420)

* backoffice/stern
  - Fixed `/i/user/meta-info` (#3436)
  - Fixed `/i/user/meta-info` (#3281)
  - Register/Update OAuth client via backoffice/stern (#3305)

* Fix: When defederating, don't crash on already-deleted conversations. (#3478)

* No `conversation.delete` event is sent to users during de-federation clean up (#3485)


## Documentation


* Improve the cassandra developer guidelines under https://docs.wire.com/developer/developer/cassandra-interaction.html (#3342)

* Document crypto library dependencies and sources of randomness (#3254)

* Add 'grepinclude' sphinx directive to document with some code snippets. (#3256)

* swagger:
  - Render `Named` names as "internal route ID" in swagger UI. (#3319)
  - Make /api/swagger{-ui,.json} TOC html pages to all versions (#3259)
  - Explain links to swagger docs better on docs.wire.com (#3388)
  - Swagger docs for custom backends (#3415)

* SSO Faq entry on CSP (#3398, #3491)



## Internal changes


* Export `Data.String.Conversions.cs` from `Imports` (#3320)

* Metrics for federator are available at `GET /i/metrics` for both the internal and external servers. (#3467)

* Add the status endpoint to both federator ports (#3443)

* Better errors in golden tests (#3370)

* In CI integration tests, use redis-ephemeral in master mode (may be reverted in the future, see PR details) (#3446)

* Containers now run as non-root, to improve compatibility with default PodSecurityPolicies in more recent versions of Kubernetes. (#3352)

* By default, the coturn helm chart will no longer log verbosely. This can be enabled if desired. (#3238)

* Delete libraries api-bot and api-client. Also delete tools from api-simulation. (#3395)

* Use feature singletons in TeamFeatureStore (#3308)

* Adding a new internal API to Brig and Galley to defederate domains.  Background-Worker has been reworked to seperate AMQP channel handling from processing. This was done to allow a defederation worker to share the same connection management process with notification pusher. (#3378)

* Improved websocket tests:
  - better error reporting
  - choose the correct backend when establishing a websocket connection (#3393)

* /integration (#3293)
  - Add convenience getJSON and getBody functions (#3293)
  - baseRequest now adds Z headers automatically (#3293)
  - Add liftIO versions of putStrLn etc (#3293)
  - Add Show instances for MLSState (#3293)
  - Implement test listing (#3301)
  - Port MLS test framework (#3288)
  - Support spawning multiple dynamic backends (#3316)
  - Split App module in integration package (#3273)
  - Test swagger docs (#3367)
  - Add parametrised tests (#3296)

* On CI runs, provide additional context when 'helmfile install' fails. (#3400)

* [hscim] make `jsonLower` fail on duplicate fields (#3346)

* Clean up output and logs (#3371)
  - integration: Remove debug messages from ModService tests
  - Do not log rabbit MQ connection failures on async exceptions
  - cannon: Do not print uncaught SignalledToExit exceptions to stdout

* End-to-end test for creating a DPoP access token for the E2EID client certificate enrollment (#3255)

* backoffice/stern
  - more integration tests and fixes (#3232, #3239)
  - `stern` is added to the new run-services implementation for the integration tests (#3425)

* Fixed eventually function in test for potentially less flakiness (#3240)

* Script to bulk-change/-repair user's scim and brig email address (#3321, #3331)

* Servantify brig internal api (#3346, #3338, #3339)

* Updated rusty-jwt-tools and error mapping (#3348)

* Reuse HTTP2 connections from brig, galley, cargohold and federator (#3120, #3233)

* Add combinator for maps with arbitrary keys in `schema-profunctor` (#3372)

* Introduce SearchContacts permission (#3252)

* All wire-server containers now run in a restricted securityContext when run on k8s >= 1.24 (#3351)

* Adding graceful shutdown handling to background-worker to allow it to finish processing its current message before the service quits. (#3421)


# [2023-04-17] (Chart Release 4.35.0)

## Release notes


* Wire cloud operators only: Before deploying apply the changes from https://github.com/zinfra/cailleach/pull/1586 to production as well. (#3146)

* New 'ingress-nginx-controller' wrapper chart compatible with kubernetes versions [1.23 - 1.26]. The old one 'nginx-ingress-controller' (compatible only up to k8s 1.19) is now DEPRECATED.
  We advise to upgrade your version of kubernetes in use to 1.23 or higher (we tested on kubernetes version 1.26), and to make use of the new ingress controller chart. Main features:
  - up-to-date nginx version ('1.21.6')
  - TLS 1.3 support (including allowing specifying which cipher suites to use)
  - security fixes
  - no more accidental logging of Wire access tokens under specific circumstances

  The 'kind: Ingress' resources installed via 'nginx-ingress-services' chart remain compatible with both the old and the new ingress controller, and k8s versions [1.18 - 1.26]. In case you upgrade an existing kubernetes cluster (not recommended), you may need to first uninstall the old controller before installing the new controller chart.

  In case you have custom overrides, you need to modify the directory name and top-level configuration key:

  ```diff
  # If you have overrides for the controller chart (such as cipher suites), ensure to rename file and top-level key:
  -# nginx-ingress-controller/values.yaml
  +# ingress-nginx-controller/values.yaml
  -nginx-ingress:
  +ingress-nginx:
     controller:
       # ...
  ```

  and double-check if all overrides you use are indeed provided under the same name by the upstream chart. See also the default overrides in [the default values.yaml](https://github.com/wireapp/wire-server/blob/develop/charts/ingress-nginx-controller/values.yaml).

  In case you use helmfile change your ingress controller like this:

  ```diff
  # helmfile.yaml
  releases:
  -  - name: 'nginx-ingress-controller'
  +  - name: 'ingress-nginx-controller'
       namespace: 'wire'
  -    chart: 'wire/nginx-ingress-controller'
  +    chart: 'wire/ingress-nginx-controller'
       version: 'CHANGE_ME'
  ```

  For more information read the documentation under https://docs.wire.com/how-to/install/ingress.html (or go to https://docs.wire.com and search for "ingress-nginx-controller") (#3140)

* If you are using OAuth (`optSettings.setOAuthEnabled: true` in brig config): before the deployment of wire-server the private and public keys for OAuth have to be provided for `brig` and `nginz` (see `docs/src/developer/reference/oauth.md` for more information) (#2989)

* Upgrade webapp version to 2023-04-11-production.0-v0.31.13-0-bb91157 (#2302)


## API changes


* Adding a new version of /list-users that allows for partial success. (#3117)

* Added a `failed_to_send` field to response when sending mls messages. (#3081)

* List failed-to-add remote users in response to `POST /conversations` (#3150)

* Updating the V4 version of /users/list-prekeys to return partial successes, listing users that could not be listed. (#3108)

* Non-binding team endpoints are removed from API version V4 (#3213)


## Features


* Add TLS and basic authentication to the inbucket (fake webmailer) ingress. (#3161)

* OAuth support for authorization of a curated list of 3rd party applications (see <https://docs.wire.com/developer/reference/oauth.html> for details) (#2989)

* Enforce a minimum length of 8 characters when setting a new password (#3137)

* Optional password for guest links (#3149)

* Authorization Code Flow with PKCE support (#3165)

* `conversations/join` endpoint rate limited per IP address (#3202)


## Bug fixes and other updates


* coturn helm chart: use a memory-backed folder to store sqllite DB to improve performance (#3220)

* Coturn helm chart: Increase the default timeout of liveness/readiness probe and make it configurable (#3218)

* When using the (now deprecated) ingress controller on older versions of kubernetes, ensure query parameters are not logged in the ingress logs (#3139)

* Fix version parsing in swagger-ui end-points (#3152)

* Fix a rate-limit exemption whereby authenticated endpoints did not get the unlimited_requests_endpoint, if set, applied. This is a concern for the webapp and calls to /assets, which can happen in larger numbers on initial loading. A previous change in [this PR](https://github.com/wireapp/wire-server/pull/2786) had no effect. This PR also increases default rate limits, to compensate for [new ingress controller chart](https://github.com/wireapp/wire-server/pull/3140)'s default topologyAwareRouting. (#3138, #3201)


## Documentation


* Add a client API version bump checklist (#3135)

* Fix the Swagger documentation for the failed_to_send field in the response of the Proteus message sending endpoint (#3223)

* Extend docs to support render plantuml directly, rewrote the saml flow diagram in plantuml (#3226)

* Allow swagger on disabled versions. (#3196)

* Documentation of setting up SSO integration with Okta was outdated with images from Okta Classic UI, the new version was updated using Oktas latest design. (#3175)


## Internal changes


* When sending a push message, stop deleting the push token and start recreating
  ARN when ARN is reported as invalid on AWS, but push token still is present in
  Cassandra. This allows on-demand migrations from one AWS account used for push
  notifications to another one. (#3162)

* We don't explicitly set with-compiler inside the cabal.project file anymore, because the version of GHC is controlled by Nix, and our nixpkgs pin. (#3209)

* - integration tests on CI will use either the old or the new ingress controller; depending on which kubernetes version they run on.
  - upgrade `kubectl` to default from the nixpkgs channel (currently `1.26`) by removing the manual version pin on 1.19
  - upgrade `helmfile` to default from the nixpkgs channel by removing the manual version pin
  - upgrade `helm` to default from the nixpkgs channel by removing the manual version pin
  - add `kubelogin-oidc` so the kubectl in this environment can also talk to kubernetes clusters using OIDC (#3140)

* Make new record syntax a language default (#3192)

* nixpkgs has been bumped to a more recent checkout (8c619a1f3cedd16ea172146e30645e703d21bfc1 -> 402cc3633cc60dfc50378197305c984518b30773, 2023-02-12 -> 2023-03-28). (#3206)

* Introduce VersionNumber newtype (see `/libs/wire-api/src/Wire/API/Routes/Version.hs` for explanation) (#3075)

* Fix a memory leak in `gundeck` when Redis is offline (#3136)

* Rust library `rusty-jwt-tools` upgraded to latest version (#3142)

* Updated rusty-jwt-tools to version 0.3.4 (#3194)

* Integration tests for backoffice/stern (#3216)

* ormolu: don't redundantly add language extensions from dead package-defaults.yaml (#3193)

* Stop support for versions on internal APIs (#3200)

* helm charts: bump kubectl docker images from 1.19.7 to 1.24.12 (#3221)

* Add an option (`UPLOAD_LOGS`) to upload integration test logs to AWS S3. (#3169)


## Federation changes


* Do not cause denial of service when creating a conversation with users from an unreachable backend (#3150)

* Report federated Proteus message sending errors to clients (#3097)

* Fix bug with asset downloads and large federated responses (#3154)


# [2023-03-06] (Chart Release 4.34.0)

## Release notes


* In (the unlikely) case your server config file contains `setWhitelist:`, you need to change this before the upgrade!  It used to refer to a whitelisting service, which is now replaced with a local list of allowed domains and phone numbers.  See [docs](https://docs.wire.com/developer/reference/user/activation.html?highlight=whitelist#phone-email-whitelist) for details.  Migration path: add new config fields; upgrade, remove old config fields. (#3043)

* The coturn Helm chart has been promoted to *beta* level stability. (#3078)


## API changes


* API v3 is now supported. The new MLS endpoints introduced in API v3 have been removed, and are now only available under v4. (#3122)


## Features


* Add internal endpoints of `cargohold`, `galley`, `legalhold` and `spar` to the Swagger docs for internal endpoints. (#3007)

* The coturn container image included in the coturn Helm chart was updated to
  version `4.6.0-wireapp.4`.

  With this version of coturn, the Prometheus metrics endpoint has been
  updated, and the `turn_active_allocations` metric label has been *renamed* to
  `turn_total_allocations`. (#3078)

* Better error message for invalid ID in a credential when uploading MLS key packages (#3102)

* Add Swagger documentation for internal endpoints. It's reachable at the path `/v<n>/api-internal/swagger{-ui,.json}`. (#3003)

* Render one Swagger page per internal endpoint. This superseeds the previous Swagger docs page for all internal endpoints. (#3094)

* Feature flag for Outlook calendar integration (#3025)

* Team feature setting for MLS end-to-end identity was added and server setting `setEnableMls` is exposed via new authorized endpoint `GET /system/settings` (#3082)


## Bug fixes and other updates


* The container image used for handling online TLS certificate updates in the
  coturn Helm chart was updated to a version with metadata compatible with
  containerd. (#3078)

* Fix a bug in the helm chart's nginx-ingress-services / federator Ingress resource introduced in the last release. (#3034)

* Remove overly restricte api check (#3131)

* Typing indicators not working accross federated backends (#3118)


## Documentation


* Extend the docs on the federation error type (#3045)

* Update SAML/SCIM docs (#3038)


## Internal changes


* - use exponential backoff for retrying requests to Amazon
  - also retry in case of server-side rate limiting by Amazon (#3121)

* Also run the 'backoffice' pod in CI (to test it can successfully start) (#3130)

* Make brig-schema a little faster by merging the first 34 schema migrations on fresh installations. (#3099)

* Deflake integration test: metrics (#3053)

* Lower the log level of federator inotify (#3056)

* use Wai's settings for graceful shutdown (#3069)

* CI integration setup time should be reduced: tweak the way cassandra-ephemeral is started (#3052)

* charts: Mark all service/secret/configmap test resources to be re-created by defining them as helm hooks (#3037, #3049)

* New integration test script with support for running end2end tests locally (#3062)

* Bump nixpkgs to latest commit on nixpkgs-unstable branch (#3084)

* Add config to allow to run helm tests for different services in parallel; improve integration test output logs (#3040)

*  Run brig and galley integration tests concurrently (#2825)

* Add wrapper for bitnami/postgresql chart. (#3012)

* Branch on performAction tags for finer-grained CallsFed constraints (#3030)

* Fixed broken stern endpoint `POST i/user/meta-info` (#3035)

* Make stern fail on startup if supported backend api version needs bumping (#3035)

* Automatically track CallsFed constraints via a GHC plugin (#3083)

* Rust library `rusty-jwt-tools` upgraded to latest version (#3112)

* Fixed test of jwt-tools Rust FFI (#3125)

* Enabling warnings for redundant constraints and removing the redundant
  constraints. (#3009)

* Migrate `/teams/notifications` to use the Servant library. (#3020)

* Split polysemy `Members` constraints into multiple `Member` constraints (#3093)


## Federation changes


* Use `HsOpenSSL` instead of `tls` for federation communication. (#3051)


# [2023-01-26] (Chart Release 4.31.0)

## Release notes


* wire-server helm charts using Ingress resources are now compatible with kubernetes versions 1.22, 1.23 and 1.24 (but remain compatible with older versions of kubernetes).

  If you upgrade to this version of helm charts and/or you upgrade your version of kubernetes while wire-server is deployed, you may find that `helm update` or `helmfile apply/sync` gives an error like this:

  > Error: UPGRADE FAILED: current release manifest contains removed kubernetes api(s) for this kubernetes version and it is therefore unable to build the kubernetes objects for performing the diff. error from kubernetes: unable to recognize "": no matches for kind "Ingress" in version "extensions/v1beta1"

  In which case you can use the [helm mapkubeapis plugin](https://github.com/helm/helm-mapkubeapis) to upgrade an existing release with the following command:

  ```sh
  # install plugin version 0.1.0 (more recent may not work)
  helm plugin install --version v0.1.0 https://github.com/helm/helm-mapkubeapis
  # adjust helm release name and namespace as required
  helm mapkubeapis --namespace wire nginx-ingress-services
  ```

  Alternatively, if a few minutes of downtime are not a problem; you can `helm delete` a release and re-install it again, which will work without the above plugin. (#3002)

* Upgrade team-settings version to 4.14.0-v0.31.9-0-bf82b46 (#2180)

* Upgrade webapp version to 2023-01-24-production.0-v0.31.9-0-17b742f (#2302)


## API changes


* The unqualified `GET /conversations/:id` endpoint has been removed from API v3, and is restored to the previous behaviour of returning a Conversation using the v2 schema. Similarly, its qualified counterpart `GET /conversations/:domain/:id` now returns a v2 Conversation when accessed through API v2. (#2992)


## Bug fixes and other updates


* Fix pagination in team user search (make search key unique) (#2968)

* Update `inbucket` (fake smtp server) chart dependency: The prior version relied on an image that has been removed from docker hub. Thus, our own `inbucket` chart could not be deployed anymore. (#2998)


## Documentation


* Add sphinx-copybutton plugin to make copying snippets of code from docs.wire.com easier. (#2900)

* Hook federated API call documentation into docs.wire.com (manually). (#2988)

* Tool for dumping fed call graphs (dot/graphviz and csv); see README for details (#2973)


## Internal changes


* Add Helm chart to configure clusters managed by k8ssandra-operator for test environments. (#2981)

* Fix kind setup for running end-to-end federation tests locally. (#3008)

* Fix Makefile target kind-restart-all. (#3015)

* Add combinators for creating mocked federator responses in integration tests (#3014)

* Add two integration tests arounds last prekeys (#2694)

* Fix `make clean` (#2965, #2978)

* Make ID tags more readable by expanding abbreviations to full names. (#2991)

* Unused old swagger code removed from stern and team features (#3017)

* Refactor Writetime from Int64 to wrapper of UTCTime (#2994)

* Restructure docs.wire.com (#2986)

* Fixed flaky team user search integration test (#2996)


# [2023-01-12] (Chart Release 4.30.0)

## Release notes


* This realease migrates data from `galley.member_client` to `galley.mls_group_member_client`. When upgrading wire-server no manual steps are required. (#2859)

* Upgrade webapp version to 2022-12-19-production.0-v0.31.9-0-6b2f2bf (#2302)


## API changes


* - The endpoints `POST /conversations/list` and `GET /conversations` have been removed. Use `POST /conversations/list-ids` followed by `POST /conversations/list` instead.
  - The endpoint `PUT /conversations/:id/access` has been removed. Use its qualified counterpart instead.
  - The field `access_role_v2` in the `Conversation` type, in the request body of `POST /conversations`, and in the request body of `PUT /conversations/:domain/:id/access` has been removed. Its content is now contained in the `access_role` field instead. It replaces the legacy access role, previously contained in the `access_role` field.
  - Clients implementing the V3 API must be prepared to handle a change in the format of the conversation.access_update event. Namely, the field access_role_v2 has become optional. When missing, its value is to be found in the field access_role. (#2841)

* Added a domain parameter to the typing indicator status update API (#2892)

* Support MLS self-conversations via a new endpoint `GET /conversations/mls-self`. This removes the `PUT` counterpart introduced in #2730 (#2839)

* List the MLS self-conversation automatically without needing to call `GET /conversations/mls-self` first (#2856)

* Fail early in galley when the MLS removal key is not configured (#2899)

* Introduce a flag in brig to enable MLS explicitly. When this flag is set to false or absent, MLS functionality is completely disabled and all MLS endpoints fail immediately. (#2913)

* Conversation events may have a "subconv" field for events that originate in a MLS subconversation (#2933)

* `GET /system/settings/unauthorized` returns a curated set of system settings from brig. The endpoint is reachable without authentication/authorization. It's meant to be used by apps to adjust their behavior (e.g. to show a registration dialog if registrations are enabled on the backend.) Currently, only the `setRestrictUserCreation` flag is exported. Other options may be added in future (in consultation with the security department.) (#2903)


## Features


* The coturn Helm chart now has a `.tls.ciphers` option to allow setting
  the cipher list for TLS connections, when TLS is enabled. By default,
  this option is set to a cipher list which is compliant with [BSI
  TR-02102-2](https://www.bsi.bund.de/SharedDocs/Downloads/EN/BSI/Publications/TechGuidelines/TG02102/BSI-TR-02102-2.pdf). (#2924)

* **Nginz helm chart**: The list of upstreams is split into `nginx_conf.upstreams` and
  `nginx_conf.extra_upstreams`. Extra upstreams are disabled by default. They can
  be enabled by adding their name (entry's key) to
  `nginx_conf.enabled_extra_upstreams`. `nginx_conf.ignored_upstreams` is only
  applied to upstreams from `nginx_conf.upstreams`. In the default configuration
  of `nginz` extra upstreams are `ibis`, `galeb`, `calling-test` and `proxy`. If one
  of those is deployed, its name has be be added to
  `nginx_conf.enabled_extra_upstreams` (otherwise, it won't be reachable). Unless
  `nginx_conf.upstreams` hasn't been changed manually (overriding its default),
  this should be the only needed migration step. (#2849)

* A team member's role can now be provisioned via SCIM (#2851, #2855)

* Team search endpoint now supports pagination (#2898, #2895)

* Introduce optional disabledAPIVersions configuration setting (#2951)

* Add more logs to SMTP mail sending. Ensure that logs are written before the application fails due to SMTP misconfiguration. (#2818)

* Added typing indicator status propagation to federated environments (#2892)

* Allow vhost style addressing for S3 as path style is not supported for newer buckets.

  More info: https://aws.amazon.com/blogs/aws/amazon-s3-path-deprecation-plan-the-rest-of-the-story/ (#2955)


## Bug fixes and other updates


* Fix typo for Servicemonitor enable var in default values for helm charts. (#2896)

* The parser for the AWS/SNS error message to explain that an endpoint is already in use was incorrect. This lead to an "invalid token" error when registering push tokens for multiple user accounts (user ids) instead of updating the SNS endpoint with an additional user id. (#2921)

* Avoid client deletion edge case condition which can lead to inconsistent data between brig and galley's clients tables. (#2830)

* Conversations inside events are now serialised using the format of API V2 (#2971)

* Do not throw 500 when listing conversations and MLS is not configured (#2893)

* Do not list MLS self-conversation in client API v1 and v2 if it exists (#2872)

* Limit 2FA code retries to 3 attempts (#2960)

* Fix bug in MLS user removal from conversation: the list of removed clients has to be compared with those in the conversation, not the list of *all* clients of that user (#2817)

* Due to `sftd` changing how configuration is handled for "multi-SFT" calling (starting with version 3.1.10), new options have been added to the `sftd` Helm chart for compatibility with these newer versions. (#2886)

* For sftd/coturn/restund, fixed a bug in external ip address lookup, in case Kubernetes Node Name doesn't equal hostname. (#2837)

* Requesting a new token with the client_id now works correctly when the old token is part of the request (#2860)


## Documentation


* Add extra section to the deeplink docs to explain the socks proxy support while login. (#2885)

* Describe the auth cookie throttling mechanism. And overhaul the description of auth cookies in general. (#2941)

* PR guidelines docs are updated with correct helm configuration syntax (#2889)


## Internal changes


* Log AWS / SNS invalid token responses. This is helpful for native push notification debugging purposes. (#2908)

* Add tests for invitation urls in team invitation responses. These depend on the settings of galley. (#2797)

* brig: Allow multiple threads to run simultaneously (#2972)

* Remove support for compiling local docker images with buildah. Nix is used to build docker images these days (#2822)

* Nix-created docker images: add some debugging tools in the containers, and add 'make build-image-<packagename>' for convenience (#2829)

* Added typeclasses to track uses of federated calls across the codebase. (#2940)

* Split galley API routes and handler definitions into several modules (#2820)

* Default intraListing to true. This means that the list of clients, so far saved in both brig's and galley's databases, will still be written to both, but only read from brig's database. This avoids cases where these two tables go out of sync. Brig becomes the source of truth for clients. In the future, if this holds, code and data for galley's clients table can be removed. (#2847)

* Introduce the `MakesFederatedCall` Servant combinator (#2950)

* Bump nixpkgs to latest unstable. Stop using forked nixpkgs. (#2828)

* Optimize memory usage while creating large conversations (#2970)

* Reduce Polysemy-induced high memory requirements (#2947)

* Brig calling API is now migrated to servant (#2815)

* Fixed flaky feature TTL integration test (#2823)

* Brig teams API is now migrated to servant (#2824)

* Add 'inconsistencies' tool to check for, and repair certain kinds of data inconsistencies across different cassandra tables. (#2840)

* Backoffice Swagger 2.x docs is exposed on `/` and the old Swagger has been removed. Backoffice helm chart only runs stern without an extra nginx. (#2846)

* Give proxy service a servant routing table for swagger (not for replacing wai-route; see comments in source code) (#2848)

* Stern API endpoint `GET ejpd-info` has now the correct HTTP method (#2850)

* External commits: add additional checks (#2852)

* Golden tests for conversation and feature config event schemas (#2861)

* Add startup probe to brig helm chart. (#2878)

* Track federated calls in types across the codebase. (#2940)

* Update nix pins to point at polysemy-1.8.0.0 (#2949)

* Add MakesFederatedCall combinators to Galley (#2957)

* Fix `make clean`; allow new data constructors in `ToSchema Version` instance (#2965)

* Refactor and simplify MLS message handling logic (#2844)

* Remove cassandra queries to the user_keys_hash table, as they are never read anymore since 'onboarding' / auto-connect was removed in https://github.com/wireapp/wire-server/pull/1005 (#2902)

* Replay external backend proposals after forwarding external commits.
  One column added to Galley's mls_proposal_refs. (#2842)

* Remove an unused effect for remote conversation listing (#2954)

* Introduce types for subconversations (#2925)

* Use treefmt to ensure consistent formatting of .nix files, use for shellcheck too (#2831)


## Federation changes


* Honour MLS flag in brig's federation API (#2946)

* Split the Proteus and MLS message sending requests into separate types. The MLS request now supports MLS subconversations. This is a federation API breaking change. (#2925)

* Injects federated calls into the `x-wire-makes-federated-calls-to` extension of the swagger Operations (#2950)


# [2022-12-09] (Chart Release 4.29.0)

## Bug fixes and other updates

* Prevention of storing unnecessary data in the database if adding a bot to a conversation fails. (#2870)

## Internal changes

* bump nginx-module-vts from v0.1.15 to v0.2.1 (#2827)
* Build nginz and nginz_disco docker images using nix (#2796)

# [2022-11-03] (Chart Release 4.26.0)

## Release notes


* If you have not upgraded to [release 2021-03-21 (Chart Release 2.103.0)](https://github.com/wireapp/wire-server/releases/tag/v2021-03-21) yet, please do that now!

  NB: we only support releases 6 months back, so this should not be an issue.  But in this particular case we are positive that things will break if you don't do an intermediate upgrade. (#2768)

* Build docker images using nix derivations instead of Dockerfiles (#2331, #2771, #2772, #2775, #2776)

* Upgrade team-settings version to 4.13.0-v0.31.5-0-4754212 (#2180)

* Upgrade webapp version to 2022-11-02-production.0-v0.31.9-0-337e400 (#2302)

* The experimental wire-server-metrics helm chart has been removed.

  These were mostly a wrapper around prometheus operator. It makes more sense to
  refer to the upstream docs of Prometheus Operator or Grafana Agent Operator for
  installation instead. (#2740)


## API changes


* Do not expose swagger-ui on prod systems (to minimize attack surface) (#2800)

* Change mime type of body of /v3/mls/commit-bundles endpoint (#2773)

* Stop rate-limiting asset-signed-url requests on /assets/.* (#2786)

* The `/access` endpoint now takes an optional `client_id` query parameter. The first time it is provided, a new user token will be generated containing the given client ID. Successive invocations of `/access` will ignore the `client_id` parameter. Some endpoints can now potentially require a client ID as part of the access token. When trying to invoke them with an access token that does not contain a client ID, an authentication error will occur. (#2764)


## Features


* Introduce support for external commits in MLS (#2765)

* The `GET /teams/{tid}/members` endpoint now supports pagination (#2802)


## Bug fixes and other updates


* Clients without any prekeys are not deleted completely (#2758)


## Documentation


* tentatively allow `GET /api/event-notification-schemas` for json schemas of server-initiated events (missing pieces tracked in https://wearezeta.atlassian.net/browse/FS-1008) (#2739)

* Fix copyright date on docs.wire.com (#2792)

* Improve and cross-link documentation on SNS / push notifications. (#2781)

* Add extension sphinx-reredirects and configuration to generate simple JavaScript based redirects to new locations of previously inconsistently named files/URLs. (#2811)


## Internal changes


* Convert brig's auth endpoints to servant (#2750)

* Remove deprecated table for storing scim external_ids.

  Data has been migrated away in [release 2021-03-21 (Chart Release 2.103.0)](https://github.com/wireapp/wire-server/releases/tag/v2021-03-21) (see `/services/spar/migrate-data/src/Spar/DataMigration/V1_ExternalIds.hs`); last time it has been touched in production is before upgrade to [release 2021-03-23 (Chart Release 2.104.0)](https://github.com/wireapp/wire-server/releases/tag/v2021-03-23). (#2768)

* Refactor some internal Scim user tests (#2762)

* Reduce the payload size of internal `client.delete` event (#2807, #2816)

* Bump servant-swagger-ui package. (#2747)

* Increase charts/galley memory limit to 500M. (#2798)

* Add RPC, ServiceRPC and GalleyProvider effects to brig (#2653)

* Use locally build schema binaries for db migrations and execute them right before running integration tests. (#2791)

* Rename the make targets from `db-migrate-package` and `db-reset-package` to `db-migrate` and `db-reset` and allow migrating and resetting all keyspaces. (#2791)

* Add a Make target for ghci (#2749)

* Upgrade nginz/nginx to 1.22.1 (#2777)

* The dev environment provided by nix now contains all the haskell packages
  compiled by nix. This could casue linker errors while compiling haskell code in
  this repo. One way to get resolve them is to delete the 'dist-newstyle'
  directory. (#2331)

* Implemented a new intersperse combinator for Polysemy (#2767)

* Add a Concurrency effect for Polysemy (#2748)

* Don't fail client deletion when mls remove key is undefined (#2738)

* Migrate stern to swagger2-ui (remaining backwards compatible with circulating backoffice images) (see also #2742 from last release) (#2744)

* Gundeck push token API and notification API is migrated to Servant (#2769)

* Delete `deploy/services-demo` directory (#2789)

* Upgrade Servant to 0.19 (#2809)


# [2022-10-04] (Chart Release 4.25.0)

## Release notes


* Upgrade webapp version to 2022-10-04-production.0-v0.31.2-0-a438b30 (#2302)


## API changes


* Remove /legalhold/conversation alias from v2 (#2734)

* Make v2 a supported version and start v3 (#2734)


## Features


* Allow deletion of MLS team conversations (#2733)


## Bug fixes and other updates


* Revert synchronous semantics of client deletion endpoint (#2737)


## Documentation


* JCT-146 - update outdated info
  SER-211 - update new info regarding nodetool use (#2736)


## Internal changes


* Skeleton implementation of new endpoint for JWT DPoP access token generation (#2652, #2686)

* Add swagger2-ui to stern (#2742 ...)


# [2022-09-27] (Chart Release 4.24.0)

## Release notes


* For users of the (currently alpha) coturn Helm chart, **manual action is
  required** when upgrading to this version. The labels applied to the Kubernetes
  manifests in this chart have changed, in order to match the conventions used
  in the wire-server charts. However, this may mean that upgrading with Helm can
  fail, due to changes to the `StatefulSet` included in this chart -- in this
  case, the `StatefulSet` must be deleted before the chart is upgraded. (#2677)

* wire-server helm charts: Adjust default CPU/Memory resources: Remove CPU limits to avoid CPU throttling; adjust request CPU and memory based on observed values. Overall this decreases the amount of CPU/memory that the wire-server chart needs to install/schedule pods. (#2675)

* Upgrade team-settings version to 4.12.1-v0.31.5-0-0167ea4 (#2180)

* Upgrade webapp version to 2022-09-20-production.0-v0.31.2-0-7f74074 (#2302)


## API changes


* Add new endpoint `/mls/commit-bundles` for submitting MLS `CommitBundle`s. A `CommitBundle` is a triple consisting of a commit message, an optional welcome message and a public group state. (#2688)

* MLS: Store and expose group info via `GET /conversations/:domain/:id/groupinfo` (#2721)

* Add /mls/public-keys to nginz chart (#2676)

* Users being kicked out results in member-leave events originating from the user who caused the change in the conversation (#2724)

* Leaving an MLS conversation is now possible using the regular endpoint `DELETE /conversations/{cnv_domain}/{cnv}/members/{usr_domain}/{usr}`. When a user leaves, the backend sends external remove proposals for all their clients in the corresponding MLS group. (#2667)

* Validate remotely claimed key packages (#2692)


## Features


* The coturn chart now has support for exposing its metric endpoint with a
  ServiceMonitor, which can be ingested by third-party metrics collection tools. (#2677)

* Deleting clients creates MLS remove proposals (#2674)

* External remove proposals are now sent to a group when a user is deleted (#2650)

* Allow non-admins to commit add proposals in MLS conversations (#2691)

* Optionally add invitation urls to the body of `/teams/{tid}/invitations`. This allows further processing; e.g. to send those links with custom emails or distribute them as QR codes. See [docs](https://docs.wire.com/developer/reference/config-options.html#expose-invitation-urls-to-team-admin) for details and privacy implications. (#2684)


## Bug fixes and other updates


* SCIM user deletion suffered from a couple of race conditions. The user in now first deleted in spar, because this process depends on data from brig. Then, the user is deleted in brig. If any error occurs, the SCIM deletion request can be made again. This change depends on brig being completely deployed before using the SCIM deletion endpoint in brig. In the unlikely event of using SCIM deletion during the deployment, these requests can be retried (in case of error). (#2637)

* The 2nd factor password challenge team feature is disabled for SSO users (#2693)

* Less surprising handling of SIGINT, SIGTERM for proxy, stern. Increase grace period for shutdown from 5s to 30s for all services.  (#2715)


## Documentation


* Drop Client model (unused) from old swagger.
  Add a description and example data for mls_public_keys field in new swagger. (#2657)

* Document user deactivation (aka suspension) with SCIM. (#2720)

* Monitoring page showed wrong wrong configuration charts. Updated prometheus-operator to kube-prometheus-stack chart in the documentation.  (#2708)


## Internal changes


* Make client deletion asynchronous (#2669)

* Allow external add proposals without previously uploading key packages. (#2661)

* Allow legalhold tokens access to `/converations/<uuid>` endpoint (#2682, #2726)

* Move Brig.Sem.* modules to Brig.Effects (consistency) (#2672)

* The labels applied to resources in the coturn chart have been changed to
  reflect the conventions in the wire-server charts. (#2677)

* Drop the `managed` column from `team_conv` table in Galley (#2127)

* Fix link in PR template (#2673)

* In Gundeck's 'notifications' cassandra table, switch to [TWCS](https://cassandra.apache.org/doc/latest/cassandra/operating/compaction/twcs.html) compaction strategy, which should be more efficient for this workload, and possibly bring performance benefits to latencies.
  It may be beneficial to run a manual compaction before rolling out this
  change (but things should also work without this manual operation).
  In case you have time, run the following from a cassandra machine before deploying this update: `nodetool compact gundeck notifications`. (#2615)

* Add regular expression support to libzauth ACL language (#2714)

* Make test API calls point to the most recent version by default (#2695)

* Clients and key package refs in an MLS conversation are now stored in their own table. (#2667)

* Refactor MLS test framework (#2678)

* Update mls-test-cli to version 0.5 (#2685)

* Added rusty-jwt-tools to docker images (#2686)

* The account API is now migrated to servant. (#2699, #2700, #2701, #2702, #2703, #2704, #2705, #2707)

* Update nginz and cannon ACLs to match api-versioned paths (#2725)

* For wire-server cloud, on kubernetes 1.21+, favour topology-aware routing, which reduces unnecessary inter-availability-zone traffic, reducing latency and cloud provider cross-AZ traffic costs. (#2723)


# [2022-09-01] (Chart Release 4.23.0)

## Release notes


* The internal endpoint `GET i/mls/clients` has been changed, and it now returns a list of `ClientInfo` instead of a list of `ClientId`. (#2631)


## API changes


* Fix key package error description (#2651)

* Expose MLS public keys in a new endpoint `GET /mls/public-keys`. (#2602)


## Features


* The coturn chart now supports exposing the control port over TLS. (#2620)

* Forward all MLS default proposal types (#2628)

* New endpoints `HEAD` and `GET /nonce/clients` to request new nonces for client certificate requests (coming up soon). (#2641, #2655)

## Bug fixes and other updates


* Fix cql-io bug where restarting whole cassandra cluster could cause downtime. Upstream changes in https://gitlab.com/twittner/cql-io/-/merge_requests/20 (#2640)

* Improve client check when adding clients to MLS conversations (#2631)


## Documentation


* Move developer docs onto docs.wire.com (instead of exposing them on github only) (#2622, #2649)

* Add build instructions for developers (#2621)

* Make target audience explicit on docs.wire.com (#2662)


## Internal changes


* Support for external Add proposals (#2567)

* Add additional checks on incoming MLS messages:
  * if the sender matches the authenticated user
  * if the sender of message to a remote conversation is a member
  * if the group ID of a remote conversation matches the local mapping (#2618)

* Apply changes introduced by cabal-fmt. (#2624)

* Remove some redudant constraints in brig (#2638)

* Brig Polysemy: Port UserPendingActivationStore to polysemy (#2636)


* Add make target `delete-cache-on-linker-errors` to delete all Haskell compilation related caches. This is useful in cases where the development environment gets into an inconsistent state. (#2623)


* Move Paging effect from galley into polysemy-wire-zoo (#2648)

* Fix broken hls-hlint-plugin in nix env (#2629)

* Adjust developer PR template and document config and API procedures in-tree. (#2617)

* Add mls-test-cli to builder image (#2626)

* Add mls-test-cli to deps image (#2630)

* mls-test-cli: Use Cargo.lock file when building (#2634)

* Move common Arbitrary instances to types-common package for compilation speed (#2658)

* `LoginId` migrated to schema-profunctor (#2633, #2645)

* Improve cleaning rules in Makefile. (#2639)

* Fix typos, dangling reference in source code haddocs, etc. (#2586)

* Update the Elastic Search version used for running integration tests to the one that is delivered by wire-server-deploy. (#2656)


## Federation changes


* Add mlsPrivateKeyPaths setting to galley (#2602)


# [2022-08-16] (Chart Release 4.22.0)

## API changes


* Drop the deprecated member removal endpoint (#2593)


## Features


* charts/cannon: Ensure HSTS headers are set for all endpoints (#2574)

* Expired MLS key packages are deleted from the database (#2582)

* Add support for MLS Remove proposals (#2561)

* Human readable names for SAML IdPs (#2565)

* The `preferredLanguage` field from SCIM now maps to the user locale in BRIG and will be set and updated on post SCIM user and on update SCIM user using SAML. (#2605)

* For TLS1.2, by default, remove ECDHE-ECDSA-AES128-GCM-SHA256 and ECDHE-RSA-AES128-GCM-SHA256 ciphers for ingress traffic. (#2528)


## Bug fixes and other updates


* Allow deleting existing splash screens in `PUT /teams/:tid (see also PR#2474 in Release 4.18.0) (#2588)

* Backoffice: Fix an issue where in some deployments ibis/galeb (Wire Cloud internal services) are unreachable from backoffice if deployed in a different namespace. (#2610)

* Fix an issue for larger client requests on e.g. /list-users and /list-conversations, which were giving 413 errors for some users. Allow client requests of 256k by default (was 64k). (#2579)


## Internal changes


* Add shellcheck, libstdc++ to nix env; handle emacs auto-save files better (#2609)

* Allow features to be set with HTTP method PATCH. This reflects a prior behavior
  that is used by Ibis. Additionally, it's more consistent when all setters can be
  called with PUT and PATCH. As this will fix calls by Ibis, the deployment order
  doesn't matter. (#2575)

* Brig Polysemization: introduce BlacklistStore and BlacklistPhonePrefixStore effects (#2590)

* Add cabal-fmt development tool (#2601)

* Reformat all cabal files with cabal-fmt (#2603)

* Delete tools: bonanza and makedeb (#2600)

* No more package.yaml / hpack, and stick with cabal files as the single (and only) source of truth (#2596)

* Port Brig SearchAPI and UserRichInfo endpoints to Servant (#2580)

* Added TTL data to stern feature flag GET endpoint. (#2564)

* Prepare removing deprecated non-binding teams (no more used in integration tests) (#2514, #2607)

* Add internal endpoint in Brig to update clients' key package refs in DB upon committing.
  Brig should be deployed before Galley. (#2604)

* Improved the resilience of provisioning new users via SAML by combining two persistence calls into one, preventing a creation failure from locking a user handle with no corresponding user. (#2526)


## Federation changes


* Fix TBS field in MLS Message type (#2599)


# [2022-07-19] (Chart Release 4.21.0)

## Release notes


* Users of the (currently alpha) coturn Helm chart must **manually update
  their configuration** due to changes in how the chart handles authentication
  secrets. Please see below for further details. (#2553)


## API changes


* The response to POST /mls/messages adds a timestamp (#2560)


## Features


* charts/wire-server: default log format everywhere to StructuredJSON format (introduced in #1951 and #1959) (#2559)

* The coturn chart now supports multiple authentication secrets, which permits
  multiple backend instances to use the same TURN servers without needing to
  share authentication secrets between the backend instances.

  Correspondingly, the `.Values.secrets.zrestSecret` configuration option, which
  took a single authentication secret as its argument, has been replaced with the
  option `.Values.secrets.zrestSecrets` (note spelling!), which instead takes a
  *list* of authentication secrets as its argument. (#2553)

* Add support for bare MLS proposals (#2436)


## Bug fixes and other updates


* Fix a bug in charts/cannon. It's now possible to use a custom TLS certificate when enabling cannon's nginz sidecar container. (Previously only letsencrypt certificates worked, and were tested) (#2558)

* Minor fixes in helmcharts:
  - charts/nginz: Rate limit SSO endpoints less
  - charts/nginz: Ensure rate limiting isn't commented out
  - charts/galley: Honour .setttings.httpPoolSize
  - charts/galley: Fix typo in settings.featureFlags.validateSAMLEmails
  - charts/gundeck: Remove aws.connectionLimit
  - charts/brig: Fix default brandLabelUrl and remove brandLabel (#2563)


## Internal changes


* Port brig UserHandle API to servant (#2556)

* Bump timeout for integration tests to 15 minutes (from 10 minutes), as 10 minutes is no longer enough. (#2570)

* Internal endpoints to `PATCH` feature status (#2555)

*  Change the proposal hold time to 28 days (#2568)


# [2022-07-12] (Chart Release 4.19.0)

## Release notes


* Deploy spar before galley (#2543)

* Upgrade team-settings version to 4.11.0-v0.31.1-0-9e64150 (#2180)


## API changes


* Restore PUT /v2/connections endpoint (#2539)


## Features


* 2nd factor authentication code generation is rate limited now (#2522)

* The team member CSV export now fills `created_on` for SCIM users (#2543)


## Internal changes


* Add Helm chart for inbucket. Inbucket is a SMTP server that does not relay, but instead display received mail in a webapp and make them accessible via an API. (#2544)

* Bump saml2-web-sso (#2545, #2546)

* use checkedConnectCluster to avoid dropping requests to Redis when Gundeck reconnects to the Redis cluster (#2542)

* Do not log polysemy errors in Galley (#2531)

* Remove old crypto-cli tool from the ubuntu image (#2538)


## Federation changes


* Added new-remote-conversation RPC, used to notify a backend of a remote conversation the first time any user from that backend is added to it. (#2378)

* Added federation endpoint `send-mls-message` used to send messages to remote converesations (#2378)


# [2022-07-05] (Chart Release 4.18.0)

## Release notes


* For users of the (currently alpha) coturn Helm chart:
  **manual intervention may be required** when upgrading to
  this version of the chart from a prior version, due to [a bug in
  Kubernetes](https://github.com/kubernetes/kubernetes/issues/39188) which
  may interfere with applying changes to pod and service port configuration
  correctly.

  If, after updating this chart, the coturn pods do not have both a `coturn-udp`
  port and a `coturn-tcp` port, then the coturn `StatefulSet` must be manually
  deleted from the cluster, and then recreated by re-running Helm. Similarly, if
  the coturn `Service` does not have both a `coturn-udp` port and a `coturn-tcp`
  port, this `Service` must also be deleted and recreated. (#2500)

* The `nginz{-tcp,-http}` services have been unified into a `nginz` service, and
  moved into the nginz chart.

  The nginz-ingress-services chart simply targets the `nginz` service, so there's
  no need to set matching `service.nginz.external{Http,Tcp}Port` inside the
  `nginx-ingress-services` chart anymore.

  The `config.http.httpPort` and `config.ws.wsPort` values in the `nginz` chart
  still configure the ports the `nginz` service is listening on.

  Metrics were moved from `config.http.httpPort` to a new `http-metrics` port.

  The `nginz` chart also gained support for `metrics.serviceMonitor.enabled`,
  creating a `ServiceMonitor` resource to scrape metrics, like for other wire
  services.

  (#2476)

* Upgrade webapp version to 2022-06-30-production.0-v0.30.5-0-3e2aaf6 (#2302)

* In the helm charts, the `wireService` label has been removed.

  In some cases, we were already setting the `app` label too.

  Now we consistently use the `app` label to label different wire services.

  The `wireService` label was also used in the `spec.selector.matchLabels` field
  on existing `Deployment` / `StatefulSet` resources.
  As these fields being immutable, changing them isn't possible without recreation.

  If you encounter an issue like

  > field is immutable && cannot patch "*" with kind *

  you need to manually delete these StatefulSet and Deployment resources, and apply helm again, which will recreate them.

  This means downtime, so plan a maintenance window for it.

  The `wire-server-metrics` chart was previously running some custom
  configuration to automatically add all payloads with a `wireService` label into
  metrics scraping.

  With the removal of the `wireService` label, this custom configuration has been
  removed.

  Instead, all services that expose metrics will now create `ServiceMonitor`
  resources, if their helm chart is applied with `metrics.serviceMonitor.enabled`
  set to true.

  This prevents scraping agents from querying services that don't expose metrics
  at /i/metrics unnecessarily.

  Additionally, makes it easier to run other metric scraping operators, like
  `grafana-agent-operator`, without the need to also create some custom
  `wireService` label config there.

  Generally, if you have any monitoring solution installed in your cluster that
  uses the Prometheus CRDs, set `metrics.serviceMonitor.enable` for the following charts:

   - brig
   - cannon
   - cargohold
   - galley
   - gundeck
   - proxy
   - spar (#2413)


## API changes


* The request body of `POST /conversations` endpoint can now contain an optional `creator_client` field. The `creator_client` field is only relevant for MLS conversations, in which case it must be set to the ID of the client making the request. (#2486)

* Retire deprecated feature config API endpoints for API version V2 (#2492)


## Features


* Prevent race conditions in concurrent MLS commit requests. (#2525)

* charts/wire-server: Optionally include backoffice (#2490)

* The coturn chart has new functionality to enable graceful pod termination, by
  waiting for all active allocations on a coturn instance to drain first. When
  combined with a suitable external service discovery mechanism which can steer
  client traffic away from terminating coturn pods, this can be used to implement
  graceful rolling restarts of clusters of coturn instances. (#2456)

* `./deploy/services-demo/create_team_members.sh` creates users with given roles now (#2137)

* MLS implementation progress:
   - Remote users can be added to MLS conversations
   - MLS messages (both handshake and application) are now propagates to remote
     conversation participants. (#2415)

* charts/nginz: Serve swagger-ui for viewing swagger-1.2 docs (#2466)

* `GET teams/:tid` response now contains an optional field `splash_screen` which contains the asset key of the team's splash screen. `PUT teams/:tid` now supports updating the splash screen asset key. (#2474)

* Missing feature config mapping added (#2494)

* Add MLS team feature configuration (#2499)

* Team feature API now includes endpoints to get and set the `searchVisibilityInbound` feature (#2503)


## Bug fixes and other updates


* charts/backoffice: Fix version of frontend and auto-bump version of stern on every release (#2490)

* The service definitions in the coturn Helm chart were missing the control plane
  UDP port used by coturn. (#2500)

* In nginx-ingress-services chart, when enabling useCertManager, now correctly creates the required issuer by default. (#2532)

* Fix handling of creator client in MLS conversations (#2486)

* Fix all clients having the same MLS public key (#2501)

* A user now cannot delete an identity provider that they are authenticated with any more (#2519)


## Internal changes


* brig-types: remove all re-exports (#2505)

* Fixed flakiness of email update test, related to the test user account being suspended, causing subsequent runs of the test to fail. (#2497)

* galley-types: remove all re-exports (#2504)

* Enforce some IdP invariants (#2533)

* Switch to new MLS test CLI (https://github.com/wireapp/mls-test-cli) (#2508)

* Forward /i/users/:uid/features/:feature to brig (#2468)

* charts/nginz: Forward `/i/legalhold/whitelisted-teams` to galley instead of brig (#2460)

* make the ldap-scim-bridge chart deployable once per team, and improve docs. (#1843)

* Refactored and simplified the feature config API (#2435)

* Removed deprecated internal feature config API endpoints (#2496)

* Deactivated gundeck's integration tests for local steps (`make ci`). (#2510)

* retry gundeck's Redis connection in case of network errors such as IP changes or network outages (#2512)

* Add AWS security token metrics to all services (#2473)


# [2022-06-14] (Chart Release 4.14.0)

## Release notes


* Upgrade team-settings version to 4.10.0-v0.29.7-0-3be8ca3 (#2180)

* Upgrade webapp version to 2022-06-13-production.0-v0.29.7-0-2819b90 (#2302)


## Documentation


* Docs for guest links server and team feature settings added (#2480)

## Internal changes


* All feature configs like guest links e.g. can now be overridden in the helm configuration, so that they can be disabled/enabled and configured server wide (#2479)



# [2022-06-08] (Chart Release 4.13.0)

## Release notes


* The `.cannon.drainTimeout` setting on the wire-server helm chart has been
  removed and replaced with `.cannon.config.drainOpts`. (#2416)

* Note for wire.com operators: deploy nginz (#2439)


## API changes


* The back-office (aka stern) team feature API now accenpts an optional TTL parameter (in days), so features can be activated for a limited period. (#2417)

* Disable rate limiting for /api-version (#2439)


## Features


* Drain websockets in a controlled fashion when cannon receives a SIGTERM or
  SIGINT. Instead of waiting for connections to close on their own, the websockets
  are now severed at a controlled pace. This allows for quicker rollouts of new
  versions. (#2416)

* Optionally allow to run cannon with its own nginz inside the same pod; and connect to a load balancer directly.
  This allows the cannon-slow-drain behaviour implemented in #2416 to take effect by not having other intermediate network hops which could break websocket connections all at once.
  Some (internal) context: https://wearezeta.atlassian.net/wiki/spaces/PS/pages/585564424/How+to+gracefully+drain+cannon+but+not+so+slowly
  For details on how to configure this, see docs/src/how-to/install/configuration-options.rst (#2421)

* Support running brig with GeoIP database when using helm charts (#2406)

* charts/nginz: Add upstream configuration for galeb (#2444)

* charts/nginz: Allow upstreams to be in other namespaces (#2444)

* CSV export in team management now includes the number of devices per user (#2407)


## Bug fixes and other updates


* charts/nginz: Resolve collision between brig and galeb endpoints. Ensure
  /self/consent and /signatures endpoints are configured in all environments (#2457)

* When an IdP issuer (aka entity ID) is updated, the old issuer was still marked as "in use". (#2400)

* On actions that require re-authentication a password is not required if the user has SAML credentials (#2430, #2434, #2437)

* Use SCIM's preferred language as a fallback when privisioning users without a locale. (#2445)


## Documentation


* Feature configs should have different swagger schema names (#2425)


## Internal changes


* `AllFeatureConfigs` is now typed (#2403)

* Type class for default team feature status (#2404)

* charts/{redis-ephemeral,legalhold}: Use old index for bitnami repo as the new index doesn't have old versions of postgresql and redis helm charts (#2448)

* Bump haskell/zlib version to 0.6.3.0 (#2431)

* New internal brig endpoints for MLS KeyPackage -> Conversation association query/update (#2375)

* galley: refactor withSettingsOverrides (#2381)

* charts/{nginz,cannon}: Increase map_hash_bucket_size for nginx to 128 (#2443)

* charts/{cannon,nginz}: values listed in
  `nginx_conf.randomport_allowlisted_origins` must be full hostnames. Hostnames
  listed here will be allowlisted with and without TLS. (#2438)

* Remove binding of users to saml idps using saml (this has never been picked up by clients; use scim instead) (#2441)

* Remove golden test case generator

   (#2442)

* Convert Team CSV endpoint to Servant (#2419)


## Federation changes


* Send only the raw welcome message in the Galley "mls-welcome" federation endpoint (#2412)


# [2022-05-18] (Chart Release 4.12.0)

## Release notes


* If using [cert-manager](https://github.com/cert-manager/cert-manager), you need to have least version 1.0.0 (1.8.0 works at the time of writing) installed. Older cert-manager 0.15.X will no longer work. (#2401)

* Upgrade team-settings version to 4.9.0-v0.29.7-0-142a76f (#2180)


## API changes


* Start version 2 of the public API. Main changes:

   - Asset endpoints have lost their `v3` and `v4` suffixes. So for example
     `/assets/v3` has been replaced by `/assets`.
   - `GET /conversations/:conv/assets/:id` and `GET
     /conversations/:conv/otr/assets/:id` have been removed.
   - `GET /assets/:key/v3` has been removed. Use the qualified endpoint `GET
     /assets/:domain/:key` instead.
   - `DELETE /assets/:key/v3` has been removed. Use the qualified endpoint
     `DELETE /assets/:domain/:key` instead.
   - `GET /connections` has been removed. Use `POST /list-connections` instead.
   - `POST /connections` has been removed. Use `POST /connections/:domain/:user` instead.
   - `PUT /connections/:domain/:user` has been removed: use `POST` instead.
   - `GET /conversations` has been removed. Use `POST /conversations/list-ids`
     followed by `POST /conversations/list` instead.
   - `POST /conversations/list/v2` has been replaced by `POST
     /conversations/list`.
   - `POST /conversations/:domain/:conv/members/v2` has lost its `v2` suffix, so
     it is now `POST /conversations/:domain/:conv/members`.
   - `GET /users`, `GET /users/by-handle` and `GET /users/handles` have been
     removed. Use `POST /search/contacts` instead.
   - `GET /users/:id` has been removed. Use the qualified endpoint `GET
     /users/:domain/:id` instead.
   - `GET /users/:id/clients` has been removed. Use the qualified endpoint `GET
     /users/:domain/:id/clients` instead.
   - `GET /users/:id/clients/:client` has been removed. Use the qualified
     endpoint `GET /users/:domain/:id/clients/:client` instead.

  Swagger documentation for the previous version of the API can be accessed at
  `/v1/api/swagger-ui`. (#2297)

* A new field `development` has been added to the object returned by `GET
  /api-version`. Versions listed there are considered in flux, meaning that the
  corresponding API contracts can change arbitrarily over time. Clients are free
  to use development versions, as long as they are also listed in `supported`,
  and failures due to incompatibilities are acceptable (e.g. in testing
  environments). Backends are the authoritative source on whether a development
  version can be used at all. If a development version should not be used, the
  backend will not list it among the supported versions at all. (#2297)


## Features


* charts: Various new values can now be configured and some got changed

  Allow new configurations in the brig chart:
  * `config.emailSMS.user.invitationUrl`
  * `config.emailSMS.team.tInvitationUrl`
  * `config.emailSMS.team.tActivationUrl`
  * `config.emailSMS.team.tCreatorWelcomeUrl`
  * `config.emailSMS.team.tMemberWelcomeUrl`
  * `config.setProviderSearchFilter`
  * `config.setWhitelist`
  * `config.setFeatureFlags`
  * `config.setCustomerExtensions`

  If any values in config.emailSMS.team are specified, all must be specified.

  Allow new configurations in the gundeck chart:
  * `config.perNativePushConcurrency`
  * `config.maxConcurrentNativePushes.soft`
  * `config.maxConcurrentNativePushes.hard`

  Other changes:
  * Default `maxTeamSize` changed to 10000 from 500. (#2347)

* charts/nginx-ingress-services: Allow more fine-grained control over what services are installed. Upgrade Certificate/Issuer resources to 'cert-manager.io/v1' (#2401)

* MLS implementation progress:

   - remote key package claim is now supported (#2353)

* charts/{brig,cargohold,galley,gundeck}: Allow not configuring AWS credentials and allow using a special service account.
  This way, when operating wire in AWS cloud either instance profiles or IAM role attached to a service account can be used to communicate with AWS. (#2347)

* Implement TURN service discovery using SRV records (#2389)


## Bug fixes and other updates


* When `config.enablePayment` and `FEATURE_ENABLE_PAYMENT` (`envVars`) were set,
  the team-settings feature flag `FEATURE_ENABLE_PAYMENT` was rendered two times.
  The new behavior is to give the `envVars` entry priority. I.e. when it's set,
  it's used instead of the `config.enablePayment` value. (#2332)

* Modify the nginz access control configuration to prevent clients connecting
  to listeners with PROXY protocol enabled (such as the websocket listener) from
  accessing a private metrics endpoint. (#2307)

* Verification email is sent when external id is updated via SCIM (#2374)


## Documentation


* Move old /docs to /docs/legacy (leaving references). (#2328)

* Fixup for #2321 (#2323)

* Add pagination docs to `POST /list-connections` (#2369)

* Documentation for the 2nd factor password challenge feature (#2329)

* Documentation on how to enforce desktop application only for web app (#2334)

* Documentation on how to enforce constant bit rate for all calls (#2336)

* Documentation on how to disable media plugins for the web app (#2337)

* Documentation on how to extra entropy in the web app (#2338)

* Documentation on how to set the instance connection parameters and proxy settings (#2340)

* Merged SAML/SCIM docs with its main documentation (#2356)


## Internal changes


* View and change team feature permissions apply to all features now (#2402)

* Add sed to direnv (#2319)

* Add python3 to nix development environment. It's needed by hack/bin/serve-charts.sh . (#2333)

* Add a target to the Makefile to run ShellCheck. I.e. to run a linter on shell scripts. This will be used in the CI. For now, all scripts with linter issues are excluded from this check. (#2361)

* Drop snappy support from bonanza (#2350)

* Use cabal in buildah-based builds (#2341)

* Fix flakyness of path traversal test (#2387)

* Github Actions: disable mac builds (#2355)

* Apply `versionMiddleware` last. This makes sure that every other middleware sees
  the rewritten (unversioned) path. In particular, the prometheus middleware will
  now only see paths it knows about, which prevents it from reporting "N/A" as the
  path. (#2316)

* Upgrade version of libzauth dependencies, notably sodiumoxide bindings to libsodium, and fix resulting errors and warnings. (#2327)

* libzauth: Update sha256 for source in nix expression (#2354)

* Log IO exceptions in Galley and Brig (#2385)

* Generalise and move the Logger effect (#2306)

* Fix a comment in a Makefile target (#2330)

* Fix flaky MLS conversation creation test (#2386)

* Fix flaky key package test (#2384)

* Fix locale variables in Nix and .envrc (#2393)

* Team Member API has been migrated to Servant (#2309)

* Integration test for edge case: change external id before account registration (#2396)

* Allow specifying 'redisAdditionalWrite' for a secondary redis to which gundeck will write in the context of a redis migration without downtime. (#2304)

* Start TURN discovery only when the app starts and not when the Env is created (#2376)

* Avoid using IN queries for fetching multiple conversations (#2397)

* Remove oromolu GH action (has been moved to concourse https://github.com/zinfra/cailleach/pull/1033) (#2320)

* Remove unused data type AllowedUserSearch (#2373)

* docs: add latex to docs and publish pdf if exists (#2321)


## Federation changes


* We now fetch version information from other backends and negotiate a version to use. (#2297)

* Fix assertion in testWelcomeNoKey (#2372)

* Support remote welcome messages (#2368)

* Implement remote admin action: Update receipt mode (#2141)


# [2022-05-04] (Chart Release 4.11.0)

## Release notes


* Upgrade webapp version to 2022-05-04-production.0-v0.29.7-0-a6f2ded (#2302)


# [2022-04-25] (Chart Release 4.10.0)

## Release notes


* Note for wire.com operators: deploy nginz (#2270)

* Wire cloud operators: [Update brig's ES index mapping before deploying. After deploying, run a re-index](https://github.com/wireapp/wire-server/blob/master/docs/reference/elastic-search.md) (#2213, #2220)

* Upgrade webapp version to [2022-04-21-production.0](https://github.com/wireapp/wire-webapp/releases/tag/2022-04-21-production.0) (#2302)

* Upgrade team-settings version to [4.7.0-v0.29.7-0-74b81b8](https://github.com/wireapp/wire-team-settings/releases/tag/v4.7.0) (#2180)


## Features


* [helm-charts] Allow filtering cassandra nodes by datacenter (#2273)

* MLS implementation progress:
   - commit messages containing add proposals are now processed (#2247)
   - do initial validation and forwarding of all types of messages via POST /mls/messages (#2253)
   - fixed bug where users could not be added to MLS conversations if they had non-MLS clients (#2290)
   - MLS/Proteus mismatches (e.g. sending a proteus message to an MLS conversation) are now handled (#2278)
   - the `POST /mls/key-packages/claim` endpoint gained a `skip_own` query parameter, which can be used to avoid claiming a key package for the requesting client itself (#2287)

* The user profiles that are returned by a team admin search now contain the additional fields SAML NameID, IdP Issuer, and SCIM externalId (#2213), and  unvalidated email address (#2220)

* *  Avoid dropping messages when redis is down. (#2295)


## Bug fixes and other updates


* Add missing helm chart mapping for inbound search visibility (#2265)

* Fix bug: User search endpoint hides exact handle results in SearchVisibilityNoNameOutsideTeam setting (#2280)

* backoffice app (aka stern):
    - Suspending a non-existing user now returns 404 and does not create an empty entry in the DB (#2267)
    - Support for deleting teams with more than one member (#2275)
    - Fix update of user email (#2281)


## Documentation


* Import wire-docs to docs/ (see also #2258)


## Internal changes


* Migrate API routes from wai-route to servant for better Swagger (#2284, #2277, #2266, #2286, #2294, #2244

* Update nginx to latest stable: v1.20.2 (#2289)

* Allow additional origins at random ports in nginz Helm chart. This is useful for
  testing with an HTTP proxy. It should not be used in production. (#2283)

* makdeb and bonanza: remove stack-based Makefiles (#2311)

* Add `skip_reauth` param to internal API for creating clients. This is intended to be used in test. (#2260)

* Removes an unused function in Brig and relocates another one (#2305)

* Print more logs while migrating data in Elasticsearch (#2279)

* Replace the base monad in Brig with the Polysemy Sem monad (#2264, #2288)

* Move the Random effect from Spar to the polysemy-wire-zoo library (#2303)

* Move the Now effect from Spar to a library (#2292)

* Improve readability of user search test cases (#2276)

* Chart/gundeck's 'bulkpush' optimization is now activated by default (after using it in production for some time) (#2293)

* Add an alpha version of a Helm chart for coturn. (#2209)

* Document error handling and simplify error logging (#2274)

* Improve speed of reindexing by increasing the batch size of processing users. (#2200)

* Fix federator integration tests (#2298)

* Switch the Haskell driver used in Gundeck to connect to Redis from 'redis-io' to '[hedis](https://hackage.haskell.org/package/hedis)', which now supports cluster mode. (#2151)

* Various Galley MLS test improvements and cleanups (#2278)

* Flag for sending a validation email when updating a user's email address via backoffice/stern (#2301)

* Remove stack from all builder docker images (#2312)

* Make internal search-visibility endpoint available to staging environments (#2282)

* Remove TemplateHaskell as a global default extension (#2291)


# [2022-04-04] (Chart Release 4.9.0)

## Release notes


* Note for wire.com operators: deploy nginz (#2175)

* Deploy galley before brig (#2248)

* Wire cloud operators: [Update brig's ES index mapping before deploying. After deploying run a reindex](https://github.com/wireapp/wire-server/blob/master/docs/reference/elastic-search.md). (#2241)

* Upgrade webapp version to 2022-03-30-production.0-v0.29.2-0-d144552 (#2246)


## API changes


* New endpoint to get the status of the guest links feature for a conversation that potentially has been created by someone from another team. (#2231)


## Features


* Cross-team user search (#2208)

* restund chart: add dtls support (#2227)

* MLS implementation progress:

   - welcome messages are now being propagated (#2175)

* The bot API will be blocked if the 2nd factor authentication team feature is enabled. Please refer to [/docs/reference/config-options.md#2nd-factor-password-challenge](https://github.com/wireapp/wire-server/blob/develop/docs/reference/config-options.md#2nd-factor-password-challenge). (#2207)

* Translations for 2nd factor authentication email templates (#2235)

* Script for creating a team with owner via the public API (#2218)


## Bug fixes and other updates


* Conversation rename endpoints now return 204 instead of 404 when the conversation name is unchanged (#2239)

* Revert temporary sftd bump (#2230)


## Internal changes


* Remove the MonadMask instance for AppT in Brig (#2259)

* Remove the MonadUnliftIO instance for the app monad in Brig (#2233)

* Bump hsaml2 version (#2221)

* Fix: cabal-install-artefacts.sh fails if not run from root of wire-server (#2236)

* Fix: pushing to cachix not working (#2257)

* Cannon has been fully migrated to Servant (#2243)

* Refactor conversation record and conversation creation functions. This removes a lot of duplication and makes the types of protocol-specific data in a conversation tighter. (#2234)

   - Move conversation name size check to `NewConv`
   - Make the `NewConversation` record (used as input to the data
     function creating a conversation) contain a `ConversationMetadata`.
   - Implement all "special" conversation creation in terms of a general `createConversation`
   - Move protocol field from metadata to Conversation
   - Restructure MLS fields in Conversation record
   - Factor out metadata fields from Data.Conversation

* Fix Docs: real-world domain used in examples (#2238)

* The `CanThrow` combinator can now be used to set the corresponding error effects in polysemy handlers. (#2239)

* Most error effects in Galley are now defined at the granularity of single error values. For example, a handler throwing `ConvNotFound` will now directly declare `ConvNotFound` (as a promoted constructor) among its error effects, instead of the generic `ConversationError` that was used before. Correspondingly, all such fine-grained Galley errors have been moved to wire-api as constructors of a single enumerated type `GalleyError`, and similarly for Brig, Cannon and Cargohold. (#2239)

* Add a column for MLS clients to the Galley member table (#2245)

* Pin direnv version in nix-hls.sh script (#2232)

* nginx-ingress-services chart: allow for custom challenge solvers (#2222, #2229)

* Remove unused debian Makefile targets (#2237)

* Use local serial consistency for Cassandra lightweight transactions (#2251)


# [2022-03-30] (Chart Release 4.8.0)

## Release notes

* Upgrade webapp version to 2022-03-30-production.0-v0.29.2-0-d144552 (#2246)
# [2022-03-18] (Chart Release 4.7.0)

## Release notes

* Deploy Brig before Spar. (#2149)
* If you are in a federated network of backends (currently beta), you need to update all participating instances at the same time. (#2173)

## API changes

* The `client` JSON object now has an additional field `mls_public_keys`, containing an object mapping signature schemes to public keys, e.g.
  ```
  {
    ...
    "mls_public_keys": { "ed25519": "GY+t1EQu0Zsm0r/zrm6zz9UpjPcAPyT5i8L1iaY3ypM=" }
    ...
  }
  ```
  At the moment, `ed25519` is the only supported signature scheme, corresponding to MLS ciphersuite 1.

  When creating a new client with `POST /clients`, the field `mls_public_keys` can be set, and the corresponding public keys are bound to the device identity on the backend, and will be used to verify uploaded key packages with a matching signature scheme.

  When updating a client with `PUT /clients/:client`, the field `mls_public_keys` can also be set, with a similar effect. If a given signature scheme already has a public key set for that device, the request will fail. (#2147)

* Introduce an endpoint for creating an MLS conversation (#2150)

* The `/billing` and `/teams/.*/billing` endpoints are now available on a versioned path (e.g. `/v1/billing`) (#2167)


## Features


* MLS implementation progress:

   - key package refs are now mapped after being claimed (#2192)

* 2nd factor authentication via 6 digit code, sent by email:
   - for login, sent by email. The feature is disabled per default and can be enabled server or team wide. (#2142)
   - for "create SCIM token". The feature is disabled per default and can be enabled server or team wide. (#2149)
   - for "add new client" via 6 digit code, sent by email. This only happens inside the login flow (in particular, when logging in from a new device).  The code obtained for logging in is used a second time for adding the device. (#2186)
   - 2nd factor authentication for "delete team" via 6 digit code, sent by email. (#2193)
   - The `SndFactorPasswordChallenge` team feature is locked by default. (#2205)
   - Details: [/docs/reference/config-options.md#2nd-factor-password-challenge](https://github.com/wireapp/wire-server/blob/develop/docs/reference/config-options.md#2nd-factor-password-challenge)

## Bug fixes and other updates


* Fix data consistency issue in import of users from TM invitation to SCIM-managed (#2201)

* Use the same context string as openmls for key package ref calculation (#2216)

* Ensure that only conversation admins can create invite links.  (Until now we have relied on clients to enforce this.) (#2211)


## Internal changes


* account-pages Helm chart: Add a "digest" image option (#2194)

* Add more test mappings (#2185)

* Internal endpoint for re-authentication (`GET "/i/users/:uid/reauthenticate"`) in brig has changed in a backwards compatible way. Spar depends on this change for creating a SCIM token with 2nd password challenge. (#2149)

* Asset keys are now internally validated. (#2162)

* Spar debugging; better internal combinators (#2214)

* Remove the MonadClient instance of the Brig monad

  - Lots of functions were generalized to run in a monad constrained by
    MonadClient instead of running directly in Brig's `AppIO r` monad. (#2187)


## Federation changes


* Refactor conversation actions to an existential type consisting of a singleton tag (identifying the action) and a dedicated type for the action itself. Previously, actions were represented by a big sum type. The new approach enables us to describe the needed effects of an action much more precisely. The existential type is initialized by the Servant endpoints in a way to mimic the previous behavior. However, the messages between services changed. Thus, all federated backends need to run the same (new) version. The deployment order itself does not matter. (#2173)


# [2022-03-09] (Chart Release 4.6.0)

## Release notes


* Upgrade team-settings version to 4.6.2-v0.29.7-0-4f43ee4 (#2180)


# [2022-03-07] (Chart Release 4.5.0)

## Release notes


* For wire.com operators: make sure that nginz is deployed (#2166)


## API changes


* Add qualified broadcast endpoint (#2166)


## Bug fixes and other updates


* Always create spar credentials during SCIM provisioning when applicable (#2174)


## Internal changes


* Add tests for additional information returned by `GET /api-version` (#2159)

* Clean up `Base64ByteString` implementation (#2170)

* The `Event` record type does not contain a `type` field anymore (#2160)

* Add MLS message types and corresponding deserialisers (#2145)

* Servantify `POST /register` and `POST /i/users` endpoints (#2121)


# [2022-03-01] (Chart Release 4.4.0)

## Release notes


* Upgrade webapp version to 2022-02-22-production.0-v0.29.2-0-abb34f5 (#2148)


## API changes


* The `api-version` endpoint now returns additional information about the backend:

    - whether federation is supported (field `federation`);
    - the federation domain (field `domain`).

  Note that the federation domain is always set, even if federation is disabled. (#2146)

* Add MLS key package API (#2102)


## Internal changes


* Bump aeson to v2.0.3.0 and update amazonka fork from upstream repository.  (#2153, #2157, #2163)

* Add schema-profunctor instances for `QueuedNotification` and `QueuedNotificationList` (#2161)

* Dockerfile.builder: Add cabal update (#2168)


## Federation changes


* Make restrictions on federated user search configurable by domain: `NoSearch`, `ExactHandleSearch` and `FullSearch`.
  Details about the configuration are described in [config-options.md](docs/reference/config-options.md).
  There are sane defaults (*deny to find any users as long as there is no other configuration for the domain*), so no measures have to be taken by on-premise customers (unless the default is not the desired behavior). (#2087)


# [2022-02-21] (Chart Release 4.2.0)

## Release notes

* Upgrade team-settings version to 4.6.1-v0.29.3-0-28cbbd7 (#2106)
* Upgrade webapp version to 2022-02-08-production.0-v0.29.2-0-4d437bb (#2107)
* Change the default set of TLS ciphers (both for the client and the federation APIs) to be compliant to the recommendations of [TR-02102-2](https://www.bsi.bund.de/SharedDocs/Downloads/EN/BSI/Publications/TechGuidelines/TG02102/BSI-TR-02102-2.html). (#2112)
* For wire.com operators: make sure that nginz is deployed. (#2116, #2124)
* Optional team feature config `validateSAMLEmails` added to galley.yaml.
  The feature was disabled by default before this release and is now enabled by default. The server wide default can be changed in galley.yaml. Please refer to [/docs/reference/config-options.md#validate-saml-emails](https://github.com/wireapp/wire-server/blob/develop/docs/reference/config-options.md#validate-saml-emails) (#2117)

## API changes

* Added minimal API version support: a list of supported API versions can be found at the endpoint `GET /api-version`. Versions can be selected by adding a prefix of the form `/vN` to every route, where `N` is the desired version number (so for example `/v1/conversations` to access version 1 of the `/conversations` endpoint). (#2116)
* Delete `GET /self/name` endpoint (#2101)
* New endpoint (`POST /verification-code/send`) for generating and sending a verification code for 2nd factor authentication actions. (#2124)

## Features

* Add freetext search results to "search-users" federation endpoint (#2085)

## Bug fixes and other updates

* Ensure empty responses show up without a schema in swagger. They were shown as empty arrays before. (#2104)
* Require the guest links feature is enabled when someone joins by code. (#2084)
* Escape disallowed characters at the beginning of CSV cells to prevent CSV injection vulnerability. (#2096)
* The field `icon` in the body of the `PUT /team/:tid` endpoint is now typed to prevent potential injection attacks. (#2103)

## Internal changes

* Enforce conversation access roles more tightly on the backend (was previously only enforce on client): if a guests or non-team-members are not allowed, block guest link creation (new behavior) as well as ephemeral users joining (old behavior). (#2076)
* Remove uses of servant-generics from brig (#2100, #2086)
* Migrate more API end-points to servant. (#2016, #2081, #2091)
* Introduce the row type variable in Brig monads (#2140)
* Build ubuntu20 docker images with cabal instead of stack (#2119, #2060)
* Drop managed conversations (#2125)
* To investigate issues related to push notifications, adjust Gundeck `Debug` leveled logs to not print the message itself. So, that it can safely be turned on in production environments. Add a log entry when a bulk notification is pushed to Cannon. (#2053)
* Add integration tests for scim/saml user creation (#2123)
* Wrap stack with NIX_BUILD_SHELL set to LD_LIBRARY_PATH compatible shell (#2105)
* Removed redundant `setDefaultTemplateLocale` config from the brig helm template. (#2099)
* [not done yet, please do not enable] Optional team feature config `sndFactorPasswordChallenge` added to galley.yaml.
  The feature is disabled by default. The server wide default can be changed in galley.yaml. Please refer to [/docs/reference/config-options.md#2nd-factor-password-challenge](https://github.com/wireapp/wire-server/blob/develop/docs/reference/config-options.md#2nd-factor-password-challenge) (#2138)
* Prometheus: Ignore RawResponses (e.g. cannon's await responses) from metrics (#2108)
* Refactor internal handlers for Proteus conversation creation (#2125)
* Specify (in a test) how a message to a deleted legalhold device is refused to be sent. (#2131)

## Federation changes

* Add `setSftListAllServers` config flag to brig (#2139)
* Revert restund to 0.4.17. (#2114)



# [2022-02-02] (Chart Release 4.0.0)

## Release notes


* Upgrade webapp version to 2022-01-27-production.0-v0.28.29-0-42c9a1e (#2078)


## Features


* Allow brig's additionalWriteIndex to be on a different ElasticSearch cluster.
  This allows migrating to a new ElasticSearch cluster. (#2063)

* The file sharing team feature now has a server wide configurable lock status. For more information please refer to [/docs/reference/config-options.md#file-sharing](https://github.com/wireapp/wire-server/blob/develop/docs/reference/config-options.md#file-sharing). (#2059)


## Internal changes


* Remove non-existing functions from module export lists (#2095)

* Rename Spar.Sem.IdP to Spar.Sem.IdPConfigStore (#2067)

* Endpoints based on `MultiVerb` can now be made to return content types not listed in the `Accept` header (#2074)

* The lock status of the file sharing team feature can be updated via the internal API (`PUT /i/teams/:tid/features/fileSharing/(un)?locked`). (#2059)

* Servantify Galley Teams API (`GET /teams/:tid` and `DELETE /teams/:tid`). (#2092)

* Add explicit export lists to all Spar.Sem modules (#2070)

* Separate some Spar.Sem utility functions into their own module (#2069)


# [2022-01-28] (Chart Release 2.125.0)

## Release notes

* Bump the webapp version. (#2082)

## Internal changes

* Additional integration testing for conversation access control. (#2057)


# [2022-01-27] (Chart Release 2.124.0)

## Release notes

* The `nginz` chart now configures nginx to only allow cross-origin requests from an explicit allow list of subdomains. By default these are:

  ```yaml
  nginz:
    nginx_conf:
      allowlisted_origins:
      - webapp
      - teams
      - account
  ```

  If you changed the names of these services, you must adjust those names in the nginz config as well. (#1630, #2073, 116988c62732)

* Backend now separates conversation access control for guests and services. The old access roles are still supported but it is encouraged to upgrade clients since mapping between the old access roles and the new access roles is not isomorphic. For more details refer to the API changes below or the Swagger docs.
  Old clients are fully supported; if new clients and old clients are mixed, to old clients, either guests of services may appear to be enable if they are not, which may lead to error messages (confusing but harmless). (#2035)

## API changes

* Endpoints that recently have accepted `access_role` in their payload will now accept `access_role_v2` as well which will take precedence over `access_role`. See Swagger docs for how values are mapped. Endpoints that recently have returned `access_role` in their payload will now additionally return the `access_role_v2` field. (#2035)

## Features

* Conversation access roles now distinguish between guests and services. (#2035)

## Bug fixes and other updates

* There is now an explicit CORS allow list for *all* endpoints. In previous releases, all subdomains were accepted, however they must now be listed explicitly. This is a **breaking change**, as now only known Javascript applications may access the backend. (#1630, #2073, 116988c62732)
* Prevent 500s when SFTs are not reachable from Backend (#2077)

## Internal changes

* Bump hsaml2 package version (#2075)
* Separate Spar.Data module into smaller Cassandra interpreters (#2064)
* Fix some HLint issues in libs/wire-api. (#2065)
* Fix broken build process of package "old-time" for some environments (#2056)
* Refresh license headers (#2062)
* Rename Spar.Sem.ScimTokenStore.GetByTeam to LookupByTeam (#2068)

## Federation changes

* Tag several federation tests cases for the M2 release (#2045)


# [2022-01-18] (Chart Release 2.122.0)

## Release notes

* This release introduces a mandatory `federationDomain` configuration setting to cargohold. Please update your `values/wire-server/values.yaml` to set `cargohold.settings.federationDomain` to the same value as the corresponding option in galley (and brig). (#1990)
* The brig server config option `setDefaultLocale` has been replaced by `setDefaultUserLocale` and `setDefaultTemplateLocale` (see docs/reference/config-options.md for details) (#2028)
* From this release onwards, the images for haskell components (brig, galley,
  cargohold, etc.) will be using Ubuntu 20.04 as the base. The images are about
  30-35 MB larger than the previous alpine based images. (#1852)
* Wire cloud operators: Make sure [#35](https://github.com/wireapp/ansible-sft/pull/35) is applied to all SFT servers before deploying. (#2030)

## API changes

* The deprecated endpoint `GET /teams` now ignores query parameters `ids`, `start` (#2027)
* Add qualified v4 endpoints for downloading and deleting assets. The upload API is still on the same path, but the asset object it returns now contains a `domain` field. (#2002)
* Remove resumable upload API (#1998)

## Features

* Allow configuring setDefaultLocale in brig using helm chart (#2025)
* If the guest links team feature is disabled guest links will be revoked. (#1976)
* Revoke guest links if feature is disabled. If the guest links team feature is disabled `get /conversations/join`, `post /conversations/:cnv/code`, and `get /conversations/:cnv/code` will return an error. (#1980)
* Specialize `setDefaultLocale` to distinguish between default user locale and default template locale if the user's locale is n/a. (#2028)

## Bug fixes and other updates

* Fix an issue with remote asset streaming (#2037, #2038)

## Documentation

* Annotate a first batch of integration and unit tests to map them to externally-facing documentation (#1869)
* Add the description to several test cases (#1991)
* Improve documentation for stern tool and helm chart (#2032)

## Internal changes

* Replace servant-generic in Galley with a custom `Named` combinator (#2022)
* The Swagger documentation module is not regenerated anymore if its content is unchanged (#2018)
* cabal-run-integration.sh - remove Makefile indirection (#2044)
* Fix test runner for global cabal make target (#1987)
* The `cabal-install-artefacts.sh` script now creates the `dist` directory if it does not exist (#2007)
* Set `purge: false` in fake-s3 chart (#1981)
* Add missing backendTwo.carghold in integration.yaml (#2039)
* Use GHC 8.10.7 and stack 2.7.3 for builds (#1852)
* Fix non-controversial HLint issues in federator to improve code quality (#2011)
* Added laws for DefaultSsoCode, Now, IdP and ScimExternalIdStore (#1940)
* Moved specifications for Spar effects out of the test suite and into the library (#2005)
* Tag integration tests for security audit. (#2000)
* Upgrade nixpkgs pin used to provision developement dependencies (#1852)
* Servantify Galley Teams API. (#2008, #2010, #2027)
* When sending an activation code, the blocked domains are checked before the whitelist. This only affects the wire SaaS staging environment (there is no whitelist configuration in prod, and blocked domains are not applicable to on-prem installations). (#2023)
* Add a helm chart that deploys [restund](https://docs.wire.com/understand/restund.html) (#2003)
* Publish restund helm chart (#2036)
* Improve optional field API in schema-profunctor (#1988)
* Migrate the public API of Cannon to Servant. (There is an internal API that is not yet migrated.) (#2024)
* sftd chart: Add multiSFT option, remove additionalArgs option (#1992)
* sftd chart: Fix quoted args for multiSFT option (#1999)
* `rangedSchema` does not need to be passed singletons explicitly anymore (#2017)
* Split cannon benchmarks and tests (#1986)
* Tag integration tests for certification. (#1985)
* Tag integration tests for certification. (#2001)
* New internal endpoint to configure the guest links team feature. (#1993)

## Federation changes

* Make federator capable of streaming responses (#1966)
* Use `Named` routes for the federation API (#2033)
* Fix Brig's configmap for SFT lookups (#2015)
* SFTD chart: provide a /sft_servers_all.json url that can be used by brig to populate /calls/config/v2 (#2019)
* Allow making HTTP-only requests to SFTs via an IPv4 address (#2026)
* Replace IPv4-HTTP-only Approach to SFT Server Lookup with /sft_servers_all.json (#2030)
* Extend GET /calls/config/v2 to include all SFT servers in federation (#2012)
* Improve Brig's configuration for SFTs and fix a call to SFT servers (#2014)
* Enable downloading assets from a remote (federated) cargohold instance via the v4 API. The content of remote assets is returned as stream with content type `application/octet-stream`. Please refer to the Swagger API documentation for more details. (#2004)

# [2021-12-10] (Chart Release 2.121.0)

## Release notes

* If you have `selfDeletingMessages` configured in `galley.yaml`, add `lockStatus: unlocked`. (#1963)
* Upgrade SFTD to 2.1.19. (#1983)

## API changes

* A new endpoint is added to Brig (`put /users/:uid/email`) that allows a team owner to initiate changing/setting a user email by (re-)sending an activation email. (#1948)
* get team feature config for self deleting messages response includes lock status (#1963)
* A new public Galley endpoint was added to dis-/enable the conversation guest link feature. The feature can only be configured through the public API if the lock status is unlocked in the server config. (#1964)
* new internal endpoints for setting the lock status of self deleting messages (#1963)

## Features

* Team and server wide config for conversation guest link feature to configure feature status and lock status (#1964). If the feature is not configured on the server, the defaults will be:

  ```txt
    featureFlags:
      ...
      conversationGuestLinks:
        defaults:
          status: enabled
          lockStatus: unlocked
  ```
* Lock status for the self deleting messages feature can be set internally by ibis and customer support (#1963)

## Bug fixes and other updates

* Correctly detect log level when rendering logs as structured JSON (#1959)

## Documentation

* Fix typo in swagger. (#1982)
* Proposal for API versioning system. (#1958)
* Update federation error documentation after changes to the federation API (#1956, #1975, #1978)

## Internal changes

* Suspend/unsuspend teams in backoffice/stern. (#1977)
* Set request ID correctly in galley logs (#1967)
* Improve cabal make targets: faster installation and better support for building and testing all packages (#1979)
* sftd chart: add config key `additionalArgs` (#1972)

## Federation changes

* Add cargohold as a new federated component (#1973)


# [2021-12-02]

## Release notes

* Breaking change to the `fake-aws-s3` (part of `fake-aws`) helm chart. We now use minio helm chart from https://charts.min.io. The options are documented [here](https://github.com/minio/minio/tree/master/helm/minio) (#1944)

  Before running the upgrade, the operators must use `kubectl edit deployment fake-aws-s3` and explicitly set `spec.template.spec.containers[0].serviceAccount` and `spec.template.spec.containers[0].serviceAccountName` to null. (#1944)
* Upgrade team-settings version to 4.3.0-v0.28.28-a2f11cf (#1856)
* Upgrade webapp version to 2021-12-02-production.0-v0.28.29-0-ec2fa00 (#1954)

## Features

* By default install elasticsearch version 6.8.18 when using the elasticsearch-ephemeral chart (#1952)
* Use fluent-bit chart from fluent.github.io instead of deprecated charts.helm.sh. Previous fluent-bit values are not compatible with the new chart, the documentation for the new chart can be found [here](https://github.com/fluent/helm-charts/tree/main/charts/fluent-bit) (#1952)
* Use kibana chart from helm.elastic.co instead of deprecated charts.helm.sh. Previous kibana values are not compatible with the new chart, the documentation for the new chart can be found [here](https://github.com/elastic/helm-charts/tree/main/kibana). This also upgrades kibana to version 6.8.18. (#1952)
* Use kube-prometheus-stack instead of prometheus-operator and update grafana dashboards for compatibility and add federation endpoints to relevant queries. (#1915)
* Add log format called 'StructuredJSON' for easier log aggregation (#1951)

## Bug fixes and other updates

* elasticsearch-ephemeral: Disable automatic creation of indices (#1949)

## Documentation

* Document the wire-server PR process better. (#1934)
* Remove documentation of unsupported scim end-point use case. (#1941)
* Document servant setup and combinators (#1933)

## Internal changes

* Add in-memory interpreters for most Spar effects (#1920)
* Use minio helm chart in fake-aws-s3 from charts.min.io instead of helm.min.io, the latter seems to be down (#1944)
* Upgrade to polysemy-1.7.0.0
   (#1932)
* Replace Galley monad with polysemy's Sem throughout Galley (#1917)
* Separate VerdictFormatStore effect from AReqIdStore effect (#1925)

## Federation changes

* The server-to-server API now uses HTTP2 directly instead of gRPC (#1930)
* Errors when leaving a conversation are now correctly handled instead of resulting in a generic federation error. (#1928)


# [2021-11-15] (Chart Release 2.118.0)

## Release notes

* In case you use a multi-datacentre cassandra setup (most likely you do not), be aware that now [LOCAL_QUORUM](https://docs.datastax.com/en/cassandra-oss/3.0/cassandra/dml/dmlConfigConsistency.html) is in use as a default. (#1884)
* Deploy galley before brig. (#1857)
* Upgrade webapp version to 2021-11-01-production.0-v0.28.29-0-d919633 (#1856)

## API changes

* Remove locale from publicly facing user profiles (but not from the self profile) (#1888)

## Features

* End-points for configuring self-deleting messages. (#1857)

## Bug fixes and other updates

* Ensure that all endpoints have a correct handler in prometheus metrics (#1919)
* Push events when AppLock or SelfDeletingMessages config change. (#1901)

## Documentation

* Federation: Document how to deploy local builds (#1880)

## Internal changes

* Add a 'filterNodesByDatacentre' config option useful during cassandra DC migration (#1886)
* Add ormolu to the direnv, add a GH Action to ensure formatting (#1908)
* Turn placeholder access effects into actual Polysemy effects. (#1904)
* Fix a bug in the IdP.Mem interpreter, and added law tests for IdP (#1863)
* Introduce fine-grained error types and polysemy error effects in Galley. (#1907)
* Add polysemy store effects and split off Cassandra specific functionality from the Galley.Data module hierarchy (#1890, #1906)
* Make golden-tests in wire-api package a separate test suite (for faster feedback loop during development). (#1926)
* Separate IdPRawMetadataStore effect from IdP effect (#1924)
* Test sending message to multiple remote domains (#1899)
* Use cabal to build wire-server (opt-in) (#1853)

## Federation changes

* Close GRPC client after making a request to a federator. (#1865)
* Do not fail user deletion when a remote notification fails (#1912)
* Add a one-to-one conversation test in getting conversations in the federation API (#1899)
* Notify remote participants when a user leaves a conversation because they were deleted (#1891)

# [2021-10-29] (Chart Release 2.117.0)

## Release notes

* Upgrade SFT to 2.1.15 (#1849)
* Upgrade team settings to Release: [v4.3.0](https://github.com/wireapp/wire-team-settings/releases/tag/v4.3.0) and image tag: 4.3.0-v0.28.28-a2f11cf (#1950)
* Upgrade Webapp to image tag: 20021-10-28-federation-m1 (#1856)

## API changes

* Remove `POST /list-conversations` endpoint. (#1840)
* The member.self ID in conversation endpoints is qualified and available as
  "qualified_id". The old unqualified "id" is still available. (#1866)

## Features

* Allow configuring nginz so it serve the deeplink for apps to discover the backend (#1889)
* SFT: allow using TURN discovery using 'turnDiscoveryEnabled' (#1519)

## Bug fixes and other updates

* Fix an issue related to installing the SFT helm chart as a sub chart to the wire-server chart. (#1677)
* SAML columns (Issuer, NameID) in CSV files with team members. (#1828)

## Internal changes

* Add a 'make flake-PATTERN' target to run a subset of tests multiple times to trigger a failure case in flaky tests (#1875)
* Avoid a flaky test to fail related to phone updates and improve failure output. (#1874)
* Brig: Delete deprecated `GET /i/users/connections-status` endpoint. (#1842)
* Replace shell.nix with direnv + nixpkgs.buildEnv based setup (#1876)
* Make connection DB functions work with Qualified IDs (#1819)
* Fix more Swagger validation errors. (#1841)
* Turn `Galley` into a polysemy monad stack. (#1881)
* Internal CI tooling improvement: decrease integration setup time by using helmfile. (#1805)
* Depend on hs-certificate master instead of our fork (#1822)
* Add internal endpoint to insert or update a 1-1 conversation. This is to be used by brig when updating the status of a connection. (#1825)
* Update helm to 3.6.3 in developer tooling (nix-shell) (#1862)
* Improve the `Qualified` abstraction and make local/remote tagging safer (#1839)
* Add some new Spar effects, completely isolating us from saml2-web-sso interface (#1827)
* Convert legacy POST conversations/:cnv/members endpoint to Servant (#1838)
* Simplify mock federator interface by removing unnecessary arguments. (#1870)
* Replace the `Spar` newtype, instead using `Sem` directly. (#1833)

## Federation changes

* Remove remote guests as well as local ones when "Guests and services" is disabled in a group conversation, and propagate removal to remote members. (#1854)
* Check connections when adding remote users to a local conversation and local users to remote conversations. (#1842)
* Check connections when creating group and team conversations with remote members. (#1870)
* Server certificates without the "serverAuth" extended usage flag are now rejected when connecting to a remote federator. (#1855)
* Close GRPC client after making a request to a remote federator. (#1865)
* Support deleting conversations with federated users (#1861)
* Ensure that the conversation creator is included only once in notifications sent to remote users (#1879)
* Allow connecting to remote users. One to one conversations are not created yet. (#1824)
* Make federator's default log level Info (#1882)
* The creator of a conversation now appears as a member when the conversation is fetched from a remote backend (#1842)
* Include remote connections in the response to `POST /list-connections` (#1826)
* When a user gets deleted, notify remotes about conversations and connections in chunks of 1000 (#1872, #1883)
* Make federated requests to multiple backends in parallel. (#1860)
* Make conversation ID of `RemoteConversation` unqualified and move it out of the metadata record. (#1839)
* Make the conversation creator field in the `on-conversation-created` RPC unqualified. (#1858)
* Update One2One conversation when connection status changes (#1850)

# [2021-10-01] (Chart Release 2.116.0)

## Release notes

* Deploy brig before galley (#1811, #1818)
* The conference call initiation feature can now be configured for personal accounts in `brig.yaml`.  `enabled` is the default and the previous behavior.  If you want to change that, read [/docs/reference/config-options.md#conference-calling-1](https://github.com/wireapp/wire-server/blob/develop/docs/reference/config-options.md#conference-calling-1) (#1811, #1818)
* Only if you are an early adopter of multi-team IdP issuers on release [2021-09-14](https://github.com/wireapp/wire-server/releases/tag/v2021-09-14): note that the [query parameter for IdP creation has changed](https://github.com/wireapp/wire-server/pull/1763/files#diff-bd66bf2f3a2445e08650535a431fc33cc1f6a9e0763c7afd9c9d3f2d67fac196).  This only affects future calls to this one end-point. (#1763)
* For wire.com cloud operators: reminder to also deploy nginz. (No special action needed for on-premise operators) (#1773)

## API changes

* Add endpoint `POST /connections/:domain/:userId` to create a connection (#1773)
* Deprecate `PUT /conversations/:cnv/access` endpoint (#1807)
* Deprecate `PUT /conversations/:cnv/message-timer` endpoint (#1780)
* Deprecate `PUT /conversations/:cnv/members/:usr` endpoint (#1784)
* Deprecate `PUT /conversations/:cnv/receipt-mode` endpoint (#1797)
* Add endpoint `GET /connections/:domain/:userId` to get a single connection (#1773)
* Add `POST /list-connections` endpoint to get connections (#1773)
* Add qualified endpoint for updating conversation access (#1807)
* Add qualified endpoint for updating message timer (#1780)
* Add qualified endpoint for updating conversation members (#1784)
* Add qualified endpoint for updating receipt mode (#1797)
* Add endpoint `PUT /connections/:domain/:userId` to update a connection (#1773)

## Features

* Helm charts to deploy [ldap-scim-bridge](https://github.com/wireapp/ldap-scim-bridge) (#1709)
* Per-account configuration of conference call initiation (details: /docs/reference/config-options.md#conference-calling-1) (#1811, #1818)

## Bug fixes and other updates

* An attempt to create a 3rd IdP with the same issuer was triggering an exception. (#1763)
* When a user was auto-provisioned into two teams under the same pair of `Issuer` and `NameID`, they where directed into the wrong team, and not rejected. (#1763)

## Documentation

* Expand documentation of `conversations/list-ids` endpoint (#1779)
* Add documentation of the multi-table paging abstraction (#1803)
* Document how to use IdP issuers for multiple teams (#1763)
* All named Swagger schemas are now displayed in the Swagger UI (#1802)

## Internal changes

* Abstract out multi-table-pagination used in list conversation-ids endpoint (#1788)
* Testing: rewrite monadic to applicative style generators (#1782)
* Add a test checking that creating conversations of exactly the size limit is allowed (#1820)
* Rewrite the DELETE /self endpoint to Servant (#1771)
* Fix conversation generator in mapping test (#1778)
* Polysemize spar (#1806, #1787, #1793, #1814, #1792, #1781, #1786, #1810, #1816, #1815)
* Refactored a few functions dealing with conversation updates, in an attempt to
  make the conversation update code paths more uniform, and also reduce special
  cases for local and remote objects. (#1801)
* Merged http2-client fixes as mentioned in the comments of #1703 (#1809)
* Some executables now have a runtime dependency on ncurses (#1791)
* Minor changes around SAML and multi-team Issuers.
  - Change query param to not contain `-`, but `_`.  (This is considered an internal change because the feature has been release in the last release, but only been documented in this one.)
  - Haddocks.
  - Simplify code.
  - Remove unnecessary calls to cassandra. (#1763)
* Clean up JSON Golden Tests (Part 6) (#1769)
* Remove explicit instantiations of ErrorDescription (#1794)
* Remove one flaky integration test about ordering of search results (#1798)
* Report all failures in JSON golden tests in a group at once (#1746)
* Convert the `PUT /conversations/:cnv/access` endpoint to Servant (#1807)
* Move /connections/* endpoints to Servant (#1770)
* Servantify Galley's DELETE /i/user endpoint (#1772)
* Convert the `PUT /conversations/:cnv/message-timer` endpoint to Servant (#1780)
* Convert the `PUT /conversations/:cnv/members/:usr` endpoint to Servant (#1796)
* Convert the `PUT /conversations/:cnv/receipt-mode` endpoint to Servant (#1797)
* Expose wire.com internal EJDP process to backoffice/stern. (#1831)
* Update configurable boolean team feature list in backoffice/stern. (#1829)
* Handle upper/lower case more consistently in scim and rich-info data. (#1754)

## Federation changes

* Add value for verification depth of client certificates in federator ingress (#1812)
* Document federation API conventions and align already existing APIs (#1765)
* Notify remote users when a conversation access settings are updated (#1808)
* Notify remote users when a conversation member role is updated (#1785)
* Notify remote users when a conversation message timer is updated (#1783)
* Notify remote users when a conversation is renamed (#1767)
* Make sure that only users that are actually part of a conversation get notified about updates in the conversation metadata (#1767)
* Notify remote users when a conversation receipt mode is updated (#1801)
* Implement updates to remote members (#1785)
* Make conversation ID of the on-conversation-created RPC unqualified (#1766)
* 4 endpoints for create/update/get/list connections designed for remote users in mind. So far, the implementation only works for local users (actual implementation will come as a follow-up) (#1773)
* The returned `connection` object now has a `qualified_to` field with the domain of the (potentially remote) user. (#1773)
* Add migration for remote connection table (#1789)
* Remove a user from remote conversations upon deleting their account (#1790)
* Remove elasticsearch specific details from the search endpoint (#1768)
* Added support for updating self member status of remote conversations (#1753)


# [2021-09-14] (Chart Release 2.115.0)

## API changes

* Remove the long-deprecated `message` field in `POST /connections` (#1726)
* Add `PUT /conversations/:domain/:cnv/name` (#1737)
* Deprecate `PUT /conversations/:cnv/name` (#1737)
* Add `GET & PUT /conversations/:domain/:cnv/self` (#1740)
* Deprecate `GET & PUT /conversations/:cnv/self` (#1740)
* Remove endpoint `GET /conversations/:domain/:cnv/self` (#1752)
* The `otr_muted` field in `Member` and `MemberUpdate` has been removed. (#1751)
* Removed the ability to update one's own role (#1752)

## Features

* Disallow changing phone number to a black listed phone number (#1758)
* Support using a single IDP with a single EntityID (aka issuer ID) to set up two teams. Sets up a migration, and makes teamID + EntityID unique, rather than relying on EntityID to be unique. Required to support multiple teams in environments where the IDP software cannot present anything but one EntityID (E.G.: DualShield). (#1755)

## Documentation

* Added documentation of federation errors (#1674)
* Better swagger schema for the Range type (#1748)
* Add better example for Domain in swagger (#1748)

## Internal changes

* Introduce new process for writing changelogs (#1749)
* Clean up JSON golden tests (Part 4, Part 5) (#1756, #1762)
* Increased timeout on certificate update tests to 10s (#1750)
* Fix for flaky test in spar (#1760)
* Rewrite the `POST /connections` endpoint to Servant (#1726)
* Various improvements and fixes around SAML/SCIM (#1735)

## Federation changes

* Avoid remote calls to get conversation when it is not found locally (#1749)
* Federator CA store and client credentials are now automatically reloaded (#1730)
* Ensure clients only receive messages meant for them in remote convs (#1739)


# [2021-09-08] (Chart Release 2.114.0)

## Release Notes

## API Changes

* Add `POST /conversations/list/v2` (#1703)
* Deprecate `POST /list-conversations` (#1703)

## Features

* Bump SFTD to 2.0.127 (#1745)

## Bug fixes and other updates

* Remove support for managed conversations in member removal (#1718)
* Update the webapp to correct labeling on CBR calling (#1743)

## Documentation

* Document backend internals for user connections (#1717)
* Open Update spar braindump and explain idp deletion (#1728)

## Internal changes

* Integration test script now displays output interactively (#1700)
* Fixed a few issues with error response documentation in Swagger (#1707)
* Make mapping between (team) permissions and roles more lenient (#1711)
* The `DELETE /conversations/:cnv/members/:usr` endpoint rewritten to Servant (#1697)
* Remove leftover auto-connect internal endpoint and code (#1716)
* Clean up JSON golden tests (#1729, #1732, #1733)
* Make regenerated golden tests' JSON output deterministic (#1734)
* Import fix for snappy linker issue (#1736)

## Federation changes

* Added client certificate support for server to server authentication (#1682)
* Implemented full server-to-server authentication (#1687)
* Add an endpoint for removing a qualified user from a local conversation (#1697)
* Refactored remote error handling in federator (#1681)
* The update conversation membership federation endpoint takes OriginDomainHeader (#1719)
* Added new endpoint to allow fetching conversation metadata by qualified ids (#1703)

# [2021-08-27] (Chart Release 2.113.0)

## Release Notes

## API Changes

* Deprecate `DELETE /conversations/:cnv/members/:usr` (#1697)
* Add `DELETE /conversations/:cnv/members/:domain/:usr` (#1697)

## Features

## Bug fixes and other updates

* Fix case sensitivity in schema parser in hscim library (#1714)
* [helm charts] resolve a rate-limiting issue when using certificate-manager alongside wire-server and nginx-ingress-services helm charts (#1715)

## Documentation

* Improve Swagger for `DELETE /conversations/:cnv/members/:usr` (#1697)

## Internal changes

* Integration test script now displays output interactively (#1700)
* Fixed a few issues with error response documentation in Swagger (#1707)
* Make mapping between (team) permissions and roles more lenient (#1711)
* The `DELETE /conversations/:cnv/members/:usr` endpoint rewritten to Servant (#1697)
* Remove leftover auto-connect internal endpoint and code (#1716)
* Bump wire-webapp (#1720)
* Bump team-settings (#1721)
* Bump account-pages (#1666)

## Federation changes

* Added client certificate support for server to server authentication (#1682)
* Implemented full server-to-server authentication (#1687)
* Add an endpoint for removing a qualified user from a local conversation (#1697)


# [2021-08-16] (Chart Release 2.112.0)

## Release Notes

This is a routine release requiring only the routine upgrade steps.

## API Changes

* Add `POST /conversations/list-ids` (#1686)
* Deprecate `GET /converstations/ids` (#1686)

## Features

* Client functions for the hscim library (#1694, #1699, #1702, https://hackage.haskell.org/package/hscim)

## Bug fixes and other updates

* Change http response code for `missing-legalhold-consent`. (#1688)
* Remove old end-point for changing email

## Federation changes (alpha feature, do not use yet)

* Add new API to list paginated qualified conversation ids (#1686)

## Documentation

* Fix swagger: mark name in UserUpdate as optional (#1691, #1692)

## Internal changes

* Replaced uses of `UVerb` and `EmptyResult` with `MultiVerb` (#1693)
* Added a mechanism to derive `AsUnion` instances automatically (#1693)
* Integration test coverage (#1696, #1704)

# [2021-08-02] (Chart Release 2.111.0)

## Release Notes

If you want to set the default for file sharing in all teams to `disabled`, search for "File Sharing" in https://github.com/wireapp/wire-server/tree/develop/docs/reference/config-options.md.

## Release Notes for Wire.com Cloud operators

Upgrade nginz (#1658)

## API Changes

## Features

* A new team feature for classified domains is available (#1626):
  - a public endpoint is at `GET /teams/:tid/features/classifiedDomains`
  - an internal endpoint is at `GET /i/teams/:tid/features/classifiedDomains`
* Extend feature config API (#1658)
* `fileSharing` feature config (#1652, #1654, #1655)
* `conferenceCalling` feature flag (#1683)
* Add user_id to csv export (#1663)

## Bug fixes and other updates

* New, hardened end-point for changing email (68b4db08)
* Fix: CSV export is missing SCIM external id when SAML is also used (#1608)
* Fix: sso_id field in user record (brig) was not always filled correctly in cassandra (#1334)
* Change http response code for `missing-legalhold-consent` from 412 to 403 (#1688)

## Documentation

* Improved Swagger documentation for endpoints with multiple responses (#1649, #1645)

## Internal changes

* Improvements to local integration test setup when using buildah and kind (#1667)
* The servant-swagger dependency now points to the current upstream master (#1656)
* Improved error handling middleware (#1671)
* Refactor function createUser for readability (#1670)
* Removed explicit implementation for user HEAD endpoints (#1679)
* Improved test coverage for error responses (#1680)
* Introduced `MultiVerb` endpoints in Servant API (#1649).

## Federation changes (alpha feature, do not use yet)

* Validate server TLS certificate between federators (#1662)
* A clarification is added about listing your own domain as a classified domain (#1678)
* Added a `QualifiedCapture` type to Servant for qualified paths (#1669)
* Renamed `DomainHeader` type to `OriginDomainHeader` (#1689)
* Added golden tests for protobuf serialisation / deserialisation (#1644).

# [2021-07-09] (Chart Release 2.110.0)

## Release Notes

This release requires a manual change in your galley configuration: `settings.conversationCodeURI` in `galley.yaml` was had to be set to `${WEBAPP}/join` before this release, and must be set to `${ACCOUNTS}/conversation-join` from now on, where `${WEBAPP}` is the url to the webapp and `${ACCOUNTS}` is the url to the account pages.

## API Changes

* Several public team feature endpoints are removed (their internal and
  Stern-based counterparts remain available):
  - `PUT /teams/:tid/features/sso`
  - `PUT /teams/:tid/features/validateSAMLemails`
  - `PUT /teams/:tid/features/digitalSignatures`
* All endpoints that fetch conversation details now also include a new key
  `qualified_id` for a qualified conversation ID (#1640)
* New endpoint `POST /list-conversations` similar to `GET /conversations`, but which will also return your own remote conversations (if federation is enabled). (#1591)

## Features

* Change `settings.conversationCodeURI` in galley.yaml (#1643).
* [Federation] RPC to propagate messages to other backends (#1596).
* [Federation] Fetch remote user's clients when sending messages (#1635).
* [Federation] Actually propagate messages to other backends (#1638).
* [Federation] Support sending messages to remote conversations (#1609).
* [Federation] Guard against path traversal attacks (#1646).

## Internal changes

* Feature endpoints are rewritten in Servant (#1642).
* Internal federation endpoints using the publicly-facing conversation data type
  now also include a qualified conversation ID under the `qualified_id` key
  (#1640)
* schema-profunctor: add `optField` combinator and corresponding documentation (#1621, #1624).
* [Federation] Let a receiving backend decide conversation attribute specifics of its users
  added to a new conversation via `POST /federation/register-conversation` (#1622).
* [Federation] Adjust scripts under ./hack/federation to work with recent changes to the federation API (#1632).
* Refactored Proteus endpoint to work with qualified users (#1634).
* Refactored Federator InternalServer (#1637)

### Internal Federation API changes

* Breaking change on InwardResponse and OutwardResponse in router.proto for improved error handling (#1637)
  * Note: federation should not be in use anywhere yet, so this should not have any impact

## Documentation

* Fix validation errors in Swagger documentation (#1625).

## Bug fixes and other updates

* Restore old behaviour for parse errors in request bodies (#1628, #1629).
* Allow to change IdP Issuer name to previous name (#1615).


# [2021-06-23] (Chart Release 2.109.0)

## API Changes

* [Federation] Add qualified endpoint for sending messages at `POST /conversations/:domain/:cnv/proteus/messages` (#1593, #1614, #1616, #1620).
* Replace 'otr' with 'proteus' in new message sending API (#1616)

## Features

## Bug fixes and other updates

* [helm] Allow sending messages upto 40 MB by default (#1614)
* Fix for https://github.com/wireapp/wire-webapp/security/advisories/GHSA-382j-mmc8-m5rw  (#1613)
* Update wire-webapp version (#1613)
* Update team-settings version (#1598)
* Allow optional password field in RmClient (#1604, #1607)
* Add endpoint: Get name, id with for CodeAccess conversations (#1592)
* demote logging failed invitations to a warning, rather than an error. Server operators can't act on these errors in any way (#1586)

## Documentation

* Add descriptive comments to `ConversationMemberUpdate` (#1578)
* initial few anti-patterns and links about cassandra (#1599)

## Internal changes

* Rename a local members field in the Conversation data type (#1580)
* Servantify Protobuf endpoint to send messages (#1583)
* Servantify own client API (#1584, #1603)
* Remove resource requests (#1581)
* Import http2 fix (#1582)
* Remove stale FUTUREWORK comment (#1587)
* Reorganise helper functions for conversation notifications (#1588)
* Extract origin domain header name for use in API (#1597)
* Merge Empty200, Empty404 and EmptyResult (#1589)
* Set content-type header for JSON errors in Servant (#1600)
* Add golden tests for ClientCapability(List) (#1590)
* Add checklist for PRs (#1601, #1610)
* Remove outdated TODO (#1606)
* submodules (#1612)

## More federation changes (inactive code)

* Add getUserClients RPC (and thereby allow remote clients lookup) (#1500)
* minor refactor: runFederated (#1575)
* Notify remote backends when users join (#1556)
* end2end test getting remote conversation and complete its implementation (#1585)
* Federation: Notify Remote Users of Being Added to a New Conversation (#1594)
* Add qualified endpoint for sending messages (#1593, #1614)
* Galley/int: Expect remote call when creating conv with remotes (#1611)


# [2021-06-08] (Chart Release 2.108.0)

## Release Notes

This release doesn't require any extra considerations to deploy.

## Release Notes for Wire.com Cloud operators

Deploy brig before galley (#1526, #1549)

## Features
* Update versions of webapp, team-settings, account-pages (#1559)
* Add missing /list-users route (#1572)
* [Legalhold] Block device handshake in case of LH policy conflict (#1526)
* [Legalhold] Fix: Connection type when unblocking after LH (#1549)
* [Legalhold] Allow Legalhold for large teams (>2000) if enabled via whitelist (#1546)
* [Legalhold] Add ClientCapabilities to NewClient. (#1552)
* [Legalhold] Dynamic whitelisted teams & whitelist-teams-and-implicit-consent feature in tests (#1557, #1574)
* [Federation] Add remote members to conversations (#1529)
* [Federation] Federation: new endpoint: GET /conversations/{domain}/{cnv} (#1566)
* [Federation] Parametric mock federator (#1558)
* [Federation] Add more information to federation errors (#1560)
* [Federation] Add remote users when creating a conversation (#1569)
* [Federation] Update conversation membership in a remote backend (#1540)
* [Federation] expose /conversations/{cnv}/members/v2 for federation backends (#1543)

## Bug fixes and other updates
* Fix MIME-type of asset artifacts
* Add some missing charts (#1533)

# Internal changes
* Qualify users and conversations in Event (#1547)
* Make botsAndUsers pure (#1562)
* Set swagger type of text schema (#1561)
* More examples in schema-profunctor documentation (#1539)
* Refactoring-friendly FutureWork data type (#1550)
* nginz/Dockerfile: Run 'apk add' verbosely for debugging (#1565)
* Introduce a generalized version of wai-extra Session type constructor (#1563)
* Avoid wrapping error in rethrow middleware (#1567)
* wire-api: Introduce ErrorDescription (#1573)
* [Federation] Use Servant.respond instead of explicit SOP (#1535)
* [Federation] Add end2end test for adding remote users to a conversation (#1538)
* [Federation] Add required fields to Swagger for SchemaP (#1536)
* [Federation] Add Galley component to federator API (#1555)
* [Federation] Generalises the mock federator to work with any MonadIO m monad (#1564)
* [Federation] Introduces the HasGalley class (#1568)
* [Federation] Servantify JSON endpoint to send messages (#1532)
* [Federation] federator: rename Brig -> Service and add galley (#1570)

## Documentation
* Update Rich Info docs (#1544)


# [2021-05-26] (Chart Release 2.107.0)

## Release Notes

**Legalhold:** This release introduces a notion of "consent" to
legalhold (LH).  If you are using LH on your site, follow the
instructions in
https://github.com/wireapp/wire-server/blob/814f3ebc251965ab4492f5df4d9195f3b2e0256f/docs/reference/team/legalhold.md#whitelisting-and-implicit-consent
after the upgrade.  **Legalhold will not work as expected until you
change `galley.conf` as described!**

**SAML/SCIM:** This release introduces changes to the way `NameID` is
processed: all identifiers are stored in lower-case and qualifiers are
ignored.  No manual upgrade steps are necessary, but consult
https://docs.wire.com/how-to/single-sign-on/trouble-shooting.html#theoretical-name-clashes-in-saml-nameids
on whether you need to re-calibrate your SAML IdP / SCIM setup.
(Reason / technical details: this change is motivated by two facts:
(1) email casing is complicated, and industry best practice appears to
be to ignore case information even though that is in conflict with the
official standard documents; and (2) SCIM user provisioning does not
allow to provide SAML NameID qualifiers, and guessing them has proven
to be infeasible.  See
https://github.com/wireapp/wire-server/pull/1495 for the code
changes.)

## Features
 - [SAML/SCIM] More lenient matching of user ids (#1495)
 - [Legalhold] Block and kick users in case of LH no_consent conflict (1:1 convs). (#1507, #1530)
 - [Legalhold] Add legalhold status to user profile (#1522)
 - [Legalhold] Client-supported capabilities end-point (#1503)
 - [Legalhold] Whitelisting Teams for LH with implicit consent (#1502)
 - [Federation] Remove OptionallyQualified data type from types-common (#1517)
 - [Federation] Add RPC getConversations (#1493)
 - [Federation] Prepare remote conversations: Remove Opaque/Mapped Ids, delete remote identifiers from member/user tables. (#1478)
 - [Federation] Add schema migration for new tables (#1485)
 - [SAML/SCIM] Normalize SAML identifiers and fix issues with duplicate account creation (#1495)
 - Internal end-point for ejpd request processing. (#1484)

## Bug fixes and other updates
 - Fix: NewTeamMember vs. UserLegalHoldStatus (increase robustness against rogue clients) (#1496)

## Documentation
 - Fixes a typo in the wire-api documentation (#1513)
 - Unify Swagger 2.0 docs for brig, galley and spar (#1508)

## Internal changes
 - Cleanup (no change in behavior) (#1494, #1501)
 - wire-api: Add golden test for FromJSON instance of NewOtrMessage (#1531)
 - Swagger/JSON cleanup (#1521, #1525)
 - Work around a locale issue in Ormolu (#1520)
 - Expose mock federator in wire-api-federation (#1524)
 - Prettier looking golden tests (#1527)
 - Refactorings, bug fixes (in tests only) (#1523)
 - Use sed instead of yq to read yaml files (#1518)
 - Remove zauth dependency from wire-api (#1516)
 - Improve naming conventions federation RPC calls (#1511)
 - Event refactoring and schema instances (#1506)
 - Fix: regenerate cabal files. (#1510)
 - Make DerivingVia a package default. (#1505)
 - Port instances to schemas library (#1482)
 - wire-api-federator: Make client tests more reliable (#1491)
 - Remove duplicated roundtrip test (#1498)
 - schema-profunctor: Add combinator for nonEmptyArray (#1497)
 - Golden tests for JSON instances (#1486)
 - galley: Convert conversation endpoints to servant (#1444, #1499)
 - Fix Arbitrary instances and enable corresponding roundtrip tests (#1492)
 - wire-api-fed: Mark flaky tests as pending
 - RFC: Schemas for documented bidirectional JSON encoding (#1474)


# [2021-05-04] (Chart Release 2.105.0)

## Features
 - [brig] New option to use a random prekey selection strategy to remove DynamoDB dependency (#1416, #1476)
 - [brig] Ensure servant APIs are recorded by the metrics middleware (#1441)
 - [brig] Add exact handle matches from all teams in /search/contacts (#1431, #1455)
 - [brig] CSV endpoint: Add columns to output (#1452)
 - [galley] Make pagination more idiomatic (#1460)
 - [federation] Testing improvements (#1411, #1429)
 - [federation] error reporting, DNS error logging (#1433, #1463)
 - [federation] endpoint refactoring, new brig endpoints, servant client for federated calls, originDomain metadata (#1389, #1446, #1445, #1468, #1447)
 - [federation] Add federator to galley (#1465)
 - [move-team] Update move-team with upstream schema changes #1423

## Bug fixes and other updates
 - [security] Update webapp container image tag to address CVE-2021-21400 (#1473)
 - [brig] Return correct status phrase and body on error (#1414) …
 - [brig] Fix FromJSON instance of ListUsersQuery (#1456)
 - [galley] Lower the limit for URL lengths for galley -> brig RPC calls (#1469)
 - [chores] Remove unused dependencies (#1424) …
 - [compilation] Stop re-compiling nginz when running integration test for unrelated changes
 - [tooling] Use jq magic instead of bash (#1432), Add wget (#1443)
 - [chores] Refactor Dockerfile apk installation tasks (#1448)
 - [tooling] Script to generate token for SCIM endpoints (#1457)
 - [tooling] Ormolu script improvements (#1458)
 - [tooling] Add script to colourise test failure output (#1459)
 - [tooling] Setup for running tests in kind (#1451, #1462)
 - [tooling] HLS workaround for optimisation flags (#1449)

## Documentation
 - [docs] Document how to run multi-backend tests for federation (#1436)
 - [docs] Fix CHANGELOG: incorrect release dates (#1435)
 - [docs] Update release notes with data migration for SCIM (#1442)
 - [docs] Fixes a k8s typo in the README (#1475)
 - [docs] Document testing strategy and patterns (#1472)


# [2021-03-23] (Chart Release 2.104.0)

## Features

* [federation] Handle errors which could happen while talking to remote federator (#1408)
* [federation] Forward grpc traffic to federator via ingress (or nginz for local integration tests) (#1386)
* [federation] Return UserProfile when getting user by qualified handle (#1397)

## Bug fixes and other updates

* [SCIM] Fix: Invalid requests raise 5xxs (#1392)
* [SAML] Fix: permissions for IdP CRUD operations. (#1405)

## Documentation

*  Tweak docs about team search visibility configuration. (#1407)
*  Move docs around. (#1399)
*  Describe how to look at swagger locally (#1388)

## Internal changes

* Optimize /users/list-clients to only fetch required things from DB (#1398)
* [SCIM] Remove usage of spar.scim_external_ids table (#1418)
* Add-license. (#1394)
* Bump nixpkgs for hls-1.0 (#1412)
* stack-deps.nix: Use nixpkgs from niv (#1406)


# [2021-03-21]

## Release Notes

If you are using Wire's SCIM functionality you shouldn't skip this release. If you skip it then there's a chance of requests from SCIM clients being missed during the time window of Wire being upgraded.
This might cause sync issues between your SCIM peer and Wire's user DB.
This is due to an internal data migration job (`spar-migrate-data`) that needs to run once. If it hasn't run yet then any upgrade to this and any later release will automatically run it. After it has completed once it is safe again to upgrade Wire while receiving requests from SCIM clients.

## Internal changes

* Migrate spar external id table (#1400, #1413, #1415, #1417)

# [2021-03-02] (Chart Release 2.102.0)

## Bug fixes and other updates

* Return PubClient instead of Client from /users/list-clients (#1391)

## Internal changes

* Federation: Add qualified endpoints for prekey management (#1372)


# [2021-02-25] (Chart Release 2.101.0)

## Bug fixes and other updates

* Pin kubectl image in sftd chart (#1383)
* Remove imagePullPolicy: Always for reaper chart (#1387)


## Internal changes

* Use mu-haskell to implement one initial federation request across backends (#1319)
* Add migrate-external-ids tool (#1384)


# [2021-02-16] (Chart Release 2.99.12)

## Release Notes

This release might require manual migration steps, see [ElasticSearch migration instructions for release 2021-02-16 ](https://github.com/wireapp/wire-server/blob/c81a189d0dc8916b72ef20d9607888618cb22598/docs/reference/elasticsearch-migration-2021-02-16.md).

## Features

* Team search: Add search by email (#1344) (#1286)
* Add endpoint to get client metadata for many users (#1345)
* Public end-point for getting the team size. (#1295)
* sftd: add support for multiple SFT servers (#1325) (#1377)
* SAML allow enveloped signatures (#1375)

## Bug fixes and other updates

* Wire.API.UserMap & Brig.API.Public: Fix Swagger docs (#1350)
* Fix nix build on OSX (#1340)

## Internal changes

* [federation] Federation end2end test scripts and Makefile targets (#1341)
* [federation] Brig integration tests (#1342)
* Add stack 2.3.1 to shell.nix (#1347)
* buildah: Use correct dist directory while building docker-images (#1352)
* Add spar.scim_external table and follow changes (#1359)
* buildah: Allow building only a given exec and fix brig templates (#1353)
* Galley: Add /teams/:tid/members csv download (#1351) (#1351)
* Faster local docker image building using buildah (#1349)
* Replace federation guard with env var (#1346)
* Update cassandra schema after latest changes (#1337)
* Add fast-intermediate Dockerfile for faster PR CI (#1328)
* dns-util: Allow running lookup with a given resolver (#1338)
* Add missing internal qa routes (#1336)
* Extract and rename PolyLog to a library for reusability (#1329)
* Fix: Spar integration tests misconfigured on CI (#1343)
* Bump ormolu version (#1366, #1368)
* Update ES upgrade path (#1339) (#1376)
* Bump saml2-web-sso version to latest upstream (#1369)
* Add docs for deriving-swagger2 (#1373)


# [2021-01-15] (Chart Release 3.30.6)

## Release Notes

This release contains bugfixes and internal changes.

## Features

* [federation] Add helm chart for the federator (#1317)

## Bug fixes and other updates

* [SCIM] Accept any query string for externalId (#1330)
* [SCIM] Allow at most one identity provider (#1332)

## Internal changes

* [SCIM] Change log level to Warning & format filter logs (#1331)
* Improve flaky integration tests (#1333)
* Upgrade nixpkgs and niv (#1326)


# [2021-01-12] (Chart Release 2.97.0)

## Release Notes

This release contains bugfixes and internal changes.

## Bug fixes and other updates

* [SCIM] Fix bug: Deleting a user retains their externalId (#1323)
* [SCIM] Fix bug: Provisioned users can update update to email, handle, name (#1320)

## Internal changes

* [SCIM] Add logging to SCIM ops, invitation ops, createUser (#1322) (#1318)
* Upgrade nixpkgs and add HLS to shell.nix (#1314)
* create_test_team_scim.sh script: fix arg parsing and invite (#1321)


# [2021-01-06] (Chart Release 2.95.18)

## Release Notes

This release contains bugfixes and internal changes.

## Bug fixes and other updates

* [SCIM] Bug fix: handle is lost after registration (#1303)
* [SCIM] Better error message (#1306)

## Documentation

* [SCIM] Document `validateSAMLemails` feature in docs/reference/spar-braindump.md (#1299)

## Internal changes

* [federation] Servantify get users by unqualified ids or handles (#1291)
* [federation] Add endpoint to get users by qualified ids or handles (#1291)
* Allow overriding NAMESPACE for kube-integration target (#1305)
* Add script create_test_team_scim.sh for development (#1302)
* Update brig helm chart: Add `setExpiredUserCleanupTimeout` (#1304)
* Nit-picks (#1300)
* nginz_disco: docker building consistency (#1311)
* Add tools/db/repair-handles (#1310)
* small speedup for 'make upload-charts' by inlining loop (#1308)
* Cleanup stack.yaml. (#1312) (#1316)


# [2020-12-21] (Chart Release 2.95.0)

## Release Notes

* upgrade spar before brig
* upgrade nginz

## Features

* Increase the max allowed search results from 100 to 500. (#1282)

## Bug fixes and other updates

* SCIM: Allow strings for boolean values (#1296)
* Extend SAML IdP/SCIM permissions to admins (not just owners) (#1274, #1280)
* Clean up SCIM-invited users with expired invitation (#1264)
* move-team: CLI to export/import team data (proof of concept, needs testing) (#1288)
* Change some error labels for status 403 responses under `/identity-providers` (used by team-settings only) (#1274)
* [federation] Data.Qualified: Better field names (#1290)
* [federation] Add endpoint to get User Id by qualified handle (#1281, #1297)
* [federation] Remove DB tables for ID mapping (#1287)
* [federation] servantify /self endpoint, add `qualified_id` field (#1283)

## Documentation

* Integrate servant-swagger-ui to brig (#1270)

## Internal changes

* import all charts from wire-server-deploy/develop as of 2012-12-17 (#1293)
* Migrate code for easier CI (#1294)
* unit test and fix for null values in rendered JSON in UserProfile (#1292)
* hscim: Bump upper bound for servant packages (#1285)
* drive-by fix: allow federator to locally start up by specifying config (#1283)


# 2020-12-15

## Release Notes

As a preparation for federation, this release introduces a mandatory 'federationDomain' configuration setting for brig and galley (#1261)

## Features

* brig: Allow setting a static SFT Server (#1277)

## Bug fixes and other updates

## Documentation

## Internal changes

* Add federation aware endpoint for getting user (#1254)
* refactor brig Servant API for consistency (#1276)
* Feature flags cleanup (#1256)


# 2020-11-24

## Release Notes

* Allow an empty SAML contact list, which is configured at `saml.contacts` in spar's config.
  The contact list is exposed at the `/sso/metadata` endpoint.

## Features

* Make Content-MD5 header optional for asset upload (#1252)
* Add applock team feature (#1242, #1253)
* /teams/[tid]/features endpoint

## Bug fixes

* Fix content-type headers in saml responses (#1241)

## Internal changes

* parse exposed 'tracestate' header in nginz logs if present (#1244)
* Store SCIM tokens in hashed form (#1240)
* better error handling (#1251)


# 2020-10-28

## Features

* Onboard password-auth'ed users via SCIM, via existing invitation flow (#1213)

## Bug fixes and other updates

* cargohold: add compatibility mode for Scality RING S3 implementation (#1217, reverted in 4ce798e8d9db, then #1234)
* update email translations to latest (#1231)

## Documentation

* [brig:docs] Add a note on feature flag: setEmailVisibility (#1235)

## Internal changes

* Upgrade bonanza to geoip2 (#1236)
* Migrate rex to this repository (#1218)
* Fix stack warning about bloodhound. (#1237)
* Distinguish different places that throw the same error. (#1229)
* make fetch.py compatible with python 3 (#1230)
* add missing license headers (#1221)
* More debug logging for native push notifications. (#1220, #1226)
* add libtinfo/ncurses to docs and nix deps (#1215)
* Double memory available to cassandra in demo mode (#1216)


# 2020-10-05

## Release Notes

With this release, the `setCookieDomain` configuration (under `brig`/`config`.`optSettings`) no longer has any effect, and can be removed.

## Security improvements

* Authentication cookies are set to the specific DNS name of the backend server (like nginz-https.example.com), instead of a wildcard domain (like *.example.com). This is achieved by leaving the domain empty in the Set-Cookie header, but changing the code to allow clients with old cookies to continue using them until they get renewed. (#1102)

## Bug Fixes

* Match users on email in SCIM search: Manage invited user by SCIM when SSO is enabled (#1207)

## New Features

* Amount of SFT servers returned on /calls/config/v2 can be limited (default 5, configurable) (#1206)
* Allow SCIM without SAML (#1200)

## Internal changes

* Cargohold: Log more about AWS errors, ease compatibility testing (#1205, #1210)
* GHC upgrade to 8.8.4 (#1204)
* Preparation for APNS notification on iOS 13 devices: Use mutable content for non-voip notifications and update limits (#1212)
* Cleanup: remove unused scim_user table (#1211)


# 2020-09-04

## Release Notes

## Bug Fixes

* Fixed logic related to ephemeral users (#1197)

## New Features

* SFT servers now exposed over /calls/config/v2 (#1177)
* First federation endpoint (#1188)

## Internal changes

* ormolu upgrade to 0.1.2.0 and formatting (#1145, #1185, #1186)
* handy cqlsh make target to manually poke at the database (#1170)
* spar cleanup
* brig user name during scim user parsing (#1195)
* invitation refactor (#1196)
* SCIM users are never ephemeral (#1198)


# 2020-07-29

## Release Notes

* This release makes a couple of changes to the elasticsearch mapping and requires a data migration. The correct order of upgrade is:
  1. [Update mapping](./docs/reference/elastic-search.md#update-mapping)
  1. Upgrade brig as usual
  1. [Run data migration](./docs/reference/elastic-search.md#migrate-data)
  Search should continue to work normally during this upgrade.
* Now with cargohold using V4 signatures, the region is part of the Authorization header, so please make sure it is configured correctly. This can be provided the same way as the AWS credentials, e.g. using the AWS_REGION environment variable.

## Bug Fixes

* Fix member count of suspended teams in journal events (#1171)
* Disallow team creation when setRestrictUserCreation is true (#1174)

## New Features

* Pending invitations by email lookup (#1168)
* Support s3 v4 signatures (and use package amazonka instead of aws in cargohold) (#1157)
* Federation: Implement ID mapping (brig) (#1162)

## Internal changes

* SCIM cleanup; drop table `spar.scim_user` (#1169, #1172)
* ormolu script: use ++FAILURES as it will not evaluate to 0 (#1178)
* Refactor: Simplify SRV lookup logic in federation-util (#1175)
* handy cqlsh make target to manually poke at the database (#1170)
* hscim: add license headers (#1165)
* Upgrade stack to 2.3.1 (#1166)
* gundeck: drop deprecated tables (#1163)


# 2020-07-13

## Release Notes

* If you are self-hosting wire on the public internet, consider [changing your brig server config](https://github.com/wireapp/wire-server/blob/49f414add470f4c5e969814a37bc851e26f6d9a7/docs/reference/user/registration.md#blocking-creation-of-personal-users-new-teams-refrestrictregistration).
* Deploy all services except nginz.
* No migrations, no restrictions on deployment order.

## New Features

* Restrict user creation in on-prem installations (#1161)
* Implement active flag in SCIM for user suspension (#1158)

## Bug Fixes

* Fix setting team feature status in Stern/backoffice (#1146)
* Add missing Swagger models (#1153)
* docs/reference/elastic-search.md: fix typos (#1154)

## Internal changes

* Federation: Implement ID mapping (galley) (#1134)
* Tweak cassandra container settings to get it to work on nixos. (#1155)
* Merge wireapp/subtree-hscim repository under `/libs`, preserving history (#1152)
* Add link to twilio message ID format (#1150)
* Run backoffice locally (#1148)
* Fix services-demo (#1149, #1156)
* Add missing license headers (#1143)
* Test sign up with invalid email (#1141)
* Fix ormolu script (source code pretty-printing) (#1142)


# 2020-06-19

## Release Notes

- run galley schema migrations
- no need to upgrade nginz

## New Features

* Add team level flag for digital signtaures (#1132)

## Bug fixes

* Bump http-client (#1138)

## Internal changes

* Script for finding undead users in elasticsearch (#1137)
* DB changes for federation (#1070)
* Refactor team feature tests (#1136)


# 2020-06-10

## Release Notes

- schema migration for cassandra_galley
- promote stern *after* galley
- promote spar *after* brig
- no need to upgrade nginz

## New Features

* Validate saml emails (#1113, #1122, #1129)

## Documentation

* Add a note about unused registration flow in docs (#1119)
* Update cassandra-schema.cql (#1127)

## Internal changes

* Fix incomplete pattern in code checking email domain (custom extensions) (#1130)
* Enable additional GHC warnings (#1131)
* Cleanup export list; swagger names. (#1126)


# 2020-06-03

## Release Notes

* This release fixes a bug with searching. To get this fix, a new elasticsearch index must be used.
  The steps for doing this migration can be found in [./docs/reference/elastic-search.md](./docs/reference/elastic-search.md#migrate-to-a-new-index)
  Alternatively the same index can be recreated instead, this will cause downtime.
  The steps for the recreation can be found in [./docs/reference/elastic-search.md](./docs/reference/elastic-search.md#recreate-an-index-requires-downtime)

## New Features

* Customer Extensions (not documented, disabled by default, use at your own risk, [details](https://github.com/wireapp/wire-server/blob/3a21a82a1781f0d128f503df6a705b0b5f733d7b/services/brig/src/Brig/Options.hs#L465-L504)) (#1108)
* Upgrade emails to the latest version: small change in the footer (#1106)
* Add new "team event queue" and send MemberJoin events on it (#1097, #1115)
* Change maxTeamSize to Word32 to allow for larger teams (#1105)

## Bug fixes

* Implement better prefix search for name/handle (#1052, #1124)
* Base64 encode error details in HTML presented by Spar. (#1120)
* Bump schemaVersion for Brig and Galley (#1118)

## Internal Changes

* Copy swagger-ui bundle to nginz conf for integration tests (#1121)
* Use wire-api types in public endpoints (galley, brig, gundeck, cargohold) (#1114, #1116, #1117)
* wire-api: extend generic Arbitrary instances with implementation for 'shrink' (#1111)
* api-client: depend on wire-api only (#1110)
* Move and add wire-api JSON roundtrip tests (#1098)
* Spar tests cleanup (#1100)


# 2020-05-15

## New Features

* Add tool to migrate data for galley (#1096)
  This can be used in a more automated way than the backfill-billing-team-member.
  It should be done as a step after deployment.

## Internal Changes

* More tests for OTR messages using protobuf (#1095)
* Set brig's logLevel to Warn while running integration-tests (#1099)
* Refactor: Create wire-api package for types used in the public API (#1090)


# 2020-05-07

## Upgrade steps (IMPORTANT)

* Deploy new version of all services as usual, make sure `enableIndexedBillingTeamMember` setting in galley is `false`.
* Run backfill using
  ```bash
  CASSANDRA_HOST_GALLEY=<IP Address of one of the galley cassandra instaces>
  CASSANDRA_PORT_GALLEY=<port>
  CASSANDRA_KEYSPACE_GALLEY=<GALLEY_KEYSPACE>
  docker run quay.io/wire/backfill-billing-team-members:2.81.18 \
    --cassandra-host-galley="$CASSANDRA_HOST_GALLEY" \
    --cassandra-port-galley="$CASSANDRA_PORT_GALLEY" \
    --cassandra-keyspace-galley="$CASSANDRA_KEYSPACE_GALLEY"
  ```
  You can also run the above using [`kubectl run`](https://kubernetes.io/docs/reference/generated/kubectl/kubectl-commands#run).
* Set `enableIndexedBillingTeamMember` setting in galley to `true` and re-deploy the same version.

## New Features

* Custom search visibility - limit name search (#1086)
* Add tool to backfill billing_team_member (#1089)
* Index billing team members (#1081, #1091)
* Allow team deletion on stern (#1080)
* Do not fanout very large teams (#1060, #1075)

## Bug fixes

* Fix licenses of db tools (#1088)

## Internal Changes
* Add docs for updating ID Provider (#1074)
* Add comments/docs about hie.yaml (#1037)
* Don't poll from SQS as often (#1082)
* Refactor: Split API modules into public/internal (#1083)
* Manage license headers with headroom instead of licensure (#1084)
* Monitor access to DynamoDB (#1077)
* Make make docker-intermediate command work again (#1079)
* Upgrade Ormolu to 0.0.5.0 (#1078)
* Add (very few) unit tests to galley (#1071)
* Pull brig-index before running the docker ephemeral setup (#1066)


# 2020-04-21

## New Features

* Allow for `report_missing` in `NewOtrMessage`. (#1056, #1062)
* List team members by UserId (#1048)
* Support idp update.  (#1065 for issuer, #1026 for everything else)
* Support synchronous purge-deletion of idps (via query param).  (#1068)

## Bug fixes

* Test that custom backend domains are case-insensitive (#1051)
* Swagger improvements. (#1059, #1054)

## Internal Changes

* Count team members using es (#1046)
* Make delete or downgrade team owners scale (#1029)
* services-demo/demo.sh: mkdir zauth (if not exists) (#1055)
* Use fork of bloodhound to support ES 5.2 (#1050)


# 2020-04-15

## Upgrade steps (IMPORTANT)

1. Update mapping in ElasticSearch (see [./docs/reference/elastic-search.md](./docs/reference/elastic-search.md))
2. Upgrade brig and the other services as usual
3. Migrate data in ElasticSearch (see [./docs/reference/elastic-search.md](./docs/reference/elastic-search.md))

## New features

* Allow `brig-index create` to set ES index settings (#1023)
* Extended team invitations to have name and phone number (#1032)
* Allow team members to be searched by teammates. (#964)
* Better defaults for maxKeyLen and maxValueLen (#1034)

## Bug Fixes

* Fix swagger (#1012, #1031)
* Custom backend lookup by domain is now case-insensitive (#1013)

## Internal Changes

* Federation: resolve opaque IDs at the edges of galley (#1008)
* Qualify all API imports in Galley (#1006)
* types-common: write unit tests for Data.Qualified (#1011)
* Remove subv4 (#1003)
* Add federation feature flag to brig and galley (#1014)
* Add hie.yaml (#1024)
* Improve reproducibility of builds (#1027)
* Update types of some brig endpoints to be federation-aware (#1013)
* Bump to lts-14.27 (#1030)
* Add comments about which endpoints send which events to clients (#1025)
* Minimize dependencies of all brig binaries (#1035)
* Federation: Use status 403 for 'not implemented' (#1036)
* Add endpoint to count team members using ES (#1022)
* Rename brig's userName to userDisplayName to avoid confusion (#1039)
* Upgrade to restund 0.4.14 (#1043)
* Add license headers to all files (#980, #1045)
* Federation: Link related issue IDs (#1041)


# 2020-03-10

## New features

- Remove autoconnect functionality; deprecate end-point. (#1005)
- Email visible to all users in same team (#999)

## Bug fixes

- fix nginx permissions in docker image (#985)

## Significant internal changes

- Update nginx to latest stable (#725)

## Internal Changes

- ormolu.sh: make queries for options more robust (#1009)
- Run hscim azure tests (#941)
- move FUTUREWORK(federation) comment to right place
- stack snapshot 3.0. (#1004, works around 8697b57609b523905641f943d68bbbe18de110e8)
- Fix .gitignore shenanigans in Nix (#1002)
- Update types of some galley endpoints to be federation-aware (#1001)
- Cleanup (#1000)
- Compile nginx with libzauth using nix (#988)
- Move and create federation-related types (#997)
- Tweak ormolu script. (#998)
- Give handlers in gundeck, cannon stronger types (#990)
- Rename cassandra-schema.txt to cassandra-schema.cql (#992)
- Ignore dist-newstyle (#991)
- Refactor: separate HTTP handlers from app logic (galley) (#989)
- Mock federator (#986)
- Eliminate more CPP (#987)
- Cleanup compiler warnings (#984)
- Make ormolu available in builder (#983)


# 2020-02-27

## Hotfix

- Fix encoding bug in SAML SSO (#995)


# 2020-02-06

## New features

* Configure max nr of devices (#969)
* libs/federation-util: SRV resolution (#962)

## Significant internal changes

* Better docs on brig integration yaml (#973)

## Internal changes

- Remove unnecessary LANGUAGE CPP pragmas (#978)
- Introduce code formatting with ormolu (#974, #979)
- Soften a rarely occurring timing issue by slowing things down. (#975)
- debug spar prod (#977)
- Upgrade amazonka (abandon fork) (#976)
- remove unused imports
- Symlink local dist folders in tools to the global one (#971, similar to #904)
- Upgrade to GHC 8.6.5 (LTS 14.12) (#958)
- Refactor: separate http parsing / generation from app logic. (#967)
- spar/integration: no auth required for /sso/settings (#963)


# 2020-02-06

## New features

- SCIM top level extra attrs / rich info (#931)
  - Added to all endpoints under "/scim/v2"
- Create endpoint for default SSO code (#954)
  - New public endpoint:
    - GET "/sso/settings"
  - New private endpoint:
    - PUT "/i/sso/settings"

## Relevant for client developers

- add docs for default sso code (#960)
- Add missing options to services-demo config files (#961)

## Security fixes

- Remove verifcation code from email subject line. (#950)

## Internal changes

- Whitespace (#957)


# 2020-01-30

## API changes (relevant client developers)

- Allow up to 256 characters as handle, dots and dashes too (#953)
  - All handles related endpoints, namely:
    - POST "/users/handles"
    - HEAD "/users/handles/:handle"
    - GET "/users/handles/:handle"
  - now accept this new format of handles
- Refuse to delete non-empty IdPs (412 precondition failed) (#875)
  - DELETE "identity-providers/:idp" will now return 412 if there are users provisioned with that IDP
- Linear onboarding feature: Provide information about custom backends (#946)
  - New public endpoint:
    - GET "/custom-backend/by-domain/:domain"
  - New interal endpoints:
    - PUT "/i/custom-backend/by-domain/:domain"
    - DELETE "/i/custom-backend/by-domain/:domain"

## Bug fixes

- Make sure that someone is SSO user before setting ManagedBy (#947)
- Misc SCIM bugfixes (#948)

## Internal changes

- Fix complexity issue in cassandra query. (#942)
- Remove collectd metrics (finally!) (#940)
- Update `cargoSha256` for cryptobox-c in stack-deps.nix (#949)


# 2020-01-08

## Relevant for self-hosters

- Handle search within team (#921)
- Fixed logic with connection checks (#930)

## Relevant for client developers

- SCIM Fixes Phase 1 + 2 (#926)

## Bug fixes

- Stack nix fixes (#937)


# 2019-12-20

## Relevant for self-hosters

- Access tokens are now sanitized on nginz logs (#920)

## Relevant for client developers

- Conversation roles (#911)
  - Users joining by link are always members (#924) and (#927)

## Bug fixes

- Limit batch size when adding users to conversations (#923)
- Fixed user property integration test (#922)



# 2019-11-28

## Relevant for client developers

- Remove unnecessary fanout team events (#915)


## Bug fixes

- SCIM fixes Phase 0: User creation in correct order (#905)

## Internal changes

- Gundeck: Use polledMapConcurrently (#914)


# 2019-11-06 #901

## Relevant for self-hosters

- New configuration options available (none mandatory). See #895 #900 #869

## Relevant for client developers

- Support HEAD requests for `/sso/initiate-bind` (#878)

## Bug fixes

- Do not send conversation delete events to team members upon team deletion (#897)
- Support SNI for bot registrations (by bumping http-client version) (#899)

## Internal changes

- Make gundeck handle AWS outages better. (#869, #890, #892)
- Improve performance by avoiding unbounded intra-service traffic spikes on team deletions (#900)
- Add optional native push connection throttling (#895)
- New backoffice/stern endpoint (#896)
- SAML: Store raw idp metadata with typed details in c* (#872)
- documentation/script updates


# 2019-09-30 #868

## Relevant for self-hosters
- More information is logged about user actions (#856)

## Relevant for client developers
- Make team member property size configurable (#867)

## Bug fixes
- Fix bugs related to metrics (#853, #866)
- Sneak up on flaky test. (#863)

## Internal Changes
- Derive Generic everywhere (#864)
- Add issue templates (#862)
- Cleanup stern (#845)
- Log warnings only when users are suspended (#854)
- Documentation update for restund and smoketester (#855)


# 2019-09-16 #858

## Relevant for self-hosters

- Documentation changes for Twilio configurations and TURN setup. (#775)

## Relevant for client developers

- Better events for deletion of team conversations (also send `conversation.delete` to team members) (#849)
- Add a new type of authorization tokens for legalhold (for details on legalhold, see https://github.com/wireapp/wire-server/blob/develop/docs/reference/team/legalhold.md) (#761)

## Bug fixes

- Fix swagger docs. (#852)
- Fix intra call in stern (aka customer support, aka backoffice) (#844)

## Internal Changes

- Change feature flags from boolean to custom enum types. (#850)
- Fix flaky integration test. (#848)
- Cleanup: incoherent functions for response body parsing. (#847)
- add route for consistency (#851)


# 2019-09-03 #843

## Relevant for self-hosters

- Option for limiting login retries (#830)
- Option for suspending inactive users (#831)
- Add json logging (#828) (#836)
- Feature Flags in galley options. (#825)

## Relevant for client developers

- Specialize the error cases on conversation lookup. (#841)

## Bug fixes

- Fix is-team-owner logic (don't require email in all cases) (#833)
- Typos in swagger (#826)

## Internal changes

- Fix flaky integration test. (#834)
- Remove `exposed-modules` sections from all package.yaml files. (#832)
- Remove Debug.Trace from Imports. (#838)
- Cleanup integration tests (#839)


# 2019-08-08 #822

## Features

- legalhold (#802), but block feature activation (#823)
- a few shell scripts for self-hosters (#805, #801)
- Release nginz_disco (#759)

## Public API changes

- SSO is disabled by default now; but enabled for all teams that already have an IdP.
- feature flags (starting with legalhold, sso) (#813, #818)
  - new public end-points (#813, #818):
    - get "/teams/:tid/features/legalhold"
    - get "/teams/:tid/features/sso"
  - new internal end-points:
    - get "/i/teams/:tid/features/legalhold"
    - get "/i/teams/:tid/features/sso"
    - put "/i/teams/:tid/features/legalhold"
    - put "/i/teams/:tid/features/sso"
  - new backoffice end-points:
    - get "/teams/:tid/features/legalhold"
    - get "/teams/:tid/features/sso"
    - put "/teams/:tid/features/legalhold"
    - put "/teams/:tid/features/sso"
- Always throw json errors, never plaintext (#722, #814)
- Register IdP: allow json bodies with xml strings (#722)

## Backend-internal changes

- [stern aka backoffice] allow galeb returning a 404 (#820)
- Cleanup logging (#816, #819)
- Canonicalize http request path capture names (#808, #809)
- Galley depends on libsodium too now (#807)
- Add generics instances to common, brig, galley types. (#804)
- Upgrade CQL protocol version to V4 (#763)
- Log last prekey used only at debug level (#785)
- Cleanup (#799)


# 2019-07-08 #798

## Internal Changes

* restund: add EXTRA_CFLAGS  to work on ubuntu 16 (#788)
* Fix flaky unit test. (#770)
* Add upstream references in stack.yaml deps (wai-middleware-prometheus). (#760)
* Cannon analytics (2) (#750)
* fix this file.


# 2019-05-13 #756

## Documentation changes

* Group provisioning (#748)
* Instructions for running load tests (#738)
* Twilio configuration (#733)

## Bug fixes

Cannon no longer reports 500s in the prometheus metrics when establishing websocket connections. (#751, #754)

## Features

Per-installation flag: Allow displaying emails of users in a team (code from #724, see description in #719)

## Internal Changes

Docker image building improvements (#755)

## Changes (potentially) requiring action for self-hosters

Config value `setEmailVisibility` must be set in brig's config file (if you're not sure, `visible_to_self` is the preferred default)


# 2019-05-02 #746

## Documentation changes

* Improved Cassandra documentation in `docs/README.md`
* Improved documentation on SCIM storage in `docs/README.md`
* Improved documentation on SCIM Tokens in `docs/reference/provisioning/scim-token.md`

## Bug fixes

* Sanitize metric names to be valid prometheus names in metrics-core
* Add missing a `.git` suffix on gitlab dependencies in stack.yaml
* Time bounds checks now allow 60s of tolerance; this is helpful in cases of drifting clocks (#730)

## Features

* Services now provide Prometheus metrics on `/i/metrics`
* Garbage Collection and memory statistics are available alongside other prometheus metrics

## Internal Changes

* Alpine Builder is no longer built with `--profile`
* SCIM users now have an additional wire-specific schema attached.

## Changes (potentially) requiring action
* `/i/monitoring` is *DEPRECATED*. Please use prometheus metrics provided by `/i/metrics` instead.
* On password reset the new password must be different than the old one
* Stern is now available as a new tool for performing adminstrative tasks via API (#720)
* SCIM handler errors are now reported according to SCIM error schema (#575)


# 2019-04-09 #710

## API changes

- Do not allow provisioning saml users if SCIM is configured (#706)

## Documentation changes

- Docs for user deletion via SCIM. (#691)
- Docs for jump-to-definition with Emacs (#693)
- Add missing config options in demo (#694)
- Move the connections doc, add haddocks (#695)

## Bug fixes

- Fix templating in outgoing SMSs. (#696)
- Saml implicit user creation no longer chokes on odd but legal names. (#702)
- Fix: user deletion via scim (#698)

## Internal changes

- Remove redundant cassandra write in renewCookie (#676)
- Add Prometheus middleware for wire-services (#672)
- Improve logging of spar errors (#654)
- Upgrade cql-io-1.1.0 (#697)
- Switch metrics-core to be backed by Prometheus (#704)
- Refactorings:
    - #665, #687, #685, #686

## Changes (potentially) requiring action for self-hosters

- Switch proxy to use YAML-only config (#684)


# 2019-03-25 #674

## API changes

  * SCIM delete user endpoint (#660)
  * Require reauthentication when creating a SCIM token (#639)
  * Disallow duplicate external ids via SCIM update user (#657)

## Documentation changes

  * Make an index for the docs/ (#662)
  * Docs: using scim with curl. (#659)
  * Add spar to the arch diagram. (#650)

## Bug fixes

  * ADFS-workaround for SAML2 authn response signature validation. (#670)
  * Fix: empty objects `{}` are valid TeamMemberDeleteData. (#652)
  * Better logo rendering in emails (#649)

## Internal changes

  * Remove some unused instances (#671)
  * Reusable wai middleware for prometheus (for Galley only for now) (#669)
  * Bump cql-io dep from merge request to latest release. (#661)
  * docker image building for all of the docker images our integration tests require. (#622, #668)
  * Checking for 404 is flaky; depends on deletion succeeding (#667)
  * Refactor Galley Tests to use Reader Pattern (#666)
  * Switch Cargohold to YAML-only config (#653)
  * Filter newlines in log output.  (#642)


# 2019-02-28 #648

## API changes

  * Support for SCIM based rich profiles (#645)
    * `PUT /scim/v2/Users/:id` supports rich profile
    * `GET /users/:id/rich-info` to get the rich profile id

## Internal changes

  * Gundeck now uses YAML based config
  * Brig templates can now be easily customized and have been updated too
  * Misc improvements to our docs and build processes


# 2019-02-18 #646

## API changes

  * n/a

## Bug fixes

  * SAML input sanitization (#636)

## Internal changes

  * helper script for starting services only without integration tests (#641)
  * Scim error handling (#640)
  * Gundeck: cleanup, improve logging (#628)


# 2019-02-18 #634

## API changes

  * Support for SCIM (#559, #608, #602, #613, #617, #614, #620, #621, #627)
    - several new end-points under `/scim` (see hscim package or the standards for the details; no swagger docs).
    - new end-point `put "/i/users/:uid/managed-by"` for marking scim-managed users (no swagger docs)
  * Add support for excluding certain phone number prefixes (#593)
    - several new end-points under `/i/users/phone-prefixes/` (no swagger docs)
  * Fix SAML2.0 compatibility issues in Spar (#607, #623)

## Bug fixes

  * Update swagger docs (#598)

## Internal changes

  * Architecture independence, better use of make features, more docs. (#594)
  * Fix nginz docker image building (#605)
  * Enable journaling locally and fix integration tests (#606)
  * Use network-2.7 for more informative "connection failed" errors (#586)
  * Use custom snapshots (#597)
  * Add module documentation for all Spar modules (#611)
  * Change the bot port in integration tests to something less common (#618)
  * Spar metrics (#604, #633)
  * Extend the list of default language extensions (#619)
  * Fix: do not have newlines in log messages. (#625)


# 2019-01-27 #596

## API changes

  * Track inviters of team members (#566)
  * New partner role. (#569, #572, #573, #576, #579, #584, #577, #592)
  * App-level websocket pongs. (#561)

## Bug fixes

  * Spar re-login deleted sso users; fix handling of brig errors. (#588)
  * Gundeck: lost push notifications with push-all enabled.  (#554)
  * Gundeck: do not push natively to devices if they are not on the whitelist.  (#554)
  * Gundeck: link gundeck unit tests with -threaded.  (#554)

## Internal changes

  * Get rid of async-pool (unliftio now provides the same functionality) (#568)
  * Fix: log multi-line error messages on one line. (#595)
  * Whitelist all wire.com email addresses (#578)
  * SCIM -> Scim (#581)
  * Changes to make the demo runnable from Docker (#571)
  * Feature/docker image consistency (#570)
  * add a readme, for how to build libzauth. (#591)
  * better support debian style machines of different architecturs (#582, #587, #583, #585, #590, #580)


# 2019-01-10 #567

## API changes

  * `sigkeys` attribute on POST|PUT to `/clients` is now deprecated and ignored (clients can stop sending it)
  * `cancel_callback` parameter on GET `/notifications` is now deprecated and ignored (clients can stop sending it)
  * The deprecated `POST /push/fallback/<notif>/cancel` is now removed.
  * The deprecated `tokenFallback` field returned on `GET /push/tokens` is now removed.

## Bug fixes

  * Size-restrict SSO subject identities (#557)
  * Propagate team deletions to spar (#519)
  * Allow using `$arg_name` in nginz (#538)

## Internal changes

  * Version upgrades to GHC 8.4 (LTS-12), nginx 14.2, alpine 3.8 (#527, #540)
  * Code refactoring, consitency with Imports.hs (#543, #553, #552)
  * Improved test coverage on spar (#539)
  * Use yaml configuration in cannon (#555)

## Others

  * Docs and local dev/demo improvements


# 2018-12-07 #542

## API changes

  * New API endpoint (`/properties-values`) to get all properties keys and values

## Bug fixes

  * Proper JSON object encapsulation for `conversation.receipt-mode-update` events (#535)
  * Misc Makefile related changes to improve dev workflow

## Internal changes

  * Gundeck now pushes events asynchronously after writing to Cassandra (#530)

# Others

  * Improved docs (yes!) with (#528)


# 2018-11-28 #527

## Bug fixes

  * Spar now handles base64 input more leniently (#526)

  * More lenient IdP metadata parsing (#522)

## Internal changes

  * Refactor Haskell module imports (#524, #521, #520)

  * Switch Galley, Brig to YAML-only config (#517, #510)

  * Better SAML error types (#522)

  * Fix: gundeck bulkpush option. (#511)


# 2018-11-16 #515

## Bug Fixes

  * Fix: spar session cookie (#512)

  * SSO: fix cookie handling around binding users (#505)

## Internal Changes

  * partial implementation of SCIM (without exposure to the spar routing table)

  * Always build benchmarks (#486)

  * Fix: gundeck compilation (#506)

  * Fix: use available env var for docker tag in dev make rule.  (#509)

  * Use Imports.hs in Brig, Spar, Galley (#507)

  * update dependencies docs (#514)


# 2018-10-25 #500

## New Features

  * SSO: team member deletion, team deletion do not require
    the user to have chosen a password.  (Needed for
    SAML-authenticated team co-admins.)  #497

  * SSO: `sso-initiate-bind` end-point for inviting ("binding")
    existing users to SAML auth.  #496

  * SSO: shell script for registering IdPs in wire-teams.
    (`/deploy/services-demo/register_idp.sh`)  #489

  * Allow setting a different endpoint for generating download links.
    #480

  * Allow setting specific ports for SMTP and use different image for
    SMTP.  #481

  * Route calls/config in the demo to brig.  #487

## Internal Changes

  * Metrics for spar (service for SSO).  #498

  * Upgrade to stackage lts-11.  #478

  * Upgrade cql-io library.  #495

  * Allow easily running tests against AWS.  #482


# 2018-10-04 #477

## Highlights

  * We now store the `otr_muted_status` field per conversation,
    suitable for supporting more notifications options than just "muted/not
    muted". The exact meaning of this field is client-dependent.  #469

  * Our schema migration tools (which you are probably using if
    you're doing self-hosting) are more resilient now. They have longer
    timeouts and they wait for schema consistency across peers before
    reporting success.  #467

## Other changes

  * Building from scratch on macOS is now a tiny bit easier.  #474

  * Various Spar fixes, breaking changes, refactorings, and what-not. Please
    refer to the commit log, in particular commits c173f42b and
    80d06c9a.

  * Spar now only accepts a [subset][TLS ciphersuite] of available TLS
    ciphers. See af8299d4.

[TLS ciphersuite]: https://hackage.haskell.org/package/tls-1.4.1/docs/src/Network-TLS-Extra-Cipher.html#ciphersuite_default
