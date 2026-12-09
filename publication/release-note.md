# wire-server 5.39.1

A bug-fix patch for 5.39.0, and the first release of the 5.39 line built with the new release packaging. No schema change and no new setting; the one thing to do is to take the charts from Quay.

## Before upgrading

- Pull the 5.39.1 charts from Quay (`oci://quay.io/wire/charts/`). Releases cut from a `release/X.Y` branch are no longer pushed to the S3 Helm repository nor pinned in wire-builds.
- Coming from 5.38.x, read the 5.39.0 release note first: its "Before upgrading" steps, the meeting join-link configuration in particular, still apply.

## What's new

- **New packaging.** Images are promoted by digest, charts are published on Quay and the release is declared to the release managers by the same pipeline as `develop`. Dev builds of the branch follow the same path.
- **Meetings.** A meeting now follows the `meetings` feature of the team that owns it. When that feature is off, the meeting disappears from the list and returns 404 on get, join, update and link refresh, for its creator too, who can still delete it. Adding or replacing invited emails on such a meeting no longer sends anything or writes anything.
- **MLS.** Adding a client to an existing member of a conversation requires the client's registration to be verified.
- **SAML accounts.** Password changes are rejected when an account has SAML credentials, and assigning a SAML identity removes the stored password. Unlinking SAML does not bring it back, so those users go through password recovery.

---

## Details

### Fixes

- Meeting reads and joins follow the owning team's `meetings` feature: `GET /meetings/list` omits the meetings of a team with the feature disabled, and `GET /meetings/{domain}/{id}`, the link check and the link join return 404 `meeting-not-found`. Personal meetings are not affected. WPB-30305: [#5743](https://github.com/wireapp/wire-server/pull/5743), [`94476df`](https://github.com/wireapp/wire-server/commit/94476dffa1b432453f80ded846a49b6a4a5a3a69)
- Invitee changes and updates on a meeting whose conversation is missing, or whose owning team has meetings disabled, return 404 before any write or email. Removing invited emails stays possible. WPB-30324: [#5746](https://github.com/wireapp/wire-server/pull/5746), [`cfe1f49`](https://github.com/wireapp/wire-server/commit/cfe1f4904564937251de80f3b01ea0611fb3b53f)
- Updating a meeting and refreshing its join link follow the same rule, before any write, event, email or code rotation. WPB-30325: [#5748](https://github.com/wireapp/wire-server/pull/5748), [`69ed2ea`](https://github.com/wireapp/wire-server/commit/69ed2ea8d62ebaa7a2f442aa93e3d59c4854a984)
- MLS commits that add a client for an existing member require a verified client registration. WPB-28511.
- Password change is rejected for accounts with SAML credentials, and the stored password hash is removed atomically, in Cassandra and PostgreSQL, when a SAML identity is assigned. WPB-29356: [#5731](https://github.com/wireapp/wire-server/pull/5731), [`ed83a59`](https://github.com/wireapp/wire-server/commit/ed83a59d1580c7962f46c70c84a88073a86c76bb)

### Packaging

- Release workflows aligned with `develop`: wire-rm-actions v0.2.0, Quay pushes from the `quay-publication` environment, release manager URLs read from secrets, and a release finds its dev build by its commit. WPB-29766: [#5780](https://github.com/wireapp/wire-server/pull/5780), [`ace40ac`](https://github.com/wireapp/wire-server/commit/ace40ac1f3b0aa752d736210e372698cebdb1573)

### Configuration

None.

### Migrations

None.
