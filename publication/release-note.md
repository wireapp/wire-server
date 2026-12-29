# wire-server 5.32.33

A maintenance release of the 2026-Q2 line. It fixes duplicate invitations from concurrent SCIM creates, tightens the validation of MLS commits and proposals, and protects brig from bursts of user profile requests. There are four things to check before upgrading.

## Before upgrading

- Add Brig's PostgreSQL database to your backups and restore procedures, even if you have not migrated any data from Cassandra. SCIM invitation reservations now live there, and only there.
- Do not run SCIM provisioning or handle changes while brig and spar are rolling out: old and new pods would mix conditional and unconditional writes.
- If you override nginz values for `/list-users`, review them. A replaced `nginz.nginx_conf.upstreams.brig` list does not get the new rate limit, and declaring your own `reqs_per_user_list_users` zone in `user_rate_limit_request_zones` makes nginx fail to start.
- If galley runs with a CPU limit on a large node, set `galley.galleyArgs` to match it. Galley now uses one RTS capability per CPU core of the node by default, and ignores the pod's CPU limit:

  ```yaml
  galley:
    galleyArgs: ["+RTS", "-N4", "-RTS"]
  ```

  `[]` restores the previous single-capability behaviour in this release. Later releases compile `-N` into galley, where `[]` no longer disables it, so prefer an explicit `-N<k>`.

## What's new

- `POST /list-users` has its own rate limit per user: a burst of 60 requests, then 60 requests per minute. The rate is set with `nginz.nginx_conf.rate_limit_reqs_per_user_list_users`, the burst with `specific_user_rate_limit_burst` on the `/list-users` entry of `nginz.nginx_conf.upstreams.brig`.
- Extra arguments can be passed to galley with `galley.galleyArgs`.

## Fixes

- Concurrent SCIM creates with the same external ID, email address or handle now create one user and send one invitation. The others get a 409 without side effects.
- Clients added to MLS conversations by commits and external add proposals are validated more strictly. Adding a client for an existing member on a remote backend that cannot be reached now fails with 533 `unreachable_backends`.
- Proposals from existing members of an MLS conversation are only accepted as part of a commit bundle.
- The `fake-aws-s3` chart takes its minio images from `quay.io/wire/mirror-images`, because the original images are gone.

## Good to know

- When upgrading from a release older than chart 5.15.0 (2025-05-16), adding clients to MLS conversations may fail while the upgrade rolls out. It works again once every brig instance is upgraded, and clients can retry.
- A PostgreSQL outage interrupts SCIM creates that send an invitation (users without SAML). Existing accounts and invitations are not affected.
- If a SCIM create fails half-way, its external ID stays reserved and later creates with it get a 409. Make sure no create for it is still running, then delete the row, and the brig user named in its `user` column if that user exists:

  ```sql
  DELETE FROM spar.scim_external WHERE team = <team> AND external_id = '<externalId>' IF creation_status = 1;
  ```
