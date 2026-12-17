# wire-server 5.40.0

Meeting premium features become a per-team setting bounded by the licence, the server accepts the post-quantum MLS cipher suites, and federation API V5 is final. Twenty-two support charts that 5.39 published are no longer released from wire-server, and three things need doing before the upgrade.

## Before upgrading

- If you install any of these charts from the wire-server chart repository, take them from [wireapp/helm-charts](https://github.com/wireapp/helm-charts) instead (`oci://quay.io/wire/charts/stable/<chart>`, versions 6.0.0 and later): `cassandra-ephemeral`, `cassandra-external`, `databases-ephemeral`, `elasticsearch-ephemeral`, `elasticsearch-external`, `fake-aws-s3`, `fake-aws-ses`, `fake-aws-sns`, `fake-aws-sqs`, `ingress-nginx-controller`, `k8ssandra-test-cluster`, `minio-external`, `nginx-ingress-services`, `rabbitmq-external`, `reaper`, `redis-ephemeral`, `wire-ingress`. Ten charts are gone without a replacement: `aws-ingress`, `aws-storage`, `calling-test`, `demo-smtp`, `elasticsearch-curator`, `fake-aws`, `fluent-bit`, `kibana`, `outlook-addin`, `rabbitmq`.
- On a licensed deployment that uses meeting join links, meeting emails or calendar-managed meetings, enable the `meetingsPremium` defaults in galley. Without them, all three stop for every team after the upgrade, and existing join links answer `403 id-feature-error`:

  ```yaml
  galley:
    config:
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

- Add Brig's PostgreSQL database to your backups and restore procedures, even if no store runs on PostgreSQL yet. SCIM invitation reservations now live there, and only there.

## What's new

- `meetingsPremium` decides, team by team, whether meetings get join links, emails and calendar integration, within what the licence allows. It is locked by default, so team admins cannot switch it on themselves: use the Helm defaults, the internal API or Stern. Personal users no longer get meeting emails or join links.
- Meeting emails now also reach registered conversation members with a verified address, and the `From:` address can differ from the general sender.
- A meeting whose team has meetings disabled is hidden from everyone, its creator included. Users of such a team still see meetings of other teams they belong to.
- Meeting conversations no longer use Cells. Existing ones are switched off at startup; files already stored stay where they are.
- The post-quantum MLS cipher suites are accepted on API version 20, which is still in development. Keep them out of `allowedCipherSuites` and `defaultCipherSuite` until every client speaks API 20 with a core-crypto that uses the draft-07 codepoints. Once clients use them, do not roll back below 5.40.0.
- Federation API V5 is final and enabled by default; V6 is the new development version. Targeted and transient MLS messages moved to V6.
- Team search visibility can be locked centrally. Admins of a locked team now get `409 feature-locked` when they try to change it.
- Users can store a virtual background on their profile. Nobody else sees it.
- Accounts with a SAML identity can no longer change their password, and linking SAML to an account removes its stored password.
- Concurrent SCIM creates no longer produce two invitations for the same external ID, email address or handle: the loser gets a 409.
- New installations can keep teams, sessions, OAuth codes, user properties, clients and MLS key packages in PostgreSQL. Existing installations stay on Cassandra for these until data migrations ship.

---

## Details

### Breaking
- `meetingsPremium` team feature restored, bounded by the licence; defaults to disabled and locked: [#5792](https://github.com/wireapp/wire-server/pull/5792), [`bc1a142`](https://github.com/wireapp/wire-server/commit/bc1a1423d0dedeea70d591bdb82f727e38f3ca57), WPB-30742
- 17 charts moved to wireapp/helm-charts and 10 charts deleted: [#5764](https://github.com/wireapp/wire-server/pull/5764), [`01b2a3a`](https://github.com/wireapp/wire-server/commit/01b2a3ae2f7d3e8f351a147a5e8fa500411988ff); `ingress-nginx-controller` in [#5750](https://github.com/wireapp/wire-server/pull/5750), [`fb7abd1`](https://github.com/wireapp/wire-server/commit/fb7abd1201499a9538e3583d78cdaeadc8568ded)

### Features and changes
- Post-quantum MLS cipher suites (draft-07 codepoints 0x0010 to 0x0017 and 0x0020 to 0x0022) on API version 20, ML-DSA signature checks, optional ML-DSA removal keys for galley: [#5738](https://github.com/wireapp/wire-server/pull/5738), [`4706e9e`](https://github.com/wireapp/wire-server/commit/4706e9ed5e4e3c8ad1f5507b8ab0a1b3f76cb3db), [#5775](https://github.com/wireapp/wire-server/pull/5775), [`38c73bd`](https://github.com/wireapp/wire-server/commit/38c73bd16a85241122b917210590e45b95987699), WPB-30257
- nginz accepts request bodies up to 4 MB on `/mls/key-packages`: [#5775](https://github.com/wireapp/wire-server/pull/5775), [`38c73bd`](https://github.com/wireapp/wire-server/commit/38c73bd16a85241122b917210590e45b95987699), WPB-30257
- Federation API V5 finalized and enabled by default, V6 in development, targeted and transient MLS message endpoints only from V6: [#5769](https://github.com/wireapp/wire-server/pull/5769), [`79dbfcf`](https://github.com/wireapp/wire-server/commit/79dbfcf379dc1e041fc772b703b8a4e9a0dba18b)
- Meeting emails sent to registered conversation members; members added get an invitation, members removed a cancellation: [#5766](https://github.com/wireapp/wire-server/pull/5766), [`9145637`](https://github.com/wireapp/wire-server/commit/9145637af88023e0e177e3f539f9a72a54e6ec15), WPB-30563
- Configurable meeting email sender, `brig.config.emailSMS.general.meeting.sender`: [#5755](https://github.com/wireapp/wire-server/pull/5755), [`1b4b0d3`](https://github.com/wireapp/wire-server/commit/1b4b0d3b31828e0eb1a73cc2ca14e927b88b0dfa), WPB-30411
- Meeting visibility follows the `meetings` feature of the meeting's owning team, not the caller's: [#5743](https://github.com/wireapp/wire-server/pull/5743), [`94476df`](https://github.com/wireapp/wire-server/commit/94476dffa1b432453f80ded846a49b6a4a5a3a69), WPB-30305
- Meeting conversations created without Cells, existing ones migrated: [#5776](https://github.com/wireapp/wire-server/pull/5776), [`3dabb87`](https://github.com/wireapp/wire-server/commit/3dabb87b1ab77dd47d49fc59560639cec28bcaca), WPB-30640
- `searchVisibility` and `searchVisibilityInbound` lockable through the galley defaults; `PUT /teams/{tid}/search-visibility` honours the lock: [#5781](https://github.com/wireapp/wire-server/pull/5781), [`8199ba9`](https://github.com/wireapp/wire-server/commit/8199ba9b68026f0ffa9221e52a44cee859266010), WPB-29304, WPB-30568
- Optional `virtual_background` asset on the self user (`PUT /self`, `GET /self`): [#5779](https://github.com/wireapp/wire-server/pull/5779), [`78c8921`](https://github.com/wireapp/wire-server/commit/78c89213513924ce994c5bb9ff44afcc96f9e061), WPB-30654
- Password changes refused for accounts with SAML credentials; password hash removed when a SAML identity is assigned: [#5731](https://github.com/wireapp/wire-server/pull/5731), [`ed83a59`](https://github.com/wireapp/wire-server/commit/ed83a59d1580c7962f46c70c84a88073a86c76bb), WPB-29356
- SCIM invitation email reservations stored in Brig's PostgreSQL database, expired ones removed by a background job of brig: [#5762](https://github.com/wireapp/wire-server/pull/5762), [`501e605`](https://github.com/wireapp/wire-server/commit/501e6057f550828cff7d4b70e849e49b5fde65f0), WPB-29097
- PostgreSQL stores for new installations: OAuth authorization codes ([#5622](https://github.com/wireapp/wire-server/pull/5622), [`2f01a05`](https://github.com/wireapp/wire-server/commit/2f01a05023487ebbbf2cff1b662c09471908d9a4), WPB-22966), session cookies ([#5644](https://github.com/wireapp/wire-server/pull/5644), [`99d473c`](https://github.com/wireapp/wire-server/commit/99d473c523f28b46412c59b8d61135b4de2fb446), WPB-29578), user properties ([#5643](https://github.com/wireapp/wire-server/pull/5643), [`3d0a4b2`](https://github.com/wireapp/wire-server/commit/3d0a4b28269cded09e65cf72309ec603854990bc), WPB-29579), team metadata ([#5631](https://github.com/wireapp/wire-server/pull/5631), [`3fbc9e0`](https://github.com/wireapp/wire-server/commit/3fbc9e02bd3445f1ba5b3eff076eaba827c88620), WPB-22956), clients ([#5647](https://github.com/wireapp/wire-server/pull/5647), [`252703e`](https://github.com/wireapp/wire-server/commit/252703e88a91de4b2eba6ae8a3e92b28de7fdaa3), WPB-29574), user client index ([#5648](https://github.com/wireapp/wire-server/pull/5648), [`995525a`](https://github.com/wireapp/wire-server/commit/995525aa13a53fec480c401f6ac4128cc4d371e4), WPB-29583), MLS key packages ([#5646](https://github.com/wireapp/wire-server/pull/5646), [`846e066`](https://github.com/wireapp/wire-server/commit/846e0665f6cfa9bf0e5286d4ee02f1ff68117a7c), WPB-29582)
- Optional PostgreSQL connection for gundeck: [#5663](https://github.com/wireapp/wire-server/pull/5663), [`f3c0701`](https://github.com/wireapp/wire-server/commit/f3c0701b9dac4ed40c99a9d48cf2851cea26c8a6), [#5777](https://github.com/wireapp/wire-server/pull/5777), [`c9680bd`](https://github.com/wireapp/wire-server/commit/c9680bddc8ee09871b5e552988c4a4a346f46d9b), WPB-22971
- Expired session cookies and OAuth authorization codes in PostgreSQL deleted every 5 minutes by background-worker jobs instead of pg_cron: [#5785](https://github.com/wireapp/wire-server/pull/5785), [`371c695`](https://github.com/wireapp/wire-server/commit/371c695c4ef21b12b25afde8e722da34954da7a1), WPB-30700, [#5788](https://github.com/wireapp/wire-server/pull/5788), [`34ed5ef`](https://github.com/wireapp/wire-server/commit/34ed5ef6e4431b9a65f0ed5402f92241c5b46879), WPB-30699

### Fixes
- Concurrent SCIM creates with the same external ID, email address or handle leave one invitation: [#5762](https://github.com/wireapp/wire-server/pull/5762), [`501e605`](https://github.com/wireapp/wire-server/commit/501e6057f550828cff7d4b70e849e49b5fde65f0), WPB-29097
- Updating a meeting, refreshing its link or changing its invited emails returns 404 without side effects when its team has meetings disabled or its conversation is missing: [#5746](https://github.com/wireapp/wire-server/pull/5746), [`cfe1f49`](https://github.com/wireapp/wire-server/commit/cfe1f4904564937251de80f3b01ea0611fb3b53f), WPB-30324, [#5748](https://github.com/wireapp/wire-server/pull/5748), [`69ed2ea`](https://github.com/wireapp/wire-server/commit/69ed2ea8d62ebaa7a2f442aa93e3d59c4854a984), WPB-30325
- MLS commit validation requires a verified client registration when adding a client of an existing member (already in 5.39.1): [#5796](https://github.com/wireapp/wire-server/pull/5796), [`5d4803c`](https://github.com/wireapp/wire-server/commit/5d4803c2607b55a84ba5908528d53b4b7ab272a9), WPB-28511
- nginz routes `/teams/{tid}/search-visibility` (already in 5.39.1): [#5751](https://github.com/wireapp/wire-server/pull/5751), [`5592b8f`](https://github.com/wireapp/wire-server/commit/5592b8f92ff879be325e7caf73fc9d47cd8db84d)

### Configuration
| key | change | required | default |
|---|---|---|---|
| `galley.config.settings.featureFlags.meetingsPremium` | added; see "Before upgrading" | no | disabled, locked, all attributes `false` |
| `galley.config.settings.featureFlags.searchVisibilityInbound.defaults.lockStatus` | added to the chart defaults; a value you already set is no longer ignored | no | `unlocked` |
| `galley.config.settings.featureFlags.teamSearchVisibility` | can now be a `defaults` block with `status` and `lockStatus` | no | `disabled-by-default` |
| `galley.secrets.mlsPrivateKeys.removal.mldsa44`, `.mldsa65`, `.mldsa87` | added: PEM PKCS#8 ML-DSA removal keys, needed only for ML-DSA cipher suites | no | none |
| `brig.config.emailSMS.general.meeting.sender` | added: `From:` address of meeting emails | no | `emailSender` |
| `gundeck.config.postgresql`, `gundeck.config.postgresqlPool`, `gundeck.secrets.pgPassword` | added; `postgresqlPool` is required once `postgresql` is set | no | none |
| `galley.config.postgresMigration.notifications` | added; also rendered into gundeck's configuration, required in a hand-written `postgresMigration` block | no | `cassandra` |
| `galley.config.postgresMigration.teamStore`, `.sessions`, `.oauthAuthCode`, `.properties`, `.clients`, `.mlsKeyPackages` | added; keep `cassandra` on existing installations | no | `cassandra` |
| `nginz.nginx_conf` upstream path `/mls/key-packages` | `max_body_size: 4m` | no | `4m` |
| `nginz.nginx_conf.upstreams.galley` | gains `/teams/([^/]*)/search-visibility$` | no | the chart default list |

### Migrations
- Cassandra: the brig `user` table gains a `virtual_background` column (cassandra-migrations job).
- PostgreSQL, at service startup: new tables for the team, session, OAuth code, properties, client, user client index, MLS key package and SCIM reservation stores, two `wire_user` columns for the virtual background, and the background-worker `expirations` queue. They stay unused while the matching `postgresMigration` keys are `cassandra`, except the SCIM reservations, which are used right away.
- PostgreSQL data migration `20261204120000-meetings-conversation-disable-cells`: Cells disabled on existing meeting conversations. Files already in Cells are not removed.
