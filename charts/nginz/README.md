# nginz chart

Deploys [nginz - nginx with authentication module](https://github.com/wireapp/wire-server/services/nginz).

## Configuring routes and rate limits

Routes and rate limit zones are maps. Helm merges maps, so your values only need to contain what differs from the defaults:

```yaml
nginx_conf:
  user_rate_limit_request_zones:
    one2one_conv:
      rate: 100r/s             # change one field of a default zone
    uploads_per_user:          # add a zone
      key: $rate_limited_by_zuser
      size: 12m
      rate: 2r/s
  upstreams:
    cargohold:
      assets:                  # change a default route
        specific_rate_limits:
          uploads_per_user:
            burst: 20
    brig:
      onboarding:              # turn off a default route
        enabled: false
      my-route:                # add a route
        path: /my-route$
        envs: [all]
```

If you use the `wire-server` chart, nest all of this under `nginz:`.

This applies to the `nginz` chart only. `cannon.nginx_conf` in the `wire-server` chart still uses lists.

### Routes

`upstreams.<upstream>.<route name>` defines a route to the service `<upstream>`. `extra_upstreams` has the same format, for services that have to be enabled in `enabled_extra_upstreams`.

The route name only identifies the route in your values and has no effect on `nginx.conf`. The names of default routes stay the same even if their path changes.

| Setting | Default | Meaning |
|---|---|---|
| `path` | required | Regular expression for the path, case-insensitive. It matches all paths that *start* with it, unless it ends with `$`. |
| `envs` | required | List of environments that have this route. It is active if the list contains `all` or the value of `nginx_conf.env`. |
| `enabled` | `true` | `false` turns the route off. |
| `priority` | `0` | Whole number from -1000 to 1000, see [Order of routes](#order-of-routes). |
| `versioned` | `true` | Also match the path with an API version in front, e.g. `/v5/users`. |
| `strip_version` | `false` | Remove the API version before passing the request on. |
| `disable_zauth` | `false` | Allow requests without authentication. |
| `basic_auth` | `false` | Require basic authentication, see [below](#configuring-basic_auth). |
| `oauth_scopes` | none | List of OAuth scopes that give access to the route. |
| `specific_user_rate_limit` | none | Name of a rate limit zone, see [Rate limits](#rate-limits). |
| `specific_user_rate_limit_burst` | none | Burst for `specific_user_rate_limit`. |
| `specific_rate_limits` | none | Map from the name of a rate limit zone to its settings, currently only `burst`. |
| `unlimited_requests_endpoint` | `false` | Do not apply the default rate limit. Specific rate limits still apply. |

`values.yaml` has examples for the remaining settings, such as `max_body_size`. Lists like `envs` and `oauth_scopes` are replaced, not merged.

To turn off a route, use `enabled: false` rather than `null`. If the route disappears from the defaults, Helm then reports an error instead of silently ignoring your setting.

### Order of routes

If several routes match a request, nginx uses the first one. The order of routes in the values has no effect. Within an upstream, they are sorted by:

1. `priority`, highest first
2. length of `path`, longest first
3. `path`, alphabetically

Specific paths are usually longer than general ones, so most routes do not need a `priority`. Set it if a shorter path has to win. The order matters for security, because routes can differ in their authentication settings.

The upstreams themselves are sorted alphabetically. `priority` has no effect across upstreams.

### Rate limits

`user_rate_limit_request_zones.<zone name>` defines a [`limit_req_zone`](https://nginx.org/en/docs/http/ngx_http_limit_req_module.html). All fields are required:

| Setting | Meaning |
|---|---|
| `key` | What to count by. `$rate_limited_by_zuser` counts per user, `$rate_limited_by_addr` per IP address. Both are empty for `rate_limit_exemptions` and `simulators`, and nginx does not limit requests with an empty key. |
| `size` | Shared memory for the counters, e.g. `12m` for 12 megabytes. |
| `rate` | Allowed rate, e.g. `2r/s` or `90r/m`. Each nginz pod counts on its own. |

A zone has no effect until a route refers to it in `specific_user_rate_limit` or `specific_rate_limits`. The zones `reqs_per_user` and `reqs_per_addr` always exist. Their rates are set by `rate_limit_reqs_per_user` and `rate_limit_reqs_per_addr`.

### Errors

Helm refuses to render the chart if

* routes, zones or `specific_rate_limits` are a list,
* a route has no `path` or `envs`, or a zone lacks a field. The name is probably misspelled, or the route was removed from the defaults.
* a route refers to a zone that does not exist.

### Migrating from lists

`upstreams.<upstream>`, `extra_upstreams.<upstream>`, `user_rate_limit_request_zones` and `specific_rate_limits` used to be lists. If your values contain such lists, convert them with `hack/bin/nginz-migrate-values.py` from the wire-server repository. It needs Python with PyYAML, and the `values.yaml` of the nginz chart version that your lists were copied from:

```sh
git show <old tag>:charts/nginz/values.yaml > old-defaults.yaml
hack/bin/nginz-migrate-values.py --old-defaults old-defaults.yaml my-values.yaml
```

It prints only your changes to the defaults. Replace the lists in your values with them and check the warnings. Afterwards, compare the output of `helm template` before and after. Routes and zones appear in a different order.

To convert by hand, look up the route with the same `path` in `values.yaml` and use its name:

```yaml
# before: a complete copy of all brig routes
nginx_conf:
  upstreams:
    brig:
    - path: /users
      envs: [all]
      max_body_size: 1m
    # ... more than 100 other routes

# after
nginx_conf:
  upstreams:
    brig:
      users:
        max_body_size: 1m
```

## Configuring zauth

* Public keys must match the public/private keys as used in the `brig` chart.

TODO more documentation/links

## Configuring basic_auth

See also https://nginx.org/en/docs/http/ngx_http_auth_basic_module.html

This only needs to be done when you wish to bypass normal authentication for some specific, otherwise not-exposed endpoints (e.g. `/i/users/activation-code` - see values.yaml in this chart) in test environments for performing automated end-to-end tests.

* set `nginx_conf.env` to `staging` (and ensure this environment does not have any production traffic)
* `htpasswd -cb myfile.txt myuser mypassword && cat myfile.txt` (`htpasswd` is from `httpd-tools` or `apache-utils`) generates a hashed user:password line which you can pass to the nginz chart under `nginz.secrets.basicAuth` (see also wire-server-deploy/values/wire-server/secrets.yaml )
* generate the base64 value of the original user:password (*not* of the myfile contents): `echo '<user>:<password>' | base64`
* deploy and try a request by passing a header `Authorization: Basic <base64-encoded-value>`
