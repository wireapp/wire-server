{{/* vim: set filetype=mustache: */}}
{{/*
Expand the name of the chart.
*/}}
{{- define "nginz.name" -}}
{{- default .Chart.Name .Values.nameOverride | trunc 63 | trimSuffix "-" -}}
{{- end -}}

{{/*
Create a default fully qualified app name.
We truncate at 63 chars because some Kubernetes name fields are limited to this (by the DNS naming spec).
*/}}
{{- define "nginz.fullname" -}}
{{- $name := default .Chart.Name .Values.nameOverride -}}
{{- printf "%s-%s" .Release.Name $name | trunc 63 | trimSuffix "-" -}}
{{- end -}}

{{/*
Fails if a value is not a map. These values used to be lists.
*/}}
{{- define "nginz.requireMap" -}}
    {{- if not (kindIs "map" .value) }}
        {{- fail (printf "nginz: '%s' must be a map, but is a %s. Lists are not supported anymore. See 'Migrating from lists' in charts/nginz/README.md." .name (kindOf .value | replace "slice" "list")) }}
    {{- end }}
{{- end -}}

{{/*
Takes the root context and renders the 'limit_req_zone' directives.
*/}}
{{- define "nginz.rateLimitZones" -}}
    {{- $zones := .Values.nginx_conf.user_rate_limit_request_zones }}
    {{- include "nginz.requireMap" (dict "name" "nginx_conf.user_rate_limit_request_zones" "value" $zones) }}
    {{- range $name, $zone := $zones }}
        {{- $at := printf "nginx_conf.user_rate_limit_request_zones.%s" $name }}
        {{- include "nginz.requireMap" (dict "name" $at "value" $zone) }}
        {{- range $field := list "key" "size" "rate" }}
            {{- if not (get $zone $field) }}
                {{- fail (printf "nginz: '%s' has no '%s'. Is the name of the zone correct?" $at $field) }}
            {{- end }}
        {{- end }}
  limit_req_zone {{ $zone.key }} zone={{ $name }}:{{ $zone.size }} rate={{ $zone.rate }};
    {{- end }}
{{- end -}}

{{/*
Takes the root context, the name of an upstream and its map of routes. Returns
'{"routes": [...]}' with the enabled routes in the order in which nginx has to try them:
highest priority first, then longest path, then alphabetically.
*/}}
{{- define "nginz.sortedRoutes" -}}
    {{- $zones := .root.Values.nginx_conf.user_rate_limit_request_zones }}
    {{- $builtinZones := list "reqs_per_user" "reqs_per_addr" }}
    {{- $bySortKey := dict }}
    {{- range $name, $route := .routes }}
        {{- $at := printf "%s.%s" $.name $name }}
        {{- include "nginz.requireMap" (dict "name" $at "value" $route) }}
        {{- range $field := list "path" "envs" }}
            {{- if not (hasKey $route $field) }}
                {{- fail (printf "nginz: '%s' has no '%s'. Is the name of the route correct?" $at $field) }}
            {{- end }}
        {{- end }}
        {{- $limits := default dict $route.specific_rate_limits }}
        {{- include "nginz.requireMap" (dict "name" (printf "%s.specific_rate_limits" $at) "value" $limits) }}
        {{- $usedZones := keys $limits }}
        {{- with $route.specific_user_rate_limit }}
            {{- $usedZones = append $usedZones . }}
        {{- end }}
        {{- range $zone := $usedZones }}
            {{- if not (or (has $zone $builtinZones) (hasKey $zones $zone)) }}
                {{- fail (printf "nginz: '%s' uses the rate limit zone '%s', which is not defined in 'nginx_conf.user_rate_limit_request_zones'." $at $zone) }}
            {{- end }}
        {{- end }}
        {{- $priority := int (default 0 $route.priority) }}
        {{- if or (lt $priority -1000) (gt $priority 1000) }}
            {{- fail (printf "nginz: the 'priority' of '%s' must be between -1000 and 1000." $at) }}
        {{- end }}
        {{- if ne (toString $route.enabled) "false" }}
            {{- $sortKey := printf "%04d %05d %s %s" (sub 1000 $priority) (sub 99999 (len $route.path)) $route.path $name }}
            {{- $_ := set $bySortKey $sortKey $route }}
        {{- end }}
    {{- end }}
    {{- $sorted := list }}
    {{- range $sortKey := keys $bySortKey | sortAlpha }}
        {{- $sorted = append $sorted (get $bySortKey $sortKey) }}
    {{- end }}
    {{- toJson (dict "routes" $sorted) }}
{{- end -}}

{{/*
Takes no parameters and returns a merged map of upstreams ('upstreams' and 'extra_upstreams')
that should be configured. The routes of each upstream are a sorted list.
*/}}
{{- define "valid_upstreams" -}}
    {{- range $group := list "upstreams" "extra_upstreams" }}
        {{- range $name, $routes := get $.Values.nginx_conf $group }}
            {{- include "nginz.requireMap" (dict "name" (printf "nginx_conf.%s.%s" $group $name) "value" $routes) }}
        {{- end }}
    {{- end }}
    {{- range $e := $.Values.nginx_conf.ignored_upstreams }}
        {{- if not (hasKey $.Values.nginx_conf.upstreams $e) }}
            {{- fail (print "Upstream '" $e "' does not exist in 'upstreams'!") }}
        {{- end }}
    {{- end }}
    {{- range $e := $.Values.nginx_conf.enabled_extra_upstreams }}
        {{- if not (hasKey $.Values.nginx_conf.extra_upstreams $e) }}
            {{- fail (print "Upstream '" $e "' does not exist in 'extra_upstreams'!") }}
        {{- end }}
    {{- end }}

    {{- $validUpstreams := dict }}
    {{- range $name, $routes := $.Values.nginx_conf.upstreams }}
        {{- if not (has $name $.Values.nginx_conf.ignored_upstreams) }}
            {{- $sorted := include "nginz.sortedRoutes" (dict "root" $ "name" (printf "nginx_conf.upstreams.%s" $name) "routes" $routes) | fromJson }}
            {{- $_ := set $validUpstreams $name $sorted.routes }}
        {{- end }}
    {{- end }}
    {{- range $name := $.Values.nginx_conf.enabled_extra_upstreams }}
        {{- $routes := get $.Values.nginx_conf.extra_upstreams $name }}
        {{- $sorted := include "nginz.sortedRoutes" (dict "root" $ "name" (printf "nginx_conf.extra_upstreams.%s" $name) "routes" $routes) | fromJson }}
        {{- $_ := set $validUpstreams $name $sorted.routes }}
    {{- end }}

    {{- toJson $validUpstreams}}
{{- end -}}

{{/* Allow KubeVersion to be overridden. */}}
{{- define "kubeVersion" -}}
  {{- default .Capabilities.KubeVersion.Version .Values.kubeVersionOverride -}}
{{- end -}}

{{- define "includeSecurityContext" -}}
  {{- (semverCompare ">= 1.24-0" (include "kubeVersion" .)) -}}
{{- end -}}
