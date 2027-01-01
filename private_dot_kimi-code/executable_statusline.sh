#!/bin/bash
# Kimi Code status line: the Claude Code one, fed Kimi's payload.
#
# Kimi runs `command` from [status_line] in ~/.kimi-code/tui.toml through
# sh -c, pipes a JSON snapshot to it, and shows the first line it prints.
# The command gets 300 ms, then is killed and the built-in line comes back;
# it runs at most once a second. modify_tui.toml beside this sets the key.
#
# Rather than a second renderer, this reshapes the snapshot into the fields
# ~/.claude/statusline-command.sh reads and hands it over, so both agents show
# the same line and change together.
#
# The snapshot, from statusLinePayload() in Kimi Code 2.11's bundle -- it is
# not documented beyond "model, cwd, git, usage, mode":
#   model             display name
#   cwd               session working directory
#   gitBranch         null outside a repository; the Claude script asks git
#   permissionMode, planMode, sessionId, version
#   contextTokens     tokens in the context
#   maxContextTokens  window size, 0 when no model is configured
#   contextUsage      contextTokens / maxContextTokens, a fraction
#
# The snapshot carries no plan quota, so that comes from where /usage gets it:
# GET <base_url>/usages with the OAuth access token, answering with
# usages.limit_5h, limit_7d and limit_month_total / limit_month_code, each a
# used_ratio and a reset_time; which of them appear depends on the plan.
# 5h shows as curr_s, 7d as curr_w, and the monthly pair as curr_m, the higher
# of the two, being the one closer to running out.
#
# A request cannot fit in 300 ms, so the line shows a cached answer, and a
# background job refreshes it at most once a minute -- with its stdio off the
# pipe, so Kimi does not wait for it. It uses the token only while unexpired
# and never refreshes it, which is Kimi's job: a refresh here would rotate the
# refresh token from under Kimi. Kimi keeps it fresh while in use; when idle,
# the cache ages, and a window whose reset_time has passed since shows 0
# rather than the stale figure. Without the token file -- another storage
# backend, or logged out -- the quota just drops out of the line.
input=$(cat)

kimi_home=${KIMI_CODE_HOME:-$HOME/.kimi-code}
cache_dir=${XDG_CACHE_HOME:-$HOME/.cache}/kimi-statusline
usage_file=$cache_dir/usage.json

refresh_usage() {
  local cred base tmp
  cred=$(ls -t "$kimi_home"/credentials/*.json 2>/dev/null | head -n 1)
  [ -n "$cred" ] || return
  jq -e '.expires_at > now' "$cred" >/dev/null 2>&1 || return
  # The managed provider's base_url, as the login wrote it -- api.kimi.ai or
  # api.kimi.com depending on the region.
  base=$(awk '/^\[/ { in_managed = ($0 == "[providers.\"managed:kimi-code\"]") }
              in_managed && /^base_url = / { gsub(/^base_url = "|"$/, ""); print; exit }' \
           "$kimi_home/config.toml")
  [ -n "$base" ] || return
  tmp=$(mktemp "$cache_dir/usage.XXXXXX") || return
  # The header goes to curl on stdin, keeping the token out of ps.
  if jq -r '"header = \"Authorization: Bearer \(.access_token)\""' "$cred" |
       curl -sf --max-time 5 -K - -H 'Accept: application/json' \
         "${base%/}/usages" >"$tmp" &&
     jq -e '.usages | type == "object"' "$tmp" >/dev/null 2>&1; then
    mv "$tmp" "$usage_file"
  else
    rm -f "$tmp"
  fi
}

# The stamp marks the last refresh started, so a failing one is not retried
# on every render either.
mkdir -p "$cache_dir"
stamp=$cache_dir/stamp
if [ -z "$(find "$stamp" -mmin -1 2>/dev/null)" ]; then
  touch "$stamp"
  refresh_usage </dev/null >/dev/null 2>&1 &
fi

usage=$(cat "$usage_file" 2>/dev/null)
[ -n "$usage" ] || usage=null

jq -c --argjson u "$usage" '
  # Each guarded, so that a field in a shape not seen yet drops one number
  # rather than the whole line.
  def reset_passed(e):
    (try (e.reset_time | sub("\\.[0-9]+Z$"; "Z") | fromdate) catch null) as $t
    | $t != null and $t < now;
  def pct(e):
    ((e | objects | .used_ratio | tonumber?) // null) as $r
    | if $r == null then null elif reset_passed(e) then 0 else $r * 100 end;
  (($u | objects | .usages | objects) // {}) as $q
  | {
    model: {display_name: .model},
    workspace: {current_dir: .cwd},
    context_window: {
      total_input_tokens: .contextTokens,
      used_percentage: (if .contextUsage then .contextUsage * 100 else null end),
      context_window_size:
        (if (.maxContextTokens // 0) > 0 then .maxContextTokens else null end)
    },
    rate_limits: {
      five_hour: {used_percentage: pct($q.limit_5h)},
      seven_day: {used_percentage: pct($q.limit_7d)},
      month: {used_percentage:
        ([pct($q.limit_month_total), pct($q.limit_month_code)]
         | map(select(. != null)) | max)}
    }
  }' <<<"$input" | bash "$HOME/.claude/statusline-command.sh"
