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
# the same line and change together. Kimi sends no plan quota, so its line
# carries no curr_s and curr_w; that script leaves out what it is not given.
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
jq -c '{
  model: {display_name: .model},
  workspace: {current_dir: .cwd},
  context_window: {
    total_input_tokens: .contextTokens,
    used_percentage: (if .contextUsage then .contextUsage * 100 else null end),
    context_window_size:
      (if (.maxContextTokens // 0) > 0 then .maxContextTokens else null end)
  }
}' | bash "$HOME/.claude/statusline-command.sh"
