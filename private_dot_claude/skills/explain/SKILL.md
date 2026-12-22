---
# The directory, explain, is the long name and `name` the short one, which
# the menu shows: Claude Code takes both, /explain and /xp. Codex goes by
# `name` alone, $xp, and reads agents/openai.yaml beside this file.
name: xp
description: Explain something to me -- new to me, or a side topic that caught my interest, not necessarily about the last message. Started by hand -- /xp or /explain in Claude Code, $xp in Codex -- followed by what to explain.
argument-hint: "<what to explain>"
disable-model-invocation: true
---

# Explain

Explain to me what the arguments name. It may be new to me, or a side
thing that caught my interest; it needn't relate to your last message, or
to this conversation at all. Start from what I likely know, open with the
gist, then go as deep as the subject deserves: what it is, how it works,
why it is so, and how it connects to what we are doing, if it does. Add
examples where they help. Check facts you aren't sure of, and give sources.
