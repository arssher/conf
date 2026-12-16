---
# The directory, nc, is the short name and `name` the long one: Claude Code
# takes both, /nc and /noclue. Codex goes by `name` alone, $noclue, and
# reads agents/openai.yaml beside this file.
name: noclue
description: Re-explain your previous message, which I couldn't follow -- it assumed context I lack, or it is just unclear. Started by hand -- /noclue or /nc in Claude Code, $noclue in Codex -- followed by the concepts or phrases that lost me, if any.
argument-hint: "[unclear concepts or phrases]"
disable-model-invocation: true
---

# No clue

I couldn't follow your previous message: it assumed context I don't
have, or it is simply unclear. Explain it again so that I can follow it
from what I know. So elaborate it in more detail, and/or try simpler
(but complete) explanation, whatever you find more suitable. Add
example(s), if that's appropriate and helps. Skill arguments optionally
list particularly unknown / confusing to me concepts / phrases.
