---
# The directory, green-light, is the long name and `name` the short one,
# which the menu shows: Claude Code takes both, /green-light and /gl. Codex
# goes by `name` alone, $gl.
name: gl
description: The green light on a PR -- drive it to the end without asking, submitting my review on someone else's, merging ours. Use when I give it -- /gl, $gl, or "green light" -- typed or relayed by the session that started you; never on your own initiative.
argument-hint: "[PR]"
---

# Green light

I give you the green light on the PR in question, or on the one the
arguments name: drive it to the end without asking me. For someone else's
PR, the end is my review submitted, with the event your review calls for;
for ours, it is the PR merged -- marked ready first if it is a draft -- the
way the repo merges.

On the way, these need no further yes from me:

- rebasing it;
- starting its CI checks and re-running failed ones;
- comments, inline and in the main thread: replies to reviewers, and the
  text for the author;
- edits to its description;
- adding and removing labels;
- resolving conversations;
- submitting the review, or merging.

Stop and ask only where you find it really necessary: as always, common
sense prevails.
