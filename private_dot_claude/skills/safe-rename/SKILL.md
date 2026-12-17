---
name: safe-rename
description: Edit a file other sessions may edit at the same moment -- a shared board, log or notes file -- without losing their changes, through a temporary file and an atomic rename, checked before and after. Use for every edit of such a file.
---

# Safe rename

For a file that other sessions may change while you do:

1. Read it fresh, right before the edit.
2. Write its whole new content to `<file>.<your id>` in the same directory,
   so that the rename stays on one filesystem and is atomic. Your id is the
   first 8 characters of `$CLAUDE_CODE_SESSION_ID`, or in Codex of
   `$CODEX_SESSION_ID`.
3. Check that the file is still as you read it; if not, someone wrote
   meanwhile: delete your temporary file and start again from step 1.
4. `mv` the temporary file over the file.
5. Read the file again: your change must be in. If it isn't, someone's
   rename came right after yours: start again from step 1.

A file that doesn't exist yet is created the same way, step 3 then checking
that it still doesn't.
