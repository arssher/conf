;;; -*- lexical-binding: t -*-
;; Markdown extras: wrapped tables in the read-only view, the way back out of
;; it, and imenu.

;; markdown-table-wrap-pretty-mode draws each table wrapped to the window, see
;; lang.el.  Turned on from an idle timer rather than from the view's hook
;; directly, because in the hook the width it wraps to comes out wrong:
;; window-max-chars-per-line subtracts the line-number column, and
;; line-number-display-width reads 0 until the window has been redisplayed in
;; the new major mode.  Measured in a 120-column frame: drawn 132 wide from
;; the hook, against 127 available once the numbers showed, and
;; visual-line-mode broke every row of it.  An idle timer runs after that
;; redisplay.  The package redraws on resize, which would correct it, but
;; nothing resizes the window when the view comes up.
(defun ars-markdown-ts-wrap-tables ()
  "Turn on `markdown-table-wrap-pretty-mode' once the window has been drawn.
Meant for `markdown-ts-view-mode-hook'."
  (let ((buffer (current-buffer)))
    (run-with-idle-timer
     0 nil
     (lambda ()
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           ;; Unless the view was already left again.
           (when (eq major-mode 'markdown-ts-view-mode)
             (markdown-table-wrap-pretty-mode 1))))))))

;; markdown-ts-view-mode is a major mode with no way back: its only exit is the
;; q it inherits from special-mode-map, which buries the buffer rather than
;; returning you to editing.  Calling markdown-ts-mode by hand gets the mode
;; line right and nothing else -- it would leave the buffer holding whatever
;; the view added to the text, the final newline its pre-init hook inserts
;; when the file lacks one, and still read-only, buffer-read-only being a
;; permanent local that starting another major mode does not kill.
(defun ars-markdown-ts-edit ()
  "Leave `markdown-ts-view-mode' for `markdown-ts-mode' and allow editing."
  (interactive)
  (if (and buffer-file-name
           (file-exists-p buffer-file-name)
           ;; Edits that predate the view, which re-reading would throw away.
           (not (buffer-modified-p)))
      ;; Re-reading the file is the whole job, and undoes the whole visit:
      ;; the text is the file's again, normal-mode picks markdown-ts-mode back
      ;; out of auto-mode-alist, and after-find-file restores buffer-read-only
      ;; from the file's own permissions, so a write-protected file stays
      ;; protected rather than being quietly unlocked by a trip through the
      ;; view.
      (revert-buffer t t)
    ;; Nothing safe to re-read.  Switch by hand and keep the text as it is;
    ;; recompute read-only the way after-find-file would.
    (markdown-ts-mode)
    (read-only-mode (if (and buffer-file-name
                             (not (file-writable-p buffer-file-name)))
                        1 -1))))

;; Two imenu irritations, both imenu's own defaults rather than anything
;; markdown-ts does, and both settled here buffer-locally so that C, go and the
;; rest keep the behaviour they have.
;;
;; markdown-ts files its index under two categories, Headings and Code Blocks,
;; so imenu asks which category before it asks which heading. It goes on asking
;; in a file with no code blocks at all: an empty category is dropped, but a
;; lone surviving one is still nested, nesting being structural. Giving
;; headings the nil category hoists them to the top level, where a document's
;; table of contents belongs, and leaves Code Blocks a submenu underneath.
;;
;; The *Rescan* entry is the other half. imenu adds it precisely when
;; imenu-auto-rescan is nil -- the last form of imenu--make-index-alist is that
;; cons -- and picking it rebuilds the index and asks again, which reads as
;; doing nothing. Rebuilding every time is not worth avoiding on documents this
;; size, so take that and lose the entry.
(defun ars-markdown-ts-setup-imenu ()
  "Put headings at the top level of imenu, and drop its *Rescan* entry.
For both `markdown-ts-mode-hook' and `markdown-ts-view-mode-hook': the
view mode is a parent of the other only by `derived-mode-add-parents',
which `derived-mode-p' honours but `run-mode-hooks' does not, so neither
hook fires the other.  Running twice is harmless -- the hoist no longer
matches once it has been done."
  (setq-local imenu-auto-rescan t)
  ;; Matched by name, so an upstream rename costs us the hoist and nothing
  ;; else: the mapcar stops matching and imenu goes back to its nested menu.
  (setq-local treesit-simple-imenu-settings
              (mapcar (lambda (setting)
                        (if (equal (car setting) "Headings")
                            (cons nil (cdr setting))
                          setting))
                      treesit-simple-imenu-settings)))

;; RET in a list makes the next item. markdown-ts-mode's own RET,
;; markdown-ts-newline, continues the current item instead: it indents the new
;; line to the item's text, so a fresh line lands under the text rather than
;; under the marker, and only a second RET leaves the list. Its new-item
;; command is on M-RET; this puts it on RET, and init.el moves the
;; continuation to M-RET in its place.
;;
;; Two lines go to markdown-ts-newline even in a list, because new-item does
;; the wrong thing on them. A blank one, typically the continuation indent left
;; by M-RET, where new-item would put an empty item above; markdown-ts-newline
;; ends the list there, the only way the grammar knows. And an item with
;; nothing after its marker, where new-item would only stack a second empty
;; item: RET there removes the marker and leaves the list, as most editors do.
;; That one is matched by text and first, since the grammar does not see a
;; bare marker as a list item at all. A task item's next item gets an empty
;; box of its own, which new-item leaves out.
(defun ars-markdown-ts-return ()
  "Start the next list item, or end the list on an empty one.
Outside a list, and on a blank line inside one, do what
`markdown-ts-newline' does."
  (interactive)
  (cond
   ((save-excursion
      (beginning-of-line)
      ;; Quote prefix, marker, an optional task box, nothing else.
      (looking-at "\\([> \t]*\\)\\(?:[-*+]\\|[0-9]+[.)]\\)\\(?:[ \t]+\\[[ xX]\\]\\)?[ \t]*$"))
    (replace-match "\\1" t nil)
    (delete-horizontal-space))
   ((not (markdown-ts--list-item-at-point))
    (markdown-ts-newline))
   ((save-excursion (beginning-of-line) (looking-at-p "[> \t]*$"))
    (markdown-ts-newline))
   (t
    (let ((task (save-excursion
                  (beginning-of-line)
                  (looking-at-p "[> \t]*\\(?:[-*+]\\|[0-9]+[.)]\\)[ \t]+\\[[ xX]\\]"))))
      (markdown-ts-insert-list-item)
      (when (and task (not (looking-at-p "[ \t]*\\[[ xX]\\]")))
        (insert "[ ] "))))))

;; An edit can change what the lines above it are, and Emacs recolours only
;; the edited lines. The case that shows: a line of just "-" under a paragraph
;; makes that paragraph a heading (a setext h2), drawn bold; once the "-" grows
;; into "- item" the paragraph is a paragraph again, but nobody recoloured it,
;; so the heading face stayed until C-x x f. jit-lock asks the functions on
;; jit-lock-after-change-extend-region-functions how far back to recolour after
;; a change; this one says: to the start of the paragraph, the blank line
;; before it. Paragraphs are short, so the extra work is nothing.
(defvar jit-lock-start)
(defvar jit-lock-end)

(defun ars-markdown-ts-extend-to-paragraph (beg _end _old-len)
  "Extend jit-lock's after-change region back to the paragraph's start.
For `jit-lock-after-change-extend-region-functions'."
  (save-excursion
    (goto-char beg)
    (forward-line 0)
    (let ((start (if (re-search-backward "^[ \t]*$" nil t)
                     (point)
                   (point-min))))
      (when (< start jit-lock-start)
        (setq jit-lock-start start)))))

(defun ars-markdown-ts-setup-refontify ()
  "Recolour the whole paragraph around each edit.  For `markdown-ts-mode-hook'."
  (add-hook 'jit-lock-after-change-extend-region-functions
            #'ars-markdown-ts-extend-to-paragraph nil t))

;; markdown-ts-view-mode hides markup but keeps the file's line breaks, so a
;; paragraph wrapped by its raw length reads ragged once its links' URLs are
;; hidden.  Markdown reads a line break inside a paragraph as a space; this
;; shows each such break as one, and visual-line-mode, on everywhere
;; (visual.el), then wraps the paragraph at the window's edge.  Display only,
;; an overlay per break.  Hard breaks -- a trailing backslash or two spaces --
;; keep their lines, as do paragraphs in block quotes, whose lines open with >.
(declare-function treesit-parent-until "treesit")

(defun ars-markdown-ts-join-soft-breaks ()
  "Show soft line breaks inside paragraphs as spaces.
For `markdown-ts-view-mode-hook'."
  (remove-overlays (point-min) (point-max) 'ars-soft-break t)
  (save-excursion
    (dolist (node (treesit-query-capture 'markdown '((paragraph) @p) nil nil t))
      (unless (treesit-parent-until node "\\`block_quote\\'")
        (let ((end (treesit-node-end node)))
          (goto-char (treesit-node-start node))
          (while (re-search-forward "\n[ \t]*" end t)
            (let ((beg (match-beginning 0)))
              (unless (or (>= (match-end 0) end)
                          (eq (char-before beg) ?\\)
                          (string-suffix-p
                           "  " (buffer-substring (max (point-min) (- beg 2)) beg)))
                (let ((ov (make-overlay beg (match-end 0))))
                  (overlay-put ov 'ars-soft-break t)
                  (overlay-put ov 'evaporate t)
                  (overlay-put ov 'display " ")))))))))
  (add-hook 'change-major-mode-hook
            (lambda ()
              (remove-overlays (point-min) (point-max) 'ars-soft-break t))
            nil t))

;; A bare URL in the text, one written without link syntax, opened a mail
;; to it rather than the page: markdown-ts--fontify-bare-uri meant to give the
;; mailto: prefix to bare email addresses alone, but tests the match's buffer
;; position against 0, which it never is, so every bare URL got one too, and
;; following it called url-mail-command.  Emacs bug#81703; fixed on master in
;; 5919ac3fac, not in the emacs-31 branch, so 31.1 has it.  This strips the
;; prefix again where what follows it is a URL, which a real mailto: target
;; never is; drop it once the Emacs here has the fix.
(defvar markdown-ts--bare-url-regexp)

(defun ars-markdown-ts-unmail-bare-url (args)
  "Drop a mailto: wrongly put before a bare URL in ARGS.
For `:filter-args' advice on `markdown-ts--make-link-button'."
  (pcase-let ((`(,beg ,end ,url) args))
    (if (and (stringp url)
             (string-prefix-p "mailto:" url)
             (string-match-p (concat "\\`" markdown-ts--bare-url-regexp)
                             (substring url (length "mailto:"))))
        (list beg end (substring url (length "mailto:")))
      args)))

(advice-add 'markdown-ts--make-link-button
            :filter-args #'ars-markdown-ts-unmail-bare-url)

(message "ars-markdown loaded")
(provide 'ars-markdown)
