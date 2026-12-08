;;; -*- lexical-binding: t -*-
;; Text processing

(transient-mark-mode 1) ; Highlight the region when the mark is active
;; (next-line) will insert a newline at the end of the buffer
;; (setq next-line-add-newlines t)
;; CUA things
(cua-mode t) ; It will make usual C-c C-v copypasting work.
(setq cua-keep-region-after-copy t) ; well, keep region after copy
;; No highlight on text typed or pasted over a selection. cua has
;; delete-selection save the replaced text to register 0, and since emacs 31
;; that also marks what replaced it, in delete-selection-replacement, until
;; point leaves it: the text M-v would insert again elsewhere, with
;; delete-selection-repeat-replace-region. Here M-v is cua-paste (init.el), so
;; the mark is noise. Register 0 still gets the replaced text.
(set-face-attribute 'delete-selection-replacement nil :inherit 'unspecified)

;; (setq drag-stuff-modifier '(meta shift))
(drag-stuff-mode t) ; move lines and regions

(require 'ars-text-processing)
;; (load "ars-text-processing.el") ;; for debugging

;; delete tralining whitespace on save
(add-to-list 'write-file-functions 'ars-delete-trailing-whitespace)

;; default grep opts
(require 'grep)
(grep-apply-setting 'grep-command "grep --color -I -nH -ir -e")

;; This influences rgrep invocations, including projectile one
(add-to-list 'grep-find-ignored-files "logs*")
(add-to-list 'grep-find-ignored-files "tmp*")
(add-to-list 'grep-find-ignored-files "tx*")
(add-to-list 'grep-find-ignored-files "xtx*")
(add-to-list 'grep-find-ignored-directories "tmp_check")
