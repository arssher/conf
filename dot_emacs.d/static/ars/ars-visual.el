;;; -*- lexical-binding: t -*-
;; functions for adding window on right or below
(defun my-split-root-window (size direction)
  (split-window (frame-root-window)
                (and size (prefix-numeric-value size))
                direction))
(defun my-split-root-window-below (&optional size)
  (interactive "P")
  (my-split-root-window size 'below))
(defun my-split-root-window-right (&optional size)
  (interactive "P")
  (my-split-root-window size 'right))

;; http://stackoverflow.com/questions/13316494/how-to-follow-the-end-of-messages-buffer-in-emacs
(defun tail-f-msgs ()
  "Go to the end of Messages buffer in all windows."
  (let ((msg-window (get-buffer-window "*Messages*")))
    (if msg-window
        (with-current-buffer (window-buffer msg-window)
          (set-window-point msg-window (point-max))))))
(defun tail-messages-enable()
  "Always tail *Messages* buffer"
  (interactive)
  (add-hook 'post-command-hook 'tail-f-msgs))
(defun tail-messages-disable()
  "Disable tailing *Messages* buffer"
  (interactive)
  (remove-hook 'post-command-hook 'tail-f-msgs))

(defun my-scroll-up-one ()
  "Scroll up 1 line and move cursor to the last visible line"
  (interactive)
  (scroll-up 1)
  (move-to-window-line -1)
  )

(defun my-scroll-down-one ()
  "Scroll up 1 line and move cursor to the last visible line"
  (interactive)
  (scroll-down 1)
  (move-to-window-line 0)
  )

(defun ars-frame-fullscreen ()
  "Make selected frame fullscreen"
  (interactive)
  (let ((fullscreen (frame-parameter nil 'fullscreen)))
    (modify-frame-parameters
     nil `((fullscreen . fullboth) (fullscreen-restore . ,fullscreen)))))

(defun ars-frame-maximized ()
  "Make selected frame maximized.

If the frame is in fullscreen state, don't change its state, but
set the frame's `fullscreen-restore' parameter to `maximized', so
the frame will be maximized after disabling fullscreen state."
  (interactive)
  (let ((fullscreen (frame-parameter nil 'fullscreen)))
    (cond
     ((memq fullscreen '(fullscreen fullboth))
      (set-frame-parameter nil 'fullscreen-restore 'maximized))
     (t
      (set-frame-parameter nil 'fullscreen 'maximized)))))

(defvar ars-current-theme "dark" "light or dark")

;; Font height for the dark theme, in 1/10 pt. Was 160 on macOS and 140 here,
;; the same number rendering smaller there than under X; linux has since come
;; up to 160 as well, by preference rather than to match.
(defvar ars-dark-font-height 160
  "Default face :height for the dark theme, in 1/10 pt")

(defun ars-toggle-theme (&optional theme)
  "Switch between light and dark theme, or set given one"
  (interactive)
  (let
      ((new-theme (if theme theme
		    (cond ((string= ars-current-theme "dark") "light")
			  (t "dark"))
		    )))
    (cond ((string= new-theme "dark")
	   (load-theme 'wombat-modified t)
	   (set-face-attribute 'default nil :height ars-dark-font-height)
	   (setq ars-current-theme "dark")
	   )
	  ((string= new-theme "light")
	   ;; I've experimented with 'eink' theme, but this seems better
	   (load-theme 'adwaita t)
	   (set-face-attribute 'default nil :height 250)
	   (setq ars-current-theme "light")))
   )
)

(require 'seq)

(defvar ars-default-fonts '("Ubuntu Mono derivative Math" "Ubuntu Mono")
  "Default face fonts, best first: the first one installed is used")

(defun ars-apply-default-font (&optional frame)
  "Set the default face to the first of `ars-default-fonts' this machine has.
Does nothing when it has none: macOS ships no Ubuntu Mono until the
font-ubuntu-mono cask is installed, and naming a font that is not there makes
every new graphical frame complain.

Ubuntu Mono derivative Math is Ubuntu Mono with the maths symbols it lacks,
built by a chezmoi script (readme.txt there).  Without it those symbols come
from wider fonts, and tables with them drift.

`find-font' needs a live display to answer and returns nil for everything
without one -- even for fonts that are installed -- so this cannot simply be
checked once at startup: a daemon has no display until a client frame turns
up.  Hence the `after-make-frame-functions' hook in visual.el, and the FRAME
argument here.

`fixed-pitch' gets the same family.  Its stock \"Monospace\" is Menlo on
macOS, wider than Ubuntu Mono, so code in markdown -- spans, blocks, tables
-- came out wider than the text around it, and the borders of a wrapped
table drifted on every line with a code span."
  (let ((font (and (display-graphic-p frame)
		   (seq-find (lambda (name) (find-font (font-spec :name name) frame))
			     ars-default-fonts))))
    (when font
      ;; t for the frames yet to be made, FRAME for the one in hand
      (set-face-attribute 'default t :font font)
      (set-face-attribute 'default frame :font font)
      (set-face-attribute 'fixed-pitch t :family font)
      (set-face-attribute 'fixed-pitch frame :family font))))

(provide 'ars-visual)
