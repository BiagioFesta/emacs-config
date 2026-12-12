;;; bf-config-ui.el --- Look and feel -*- lexical-binding: t; -*-

;;; Commentary:

;; Theme, fonts and mode line.

;;; Code:

(require 'bf-config-core)

;;;; Theme

(load-theme 'modus-vivendi-tinted t)

;;;; Font

(defcustom bf-config-ui-font ""
  "Default font, as a font name such as \"JetBrains Mono-14\".
An empty string keeps the Emacs default.  Set it in
`bf-config-local-preload-file'."
  :type 'string
  :group 'bf-config)

(defun bf-config-ui-set-font (font)
  "Use FONT for every graphical frame, unless FONT is empty.
A font that is not installed is reported as a warning.  A daemon has
no frame to check it against, so it uses FONT as given."
  (interactive (list (read-string "Font (e.g. JetBrains Mono-14): ")))
  (cond
   ((string-empty-p font))
   ((display-graphic-p)
    (condition-case err
        (progn
          (set-face-attribute 'default nil :font font)
          ;; Only a valid font may reach new frames: an invalid one
          ;; makes `make-frame' fail.
          (setf (alist-get 'font default-frame-alist) font))
      (error (display-warning 'bf-config
                              (format "Cannot use font %S: %s"
                                      font (error-message-string err))))))
   ((daemonp)
    (setf (alist-get 'font default-frame-alist) font))))

(bf-config-ui-set-font bf-config-ui-font)

;;;; Mode line

(use-package emacs
  :custom
  (mode-line-collapse-minor-modes t))

;;;; Navigation aids

;; Both add ~1.5 ms to every cursor movement, so they are limited to
;; buffers where line-based jumps are useful.
(use-package display-line-numbers
  :custom
  (display-line-numbers-type 'relative)
  (display-line-numbers-width-start t)
  :hook ((prog-mode text-mode conf-mode markdown-ts-view-mode) . display-line-numbers-mode))

(use-package hl-line
  :hook ((prog-mode text-mode conf-mode markdown-ts-view-mode) . hl-line-mode))

;; The theme's selection and line colours are too close to tell apart,
;; so the line highlight steps aside while a selection is shown.
(defvar-local bf-config--hl-line-paused nil
  "Non-nil when visual state turned `hl-line-mode' off in this buffer.")

(defun bf-config--hl-line-pause ()
  "Turn off `hl-line-mode' for the length of a visual selection."
  (when hl-line-mode
    (hl-line-mode -1)
    (setq bf-config--hl-line-paused t)))

(defun bf-config--hl-line-resume ()
  "Turn `hl-line-mode' back on if visual state turned it off."
  (when bf-config--hl-line-paused
    (setq bf-config--hl-line-paused nil)
    (hl-line-mode 1)))

(add-hook 'evil-visual-state-entry-hook #'bf-config--hl-line-pause)
(add-hook 'evil-visual-state-exit-hook #'bf-config--hl-line-resume)

(provide 'bf-config-ui)
;;; bf-config-ui.el ends here
