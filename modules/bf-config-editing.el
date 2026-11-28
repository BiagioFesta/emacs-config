;;; bf-config-editing.el --- Editing helpers -*- lexical-binding: t; -*-

;;; Commentary:

;; Tools for editing text.

;;; Code:

(require 'evil)

;; Shows the built-in undo history as a tree (SPC s u).
(use-package vundo
  :ensure t)

;; Emacs 31 edits grep results in place, also those exported by embark.
;; `i' matches evil-collection's key for occur and wgrep.
(use-package grep
  :defer t
  :config
  (evil-define-key 'normal grep-mode-map "i" #'grep-change-to-grep-edit-mode))

(provide 'bf-config-editing)
;;; bf-config-editing.el ends here
