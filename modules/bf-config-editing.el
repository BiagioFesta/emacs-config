;;; bf-config-editing.el --- Editing helpers -*- lexical-binding: t; -*-

;;; Commentary:

;; Tools for editing text.

;;; Code:

;; Shows the built-in undo history as a tree (SPC s u).
(use-package vundo
  :ensure t)

(provide 'bf-config-editing)
;;; bf-config-editing.el ends here
