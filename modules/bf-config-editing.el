;;; bf-config-editing.el --- Editing helpers -*- lexical-binding: t; -*-

;;; Commentary:

;; Tools for editing text.

;;; Code:

(require 'evil)

;; Shows the built-in undo history as a tree (SPC s u).
(use-package vundo
  :ensure t
  :defer t)

;; Emacs 31 hideshow folds tree-sitter blocks; evil's z keys drive it.
(use-package hideshow
  :hook (prog-mode . hs-minor-mode))

;; Grows the selection by syntax nodes, as in Doom: in visual state v
;; grows and V shrinks, so v v v from normal state selects ever larger
;; nodes.  Linewise visual stays on V from normal state.
(use-package expreg
  :ensure t
  :defer t
  :init
  (evil-define-key 'visual 'global
    "v" #'expreg-expand
    "V" #'expreg-contract))

;; s jumps to any visible text: type a few characters, pause, then press
;; the label.  It is an evil motion, so it works with operators (d s ...).
;; Modes that bind s themselves (magit, dired) keep their own key.
(use-package avy
  :ensure t
  :defer t
  :init
  (evil-define-key '(normal visual operator) 'global
    "s" #'evil-avy-goto-char-timer))

;; Emacs 31 edits grep results in place, also those exported by embark.
;; `i' matches evil-collection's key for occur and wgrep.
(use-package grep
  :defer t
  :config
  (evil-define-key 'normal grep-mode-map "i" #'grep-change-to-grep-edit-mode))

(provide 'bf-config-editing)
;;; bf-config-editing.el ends here
