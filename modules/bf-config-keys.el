;;; bf-config-keys.el --- Keybindings -*- lexical-binding: t; -*-

;;; Commentary:

;; Vim emulation with evil and evil-collection, SPC as leader key in
;; normal and visual states, and which-key to discover bindings.

;;; Code:

(use-package which-key
  :hook (after-init . which-key-mode))

;; TODO: drop the pin once NonGNU ELPA ships an evil release newer
;; than 1.15.0 (March 2024), which is older than Emacs 30 and 31.
(add-to-list 'package-pinned-packages '(evil . "melpa"))

(use-package evil
  :ensure t
  :demand t
  :init
  ;; Read when evil is loaded.  evil-collection provides the bindings
  ;; that `evil-want-keybinding' would otherwise add.
  (setq evil-want-keybinding nil
        evil-want-C-u-scroll t
        evil-want-Y-yank-to-eol t
        evil-undo-system 'undo-redo)
  :config
  (evil-set-leader '(normal visual) (kbd "SPC"))
  ;; C-u scrolls, so the universal argument moves to the leader.
  (evil-define-key '(normal visual) 'global (kbd "<leader>u") #'universal-argument)
  (evil-mode 1))

(use-package evil-collection
  :ensure t
  :after evil
  :config
  (evil-collection-init))

(provide 'bf-config-keys)
;;; bf-config-keys.el ends here
