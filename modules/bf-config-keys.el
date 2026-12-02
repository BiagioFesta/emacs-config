;;; bf-config-keys.el --- Keybindings -*- lexical-binding: t; -*-

;;; Commentary:

;; Vim emulation with evil and evil-collection, and which-key to
;; discover bindings.  The SPC leader is in bf-config-leader.el.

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
  :custom
  (evil-split-window-below t)
  (evil-vsplit-window-right t)
  :hook (evil-jumps-post-jump . recenter)
  :config
  (evil-mode 1))

(use-package evil-collection
  :ensure t
  :after evil
  :init
  ;; SPC is the leader everywhere, also in modes evil-collection covers.
  (setq evil-collection-key-blacklist '("SPC"))
  :config
  (evil-collection-init))

(provide 'bf-config-keys)
;;; bf-config-keys.el ends here
