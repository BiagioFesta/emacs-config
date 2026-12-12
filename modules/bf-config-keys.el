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

;;;; Scrolling

(use-package scroll-on-jump
  :ensure t
  :defer t
  :custom
  (scroll-on-jump-duration 0.1))

(defun bf-config--scroll-centred (scroll)
  "Run the SCROLL command animated, then put the cursor mid-window."
  (call-interactively (scroll-on-jump-with-scroll-interactive scroll))
  (move-to-window-line nil))

(defun bf-config-scroll-down ()
  "Scroll down half a page; the cursor lands mid-window."
  (interactive)
  (bf-config--scroll-centred #'evil-scroll-down))

(defun bf-config-scroll-up ()
  "Scroll up half a page; the cursor lands mid-window."
  (interactive)
  (bf-config--scroll-centred #'evil-scroll-up))

(dolist (cmd '(bf-config-scroll-down bf-config-scroll-up))
  (evil-set-command-properties cmd :repeat nil :keep-visual t))

(evil-define-key '(normal motion) 'global
  (kbd "C-d") #'bf-config-scroll-down
  (kbd "C-u") #'bf-config-scroll-up
  "+" #'bf-config-scroll-down
  "_" #'bf-config-scroll-up)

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
