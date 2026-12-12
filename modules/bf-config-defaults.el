;;; bf-config-defaults.el --- Built-in defaults -*- lexical-binding: t; -*-

;;; Commentary:

;; Better defaults for built-in behaviour: files, persistence, editing,
;; scrolling and mouse.

;;; Code:

(require 'bf-config-core)

;;;; Encoding

(set-language-environment "UTF-8")
;; The UTF-8 language environment also selects an input method.
(setq default-input-method nil)

;;;; Generated files

;; No backup, auto-save or lock files: they cost disk writes, and lock
;; files wake up file watchers (LSP servers, build tools).
(use-package emacs
  :custom
  (make-backup-files nil)
  (auto-save-default nil)
  (auto-save-list-file-prefix nil)
  (create-lockfiles nil)
  (bookmark-default-file (bf-config-var-file "bookmarks"))
  (multisession-directory (bf-config-var-file "multisession/"))
  (project-list-file (bf-config-var-file "projects"))
  (transient-history-file (bf-config-var-file "transient/history.el"))
  (transient-levels-file (bf-config-var-file "transient/levels.el"))
  (transient-values-file (bf-config-var-file "transient/values.el"))
  (url-configuration-directory (bf-config-var-file "url/")))

;; Set directly: tramp keeps its default when this comes from `:custom'.
(defvar tramp-persistency-file-name)
(setq tramp-persistency-file-name (bf-config-var-file "tramp"))

;;;; Persistence

(use-package savehist
  :custom
  (savehist-file (bf-config-var-file "history"))
  :hook (after-init . savehist-mode))

(use-package saveplace
  :custom
  (save-place-file (bf-config-var-file "places"))
  :hook (after-init . save-place-mode))

(use-package recentf
  :custom
  (recentf-save-file (bf-config-var-file "recentf"))
  (recentf-max-saved-items 200)
  (recentf-exclude (list (regexp-quote bf-config-var-directory)))
  ;; The cleanup stats every entry and can block on stale network mounts.
  (recentf-auto-cleanup 'never)
  :hook (after-init . recentf-mode))

(use-package autorevert
  :custom
  (global-auto-revert-non-file-buffers t)
  :hook (after-init . global-auto-revert-mode))

;;;; Editing

(defun bf-config--confirm-quit (prompt)
  "Ask PROMPT and wait for a typed yes or no, even with `use-short-answers'."
  (let ((use-short-answers nil))
    (yes-or-no-p prompt)))

(use-package emacs
  :custom
  (use-short-answers t)
  (confirm-kill-emacs #'bf-config--confirm-quit)
  (indent-tabs-mode nil)
  (require-final-newline t)
  (sentence-end-double-space nil)
  (save-interprogram-paste-before-kill t)
  (kill-do-not-save-duplicates t)
  (column-number-mode t))

(use-package delsel
  :hook (after-init . delete-selection-mode))

(use-package editorconfig
  :hook (after-init . editorconfig-mode))

(use-package so-long
  :hook (after-init . global-so-long-mode))

;;;; Scrolling and mouse

(use-package emacs
  :custom
  (scroll-conservatively 101)
  (scroll-preserve-screen-position t)
  (fast-but-imprecise-scrolling t)
  (mouse-yank-at-point t)
  (context-menu-mode t))

(use-package pixel-scroll
  :hook (after-init . pixel-scroll-precision-mode))

(provide 'bf-config-defaults)
;;; bf-config-defaults.el ends here
