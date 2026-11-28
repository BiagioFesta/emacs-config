;;; bf-config-git.el --- Git -*- lexical-binding: t; -*-

;;; Commentary:

;; magit for git, diff-hl for change markers in buffers and dired.

;;; Code:

(use-package magit
  :ensure t
  :defer t)

(use-package diff-hl
  :ensure t
  :hook ((after-init . global-diff-hl-mode)
         (dired-mode . diff-hl-dired-mode-unless-remote)
         (magit-post-refresh . diff-hl-magit-post-refresh)))

(provide 'bf-config-git)
;;; bf-config-git.el ends here
