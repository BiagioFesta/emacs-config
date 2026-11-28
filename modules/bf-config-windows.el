;;; bf-config-windows.el --- Windows and workspaces -*- lexical-binding: t; -*-

;;; Commentary:

;; Where buffers appear, window helpers, and perspective workspaces.

;;; Code:

;;;; Placement

(use-package window
  :custom
  (display-buffer-alist
   '(((or (derived-mode . help-mode)
          (derived-mode . compilation-mode)
          (derived-mode . xref--xref-buffer-mode)
          (derived-mode . occur-mode)
          "\\`\\*\\(Warnings\\|Backtrace\\)\\*\\'")
      (display-buffer-reuse-window display-buffer-in-side-window)
      (side . bottom)
      (slot . 0)
      (window-height . 0.33))))
  (switch-to-buffer-obey-display-actions t)
  (window-combination-resize t)
  (quit-window-kill-buffer t))

;;;; Navigation

(use-package winner
  :hook (after-init . winner-mode))

(use-package ace-window
  :ensure t
  :bind ("M-o" . ace-window))

;;;; Workspaces

(use-package perspective
  :ensure t
  :custom
  (persp-mode-prefix-key (kbd "C-c M-p"))
  :hook (after-init . persp-mode)
  :functions consult--customize-put
  :config
  ;; Buffer switching lists only the current perspective's buffers.
  (with-eval-after-load 'consult
    (consult-customize consult-source-buffer :hidden t :default nil)
    (add-to-list 'consult-buffer-sources persp-consult-source)))

(provide 'bf-config-windows)
;;; bf-config-windows.el ends here
