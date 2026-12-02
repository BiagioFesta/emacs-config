;;; bf-config-windows.el --- Windows and workspaces -*- lexical-binding: t; -*-

;;; Commentary:

;; Where buffers appear, popups, window helpers, and perspective
;; workspaces.

;;; Code:

;;;; Placement

(use-package window
  :custom
  (switch-to-buffer-obey-display-actions t)
  (window-combination-resize t)
  (quit-window-kill-buffer t))

;;;; Popups

(defun bf-config--popup-mode-p (buffer)
  "Return non-nil if BUFFER's major mode makes it a popup."
  (provided-mode-derived-p (buffer-local-value 'major-mode buffer)
                           '(help-mode compilation-mode
                             xref--xref-buffer-mode occur-mode)))

;; popper shows these buffers in a bottom side window, without selecting
;; it, and can hide, cycle and promote them.
(use-package popper
  :ensure t
  :hook (after-init . popper-mode)
  :bind (("C-`" . popper-toggle)
         ("M-`" . popper-cycle)
         ("C-M-`" . popper-toggle-type))
  :custom
  (popper-reference-buffers
   '(bf-config--popup-mode-p
     ;; vterm displays its buffer before turning on `vterm-mode'.
     "\\`\\*vterm"
     "\\`\\*\\(Warnings\\|Backtrace\\)\\*\\'"))
  (popper-display-function #'popper-display-popup-at-bottom)
  (popper-group-function #'popper-group-by-perspective)
  :config
  ;; Promoting and demoting go through `quit-window', which would kill
  ;; the buffer because of `quit-window-kill-buffer'.
  (defun bf-config--popper-keep-buffer (fn &rest args)
    "Call FN with ARGS without killing the buffer that changes status."
    (let ((quit-window-kill-buffer nil))
      (apply fn args)))
  (advice-add 'popper-raise-popup :around #'bf-config--popper-keep-buffer)
  (advice-add 'popper-lower-to-popup :around #'bf-config--popper-keep-buffer))

;;;; Navigation

(use-package winner
  :hook (after-init . winner-mode))

(use-package ace-window
  :ensure t
  :bind ("M-o" . ace-window)
  :custom
  (aw-keys '(?a ?s ?d ?f ?g ?h ?j ?k ?l)))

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
