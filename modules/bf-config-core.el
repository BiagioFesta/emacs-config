;;; bf-config-core.el --- Core definitions -*- lexical-binding: t; -*-

;;; Commentary:

;; Definitions shared by every other module.

;;; Code:

(defvar bf-config-var-directory)        ; early-init.el

;;;; Group

(defgroup bf-config nil
  "Biagio's Emacs configuration."
  :group 'emacs
  :prefix "bf-config-")

;;;; Platform

(defconst bf-config-darwin-p (eq system-type 'darwin)
  "Non-nil when running on macOS.")

(defconst bf-config-linux-p (eq system-type 'gnu/linux)
  "Non-nil when running on GNU/Linux.")

(defconst bf-config-windows-p (memq system-type '(windows-nt cygwin))
  "Non-nil when running on Microsoft Windows.")

;;;; Paths

(defun bf-config-var-file (name)
  "Return the absolute file name of NAME inside `bf-config-var-directory'."
  (expand-file-name name bf-config-var-directory))

(defconst bf-config-local-preload-file
  (expand-file-name "local-preload.el" user-emacs-directory)
  "Per-machine settings loaded before the modules.
For options a module reads when it loads.")

(defconst bf-config-local-file
  (expand-file-name "local.el" user-emacs-directory)
  "Per-machine settings loaded after the modules, to override them.")

(defun bf-config-load-local-file (file)
  "Load the per-machine FILE when it exists."
  (load file 'noerror 'nomessage))

;;;; Customize

(setq custom-file (bf-config-var-file "custom.el"))
(load custom-file 'noerror 'nomessage)

;;;; Startup report

(defun bf-config--report-startup-time ()
  "Report how long startup took."
  (message "Emacs ready in %s with %d garbage collections."
           (emacs-init-time "%.2f seconds") gcs-done))

(add-hook 'emacs-startup-hook #'bf-config--report-startup-time)

(provide 'bf-config-core)
;;; bf-config-core.el ends here
