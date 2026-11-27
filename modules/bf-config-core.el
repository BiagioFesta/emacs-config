;;; bf-config-core.el --- Core definitions -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Biagio Festa

;;; Commentary:

;; Foundation shared by every other module:
;;
;;   - the `bf-config' customization group;
;;   - platform predicates;
;;   - helpers to place files under `bf-config-var-directory';
;;   - `custom-file' and the per-machine local.el;
;;   - a startup time report.

;;; Code:

(defvar bf-config-var-directory)        ; Defined in early-init.el.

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

(defconst bf-config-local-file
  (expand-file-name "local.el" user-emacs-directory)
  "Per-machine settings, loaded after all modules.
This file is not tracked by version control.")

;;;; Custom file

;; Keep settings written by the Customize UI out of init.el.
(setq custom-file (bf-config-var-file "custom.el"))
(load custom-file 'noerror 'nomessage)

;;;; Local overrides

(defun bf-config-load-local-file ()
  "Load `bf-config-local-file' when it exists."
  (load bf-config-local-file 'noerror 'nomessage))

;;;; Startup report

(defun bf-config--report-startup-time ()
  "Report in the echo area how long startup took."
  (message "Emacs ready in %s with %d garbage collections."
           (emacs-init-time "%.2f seconds") gcs-done))

(add-hook 'emacs-startup-hook #'bf-config--report-startup-time)

(provide 'bf-config-core)
;;; bf-config-core.el ends here
