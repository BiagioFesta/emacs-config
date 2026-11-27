;;; early-init.el --- Early initialization -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Biagio Festa

;;; Commentary:

;; Loaded before the package system and before the first frame is
;; drawn.  Only settings that *must* happen this early live here:
;;
;;   - the minimum Emacs version guard;
;;   - directory layout that Emacs reads before init.el;
;;   - startup performance tweaks (restored once startup is done);
;;   - initial frame appearance (avoids a flash of unstyled UI).
;;
;; Everything else belongs to the modules loaded from init.el.

;;; Code:

;;;; Version guard

(defconst bf-config-minimum-emacs-version "31.1"
  "Oldest Emacs version this configuration supports.")

(when (version< emacs-version bf-config-minimum-emacs-version)
  (error "This configuration requires Emacs %s or newer (running %s)"
         bf-config-minimum-emacs-version emacs-version))

;;;; Directory layout

(defconst bf-config-var-directory
  (expand-file-name "var/" user-emacs-directory)
  "Directory for state, caches and other generated files.
Kept out of version control, so the configuration tree stays clean.")

(make-directory bf-config-var-directory t)

;; `user-lisp-directory' defaults to a path computed when Emacs was
;; built (always ~/.emacs.d/user-lisp/).  Recompute it so it follows
;; `user-emacs-directory', e.g. when running with --init-directory.
(setq user-lisp-directory (expand-file-name "user-lisp/" user-emacs-directory))

;; Prefer a newer .el over a stale .elc of the same module.
(setq load-prefer-newer t)

;;;; Startup performance

(defconst bf-config-gc-cons-threshold (* 64 1024 1024)
  "Value of `gc-cons-threshold' to use once startup has finished.")

(defvar bf-config--startup-file-name-handler-alist file-name-handler-alist
  "Value of `file-name-handler-alist' saved before startup.")

(defun bf-config--restore-startup-settings ()
  "Restore the settings relaxed for a faster startup.
Handlers registered during startup are kept alongside the original ones."
  (setq gc-cons-threshold bf-config-gc-cons-threshold
        file-name-handler-alist
        (delete-dups (append file-name-handler-alist
                             bf-config--startup-file-name-handler-alist))))

;; Avoid garbage collection while loading the configuration.
(setq gc-cons-threshold most-positive-fixnum)

;; Every `load' and `require' consults `file-name-handler-alist'.  Keep
;; only the compressed-file handler, needed to load *.el.gz sources.
(setq file-name-handler-alist
      (when-let* ((handler (rassq 'jka-compr-handler file-name-handler-alist)))
        (list handler)))

(add-hook 'emacs-startup-hook #'bf-config--restore-startup-settings 100)

;;;; Native compilation

(defvar native-comp-async-report-warnings-errors) ; Defined in comp-run.el.

(when (featurep 'native-compile)
  ;; Async compilation warnings are noise for third-party packages;
  ;; they are still recorded in the *Warnings* buffer log.
  (setq native-comp-async-report-warnings-errors 'silent)
  (startup-redirect-eln-cache
   (expand-file-name "eln-cache/" bf-config-var-directory)))

;;;; Initial frame

;; Disable UI chrome through frame parameters, before the first frame
;; exists, so it is never drawn and then removed.
(push '(menu-bar-lines . 0) default-frame-alist)
(push '(tool-bar-lines . 0) default-frame-alist)
(push '(vertical-scroll-bars) default-frame-alist)
(push '(horizontal-scroll-bars) default-frame-alist)

;; Keep the mode variables in sync with the frame parameters above.
(setq menu-bar-mode nil
      tool-bar-mode nil
      scroll-bar-mode nil)

;; Do not resize the frame when fonts or UI elements change, and allow
;; sizes that are not a multiple of the character cell.
(setq frame-inhibit-implied-resize t
      frame-resize-pixelwise t)

(setq inhibit-startup-screen t)

;;; early-init.el ends here
