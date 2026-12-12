;;; early-init.el --- Early initialization -*- lexical-binding: t; -*-

;;; Commentary:

;; Only what must happen before packages are activated and the first
;; frame is drawn.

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
  "Directory for state, caches and other generated files.")

(make-directory bf-config-var-directory t)

;; The default is computed at build time as ~/.emacs.d/user-lisp/,
;; ignoring --init-directory.
(setq user-lisp-directory (expand-file-name "user-lisp/" user-emacs-directory))

(setq load-prefer-newer t)

;;;; Package system

;; Packages are activated right after this file.
(setq package-user-dir (expand-file-name "elpa/" bf-config-var-directory)
      package-quickstart-file
      (expand-file-name "package-quickstart.el" bf-config-var-directory))

;;;; Startup performance

(defconst bf-config-gc-cons-threshold (* 64 1024 1024)
  "Value of `gc-cons-threshold' once startup has finished.")

(defvar bf-config--startup-file-name-handler-alist file-name-handler-alist
  "Value of `file-name-handler-alist' before startup.")

(defun bf-config--restore-startup-settings ()
  "Restore the settings relaxed to speed up startup.
Handlers registered during startup are kept."
  (setq gc-cons-threshold bf-config-gc-cons-threshold
        file-name-handler-alist
        (delete-dups (append file-name-handler-alist
                             bf-config--startup-file-name-handler-alist))))

(setq gc-cons-threshold most-positive-fixnum)

;; Consulted by every `load'; only the *.el.gz handler is needed.
(setq file-name-handler-alist
      (when-let* ((handler (rassq 'jka-compr-handler file-name-handler-alist)))
        (list handler)))

(add-hook 'emacs-startup-hook #'bf-config--restore-startup-settings 100)

;;;; Native compilation

(defvar native-comp-async-report-warnings-errors)

(when (featurep 'native-compile)
  (setq native-comp-async-report-warnings-errors 'silent)
  (startup-redirect-eln-cache
   (expand-file-name "eln-cache/" bf-config-var-directory)))

;;;; Initial frame

;; Set through frame parameters so the chrome is never drawn at all.
(push '(menu-bar-lines . 0) default-frame-alist)
(push '(tool-bar-lines . 0) default-frame-alist)
(push '(vertical-scroll-bars) default-frame-alist)
(push '(horizontal-scroll-bars) default-frame-alist)
(setq menu-bar-mode nil
      tool-bar-mode nil
      scroll-bar-mode nil)

(setq frame-inhibit-implied-resize t
      frame-resize-pixelwise t
      inhibit-startup-screen t)

;;; early-init.el ends here
