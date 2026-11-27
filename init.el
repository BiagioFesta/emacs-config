;;; init.el --- Main initialization -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Biagio Festa

;;; Commentary:

;; Thin loader.  Each feature lives in its own module under modules/,
;; and is enabled here by requiring it.  Personal commands live in
;; user-lisp/, which Emacs 31 byte-compiles and autoloads on its own.
;;
;; Machine-specific settings go in local.el (git-ignored), loaded last.

;;; Code:

(add-to-list 'load-path (expand-file-name "modules/" user-emacs-directory))

;;;; Modules

(require 'bf-config-core)

;;;; Local overrides

(bf-config-load-local-file)

;;; init.el ends here
