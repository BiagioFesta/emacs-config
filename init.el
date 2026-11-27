;;; init.el --- Main initialization -*- lexical-binding: t; -*-

;;; Commentary:

;; Thin loader; see AGENTS.md for the layout.

;;; Code:

(add-to-list 'load-path (expand-file-name "modules/" user-emacs-directory))

(require 'bf-config-core)
(bf-config-load-local-file bf-config-local-preload-file)

(require 'bf-config-packages)
(require 'bf-config-defaults)

(bf-config-load-local-file bf-config-local-file)

;;; init.el ends here
