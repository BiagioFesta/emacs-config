;;; init.el --- Main initialization -*- lexical-binding: t; -*-

;;; Commentary:

;; Thin loader; see AGENTS.md for the layout.

;;; Code:

(add-to-list 'load-path (expand-file-name "modules/" user-emacs-directory))

(require 'bf-config-core)
(bf-config-load-local-file bf-config-local-preload-file)

(require 'bf-config-packages)
(when bf-config-darwin-p (require 'bf-config-darwin))
(require 'bf-config-defaults)
(require 'bf-config-ui)
(require 'bf-config-keys)
(require 'bf-config-completion)
(require 'bf-config-windows)
(require 'bf-config-term)
(require 'bf-config-editing)
(require 'bf-config-git)
(require 'bf-config-prog)
(require 'bf-config-prose)
(require 'bf-config-debug)
(require 'bf-config-agents)
(require 'bf-config-leader)

(bf-config-load-local-file bf-config-local-file)

;;; init.el ends here
