;;; bf-config-prog.el --- Programming -*- lexical-binding: t; -*-

;;; Commentary:

;; Tree-sitter modes for every language, with grammars installed on
;; request into var/.  eglot starts by itself in the languages listed
;; below; flymake shows its diagnostics.  Several cross-references
;; are picked in the minibuffer with consult.

;;; Code:

(require 'bf-config-core)
(require 'evil)

;;;; Tree-sitter

;; What `setopt' of `treesit-enabled-modes' does, without loading
;; treesit.el at startup.
(setq treesit-enabled-modes t
      major-mode-remap-alist (append treesit-major-mode-remap-alist
                                     major-mode-remap-alist))

;; No trailing slash: `file-writable-p' is nil for a missing "dir/", and
;; grammars would then go to user-emacs-directory.
(setq treesit-extra-load-path (list (bf-config-var-file "tree-sitter")))

;;;; Cross-references

(use-package xref
  :custom
  (xref-show-xrefs-function #'consult-xref)
  (xref-show-definitions-function #'consult-xref)
  :config
  (when (executable-find "rg")
    (setq xref-search-program 'ripgrep)))

(defun bf-config-peek ()
  "Open the definition at point in a window below this one, and move there.
In it, `gd' goes deeper and `C-o' back; `SPC w c' closes it."
  (interactive)
  (let ((display-buffer-overriding-action '((display-buffer-below-selected))))
    (call-interactively #'xref-find-definitions-other-window)))

;; gd stays in this window; gD keeps the caller in view; gp peeks below,
;; in place of evil's paste-after.
(evil-define-key '(normal motion) 'global
  "gD" #'xref-find-definitions-other-window
  "gp" #'bf-config-peek)

;; xref first: it asks the language server, and centres the line after
;; the jump.  imenu, evil's default first choice, matches names only.
(setopt evil-goto-definition-functions
        '(evil-goto-definition-xref
          evil-goto-definition-imenu
          evil-goto-definition-semantic
          evil-goto-definition-search))

;;;; LSP

;; Not sh-mode: zsh scripts stay there, and the Bash server misreads them.
(use-package eglot
  :hook ((c-ts-mode c++-ts-mode go-ts-mode rust-ts-mode python-ts-mode
          js-ts-mode typescript-ts-mode tsx-ts-mode lua-ts-mode bash-ts-mode)
         . eglot-ensure)
  :commands (eglot-code-actions eglot-code-action-organize-imports
             eglot-rename eglot-format-buffer eglot-find-implementation
             eglot-shutdown)
  :custom
  (eglot-autoshutdown t)
  (eglot-ignored-server-capabilities '(:inlayHintProvider))
  (eglot-events-buffer-config '(:size 0 :format full)))

(use-package flymake
  :commands (flymake-show-buffer-diagnostics flymake-show-project-diagnostics
             flymake-goto-next-error flymake-goto-prev-error))

;;;; Compile

(use-package compile
  :defer t
  :custom
  (compilation-scroll-output 'first-error))

(provide 'bf-config-prog)
;;; bf-config-prog.el ends here
