;;; bf-config-prog.el --- Programming -*- lexical-binding: t; -*-

;;; Commentary:

;; Tree-sitter modes for every language, with grammars installed on
;; request into var/.  eglot starts by itself in the languages listed
;; below; flymake shows its diagnostics.  Several cross-references
;; are picked in the minibuffer with consult.

;;; Code:

(require 'bf-config-core)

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

;; A jump goes to the window already showing its file, else this one.
(add-to-list 'display-buffer-alist
             '((category . xref-jump)
               (display-buffer-reuse-window display-buffer-same-window)))

;;;; LSP

(use-package eglot
  :hook ((c-ts-mode c++-ts-mode go-ts-mode rust-ts-mode python-ts-mode
          js-ts-mode typescript-ts-mode tsx-ts-mode lua-ts-mode)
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

(provide 'bf-config-prog)
;;; bf-config-prog.el ends here
