;;; bf-config-prose.el --- Prose -*- lexical-binding: t; -*-

;;; Commentary:

;; Harper checks spelling and grammar in text buffers (commit messages,
;; Markdown, plain text) through eglot.  There TAB completes dictionary
;; words, and the completion popup does not open by itself.

;;; Code:

;; Emacs 31 ships markdown-ts-mode without an autoload or a file mapping.
(autoload 'markdown-ts-mode "markdown-ts-mode" nil t)
(add-to-list 'auto-mode-alist '("\\.md\\'" . markdown-ts-mode))

;; Markdown first: eglot matches derived modes, and markdown-ts-mode
;; derives from text-mode.
(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs
               '(((markdown-ts-mode :language-id "markdown")
                  (text-mode :language-id "plaintext"))
                 . ("harper-ls" "--stdio"))))

(add-hook 'text-mode-hook #'eglot-ensure)

(defun bf-config--prose-completion ()
  "Complete dictionary words in this buffer, only on request."
  (setq-local corfu-auto nil)
  ;; `indent-relative' always inserts whitespace, so TAB never reached
  ;; completion; this variant indents only up to the first indent point.
  (when (eq indent-line-function #'indent-relative)
    (setq-local indent-line-function #'indent-relative-first-indent-point))
  (add-hook 'completion-at-point-functions #'cape-dict -10 t))

(add-hook 'text-mode-hook #'bf-config--prose-completion)

(provide 'bf-config-prose)
;;; bf-config-prose.el ends here
