;;; bf-config-prose.el --- Prose -*- lexical-binding: t; -*-

;;; Commentary:

;; Harper checks spelling and grammar in text buffers (commit messages,
;; Markdown, plain text) through eglot.  There TAB completes dictionary
;; words, and the completion popup does not open by itself.

;;; Code:

;;;; Markdown

;; Emacs 31 ships markdown-ts-mode without an autoload or a file mapping.
(autoload 'markdown-ts-mode "markdown-ts-mode" nil t)
(autoload 'markdown-ts-view-mode "markdown-ts-mode" nil t)

(defun bf-config-markdown-mode ()
  "Open Markdown in preview; new or empty files open for editing."
  (if (and buffer-file-name (> (buffer-size) 0))
      (markdown-ts-view-mode)
    (markdown-ts-mode)))

(add-to-list 'auto-mode-alist '("\\.md\\'" . bf-config-markdown-mode))

(defun bf-config-markdown-toggle-preview ()
  "Switch this Markdown buffer between preview and editing."
  (interactive)
  (cond
   ((derived-mode-p 'markdown-ts-view-mode)
    (markdown-ts-mode)
    ;; The preview made the buffer read-only.
    (setq buffer-read-only
          (and buffer-file-name (not (file-writable-p buffer-file-name)))))
   ((derived-mode-p 'markdown-ts-mode) (markdown-ts-view-mode))
   (t (user-error "Not a Markdown buffer"))))

(declare-function evil-insert "evil-commands")

(defun bf-config-markdown-edit-insert ()
  "Leave the Markdown preview and insert at point."
  (interactive)
  (bf-config-markdown-toggle-preview)
  (evil-insert 1))

(defvar markdown-ts-table-auto-align)
(declare-function markdown-ts-at-table-p "markdown-ts-mode")
(declare-function markdown-ts-table-next-cell "markdown-ts-mode")
(declare-function markdown-ts-outline-cycle "markdown-ts-mode")

(defun bf-config-markdown-preview-next-cell (&optional n)
  "In a table, move to the next cell, or back with N -1.
Outside a table, fold or unfold the heading."
  (interactive)
  (if (ignore-errors (markdown-ts-at-table-p nil t))
      ;; Aligning would edit the read-only buffer.
      (let ((markdown-ts-table-auto-align nil)
            (last nil))
        (markdown-ts-table-next-cell n)
        ;; Skip the "| --- |" row: it has nothing to read.
        (while (and (not (eq last (point)))
                    (save-excursion
                      (beginning-of-line)
                      (looking-at-p "[ \t]*|[-:| \t]*$")))
          (setq last (point))
          (markdown-ts-table-next-cell n)))
    (call-interactively #'markdown-ts-outline-cycle)))

(defun bf-config-markdown-preview-previous-cell ()
  "In a table, move to the previous cell."
  (interactive)
  (bf-config-markdown-preview-next-cell -1))

(defvar markdown-ts-view-mode-map)
(with-eval-after-load 'markdown-ts-mode
  (evil-define-key 'normal markdown-ts-view-mode-map
    "i" #'bf-config-markdown-edit-insert
    "j" #'evil-next-visual-line
    "k" #'evil-previous-visual-line
    (kbd "<tab>") #'bf-config-markdown-preview-next-cell
    (kbd "TAB") #'bf-config-markdown-preview-next-cell
    (kbd "<backtab>") #'bf-config-markdown-preview-previous-cell))

(defun bf-config--markdown-preview-setup ()
  "Set up the Markdown preview: wrapping, screen-line numbers, headings."
  (visual-line-mode 1)
  ;; eglot counts the preview as markdown-ts-mode and attaches to it
  ;; when a Harper server runs; keep its diagnostics out of the view.
  (setq-local eglot-stay-out-of '(flymake))
  ;; Hidden lines and wrapping make file line numbers useless for `5j';
  ;; count and move by screen lines instead.
  (setq-local display-line-numbers-type 'visual)
  (when display-line-numbers (setq-local display-line-numbers 'visual))
  (pcase-dolist (`(,face . ,height)
                 '((markdown-ts-heading-1 . 1.6)
                   (markdown-ts-setext-heading . 1.6)
                   (markdown-ts-heading-2 . 1.4)
                   (markdown-ts-heading-3 . 1.2)
                   (markdown-ts-heading-4 . 1.1)))
    (face-remap-add-relative face :height height)))

(add-hook 'markdown-ts-view-mode-hook #'bf-config--markdown-preview-setup)

(use-package valign
  :ensure t
  :hook (markdown-ts-view-mode . valign-mode)
  :custom
  (valign-fancy-bar t)
  :config
  ;; valign 3.1.1 misses spaced separator rows such as "| --- |", the
  ;; usual GFM style, and leaves those tables unaligned.
  (advice-add 'valign--separator-p :filter-args
              #'bf-config--valign-skip-spaces))

(defun bf-config--valign-skip-spaces (args)
  "Move the position in ARGS past spaces, for `valign--separator-p'."
  (list (save-excursion
          (goto-char (or (car args) (point)))
          (skip-chars-forward " ")
          (point))))

;; Inside a table this mode binds <return>, which wins over evil's RET:
;; in normal state Return would add table rows.  Insert state keeps it.
(declare-function evil-define-minor-mode-key "evil-core")
(with-eval-after-load 'evil
  (evil-define-minor-mode-key '(normal motion) 'markdown-ts-in-table-mode
    (kbd "<return>") #'evil-ret))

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
