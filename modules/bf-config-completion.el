;;; bf-config-completion.el --- Minibuffer completion -*- lexical-binding: t; -*-

;;; Commentary:

;; vertico shows candidates, orderless matches space-separated words in
;; any order, marginalia annotates candidates, and consult adds search
;; and navigation commands.  In buffers, corfu pops up candidates while
;; typing, and cape adds file, keyword and word sources.  embark acts on
;; the candidate or the thing at point.  tempel expands templates.

;;; Code:

(use-package vertico
  :ensure t
  :hook (after-init . vertico-mode))

(use-package orderless
  :ensure t
  :defer t
  :custom
  (completion-styles '(orderless basic))
  ;; File names keep prefix completion, so ~/.e/i<TAB> expands paths.
  (completion-category-overrides '((file (styles basic partial-completion)))))

(use-package marginalia
  :ensure t
  :hook (after-init . marginalia-mode))

(use-package consult
  :ensure t
  :bind (([remap switch-to-buffer] . consult-buffer)
         ([remap switch-to-buffer-other-window] . consult-buffer-other-window)
         ([remap project-switch-to-buffer] . consult-project-buffer)
         ([remap yank-pop] . consult-yank-pop)
         ([remap goto-line] . consult-goto-line)
         ([remap imenu] . consult-imenu)
         :map search-map
         ("l" . consult-line)
         ("r" . consult-ripgrep))
  :functions consult--customize-put
  :config
  ;; Previewing these candidates visits files; wait for a pause first.
  (consult-customize
   consult-ripgrep consult-grep consult-git-grep consult-bookmark
   consult-recent-file consult-xref
   consult-source-bookmark consult-source-file-register
   consult-source-recent-file consult-source-project-recent-file
   :preview-key '(:debounce 0.4 any)))

;;;; In-buffer completion

(setq tab-always-indent 'complete
      text-mode-ispell-word-completion nil)

(use-package corfu
  :ensure t
  :hook ((after-init . global-corfu-mode)
         (global-corfu-mode . corfu-popupinfo-mode)
         (global-corfu-mode . corfu-history-mode))
  ;; M-SPC is the leader in insert state.
  :bind (:map corfu-map ("C-SPC" . corfu-insert-separator))
  :custom
  (corfu-auto t)
  :config
  ;; `corfu-history-mode' registers itself only if savehist is already on.
  (with-eval-after-load 'savehist
    (add-to-list 'savehist-additional-variables 'corfu-history)))

;; Each `add-hook' goes first: the resulting order is file, keyword, words.
(use-package cape
  :ensure t
  :defer t
  :init
  (add-hook 'completion-at-point-functions #'cape-dabbrev)
  (add-hook 'completion-at-point-functions #'cape-keyword)
  (add-hook 'completion-at-point-functions #'cape-file))

;;;; Actions

(use-package embark
  :ensure t
  :bind (("C-;" . embark-act)
         ("C-M-;" . embark-dwim)
         :map minibuffer-local-map
         ("C-c C-e" . embark-export)))

(use-package embark-consult
  :ensure t
  :after (embark consult))

;;;; Templates

(use-package tempel
  :ensure t
  :custom
  (tempel-path (expand-file-name "templates.eld" user-emacs-directory))
  :bind (:map tempel-map
         ("TAB" . tempel-next)
         ("<backtab>" . tempel-previous)))

(defun bf-config--tempel-capf ()
  "Offer templates only after a <, as in <for."
  (cape-wrap-trigger #'tempel-complete ?<))

;; Depth -50: eglot adds its own Capf later, and would otherwise answer
;; first for the word after the <.
(defun bf-config--tempel-setup ()
  "Try templates before the mode's own completion in this buffer."
  (add-hook 'completion-at-point-functions #'bf-config--tempel-capf -50 t))

(dolist (hook '(prog-mode-hook text-mode-hook conf-mode-hook))
  (add-hook hook #'bf-config--tempel-setup))

;; Community templates for many languages, added to tempel's sources.
(use-package tempel-collection
  :ensure t
  :defer t)

;; eglot expands server snippets (function arguments as fields) only
;; through a snippet engine; this one is tempel.
(use-package eglot-tempel
  :ensure t
  :after eglot
  :config
  (eglot-tempel-mode 1))

(provide 'bf-config-completion)
;;; bf-config-completion.el ends here
