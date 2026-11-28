;;; bf-config-completion.el --- Minibuffer completion -*- lexical-binding: t; -*-

;;; Commentary:

;; vertico shows candidates, orderless matches space-separated words in
;; any order, marginalia annotates candidates, and consult adds search
;; and navigation commands.

;;; Code:

(use-package vertico
  :ensure t
  :hook (after-init . vertico-mode))

(use-package orderless
  :ensure t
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

(provide 'bf-config-completion)
;;; bf-config-completion.el ends here
