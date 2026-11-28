;;; bf-config-term.el --- Terminal -*- lexical-binding: t; -*-

;;; Commentary:

;; vterm, one per project, shown as a popup.  Its module is compiled on
;; first use and needs cmake, libtool and libvterm.

;;; Code:

;; :no-require: loading vterm to compile this file would ask to build
;; its module.
(use-package vterm
  :ensure t
  :defer t
  :no-require t
  :custom
  (vterm-always-compile-module t))

(defvar vterm-buffer-name)

(defun bf-config-term-project ()
  "Show the current project's terminal, opening it at the project root.
Outside a project, use the current directory."
  (interactive)
  (let* ((project (project-current))
         (default-directory (if project (project-root project) default-directory))
         (vterm-buffer-name
          (format "*vterm %s*" (if project
                                   (project-name project)
                                 (abbreviate-file-name default-directory)))))
    (vterm)))

(defun bf-config-term-here ()
  "Open a new terminal in the current directory."
  (interactive)
  (vterm t))

(provide 'bf-config-term)
;;; bf-config-term.el ends here
