;;; bf-config-darwin.el --- macOS integration -*- lexical-binding: t; -*-

;;; Commentary:

;; Loaded only on macOS.

;;; Code:

;; macOS ls lacks --dired, and listing in Lisp avoids a process spawn.
(use-package ls-lisp
  :after dired
  :custom
  (ls-lisp-use-insert-directory-program nil))

(provide 'bf-config-darwin)
;;; bf-config-darwin.el ends here
