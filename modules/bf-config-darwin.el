;;; bf-config-darwin.el --- macOS integration -*- lexical-binding: t; -*-

;;; Commentary:

;; Loaded only on macOS.

;;; Code:

;; macOS ls lacks --dired, and listing in Lisp avoids a process spawn.
(use-package ls-lisp
  :after dired
  :custom
  (ls-lisp-use-insert-directory-program nil))

;; Xcode ships lldb-dap outside PATH; find it once, when dape loads.
(defvar dape-configs)
(with-eval-after-load 'dape
  (unless (executable-find "lldb-dap")
    (when-let* ((path (car (process-lines-ignore-status "xcrun" "-f" "lldb-dap")))
                ((file-executable-p path)))
      (setf (plist-get (alist-get 'lldb-dap dape-configs) 'command) path))))

(provide 'bf-config-darwin)
;;; bf-config-darwin.el ends here
