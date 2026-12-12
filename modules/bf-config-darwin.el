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
;; This runs before bf-config-debug copies the entry for Rust, so load
;; this module first.
(defvar dape-configs)
(with-eval-after-load 'dape
  (unless (executable-find "lldb-dap")
    (when-let* ((path (car (process-lines-ignore-status "xcrun" "-f" "lldb-dap")))
                ((file-executable-p path)))
      (setf (plist-get (alist-get 'lldb-dap dape-configs) 'command) path))))

;; The GUI runs AppleScript in-process; a terminal Emacs needs osascript.
(declare-function ns-do-applescript "nsfns.m")
(defun bf-config--agent-notify-macos (title body)
  "Show a notification with TITLE and BODY in Notification Center."
  (let ((script (format "display notification %S with title %S" body title)))
    (if (eq initial-window-system 'ns)
        (ns-do-applescript script)
      (call-process "osascript" nil 0 nil "-e" script))))

(defvar bf-config-agent-notify-function)
(with-eval-after-load 'bf-config-agents
  (setq bf-config-agent-notify-function #'bf-config--agent-notify-macos))

(provide 'bf-config-darwin)
;;; bf-config-darwin.el ends here
