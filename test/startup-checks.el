;;; startup-checks.el --- Checks run after a test startup -*- lexical-binding: t; -*-

;;; Commentary:

;; Loaded by test/channels.  `bf-test-startup-report' runs once Emacs
;; has started, reports problems as warnings, and writes them to a file.

;;; Code:

(defun bf-test--load-all-packages ()
  "Load every package, running configuration deferred until load.
use-package reports errors in that configuration as warnings."
  (dolist (package package-activated-list)
    (with-demoted-errors "Loading %S" (require package nil t))))

(defun bf-test--own-leader-keymap-p (keymap)
  "Return non-nil when KEYMAP is one of the configuration's leader keymaps."
  (seq-some (lambda (symbol) (eq (symbol-value symbol) keymap))
            (apropos-internal "\\`bf-config-leader.*-map\\'" #'boundp)))

(defun bf-test--check-keymap (keymap)
  "Warn about bindings of KEYMAP that are not commands.
Only the configuration's own bindings are checked: inherited keymaps
and Emacs or package keymaps it points to are left alone."
  (map-keymap-internal
   (lambda (_key binding)
     (let ((definition (if (and (consp binding) (stringp (car binding)))
                           (cdr binding)
                         binding)))
       (cond ((keymapp definition)
              (when (bf-test--own-leader-keymap-p definition)
                (bf-test--check-keymap definition)))
             ((and (symbolp definition) definition (not (commandp definition)))
              (display-warning 'bf-test
                               (format "Leader key runs no command: %S"
                                       definition))))))
   keymap))

(defun bf-test-startup-report (file)
  "Run the startup checks, write the warnings (or \"none\") to FILE, exit."
  (bf-test--load-all-packages)
  (when (boundp 'bf-config-leader-map)
    (bf-test--check-keymap (symbol-value 'bf-config-leader-map)))
  (write-region (if (get-buffer "*Warnings*")
                    (with-current-buffer "*Warnings*"
                      (buffer-substring-no-properties 1 (point-max)))
                  "none")
                nil file)
  (kill-emacs))

(provide 'startup-checks)
;;; startup-checks.el ends here
