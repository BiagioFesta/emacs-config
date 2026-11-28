;;; bf-config-debug.el --- Debugging -*- lexical-binding: t; -*-

;;; Commentary:

;; dape runs debuggers through the Debug Adapter Protocol.  repeat-mode
;; lets stepping keys repeat without the leader (SPC d n n n).

;;; Code:

(require 'bf-config-core)

(use-package dape
  :ensure t
  ;; The leader keys must load dape: only `dape' itself is autoloaded.
  :commands (dape-breakpoint-toggle dape-breakpoint-remove-all
             dape-breakpoint-log dape-breakpoint-expression
             dape-continue dape-next dape-step-in dape-step-out dape-until
             dape-restart dape-pause dape-quit dape-evaluate-expression
             dape-watch-dwim dape-info dape-repl)
  :custom
  (dape-adapter-dir (bf-config-var-file "debug-adapters/"))
  (dape-default-breakpoints-file (bf-config-var-file "dape-breakpoints"))
  :config
  ;; Listed first, so it is the default in Rust buffers.
  (add-to-list 'dape-configs
               `(lldb-dap-rust
                 modes (rust-ts-mode rust-mode)
                 :initCommands bf-config--rust-lldb-init-commands
                 ,@(copy-tree (alist-get 'lldb-dap dape-configs)))))

;; dape calls this when a session starts, so rustc runs only then, in the
;; project's toolchain.
(defun bf-config--rust-lldb-init-commands ()
  "Return lldb commands loading Rust's helpers, which show Vec and String."
  (vector (format "command script import %s/lib/rustlib/etc/lldb_lookup.py"
                  (car (process-lines "rustc" "--print" "sysroot")))))

(use-package repeat
  :hook (after-init . repeat-mode))

(provide 'bf-config-debug)
;;; bf-config-debug.el ends here
