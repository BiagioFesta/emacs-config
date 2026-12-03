;;; bf-config-leader.el --- SPC leader key -*- lexical-binding: t; -*-

;;; Commentary:

;; One keymap reaches every command: SPC in normal, visual and motion
;; states, M-SPC in insert and Emacs states.  which-key shows the
;; labels.  The layout follows Doom Emacs.

;;; Code:

(require 'evil)
(require 'bf-config-core)

;; Plain quotes: many commands come from packages that load later.

(defvar-keymap bf-config-leader-file-map
  :doc "Leader keys for files."
  "f" 'find-file
  "r" 'consult-recent-file
  "s" 'save-buffer
  "S" 'write-file
  "R" 'rename-visited-file)

(defvar-keymap bf-config-leader-buffer-map
  :doc "Leader keys for buffers."
  "b" 'consult-buffer
  "k" 'kill-current-buffer
  "i" 'ibuffer
  "r" 'revert-buffer
  "n" 'next-buffer
  "p" 'previous-buffer)

(defvar-keymap bf-config-leader-project-map
  :doc "Leader keys for projects."
  "p" 'project-switch-project
  "f" 'project-find-file
  "b" 'consult-project-buffer
  "s" 'consult-ripgrep
  "d" 'project-dired
  "c" 'project-compile
  "k" 'project-kill-buffers)

(defvar-keymap bf-config-leader-search-map
  :doc "Leader keys for searching."
  "s" 'consult-line
  "p" 'consult-ripgrep
  "i" 'consult-imenu
  "u" 'vundo)

(defvar-keymap bf-config-leader-code-map
  :doc "Leader keys for code: eglot and flymake."
  "l" 'eglot
  "a" 'eglot-code-actions
  "r" 'eglot-rename
  "f" 'eglot-format-buffer
  "o" 'eglot-code-action-organize-imports
  "i" 'eglot-find-implementation
  "d" 'xref-find-definitions
  "D" 'xref-find-references
  "k" 'eldoc-doc-buffer
  "x" 'flymake-show-buffer-diagnostics
  "X" 'flymake-show-project-diagnostics
  "n" 'flymake-goto-next-error
  "p" 'flymake-goto-prev-error
  "q" 'eglot-shutdown)

(defvar-keymap bf-config-leader-debug-map
  :doc "Leader keys for debugging, matching dape's own keys."
  "d" 'dape
  "b" 'dape-breakpoint-toggle
  "B" 'dape-breakpoint-remove-all
  "l" 'dape-breakpoint-log
  "e" 'dape-breakpoint-expression
  "c" 'dape-continue
  "n" 'dape-next
  "s" 'dape-step-in
  "o" 'dape-step-out
  "u" 'dape-until
  "r" 'dape-restart
  "p" 'dape-pause
  "q" 'dape-quit
  "x" 'dape-evaluate-expression
  "w" 'dape-watch-dwim
  "i" 'dape-info
  "R" 'dape-repl)

(defvar-keymap bf-config-leader-git-map
  :doc "Leader keys for git."
  "g" 'magit-status
  "d" 'magit-dispatch
  "f" 'magit-file-dispatch
  "b" 'magit-blame-addition
  "l" 'magit-log-buffer-file
  "n" 'diff-hl-next-hunk
  "p" 'diff-hl-previous-hunk
  "r" 'diff-hl-revert-hunk
  "s" 'diff-hl-stage-current-hunk)

(defvar-keymap bf-config-leader-agent-map
  :doc "Leader keys for coding agents (agent-shell)."
  "l" 'agent-shell
  "n" 'agent-shell-new-shell
  "w" 'agent-shell-new-worktree-shell
  "t" 'agent-shell-toggle
  "b" 'agent-shell-switch-buffer
  "p" 'agent-shell-jump-to-latest-permission-button-row
  "y" 'agent-shell-copy-last-output
  "r" 'agent-shell-resume-session
  "F" 'agent-shell-fork
  "c" 'agent-shell-prompt-compose
  "f" 'agent-shell-send-file
  "k" 'agent-shell-interrupt
  "m" 'agent-shell-set-session-model
  "M" 'agent-shell-set-session-mode
  "u" 'agent-shell-show-usage
  "?" 'agent-shell-help-menu
  "W" 'vc-working-tree-switch-project
  "x" 'vc-delete-working-tree)

(defvar-keymap bf-config-leader-insert-map
  :doc "Leader keys for inserting text."
  "s" 'tempel-insert)

(defvar-keymap bf-config-leader-window-map
  :doc "Leader keys for windows, on top of evil's window keys."
  :parent evil-window-map
  "w" 'ace-window
  "u" 'winner-undo
  "U" 'winner-redo
  "`" 'popper-toggle
  "~" 'popper-cycle
  "!" 'popper-toggle-type
  "X" 'window-layout-transpose
  "]" 'window-layout-rotate-clockwise
  "[" 'window-layout-rotate-anticlockwise
  "F" 'window-layout-flip-leftright
  "V" 'window-layout-flip-topdown)

(defvar-keymap bf-config-leader-open-map
  :doc "Leader keys for opening tools."
  "t" 'bf-config-term-project
  "T" 'bf-config-term-here)

(defvar-keymap bf-config-leader-workspace-map
  :doc "Leader keys for perspective workspaces."
  "TAB" 'persp-switch
  "n" 'persp-next
  "p" 'persp-prev
  "k" 'persp-kill
  "r" 'persp-rename
  "a" 'persp-add-buffer)

(defvar-keymap bf-config-leader-toggle-map
  :doc "Leader keys for toggles."
  "l" 'display-line-numbers-mode
  "h" 'hl-line-mode
  "w" 'visual-line-mode
  "m" 'bf-config-markdown-toggle-preview)

(defvar-keymap bf-config-leader-quit-map
  :doc "Leader keys for quitting."
  "q" 'save-buffers-kill-terminal
  "r" 'restart-emacs)

(defvar-keymap bf-config-leader-map
  :doc "Leader keymap, reached with SPC or M-SPC."
  "SPC" 'project-find-file
  "." 'find-file
  "," 'consult-buffer
  ":" 'execute-extended-command
  "u" 'universal-argument
  "a" 'embark-act
  "A" 'embark-dwim
  "l" (cons "agent" bf-config-leader-agent-map)
  "f" (cons "file" bf-config-leader-file-map)
  "b" (cons "buffer" bf-config-leader-buffer-map)
  "p" (cons "project" bf-config-leader-project-map)
  "s" (cons "search" bf-config-leader-search-map)
  "c" (cons "code" bf-config-leader-code-map)
  "d" (cons "debug" bf-config-leader-debug-map)
  "g" (cons "git" bf-config-leader-git-map)
  "i" (cons "insert" bf-config-leader-insert-map)
  "w" (cons "window" bf-config-leader-window-map)
  "o" (cons "open" bf-config-leader-open-map)
  "TAB" (cons "workspace" bf-config-leader-workspace-map)
  "h" (cons "help" help-map)
  "t" (cons "toggle" bf-config-leader-toggle-map)
  "q" (cons "quit" bf-config-leader-quit-map))

;; Major modes such as magit bind SPC themselves.  An evil intercept
;; keymap takes precedence over every other keymap, so the leader wins.
(defvar-keymap bf-config-leader-mode-map
  :doc "Keymap of `bf-config-leader-mode'.")

(define-minor-mode bf-config-leader-mode
  "Reach `bf-config-leader-map' from every buffer."
  :global t
  :group 'bf-config
  :keymap bf-config-leader-mode-map)

(dolist (state '(normal visual motion insert emacs))
  (evil-make-intercept-map
   (evil-get-auxiliary-keymap bf-config-leader-mode-map state t t)
   state))

(evil-define-key '(normal visual motion) bf-config-leader-mode-map
  (kbd "SPC") bf-config-leader-map)
(evil-define-key '(insert emacs) bf-config-leader-mode-map
  (kbd "M-SPC") bf-config-leader-map)

(bf-config-leader-mode 1)

(provide 'bf-config-leader)
;;; bf-config-leader.el ends here
