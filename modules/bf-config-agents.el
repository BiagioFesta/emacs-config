;;; bf-config-agents.el --- Coding agents -*- lexical-binding: t; -*-

;;; Commentary:

;; agent-shell runs coding agents (Claude Code, OpenCode, Codex, ...)
;; over ACP.  Only agents whose command is installed are offered.  Each
;; agent reads its own configuration (models, gateway, MCP servers,
;; credentials), so nothing about them lives here.  Per-task worktrees
;; open in a perspective of their own.  agent-shell's files go under
;; var/, never into projects.

;;; Code:

(require 'bf-config-core)

(declare-function agent-shell-default-agent-config-makers "agent-shell")
(declare-function agent-shell-subscribe-to "agent-shell")
(declare-function agent-shell-submit "agent-shell")
(declare-function agent-shell-cwd "agent-shell-project")
(declare-function agent-shell-worktree-create "agent-shell-worktree")
(declare-function persp-switch "perspective")

(defcustom bf-config-agent-preferred nil
  "Agent preselected when starting a shell, such as `claude-code'.
The picker still lists every installed agent.  When nil, nothing is
preselected."
  :type '(choice (const nil) symbol)
  :group 'bf-config)

(defcustom bf-config-agent-notify nil
  "When non-nil, notify on the desktop when an agent needs you.
That is when it finishes a turn or asks for permission, unless its
buffer is in the selected window of a focused frame."
  :type 'boolean
  :group 'bf-config)

(defvar bf-config-agent-notify-function #'bf-config--agent-notify-dbus
  "Function called with TITLE and BODY to show a desktop notification.")

(defun bf-config--agent-notify-dbus (title body)
  "Show a notification with TITLE and BODY over D-Bus."
  (require 'notifications)
  (declare-function notifications-notify "notifications")
  (notifications-notify :title title :body body))

;;;; Agents

(defun bf-config--agent-installed-configs ()
  "Return the agent config makers whose command is installed."
  (seq-filter
   (lambda (maker)
     (when-let* ((client-maker (alist-get :client-maker (funcall maker)))
                 (client (ignore-errors (funcall client-maker (current-buffer))))
                 (command (alist-get :command client)))
       (executable-find command)))
   (agent-shell-default-agent-config-makers)))

(defun bf-config--agent-data-dir (subdir)
  "Return SUBDIR of the current project's agent-shell data, under var/."
  (expand-file-name subdir
                    (bf-config-var-file
                     (file-name-concat "agent-shell"
                                       (file-name-nondirectory
                                        (directory-file-name (agent-shell-cwd)))))))

(defun bf-config--agent-worktree-create (path)
  "Create a git worktree at PATH and switch to a perspective named after it."
  (agent-shell-worktree-create path)
  (persp-switch (file-name-nondirectory path)))

(defun bf-config--agent-maybe-notify (buffer body)
  "Notify BODY for agent BUFFER, unless the user is looking at it."
  (when (and bf-config-agent-notify
             (not (and (frame-focus-state)
                       (eq buffer (window-buffer (selected-window))))))
    (funcall bf-config-agent-notify-function (buffer-name buffer) body)))

(defun bf-config--agent-subscribe ()
  "Notify when this agent shell finishes a turn or asks for permission."
  (let ((buffer (current-buffer)))
    (pcase-dolist (`(,event . ,body) '((turn-complete . "Finished")
                                       (permission-request . "Needs permission")))
      (agent-shell-subscribe-to
       :shell-buffer buffer
       :event event
       :on-event (lambda (_) (bf-config--agent-maybe-notify buffer body))))))

(defun bf-config--agent-return ()
  "Run the command RET runs at point, such as opening a link."
  (interactive)
  (call-interactively (key-binding (kbd "RET"))))

(use-package agent-shell
  :ensure t
  :commands (agent-shell-interrupt agent-shell-set-session-model
             agent-shell-set-session-mode agent-shell-send-file
             agent-shell-show-usage agent-shell-help-menu
             agent-shell-switch-buffer agent-shell-copy-last-output
             agent-shell-jump-to-latest-permission-button-row)
  :custom
  (agent-shell-agent-configs #'bf-config--agent-installed-configs)
  ;; Keep the code in view: the other window, or a new one on the right.
  (agent-shell-display-action
   '((display-buffer-reuse-window display-buffer-use-some-window
      display-buffer-in-direction)
     (direction . right)
     (inhibit-same-window . t)))
  (agent-shell-preferred-agent-config
   (and bf-config-agent-preferred (cons 'preselect bf-config-agent-preferred)))
  (agent-shell-dot-subdir-function #'bf-config--agent-data-dir)
  (agent-shell-transcript-file-path-function nil)
  (agent-shell-worktree-create-function #'bf-config--agent-worktree-create)
  (agent-shell-show-cost-indicator t)
  (agent-shell-show-usage-at-turn-end t)
  (shell-maker-root-path (bf-config-var-file "shell-maker/"))
  :config
  (add-hook 'agent-shell-mode-hook #'bf-config--agent-subscribe)
  ;; evil-collection's agent-shell module sets up evil; these fill its
  ;; gaps.  Its normal-state RET is shell-maker's, which skips the queue.
  ;; It binds <return> too, which hides RET on links and fold headers in
  ;; a GUI: run what RET runs at point instead.  Its comint prompt jumps
  ;; stop mid-line here, so move by agent-shell's blocks and items.
  (with-eval-after-load 'evil
    (declare-function evil-define-key "evil-core")
    (declare-function evil-set-initial-state "evil-core")
    (defvar agent-shell-mode-map)
    (evil-define-key 'normal agent-shell-mode-map (kbd "RET") #'agent-shell-submit)
    (evil-define-key '(normal insert) agent-shell-mode-map
      [return] #'bf-config--agent-return)
    (evil-define-key '(normal motion) agent-shell-mode-map
      "[[" #'evil-backward-section-begin
      "]]" #'evil-forward-section-begin
      "gk" #'agent-shell-previous-item
      "gj" #'agent-shell-next-item)
    (evil-set-initial-state 'agent-shell-viewport-edit-mode 'insert)))

(provide 'bf-config-agents)
;;; bf-config-agents.el ends here
