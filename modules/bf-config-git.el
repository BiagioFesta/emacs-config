;;; bf-config-git.el --- Git -*- lexical-binding: t; -*-

;;; Commentary:

;; magit for git, forge for GitHub pull requests and issues in magit
;; (signed in through gh),
;; diff-hl for change markers in buffers and dired.

;;; Code:

(use-package magit
  :ensure t
  :defer t)

;;;; forge

(defvar bf-config--gh-tokens nil
  "Tokens from `gh auth token', as (HOST TOKEN . TIME), kept in memory only.")

(defun bf-config--gh-token (host _username _package &optional _nocreate forge)
  "Return gh's token for GitHub HOST, reused for five minutes.
Return nil for other FORGEs, so ghub looks them up as usual."
  (when (memq forge '(nil github))
    (let* ((gh-host (if (equal host "api.github.com")
                        "github.com"
                      (car (split-string host "/"))))
           (cached (alist-get gh-host bf-config--gh-tokens nil nil #'equal)))
      (if (and cached (< (float-time (time-since (cdr cached))) 300))
          (car cached)
        (with-temp-buffer
          (unless (and (executable-find "gh")
                       (eql 0 (call-process "gh" nil '(t nil) nil
                                            "auth" "token" "--hostname" gh-host)))
            (user-error "No GitHub token for %s: run `gh auth login'" gh-host))
          (let ((token (string-trim (buffer-string))))
            (setf (alist-get gh-host bf-config--gh-tokens nil nil #'equal)
                  (cons token (current-time)))
            token))))))

;; Pull requests and issues in magit.  Every status refresh reads them
;; from forge's database, so discussions are left out.
(use-package forge
  :ensure t
  :after magit
  :functions forge-insert-discussions
  :init
  ;; evil-collection binds forge's keys (@).  forge's own defaults must be
  ;; off before magit loads, or they clash with evil-collection's magit.
  (setq forge-add-default-bindings nil)
  :custom
  (forge-database-file (bf-config-var-file "forge-database.sqlite"))
  :config
  (remove-hook 'magit-status-sections-hook #'forge-insert-discussions)
  ;; GitHub tokens come from gh's login: ghub has no hook for this, only
  ;; its private lookup function.
  (advice-add 'ghub--token :before-until #'bf-config--gh-token))

(use-package diff-hl
  :ensure t
  :custom
  ;; The Markdown preview is a clean reading view.
  (diff-hl-global-modes '(not image-mode markdown-ts-view-mode))
  :hook ((after-init . global-diff-hl-mode)
         (dired-mode . diff-hl-dired-mode-unless-remote)
         (magit-post-refresh . diff-hl-magit-post-refresh)))

(provide 'bf-config-git)
;;; bf-config-git.el ends here
