;;; bf-config-packages.el --- Package management -*- lexical-binding: t; -*-

;;; Commentary:

;; package.el + use-package, with archives chosen by
;; `bf-config-package-channel'.

;;; Code:

(require 'package)

;;;; Archives

(defconst bf-config-package-archives
  '(("gnu"          . "https://elpa.gnu.org/packages/")
    ("nongnu"       . "https://elpa.nongnu.org/nongnu/")
    ("melpa-stable" . "https://stable.melpa.org/packages/")
    ("melpa"        . "https://melpa.org/packages/"))
  "Every archive the configuration may use.")

(defconst bf-config-package-channel-priorities
  '((edge   . (("melpa" . 3) ("gnu" . 2) ("nongnu" . 1)))
    (stable . (("gnu" . 3) ("nongnu" . 2) ("melpa-stable" . 1) ("melpa" . 0))))
  "Archive priorities for each `bf-config-package-channel'.
A channel uses only the archives it lists.")

(defcustom bf-config-package-channel 'edge
  "Which builds of third-party packages to prefer.
`edge' prefers MELPA, built from the latest commit, then releases
from GNU ELPA and NonGNU ELPA.
`stable' prefers releases: GNU ELPA, NonGNU ELPA, then MELPA Stable,
built from the latest tag, and MELPA only for packages without tags.

MELPA versions are dates, so they always look newer than releases:
switching channel does not replace installed packages.  Reinstall
them to move them.

Set it in `bf-config-local-preload-file'."
  :type '(choice (const :tag "Latest commits first (MELPA)" edge)
                 (const :tag "Releases first (GNU, NonGNU, MELPA Stable)" stable))
  :group 'bf-config)

(defun bf-config-package-configure-archives ()
  "Set the package archives according to `bf-config-package-channel'."
  (let ((priorities (alist-get bf-config-package-channel
                               bf-config-package-channel-priorities)))
    (unless priorities
      (user-error "Unknown package channel: %S" bf-config-package-channel))
    (setq package-archive-priorities priorities
          package-archives
          (seq-filter (lambda (archive) (assoc (car archive) priorities))
                      bf-config-package-archives))))

(bf-config-package-configure-archives)

;;;; Installation

;; MELPA builds straight from upstream repositories; GNU and NonGNU
;; ELPA are curated by the Emacs maintainers.
(setq package-review-policy '((archive "melpa") (archive "melpa-stable")))

(setq package-native-compile t)

;;;; Quickstart

;; Each install regenerates the quickstart file, which calls
;; `package-initialize' and warns while Emacs starts.  During startup
;; installs only delete the file; it is regenerated once afterwards.
(defun bf-config--package-enable-quickstart ()
  "Enable package quickstart, regenerating its file if it is missing."
  (setq package-quickstart t)
  (unless (file-exists-p package-quickstart-file)
    (package-quickstart-refresh)))

(setq package-quickstart nil)
(add-hook 'after-init-hook #'bf-config--package-enable-quickstart)

;;;; use-package

;; Read when use-package is loaded.
(setq use-package-enable-imenu-support t)

(require 'use-package)

(provide 'bf-config-packages)
;;; bf-config-packages.el ends here
