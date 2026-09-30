;;; bf-config-custom-vars.el --- Biagio's Emacs Configuration
;;; Commentary:
;;;   Setting custom vars.
;;;   Custom configuration here.

;;; Code:
(require 'bf-config-vars)

(defun bf-config--custom-vars ()
  "Add custom variable settings here."
  (setq bf-config-general-packages-evil t)
  (setq bf-config-theme-with-display 'doom-palenight)
  (setq bf-config-theme-with-console 'doom-palenight)
  (setq bf-config-theme-font "Source Code Pro-10:slant=normal")
  (setq bf-config-general-settings-quick-file "~/Documents/notes.org"))

(provide 'bf-config-custom-vars)
;;; bf-config-custom-vars.el ends here
