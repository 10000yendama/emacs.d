;;; sensitive-mode.el --- Disable backups for sensitive files -*- lexical-binding: t; -*-

;; http://anirudhsasikumar.net/blog/2005.01.21.html

(define-minor-mode sensitive-mode
  "For sensitive files like password lists.
It disables backup creation and auto saving.
With no argument, this command toggles the mode.
Non-null prefix argument turns on the mode.
Null prefix argument turns off the mode."
  :init-value nil
  :lighter " Sensitive"
  :keymap nil
  (if sensitive-mode
      (progn
        ;; disable backups
        (setq-local backup-inhibited t)
        ;; disable auto-save
        (when auto-save-default
          (auto-save-mode -1)))
    ;; resort to default value of backup-inhibited
    (kill-local-variable 'backup-inhibited)
    ;; resort to default auto save setting
    (when auto-save-default
      (auto-save-mode 1))))


(provide 'sensitive-mode)
