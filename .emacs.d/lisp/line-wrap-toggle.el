;;; line-wrap-toggle.el --- Toggle wrapping and truncating long lines -*- lexical-binding: t -*-

;; Shared by myInit.org (full config) and quick-init.el (emacs-q).
;;
;; Both configs turn on `global-visual-line-mode', so a wide Org table
;; wraps and its columns no longer line up.  `my/line-wrap-toggle-setup-keys'
;; binds:
;;   C-c t w  in this buffer, switch between wrapping long lines
;;            (`visual-line-mode') and truncating them (one screen line
;;            per line, scroll sideways with C-x < / C-x > or by moving
;;            point)

;;; Code:

(defun my/toggle-line-wrap ()
  "Switch this buffer between wrapping and truncating long lines."
  (interactive)
  (if (or visual-line-mode (not truncate-lines))
      (progn
        (visual-line-mode -1)
        (setq-local truncate-lines t)
        (message "Long lines: truncated (C-c t w to wrap)"))
    (setq-local truncate-lines nil)
    (visual-line-mode 1)
    (message "Long lines: wrapped (C-c t w to truncate)")))

(defun my/line-wrap-toggle-setup-keys ()
  "Bind C-c t w to `my/toggle-line-wrap'."
  (global-set-key (kbd "C-c t w") #'my/toggle-line-wrap))

(provide 'line-wrap-toggle)
;;; line-wrap-toggle.el ends here
