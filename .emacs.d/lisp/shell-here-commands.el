;;; shell-here-commands.el --- Shell and Eshell for the current directory -*- lexical-binding: t -*-

;; Shared by myInit.org (full config) and quick-init.el (emacs-q).
;;
;; `my/shell-here-commands-setup-keys' binds:
;;   C-c o s s  open a shell for the current directory (or switch to it)
;;   C-c o s e  toggle the directory Eshell buffer in the selected window
;;              (needs the eshell-toggle package on `load-path')

;;; Code:

(require 'seq)

(declare-function comint-check-proc "comint" (buffer))
(declare-function eshell-toggle--make-buffer-name "eshell-toggle" ())
(declare-function eshell-toggle--new-buffer "eshell-toggle" (buf-name))
(defvar eshell-toggle--toggle-buffer-p)

(defun my/shell-here ()
  "Open a shell for the current directory in the selected window."
  (interactive)
  (let* ((directory (file-name-as-directory
                     (expand-file-name default-directory)))
         (normalized-directory
          (if (eq system-type 'windows-nt)
              (downcase directory)
            directory))
         (shell-buffer
          (seq-find
           (lambda (buffer)
             (with-current-buffer buffer
               (and (derived-mode-p 'shell-mode)
                    (comint-check-proc buffer)
                    (equal
                     (if (eq system-type 'windows-nt)
                         (downcase
                          (file-name-as-directory
                           (expand-file-name default-directory)))
                       (file-name-as-directory
                        (expand-file-name default-directory)))
                     normalized-directory))))
           (buffer-list))))
    (if shell-buffer
        (switch-to-buffer shell-buffer)
      (let ((default-directory directory))
        (shell
         (generate-new-buffer-name
          (format "*shell: %s*"
                  (file-name-nondirectory
                   (directory-file-name directory)))))))))

(defun my/eshell-toggle-current-window (&optional keep-visible)
  "Toggle the directory Eshell buffer in the selected window.

If KEEP-VISIBLE is non-nil, keep the current Eshell buffer visible."
  (interactive)
  (require 'eshell-toggle)
  (if eshell-toggle--toggle-buffer-p
      (unless keep-visible
        (switch-to-prev-buffer))
    (let ((buffer-name (eshell-toggle--make-buffer-name)))
      (if (get-buffer buffer-name)
          (switch-to-buffer buffer-name)
        (eshell-toggle--new-buffer buffer-name)
        (switch-to-buffer buffer-name)))))

(defun my/shell-here-commands-setup-keys ()
  "Bind C-c o s s (shell here) and C-c o s e (Eshell toggle)."
  (global-set-key (kbd "C-c o s s") #'my/shell-here)
  (global-set-key (kbd "C-c o s e") #'my/eshell-toggle-current-window))

(provide 'shell-here-commands)
;;; shell-here-commands.el ends here
