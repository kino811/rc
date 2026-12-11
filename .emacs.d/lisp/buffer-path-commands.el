;;; buffer-path-commands.el --- Copy or insert the buffer name and path -*- lexical-binding: t -*-

;; Shared by myInit.org (full config) and quick-init.el (emacs-q).
;;
;; `my/buffer-path-commands-setup-keys' binds:
;;   C-c i b n  insert the buffer name (in the minibuffer: of the buffer the
;;              minibuffer was started from)
;;   C-c i b p  insert the current file path, or the directory (in dired:
;;              the file on the cursor line)
;;   C-c c p    copy the Org heading path on an Org heading, otherwise the
;;              current file path or directory (in dired: the file on the
;;              cursor line)
;;   C-c c n    copy the buffer name

;;; Code:

(declare-function copyit-file-pathname "copyit" (&optional file-path))
(declare-function dired-get-filename "dired" (&optional localp no-error-if-not-filep))
(declare-function org-at-heading-p "org" (&optional invisible-not-ok))
(declare-function org-before-first-heading-p "org" ())
(declare-function org-get-outline-path "org" (&optional with-self use-cache))

(defun current-buffer-name()
  "get current buffer name."
  (interactive)
  (insert (buffer-name (window-buffer (minibuffer-selected-window))))
  )

(defun my/current-buffer-file-or-directory ()
  "Return the current file path, or the current directory with a trailing slash.
In dired, return the absolute path of the file or directory on the cursor
line (the dired directory on a line without one, such as the header).
In the minibuffer, use the buffer the minibuffer was started from (as
`current-buffer-name' does), not the minibuffer itself."
  (with-current-buffer (if (minibufferp)
                           (window-buffer (minibuffer-selected-window))
                         (current-buffer))
    (or (and (derived-mode-p 'dired-mode)
             (dired-get-filename nil t))
        buffer-file-name
        (file-name-as-directory (expand-file-name default-directory)))))

(defun my/insert-current-buffer-file-or-directory ()
  "Insert the current file path, or the current directory."
  (interactive)
  (insert (my/current-buffer-file-or-directory)))

(defun my/copy-current-buffer-file-path ()
  "Copy the current file path, or the current directory, to the kill ring."
  (interactive)
  (require 'copyit)
  (let ((path (my/current-buffer-file-or-directory)))
    (copyit-file-pathname path)
    (message "Copied path: %s" path)))

(defun my/org-copy-heading-path ()
  "Copy the current Org heading path to the kill ring."
  (interactive)
  (unless (derived-mode-p 'org-mode)
    (user-error "Not in org-mode"))
  (when (org-before-first-heading-p)
    (user-error "Not in a heading"))
  (let* ((path-elements (org-get-outline-path t))
         (path (string-join
                (mapcar (lambda (heading)
                          (format "`%s`"
                                  (substring-no-properties heading)))
                        path-elements)
                " / ")))
    (kill-new path)
    (message "Copied heading path: %s" path)))

(defun my/copy-path ()
  "Copy the path for the current context."
  (interactive)
  (if (and (derived-mode-p 'org-mode)
           (org-at-heading-p))
      (my/org-copy-heading-path)
    (my/copy-current-buffer-file-path)))

(defun my/copy-current-buffer-name ()
  "Copy the current buffer's name to the kill ring."
  (interactive)
  (let ((name (buffer-name)))
    (kill-new name)
    (message "Copied buffer name: %s" name)))

(defun my/buffer-path-commands-setup-keys ()
  "Bind the C-c i b and C-c c keys for buffer names and paths."
  (global-set-key (kbd "C-c i b n") 'current-buffer-name)
  (global-set-key (kbd "C-c i b p") 'my/insert-current-buffer-file-or-directory)
  (global-set-key (kbd "C-c c p") 'my/copy-path)
  (global-set-key (kbd "C-c c n") 'my/copy-current-buffer-name))

(provide 'buffer-path-commands)
;;; buffer-path-commands.el ends here
