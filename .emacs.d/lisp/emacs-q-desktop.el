;;; emacs-q-desktop.el --- Per-folder desktop sessions for emacs-q -*- lexical-binding: t -*-

;; Used by quick-init.el (windows/bin/emacs-q) only.  Tested by
;; tests/emacs-q-desktop-tests.el.
;;
;; When emacs-q is started without arguments, the open buffers and window
;; layout are kept per start folder:
;;   - at startup, if a session was saved for the folder, ask whether to
;;     restore it;
;;   - on exit (and every 5 minutes), save the session for the folder.
;; With arguments (emacs-q FILE as an editor: Claude Code Ctrl+G, herdr
;; prefix+e, yazi) nothing is read or saved, so temporary files never end up
;; in a session.
;;
;; Sessions live in ~/.emacs.d/emacs-q-desktops/<folder path>/, not in the
;; folder itself, so git or Perforce workspaces get no .emacs.desktop files.
;; They are separate from the full config's ~/.emacs.d/.emacs.desktop.
;;
;; desktop.el's lock keeps two emacs-q in the same folder apart: while another
;; live Emacs holds the folder's session, this one neither restores nor saves
;; it.  If restoring is declined, the saved session is left untouched.

;;; Code:

(declare-function desktop-owner "desktop" (&optional dirname))
(declare-function desktop-claim-lock "desktop" (&optional dirname))
(declare-function desktop-read "desktop" (&optional dirname ask))
(declare-function desktop-save "desktop" (dirname &optional release only-if-changed version))
(defvar desktop-base-file-name)
(defvar desktop-restore-in-current-display)

(defvar my/emacs-q-desktop-root
  (expand-file-name "emacs-q-desktops" user-emacs-directory)
  "Directory holding one session directory per start folder.")

(defvar my/emacs-q-desktop-dir nil
  "Session directory this Emacs saves to, or nil when it does not save.")

(defvar my/emacs-q-desktop--timer nil)

(defun my/emacs-q-desktop-dir-for (folder)
  "Return the session directory for FOLDER under `my/emacs-q-desktop-root'.
The name is the readable folder path plus a hash of it, so folders whose
readable forms collide (c:/a/b and c:/a!b) still get separate sessions.
On Windows the path is compared case-insensitively."
  (let* ((path (directory-file-name (expand-file-name folder)))
         (key (if (memq system-type '(windows-nt ms-dos)) (downcase path) path)))
    (file-name-as-directory
     (expand-file-name
      (format "%s-%s"
              (replace-regexp-in-string "[/\\\\:]" "!" key)
              (substring (md5 key) 0 8))
      my/emacs-q-desktop-root))))

(defun my/emacs-q-desktop--live-owner (dir)
  "Return the PID of another live Emacs holding DIR's session lock, or nil."
  (let ((pid (desktop-owner dir)))
    (and pid (/= pid (emacs-pid)) (process-attributes pid) pid)))

(defun my/emacs-q-desktop--buffer-count (file)
  "Return the number of buffers saved in desktop FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (how-many "^(desktop-create-buffer" (point-min) (point-max))))

(defun my/emacs-q-desktop-save ()
  "Save the session for this Emacs's start folder, if it keeps one."
  (when my/emacs-q-desktop-dir
    (desktop-save my/emacs-q-desktop-dir)))

(defun my/emacs-q-desktop--save-and-release ()
  "Save the session and release its lock (for `kill-emacs-hook')."
  (when my/emacs-q-desktop-dir
    (desktop-save my/emacs-q-desktop-dir t)))

(defun my/emacs-q-desktop-start (folder)
  "Restore (after asking) and from now on save the session for FOLDER."
  (require 'desktop)
  (setq desktop-restore-in-current-display t)
  (let* ((dir (my/emacs-q-desktop-dir-for folder))
         (file (expand-file-name desktop-base-file-name dir))
         (owner (my/emacs-q-desktop--live-owner dir)))
    (cond
     (owner
      (message "emacs-q session for %s is in use by Emacs %d; not saving it"
               (abbreviate-file-name folder) owner))
     ((file-exists-p file)
      (if (y-or-n-p (format "Restore the emacs-q session for %s (%d buffers)? "
                            (abbreviate-file-name folder)
                            (my/emacs-q-desktop--buffer-count file)))
          (progn
            (desktop-read dir)
            (setq my/emacs-q-desktop-dir dir))
        (message "Kept the saved session for %s; this Emacs will not save it"
                 (abbreviate-file-name folder))))
     (t
      (make-directory dir t)
      (desktop-claim-lock dir)
      (setq my/emacs-q-desktop-dir dir)))
    (when my/emacs-q-desktop-dir
      (add-hook 'kill-emacs-hook #'my/emacs-q-desktop--save-and-release)
      (setq my/emacs-q-desktop--timer
            (run-with-timer 300 300 #'my/emacs-q-desktop-save)))
    my/emacs-q-desktop-dir))

(provide 'emacs-q-desktop)
;;; emacs-q-desktop.el ends here
