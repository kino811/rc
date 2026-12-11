;;; server-commands.el --- Named Emacs servers that recover from stale files -*- lexical-binding: t -*-

;; Shared by myInit.org (full config) and lisp/emacs-q-server.el (emacs-q).
;;
;; Server names in use:
;;   server      GUI Emacs (full config)
;;   term        Windows terminal Emacs with the full config (emacs -nw)
;;   q-FOLDER    emacs-q started in FOLDER (q-FOLDER-2, -3 ... when taken),
;;               see lisp/emacs-q-server.el
;;
;; `server-running-p' only checks whether the server file exists
;; (especially in TCP mode, the default on Windows), not whether the
;; process that created it is still alive.  If a previous Emacs was killed
;; abnormally (crash, force-kill, etc.), the stale server file survives
;; and fools `server-running-p' into believing a server is already up, so
;; a fresh Emacs never starts its own server.  To avoid hijacking a
;; genuinely running server while still recovering from stale files, the
;; PID recorded in the server file is checked with `process-attributes'
;; (works the same way on Windows and macOS/Linux) before the file is
;; deleted.

;;; Code:

(require 'server)

(defun my/server-file-path (&optional name)
  "Return the path to the server file of server NAME (default `server-name')."
  (expand-file-name (or name server-name)
                    (or server-socket-dir
                        (locate-user-emacs-file "server"))))

(defun my/server-file-stale-p (&optional name)
  "Return non-nil if server NAME's file exists but its process is dead.
NAME defaults to `server-name'.  Works cross-platform via
`process-attributes'."
  (let ((file (my/server-file-path name)))
    (and (file-exists-p file)
         (with-temp-buffer
           (insert-file-contents file)
           (goto-char (point-min))
           (let* ((first-line (buffer-substring (line-beginning-position)
                                                (line-end-position)))
                  (pid (car (last (split-string first-line)))))
             (and pid
                  (string-match-p "\\`[0-9]+\\'" pid)
                  (not (process-attributes (string-to-number pid)))))))))

(defun my/server-name-free-p (name)
  "Return non-nil if no live Emacs serves NAME.
A stale server file left by a dead Emacs is deleted first."
  (when (my/server-file-stale-p name)
    (delete-file (my/server-file-path name)))
  (not (server-running-p name)))

(defun my/server-default-name ()
  "Return the server name this Emacs should use at startup.
A terminal Emacs on Windows (emacs -nw) uses \"term\" so that it does not
collide with the GUI Emacs, which owns the default name \"server\"."
  (if (and (eq system-type 'windows-nt) (not (display-graphic-p)))
      "term"
    "server"))

(defun my/server-running-here-p ()
  "Return non-nil if this Emacs is currently serving emacsclient."
  (and (boundp 'server-process)
       (processp server-process)
       (process-live-p server-process)))

(defun my/server-connect-command (name)
  "Return the emacsclient command line that reaches server NAME."
  (if (equal name "server")
      "emacsclient FILE"
    (format "emacsclient --server-file=%s FILE" name)))

(defun my/server-start-if-free ()
  "Start the server named `server-name' unless one is already running.
A stale server file left by a dead Emacs is removed first."
  (when (my/server-name-free-p server-name)
    (server-start)))

(defun my/server-start-named ()
  "Report this Emacs's server name, or ask for a name and start a server.
If this Emacs already serves emacsclient, only report the server name and
how to connect.  Otherwise read a name; an empty name selects the default
server name \"server\".  Refuse if that server runs in another Emacs."
  (interactive)
  (if (my/server-running-here-p)
      (message "This Emacs serves \"%s\" (connect with: %s)"
               server-name (my/server-connect-command server-name))
    (let* ((input (string-trim
                   (read-string "Server name (empty = default \"server\"): ")))
           (name (if (string-empty-p input) "server" input)))
      (unless (my/server-name-free-p name)
        (user-error "Server \"%s\" is already running in another Emacs" name))
      (setq server-name name)
      (server-start)
      (message "Started server \"%s\" (connect with: %s)"
               name (my/server-connect-command name)))))

(provide 'server-commands)
;;; server-commands.el ends here
