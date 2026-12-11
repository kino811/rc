;;; emacs-q-server.el --- A server per emacs-q, named after its folder -*- lexical-binding: t -*-

;; Used by quick-init.el (emacs-q).
;;
;; An emacs-q started by hand serves a short name taken from the folder it
;; was started in, so that an AI agent (or a person) in another pane can
;; reach it with emacsclient:
;;
;;   folder d:/repo/myproject  ->  server q-myproject
;;                               (q-myproject-2, -3 ... while that name is
;;                               taken by another live Emacs)
;;
;;   emacsclient --server-file=q-myproject -n +120 foo.cpp   open a file there
;;   emacsclient --server-file=q-myproject --eval "(buffer-name)"
;;
;; Windows Emacs cannot open a frame on another console, so `emacsclient -t'
;; from another pane does not work; the file opens in the pane where this
;; emacs-q runs.
;;
;; The name is shown on a one-line tab bar at the top of the frame (not per
;; window like the mode line) and, inside herdr, as the pane's title
;; (`herdr pane get PANE' / `herdr pane list' report "title": "emacs-q
;; server: q-myproject"), so an agent told "the emacs-q in that pane" can
;; find it.  `my/emacs-q-server-info' shows the name and copies it;
;; windows/bin/emacs-q-servers lists all running emacs-q servers.
;;
;; No server is started when EMACS_Q_NO_SERVER is set: claude-editor.cmd
;; sets it, since an emacs-q opened as Claude Code's editor is short-lived.

;;; Code:

(require 'server-commands)

(defvar my/emacs-q-server-directory nil
  "Folder this emacs-q was started in (the source of its server name).")

(defun my/emacs-q-server-base-name (directory)
  "Return the server name for DIRECTORY: q- and the folder name.
Only lowercase letters, digits, `.', `_' and `-' are kept (other runs
become `-'), and at most 30 characters of the folder name are used."
  (let* ((folder (file-name-nondirectory
                  (directory-file-name (expand-file-name directory))))
         (clean (downcase (replace-regexp-in-string
                           "[^A-Za-z0-9._-]+" "-" folder)))
         (clean (string-trim clean "[-.]+" "[-.]+"))
         (clean (if (> (length clean) 30)
                    (string-trim-right (substring clean 0 30) "[-.]+")
                  clean)))
    (concat "q-" (if (string-empty-p clean) "root" clean))))

(defun my/emacs-q-server-pick-name (base)
  "Return BASE, or BASE-2, BASE-3 ..., the first name no live Emacs serves."
  (let ((n 1)
        name)
    (while (progn
             (setq name (if (= n 1) base (format "%s-%d" base n)))
             (and (not (my/server-name-free-p name)) (< n 99)))
      (setq n (1+ n)))
    name))

(defun my/emacs-q-server-tab-bar-label ()
  "Tab bar item that shows this emacs-q's server name."
  `((emacs-q-server menu-item
                    ,(if (my/server-running-here-p)
                         (format " emacs-q server: %s " server-name)
                       " emacs-q (no server) ")
                    ignore)))

(defun my/emacs-q-server-show-on-tab-bar ()
  "Use the tab bar as a one-line status bar at the top of the frame.
It shows only the server name, no tabs."
  (setq tab-bar-format '(my/emacs-q-server-tab-bar-label)
        tab-bar-show t)
  (tab-bar-mode 1))

(defun my/emacs-q-server--herdr-title (title)
  "Show TITLE on this herdr pane, or clear it when TITLE is nil.
Uses display-only pane metadata, which `herdr pane get' and `herdr pane
list' report as \"title\", so an agent can find the server of the emacs-q
in a pane.  Setting runs in the background; clearing (at exit) waits up
to 2 seconds.  Does nothing outside herdr."
  (let ((pane (getenv "HERDR_PANE_ID"))
        (herdr (or (getenv "HERDR_BIN_PATH") (executable-find "herdr"))))
    (when (and pane herdr (file-exists-p herdr))
      (let ((args (append (list "pane" "report-metadata" pane
                                "--source" "herdr:emacs-q")
                          (if title (list "--title" title)
                            (list "--clear-title")))))
        (if title
            (make-process :name "emacs-q-herdr-title" :buffer nil
                          :noquery t :connection-type 'pipe
                          :command (cons herdr args))
          (let ((proc (make-process :name "emacs-q-herdr-title" :buffer nil
                                    :noquery t :connection-type 'pipe
                                    :command (cons herdr args)))
                (deadline (+ (float-time) 2)))
            (while (and (process-live-p proc) (< (float-time) deadline))
              (accept-process-output proc 0.1))))))))

(defun my/emacs-q-server--clear-herdr-title ()
  "Clear the herdr pane title set at startup (for `kill-emacs-hook')."
  (ignore-errors (my/emacs-q-server--herdr-title nil)))

(defun my/emacs-q-server-start (directory)
  "Start this emacs-q's server, named after DIRECTORY, and show the name.
The name goes on the tab bar at the top and, inside herdr, on the pane's
title."
  (setq my/emacs-q-server-directory
        (file-name-as-directory (expand-file-name directory)))
  (setq server-name (my/emacs-q-server-pick-name
                     (my/emacs-q-server-base-name directory)))
  (server-start)
  (my/emacs-q-server-show-on-tab-bar)
  (when (my/server-running-here-p)
    (ignore-errors
      (my/emacs-q-server--herdr-title (format "emacs-q server: %s" server-name))
      (add-hook 'kill-emacs-hook #'my/emacs-q-server--clear-herdr-title))
    (message "emacs-q server: %s (emacsclient --server-file=%s)"
             server-name server-name)))

(defun my/emacs-q-server-describe ()
  "Return \"NAME PID FOLDER\" for windows/bin/emacs-q-servers."
  (format "%s %d %s" server-name (emacs-pid)
          (or my/emacs-q-server-directory default-directory)))

(defun my/emacs-q-server-info ()
  "Show this emacs-q's server name and how to reach it; copy the name."
  (interactive)
  (if (not (my/server-running-here-p))
      (message "This emacs-q has no server (started as an editor?)")
    (kill-new server-name)
    (message "Server %s (copied), folder %s.  emacsclient --server-file=%s -n FILE"
             server-name my/emacs-q-server-directory server-name)))

(provide 'emacs-q-server)
;;; emacs-q-server.el ends here
