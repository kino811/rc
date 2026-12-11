;;; quick-init.el --- Minimal fast config for terminal Emacs on Windows -*- lexical-binding: t -*-

;; Loaded by windows/bin/emacs-q as `emacs -nw -Q -l quick-init.el'.
;; A quick editor (like nvim) that starts without package.el or the full
;; myInit.org.  A few packages already installed by the full config are
;; loaded straight from ~/.emacs.d/elpa (each is skipped when missing).
;; It does not write shared state files (recentf, savehist), so it never
;; conflicts with the full Emacs.  Its server has a name of its own
;; (q-FOLDER, see the Server section), never the full config's "server"
;; or "term".

;;; Code:

(defconst my/quick-directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory that holds quick-init.el (the .emacs.d folder of the rc repo).")

(defun my/quick-use-elpa (name)
  "Put the newest installed elpa package NAME on `load-path'.
Also load its autoloads file and add it to `custom-theme-load-path'.
Return the package directory, or nil when NAME is not installed.
This is much faster than `package-initialize', which activates every
installed package."
  (let ((dir (car (last (sort (file-expand-wildcards
                               (expand-file-name
                                (concat name "-[0-9]*")
                                (expand-file-name "elpa" user-emacs-directory)))
                              #'string<)))))
    (when (and dir (file-directory-p dir))
      (add-to-list 'load-path dir)
      (add-to-list 'custom-theme-load-path dir)
      (load (expand-file-name (concat name "-autoloads") dir) t t)
      dir)))

;;;; Customization file

;; `emacs -Q' has no init file, so answers saved through Customize (for
;; example `!' on the "local variables may not be safe" prompt, which adds
;; to `safe-local-variable-values') were lost on exit and asked again next
;; time.  Keep them in a file of its own, apart from the full config's
;; ~/.emacs.d/init.el.  It lives in the home folder, not in the rc repo,
;; because it holds machine-specific values.
;;
;; `custom-file' (the function) refuses to save while `user-init-file' is
;; nil, which is the case under -Q, even when the variable `custom-file' is
;; set.  This file is the init file of emacs-q, so say so; saves still go to
;; `custom-file', never to this file.
(setq user-init-file (or load-file-name buffer-file-name))
(setq custom-file (expand-file-name "emacs-q-custom.el" user-emacs-directory))
(load custom-file t t)

;;;; Language

;; Korean locale also sets `default-input-method' to korean-hangul
;; (toggle with C-\).
(when enable-multibyte-characters
  (set-language-environment "UTF-8")
  (set-locale-environment "ko_KR.UTF-8"))
(prefer-coding-system 'utf-8)

;; Windows console support (UTF-8 console, WezTerm carrier keys, C-z,
;; input freeze guard).  Must come after `set-locale-environment'.
;; lisp/ is put on `load-path' only later, so give `require' the file.
(let ((w32-tty (expand-file-name "lisp/w32-tty" my/quick-directory)))
  (if (require 'w32-tty w32-tty t)
      (my/w32-tty-setup)
    (message "w32-tty.el not found: %s" w32-tty)))

;;;; Look

(when (my/quick-use-elpa "spacemacs-theme")
  (load-theme 'spacemacs-dark t))
(setq inhibit-startup-screen t
      ring-bell-function #'ignore)
(menu-bar-mode -1)
(column-number-mode 1)
(global-visual-line-mode 1)
(global-display-line-numbers-mode 1)
(global-hl-line-mode 1)
;; A 16-color terminal maps the default hl-line color to bright green,
;; which hides the text on the current line.  Use black there.  (Not
;; `custom-set-faces', which would end up saved in `custom-file'.)
(when (and (not (display-graphic-p)) (< (display-color-cells) 256))
  (set-face-attribute 'hl-line nil :background "black"))

;; Highlight trailing whitespace in code buffers.
(define-minor-mode my:trailing-whitespace-mode
  "Simple minor mode to highlight trailing white spaces."
  :variable show-trailing-whitespace)
(add-hook 'prog-mode-hook #'my:trailing-whitespace-mode)

;;;; Editing

(setq make-backup-files nil)
(setq-default tab-width 4)
(setopt use-short-answers t)
(global-auto-revert-mode 1)
(delete-selection-mode 1)
(winner-mode 1)
(which-key-mode 1)
(defalias 'list-buffers 'ibuffer)
(global-set-key (kbd "C-c r") #'revert-buffer)

;; Emergency exit without Ctrl or Alt: when Ctrl/Alt keys stop reaching a
;; terminal emacs-q (seen with an editor opened by Claude Code), F12 still
;; works.  It asks y/n for each unsaved file, then exits normally, so an
;; edited Claude prompt can still be saved and the session hooks run.
;; Before exiting it logs the recent keys and the console state to
;; ~/.emacs-input-guard.log (see `my/w32-tty-log-diagnostics'), to find
;; the cause next time.
(defun my/quick-emergency-exit ()
  "Log diagnostics for stuck Ctrl/Alt keys, then `save-buffers-kill-emacs'."
  (interactive)
  (when (fboundp 'my/w32-tty-log-diagnostics)
    (message "F12: logging diagnostics before exit (a few seconds)...")
    (redisplay)
    (with-demoted-errors "Diagnostics failed: %S"
      (my/w32-tty-log-diagnostics "F12 exit")))
  (save-buffers-kill-emacs))
(unless (display-graphic-p)
  (global-set-key (kbd "<f12>") #'my/quick-emergency-exit))

;; Files with very long lines, and files over 1 MiB (read only, no undo,
;; fundamental-mode, no line numbers), stay responsive.
(global-so-long-mode 1)
(require 'large-file-setup (expand-file-name "lisp/large-file-setup" my/quick-directory) t)

;;;; Editing packages (same keys as the full config; load on first use)

(when (my/quick-use-elpa "expand-region")
  (if (display-graphic-p)
      (global-set-key (kbd "C-@") #'er/expand-region)
    ;; Windows console: wezterm.lua sends Ctrl+Shift+2 as C-S-<f6>.
    (when (eq system-type 'windows-nt)
      (global-set-key (kbd "<C-S-f6>") #'er/expand-region))))

(when (my/quick-use-elpa "avy")
  (global-set-key (kbd "C-c j j") #'avy-goto-char)
  (global-set-key (kbd "C-c j l") #'avy-goto-line))

(when (my/quick-use-elpa "multiple-cursors")
  (global-set-key (kbd "C-c e m c") #'mc/edit-lines))

(when (my/quick-use-elpa "browse-kill-ring")
  (global-set-key (kbd "C-c o k") #'browse-kill-ring))

;; bm visible bookmarks, same keys as the full config.  Neither config saves
;; them to a file (bm-buffer-persistence is nil), so they cannot clash.
(when (my/quick-use-elpa "bm")
  (global-set-key (kbd "C-c m m t") #'bm-toggle)
  (global-set-key (kbd "C-c m m n") #'bm-next)
  (global-set-key (kbd "C-c m m p") #'bm-previous)
  (global-set-key (kbd "C-c m m s a") #'bm-show-all)
  (global-set-key (kbd "C-c m m s s") #'bm-show))

;; The full config loads iedit at startup, which binds its C-; keys.  Bind
;; the same keys here instead so iedit loads only when used.  (iedit binds
;; the other three itself only when C-; is still free when it loads.)
(when (my/quick-use-elpa "iedit")
  (global-set-key (kbd "C-;") #'iedit-mode)
  (define-key esc-map (kbd "C-;") #'iedit-execute-last-modification) ; C-M-;
  (define-key help-map (kbd "C-;") #'iedit-mode-toggle-on-function)   ; C-h C-;
  (define-key isearch-mode-map (kbd "C-;") #'iedit-mode-from-isearch))

;; C-c e e: wrap the region or the thing at point with a pair, with the
;; same extra pairs as the full config.
(when (my/quick-use-elpa "emacs-surround")
  (global-set-key (kbd "C-c e e") #'emacs-surround)
  (with-eval-after-load 'emacs-surround
    (dolist (pair '(("~" . ("~" . "~")) ("=" . ("=" . "="))
                    ("`" . ("`" . "`")) ("<" . ("<" . ">"))
                    ("(" . ("(" . ")")) ("{" . ("{" . "}"))))
      (add-to-list 'emacs-surround-alist pair))))

;; back-button (C-x C-<left>/<right> and friends: previous/next cursor
;; position) costs about 0.2 s to turn on, so turn it on once Emacs has
;; been idle for 0.5 s instead of during startup.
(when (not (memq nil (mapcar #'my/quick-use-elpa
                              '("back-button" "nav-flash" "smartrep"
                                "list-utils" "persistent-soft" "pcache"))))
  (run-with-idle-timer 0.5 nil #'back-button-mode 1))

(my/quick-use-elpa "vundo")             ; M-x vundo

(when (my/quick-use-elpa "rainbow-delimiters")
  (add-hook 'prog-mode-hook #'rainbow-delimiters-mode)
  (add-hook 'org-mode-hook #'rainbow-delimiters-mode))

;;;; Completion and search (same keys as the full config)

;; ivy lets SPC insert a space, so C-x b can create a buffer with any
;; name (C-M-j uses the typed text as is).  Without ivy, fall back to the
;; built-in fido (there, M-j uses the typed text as is).
(if (my/quick-use-elpa "ivy")
    (progn
      (setq ivy-display-style 'fancy)
      (ivy-mode 1)
      (global-set-key (kbd "C-c C-r") #'ivy-resume))
  (fido-vertical-mode 1))

(when (my/quick-use-elpa "swiper")
  (global-set-key (kbd "C-c s s s") #'swiper)
  (global-set-key (kbd "C-c s s a") #'swiper-thing-at-point)
  (global-set-key (kbd "C-c s s e s") #'swiper-all)
  (global-set-key (kbd "C-c s s e a") #'swiper-all-thing-at-point))

;; Only these two counsel commands (C-c f g ripgrep, C-c f f find file),
;; not counsel-mode, which the full config also turns on.
(when (my/quick-use-elpa "counsel")
  (global-set-key (kbd "C-c f g") #'counsel-rg)
  (global-set-key (kbd "C-c f f") #'counsel-file-jump))

;; C-c s r r: rg (ripgrep) menu.
(when (and (my/quick-use-elpa "rg") (executable-find "rg"))
  (global-set-key (kbd "C-c s r r") #'rg-menu))

;;;; Shared commands in lisp/ (same folder as the full config's ~/.emacs.d/lisp)

(add-to-list 'load-path (expand-file-name "lisp" my/quick-directory))

;; M-x my/html-make-single-file, and C-c C-e h s in the Org export menu.
(require 'html-single-file nil t)

;; C-c i b n / C-c i b p insert, C-c c n / C-c c p copy the buffer name and
;; path (C-c c p copies the heading path on an Org heading).
(my/quick-use-elpa "copyit")            ; used by C-c c p
(when (require 'buffer-path-commands nil t)
  (my/buffer-path-commands-setup-keys))

;; C-c o s s shell for the current directory, C-c o s e Eshell toggle (the
;; full config's C-c o s p terminal and C-c o s a agent-shell are left out:
;; heavy, and emacs-q already runs inside a terminal).
(my/quick-use-elpa "dash")              ; required by eshell-toggle
(my/quick-use-elpa "eshell-toggle")     ; used by C-c o s e
(when (require 'shell-here-commands nil t)
  (my/shell-here-commands-setup-keys))

;; C-c t w: wrap or truncate long lines in this buffer (wide Org tables),
;; the same key as the full config.
(when (require 'line-wrap-toggle nil t)
  (my/line-wrap-toggle-setup-keys))

;; Window moves C-c w h/j/k/l, buffer swaps C-c w s h/j/k/l and buffer moves
;; C-c w m h/j/k/l, the same keys as the full config.
(when (require 'windmove-buffer nil t)
  (my/windmove-buffer-setup-keys))

;; C-c w o: pick a window by number (loads ace-window on first use).
(when (my/quick-use-elpa "ace-window")
  (global-set-key (kbd "C-c w o") #'ace-window))

;; Everything file search (C-c o e), same settings as the full config, but
;; lisp/everything.el loads on the first C-c o e instead of at startup.
;; Skipped when Everything's command line tool es.exe is not installed.
(let ((es "C:\\Program Files\\Everything\\es.exe"))
  (when (and (eq system-type 'windows-nt) (file-exists-p es))
    (setq everything-cmd es
          everything-ffap-integration nil)
    (autoload 'everything "everything" "Search files with Everything." t)
    (global-set-key (kbd "C-c o e") #'everything)))

;;;; Perforce (C-c p 4 prefix, same as the full config)

;; p4.el has no autoloaded commands, so C-c p 4 is first bound to a loader:
;; it loads p4.el, whose `p4-global-key-prefix' setter rebinds C-c p 4 to
;; `p4-prefix-map', and replays the keys, so the first C-c p 4 o still runs
;; `p4-opened'.  Setting the prefix before loading also keeps p4.el off its
;; default C-x p (the built-in project prefix).  p4 reads P4PORT, P4CLIENT
;; etc. from `p4 set' on every call, so P4V changes apply without a restart.
(when (my/quick-use-elpa "p4")
  (setq p4-global-key-prefix (kbd "C-c p 4"))
  (defun my/quick-p4-load-and-replay ()
    "Load p4.el, then run the key sequence that called this again."
    (interactive)
    (require 'p4)
    (setq unread-command-events
          (append (listify-key-sequence (this-command-keys-vector))
                  unread-command-events)))
  (global-set-key (kbd "C-c p 4") #'my/quick-p4-load-and-replay))

;;;; Org (loads only when an .org file is opened)

;; The same Org as the full config (elpa, newer than the built-in one), plus
;; the packages Babel needs.  Only load paths here; nothing is loaded yet.
(my/quick-use-elpa "org")
(my/quick-use-elpa "ob-mermaid")
(my/quick-use-elpa "gnuplot")

;; TODO keywords (TODO PROGRESS WAITING DONE), HTML export defaults, Babel
;; (plantuml, mermaid, python, ...) and Mermaid settings shared with the
;; full config; see lisp/org-common-setup.el.  Babel languages load when a
;; block of that language first runs, to keep opening an .org file fast.
(with-eval-after-load 'org
  (when (require 'org-common-setup nil t)
    (my/org-common-setup 'lazy-babel)))

(setq org-hide-emphasis-markers t)
(add-hook 'org-mode-hook #'org-indent-mode)
(when (my/quick-use-elpa "org-sticky-header")
  (add-hook 'org-mode-hook #'org-sticky-header-mode))

;; Same as the full config: <s TAB style templates, and C-c o a agenda.
(with-eval-after-load 'org
  (require 'org-tempo))
(global-set-key (kbd "C-c o a") #'org-agenda)

;;;; Dired

;; dired-x (C-x C-j dired-jump, omit mode, ...), loaded with dired as in the
;; full config, where dired-open pulls it in.
(with-eval-after-load 'dired
  (require 'dired-x))

;;;; Session per start folder

;; Started without arguments (not as someone's editor), keep the open
;; buffers and windows per start folder: ask to restore at startup, save on
;; exit.  See lisp/emacs-q-desktop.el.  `command-line-args-left' holds the
;; arguments after `-l quick-init.el'.
(when (and (null command-line-args-left)
           (require 'emacs-q-desktop nil t))
  (let ((folder default-directory))
    (add-hook 'emacs-startup-hook
              (lambda () (my/emacs-q-desktop-start folder)))))

;;;; Server

;; Each emacs-q serves a short name from its start folder (q-FOLDER, or
;; q-FOLDER-2 ... when taken) so an AI agent in another pane can reach it
;; with `emacsclient --server-file=q-FOLDER'.  The name is shown on a
;; one-line tab bar at the top; M-x my/emacs-q-server-info copies it.  Not
;; when opened as Claude Code's editor (claude-editor.cmd sets
;; EMACS_Q_NO_SERVER).  Started after the desktop restore (depth 90) so
;; the restored frame keeps the tab bar.  See lisp/emacs-q-server.el.
(when (and (not noninteractive)
           (not (getenv "EMACS_Q_NO_SERVER"))
           (require 'emacs-q-server nil t))
  (let ((folder default-directory))
    (add-hook 'emacs-startup-hook
              (lambda () (my/emacs-q-server-start folder))
              90)))

;;;; INI files

;; ini-mode, as in the full config; its autoloads map .ini to it.  Without
;; it the built-in conf-mode guesses the format and, for KEY=VALUE files
;; such as aidefault.ini, picks conf-javaprop-mode, whose comments are #,
;; so // comment lines get the key face.
(my/quick-use-elpa "ini-mode")

;;;; Markdown (loads only when an .md file is opened)

(when (my/quick-use-elpa "markdown-mode")
  ;; Same keys as the full config: subtree editing on the org arrow keys,
  ;; C-c <arrow> left free.
  (with-eval-after-load 'markdown-mode
    (define-key markdown-mode-map (kbd "M-<left>") #'markdown-promote)
    (define-key markdown-mode-map (kbd "M-<right>") #'markdown-demote)
    (define-key markdown-mode-map (kbd "M-<up>") #'markdown-move-up)
    (define-key markdown-mode-map (kbd "M-<down>") #'markdown-move-down)
    (define-key markdown-mode-map (kbd "C-c <left>") nil)
    (define-key markdown-mode-map (kbd "C-c <right>") nil)
    (define-key markdown-mode-map (kbd "C-c <up>") nil)
    (define-key markdown-mode-map (kbd "C-c <down>") nil)))

;;;; Google Translate (C-c t t t / a / q; loads on first use)

(when (and (my/quick-use-elpa "popup")
           (my/quick-use-elpa "google-translate"))
  (require 'google-translate-setup
           (expand-file-name "lisp/google-translate-setup" my/quick-directory) t))

;;; quick-init.el ends here
