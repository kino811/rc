;;; org-common-setup.el --- Org settings shared by the full config and emacs-q -*- lexical-binding: t -*-

;; Shared by myInit.org (full config) and quick-init.el (emacs-q).
;; Call `my/org-common-setup' once Org is loaded:
;;   - no `org-modules' (the default ol-gnus etc. made the first org-mode
;;     about 1 s slower);
;;   - TODO keywords TODO -> PROGRESS -> WAITING -> DONE, no blank line before
;;     a new heading or list item;
;;   - HTML export: 85% wide content, literal _ and ^, kept line breaks, broken
;;     links marked instead of stopping the export;
;;   - Babel: the languages in `my/org-babel-languages', plantuml/ditaa jars of
;;     this repo, <u <m <p templates, inline images redrawn after a block;
;;   - Mermaid: mmdc path, ~/.emacs.d/mermaid-config.json, and a white SVG
;;     background over the whole viewBox (`my/mermaid-add-svg-background').
;; With LAZY-BABEL (emacs-q), a language is loaded when one of its blocks is
;; first executed instead of all of them when Org loads.

;;; Code:

(declare-function org-export-derived-backend-p "ox" (backend &rest backends))
(declare-function org-babel-get-src-block-info "ob-core" (&optional no-eval datum))
(declare-function org-babel-do-load-languages "org" (sym value))
(declare-function org-redisplay-inline-images "org" ())
(defvar org-modules)
(defvar org-todo-keywords)
(defvar org-blank-before-new-entry)
(defvar org-html-head)
(defvar org-plantuml-jar-path)
(defvar org-ditaa-jar-path)
(defvar org-structure-template-alist)
(defvar org-babel-after-execute-hook)
(defvar org-babel-load-languages)
(defvar ob-mermaid-cli-path)
(defvar ob-mermaid-default-config-file)
;; Org export options that are `let'-bound below.  Declare them special so the
;; bindings stay dynamic under lexical-binding.
(defvar org-export-with-sub-superscripts)
(defvar org-export-preserve-breaks)
(defvar org-export-with-broken-links)

(defconst my/org-common-directory
  ;; `file-truename': loaded through the ~/.emacs.d/lisp link, the path
  ;; would otherwise point into ~/.emacs.d instead of this repo.
  (file-name-directory (file-truename (or load-file-name buffer-file-name)))
  "The lisp/ directory of the rc repo's .emacs.d.")

(defconst my/org-babel-languages
  '((emacs-lisp . t)
    (python . t)
    (C . t)
    (plantuml . t)
    (mermaid . t)
    (shell . t)
    (ditaa . t)
    (eshell . t)
    (gnuplot . t))
  "Org Babel languages enabled in both configs.")

;;;; Export

(defun my/org-export-html-default-options (original backend &rest args)
  "Use literal subscripts, preserve line breaks, and mark broken HTML links."
  (if (org-export-derived-backend-p backend 'html)
      (let ((org-export-with-sub-superscripts nil)
            (org-export-preserve-breaks t)
            (org-export-with-broken-links 'mark))
        (apply original backend args))
    (apply original backend args)))

;;;; Mermaid

(defun my/mermaid-cli-path ()
  "Return the Mermaid CLI executable path."
  (or (executable-find "mmdc.cmd")
      (executable-find "mmdc")
      (let ((npm-mmdc (and (getenv "APPDATA")
                           (expand-file-name "npm/mmdc.cmd"
                                             (getenv "APPDATA")))))
        (when (and npm-mmdc (file-executable-p npm-mmdc))
          npm-mmdc))
      "mmdc"))

(defun my/mermaid-add-svg-background (file)
  "Normalize Mermaid SVG FILE for Emacs and Confluence rendering."
  (when (and (string-equal (downcase (or (file-name-extension file) ""))
                           "svg")
             (file-exists-p file))
    (with-temp-buffer
      (insert-file-contents file)
      (let ((has-background
             (search-forward "data-org-babel-background=\"true\"" nil t)))
        (goto-char (point-min))
        (unless (re-search-forward "<svg[^>]*>" nil t)
          (error "Mermaid SVG has no root <svg> element: %s" file))
        (let* ((root-start (match-beginning 0))
               (root-end (match-end 0))
               (root (match-string-no-properties 0)))
          ;; viewBox="MIN-X MIN-Y WIDTH HEIGHT".  A flowchart has a 0 0
          ;; origin, but a sequenceDiagram starts at negative
          ;; coordinates (viewBox="-50 -10 1652 661"), so accept signed
          ;; and decimal numbers separated by spaces or commas.
          (unless (string-match
                   (let ((num "\\(-?[0-9]*\\.?[0-9]+\\(?:[eE][-+]?[0-9]+\\)?\\)")
                         (sep "[[:space:],]+"))
                     (concat "viewBox=\"[[:space:]]*" num sep num sep
                             num sep num "[[:space:]]*\""))
                   root)
            (error "Mermaid SVG has no usable viewBox: %s" file))
          (let ((min-x (match-string 1 root))
                (min-y (match-string 2 root))
                (width (match-string 3 root))
                (height (match-string 4 root)))
            (setq root
                  (replace-regexp-in-string
                   "[[:space:]]+width=\"[^\"]*\"" "" root))
            (setq root
                  (replace-regexp-in-string
                   "[[:space:]]+height=\"[^\"]*\"" "" root))
            (setq root
                  (replace-regexp-in-string
                   "[[:space:]]+style=\"[^\"]*\"" "" root))
            (setq root
                  (replace-regexp-in-string
                   "<svg"
                   (format "<svg width=\"%s\" height=\"%s\""
                           width height)
                   root))
            (delete-region root-start root-end)
            (goto-char root-start)
            (insert root)
            ;; Cover the whole viewBox, including a negative origin
            ;; (a 100% rect starts at 0,0 and leaves that part clear).
            (unless has-background
              (insert
               (format (concat "\n<rect x=\"%s\" y=\"%s\" width=\"%s\""
                               " height=\"%s\" fill=\"white\""
                               " data-org-babel-background=\"true\"/>")
                       min-x min-y width height)))
            (let ((coding-system-for-write buffer-file-coding-system))
              (write-region (point-min) (point-max) file nil 'silent))))))))

(defun my/org-babel-execute-mermaid-with-background (original body params)
  "Render Mermaid with ORIGINAL and add an SVG background when requested."
  (let ((result (funcall original body params))
        (file (cdr (assq :file params))))
    (when file
      (my/mermaid-add-svg-background
       (expand-file-name file default-directory)))
    result))

(defun my/org-common-setup-mermaid ()
  "Configure ob-mermaid (run once ob-mermaid is loaded)."
  (setq ob-mermaid-cli-path (my/mermaid-cli-path)
        ob-mermaid-default-config-file
        (expand-file-name "~/.emacs.d/mermaid-config.json"))
  (unless (advice-member-p
           #'my/org-babel-execute-mermaid-with-background
           'org-babel-execute:mermaid)
    (advice-add 'org-babel-execute:mermaid :around
                #'my/org-babel-execute-mermaid-with-background)))

;;;; Babel

(defun my/org-babel-redisplay-inline-images ()
  "Redisplay inline images after a Babel block ran."
  (org-redisplay-inline-images))

(defun my/org-babel--language-symbol (lang)
  "Return the `my/org-babel-languages' entry name for block language LANG."
  (pcase lang
    ("elisp" 'emacs-lisp)
    ((or "sh" "bash" "zsh" "fish") 'shell)
    ((or "cpp" "C++" "D") 'C)
    (_ (intern lang))))

(defun my/org-babel-load-language-at-point (&optional _arg info &rest _)
  "Load the Babel language of the block about to be executed (lazy mode).
For `org-babel-execute-src-block', which gets INFO or reads the block at
point."
  (let* ((info (or info (ignore-errors (org-babel-get-src-block-info 'no-eval))))
         (lang (car info)))
    (when (stringp lang)
      (let ((sym (my/org-babel--language-symbol lang)))
        (when (and (assq sym my/org-babel-languages)
                   (not (fboundp (intern (concat "org-babel-execute:" lang)))))
          (require (intern (format "ob-%s" sym)) nil t)
          (add-to-list 'org-babel-load-languages (cons sym t)))))))

;;;; Setup

(defun my/org-common-setup (&optional lazy-babel)
  "Apply the shared Org settings.  Call it after Org is loaded.
With LAZY-BABEL, load each Babel language when one of its blocks first
runs instead of loading all of `my/org-babel-languages' now."
  ;; No extra link-type modules.  The default list (ol-gnus, ol-docview,
  ;; ol-bbdb, ...) is loaded the first time org-mode starts and cost about
  ;; 1 s, mostly ol-gnus pulling in Gnus; none of those link types are used.
  (setq org-modules nil)
  (setq org-todo-keywords
        '((sequence "TODO" "PROGRESS" "WAITING" "DONE")))
  (setq org-blank-before-new-entry
        '((heading . nil) (plain-list-item . nil)))
  (setq org-plantuml-jar-path
        (expand-file-name "../plantuml.jar" my/org-common-directory))
  (setq org-ditaa-jar-path
        (expand-file-name "../ditaa.jar" my/org-common-directory))
  (add-to-list 'org-structure-template-alist
               '("u" . "src plantuml :file .png :exports both"))
  (add-to-list 'org-structure-template-alist
               '("m" . "src mermaid :file diagram.svg :exports both"))
  (add-to-list 'org-structure-template-alist
               '("p" . "src python :results file :dir . :exports both"))
  (add-hook 'org-babel-after-execute-hook #'my/org-babel-redisplay-inline-images)
  (with-eval-after-load 'ox-html
    (setq org-html-head
          "<style type=\"text/css\">#content { max-width: 85%; }</style>"))
  (unless (advice-member-p #'my/org-export-html-default-options 'org-export-as)
    (advice-add 'org-export-as :around #'my/org-export-html-default-options))
  (with-eval-after-load 'ob-mermaid
    (my/org-common-setup-mermaid))
  (if lazy-babel
      (advice-add 'org-babel-execute-src-block :before
                  #'my/org-babel-load-language-at-point)
    (org-babel-do-load-languages 'org-babel-load-languages
                                 my/org-babel-languages)))

(provide 'org-common-setup)
;;; org-common-setup.el ends here
