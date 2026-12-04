;;; emacs-q-desktop-tests.el --- Tests for lisp/emacs-q-desktop.el -*- lexical-binding: t; -*-

;; Run: emacs -Q --batch -l tests/emacs-q-desktop-tests.el -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'cl-lib)
(require 'desktop)

(load (expand-file-name "../lisp/emacs-q-desktop.el"
                        (file-name-directory load-file-name))
      nil t)

(defmacro emacs-q-desktop-tests--with-env (&rest body)
  "Run BODY with a temporary session root, start folder and visited file.
Binds `root', `folder' and `file'."
  (declare (indent 0))
  `(let* ((root (make-temp-file "emacs-q-desktops-" t))
          (folder (file-name-as-directory (make-temp-file "emacs-q-folder-" t)))
          (file (expand-file-name "note.txt" folder))
          (my/emacs-q-desktop-root root)
          (my/emacs-q-desktop-dir nil)
          (desktop-restore-frames nil)
          (desktop-dirname nil)
          (kill-emacs-hook nil))
     (with-temp-file file (insert "hello\n"))
     (unwind-protect
         (progn ,@body)
       (when my/emacs-q-desktop--timer
         (cancel-timer my/emacs-q-desktop--timer)
         (setq my/emacs-q-desktop--timer nil))
       (when-let* ((buf (get-file-buffer file))) (kill-buffer buf))
       (delete-directory root t)
       (delete-directory folder t))))

(defun emacs-q-desktop-tests--saved-file (folder)
  (expand-file-name desktop-base-file-name (my/emacs-q-desktop-dir-for folder)))

(ert-deftest emacs-q-desktop-dir-is-under-root-per-folder ()
  (let ((my/emacs-q-desktop-root "c:/root"))
    (should (string-match-p "\\`c:/root/c!!work!proj-[0-9a-f]\\{8\\}/\\'"
                            (my/emacs-q-desktop-dir-for "c:/Work/proj/")))
    ;; Same folder with and without a trailing slash, any case on Windows.
    (should (equal (my/emacs-q-desktop-dir-for "c:/Work/proj")
                   (my/emacs-q-desktop-dir-for "C:/work/PROJ/")))
    ;; Readable forms collide, the hash keeps them apart.
    (should-not (equal (my/emacs-q-desktop-dir-for "c:/a/b")
                       (my/emacs-q-desktop-dir-for "c:/a!b/")))))

(ert-deftest emacs-q-desktop-new-folder-saves-on-exit ()
  (emacs-q-desktop-tests--with-env
    (should (equal (my/emacs-q-desktop-start folder)
                   (my/emacs-q-desktop-dir-for folder)))
    (should (memq #'my/emacs-q-desktop--save-and-release kill-emacs-hook))
    (find-file-noselect file)
    (run-hooks 'kill-emacs-hook)
    (let ((saved (emacs-q-desktop-tests--saved-file folder)))
      (should (file-exists-p saved))
      (should (string-match-p (regexp-quote "note.txt")
                              (with-temp-buffer (insert-file-contents saved)
                                                (buffer-string))))
      ;; The lock is released on exit.
      (should-not (desktop-owner (my/emacs-q-desktop-dir-for folder))))))

(ert-deftest emacs-q-desktop-restores-after-yes ()
  (emacs-q-desktop-tests--with-env
    (my/emacs-q-desktop-start folder)
    (find-file-noselect file)
    (run-hooks 'kill-emacs-hook)
    (kill-buffer (get-file-buffer file))
    (setq my/emacs-q-desktop-dir nil kill-emacs-hook nil)
    ;; `desktop-read' does nothing in batch mode; pretend to be interactive.
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
      (let ((noninteractive nil))
        (should (my/emacs-q-desktop-start folder))))
    (should (get-file-buffer file))
    (run-hooks 'kill-emacs-hook)))

(ert-deftest emacs-q-desktop-declined-restore-keeps-saved-session ()
  (emacs-q-desktop-tests--with-env
    (my/emacs-q-desktop-start folder)
    (find-file-noselect file)
    (run-hooks 'kill-emacs-hook)
    (let* ((saved (emacs-q-desktop-tests--saved-file folder))
           (before (file-attribute-modification-time (file-attributes saved))))
      (setq my/emacs-q-desktop-dir nil kill-emacs-hook nil)
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
        (should-not (my/emacs-q-desktop-start folder)))
      (should-not kill-emacs-hook)
      (should (time-equal-p before (file-attribute-modification-time
                                    (file-attributes saved)))))))

(ert-deftest emacs-q-desktop-skips-session-held-by-another-emacs ()
  (emacs-q-desktop-tests--with-env
    (let* ((dir (my/emacs-q-desktop-dir-for folder))
           ;; Any other live process stands in for the other Emacs.
           (other (start-process "emacs-q-desktop-test" nil
                                 "ping" "-n" "20" "127.0.0.1")))
      (unwind-protect
          (progn
            (make-directory dir t)
            (with-temp-file (desktop-full-lock-name dir)
              (insert (number-to-string (process-id other))))
            (should-not (my/emacs-q-desktop-start folder))
            (should-not kill-emacs-hook))
        (delete-process other)))))

;;; emacs-q-desktop-tests.el ends here
