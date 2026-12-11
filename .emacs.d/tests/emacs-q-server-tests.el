;;; emacs-q-server-tests.el --- Tests for lisp/emacs-q-server.el -*- lexical-binding: t; -*-

;; Run: emacs -Q --batch -l tests/emacs-q-server-tests.el -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'cl-lib)

(add-to-list 'load-path (expand-file-name "../lisp" (file-name-directory load-file-name)))
(require 'emacs-q-server)

(ert-deftest emacs-q-server-base-name ()
  (should (equal (my/emacs-q-server-base-name "d:/repo/myproject/") "q-myproject"))
  (should (equal (my/emacs-q-server-base-name "d:/repo/myproject") "q-myproject"))
  (should (equal (my/emacs-q-server-base-name "C:/Users/Me/My Work/") "q-my-work"))
  (should (equal (my/emacs-q-server-base-name "d:/repo/proj_x.v2/") "q-proj_x.v2"))
  ;; Non-ASCII folder names keep their ASCII part, or fall back to root.
  (should (equal (my/emacs-q-server-base-name "d:/작업/notes-한글/") "q-notes"))
  (should (equal (my/emacs-q-server-base-name "d:/작업/") "q-root"))
  (should (equal (my/emacs-q-server-base-name "c:/") "q-root"))
  (should (<= (length (my/emacs-q-server-base-name
                       (concat "d:/" (make-string 50 ?a) "/")))
              32)))

(ert-deftest emacs-q-server-pick-name-counts-up ()
  "A taken name gets -2, -3 ...; the first free one is used."
  (let ((taken '("q-myproject" "q-myproject-2")))
    (cl-letf (((symbol-function 'my/server-name-free-p)
               (lambda (name) (not (member name taken)))))
      (should (equal (my/emacs-q-server-pick-name "q-myproject") "q-myproject-3"))
      (should (equal (my/emacs-q-server-pick-name "q-other") "q-other")))))

(ert-deftest emacs-q-server-stale-file-is-reused ()
  "A server file whose PID is dead is deleted and its name reused."
  (let* ((server-auth-dir (file-name-as-directory (make-temp-file "eqs-" t)))
         (server-socket-dir server-auth-dir)
         (file (expand-file-name "q-stale" server-auth-dir)))
    (unwind-protect
        (progn
          ;; PID 999999 is not a live process.
          (with-temp-file file (insert "127.0.0.1:50000 999999\nkey"))
          (should (my/server-file-stale-p "q-stale"))
          (should (equal (my/emacs-q-server-pick-name "q-stale") "q-stale"))
          (should-not (file-exists-p file)))
      (delete-directory server-auth-dir t))))

;;; emacs-q-server-tests.el ends here
