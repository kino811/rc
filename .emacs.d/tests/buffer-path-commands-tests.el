;;; buffer-path-commands-tests.el --- Tests for lisp/buffer-path-commands.el -*- lexical-binding: t; -*-

;; Run: emacs -Q --batch -l tests/buffer-path-commands-tests.el -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'cl-lib)

(load (expand-file-name "../lisp/buffer-path-commands.el"
                        (file-name-directory load-file-name))
      nil t)

(defmacro buffer-path-tests--with-file-buffer (var &rest body)
  "Run BODY with VAR bound to a buffer visiting a new temporary file."
  (declare (indent 1))
  `(let* ((file (make-temp-file "buffer-path-test-" nil ".txt"))
          (,var (find-file-noselect file)))
     (unwind-protect
         (save-window-excursion
           (switch-to-buffer ,var)
           ,@body)
       (kill-buffer ,var)
       (delete-file file))))

(defun buffer-path-tests--in-minibuffer (fn)
  "Call FN as if in a minibuffer started from the selected window.
Batch Emacs has no real minibuffer (`read-from-minibuffer' reads stdin),
so `minibufferp' and `minibuffer-selected-window' are faked: FN runs in a
fresh buffer standing in for the minibuffer, and the text it inserts
there is returned."
  (let ((origin (selected-window)))
    (cl-letf (((symbol-function 'minibufferp) (lambda (&rest _) t))
              ((symbol-function 'minibuffer-selected-window) (lambda () origin)))
      (with-temp-buffer
        (setq default-directory (expand-file-name "~/"))
        (funcall fn)
        (buffer-string)))))

(ert-deftest buffer-path-file-buffer ()
  (buffer-path-tests--with-file-buffer buf
    (should (equal (my/current-buffer-file-or-directory)
                   (buffer-file-name buf)))))

(ert-deftest buffer-path-non-file-buffer-gives-directory ()
  (with-temp-buffer
    (setq default-directory (expand-file-name "~/"))
    (should (equal (my/current-buffer-file-or-directory)
                   (file-name-as-directory (expand-file-name "~/"))))))

(ert-deftest buffer-path-insert-in-minibuffer-uses-origin-buffer ()
  "C-c i b p in the minibuffer inserts the path of the buffer it came from."
  (buffer-path-tests--with-file-buffer buf
    (should (equal (buffer-path-tests--in-minibuffer
                    #'my/insert-current-buffer-file-or-directory)
                   (buffer-file-name buf)))))

(defmacro buffer-path-tests--with-dired (dir file &rest body)
  "Run BODY in a dired buffer of a new temp directory DIR holding FILE."
  (declare (indent 2))
  `(let* ((,dir (file-name-as-directory (make-temp-file "buffer-path-dired-" t)))
          (,file (expand-file-name "target.txt" ,dir)))
     (with-temp-file ,file (insert "x"))
     (unwind-protect
         (save-window-excursion
           (switch-to-buffer (dired-noselect ,dir))
           (unwind-protect (progn ,@body)
             (kill-buffer (current-buffer))))
       (delete-directory ,dir t))))

(ert-deftest buffer-path-dired-file-at-point ()
  "In dired, C-c c p / C-c i b p use the file on the cursor line."
  (buffer-path-tests--with-dired dir file
    (dired-goto-file file)
    (should (equal (my/current-buffer-file-or-directory) file))
    ;; From the minibuffer, the dired buffer's cursor file too.
    (should (equal (buffer-path-tests--in-minibuffer
                    #'my/insert-current-buffer-file-or-directory)
                   file))))

(ert-deftest buffer-path-dired-header-line-gives-directory ()
  "On a dired line without a file (the header), use the dired directory."
  (buffer-path-tests--with-dired dir file
    (goto-char (point-min))
    (should (equal (my/current-buffer-file-or-directory) dir))))

(ert-deftest buffer-path-name-in-minibuffer-uses-origin-buffer ()
  "C-c i b n in the minibuffer inserts the name of the buffer it came from."
  (buffer-path-tests--with-file-buffer buf
    (should (equal (buffer-path-tests--in-minibuffer #'current-buffer-name)
                   (buffer-name buf)))))

;;; buffer-path-commands-tests.el ends here
