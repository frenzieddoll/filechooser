;;; filechooser-tests.el --- Tests for filechooser -*- lexical-binding: t; -*-

;; Copyright (C) 2024 Free Software Foundation, Inc.

;; This file is part of GNU Emacs.

;;; Commentary:
;; Run with:
;;   emacs -Q --batch -L . -L tests -l filechooser-tests -f ert-run-tests-batch-and-exit
;; No D-Bus session is needed: replies are captured by stubbing
;; `dbus-method-return-internal'.

;;; Code:
(require 'ert)
(require 'filechooser)

;;; Helpers
(defmacro filechooser-tests--with-dir (var &rest body)
  "Bind VAR to a fresh temporary directory with some files and run BODY."
  (declare (indent 1))
  `(let ((,var (file-name-as-directory (make-temp-file "filechooser-test-" t))))
     (unwind-protect
         (progn
           (dolist (f '("a.el" "b.txt" ".hidden" "日本語 ファイル.pdf" "c.PNG"))
             (write-region "" nil (expand-file-name f ,var)))
           (make-directory (expand-file-name "sub" ,var))
           ,@body)
       (delete-directory ,var t))))

(defun filechooser-tests--candidates (dir filters &optional select-directory)
  "Return the completion candidates in DIR with portal FILTERS active.
SELECT-DIRECTORY is bound to `filechooser-select-directory'."
  (let* ((filechooser-select-directory select-directory)
         (filechooser--filters (filechooser--filters filters))
         (filechooser--active-filters (filechooser--active-filters)))
    (sort (all-completions dir #'read-file-name-internal
                           #'filechooser--filters-predicate)
          #'string<)))

(defun filechooser-tests--portal-filters (filters &optional current directory)
  "Return the regexp filters made from portal FILTERS and CURRENT.
DIRECTORY is the value of the directory option."
  (filechooser--make-filters
   `(("filters" (,filters))
     ,@(when current `(("current_filter" (,current))))
     ,@(when directory `(("directory" (t)))))))

;;; Filters
(ert-deftest filechooser-filters-none-shows-files ()
  "Without filters from the application regular files are offered."
  (filechooser-tests--with-dir dir
    (should (member "a.el" (filechooser-tests--candidates dir nil)))
    (should (member "b.txt" (filechooser-tests--candidates dir nil)))
    (should (member "sub/" (filechooser-tests--candidates dir nil)))))

(ert-deftest filechooser-filters-default-user-filters ()
  "The default `filechooser-filters' do not hide files by themselves."
  (filechooser-tests--with-dir dir
    (let ((filechooser-filters (eval (car (get 'filechooser-filters
                                               'standard-value))
                                     t)))
      (should (member "b.txt" (filechooser-tests--candidates dir nil))))))

(ert-deftest filechooser-filters-glob ()
  "A glob filter from the application restricts files but not directories."
  (filechooser-tests--with-dir dir
    (let ((filters (filechooser-tests--portal-filters
                    '(("Text" ((0 "*.txt"))))
                    '("Text" ((0 "*.txt")))))
          (filechooser-filters '(("Directories" filechooser-file-directory-p . t))))
      (should (equal (filechooser-tests--candidates dir filters)
                     '("../" "./" "b.txt" "sub/"))))))

(ert-deftest filechooser-filters-multiple ()
  "Several filters can be active at once."
  (filechooser-tests--with-dir dir
    (let* ((filechooser-filters nil)
           (filters (filechooser-tests--portal-filters
                     '(("Text" ((0 "*.txt"))) ("Elisp" ((0 "*.el")))))))
      (setf (cddr (assoc "Text" filters)) t
            (cddr (assoc "Elisp" filters)) t)
      (should (equal (filechooser-tests--candidates dir filters)
                     '("a.el" "b.txt"))))))

(ert-deftest filechooser-filters-mime ()
  "MIME type filters are converted using the known file extensions."
  (filechooser-tests--with-dir dir
    (let* ((filechooser-filters nil)
           (filters (filechooser-tests--portal-filters
                     '(("PDF" ((1 "application/pdf"))))
                     '("PDF" ((1 "application/pdf"))))))
      (should (equal (filechooser-tests--candidates dir filters)
                     '("日本語 ファイル.pdf"))))))

(ert-deftest filechooser-filters-unknown-mime-hides-nothing ()
  "A MIME type with no known extension does not hide every file."
  (should (equal (filechooser--filter-to-regexp '((1 "x-unknown/x-nothing")))
                 "")))

(ert-deftest filechooser-filters-directory-request ()
  "Directory requests offer only directories."
  (filechooser-tests--with-dir dir
    (let ((filechooser-filters nil))
      (should (equal (filechooser-tests--candidates dir nil t)
                     '("../" "./" "sub/"))))))

(ert-deftest filechooser-filters-hidden-and-special-names ()
  "Hidden files and names with spaces or non-ASCII characters are offered."
  (filechooser-tests--with-dir dir
    (let ((filechooser-filters nil)
          (cands (filechooser-tests--candidates dir nil)))
      (should (member ".hidden" cands))
      (should (member "日本語 ファイル.pdf" cands)))))

(ert-deftest filechooser-filters-not-shared-between-requests ()
  "Toggling a filter in one request does not change the next request."
  (let ((filechooser-filters '(("Elisp" "\\.el\\'"))))
    (let ((filechooser--filters (filechooser--filters nil)))
      (cl-callf not (cdr (alist-get "Elisp" filechooser--filters nil nil #'equal)))
      (should (filechooser--active-filters)))
    (let ((filechooser--filters (filechooser--filters nil)))
      (should-not (filechooser--active-filters)))))

;;; URIs
(ert-deftest filechooser-return-value-uris ()
  "File names are returned as file URIs with special characters escaped."
  (pcase-let ((`(,code (:array (:dict-entry "uris" (:variant (:array . ,uris)))))
               (filechooser--return-value '("/tmp/日本 a.txt" "/tmp/b"))))
    (should (eq code 0))
    (should (equal uris
                   '("file:///tmp/%E6%97%A5%E6%9C%AC%20a.txt" "file:///tmp/b")))))

(ert-deftest filechooser-return-value-cancel ()
  "No file names means the request was cancelled."
  (should (equal (filechooser--return-value nil)
                 '(1 (:array :signature "{sv}")))))

(provide 'filechooser-tests)
;;; filechooser-tests.el ends here
