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
    (should (equal code '(:uint32 0)))
    (should (equal uris
                   '("file:///tmp/%E6%97%A5%E6%9C%AC%20a.txt" "file:///tmp/b")))))

(ert-deftest filechooser-return-value-cancel ()
  "No file names means the request was cancelled."
  (should (equal (filechooser--return-value nil)
                 '((:uint32 1) (:array :signature "{sv}")))))

;;; Requests
(defvar filechooser-tests--replies nil
  "Replies sent with `dbus-method-return-internal', newest first.")

(defvar filechooser-tests--close-handlers nil
  "Alist of (PATH . HANDLER) for the exported Request objects.")

(defun filechooser-tests--event (serial)
  "Return a D-Bus method call event with SERIAL."
  `(dbus-event :session ,dbus-message-type-method-call ,serial ":1.42"
               nil "/org/freedesktop/portal/desktop"
               "org.freedesktop.impl.portal.FileChooser" "OpenFile" ignore))

(defmacro filechooser-tests--with-dbus (&rest body)
  "Run BODY with the D-Bus functions used by filechooser stubbed."
  (declare (indent 0))
  `(let ((filechooser-tests--replies nil)
         (filechooser-tests--close-handlers nil)
         (filechooser--requests nil)
         (filechooser-use-popup-frame nil))
     (cl-letf (((symbol-function 'dbus-method-return-internal)
                (lambda (_bus _service serial &rest args)
                  (push (cons serial args) filechooser-tests--replies)))
               ((symbol-function 'dbus-register-method)
                (lambda (_bus _service path _interface _method handler &rest _)
                  (push (cons path handler) filechooser-tests--close-handlers)
                  (list path)))
               ((symbol-function 'dbus-unregister-object)
                (lambda (object)
                  (setq filechooser-tests--close-handlers
                        (assoc-delete-all (car object)
                                          filechooser-tests--close-handlers))
                  t)))
       ,@body)))

(defun filechooser-tests--open (serial chooser &optional handle)
  "Call the OpenFile handler as if called by D-Bus with SERIAL.
CHOOSER is used as `filechooser-choose-file'.  HANDLE is the request path."
  (let ((last-input-event (filechooser-tests--event serial))
        (filechooser-choose-file chooser))
    (filechooser-handle-open-file
     (or handle (format "/org/freedesktop/portal/desktop/request/1_1/t%d" serial))
     "app" "" "Title" '(:array nil))))

(defun filechooser-tests--code (value)
  "Return the response code in the reply VALUE."
  (cadr (car value)))

(ert-deftest filechooser-request-success ()
  "A successful selection returns response 0 and releases the request."
  (filechooser-tests--with-dbus
    (let* ((torn-down 0)
           (value (filechooser-tests--open
                   1 (lambda (&rest _)
                       (should (filechooser-request-p filechooser-current-request))
                       (should (assoc "/org/freedesktop/portal/desktop/request/1_1/t1"
                                      filechooser-tests--close-handlers))
                       (filechooser-add-teardown-function
                        (lambda () (cl-incf torn-down)))
                       "/tmp/x"))))
      (should (eq (filechooser-tests--code value) 0))
      (should (= torn-down 1))
      (should-not filechooser--requests)
      (should-not filechooser-tests--close-handlers)
      ;; The reply is left to `dbus-handle-event'.
      (should-not filechooser-tests--replies))))

(ert-deftest filechooser-request-quit ()
  "Quitting the selection returns response 1 and cleans up."
  (filechooser-tests--with-dbus
    (let* ((torn-down nil)
           (value (filechooser-tests--open
                   2 (lambda (&rest _)
                       (filechooser-add-teardown-function
                        (lambda () (setq torn-down t)))
                       (signal 'quit nil)))))
      (should (eq (filechooser-tests--code value) 1))
      (should torn-down)
      (should-not filechooser--requests)
      (should-not filechooser-tests--close-handlers))))

(ert-deftest filechooser-request-abort-command ()
  "`filechooser-abort' cancels the request."
  (filechooser-tests--with-dbus
    (should (eq (filechooser-tests--code
                 (filechooser-tests--open 3 (lambda (&rest _) (filechooser-abort))))
                1))
    (should-not filechooser--requests)))

(ert-deftest filechooser-request-error ()
  "An error during the selection returns response 2 and cleans up."
  (filechooser-tests--with-dbus
    (let* ((torn-down nil)
           (inhibit-message t)
           (value (filechooser-tests--open
                   4 (lambda (&rest _)
                       (filechooser-add-teardown-function
                        (lambda () (setq torn-down t)))
                       (error "Boom")))))
      (should (eq (filechooser-tests--code value) 2))
      (should torn-down)
      (should-not filechooser--requests))))

(ert-deftest filechooser-request-teardown-error-does-not-stop-cleanup ()
  "An error in one teardown function does not prevent the others."
  (filechooser-tests--with-dbus
    (let* ((torn-down nil)
           (inhibit-message t)
           (value (filechooser-tests--open
                   5 (lambda (&rest _)
                       (filechooser-add-teardown-function
                        (lambda () (setq torn-down t)))
                       (filechooser-add-teardown-function
                        (lambda () (error "Cleanup failed")))
                       "/tmp/x"))))
      (should (eq (filechooser-tests--code value) 0))
      (should torn-down)
      (should-not filechooser-tests--close-handlers))))

(ert-deftest filechooser-request-non-local-exit-replies ()
  "Unwinding past the request, e.g. with `top-level', still replies once."
  (filechooser-tests--with-dbus
    (catch 'outside
      (filechooser-tests--open 6 (lambda (&rest _) (throw 'outside nil))))
    (should (equal (mapcar #'car filechooser-tests--replies) '(6)))
    (should (equal (cadr (car filechooser-tests--replies)) '(:uint32 1)))
    (should-not filechooser--requests)
    (should-not filechooser-tests--close-handlers)))

(ert-deftest filechooser-request-superseded ()
  "A newer request cancels the active one, which is answered exactly once."
  (filechooser-tests--with-dbus
    (let (old-torn-down inner-value order)
      (should-error
       (filechooser-tests--open
        10 (lambda (&rest _)
             (filechooser-add-teardown-function
              (lambda () (push 'old-teardown order) (setq old-torn-down t)))
             ;; A second request arrives while the first one is active.
             (setq inner-value
                   (filechooser-tests--open
                    11 (lambda (&rest _)
                         (push 'new-ui order)
                         ;; The old request was answered at once.
                         (should (equal (mapcar #'car filechooser-tests--replies)
                                        '(10)))
                         "/tmp/new")))
             ;; Back in the old selection, which must now stop.
             (filechooser--stop-innermost)
             (error "Not reached")))
       :type 'filechooser-superseded)
      (should (eq (filechooser-tests--code inner-value) 0))
      (should old-torn-down)
      (should (equal (nreverse order) '(old-teardown new-ui)))
      ;; Only the manual reply for the old request was sent.
      (should (equal (mapcar #'car filechooser-tests--replies) '(10)))
      (should-not filechooser--requests)
      (should-not filechooser-tests--close-handlers))))

(ert-deftest filechooser-request-close ()
  "Request.Close from the portal stops the selection with response 1."
  (filechooser-tests--with-dbus
    (let ((value (filechooser-tests--open
                  20 (lambda (&rest _)
                       (let ((close (cdar filechooser-tests--close-handlers)))
                         (should (eq (funcall close) :ignore)))
                       ;; The timer would run this from the command loop.
                       (filechooser--stop-innermost)
                       "/tmp/not-reached"))))
      (should (eq (filechooser-tests--code value) 1))
      (should-not filechooser-tests--replies)
      (should-not filechooser-tests--close-handlers))))

(ert-deftest filechooser-request-invalid-handle ()
  "Requests without a valid handle path are still handled."
  (filechooser-tests--with-dbus
    (should (eq (filechooser-tests--code
                 (filechooser-tests--open 30 (lambda (&rest _) "/tmp/x") ""))
                0))
    (should-not filechooser-tests--close-handlers)))

(ert-deftest filechooser-request-sequence ()
  "Many requests in a row leave no state behind."
  (filechooser-tests--with-dbus
    (dotimes (i 25)
      (filechooser-tests--open
       (+ 100 i) (lambda (&rest _)
                   (filechooser-add-teardown-function #'ignore)
                   (pcase (% i 3)
                     (0 "/tmp/x")
                     (1 (filechooser-abort))
                     (_ (signal 'quit nil))))))
    (should-not filechooser--requests)
    (should-not filechooser-tests--close-handlers)
    (should-not filechooser-tests--replies)))

(provide 'filechooser-tests)
;;; filechooser-tests.el ends here
