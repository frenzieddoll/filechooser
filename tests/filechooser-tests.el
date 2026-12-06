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
  (pcase-let ((`(:uint32 ,code (:array (:dict-entry "uris" (:variant (:array . ,uris)))))
               (filechooser--return-value '("/tmp/日本 a.txt" "/tmp/b"))))
    (should (eq code 0))
    (should (equal uris
                   '("file:///tmp/%E6%97%A5%E6%9C%AC%20a.txt" "file:///tmp/b")))))

(ert-deftest filechooser-return-value-cancel ()
  "No file names means the request was cancelled."
  (should (equal (filechooser--return-value nil)
                 '(:uint32 1 (:array :signature "{sv}")))))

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
  (should (eq (car value) :uint32))
  (cadr value))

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
    (should (equal (seq-take (cdr (car filechooser-tests--replies)) 2)
                   '(:uint32 1)))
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
             (should-not (filechooser-request-superseded
                          filechooser-current-request))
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
             (should (filechooser-request-superseded filechooser-current-request))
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

;;; Dired
(defmacro filechooser-tests--with-dired-session (dir edit &rest body)
  "Run a Dired selection of DIR where the recursive edit runs EDIT.
EDIT is a function called with the session.  The value of the selection
is bound to `result' in BODY."
  (declare (indent 2))
  `(let ((filechooser-filters nil)
         (filechooser--dired-sessions nil)
         (inhibit-message t)
         (result nil))
     (cl-letf (((symbol-function 'recursive-edit)
                (lambda () (funcall ,edit filechooser--dired-session))))
       (setq result (filechooser-dired ,dir nil "Pick: ")))
     ,@body))

(defun filechooser-tests--browse-buffer (session)
  "Return the browsing Dired buffer of SESSION."
  (window-buffer (filechooser--dired-session-window session)))

(defun filechooser-tests--mark (session file)
  "Mark FILE in the browsing buffer of SESSION, as `dired-mark' would."
  (with-current-buffer (filechooser-tests--browse-buffer session)
    (should (dired-goto-file file))
    (dired-mark nil)))

(defun filechooser-tests--assert-clean ()
  "Check that no Dired selection state is left."
  (should-not filechooser--dired-sessions)
  (should-not filechooser-dired-selection-mode)
  (should-not (memq #'filechooser--dired-window-buffer-change
                    (default-value 'window-buffer-change-functions)))
  (should-not (get-buffer "*filechooser selection*"))
  (should (eq (default-value 'dired-marker-char) ?*))
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (should-not filechooser-dired-session-mode)
      (should-not filechooser--dired-buffer-session)
      (should-not (local-variable-p 'dired-marker-char))))
  (with-temp-buffer
    (should (eq (key-binding (kbd "C-f")) #'forward-char))))

(ert-deftest filechooser-dired-confirm-marked ()
  "Marked files are returned on confirmation and the state is released."
  (filechooser-tests--with-dir dir
    (filechooser-tests--with-dired-session dir
        (lambda (session)
          (filechooser-tests--mark session (expand-file-name "a.el" dir))
          (filechooser-tests--mark session (expand-file-name "日本語 ファイル.pdf" dir))
          (filechooser-dired-confirm))
      (should (equal (sort result #'string<)
                     (sort (list (expand-file-name "a.el" dir)
                                 (expand-file-name "日本語 ファイル.pdf" dir))
                           #'string<)))
      (filechooser-tests--assert-clean))))

(ert-deftest filechooser-dired-keymap-scope ()
  "Selection key bindings are limited to the buffers of the session."
  (filechooser-tests--with-dir dir
    (filechooser-tests--with-dired-session dir
        (lambda (session)
          (with-current-buffer (filechooser-tests--browse-buffer session)
            (should (eq (key-binding (kbd "C-c C-f")) #'filechooser-toggle-filter))
            (should (eq (key-binding (kbd "C-f")) #'forward-char))
            (should (eq (key-binding (kbd "C-c C-c")) #'filechooser-dired-confirm))
            (should (eq dired-marker-char filechooser-dired-marker)))
          (with-temp-buffer
            (emacs-lisp-mode)
            (should (eq (key-binding (kbd "C-f")) #'forward-char))
            (should (eq (key-binding (kbd "C-c C-c")) nil)))
          (should (eq (default-value 'dired-marker-char) ?*))
          (filechooser-abort))
      (should-not result)
      (filechooser-tests--assert-clean))))

(ert-deftest filechooser-dired-navigation-enrolls-buffers ()
  "Dired buffers visited in the browsing window join the session."
  (filechooser-tests--with-dir dir
    (filechooser-tests--with-dired-session dir
        (lambda (session)
          (let ((window (filechooser--dired-session-window session)))
            (set-window-buffer window (dired-noselect (expand-file-name "sub" dir)))
            (filechooser--dired-window-buffer-change nil)
            (with-current-buffer (window-buffer window)
              (should filechooser-dired-session-mode)))
          ;; A Dired buffer shown elsewhere does not.
          (with-current-buffer (dired-noselect temporary-file-directory)
            (filechooser--dired-window-buffer-change nil)
            (should-not filechooser-dired-session-mode))
          (filechooser-dired-confirm))
      (should-not (get-file-buffer (expand-file-name "sub" dir)))
      (filechooser-tests--assert-clean))))

(ert-deftest filechooser-dired-no-mark-uses-file-at-point ()
  "Without marks the file at point is selected."
  (filechooser-tests--with-dir dir
    (filechooser-tests--with-dired-session dir
        (lambda (session)
          (with-selected-window (filechooser--dired-session-window session)
            (dired-goto-file (expand-file-name "b.txt" dir)))
          (filechooser-dired-confirm))
      (should (equal result (list (expand-file-name "b.txt" dir))))
      (filechooser-tests--assert-clean))))

(ert-deftest filechooser-dired-deselect ()
  "Files can be removed from the selection."
  (filechooser-tests--with-dir dir
    (filechooser-tests--with-dired-session dir
        (lambda (session)
          (filechooser-tests--mark session (expand-file-name "a.el" dir))
          (filechooser-tests--mark session (expand-file-name "b.txt" dir))
          (filechooser--dired-adjust-selection-buffer session)
          (with-current-buffer (filechooser--dired-session-selection-buffer session)
            (dired-goto-file (expand-file-name "a.el" dir))
            (filechooser-dired-deselect nil))
          (with-current-buffer (filechooser-tests--browse-buffer session)
            (dired-goto-file (expand-file-name "a.el" dir))
            (should (eq (char-after (pos-bol)) ?\s)))
          (filechooser-dired-confirm))
      (should (equal result (list (expand-file-name "b.txt" dir))))
      (filechooser-tests--assert-clean))))

(ert-deftest filechooser-dired-killed-selection-buffer ()
  "Killing the selection buffer cancels without touching a dead buffer."
  (filechooser-tests--with-dir dir
    (filechooser-tests--with-dired-session dir
        (lambda (session)
          (filechooser-tests--mark session (expand-file-name "a.el" dir))
          (kill-buffer (filechooser--dired-session-selection-buffer session))
          ;; The timer would run this from the command loop.
          (filechooser--dired-stop session))
      (should-not result)
      (filechooser-tests--assert-clean))))

(ert-deftest filechooser-dired-error-and-quit-cleanup ()
  "Errors and quits during the selection release the state."
  (filechooser-tests--with-dir dir
    (should-error
     (filechooser-tests--with-dired-session dir
         (lambda (_) (error "Boom"))))
    (filechooser-tests--assert-clean)
    (should
     (condition-case nil
         (filechooser-tests--with-dired-session dir
             (lambda (_) (signal 'quit nil)))
       (quit t)))
    (filechooser-tests--assert-clean)))

(ert-deftest filechooser-dired-cleanup-idempotent ()
  "Cleaning up a session twice is harmless."
  (filechooser-tests--with-dir dir
    (filechooser-tests--with-dired-session dir
        (lambda (session)
          (filechooser--dired-cleanup session)
          (filechooser--dired-cleanup session)
          (should-error (filechooser-dired-confirm) :type 'user-error)
          (throw (filechooser--dired-session-tag session) nil))
      (should-not result)
      (filechooser-tests--assert-clean))))

(ert-deftest filechooser-dired-keeps-preexisting-buffers ()
  "A Dired buffer the user had open is restored, not killed."
  (filechooser-tests--with-dir dir
    (let ((buf (dired-noselect dir)))
      (unwind-protect
          (progn
            (with-current-buffer buf
              (dired-goto-file (expand-file-name "b.txt" dir))
              (dired-mark nil))
            (filechooser-tests--with-dired-session dir
                (lambda (session)
                  (should (eq (filechooser-tests--browse-buffer session) buf))
                  (filechooser-tests--mark session (expand-file-name "a.el" dir))
                  (filechooser-dired-confirm))
              (should (equal result (list (expand-file-name "a.el" dir))))
              (should (buffer-live-p buf))
              (with-current-buffer buf
                ;; The user's own mark stays, the selection mark is gone.
                (dired-goto-file (expand-file-name "b.txt" dir))
                (should (eq (char-after (pos-bol)) ?*))
                (dired-goto-file (expand-file-name "a.el" dir))
                (should (eq (char-after (pos-bol)) ?\s)))
              (filechooser-tests--assert-clean)))
        (kill-buffer buf)))))

(ert-deftest filechooser-dired-superseded-by-new-request ()
  "A new request dismantles the Dired selection of the active one."
  (filechooser-tests--with-dir dir
    (filechooser-tests--with-dbus
      (let ((filechooser-filters nil)
            (inhibit-message t)
            (filechooser-choose-files
             (lambda (prompt d f) (filechooser-with-dired prompt d f)))
            inner)
        (cl-letf (((symbol-function 'recursive-edit)
                   (lambda ()
                     (let ((session filechooser--dired-session))
                       (setq inner
                             (filechooser-tests--open
                              2 (lambda (&rest _)
                                  ;; The old selection is gone already.
                                  (should (filechooser--dired-session-finished
                                           session))
                                  (should-not (get-buffer "*filechooser selection*"))
                                  "/tmp/x")))
                       (filechooser--stop-innermost)))))
          (should-error
           (let ((last-input-event (filechooser-tests--event 1)))
             (filechooser-handle-open-file
              "/org/freedesktop/portal/desktop/request/1_1/d" "app" "" "T"
              `(("multiple" (t))
                ("current_folder" (,(append (encode-coding-string dir 'utf-8)
                                            '(0)))))))
           :type 'filechooser-superseded))
        (should (eq (filechooser-tests--code inner) 0))
        (should (equal (mapcar #'car filechooser-tests--replies) '(1)))
        (filechooser-tests--assert-clean)))))

(ert-deftest filechooser-filter-key ()
  "Filters are toggled with C-c C-f; C-f is left to `forward-char'."
  (dolist (map (list filechooser-mininuffer-map
                     filechooser-multiple-selection-map
                     filechooser-dired-overriding-map))
    (should (eq (keymap-lookup map "C-c C-f") #'filechooser-toggle-filter))
    (should-not (keymap-lookup map "C-f"))))

(provide 'filechooser-tests)
;;; filechooser-tests.el ends here
