;;; filechooser.el --- An xdg-desktop-portal filechooser -*- lexical-binding: t; -*-

;; Copyright (C) 2024 Free Software Foundation, Inc.

;; Author: rahguzar <rahguzar@mailbox.org>
;; Maintainer: rahguzar <rahguzar@mailbox.org>
;; Created: May 20, 2023
;; Version: 0.3.0
;; Keywords: convenience files tools unix
;; Homepage: https://codeberg.org/rahguzar/filechooser
;; Package-Requires: ((emacs "28.1") (compat "29.1"))
;;
;; This file is part of GNU Emacs.
;;
;;; Commentary:
;; An implementation of xdg-desktop-portal filechooser in Emacs. This allows
;; for choosing files in applications like firefox (with GTK_USE_PORTAL set)
;; using Emacs.
;;
;;; Code:
(require 'compat)
(require 'cl-lib)
(require 'seq)
(require 'dbus)
(require 'dired)
(require 'mailcap)
(require 'url-util)

;;; Variables
;;;; Keymaps
(defvar-keymap filechooser-dired-overriding-map
  :doc "Keymap used as `override-global-map' for Dired based file selection."
  "C-c C-c" #'exit-recursive-edit
  "C-c C-k" #'filechooser-abort
  "C-c C-s" #'filechooser-dired-selection-mode
  "C-c C-u" #'filechooser-dired-clear-selection
  "C-f" #'filechooser-toggle-filter
  "<remap> <abort-recursive-edit>" #'filechooser-abort)

(defvar-keymap filechooser-mininuffer-map
  "C-f" #'filechooser-toggle-filter
  "<remap> <keyboard-quit>" #'filechooser-abort
  "<remap> <abort-recursive-edit>" #'filechooser-abort
  "<remap> <abort-minibuffers>" #'filechooser-abort)

(defvar-keymap filechooser-multiple-selection-map
  :parent filechooser-mininuffer-map
  "M-TAB" #'filechooser-multiple-continue
  "M-RET" #'filechooser-multiple-finalize-current-selection
  "M-a" #'filechooser-multiple-select-all)

;;;; Custom variables
(defgroup filechooser nil
  "An xdg-desktop-portal filechooser."
  :link '(url-link :tag "Homepage" "https://codeberg.org/rahguzar/filechooser")
  :group 'files)

(defcustom filechooser-save-existing-files 'uniquify
  "Determines behavior when attempting to save an existing file FILENAME.
If it is symbol `yes-or-no-p', `yes-or-no-p' is used to confirm if the
file should be overwritten.  If it is the symbol `y-or-n-p', `y-or-n-p'
is used to prompt.  In both cases if a the answer is negative, the file
selection is started again.  If it is the symbol `uniquify', the
FILENAME is made unique by appedning -N to it where N is a positive
number.  If it is a function, it is called with FILENAME and the return
value is used as the filename."
  :type '(choice
          (const :tag "Uniquify" uniquify)
          (const :tag "Prompt Yes/No" yes-or-no-p)
          (const :tag "Prompt Y/N" y-or-n-p)
          (function :tag "Custom Function")))

(defcustom filechooser-use-popup-frame t
  "Whether to popup a new frame for choosing files.
If it is nil the selected frame is used instead."
  :type 'boolean)

(defcustom filechooser-filters `(("Directories" filechooser-file-directory-p . t)
                                 ("Elisp files" ,(rx ".el" eos))
                                 ("Not dot files" ,(rx bos (not ?.))))
  "An alist of (NAME FILTER . BOOL).
NAME should describe the filter which can either be a regexp
or else a predicate function which takes a filename as argument.
If BOOL is non-nil filter is active by default otherwise it is inactive."
  :type '(alist :key-type (string :tag "Name")
                :value-type
                (cons :tag "Value:"
                      (choice :tag "Filter" regexp function)
                      (boolean :tag "Default"))))

(defcustom filechooser-choose-file #'filechooser-read-file-name
  "Function used to choose a single file.
It should have the same calling calling convention as
`filechooser-read-file-name' which see for expected behavior."
  :type 'function)

(defcustom filechooser-choose-files #'filechooser-read-file-names
  "Function used to choose multiple files.
It should have the same calling as `filechooser-with-dired' which see for
expected behavior."
  :type 'function)

(defcustom filechooser-choose-directory #'filechooser-save-files
  "Function used to choose a directory for saving files in.
It should have the same calling convention as
`filechooser-save-files' which see for expected behavior."
  :type 'function)

(defcustom filechooser-multiple-selection-key "RET"
  "The key that is used to exit minibuffer to do completion.
I.e. the key that binds the equivalent of `exit-minibuffer' for the completion
UI of choice: usually RET."
  :type (if (> emacs-major-version 27) 'key 'key-sequence))

(defcustom filechooser-dired-marker ?>
  "The character to mark selected files in `filechooser-with-dired'."
  :type 'character)

(defcustom filechooser-dired-selection-debounce 0.2
  "Seconds to wait before updating selection buffer in `filechooser-with-dired'."
  :type 'float)

;;;; Others
(defvar filechooser-current-operation nil
  "When filechooser is active, this variable is set to the command being used.")

(defvar filechooser-select-directory nil
  "Non-nil while the current request asks for directories instead of files.
It is bound around the functions in `filechooser-choose-file' and
`filechooser-choose-files' when an OpenFile request sets the
\"directory\" option.  Only directories are then offered for selection.")

;;;; Internal Variables
(defvar filechooser--filters nil)
(defvar filechooser--active-filters nil)
(defvar filechooser--multiple-selection nil)
(defvar filechooser--dired-selection nil)
(defvar filechooser--dired-buffers nil)

(defvar-keymap filechooser--special-event-map
  :parent special-event-map
  "<delete-frame>" #'filechooser-abort)

;;; Filters
(defun filechooser--filters-group-fn (cand transform)
  "Group function for selecting filters.
See Info node `(elisp) Programmed Completion' for CAND and TRANSFORM."
  (if transform
      cand
    (if (cdr (alist-get cand filechooser--filters nil nil #'equal))
        "Active"
      "Inactive")))

(defun filechooser-file-directory-p (name)
  "Return non-nil if NAME is an existing directory."
  (file-directory-p (if (derived-mode-p 'dired-mode)
                        (expand-file-name name (dired-current-directory))
                      name)))

(defun filechooser--filters (filters)
  "Return FILTERS added to `filechooser-filters'.
The result is a fresh copy, so toggling filters during one request
changes neither `filechooser-filters' nor the next request."
  (cl-delete-duplicates (copy-tree (append filechooser-filters filters))
                        :test #'equal :key #'car))

(defun filechooser--active-filters ()
  "Return active filters."
  (delq nil (mapcar (lambda (flt) (if (cddr flt) (cadr flt)))
                    filechooser--filters)))

(defun filechooser-toggle-filter (arg)
  "Toggle a filter.
With prefix ARG toggle multiple filters using `completing-read-multiple'."
  (interactive "P")
  (cl-flet ((table (str predicate action)
              (if (eq action 'metadata)
                  `(metadata (group-function . filechooser--filters-group-fn))
                (complete-with-action
                 action filechooser--filters str predicate))))
    (when-let* ((names
                 (ensure-list
                  (let ((minibuffer-completing-file-name nil))
                    (funcall (if arg #'completing-read-multiple #'completing-read)
                             (if arg "Toggle filters: " "Toggle a filter: ")
                             #'table nil t)))))
      (dolist (name names)
        (cl-callf not (cdr (alist-get name filechooser--filters nil nil #'equal))))
      (setq filechooser--active-filters (filechooser--active-filters))
      (if (minibufferp)
          (throw 'continue t)
        (dolist (buf filechooser--dired-buffers)
          (with-current-buffer buf (jit-lock-refontify)))))))

(defun filechooser--mime-type-to-regexp (type)
  "Return a regexp matching file names whose MIME type matches TYPE.
TYPE can end in a wildcard, as in \"image/*\".  Return nil if no file
extension is known for TYPE."
  (mailcap-parse-mimetypes)
  (let ((type-re (wildcard-to-regexp type))
        exts)
    (pcase-dolist (`(,ext . ,mime) mailcap-mime-extensions)
      (when (and (stringp ext) (stringp mime) (string-match-p type-re mime))
        (push (substring ext 1) exts)))
    (when exts
      (concat "\\." (regexp-opt (delete-dups exts)) "\\'"))))

(defun filechooser--filter-to-regexp (cells)
  "Convert CELLS of a portal filter to a regexp.
Each cell is (0 GLOB) or (1 MIME-TYPE).  Patterns that cannot be
converted are ignored.  If none can be converted the regexp matches every
file, so that an unsupported filter never hides all the files."
  (let ((regexps (delq nil (mapcar (pcase-lambda (`(,kind ,pattern))
                                     (pcase kind
                                       (0 (wildcard-to-regexp pattern))
                                       (1 (filechooser--mime-type-to-regexp
                                           pattern))))
                                   cells))))
    (if regexps (mapconcat #'identity regexps "\\|") "")))

(defun filechooser--make-filters (opts)
  "Convert the glob and MIME type filters in OPTS to regexps."
  (let ((filters (caar (alist-get "filters" opts nil nil #'equal)))
        (current (caar (alist-get "current_filter" opts nil nil #'equal)))
        (regex-filters))
    (unless (alist-get (car current) filters nil nil #'equal)
      (when current (push current filters)))
    (pcase-dolist (`(,name ,cells) filters)
      (push (list name (filechooser--filter-to-regexp cells))
            regex-filters))
    (when (and current (not (caar (alist-get "directory" opts nil nil #'equal))))
      (cl-callf not (cdr (alist-get (car current) regex-filters nil nil #'equal))))
    (nreverse regex-filters)))

(defun filechooser--file-filter-p (filter)
  "Return non-nil if FILTER restricts files rather than only directories."
  (not (eq filter #'filechooser-file-directory-p)))

(defun filechooser--filters-predicate (name)
  "Return non-nil if NAME should be offered for selection.
When `filechooser-select-directory' is non-nil only directories are
offered.  Otherwise NAME must match one of the active filters.  When
the only active filter is the one for directories, which exists so that
one can always descend into directories, no files are hidden."
  (cond
   (filechooser-select-directory
    (filechooser-file-directory-p name))
   ((seq-some #'filechooser--file-filter-p filechooser--active-filters)
    (catch 'match
      (dolist (filter filechooser--active-filters)
        (when (cond
               ((stringp filter)
                (string-match filter name))
               ((functionp filter)
                (funcall filter name))
               ((error "Unknown filter %S" filter)))
          (throw 'match t)))))
   (t t)))

;;; Requests
;; Each portal method call is handled by `filechooser--with-request'.  It
;; guarantees that exactly one reply is sent for the call, whichever way
;; the file selection ends, and that the state of the request is released.
;;
;; A request is answered in one of these ways:
;; - The selection ends normally, by quitting or by an error.  The value is
;;   returned to `dbus-handle-event', which sends the reply.
;; - A newer request arrives while the selection is still running.  Only one
;;   file selection is active at a time, so the older request is answered
;;   at once with response 1 (cancelled) and its user interface is
;;   dismantled.  Once the newer request is done the older one unwinds and
;;   signals `filechooser-superseded', so that `dbus-handle-event' does not
;;   reply a second time.
;; - The portal calls Close on the request object.  The selection is
;;   aborted and the request is answered with response 1.
;; - Something unwinds the stack past the request, e.g. `top-level'.  The
;;   reply is sent from the unwind forms.

(define-error 'filechooser-superseded
              "File selection was cancelled by a newer request")
(add-to-list 'debug-ignored-errors 'filechooser-superseded)

(cl-defstruct (filechooser-request
               (:constructor filechooser--request-make)
               (:copier nil))
  "State of a file selection requested through the portal."
  (method nil :read-only t :documentation "The portal method name.")
  (handle nil :read-only t :documentation "The object path of the request.")
  (app-id nil :read-only t :documentation "The application id of the caller.")
  (parent-window nil :read-only t
                 :documentation "The parent window identifier of the caller.")
  (event nil :read-only t :documentation "The D-Bus event of the method call.")
  (replied nil :documentation "Non-nil once a reply has been sent.")
  (abort nil :documentation "Non-nil when the selection must stop.")
  (teardown nil :documentation "Functions dismantling the user interface.")
  (close-object nil :documentation "The registered Request object.")
  (tag (make-symbol "filechooser-request") :read-only t
       :documentation "Catch tag used to stop the selection."))

(defvar filechooser--requests nil
  "Requests being handled, innermost first.")

(defvar filechooser-current-request nil
  "The `filechooser-request' being handled, or nil.
It is bound while the functions in `filechooser-choose-file',
`filechooser-choose-files' and `filechooser-choose-directory' run.")

(defun filechooser--response (code &optional filenames entries)
  "Return the reply with response CODE, FILENAMES and alist ENTRIES."
  `((:uint32 ,code)
    ,(if filenames
         `(:array
           (:dict-entry "uris" (:variant (:array ,@(mapcar #'filechooser--file-uri
                                                           (ensure-list filenames)))))
           ,@(mapcar (lambda (cell) `(:dict-entry ,(car cell) (:variant ,(cdr cell))))
                     entries))
       '(:array :signature "{sv}"))))

(defun filechooser--return-value (filenames &rest entries)
  "Construct return value list of FILENAMES and alist ENTRIES.
The response is 0 (success) if there are FILENAMES, 1 (cancelled) otherwise."
  (filechooser--response (if filenames 0 1) filenames entries))

(defun filechooser-add-teardown-function (function)
  "Call FUNCTION when the current file selection ends.
FUNCTION is called without arguments, once, either when the selection
ends or earlier when the request is cancelled from outside, e.g. by a
newer request.  It should dismantle the user interface of the selection.
Outside of a request FUNCTION is not recorded."
  (when-let* ((request filechooser-current-request))
    (push function (filechooser-request-teardown request))))

(defun filechooser--teardown (request)
  "Call the teardown functions of REQUEST, newest first.
An error in one function does not prevent the others from running."
  (while-let ((function (pop (filechooser-request-teardown request))))
    (condition-case err
        (funcall function)
      (error (message "filechooser: Error during cleanup: %s"
                      (error-message-string err))))))

(defun filechooser--reply (request value)
  "Send VALUE as the reply to REQUEST unless it was answered already."
  (unless (filechooser-request-replied request)
    (setf (filechooser-request-replied request) t)
    (when-let* ((event (filechooser-request-event request)))
      (condition-case err
          (apply #'dbus-method-return-internal
                 (dbus-event-bus-name event)
                 (dbus-event-service-name event)
                 (dbus-event-serial-number event)
                 value)
        (dbus-error (message "filechooser: Could not reply to %s: %s"
                             (filechooser-request-method request)
                             (error-message-string err)))))))

(defun filechooser--request-stop (request)
  "Stop the selection of REQUEST as soon as it is the innermost one."
  (setf (filechooser-request-abort request) t)
  (filechooser--schedule-stop))

(defun filechooser--stop-innermost ()
  "Leave the innermost request if it must stop."
  (when-let* ((request (car filechooser--requests))
              ((filechooser-request-abort request)))
    (throw (filechooser-request-tag request) nil)))

(defun filechooser--schedule-stop ()
  "Stop the innermost request, if needed, once the command loop is idle.
The request cannot be left directly from a D-Bus handler running inside
of it: the handler must return first so that its own reply is sent."
  (when (and filechooser--requests
             (filechooser-request-abort (car filechooser--requests)))
    (run-at-time 0 nil #'filechooser--stop-innermost)))

(defun filechooser--supersede-requests ()
  "Cancel the requests being handled, as a newer request arrived."
  (dolist (request filechooser--requests)
    (unless (filechooser-request-abort request)
      (setf (filechooser-request-abort request) t)
      (filechooser--reply request (filechooser--return-value nil))
      (filechooser--teardown request))))

(defun filechooser--register-close (request)
  "Export the Request object of REQUEST so that the portal can close it."
  (when-let* ((handle (filechooser-request-handle request))
              ((string-prefix-p "/" handle))
              (event (filechooser-request-event request)))
    (condition-case err
        (setf (filechooser-request-close-object request)
              (dbus-register-method
               (dbus-event-bus-name event) "org.gnu.Emacs.FileChooser" handle
               "org.freedesktop.impl.portal.Request" "Close"
               (lambda (&rest _)
                 (filechooser--request-stop request)
                 :ignore)
               t))
      (dbus-error (message "filechooser: Could not export %s: %s"
                           handle (error-message-string err))))))

(defun filechooser--unregister-close (request)
  "Remove the Request object of REQUEST."
  (when-let* ((object (filechooser-request-close-object request)))
    (setf (filechooser-request-close-object request) nil)
    (dbus-unregister-object object)))

(defun filechooser--with-request (method args function)
  "Handle the portal METHOD called with ARGS by calling FUNCTION.
ARGS are the arguments of the method call: HANDLE, APP-ID,
PARENT-WINDOW, TITLE and OPTIONS.  FUNCTION is called without arguments
and should return the reply, see `filechooser--return-value'.  The
value returned is the reply for `dbus-handle-event' to send."
  (let* ((event (and (eq (car-safe last-input-event) 'dbus-event)
                     last-input-event))
         (request (filechooser--request-make
                   :method method :handle (nth 0 args) :app-id (nth 1 args)
                   :parent-window (nth 2 args) :event event))
         (value nil)
         (returned nil))
    (filechooser--supersede-requests)
    (push request filechooser--requests)
    (unwind-protect
        (progn
          (filechooser--register-close request)
          (setq value
                (let ((filechooser-current-request request))
                  (condition-case err
                      (let ((result (catch (filechooser-request-tag request)
                                      (list (funcall function)))))
                        (if result
                            (car result)
                          (filechooser--return-value nil)))
                    (quit (filechooser--return-value nil))
                    (error
                     (message "filechooser: %s" (error-message-string err))
                     (filechooser--response 2)))))
          (setq returned t))
      (setq filechooser--requests (delq request filechooser--requests))
      (filechooser--teardown request)
      (filechooser--unregister-close request)
      (unless returned
        (filechooser--reply request (filechooser--return-value nil)))
      (filechooser--schedule-stop))
    (when (filechooser-request-replied request)
      (signal 'filechooser-superseded nil))
    (setf (filechooser-request-replied request) t)
    value))

;;; Utility definitions
(defmacro filechooser--maybe-with-new-frame (minibuffer &rest body)
  "Excute BODY in a new frame if `filechooser-use-popup-frame' is non-nil.
MINIBUFFER is the value of minibuffer frame paramter."
  (declare (indent 1))
  (let ((framevar (make-symbol "frame")))
    `(let ((minibuffer-completing-file-name ,(eq minibuffer 'only))
           ;; The request can arrive while a minibuffer is active.
           (enable-recursive-minibuffers t))
       (if filechooser-use-popup-frame
           (let ((,framevar (make-frame '((name . ,(if (eq minibuffer 'only)
                                                       "filechooser-miniframe"
                                                     "filechooser-frame"))
                                          (minibuffer . ,minibuffer))))
                 (special-event-map filechooser--special-event-map))
             (filechooser-add-teardown-function
              (lambda ()
                (when (frame-live-p ,framevar)
                  (make-frame-invisible ,framevar t))))
             (unwind-protect
                 (with-selected-frame ,framevar
                   ,@body)
               (when (frame-live-p ,framevar)
                 (delete-frame ,framevar 'force))))
         ,@body))))

(defun filechooser-abort ()
  "Abort the file selection."
  (interactive)
  (if filechooser-current-request
      (throw (filechooser-request-tag filechooser-current-request) nil)
    (throw 'exit "Error: File selection aborted.")))

(defun filechooser--file-uri (filename)
  "Return the file URI for FILENAME with reserved characters escaped."
  (concat "file://"
          (url-hexify-string (expand-file-name filename)
                             url-path-allowed-chars)))

;;; Minibuffer based selection
(defun filechooser--multiple-group-function (completion transform)
  "Group function for `filechooser--multiple-loop-table'.
See Info node `(elisp) Programmed Completion' for COMPLETION and TRANSFORM."
  (if-let* ((display (rassoc completion filechooser--multiple-selection)))
      (if transform
          (abbreviate-file-name (car display))
        "Selected")
    (if transform completion "Select Multiple")))

(defun filechooser--multiple-loop-table (str pred action)
  "Completion table used for calling `completing-read' in a loop.
See Info node `(elisp) Programmed Completion' for STR, PRED and ACTION."
  (pcase action
    ('t (let ((dir (or (file-name-directory str) default-directory)))
          (cl-callf2 mapcar (lambda (sel)
                              (cons (car sel)
                                    (file-relative-name (car sel) dir)))
                     filechooser--multiple-selection)
          (append (mapcar #'cdr filechooser--multiple-selection)
                  (completion-file-name-table str pred t))))
    ('metadata '(metadata
                 (category . file)
                 (group-function . filechooser--multiple-group-function)))
    (_ (completion-file-name-table str pred action))))

(defun filechooser--read-file-name-1 (prompt &optional mustmatch dir default)
  "Read a filename with PROMPT and predicate made from active filters.
MUSTMATCH and DIR are as in `read-file-name'.  DEFAULT is the default filename."
  (catch 'continue
    (minibuffer-with-setup-hook
        (lambda () (use-local-map (make-composed-keymap filechooser-mininuffer-map
                                                        (current-local-map)))
          (when dir (setq default-directory dir)))
      (let ((use-file-dialog nil))
        (read-file-name
         prompt dir default mustmatch nil #'filechooser--filters-predicate)))))

(defun filechooser--handle-exisiting-file (filename &optional dir filters)
  "Handle an existing FILENAME according to `filechooser-save-existing-files'.
DIR is the directory to use if a new file name needs to be choosen and FILTERS
are the filters to use in that case."
  (pcase filechooser-save-existing-files
    ('uniquify
     (let ((n 1)
           (name (file-name-sans-extension filename))
           (ext (file-name-extension filename t)))
       (while (file-exists-p (format "%s-%s%s" name n ext))
         (cl-incf n))
       (format "%s-%s%s" name n ext)))
    ((or 'yes-or-no-p 'y-or-n-p)
     (if (funcall filechooser-save-existing-files
                  (format "File %s exists. Overwrite?" filename))
         filename
       (filechooser--read-file-name "Choose a new file name: "
                                    nil filters dir
                                    (file-relative-name filename dir))))
    (_ (funcall filechooser-save-existing-files filename))))

(defun filechooser--read-file-name (prompt &optional mustmatch filters dir default)
  "Read a filename with PROMPT and predicate made from FILTERS.
MUSTMATCH and DIR are as in `read-file-name'.  DEFAULT is the default filename.
If MULTIPLE is non-nil `completing-read-multiple' is used."
  (let* ((result t)
         (filechooser--filters (filechooser--filters filters))
         (filechooser--active-filters (filechooser--active-filters)))
    (while (eq t result)
      (setq result (filechooser--read-file-name-1 prompt mustmatch dir default)))
    (when (equal result default)
      (setq result (expand-file-name default dir)))
    (when (and default (file-directory-p result))
      (setq result (expand-file-name default result)))
    (if (or mustmatch (not (file-exists-p result)))
        result
      (filechooser--handle-exisiting-file result dir filters))))

(defun filechooser-read-file-name (prompt &optional dir filters mustmatch default)
  "Read a file name.
If `filechooser-use-popup-frame' is non-nil a new minibuffer only popup frame
is used, othewise the selected frame is used.
PROMPT is the minibuffer prompt.  MUSTMATCH and DIR are as in `read-file-name'.
FILTERS take the same form as elements of `filechooser-filters'. Only those
files which satisfy one of the active filters from FILTERS or
`filechooser-filters' are presented for completions."
  (filechooser--maybe-with-new-frame only
    (filechooser--read-file-name prompt mustmatch filters dir default)))

(defun filechooser-multiple-continue ()
  "Select current file and exit multiple file selection."
  (interactive)
  (setq this-command 'filechooser-multiple-continue)
  (call-interactively
   (key-binding (kbd filechooser-multiple-selection-key))))

(defun filechooser-multiple-finalize-current-selection ()
  "Exit the file selection with currently selected candidates."
  (interactive)
  (throw 'done nil))

(defun filechooser-multiple-select-all ()
  "Select all of current completion candidates."
  (interactive)
  (setq this-command 'filechooser-multiple-continue)
  (let* ((str (minibuffer-contents))
         (dir (file-name-directory str))
         (cands (completion-all-completions
                 str minibuffer-completion-table nil (length str))))
    (when (cdr (last cands))
      (setf (cdr (last cands)) nil))
    ;; Handle `completion-ignored-extensions'.
    (cl-callf completion-pcm--filename-try-filter cands)
    (setq filechooser--multiple-selection
          (delete-dups
           (mapcar (lambda (cand) (cons (expand-file-name cand dir) t)) cands)))
    (throw 'done dir)))

(defun filechooser--multiple-read-file-name (prompt &optional dir)
  "Read a filename with PROMPT and starting from DIR.
MAP contains additional key bindigs."
  (let ((result t))
    (while (eq t result)
      (setq result
            (catch 'continue
              (minibuffer-with-setup-hook
                  (lambda ()
                    (use-local-map (make-composed-keymap
                                    filechooser-multiple-selection-map
                                    (current-local-map))))
                (completing-read prompt #'filechooser--multiple-loop-table
                                 #'filechooser--filters-predicate t
                                 (abbreviate-file-name dir)
                                 'file-name-history)))))
    result))

(defun filechooser-read-file-names (prompt &optional dir filters)
  "Read multiple file names using `completing-read-multiple'.
If `filechooser-use-popup-frame' is non-nil a new minibuffer only popup frame
is used, othewise the selected frame is used.
PROMPT is the minibuffer prompt. DIR is the directory where selection starts.
FILTERS take the same form as elements of `filechooser-filters'. Only those
files which satisfy one of the active filters from FILTERS or
`filechooser-filters' are presented for completions."
  (setq dir (file-name-as-directory
             (expand-file-name (or dir default-directory))))
  (let* ((filechooser--filters (filechooser--filters filters))
         (filechooser--active-filters (filechooser--active-filters))
         selected filechooser--multiple-selection)
    (filechooser--maybe-with-new-frame only
      (while (setq dir
                   (catch 'done
                     (setq selected (expand-file-name
                                     (filechooser--multiple-read-file-name
                                      prompt dir)))
                     (cl-callf not
                         (alist-get selected filechooser--multiple-selection
                                    nil t #'equal))
                     (when (eq this-command 'filechooser-multiple-continue)
                       (expand-file-name (file-name-directory selected))))))
      (nreverse (mapcar #'car filechooser--multiple-selection)))))

(defun filechooser-save-files (prompt &optional dir files)
  "Read a directory name to save FILES in it.
If `filechooser-use-popup-frame' is non-nil a new minibuffer only popup frame
is used, othewise the selected frame is used.  PROMPT and DIR are as in
`read-directory-name'."
  (filechooser--maybe-with-new-frame only
    (when-let* ((save-dir (read-directory-name prompt dir)))
      (make-directory save-dir t)
      (let (names)
        (catch 'abort
          (dolist (file files)
            (let ((name (expand-file-name file save-dir)))
              (push (if (file-exists-p name)
                        (or (filechooser--handle-exisiting-file name save-dir)
                            (throw 'abort nil))
                      name)
                    names)))
          (nreverse names))))))

;;; Dired based selection
(define-minor-mode filechooser-dired-selection-mode
  "Minor mode that is activated during Dired based file selection.
It can be disabled to temporarily pause the selection and do other things
without exiting file selection."
  :global t
  :keymap nil
  (if filechooser-dired-selection-mode
      (progn
        (put 'filechooser-dired-marker 'filechooser--original dired-marker-char)
        (setq dired-marker-char filechooser-dired-marker))
    (setq dired-marker-char
          (or (get 'filechooser-dired-marker 'filechooser--original)
              dired-marker-char))))

(declare-function filechooser--adjust-selection-buffer nil)
(declare-function filechooser--process-changed-marks nil)
(declare-function filechooser-dired-clear-selection nil)

(let ((selection (make-hash-table :test #'equal))
      timer)

  (defun filechooser--adjust-selection-buffer ()
    (when (buffer-live-p (cdr filechooser--dired-selection))
      (with-current-buffer (cdr filechooser--dired-selection)
        (setf (cdr dired-directory) (hash-table-keys selection))
        (revert-buffer)))
    (setq timer nil))

  (defun filechooser-dired-clear-selection (&optional beg end)
    "Remove files from BEG to END from selection."
    (interactive)
    (with-current-buffer (cdr filechooser--dired-selection)
      (let ((dired-marker-char (get 'filechooser-dired-marker 'filechooser--original))
            (filechooser-dired-selection-mode nil))
        (if (eq t end)
            (dired-mark beg t)
          (dired-mark-files-in-region (or beg (point-min)) (or end (point-max))))
        (let ((files (delq nil (dired-map-over-marks
                                (dired-get-filename nil t) nil))))
          (dolist (buf filechooser--dired-buffers)
            (when (buffer-live-p buf)
              (with-current-buffer buf
                (save-excursion
                  (dolist (file files)
                    (when (dired-goto-file file)
                      (dired-unmark nil)))))))
          (dolist (file files)
            (remhash file selection)))))
    (filechooser--adjust-selection-buffer))

  (defun filechooser--process-changed-marks (beg end _length)
    "Deal with change in mark from BEG to END."
    (when (and filechooser-dired-selection-mode
               (derived-mode-p 'dired-mode)
               (eq (1+ beg) end))
      (save-excursion
        (goto-char beg)
        (cond
         ((or (invisible-p (1- (pos-eol)))
              (not (filechooser--filters-predicate
                    (dired-get-filename 'no-dir t))))
          (dired-unmark nil))
         ((and (re-search-forward dired-re-mark end t)
               (eq (preceding-char) dired-marker-char))
          (puthash (dired-get-filename nil t) t selection))
         ((and (re-search-forward dired-re-maybe-mark (1+ end) t))
          (remhash (dired-get-filename nil t) selection)))
        (unless timer
          (setq timer (run-with-timer
                       filechooser-dired-selection-debounce nil
                       #'filechooser--adjust-selection-buffer)))))))

(defun filechooser-dired-deselect (arg &optional interactive)
  "Deselect the file at point in selection buffer.
See `dired-mark' for ARG and INTERACTIVE."
  (interactive (list current-prefix-arg t))
  (filechooser-dired-clear-selection arg interactive))

(defun filechooser--dired-setup-buffer (_)
  "Setup the current buffer for file selection."
  (when (and (derived-mode-p 'dired-mode)
             (not (memq (current-buffer)
                        `(,(cdr filechooser--dired-selection)
                          ,@filechooser--dired-buffers))))
    (add-hook 'jit-lock-functions #'filechooser--dired-jit-filter 95 t)
    (jit-lock-mode t)
    (add-to-invisibility-spec 'filechooser-filter)
    (cl-pushnew (current-buffer) filechooser--dired-buffers)))

(defun filechooser-dired (&optional dir filters)
  "Select some files using Dired.
Running this command pops a Dired for directory DIR, and enters a recursive
editing session.  FILTERS are in the format of `filechooser-filters'."
  (unless (and filechooser--dired-selection
               (file-directory-p (car filechooser--dired-selection)))
    (setq filechooser--dired-selection (list (make-temp-file "filechooser-selection-" t))))
  (let* ((overriding-map `((t . ,filechooser-dired-overriding-map)))
         (filechooser--filters (filechooser--filters filters))
         (filechooser--active-filters (filechooser--active-filters))
         filechooser--dired-buffers)
    (save-window-excursion
      (unwind-protect
          (progn
            (pop-to-buffer
             (setcdr filechooser--dired-selection
                     (dired-noselect (list (car filechooser--dired-selection))))
             '(display-buffer-in-side-window
               (side . left) (window-width . 0.3)))
            (filechooser-dired-selection-mode)
            (filechooser-dired-clear-selection)
            (redisplay)
            (with-current-buffer (cdr filechooser--dired-selection)
              (setq mode-line-format " Selected files")
              (dired-hide-details-mode)
              (add-hook 'jit-lock-functions #'filechooser--dired-jit-abbreviate 95 t)
              (jit-lock-mode t)
              (use-local-map
               (define-keymap :parent (current-local-map)
                 "<remap> <dired-unmark>" #'filechooser-dired-deselect
                 "<remap> <dired-unmark-all-marks>" #'filechooser-dired-clear-selection)))
            (push overriding-map emulation-mode-map-alists)
            (add-hook 'window-buffer-change-functions #'filechooser--dired-setup-buffer)
            (add-hook 'after-change-functions #'filechooser--process-changed-marks)
            (other-window 1)
            (dired (or dir default-directory))
            (filechooser--dired-setup-buffer nil)
            (unless (recursive-edit)
              (filechooser--adjust-selection-buffer)
              (with-current-buffer (cdr filechooser--dired-selection)
                (cdr dired-directory))))
        (cl-callf2 delq overriding-map emulation-mode-map-alists)
        (filechooser-dired-clear-selection)
        (filechooser-dired-selection-mode -1)
        (remove-hook 'window-buffer-change-functions #'filechooser--dired-setup-buffer)
        (remove-hook 'after-change-functions #'filechooser--process-changed-marks)
        (kill-buffer (cdr filechooser--dired-selection))
        (setcdr filechooser--dired-selection nil)
        (dolist (buf filechooser--dired-buffers)
          (with-current-buffer buf
            (jit-lock-unregister #'filechooser--dired-jit-filter)
            (remove-from-invisibility-spec 'filechooser-filter)))))))

(defun filechooser--dired-jit-filter (beg end)
  "Hide files that don't match current filters from BEG to END."
  (setq end (progn (goto-char end) (forward-line 1) (pos-eol)))
  (setq beg (progn (goto-char beg) (forward-line -1) (goto-char (pos-bol))))
  (while (< (point) end)
    (when-let* ((name (dired-get-filename 'no-dir t)))
      (alter-text-property (1- (point)) (pos-eol) 'invisible
                           (lambda (val)
                             (setq val (ensure-list val))
                             (if (filechooser--filters-predicate name)
                                 (cl-callf2 delq 'filechooser-filter val)
                               (cl-pushnew 'filechooser-filter val)))))
    (forward-line))
  `(jit-lock-bounds ,beg . ,end))

(defun filechooser--dired-jit-abbreviate (beg end)
  "Ellipesize filenames from BEG to END."
  (setq end (progn (goto-char end) (pos-eol)))
  (setq beg (progn (goto-char beg) (goto-char (pos-eol))))
  (while (< (point) end)
    (when-let* ((file (dired-get-filename nil t))
                (name (file-name-directory file))
                (name-end (+ (dired-move-to-filename) (length name))))
      (put-text-property (point) name-end 'display ".../")
      (put-text-property (point) name-end 'help-echo file))
    (forward-line))
  `(jit-lock-bounds ,beg . ,end))

(defun filechooser-with-dired (_prompt &optional dir filters)
  "Select some files using Dired.
If `filechooser-use-popup-frame' is non-nil a new frame is used for selection,
otherwise selected frame is used. DIR is the directory for initial Dired
buffer.  FILTERS are used to restrict selection to a subset of files."
  (filechooser--maybe-with-new-frame t (filechooser-dired dir filters)))

;;; Method handlers
(defun filechooser--option (opts name)
  "Return the value of the option NAME in the options alist OPTS."
  (caar (alist-get name opts nil nil #'equal)))

(defun filechooser--option-directory (opts name)
  "Return the directory in the byte array option NAME of OPTS, or nil."
  (when-let* ((bytes (filechooser--option opts name))
              (dir (dbus-byte-array-to-string (butlast bytes)))
              ((not (string-empty-p dir))))
    (file-name-as-directory dir)))

(defun filechooser-handle-open-file (handle app-id parent title &rest opts)
  "Handle OpenFile request with prompt TITLE and options OPTS.
HANDLE, APP-ID and PARENT are the other arguments of the method call."
  (setq opts (or (plist-get opts :array) (car opts)))
  (filechooser--with-request
   "OpenFile" (list handle app-id parent title opts)
   (lambda ()
     (let ((filters (filechooser--make-filters opts))
           (dir (filechooser--option-directory opts "current_folder"))
           (filechooser-select-directory
            (and (filechooser--option opts "directory") t)))
       (filechooser--return-value
        (if (filechooser--option opts "multiple")
            (progn
              (setq filechooser-current-operation filechooser-choose-files)
              (funcall filechooser-choose-files (format "%s: " title) dir filters))
          (setq filechooser-current-operation filechooser-choose-file)
          (funcall filechooser-choose-file (format "%s: " title) dir filters t)))))))

(defun filechooser-handle-save-file (handle app-id parent title &rest opts)
  "Handle SaveFile request with prompt TITLE and options OPTS.
HANDLE, APP-ID and PARENT are the other arguments of the method call."
  (setq opts (or (plist-get opts :array) (car opts)))
  (filechooser--with-request
   "SaveFile" (list handle app-id parent title opts)
   (lambda ()
     (setq filechooser-current-operation filechooser-choose-file)
     (filechooser--return-value
      (funcall
       filechooser-choose-file
       (format "%s: " title)
       (filechooser--option-directory opts "current_folder")
       (filechooser--make-filters opts) nil
       (filechooser--option opts "current_name"))))))

(defun filechooser-handle-save-files (handle app-id parent title &rest opts)
  "Handle SaveFiles request with prompt TITLE and options OPTS.
HANDLE, APP-ID and PARENT are the other arguments of the method call."
  (setq opts (or (plist-get opts :array) (car opts)))
  (filechooser--with-request
   "SaveFiles" (list handle app-id parent title opts)
   (lambda ()
     (setq filechooser-current-operation filechooser-choose-directory)
     (filechooser--return-value
      (funcall
       filechooser-choose-directory
       (format "%s: " title)
       (filechooser--option-directory opts "current_folder")
       (mapcar (lambda (file) (dbus-byte-array-to-string (butlast file)))
               (filechooser--option opts "files")))))))

;;; Starting Service
;;;###autoload
(defun filechooser-start ()
  "Start the filechooser.

It works by using d-bus and xdg-desktop-portal and implements
`org.freedesktop.impl.portal.FileChooser'"
  (interactive)
  (cl-flet ((register (method handler)
              (dbus-register-method
               :session "org.gnu.Emacs.FileChooser"
               "/org/freedesktop/portal/desktop"
               "org.freedesktop.impl.portal.FileChooser"
               method handler t)))
    (register "OpenFile" 'filechooser-handle-open-file)
    (register "SaveFile" 'filechooser-handle-save-file)
    (register "SaveFiles" 'filechooser-handle-save-files)
    (dbus-register-method :session "org.gnu.Emacs.FileChooser"
                          nil "org.freedesktop.DBus.Properties"
                          "GetAll" (lambda (&rest _args) :ignore) t)
    (dbus-register-service :session "org.gnu.Emacs.FileChooser")))

(provide 'filechooser)
;;; filechooser.el ends here
