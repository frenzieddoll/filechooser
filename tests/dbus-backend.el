;;; dbus-backend.el --- Scripted backend for D-Bus integration tests -*- lexical-binding: t; -*-

;;; Commentary:
;; Loaded by tests/dbus-integration.sh in a private session bus.  The
;; title of a request selects the behavior of the user interface:
;; "ok" returns a file, "cancel" quits, "error" signals an error and
;; "wait" waits until the request is stopped.

;;; Code:
(require 'filechooser)

(defun dbus-backend--choose (prompt &rest _)
  "Answer according to PROMPT."
  (pcase (string-trim-right prompt ": ")
    ("ok" (if filechooser-select-directory "/tmp/dir" "/tmp/日本 a.txt"))
    ("cancel" (signal 'quit nil))
    ("error" (error "Scripted failure"))
    ("wait" (while t (read-event nil nil 0.05)))))

(defun dbus-backend--choose-files (prompt &rest _)
  "Answer according to PROMPT with several files."
  (and (dbus-backend--choose prompt) '("/tmp/a" "/tmp/b c")))

(setq filechooser-choose-file #'dbus-backend--choose
      filechooser-choose-files #'dbus-backend--choose-files
      filechooser-choose-directory #'dbus-backend--choose-files
      filechooser-use-popup-frame nil)

(filechooser-start)
(message "backend ready")
;; In an interactive Emacs the command loop reports errors of D-Bus
;; handlers, e.g. `filechooser-superseded'; here they would end Emacs.
(while t
  (condition-case err
      (read-event nil nil 0.05)
    (error (message "handler error: %S" err))))
;;; dbus-backend.el ends here
