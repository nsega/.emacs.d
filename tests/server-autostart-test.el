;;; server-autostart-test.el --- Tests for lisp/server-autostart.el -*- lexical-binding: t; -*-

;;; Commentary:

;; No real socket: `server-start', `server-running-p', `daemonp',
;; `display-graphic-p' and `display-warning' are stubbed, and
;; `noninteractive' is let-bound.
;; Run from the repository root:
;;   emacs --batch -Q -l tests/server-autostart-test.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)

(require 'server-autostart (expand-file-name "../lisp/server-autostart"
                                             (file-name-directory (macroexp-file-name))))

(defvar server-autostart-test-log nil
  "Calls the stubs received, most recent first.")

(defmacro server-autostart-test-with-stubs (state &rest body)
  "Run BODY with an empty call log, as an Emacs in STATE.
STATE is a plist of literals.  :batch, :daemon and :graphic are what
`noninteractive', `daemonp' and `display-graphic-p' say, :running is
what `server-running-p' returns, and :start-error, when non-nil, is the
error `server-start' signals."
  (declare (indent 1))
  `(let ((server-autostart-test-log nil)
         (noninteractive ,(plist-get state :batch)))
     (cl-letf (((symbol-function 'daemonp)
                (lambda () ,(plist-get state :daemon)))
               ((symbol-function 'display-graphic-p)
                (lambda (&rest _) ,(plist-get state :graphic)))
               ((symbol-function 'server-running-p)
                (lambda (&rest _)
                  (push 'running-p server-autostart-test-log)
                  ,(plist-get state :running)))
               ((symbol-function 'server-start)
                (lambda (&rest _)
                  (push 'start server-autostart-test-log)
                  ,(when-let* ((err (plist-get state :start-error)))
                     `(signal ',(car err) ',(cdr err)))))
               ((symbol-function 'display-warning)
                (lambda (type message &optional level &rest _)
                  (push (list 'warning type message level)
                        server-autostart-test-log))))
       ,@body)))

(ert-deftest server-autostart-test-starts-when-none-runs ()
  "A graphical Emacs with no server running starts one."
  (server-autostart-test-with-stubs (:graphic t)
    (my/server-autostart)
    (should (equal (reverse server-autostart-test-log) '(running-p start)))))

(ert-deftest server-autostart-test-skips-when-one-runs ()
  "A second Emacs leaves the running server's socket alone."
  (server-autostart-test-with-stubs (:graphic t :running t)
    (my/server-autostart)
    (should (equal server-autostart-test-log '(running-p)))))

(ert-deftest server-autostart-test-skips-in-batch ()
  "A batch Emacs neither probes for a server nor starts one."
  (server-autostart-test-with-stubs (:batch t :graphic t)
    (my/server-autostart)
    (should-not server-autostart-test-log)))

(ert-deftest server-autostart-test-skips-as-daemon ()
  "A daemon already serves, so it neither probes nor starts again."
  (server-autostart-test-with-stubs (:daemon t :graphic t)
    (my/server-autostart)
    (should-not server-autostart-test-log)))

(ert-deftest server-autostart-test-skips-in-terminal ()
  "A terminal Emacs leaves the server to a graphical one."
  (server-autostart-test-with-stubs (:graphic nil)
    (my/server-autostart)
    (should-not server-autostart-test-log)))

(ert-deftest server-autostart-test-failed-start-warns ()
  "A failed start becomes a warning, so the rest of startup still runs."
  (server-autostart-test-with-stubs
      (:graphic t
       :start-error (file-error "Cannot bind server socket" "Operation not permitted"))
    (my/server-autostart)
    (should (equal (reverse server-autostart-test-log)
                   '(running-p start
                     (warning server
                              "Could not start the Emacs server: Cannot bind server socket: Operation not permitted"
                              :warning))))))

;;; server-autostart-test.el ends here
