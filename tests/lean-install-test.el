;;; lean-install-test.el --- Tests for lisp/lean-install.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Zero network: `package-installed-p', `package-install',
;; `package-refresh-contents' and `my/online-p' are stubbed.
;; Run from the repository root:
;;   emacs --batch -Q -l tests/lean-install-test.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)

(require 'lean-install (expand-file-name "../lisp/lean-install"
                                         (file-name-directory (macroexp-file-name))))

(defconst lean-install-test-not-found
  '(file-error "https://melpa.org/packages/lsp-mode-20260702.527.tar" "Not found")
  "What `package-install' signals when the index lists a deleted build.")

(defvar lean-install-test-log nil
  "Calls the stubs received, most recent first.")

(defmacro lean-install-test-with-stubs (installed online failures &rest body)
  "Run BODY with the package functions stubbed and an empty call log.
INSTALLED and ONLINE are what `package-installed-p' and `my/online-p'
return.  The first FAILURES calls to `package-install' signal
`lean-install-test-not-found'."
  (declare (indent 3))
  `(let ((lean-install-test-log nil)
         (failures-left ,failures))
     (cl-letf (((symbol-function 'package-installed-p)
                (lambda (&rest _) ,installed))
               ((symbol-function 'my/online-p)
                (lambda () (push 'online-p lean-install-test-log) ,online))
               ((symbol-function 'package-refresh-contents)
                (lambda (&rest _) (push 'refresh lean-install-test-log)))
               ((symbol-function 'package-install)
                (lambda (package &rest _)
                  (push (list 'install package) lean-install-test-log)
                  (when (> failures-left 0)
                    (setq failures-left (1- failures-left))
                    (signal (car lean-install-test-not-found)
                            (cdr lean-install-test-not-found))))))
       ,@body)))

(ert-deftest lean-install-test-stale-index-refreshes-once-and-retries ()
  "A download that fails on a stale index refreshes it once, then succeeds."
  (lean-install-test-with-stubs nil t 1
    (my/lean4-package-install 'lsp-mode)
    (should (equal (reverse lean-install-test-log)
                   '(online-p (install lsp-mode) refresh (install lsp-mode))))))

(ert-deftest lean-install-test-installed-package-is-left-alone ()
  "An installed package needs no network check, refresh or install."
  (lean-install-test-with-stubs t t 0
    (my/lean4-package-install 'lsp-mode)
    (should-not lean-install-test-log)))

(ert-deftest lean-install-test-offline-skips-install ()
  "Offline, the install is skipped without a refresh or an error."
  (lean-install-test-with-stubs nil nil 0
    (my/lean4-package-install 'lsp-mode)
    (should (equal lean-install-test-log '(online-p)))))

(ert-deftest lean-install-test-failed-retry-signals-once ()
  "When the retry fails too, its error reaches the caller once, with no loop."
  (lean-install-test-with-stubs nil t 2
    (should (equal (should-error (my/lean4-package-install 'lsp-mode))
                   lean-install-test-not-found))
    (should (equal (reverse lean-install-test-log)
                   '(online-p (install lsp-mode) refresh (install lsp-mode))))))

;;; lean-install-test.el ends here
