;;; lean-install.el --- Install Lean 4 packages past a stale package index -*- lexical-binding: t; -*-

;;; Commentary:

;; MELPA deletes old builds when it rebuilds a package, so a cached index
;; can list a tarball that is gone ("Not found").  Used by the Lean 4
;; section of init.el and by tests/lean-install-test.el.

;;; Code:

(require 'package)

(defun my/online-p ()
  "Return non-nil if an interface other than loopback has an IPv4 address."
  (seq-some (lambda (interface) (/= (aref (cdr interface) 0) 127))
            (network-interface-list nil 'ipv4)))

(defun my/lean4-package-install (package)
  "Install PACKAGE if missing and online, retrying once after an index refresh."
  (when (and (not (package-installed-p package)) (my/online-p))
    (condition-case nil
        (package-install package)
      (error
       (package-refresh-contents)
       (package-install package)))))

(provide 'lean-install)
;;; lean-install.el ends here
