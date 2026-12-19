;;; server-autostart.el --- Start the Emacs server at launch -*- lexical-binding: t; -*-

;;; Commentary:

;; Lets `emacsclient -n FILE' open FILE in the graphical Emacs without a
;; manual M-x server-start.  Used by the Emacs Server section of init.el
;; and by tests/server-autostart-test.el.

;;; Code:

(require 'server)

(defun my/server-autostart ()
  "Start the Emacs server in a graphical Emacs unless one already runs.
Skip in batch, in a daemon (which already serves), in a terminal Emacs,
and when `server-running-p' says a server runs, so a second Emacs never
takes over the first one's socket.  A failed start becomes a warning, so
the rest of `emacs-startup-hook' still runs."
  (unless (or noninteractive
              (daemonp)
              (not (display-graphic-p))
              (server-running-p))
    (condition-case-unless-debug err
        (server-start)
      (error (display-warning
              'server
              (format "Could not start the Emacs server: %s"
                      (error-message-string err))
              :warning)))))

(provide 'server-autostart)
;;; server-autostart.el ends here
