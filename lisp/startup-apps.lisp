(in-package :STUMPWM)

;; defined by define-run-or-pull-program in top-map-bindings.lisp, which init loads
(declaim (ftype function raise-browser raise-x-terminal-emulator))

(defun start-apps-default ()
  (correct-screen-all-connected-displays)
  (raise-browser)
  (raise-x-terminal-emulator)
  (emacs))

(defun startup-apps-run ()
  (let ((hostname-specific-apps-pathname
          (merge-pathnames (format nil ".~A-apps.lisp" (SB-UNIX:UNIX-GETHOSTNAME))
                           (user-homedir-pathname))))
    (if (probe-file hostname-specific-apps-pathname)
        (load hostname-specific-apps-pathname)
        (start-apps-default))))
