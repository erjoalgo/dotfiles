(in-package :STUMPWM)

;; defined outside this system: load-stumpwmrc-file in .stumpwmrc, which
;; loads it; the raise-* commands by define-run-or-pull-program in
;; top-map-bindings.lisp, which init.lisp loads at runtime
(declaim (ftype function load-stumpwmrc-file
                raise-browser raise-x-terminal-emulator))

(defparameter *stumpwm-top-directory*
  ;; TODO find current file, e.g. __file__
  ;; (UIOP/LISP-BUILD:CURRENT-LISP-FILE-PATHNAME)
  (merge-pathnames  ".stumpwmrc.d/lisp/" (user-homedir-pathname)))

(defparameter *data-private* #P"~/.local/stumpwm/")

(defparameter *data-private-one-way* #P"~/.local/stumpwm/")

(defparameter *data-dirs*
  (list
   (merge-pathnames
    "data/*/"
    (uiop:pathname-parent-directory-pathname *stumpwm-top-directory*))
   *data-private*
   *data-private-one-way*))

(defparameter *browser-classes*
  '("Iceweasel" "Firefox"  "Navigator"  "Chromium" "chromium-browser"
    "Tor Browser" "Google-chrome" "Firefox-esr"))

(defparameter *browser-cmd*
  `("chrome.sh"))

(defparameter emacs-classes
  (list "emacs" "GoogleEmacs"))
