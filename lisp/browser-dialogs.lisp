(in-package :STUMPWM)

(defun show-browser-dialog-in-hidden-group (win)
  "Switch to the group of a new browser dialog that isn't in the current
group. Chromium's \"Leave site?\" dialog blocks input to all its windows."
  (let* ((browser-p (member (window-class win) *browser-classes*
                            :test #'string-equal))
         (dialog-p (window-transient-p win))
         (group (window-group win))
         (hidden-p (not (eq group (current-group)))))
    (when (and browser-p dialog-p hidden-p)
      (message "showing ~A dialog \"~A\" in group ~A"
               (window-class win) (window-name win) (group-name group))
      (switch-to-group group))))

;; add-hook prepends: loading this file before run-raise-programs makes
;; this run after raise-window-in-original-group, which may move the window.
(add-hook stumpwm:*new-window-hook* 'show-browser-dialog-in-hidden-group)

(defun focus-hidden-browser-dialog (new-win old-win)
  "When a browser window is focused while one of the browser's dialogs is
covered by another window, focus the dialog instead."
  (declare (ignore old-win))
  (labels ((browser-p (win)
             (member (window-class win) *browser-classes* :test #'string-equal))
           (hidden-dialog-p (win)
             (and (browser-p win)
                  (window-transient-p win)
                  (or (not (eq (window-group win) (current-group)))
                      (not (window-visible-p win))))))
    (let* ((focused-browser-p (and (browser-p new-win)
                                   (not (window-transient-p new-win))))
           (dialog (when focused-browser-p
                     (find-if #'hidden-dialog-p
                              (screen-windows (window-screen new-win))))))
      (when dialog
        (message "focusing hidden ~A dialog \"~A\""
                 (window-class dialog) (window-name dialog))
        (focus-all dialog)))))

(add-hook stumpwm:*focus-window-hook* 'focus-hidden-browser-dialog)
