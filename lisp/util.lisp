(in-package :STUMPWM)

(defmacro future (&rest expr)
  `(bt:make-thread
    (lambda () (progn ,@expr))
    :name (prin1-to-string ',expr)))

(defun file-string (path)
  (with-open-file (stream path)
    (let* ((n-estimate (file-length stream))
	   (data (make-string n-estimate))
	   (n (read-sequence data stream)))
      (unless (= n n-estimate)
	(setf data (subseq data 0 n)))
      data)))

(export '(file-string) :STUMPWM)

(defun machine-get-uuid ()
  (let ((mount-output (run-shell-command "mount" t)))
    (cl-ppcre:register-groups-bind
        (root-device-name)
        ("(?m)^([^	 ]+) on / " mount-output)
      (let* ((cmd (format nil "lsblk ~A -o uuid" root-device-name))
             (lsblk-out (run-shell-command cmd t))
             (uuid (second (cl-ppcre:split #\Newline lsblk-out))))
        (assert uuid)
        uuid))))

(defparameter *machine-uuid* (machine-get-uuid))

(defun ensure-directory-exists (pathname &key (max-parents 0))
  (unless (probe-file pathname)
    (let ((parent
            (uiop:pathname-parent-directory-pathname
             (uiop:ensure-directory-pathname pathname))))
      (when (and (not (equal parent pathname))
                 (or (eq t max-parents) (> max-parents 0)))
        (ensure-directory-exists
         parent
         :max-parents (if (eq t max-parents) t (1- max-parents)))))
    (SB-POSIX:MKDIR pathname #o775)))

(defun deep-copy-map (source-map)
  (let ((new-map (make-sparse-keymap)))
    (dolist (binding (kmap-bindings source-map))
      (let ((key (binding-key binding))
	    (command (binding-command binding)))
	(define-key new-map key command)))
    new-map))

(defvar *whitespace-chars* '(#\Space #\Newline #\Backspace #\Tab
			     #\Linefeed #\Page #\Return #\Rubout))
(defun trim-spaces (str)
  (string-trim '(#\space #\tab #\newline) str))
(export '(trim-spaces) :STUMPWM)

(defun string-blank-p (string)
  (or (null string)
      (zerop (length (trim-spaces string)))))

(defun log-timestamped-entry (entry fn)
  (with-open-file (fh fn
		      :if-does-not-exist :create
		      :if-exists :append
		      :direction :output
		      )
    (format fh "~A~A~A~%"
	    entry
	    (coerce '(#\Tab) 'string)
	    (time-date-and-time))))
(export '(log-timestamped-entry) :STUMPWM)

(defmacro define-stumpwm-type-for-completion
    (sym completion-form)
  `(define-stumpwm-type ,sym (input prompt)
     (or (argument-pop input)
	 (completing-read
	  (current-screen)
	  prompt
	  ,completion-form))))

(defun hide-message-windows ()
  (when (timer-p *message-window-timer*)
    (cancel-timer *message-window-timer*)
    (setf *message-window-timer* nil))
  (progn (unmap-all-message-windows) (unmap-all-message-windows)))

(defun last-messages ()
  (reverse (screen-last-msg (current-screen))))

(defun expand-user (fn)
  (cl-ppcre:regex-replace "^~/" fn (user-homedir-pathname)))

(defmacro -> (&rest forms)
  (if (cadr forms)
      ;;(destructuring-bind (first (a a-rest) . rest) forms
      ;;`(-> a first a-rest ,@rest))
      (destructuring-bind (first second . rest) forms
	(destructuring-bind (a . a-rest) (if (atom second)
					     (cons second nil)
					     second)
	  `(-> ,(apply 'list a first a-rest) ,@rest)))
      (car forms)))

(defmacro ->> (&rest forms)
  (if (second forms)
      (destructuring-bind (a b . cde) forms
	(let ((b (if (atom b) (list b) b)))
	  `(->> ,(nconc b (list a)) ,@cde)))
      (first forms)))

(defmacro define-stumpwm-type-from-wild-pathname
    (type-name-sym wild-pathanme &key allow-nonexistent)
  `(define-stumpwm-type ,type-name-sym (input prompt)
     (or (argument-pop input)
         (let ((selection (completing-read (current-screen)
                                           prompt
                                           (mapcar #'pathname-name
                                                   (directory ,wild-pathanme))
                                           :require-match ,(not allow-nonexistent))))
           (when selection
             (merge-pathnames selection ,wild-pathanme)))
	 (throw 'error "Abort."))))

'(defun which (program-name)
  (loop
    with program-pathname = (pathname program-name)
    for path-directory in (ppcre:split #\: (getenv "PATH"))
      thereis
      (loop for pathname in (directory
                             (make-pathname :name :WILD
                                            :type :WILD
                                            :defaults (pathname-as-directory path-directory)))
              thereis (and
                       (pathname-name (probe-file pathname)) ;; regular file
                       (PATHNAME-IS-EXECUTABLE-P pathname)   ;; executable
                       (equal (pathname-name pathname) (pathname-name program-pathname)) ;;name matches
                       (equal (pathname-type pathname) (pathname-type program-pathname)) ;;extension matches, if any
                       pathname))))

(defun which (program-name)
  (let* ((cmd (format nil "which ~A" program-name))
         (out (run-shell-command cmd t))
         (trimmed (trim-spaces out)))
    (unless (zerop (length trimmed)) trimmed)))

(defun window-pid (win)
  (car (xlib:get-property (WINDOW-XWIN win) :_NET_WM_PID)))

(defun find-window-by-pid (pid)
  (loop for group in (stumpwm::sort-groups (stumpwm:current-screen))
          thereis
          (loop for win in (group-windows group)
                  thereis (when (= pid (window-pid win))
                            win))))

(export '(window-pid) :STUMPWM)
(export '(find-window-by-pid) :STUMPWM)

(defmacro eval-async (&body form)
  `(sb-thread:make-thread
    (lambda () ,@form)))

(defun run-command-retcode-output (command &optional args)
  (let (proc string)
    (setf string (with-output-to-string (out)
                   (setf proc
                         (sb-ext:run-program
                          command args
                          :wait t
                          :output out
                          :search t))))
    (values (sb-ext:process-exit-code proc)
            string)))

(defun run-command-sync-notify-on-error (command &optional args)
  (multiple-value-bind (retcode output)
      (run-command-retcode-output command args)
    (if (zerop retcode)
        output
        (message-wrapped "error: ~A ~A failed with ~A: ~A"
                         command args (zerop retcode) output))))

(defun run-command-async (command &optional args on-success on-error)
  (future
    (multiple-value-bind (retcode output)
        (run-command-retcode-output command
                                    ;; coerce all args to string
                                    (mapcar 'princ-to-string args))
      ;; Report on the main thread: drawing from this thread can hit an X
      ;; error while holding CLX's display lock, freezing stumpwm.
      (call-in-main-thread
       (lambda ()
         (if (zerop retcode)
             (if on-success
                 (unless (eq on-success t)
                   (funcall on-success retcode output))
                 (progn
                   (format t "DDEBUG TRACE: util.lisp 0orj~%")
                   (message-wrapped "^2success of '~A ~{~A~^ ~}'^*"
                                    command args)))
             (if on-error
                 (unless (eq on-error t)
                   (format t "DDEBUG TRACE: util.lisp ehht~%")
                   (funcall on-error retcode output))
                 (message-wrapped
                  "^1non-zero exit: ~A of '~A ~{~A~^ ~}': ~A^*"
                  retcode
                  command args
                  output))))))))

(defun run-command-async-notify-on-error (command &optional args)
  (run-command-async command args t nil))

(defun wrap-text (text &optional max-chars-per-line)
  (loop for text in (ppcre:split #\Newline text)
        with chunks
        do
           (loop with len = (length text)
                 with idx = 0
                 while (< idx len)
                 as new-idx = (+ idx max-chars-per-line)
                 do (push (subseq text idx (min len new-idx)) chunks)
                 do (setf idx new-idx))
        finally (return (nreverse chunks))))

(defvar *message-lock* (bt:make-lock))

(defun message-wrapped (fmt &rest args)
  (let ((text (apply #'format nil fmt args)))
    ;; Draw on the main thread (call-in-main-thread queues it when called
    ;; from another thread): drawing from a background thread can hit an
    ;; X error while holding CLX's display lock, freezing stumpwm.
    (call-in-main-thread
     (lambda ()
       (let* ((screen (current-screen))
              (pixels-per-char (text-line-width
                                (screen-font screen) "a"
                                :translate #'translate-id))
              (pixels-per-line (screen-width screen))
              (chars-per-line (floor pixels-per-line pixels-per-char)))
         (if (zerop chars-per-line)
             (progn
               (warn "no usable displays?")
               (bt:with-lock-held (*message-lock*)
                 (STUMPWM::message (apply #'format nil fmt args))))
             (progn
               (assert (> chars-per-line 0))
               (bt:with-lock-held (*message-lock*)
                 (echo-string-list screen (wrap-text text chars-per-line))))))))))

(export '(message-wrapped) :STUMPWM)

(defun call-in-main-thread-and-wait (fn)
  "Run FN on stumpwm's main thread and return its values.
From another thread, queue it with call-in-main-thread and wait; an error
in FN is signaled again in the calling thread instead of on the main thread."
  (if (in-main-thread-p)
      (funcall fn)
      (let ((done (sb-thread:make-semaphore))
            values
            fn-error)
        (call-in-main-thread
         (lambda ()
           ;; Signal even on a non-local exit (a throw out of FN), or the
           ;; caller would wait forever.
           (unwind-protect
                (handler-case (setf values (multiple-value-list (funcall fn)))
                  (error (err) (setf fn-error err)))
             (sb-thread:signal-semaphore done))))
        (sb-thread:wait-on-semaphore done)
        (when fn-error
          (error fn-error))
        (values-list values))))

(export '(call-in-main-thread-and-wait) :STUMPWM)

(defun safe-read-one-line (&rest args)
  "read-one-line, from any thread: the prompt runs on the main thread."
  (call-in-main-thread-and-wait (lambda () (apply #'read-one-line args))))

(export '(safe-read-one-line) :STUMPWM)

(defun safe-set-x-selection (&rest args)
  "set-x-selection, from any thread: it runs on the main thread."
  (call-in-main-thread-and-wait (lambda () (apply #'set-x-selection args))))

(export '(safe-set-x-selection) :STUMPWM)

(defparameter *message-colors*
  '(:black
    :red
    :green
    :yellow
    :blue
    :magenta
    :cyan
    :white)
  "Message colors.")

(defun message-colorize (msg color)
  (let* ((color-sym (-> color princ-to-string string-upcase (intern :keyword)))
         (idx (position color-sym *message-colors*)))
    (if idx
        (format nil "^~D ~A^*" idx msg)
        (error "no such color: ~A. choices: ~A"
               color
               *message-colors*))))

(export '(message-colorize *message-colors*) :STUMPWM)

(defmacro def-thread-start (thread-var &body body)
  `(progn
     (defvar ,thread-var nil)
     (when (and ,thread-var
                (sb-thread:thread-alive-p ,thread-var))
       (sb-thread:terminate-thread ,thread-var))
     (setf ,thread-var
           (sb-thread:make-thread (lambda () ,@body)
                                  :name (symbol-name ',thread-var)))))

(defun first-existing-file (&rest files)
  (loop for file in files thereis
                          (and (probe-file (parse-namestring file))
	                       file)))

(defun first-existing-command (&rest commands)
  "assume command has no spaces or funny characters"
  (->> (run-shell-command (format nil "which ~{~A~^ ~}" commands) t)
       (cl-ppcre:split #\Newline)
       (car)))

(defmacro with-elapsed-time (elapsed-time-ms-var form &body body)
  (let ((start-time-sym (gensym "start-time")))
    `(let ((,start-time-sym (get-internal-real-time)))
       ,form
       (let ((,elapsed-time-ms-var (- (get-internal-real-time) ,start-time-sym)))
         ,@body))))

(define-stumpwm-type :non-blank-string (input prompt)
  (or (argument-pop input)
      (let ((line (safe-read-one-line (current-screen) prompt)))
        (when (and line (not (string-blank-p line)))
          line))
      (throw 'error "Abort.")))

(defmacro define-stumpwm-type-with-completion
    (type-name list-form
     &key
       (key-fn 'identity)
       (value-fn 'identity)
       (no-hints t))
  `(define-stumpwm-type ,type-name (input prompt)
     (or
      (argument-pop input)
      (when-let*
          ((selection
            (selcand:select
             :candidates ,list-form
             :prompt prompt
             :stringify-fn (function ,key-fn)
             :autoselect-if-single nil
             :no-hints ,no-hints)))
        (,value-fn selection))
      (throw 'error "Abort"))))

(defun visible-window-pids ()
  (mapcar #'window-pid (top-windows)))

(defun x-www-browser (url &optional raise-browser-window)
  (prog1
      (SB-EXT:RUN-PROGRAM (car *browser-cmd*)
                          (append (cdr *browser-cmd*) (list url))
                          :search t :wait nil :output t :error t)
    (when raise-browser-window
      (stumpwm::raise-browser))))

(export '(x-www-browser) :STUMPWM)

(defun blocking-threads (&key action)
  (loop with owners = nil
        for thread in (sb-thread:list-all-threads)
        as mutex = (slot-value thread 'sb-thread::waiting-for)
        as owner = (when mutex
                     (sb-thread:mutex-owner mutex))
        when owner do (pushnew (cons mutex owner) owners :test #'equal)
          when owner
            do (case action
                 (:release
                  (sb-thread:release-mutex mutex))
                 (:return
                   (sb-thread:return-from-thread owner))
                 (:terminate
                  (sb-thread:terminate-thread owner)))
        finally (return owners)))

(defun kill-blocking-threads ()
  (loop for (mutex . thread) in (blocking-threads)
        collect (sb-thread:terminate-thread thread)))

(defun kill-lparallel-threads ()
  (loop for thread in (sb-thread:list-all-threads)
        as name = (sb-thread:thread-name thread)
        when (equal name "lparallel")
          do (progn
               (format t "DDEBUG util.lisp gikj: value of name: ~A~%" name)
               (sb-thread:terminate-thread thread))
        collect name))

(defun find-window-by-regexp (regexp)
  (loop for win in (list-windows (current-screen))
        as title = (window-title win)
          thereis (when (ppcre:scan regexp title)
                    win)))

(defvar *log-directory* #P"/tmp/stumpwm-subprocess/")

(defun start-porcess-with-logging
    (command args
     &key (log-directory *log-directory*))
  (ensure-directory-exists log-directory)
  (let* ((timestamp (get-universal-time))
         (log-file (merge-pathnames log-directory
                                    (make-pathname
                                     :name (format nil "~A-~A"
                                                   (pathname-name command)
                                                   timestamp)
                                     :type "log")))
         (proc
           ;; this creates an extra shell process whose pid doesn't match window pid
           ;; (run-shell-command command)
           (with-open-file
               (out-fh log-file
                       :direction :output
                       :if-exists :append
                       :if-does-not-exist :create)
             (format out-fh "running command: ~{~A~^ ~}~%" (cons command args))
             (sb-ext:run-program
              command args
              :wait nil
              :search t
              :output out-fh
              :if-output-exists :append))))
    proc))

(defun string-starts-with-p (prefix s)
  (when (and prefix s)
    (let ((a (length prefix))
          (b (length prefix)))
      (and (<= a b) (equal prefix (subseq s 0 a))))))

(defun ppid (pid)
  "Retrieves the PPID of a given PID by reading /proc/<pid>/status."
  ;; Google AI March 2026: "common lisp get ppid of a pid"
  #+linux
  (let ((file-path (format nil "/proc/~a/status" pid)))
    (when (probe-file file-path)
      (with-open-file (stream file-path)
        (loop for line = (read-line stream nil nil)
              while line
              when (string-starts-with-p "PPid:" line)
                do (return (parse-integer (string-trim " " (subseq line 5))))))))
  #-linux
  (error "This function is only supported on Linux"))

(defun desktop-group-number-for-pid (pid)
  (loop
    do (format t "considering pid: ~A~%" pid)
    while (not (= pid 1))
      thereis
      (loop
        for g in (stumpwm::sort-groups (stumpwm:current-screen))
        for group-index from 1
          thereis
          (loop for win in (stumpwm:group-windows g)
                  thereis (when (= pid (stumpwm::window-pid win))
                            (setf (hunchentoot:return-code*)
                                  hunchentoot:+HTTP-OK+)
                            (format nil "~A" group-index))))
    do (setf pid (STUMPWM::ppid pid))))
