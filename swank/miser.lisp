;;;; -*- indent-tabs-mode: nil -*-
;;;; Swank backend for Miser

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require "miser-gray")
  (require "miser-socket")
  (require "miser-thread"))

(defpackage #:swank/miser
  (:use #:cl #:swank/backend)
  (:local-nicknames (#:net #:miser-socket)
                    (#:mt #:miser-thread)
                    (#:dbg #:miser-debug)))

(in-package #:swank/miser)

(import-to-swank-mop '(class-name method-qualifiers))
(import-swank-mop-symbols "MISER-MOP" '(:class-name :method-qualifiers :slot-definition-documentation))

(defun swank-mop:slot-definition-documentation (slot)
  (documentation slot t))

(defimplementation gray-package-name () "MISER-GRAY")
(defimplementation getpid () (miser-sys:getpid))
(defimplementation command-line-args () miser-sys:*command-line*)
(defimplementation quit-lisp () (miser-sys:exit))
(defimplementation preferred-communication-style () ':spawn)
(defimplementation package-local-nicknames (package) (miser-ext:package-local-nicknames package))
(defimplementation float-nan-p (number) (miser-ext:float-nan-p number))
(defimplementation float-infinity-p (number) (miser-ext:float-infinity-p number))
(defimplementation make-weak-key-hash-table (&rest args)
  (apply #'make-hash-table :weakness ':key args))
(defimplementation make-weak-value-hash-table (&rest args)
  (apply #'make-hash-table :weakness ':value args))
(defimplementation hash-table-weakness (table) (miser-ext:hash-table-weakness table))

(defimplementation create-socket (host port &key backlog)
  (net:tcp-listen (if (string-equal host "localhost") "127.0.0.1" host)
                  port :backlog (or backlog 10)))

(defimplementation local-port (socket)
  (nth-value 1 (net:socket-local-address socket)))

(defimplementation close-socket (socket)
  (net:socket-close socket))

(defimplementation accept-connection (socket &key external-format buffering timeout)
  (net:socket-stream
   (net:tcp-accept socket :timeout timeout
                   :element-type (if external-format 'character '(unsigned-byte 8))
                   :external-format (or external-format ':utf-8)
                   :buffering (case buffering ((nil) ':none) (:line ':line) (t ':full)))))

(defimplementation string-to-utf8 (string) (miser-ext:string-to-octets string))
(defimplementation utf8-to-string (octets) (miser-ext:octets-to-string octets))

;;;; Files and directories

(defimplementation filename-to-pathname (filename)
  (values (miser-sys:parse-native-namestring filename)))

(defimplementation pathname-to-filename (pathname)
  (miser-sys:native-namestring pathname))

(defimplementation default-directory ()
  (pathname-to-filename (truename *default-pathname-defaults*)))

(defimplementation set-default-directory (directory)
  (let ((dir (truename (filename-to-pathname directory))))
    (setf (miser-sys:current-directory) dir
          *default-pathname-defaults* dir)
    (default-directory)))

(defimplementation find-external-format (coding-system)
  ;; GUESS-EXTERNAL-FORMAT needs Latin-1 to scan at arbitrary byte offsets.
  (let* ((dash (position #\- coding-system :from-end t))
         (suffix (and dash (subseq coding-system dash)))
         (name (if (member suffix '("-unix" "-dos") :test #'string-equal)
                   (subseq coding-system 0 dash)
                   coding-system))
         (codec (cond ((string-equal name "utf-8") ':utf-8)
                      ((member name '("latin-1" "iso-latin-1" "iso-8859-1")
                               :test #'string-equal)
                       ':latin-1)
                      ((member name '("ascii" "us-ascii") :test #'string-equal)
                       ':ascii))))
    (when codec
      (if (string-equal suffix "-dos") (list codec ':newline ':crlf) codec))))

;;;; Workers and selective message delivery

(defimplementation spawn (function &key name)
  (mt:make-thread function :name name))

(defimplementation current-thread () mt:*current-thread*)
(defimplementation all-threads () (mt:list-all-threads))
(defimplementation thread-name (thread) (or (mt:thread-name thread) "anonymous"))
(defimplementation thread-alive-p (thread) (mt:thread-alive-p thread))
(defimplementation thread-status (thread) (if (mt:thread-alive-p thread) "running" "finished"))
(defimplementation interrupt-thread (thread function) (mt:interrupt-thread thread function))
(defimplementation kill-thread (thread) (mt:terminate-thread thread))
(defimplementation make-lock (&key name) (mt:make-mutex :name name))
(defimplementation call-with-lock-held (lock function)
  (mt:with-recursive-lock (lock) (funcall function)))

(defvar *mailboxes* (make-hash-table :test 'eq :weakness ':key))
(defvar *registry-lock* (make-lock))
(defvar *next-id* 0)
(defvar *registered* (make-hash-table :synchronized t))

(defstruct mailbox
  id
  (lock (make-lock))
  (notification (mt:make-semaphore))
  (messages '()))

(defun mailbox (thread)
  (mt:without-interrupts
    (with-lock *registry-lock*
      (or (gethash thread *mailboxes*)
          (setf (gethash thread *mailboxes*) (make-mailbox :id (incf *next-id*)))))))

(defimplementation thread-id (thread) (mailbox-id (mailbox thread)))
(defimplementation find-thread (id) (find id (all-threads) :key #'thread-id))
(defimplementation register-thread (name thread)
  (cond (thread (setf (gethash name *registered*) thread))
        (t (remhash name *registered*))))
(defimplementation find-registered (name)
  (let ((thread (gethash name *registered*)))
    (and thread (thread-alive-p thread) thread)))

(defimplementation wake-thread (thread)
  (mt:signal-semaphore (mailbox-notification (mailbox thread))))

(defimplementation send (thread message)
  (let ((box (mailbox thread)))
    (mt:without-interrupts
      (with-lock (mailbox-lock box)
        (setf (mailbox-messages box) (nconc (mailbox-messages box) (list message))))
      (mt:signal-semaphore (mailbox-notification box)))))

(defimplementation receive-if (predicate &optional timeout)
  (check-type timeout boolean)
  (let* ((box (mailbox (current-thread)))
         (notification (mailbox-notification box)))
    (loop
      (check-slime-interrupts)
      (mt:without-interrupts
        (with-lock (mailbox-lock box)
          (let* ((messages (mailbox-messages box))
                 (match (member-if predicate messages)))
            (when match
              (setf (mailbox-messages box) (delete (car match) messages :count 1))
              (mt:try-semaphore notification)
              (return (values (car match) nil))))))
      (when timeout (return (values nil t)))
      (mt:wait-on-semaphore notification))))

;;;; Compilation and source locations

;; Every template, including local functions and macro-generated methods,
;; inherits the source name. Keep it a string for Miser's other consumers.
;; The length lets both the buffer and file names contain colons.
(defconstant +buffer-prefix+ "swank-buffer:")

(defun buffer-source (buffer filename position)
  (format nil "~A~D:~D:~A~A" +buffer-prefix+ (or position 1)
          (length buffer) buffer (or filename "")))

(defun buffer-location (source position)
  (multiple-value-bind (start colon)
      (parse-integer source :start (length +buffer-prefix+) :junk-allowed t)
    (multiple-value-bind (size colon)
        (parse-integer source :start (1+ colon) :junk-allowed t)
      (let* ((end (+ 1 colon size))
             (buffer (subseq source (1+ colon) end)))
        (make-location (if (= end (length source))
                           `(:buffer ,buffer)
                           `(:buffer-and-file ,buffer ,(subseq source end)))
                       `(:offset ,start ,(or position 0)))))))

(defun utf16-character-offset (bytes start count little-endian)
  (let ((index start)
        (chars 0))
    (flet ((unit (i)
             (if little-endian
                 (logior (aref bytes i) (ash (aref bytes (1+ i)) 8))
                 (logior (ash (aref bytes i) 8) (aref bytes (1+ i))))))
      (loop :while (<= (+ index 2) count)
            :for code := (unit index)
            :do (cond ((and (= code 13) (<= (+ index 4) count) (= (unit (+ index 2)) 10))
                       (incf index 4)
                       (incf chars))
                      ((and (<= #xD800 code #xDBFF)
                            (<= (+ index 4) count)
                            (<= #xDC00 (unit (+ index 2)) #xDFFF))
                       (incf index 4)
                       (incf chars))
                      (t (incf index 2)
                         (incf chars)))))
    chars))

(defun utf32-character-offset (bytes start count little-endian)
  (let ((index start)
        (chars 0))
    (flet ((unit (i)
             (if little-endian
                 (logior (aref bytes i)
                         (ash (aref bytes (+ i 1)) 8)
                         (ash (aref bytes (+ i 2)) 16)
                         (ash (aref bytes (+ i 3)) 24))
                 (logior (ash (aref bytes i) 24)
                         (ash (aref bytes (+ i 1)) 16)
                         (ash (aref bytes (+ i 2)) 8)
                         (aref bytes (+ i 3))))))
      (loop :while (<= (+ index 4) count)
            :for code := (unit index)
            :do (cond ((and (= code 13) (<= (+ index 8) count) (= (unit (+ index 4)) 10))
                       (incf index 8)
                       (incf chars))
                      (t (incf index 4)
                         (incf chars)))))
    chars))

(defun valid-utf8-p (bytes start count)
  "True if BYTES from START to COUNT is valid UTF-8."
  (let ((index start))
    (loop :while (< index count)
          :for byte := (aref bytes index)
          :do (cond ((< byte #x80) (incf index 1))
                    ((and (<= #xC2 byte #xDF)
                          (< (1+ index) count)
                          (<= #x80 (aref bytes (1+ index)) #xBF))
                     (incf index 2))
                    ((and (<= #xE0 byte #xEF)
                          (< (+ index 2) count)
                          (<= #x80 (aref bytes (+ index 1)) #xBF)
                          (<= #x80 (aref bytes (+ index 2)) #xBF)
                          (not (and (= byte #xE0) (< (aref bytes (+ index 1)) #xA0)))
                          (not (and (= byte #xED) (>= (aref bytes (+ index 1)) #xA0))))
                     (incf index 3))
                    ((and (<= #xF0 byte #xF4)
                          (< (+ index 3) count)
                          (<= #x80 (aref bytes (+ index 1)) #xBF)
                          (<= #x80 (aref bytes (+ index 2)) #xBF)
                          (<= #x80 (aref bytes (+ index 3)) #xBF)
                          (not (and (= byte #xF0) (< (aref bytes (+ index 1)) #x90)))
                          (not (and (= byte #xF4) (>= (aref bytes (+ index 1)) #x90))))
                     (incf index 4))
                    (t (return nil)))
          :finally (return t))))

(defun single-byte-character-offset (bytes start count)
  (let ((index start)
        (chars 0))
    (loop :while (< index count)
          :do (cond ((and (= (aref bytes index) 13)
                          (< (1+ index) count)
                          (= (aref bytes (1+ index)) 10))
                     (incf index 2)
                     (incf chars))
                    (t (incf index 1)
                       (incf chars))))
    chars))

(defun file-character-offset (pathname byte-position)
  "Return the 0-based Emacs buffer character offset for BYTE-POSITION in
PATHNAME, detecting UTF-8, UTF-16, UTF-32, or Latin-1 consistently across the
whole file and normalizing BOMs and CRLF line endings, or NIL."
  (ignore-errors
    (with-open-file (stream pathname :element-type '(unsigned-byte 8))
      (let* ((total (file-length stream))
             (bytes (make-array total :element-type '(unsigned-byte 8)))
             (nread (read-sequence bytes stream))
             (count (min byte-position nread)))
        (cond ((and (>= nread 4)
                    (= (aref bytes 0) #xFF) (= (aref bytes 1) #xFE)
                    (= (aref bytes 2) #x00) (= (aref bytes 3) #x00))
               (utf32-character-offset bytes 4 count t))
              ((and (>= nread 4)
                    (= (aref bytes 0) #x00) (= (aref bytes 1) #x00)
                    (= (aref bytes 2) #xFE) (= (aref bytes 3) #xFF))
               (utf32-character-offset bytes 4 count nil))
              ((and (>= nread 2) (= (aref bytes 0) #xFF) (= (aref bytes 1) #xFE))
               (utf16-character-offset bytes 2 count t))
              ((and (>= nread 2) (= (aref bytes 0) #xFE) (= (aref bytes 1) #xFF))
               (utf16-character-offset bytes 2 count nil))
              ((and (>= nread 4) (zerop (mod nread 4))
                    (= (aref bytes 0) 0) (= (aref bytes 1) 0) (= (aref bytes 2) 0))
               (utf32-character-offset bytes 0 count nil))
              ((and (>= nread 4) (zerop (mod nread 4))
                    (/= (aref bytes 0) 0)
                    (= (aref bytes 1) 0) (= (aref bytes 2) 0) (= (aref bytes 3) 0))
               (utf32-character-offset bytes 0 count t))
              ((and (>= nread 2) (zerop (mod nread 2))
                    (= (aref bytes 0) 0) (/= (aref bytes 1) 0))
               (utf16-character-offset bytes 0 count nil))
              ((and (>= nread 2) (zerop (mod nread 2))
                    (/= (aref bytes 0) 0) (= (aref bytes 1) 0))
               (utf16-character-offset bytes 0 count t))
              (t
               (let ((start (if (and (>= nread 3)
                                     (= (aref bytes 0) #xEF)
                                     (= (aref bytes 1) #xBB)
                                     (= (aref bytes 2) #xBF))
                                3 0)))
                 (cond ((valid-utf8-p bytes start nread)
                        (let ((index start)
                              (chars 0))
                          (loop :while (< index count)
                                :for byte := (aref bytes index)
                                :do (cond ((and (= byte 13) (< (1+ index) count)
                                                (= (aref bytes (1+ index)) 10))
                                           (incf index 2)
                                           (incf chars))
                                          ((< byte #x80) (incf index 1) (incf chars))
                                          ((< byte #xE0) (incf index 2) (incf chars))
                                          ((< byte #xF0) (incf index 3) (incf chars))
                                          (t (incf index 4) (incf chars))))
                          chars))
                       (t (single-byte-character-offset bytes start count))))))))))

(defun resolve-location-file (file)
  (let* ((resolved (miser-ext:resolve-source-pathname file))
         (merged (merge-pathnames resolved))
         (physical (translate-logical-pathname merged))
         (final (cond ((eq (first (pathname-directory physical)) ':absolute) physical)
                      (t (merge-pathnames physical (miser-sys:current-directory))))))
    (values final (pathname-to-filename final))))

(defun location-for (file position)
  (converting-errors-to-error-location
    (cond ((null file) (make-error-location "No source location is available."))
          ((eql 0 (search +buffer-prefix+ file)) (buffer-location file position))
          (t
           (multiple-value-bind (pathname native) (resolve-location-file file)
             (let ((offset (and position (file-character-offset pathname position))))
               (make-location `(:file ,native)
                              (cond (offset `(:offset 1 ,offset))
                                    (position `(:position ,(1+ position)))
                                    (t '(:position 1))))))))))

(defimplementation call-with-compilation-hooks (function)
  (flet ((note (condition)
           (signal 'compiler-condition
                   :original-condition condition
                   :severity (typecase condition
                               (style-warning ':style-warning)
                               (warning ':warning)
                               (reader-error ':read-error)
                               (t ':error))
                   :message (princ-to-string condition)
                   :location (multiple-value-call #'location-for
                               (miser-ext:compiler-source-location)))))
    (handler-bind ((warning #'note) (error #'note))
      (funcall function))))

(defimplementation swank-compile-file (input-file output-file load-p external-format &key policy)
  (miser-ext:with-compilation-policy (policy)
    (with-compilation-hooks ()
      (multiple-value-bind (file warnings failure)
          (compile-file input-file :output-file output-file :external-format external-format)
        (when (and load-p file (not failure)) (load file))
        (values file warnings failure)))))

(defimplementation swank-compile-string (string &key buffer position filename line column policy)
  (declare (ignore line column))
  (miser-ext:with-compilation-policy (policy)
    (with-compilation-hooks ()
      (multiple-value-bind (loaded-p warnings-p failure-p)
          (miser-ext:compile-and-load-string
           string :source-name (when buffer (buffer-source buffer filename position))
                  :pathname (when filename (filename-to-pathname filename)))
        (declare (ignore warnings-p))
        (and loaded-p (not failure-p))))))

;;;; Introspection and cross-references

(defimplementation macroexpand-all (form &optional env)
  (miser-ext:macroexpand-all form env))

(defun collect-compiled-forms (form)
  ;; Macrostep locates subforms by identity. Compiling the result of
  ;; MACROEXPAND-ALL would report compiler macros on freshly consed calls.
  (let ((hook *macroexpand-hook*)
        (macros '())
        (compiler-macros '()))
    (flet ((collect (expander input environment)
             (let ((result (funcall hook expander input environment)))
               (when (and (consp input) (symbolp (car input)) (not (eq input result)))
                 (if (eq expander (macro-function (car input) environment))
                     (push input macros)
                     (push input compiler-macros)))
               result)))
      (let ((*macroexpand-hook* #'collect))
        (handler-bind ((warning #'muffle-warning))
          (compile nil `(lambda () ,form)))))
    (values macros compiler-macros)))

(defimplementation collect-macro-forms (form &optional env)
  ;; COMPILE cannot inherit a lexical environment or resolve a RETURN-FROM
  ;; whose enclosing BLOCK is outside the selected form.
  (flet ((walk ()
           (with-collected-macro-forms (macros) (macroexpand-all form env)
             (values macros nil))))
    (cond (env (walk))
          (t (handler-case (collect-compiled-forms form)
               (simple-error (condition)
                 (when *debug-swank-backend* (error condition))
                 (walk)))))))

(defimplementation type-specifier-p (symbol)
  (miser-ext:type-name-p symbol))

(defimplementation arglist (name)
  (multiple-value-bind (args known) (miser-ext:function-lambda-list name)
    (if known args ':not-available)))

(defimplementation function-name (function)
  (typecase function
    (generic-function (miser-mop:generic-function-name function))
    (t (nth-value 2 (function-lambda-expression function)))))

(defun function-xref (name)
  (list name (multiple-value-call #'location-for (miser-ext:definition-source name))))

(defimplementation who-calls (name)
  (mapcar #'function-xref (miser-ext:who-calls name)))

(defimplementation calls-who (name)
  (mapcar #'function-xref (miser-ext:function-callees name)))

(defimplementation list-callers (name) (who-calls name))
(defimplementation list-callees (name) (calls-who name))

(defparameter *definition-kinds*
  '((:function . defun)
    (:macro . defmacro)
    (:generic-function . defgeneric)
    (:compiler-macro . define-compiler-macro)
    (:variable . defvar)
    (:constant . defconstant)
    (:symbol-macro . define-symbol-macro)
    (:class . defclass)
    (:structure . defstruct)
    (:condition . define-condition)
    (:type . deftype)
    (:setf-expander . define-setf-expander)
    (:method-combination . define-method-combination)))

(defun specializer-name (specializer)
  (typecase specializer
    (miser-mop:eql-specializer `(eql ,(miser-mop:eql-specializer-object specializer)))
    (class (class-name specializer))
    (t specializer)))

(defun method-dspec (name method)
  `(defmethod ,name
     ,@(method-qualifiers method)
     ,(mapcar #'specializer-name (miser-mop:method-specializers method))))

(defun accessor-generic-source (gf)
  "If GF has no explicit DEFGENERIC source and all its methods are accessor
methods sharing one source location, return that file and position."
  (let ((methods (miser-mop:generic-function-methods gf))
        (found-file nil)
        (found-position nil))
    (when (and methods
               (every (lambda (m) (typep m 'miser-mop:standard-accessor-method)) methods))
      (dolist (method methods (values found-file found-position))
        (multiple-value-bind (file position) (miser-ext:definition-source method)
          (cond ((null file) (return (values nil nil)))
                ((null found-file) (setq found-file file found-position position))
                ((and (equal file found-file) (eql position found-position)))
                (t (return (values nil nil)))))))))

(defimplementation find-source-location (object)
  (converting-errors-to-error-location
    (let ((target (typecase object
                    ((or function method class package) object)
                    ((or standard-object structure-object condition) (class-of object))
                    (t nil))))
      (cond (target
             (multiple-value-bind (file position) (miser-ext:definition-source target)
               (when (and (null file) (typep target 'generic-function))
                 (multiple-value-setq (file position) (accessor-generic-source target)))
               (location-for file position)))
            (t (make-error-location "No source location for an object of type ~S."
                                    (type-of object)))))))

(defimplementation find-definitions (name)
  (let ((definitions '()))
    (dolist (entry *definition-kinds*)
      (destructuring-bind (kind . label) entry
        (multiple-value-bind (file position) (miser-ext:definition-source name kind)
          (when file
            (push (list (list label name) (location-for file position))
                  definitions)))))
    (let ((package (and (symbolp name) (find-package name))))
      (when package
        (multiple-value-bind (file position) (miser-ext:definition-source package)
          (when file
            (push (list (list 'defpackage (package-name package))
                        (location-for file position))
                  definitions)))))
    (when (and (valid-function-name-p name) (fboundp name)
               (not (and (symbolp name) (or (special-operator-p name) (macro-function name))))
               (typep (fdefinition name) 'generic-function))
      (dolist (method (miser-mop:generic-function-methods (fdefinition name)))
        (multiple-value-bind (file position) (miser-ext:definition-source method)
          (when file
            (push (list (method-dspec name method) (location-for file position))
                  definitions)))))
    (cond (definitions (nreverse definitions))
          ((and (valid-function-name-p name) (fboundp name)
                (not (and (symbolp name) (special-operator-p name))))
           (let ((label (cond ((and (symbolp name) (macro-function name)) 'defmacro)
                              ((typep (fdefinition name) 'generic-function) 'defgeneric)
                              (t 'defun))))
             (list (list (list label name)
                         (make-error-location "No source location is available.")))))
          (t '()))))

(defimplementation describe-symbol-for-emacs (symbol)
  (let ((properties '()))
    (when (boundp symbol)
      (setf (getf properties ':variable) (documentation symbol 'variable)))
    (when (fboundp symbol)
      (setf (getf properties (cond ((special-operator-p symbol) ':special-operator)
                                  ((macro-function symbol) ':macro)
                                  (t ':function)))
            (documentation symbol 'function)))
    (when (compiler-macro-function symbol)
      (setf (getf properties ':compiler-macro) (documentation symbol 'compiler-macro)))
    (when (fboundp `(setf ,symbol))
      (setf (getf properties ':setf) (documentation `(setf ,symbol) 'function)))
    (when (type-specifier-p symbol)
      (setf (getf properties ':type) (documentation symbol 'type)))
    (when (find-class symbol nil)
      (setf (getf properties ':class) (documentation symbol 'type)))
    properties))

(defimplementation describe-definition (name type)
  (describe (case type
              (:function (fdefinition name))
              (:compiler-macro (compiler-macro-function name))
              (:setf (fdefinition `(setf ,name)))
              (:class (find-class name))
              (otherwise name))))

;;;; SLDB

(defun break-hook (hook)
  ;; INVOKE-DEBUGGER tries this hook first. Let the standard hook run
  ;; when present; BREAK specifically binds the standard hook to NIL.
  (when hook
    (lambda (condition previous)
      (unless *debugger-hook* (funcall hook condition previous)))))

(defimplementation install-debugger-globally (hook)
  (setq *debugger-hook* hook
        miser-ext:*invoke-debugger-hook* (break-hook hook)))

(defimplementation call-with-debugger-hook (hook function)
  (let ((*debugger-hook* hook)
        (miser-ext:*invoke-debugger-hook* (break-hook hook)))
    (funcall function)))

(defimplementation call-with-debugging-environment (function)
  (dbg:call-with-debugging-environment function))

(defun frame (index)
  (or (first (dbg:compute-backtrace index (1+ index)))
      (error "There is no frame ~D." index)))

(defimplementation compute-backtrace (start end) (dbg:compute-backtrace start end))
(defimplementation print-frame (frame stream) (dbg:print-frame frame stream))
(defimplementation frame-function (index) (dbg:frame-function (frame index)))
(defimplementation frame-restartable-p (frame) (dbg:frame-restartable-p frame))
(defimplementation frame-call (index)
  (with-output-to-string (out) (print-frame (frame index) out)))
(defimplementation frame-package (index)
  (let ((name (dbg:frame-name (frame index))))
    (when (and name (symbolp name)) (symbol-package name))))
(defimplementation frame-source-location (index)
  (converting-errors-to-error-location
    (multiple-value-bind (file position) (dbg:frame-source-location (frame index))
      (location-for file position))))
(defimplementation frame-locals (index) (dbg:frame-locals (frame index)))
(defimplementation frame-var-value (index id) (dbg:frame-local-value (frame index) id))
(defimplementation frame-catch-tags (index) (dbg:frame-catch-tags (frame index)))
(defimplementation eval-in-frame (form index) (dbg:eval-in-frame form (frame index)))
(defimplementation return-from-frame (index form)
  (let ((frame (frame index)))
    (if (dbg:frame-restartable-p frame)
        (dbg:return-from-frame frame form)
        (format nil "Cannot return from frame ~D." index))))
(defimplementation restart-frame (index) (dbg:restart-frame (frame index)))
(defimplementation sldb-break-on-return (index)
  (dbg:break-on-return (frame index))
  (format nil "Will break when frame ~D returns." index))
(defimplementation sldb-break-at-start (name)
  (dbg:set-breakpoint name)
  (format nil "Breakpoint set at ~S." name))
(defimplementation activate-stepping (index) (dbg:step-into (frame index)))
(defimplementation sldb-stepper-condition-p (condition) (typep condition 'dbg:debug-stop))
(defimplementation condition-extras (condition)
  (when (sldb-stepper-condition-p condition)
    '((:show-frame-source 0))))
(defimplementation sldb-step-into () (invoke-restart 'dbg:step-into))
(defimplementation sldb-step-next () (invoke-restart 'dbg:step-next))
(defimplementation sldb-step-out () (invoke-restart 'dbg:step-out))
