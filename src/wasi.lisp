;;;; wasi.lisp - WASI (WebAssembly System Interface) Implementation
;;;;
;;;; Implements wasi_snapshot_preview1 functions.
;;;; Allows C/Rust-compiled .wasm files to run by providing
;;;; the system interface they expect.

(in-package #:cl-wasm)

;;; ============================================================
;;; WASI Error Codes
;;; ============================================================

(defconstant +wasi-esuccess+     0)
(defconstant +wasi-ebadf+        8)
(defconstant +wasi-einval+       28)
(defconstant +wasi-enosys+       52)
(defconstant +wasi-enoent+       44)
(defconstant +wasi-eperm+        63)

;;; ============================================================
;;; WASI Context
;;; ============================================================

(defstruct (wasi-context (:constructor %make-wasi-context))
  "Runtime context for WASI functions."
  (memory nil)           ; wasm-memory-instance, set after instantiation
  (args nil :type list)  ; list of strings (command-line arguments)
  (env nil :type list)   ; alist of (name . value) environment variables
  (exit-code nil)        ; set by proc_exit
  (stdout *standard-output*)
  (stderr *error-output*)
  (stdin *standard-input*))

(defun make-wasi-context (&key (args nil) (env nil)
                               (stdout *standard-output*)
                               (stderr *error-output*)
                               (stdin *standard-input*))
  "Create a WASI context."
  (%make-wasi-context :args args :env env
                      :stdout stdout :stderr stderr :stdin stdin))

;;; ============================================================
;;; Memory Access Helpers
;;; ============================================================

(defun wasi-mem-read-u32 (mem offset)
  "Read a little-endian u32 from memory at OFFSET."
  (let ((data (wasm-memory-instance-data mem)))
    (logior (aref data offset)
            (ash (aref data (+ offset 1)) 8)
            (ash (aref data (+ offset 2)) 16)
            (ash (aref data (+ offset 3)) 24))))

(defun wasi-mem-write-u32 (mem offset value)
  "Write a little-endian u32 to memory at OFFSET."
  (let ((data (wasm-memory-instance-data mem)))
    (setf (aref data offset) (logand value #xFF))
    (setf (aref data (+ offset 1)) (logand (ash value -8) #xFF))
    (setf (aref data (+ offset 2)) (logand (ash value -16) #xFF))
    (setf (aref data (+ offset 3)) (logand (ash value -24) #xFF))))

(defun wasi-mem-read-bytes (mem offset length)
  "Read LENGTH bytes from memory starting at OFFSET."
  (let ((data (wasm-memory-instance-data mem))
        (result (make-array length :element-type '(unsigned-byte 8))))
    (replace result data :start2 offset :end2 (+ offset length))
    result))

(defun wasi-mem-write-bytes (mem offset bytes)
  "Write BYTES to memory starting at OFFSET."
  (let ((data (wasm-memory-instance-data mem)))
    (replace data bytes :start1 offset :end1 (+ offset (length bytes)))))

(defun wasi-mem-read-string (mem offset length)
  "Read a UTF-8 string from memory."
  (let ((bytes (wasi-mem-read-bytes mem offset length)))
    (map 'string #'code-char bytes)))

;;; ============================================================
;;; WASI Condition for proc_exit
;;; ============================================================

(define-condition wasi-exit ()
  ((code :initarg :code :reader wasi-exit-code))
  (:report (lambda (c s)
             (format s "WASI proc_exit with code ~D" (wasi-exit-code c)))))

;;; ============================================================
;;; WASI Function Implementations
;;; ============================================================

(defun wasi-proc-exit (ctx args)
  "proc_exit(code: i32) → !"
  (declare (ignore ctx))
  (let ((code (tv-raw (car args))))
    (signal 'wasi-exit :code code)
    ;; If not handled, trap
    (trap (format nil "proc_exit(~D)" code))))

(defun wasi-fd-write (ctx args)
  "fd_write(fd, iovs, iovs_len, nwritten_ptr) → errno"
  (let* ((mem (wasi-context-memory ctx))
         (fd (tv-raw (car args)))
         (iovs-ptr (tv-raw (cadr args)))
         (iovs-len (tv-raw (caddr args)))
         (nwritten-ptr (tv-raw (cadddr args)))
         (total-written 0)
         (stream (cond
                   ((= fd 1) (wasi-context-stdout ctx))
                   ((= fd 2) (wasi-context-stderr ctx))
                   (t (return-from wasi-fd-write
                        (list (cons :i32 +wasi-ebadf+)))))))
    ;; Read iovec array and write each buffer
    (loop for i from 0 below iovs-len
          for iov-ptr = (+ iovs-ptr (* i 8))
          for buf-ptr = (wasi-mem-read-u32 mem iov-ptr)
          for buf-len = (wasi-mem-read-u32 mem (+ iov-ptr 4))
          do (when (> buf-len 0)
               (let ((bytes (wasi-mem-read-bytes mem buf-ptr buf-len)))
                 (write-sequence (map 'string #'code-char bytes) stream)
                 (incf total-written buf-len))))
    (force-output stream)
    ;; Write total bytes written
    (wasi-mem-write-u32 mem nwritten-ptr total-written)
    (list (cons :i32 +wasi-esuccess+))))

(defun wasi-fd-read (ctx args)
  "fd_read(fd, iovs, iovs_len, nread_ptr) → errno"
  (let* ((mem (wasi-context-memory ctx))
         (fd (tv-raw (car args)))
         (iovs-ptr (tv-raw (cadr args)))
         (iovs-len (tv-raw (caddr args)))
         (nread-ptr (tv-raw (cadddr args)))
         (total-read 0)
         (stream (if (= fd 0)
                     (wasi-context-stdin ctx)
                     (return-from wasi-fd-read
                       (list (cons :i32 +wasi-ebadf+))))))
    ;; Read into iovec buffers
    (loop for i from 0 below iovs-len
          for iov-ptr = (+ iovs-ptr (* i 8))
          for buf-ptr = (wasi-mem-read-u32 mem iov-ptr)
          for buf-len = (wasi-mem-read-u32 mem (+ iov-ptr 4))
          while (listen stream)
          do (loop for j from 0 below buf-len
                   while (listen stream)
                   do (let ((ch (read-char stream nil nil)))
                        (when ch
                          (setf (aref (wasm-memory-instance-data mem) (+ buf-ptr j))
                                (char-code ch))
                          (incf total-read)))))
    ;; Write total bytes read
    (wasi-mem-write-u32 mem nread-ptr total-read)
    (list (cons :i32 +wasi-esuccess+))))

(defun wasi-fd-close (ctx args)
  "fd_close(fd) → errno"
  (declare (ignore ctx))
  (let ((fd (tv-raw (car args))))
    (declare (ignore fd))
    (list (cons :i32 +wasi-esuccess+))))

(defun wasi-fd-seek (ctx args)
  "fd_seek(fd, offset_lo, offset_hi, whence, newoffset_ptr) → errno"
  (declare (ignore ctx))
  (let ((fd (tv-raw (car args))))
    (declare (ignore fd))
    ;; Stub: not supported
    (list (cons :i32 +wasi-enosys+))))

(defun wasi-environ-sizes-get (ctx args)
  "environ_sizes_get(count_ptr, buf_size_ptr) → errno"
  (let* ((mem (wasi-context-memory ctx))
         (count-ptr (tv-raw (car args)))
         (buf-size-ptr (tv-raw (cadr args)))
         (env (wasi-context-env ctx))
         (count (length env))
         (buf-size (loop for (k . v) in env
                         sum (+ (length k) 1 (length v) 1))))
    (wasi-mem-write-u32 mem count-ptr count)
    (wasi-mem-write-u32 mem buf-size-ptr buf-size)
    (list (cons :i32 +wasi-esuccess+))))

(defun wasi-environ-get (ctx args)
  "environ_get(environ_ptr, environ_buf_ptr) → errno"
  (let* ((mem (wasi-context-memory ctx))
         (environ-ptr (tv-raw (car args)))
         (environ-buf-ptr (tv-raw (cadr args)))
         (env (wasi-context-env ctx))
         (buf-offset environ-buf-ptr))
    (loop for (k . v) in env
          for i from 0
          for entry = (format nil "~A=~A" k v)
          for entry-bytes = (map '(vector (unsigned-byte 8)) #'char-code entry)
          do ;; Write pointer to this entry
             (wasi-mem-write-u32 mem (+ environ-ptr (* i 4)) buf-offset)
             ;; Write the entry string + null terminator
             (wasi-mem-write-bytes mem buf-offset entry-bytes)
             (setf (aref (wasm-memory-instance-data mem)
                         (+ buf-offset (length entry-bytes))) 0)
             (incf buf-offset (+ (length entry-bytes) 1)))
    (list (cons :i32 +wasi-esuccess+))))

(defun wasi-args-sizes-get (ctx args)
  "args_sizes_get(argc_ptr, argv_buf_size_ptr) → errno"
  (let* ((mem (wasi-context-memory ctx))
         (argc-ptr (tv-raw (car args)))
         (argv-buf-size-ptr (tv-raw (cadr args)))
         (wasi-args (wasi-context-args ctx))
         (argc (length wasi-args))
         (buf-size (loop for a in wasi-args sum (+ (length a) 1))))
    (wasi-mem-write-u32 mem argc-ptr argc)
    (wasi-mem-write-u32 mem argv-buf-size-ptr buf-size)
    (list (cons :i32 +wasi-esuccess+))))

(defun wasi-args-get (ctx args)
  "args_get(argv_ptr, argv_buf_ptr) → errno"
  (let* ((mem (wasi-context-memory ctx))
         (argv-ptr (tv-raw (car args)))
         (argv-buf-ptr (tv-raw (cadr args)))
         (wasi-args (wasi-context-args ctx))
         (buf-offset argv-buf-ptr))
    (loop for arg in wasi-args
          for i from 0
          for arg-bytes = (map '(vector (unsigned-byte 8)) #'char-code arg)
          do (wasi-mem-write-u32 mem (+ argv-ptr (* i 4)) buf-offset)
             (wasi-mem-write-bytes mem buf-offset arg-bytes)
             (setf (aref (wasm-memory-instance-data mem)
                         (+ buf-offset (length arg-bytes))) 0)
             (incf buf-offset (+ (length arg-bytes) 1)))
    (list (cons :i32 +wasi-esuccess+))))

(defun wasi-fd-prestat-get (ctx args)
  "fd_prestat_get(fd, buf_ptr) → errno"
  (declare (ignore ctx))
  (let ((fd (tv-raw (car args))))
    (declare (ignore fd))
    ;; No preopened directories
    (list (cons :i32 +wasi-ebadf+))))

(defun wasi-fd-prestat-dir-name (ctx args)
  "fd_prestat_dir_name(fd, path_ptr, path_len) → errno"
  (declare (ignore ctx))
  (let ((fd (tv-raw (car args))))
    (declare (ignore fd))
    (list (cons :i32 +wasi-ebadf+))))

(defun wasi-clock-time-get (ctx args)
  "clock_time_get(id, precision, time_ptr) → errno
Clock IDs: 0=REALTIME (wall clock, Unix epoch), 1=MONOTONIC."
  (let* ((mem (wasi-context-memory ctx))
         (clock-id (tv-raw (car args)))
         (time-ptr (tv-raw (caddr args)))
         ;; Return current time in nanoseconds
         (ns (if (zerop clock-id)
                 ;; REALTIME: Unix epoch time
                 ;; get-universal-time returns seconds since 1900-01-01
                 ;; Unix epoch is 1970-01-01 = 2208988800 seconds later
                 (* (- (get-universal-time) 2208988800) 1000000000)
                 ;; MONOTONIC: time since process start
                 (truncate (* (get-internal-real-time)
                              (/ 1000000000 internal-time-units-per-second))))))
    (wasi-mem-write-u32 mem time-ptr (logand ns #xFFFFFFFF))
    (wasi-mem-write-u32 mem (+ time-ptr 4) (logand (ash ns -32) #xFFFFFFFF))
    (list (cons :i32 +wasi-esuccess+))))

(defvar *wasi-random-source* :auto
  "Source for WASI random_get bytes.
  :auto       — use /dev/urandom if available, fall back to CL:RANDOM (insecure)
  :urandom    — always use /dev/urandom (error if unavailable)
  :cl-random  — use (random 256), NOT cryptographically secure
  function    — call (funcall fn n) → (vector (unsigned-byte 8)) of length n")

(defun secure-random-bytes (n)
  "Generate N random bytes according to *wasi-random-source*."
  (let ((src *wasi-random-source*))
    (cond
      ((functionp src)
       (funcall src n))
      ((eq src :cl-random)
       (let ((buf (make-array n :element-type '(unsigned-byte 8))))
         (dotimes (i n buf)
           (setf (aref buf i) (random 256)))))
      ((or (eq src :urandom) (eq src :auto))
       (let ((buf (make-array n :element-type '(unsigned-byte 8))))
         (handler-case
             (with-open-file (f "/dev/urandom"
                              :element-type '(unsigned-byte 8)
                              :direction :input)
               (let ((read (read-sequence buf f)))
                 (unless (= read n)
                   (error "Short read from /dev/urandom: ~D of ~D bytes" read n)))
               buf)
           (file-error (e)
             (if (eq src :urandom)
                 (error "Cannot open /dev/urandom: ~A" e)
                 ;; :auto — fall back to cl:random with warning
                 (progn
                   (warn "cl-wasm: /dev/urandom unavailable, using insecure CL:RANDOM. ~
                          Set cl-wasm:*wasi-random-source* to a secure source.")
                   (dotimes (i n buf)
                     (setf (aref buf i) (random 256)))))))))
      (t (error "Invalid *wasi-random-source*: ~S" src)))))

(defun wasi-random-get (ctx args)
  "random_get(buf_ptr, buf_len) → errno"
  (let* ((mem (wasi-context-memory ctx))
         (buf-ptr (tv-raw (car args)))
         (buf-len (tv-raw (cadr args)))
         (data (wasm-memory-instance-data mem))
         (bytes (secure-random-bytes buf-len)))
    (replace data bytes :start1 buf-ptr :end1 (+ buf-ptr buf-len))
    (list (cons :i32 +wasi-esuccess+))))

;;; ============================================================
;;; WASI Import Object Builder
;;; ============================================================

(defun make-wasi-import-object (&key (args nil) (env nil)
                                      (stdout *standard-output*)
                                      (stderr *error-output*)
                                      (stdin *standard-input*))
  "Create a WASI import object for wasi_snapshot_preview1.
Returns (values import-object wasi-context).
After instantiation, call (setf (wasi-context-memory ctx) memory)
with the module's memory instance."
  (let* ((ctx (make-wasi-context :args args :env env
                                 :stdout stdout :stderr stderr :stdin stdin))
         (imports (make-import-object))
         (mod-name "wasi_snapshot_preview1"))
    (flet ((add-wasi-func (name param-types result-types fn)
             (import-object-add-func
              imports mod-name name
              (make-functype param-types result-types)
              (lambda (args) (funcall fn ctx args)))))

      ;; Tier 1: Almost all .wasm files require these
      (add-wasi-func "proc_exit"
                     '(:i32) nil
                     #'wasi-proc-exit)
      (add-wasi-func "fd_write"
                     '(:i32 :i32 :i32 :i32) '(:i32)
                     #'wasi-fd-write)
      (add-wasi-func "fd_read"
                     '(:i32 :i32 :i32 :i32) '(:i32)
                     #'wasi-fd-read)
      (add-wasi-func "fd_close"
                     '(:i32) '(:i32)
                     #'wasi-fd-close)
      (add-wasi-func "fd_seek"
                     '(:i32 :i64 :i32 :i32) '(:i32)
                     #'wasi-fd-seek)
      (add-wasi-func "environ_sizes_get"
                     '(:i32 :i32) '(:i32)
                     #'wasi-environ-sizes-get)
      (add-wasi-func "environ_get"
                     '(:i32 :i32) '(:i32)
                     #'wasi-environ-get)
      (add-wasi-func "args_sizes_get"
                     '(:i32 :i32) '(:i32)
                     #'wasi-args-sizes-get)
      (add-wasi-func "args_get"
                     '(:i32 :i32) '(:i32)
                     #'wasi-args-get)

      ;; Tier 2: Prestat
      (add-wasi-func "fd_prestat_get"
                     '(:i32 :i32) '(:i32)
                     #'wasi-fd-prestat-get)
      (add-wasi-func "fd_prestat_dir_name"
                     '(:i32 :i32 :i32) '(:i32)
                     #'wasi-fd-prestat-dir-name)

      ;; Additional common functions
      (add-wasi-func "clock_time_get"
                     '(:i32 :i64 :i32) '(:i32)
                     #'wasi-clock-time-get)
      (add-wasi-func "random_get"
                     '(:i32 :i32) '(:i32)
                     #'wasi-random-get))

    (values imports ctx)))

;;; ============================================================
;;; Convenience: Instantiate with WASI
;;; ============================================================

(defun instantiate-with-wasi (module &key (args nil) (env nil)
                                          (stdout *standard-output*)
                                          (stderr *error-output*)
                                          (stdin *standard-input*)
                                          (additional-imports nil))
  "Instantiate a Wasm module with WASI support.
Returns (values module-instance wasi-context).
ADDITIONAL-IMPORTS is an optional wasm-import-object to merge."
  (multiple-value-bind (wasi-imports ctx)
      (make-wasi-import-object :args args :env env
                               :stdout stdout :stderr stderr :stdin stdin)
    ;; Merge additional imports if provided
    (when additional-imports
      (maphash (lambda (key entry)
                 (setf (gethash key (wasm-import-object-entries wasi-imports))
                       entry))
               (wasm-import-object-entries additional-imports)))
    ;; Instantiate
    (let ((instance (instantiate-module module wasi-imports)))
      ;; Set the memory reference for WASI context
      (when (> (length (wasm-module-instance-memories instance)) 0)
        (setf (wasi-context-memory ctx)
              (module-instance-get-memory instance 0)))
      (values instance ctx))))
