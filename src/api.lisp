;;;; api.lisp - Public API
;;;;
;;;; High-level interface for loading, instantiating, and calling Wasm modules.

(in-package #:cl-wasm)

;;; ============================================================
;;; Module Loading
;;; ============================================================

(defun load-module (pathname)
  "Load a Wasm module from a .wasm file.
Returns a wasm-module structure."
  (let* ((bytes (read-file-bytes pathname))
         (input (make-binary-input-from-vector bytes)))
    (read-module input)))

(defun load-module-from-octets (bytes)
  "Load a Wasm module from a byte vector.
Returns a wasm-module structure."
  (let ((vec (etypecase bytes
               ((simple-array (unsigned-byte 8) (*)) bytes)
               (vector (coerce bytes '(simple-array (unsigned-byte 8) (*))))
               (list (bytes-to-vector bytes)))))
    (let ((input (make-binary-input-from-vector vec)))
      (read-module input))))

;;; ============================================================
;;; Instantiation
;;; ============================================================

;; Re-exported from instantiate.lisp
;; (defun instantiate (module &optional imports) ...)

(defun instantiate (module &optional imports)
  "Instantiate a Wasm module with optional imports.
MODULE is a wasm-module (from load-module).
IMPORTS is a wasm-import-object (from make-import-object).
Returns a wasm-module-instance."
  (instantiate-module module imports))

;;; ============================================================
;;; Export Access
;;; ============================================================

(defun get-export (instance name)
  "Get an exported value from a module instance by NAME.
Returns (kind . value) where kind is :func, :table, :memory, or :global."
  (let ((entry (assoc name (wasm-module-instance-exports instance)
                      :test #'string=)))
    (when entry
      (cdr entry))))

(defun normalize-wasm-arg (tagged)
  "Normalize a tagged wasm argument. Convert CL floats to bit patterns for f32/f64."
  (let ((type (car tagged))
        (val (cdr tagged)))
    (cond
      ((and (eq type :f32) (floatp val))
       (cons :f32 (float-to-f32-bits val)))
      ((and (eq type :f64) (floatp val))
       (cons :f64 (float-to-f64-bits val)))
      (t tagged))))

(defun unwrap-wasm-result (tv)
  "Unwrap a tagged wasm result. Convert f32/f64 bit patterns to CL floats.
NaN/Inf remain as integers (no portable CL representation)."
  (let ((type (car tv))
        (val (cdr tv)))
    (case type
      (:f32 (f32-bits-to-float val))
      (:f64 (f64-bits-to-float val))
      (otherwise val))))

(defun call-export (instance name &rest args)
  "Call an exported function by NAME with the given arguments.
Arguments can be raw CL numbers (auto-tagged based on function signature)
or tagged values (cons of type and value, e.g. (cons :f32 1.0)).
For f32/f64, CL float values are automatically converted to bit patterns.
Returns a single value for single-result functions, or a list for multi-result.
For f32/f64 results, bit patterns are converted back to CL floats
\(NaN/Inf remain as integers since CL has no portable representation)."
  (let ((export (get-export instance name)))
    (unless export
      (error 'wasm-link-error
             :message (format nil "Export ~S not found" name)))
    (unless (eq (car export) :func)
      (error 'wasm-error
             :message (format nil "Export ~S is not a function (is ~S)" name (car export))))
    (let* ((fi (cdr export))
           (ftype (wasm-func-instance-type fi))
           (param-types (wasm-functype-params ftype))
           ;; Auto-tag and normalize arguments
           (tagged-args
             (loop for arg in args
                   for pt in param-types
                   collect (normalize-wasm-arg
                            (if (consp arg) arg (cons pt arg)))))
           (results (invoke-function fi tagged-args)))
      ;; Unwrap results (convert f32/f64 bit patterns to CL floats)
      (cond
        ((null results) (values))
        ((null (cdr results))
         (unwrap-wasm-result (car results)))
        (t
         (mapcar #'unwrap-wasm-result results))))))

;;; ============================================================
;;; Global Value Access
;;; ============================================================

(defun get-global-value (instance name)
  "Get the value of an exported global variable by NAME.
Returns the raw value (untagged)."
  (let ((export (get-export instance name)))
    (unless export
      (error 'wasm-link-error
             :message (format nil "Export ~S not found" name)))
    (unless (eq (car export) :global)
      (error 'wasm-error
             :message (format nil "Export ~S is not a global (is ~S)" name (car export))))
    (tv-raw (global-get (cdr export)))))

;;; ============================================================
;;; Table / Indirect Calls
;;; ============================================================

(defun call-indirect (instance table-index type-index &rest args)
  "Call a function by TABLE-INDEX in table 0, type-checking against TYPE-INDEX.
Arguments are auto-tagged based on the expected function type.
Returns values like call-export."
  (let* ((table (module-instance-get-table instance 0))
         (raw-val (table-get table table-index))
         (fi (cond
               ((null raw-val) nil)
               ((wasm-func-instance-p raw-val) raw-val)
               ((and (consp raw-val) (keywordp (car raw-val))) (cdr raw-val))
               (t raw-val))))
    (unless fi
      (error 'wasm-trap :message "uninitialized table element"))
    (unless (wasm-func-instance-p fi)
      (error 'wasm-trap :message "indirect call type mismatch"))
    ;; Type check
    (let* ((expected-type (nth type-index (wasm-module-instance-types instance)))
           (actual-type (wasm-func-instance-type fi)))
      (when expected-type
        (unless (and (equal (wasm-functype-params expected-type)
                            (wasm-functype-params actual-type))
                     (equal (wasm-functype-results expected-type)
                            (wasm-functype-results actual-type)))
          (error 'wasm-trap :message "indirect call type mismatch"))))
    ;; Call
    (let* ((ftype (wasm-func-instance-type fi))
           (param-types (wasm-functype-params ftype))
           (tagged-args
             (loop for arg in args
                   for pt in param-types
                   collect (normalize-wasm-arg
                            (if (consp arg) arg (cons pt arg)))))
           (results (invoke-function fi tagged-args)))
      (cond
        ((null results) (values))
        ((null (cdr results)) (unwrap-wasm-result (car results)))
        (t (mapcar #'unwrap-wasm-result results))))))

;;; ============================================================
;;; Memory Helpers
;;; ============================================================

(defun get-instance-memory (instance &optional (idx 0))
  "Get the memory instance from a module instance."
  (module-instance-get-memory instance idx))

(defun wasm-memory-write-bytes (instance bytes offset)
  "Write CL byte vector BYTES to wasm memory at OFFSET.
Returns the number of bytes written."
  (let* ((mem (get-instance-memory instance))
         (data (wasm-memory-instance-data mem)))
    (when (> (+ offset (length bytes)) (length data))
      (error 'wasm-trap :message "out of bounds memory access"))
    (replace data bytes :start1 offset :end1 (+ offset (length bytes)))
    (length bytes)))

(defun wasm-memory-read-bytes (instance offset length)
  "Read LENGTH bytes from wasm memory at OFFSET. Returns a byte vector."
  (let* ((mem (get-instance-memory instance))
         (data (wasm-memory-instance-data mem))
         (result (make-array length :element-type '(unsigned-byte 8))))
    (when (> (+ offset length) (length data))
      (error 'wasm-trap :message "out of bounds memory access"))
    (replace result data :start2 offset :end2 (+ offset length))
    result))

;;; ---- Typed memory access (setf-able) ----

(defun memory-u8 (instance offset)
  "Read a single unsigned byte from wasm memory at OFFSET."
  (let* ((mem (get-instance-memory instance))
         (data (wasm-memory-instance-data mem)))
    (when (>= offset (length data))
      (error 'wasm-trap :message "out of bounds memory access"))
    (aref data offset)))

(defun (setf memory-u8) (value instance offset)
  "Write a single unsigned byte VALUE to wasm memory at OFFSET."
  (let* ((mem (get-instance-memory instance))
         (data (wasm-memory-instance-data mem)))
    (when (>= offset (length data))
      (error 'wasm-trap :message "out of bounds memory access"))
    (setf (aref data offset) (logand value #xff))
    value))

(defun memory-u32-le (instance offset)
  "Read a 32-bit unsigned integer (little-endian) from wasm memory at OFFSET."
  (let* ((mem (get-instance-memory instance))
         (data (wasm-memory-instance-data mem)))
    (when (> (+ offset 4) (length data))
      (error 'wasm-trap :message "out of bounds memory access"))
    (logior (aref data offset)
            (ash (aref data (+ offset 1)) 8)
            (ash (aref data (+ offset 2)) 16)
            (ash (aref data (+ offset 3)) 24))))

(defun (setf memory-u32-le) (value instance offset)
  "Write a 32-bit unsigned integer VALUE (little-endian) to wasm memory at OFFSET."
  (let* ((mem (get-instance-memory instance))
         (data (wasm-memory-instance-data mem)))
    (when (> (+ offset 4) (length data))
      (error 'wasm-trap :message "out of bounds memory access"))
    (setf (aref data offset) (logand value #xff))
    (setf (aref data (+ offset 1)) (logand (ash value -8) #xff))
    (setf (aref data (+ offset 2)) (logand (ash value -16) #xff))
    (setf (aref data (+ offset 3)) (logand (ash value -24) #xff))
    value))

(defun memory-i32-le (instance offset)
  "Read a 32-bit signed integer (little-endian) from wasm memory at OFFSET."
  (let ((u (memory-u32-le instance offset)))
    (if (logbitp 31 u)
        (- u (ash 1 32))
        u)))

(defun (setf memory-i32-le) (value instance offset)
  "Write a 32-bit signed integer VALUE (little-endian) to wasm memory at OFFSET."
  (setf (memory-u32-le instance offset)
        (if (minusp value)
            (logand (+ (ash 1 32) value) #xffffffff)
            (logand value #xffffffff)))
  value)

(defun memory-u16-le (instance offset)
  "Read a 16-bit unsigned integer (little-endian) from wasm memory at OFFSET."
  (let* ((mem (get-instance-memory instance))
         (data (wasm-memory-instance-data mem)))
    (when (> (+ offset 2) (length data))
      (error 'wasm-trap :message "out of bounds memory access"))
    (logior (aref data offset)
            (ash (aref data (+ offset 1)) 8))))

(defun (setf memory-u16-le) (value instance offset)
  "Write a 16-bit unsigned integer VALUE (little-endian) to wasm memory at OFFSET."
  (let* ((mem (get-instance-memory instance))
         (data (wasm-memory-instance-data mem)))
    (when (> (+ offset 2) (length data))
      (error 'wasm-trap :message "out of bounds memory access"))
    (setf (aref data offset) (logand value #xff))
    (setf (aref data (+ offset 1)) (logand (ash value -8) #xff))
    value))

(defun wasm-memory-write-string (instance string offset)
  "Write CL string STRING to wasm memory at OFFSET as UTF-8.
Returns the number of bytes written."
  (let ((bytes (map '(vector (unsigned-byte 8)) #'char-code string)))
    (wasm-memory-write-bytes instance bytes offset)))

(defun wasm-memory-read-string (instance offset length)
  "Read LENGTH bytes from wasm memory at OFFSET and convert to CL string."
  (let ((bytes (wasm-memory-read-bytes instance offset length)))
    (map 'string #'code-char bytes)))

;;; ============================================================
;;; define-wasm-module Macro
;;; ============================================================

(defun wasm-name-to-lisp-name (name)
  "Convert a Wasm export name to a Lisp symbol name.
Replaces underscores with hyphens and upcases."
  (string-upcase (substitute #\- #\_ name)))

(defmacro define-wasm-module (package-name wasm-path &key imports)
  "Define a CL package from a Wasm module's exports.
PACKAGE-NAME is a keyword or string naming the package to create.
WASM-PATH is a pathname to the .wasm file.
IMPORTS is an optional form that evaluates to a wasm-import-object.

Each exported function becomes a CL function in the package.
Each exported immutable global becomes a defconstant.
Each exported mutable global gets reader/writer functions."
  (let ((pkg-var (gensym "PKG"))
        (mod-var (gensym "MOD"))
        (inst-var (gensym "INST"))
        (pkg-name-var (gensym "PKG-NAME")))
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       (let* ((,pkg-name-var ,(if (keywordp package-name)
                                  (string package-name)
                                  `(string ,package-name)))
              (,mod-var (load-module ,wasm-path))
              (,inst-var (instantiate ,mod-var ,imports))
              (,pkg-var (or (find-package ,pkg-name-var)
                            (make-package ,pkg-name-var :use nil))))
         ;; Process exports
         (dolist (export-entry (wasm-module-instance-exports ,inst-var))
           (let* ((name (car export-entry))
                  (kind (cadr export-entry))
                  (value (cddr export-entry))
                  (lisp-name (wasm-name-to-lisp-name name))
                  (sym (intern lisp-name ,pkg-var)))
             (export sym ,pkg-var)
             (case kind
               (:func
                ;; Define a function
                (let ((fi value)
                      (inst-captured ,inst-var))
                  (setf (symbol-function sym)
                        (lambda (&rest args)
                          (apply #'call-export inst-captured name args)))))
               (:global
                (let ((gi value))
                  (if (wasm-globaltype-mutable (wasm-global-instance-type gi))
                      ;; Mutable global: reader/writer functions
                      (progn
                        (setf (symbol-function sym)
                              (lambda () (tv-raw (global-get gi))))
                        ;; Also define (setf name)
                        (let ((setter-name (intern (format nil "(SETF ~A)" lisp-name) ,pkg-var)))
                          (declare (ignore setter-name))
                          ;; Using a simple setter pattern
                          (eval `(defun (setf ,sym) (val)
                                   (global-set ,gi (cons ,(wasm-globaltype-valtype
                                                           (wasm-global-instance-type gi))
                                                         val))
                                   val))))
                      ;; Immutable global: constant-like accessor
                      (progn
                        (setf (symbol-function sym)
                              (let ((cached (tv-raw (global-get gi))))
                                (lambda () cached)))))))
               (:memory
                ;; Memory: provide an accessor function
                (let ((mem value))
                  (setf (symbol-function sym)
                        (lambda () mem))))
               (:table
                ;; Table: provide an accessor function
                (let ((tab value))
                  (setf (symbol-function sym)
                        (lambda () tab)))))))
         ;; Return package and instance
         (values ,pkg-var ,inst-var)))))
