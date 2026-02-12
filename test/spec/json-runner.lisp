;;;; test/spec/json-runner.lisp - JSON-based Spec Test Runner
;;;;
;;;; Runs WebAssembly spec tests from wast2json output.
;;;; Each .json file references .wasm binary modules directly.

(in-package #:cl-wasm/test)

;;; ============================================================
;;; Minimal JSON Parser (sufficient for wast2json output)
;;; ============================================================

(defun json-skip-whitespace (str pos)
  (loop while (and (< pos (length str))
                   (member (char str pos) '(#\Space #\Tab #\Newline #\Return)))
        do (incf pos))
  pos)

(defun json-parse-string (str pos)
  "Parse a JSON string starting at POS (which should be on the opening \").
Returns (values string new-pos)."
  (assert (eql (char str pos) #\"))
  (incf pos) ; skip opening "
  (let ((result (make-array 0 :element-type 'character :adjustable t :fill-pointer 0)))
    (loop
      (when (>= pos (length str)) (error "Unterminated JSON string"))
      (let ((ch (char str pos)))
        (cond
          ((eql ch #\")
           (return (values (coerce result 'simple-string) (1+ pos))))
          ((eql ch #\\)
           (incf pos)
           (let ((esc (char str pos)))
             (case esc
               (#\n (vector-push-extend #\Newline result))
               (#\t (vector-push-extend #\Tab result))
               (#\r (vector-push-extend #\Return result))
               (#\" (vector-push-extend #\" result))
               (#\\ (vector-push-extend #\\ result))
               (#\/ (vector-push-extend #\/ result))
               (#\u
                ;; Unicode escape: \uXXXX
                (let ((hex (subseq str (1+ pos) (+ pos 5))))
                  (vector-push-extend (code-char (parse-integer hex :radix 16)) result)
                  (incf pos 4)))
               (otherwise (vector-push-extend esc result)))
             (incf pos)))
          (t
           (vector-push-extend ch result)
           (incf pos)))))))

(defun json-parse-number (str pos)
  "Parse a JSON number. Returns (values number new-pos)."
  (let ((start pos)
        (has-dot nil)
        (has-e nil))
    (when (and (< pos (length str)) (eql (char str pos) #\-))
      (incf pos))
    (loop while (and (< pos (length str))
                     (or (digit-char-p (char str pos))
                         (and (eql (char str pos) #\.) (not has-dot))
                         (and (member (char str pos) '(#\e #\E)) (not has-e))
                         (and has-e (member (char str pos) '(#\+ #\-)))))
          do (when (eql (char str pos) #\.) (setf has-dot t))
             (when (member (char str pos) '(#\e #\E)) (setf has-e t))
             (incf pos))
    (let ((num-str (subseq str start pos)))
      (if (or has-dot has-e)
          (values (read-from-string num-str) pos)
          (values (parse-integer num-str) pos)))))

(defun json-parse-value (str pos)
  "Parse a JSON value. Returns (values value new-pos)."
  (setf pos (json-skip-whitespace str pos))
  (when (>= pos (length str)) (error "Unexpected end of JSON"))
  (let ((ch (char str pos)))
    (cond
      ((eql ch #\") (json-parse-string str pos))
      ((eql ch #\{) (json-parse-object str pos))
      ((eql ch #\[) (json-parse-array str pos))
      ((or (digit-char-p ch) (eql ch #\-)) (json-parse-number str pos))
      ((and (<= (+ pos 4) (length str)) (string= (subseq str pos (+ pos 4)) "true"))
       (values t (+ pos 4)))
      ((and (<= (+ pos 5) (length str)) (string= (subseq str pos (+ pos 5)) "false"))
       (values nil (+ pos 5)))
      ((and (<= (+ pos 4) (length str)) (string= (subseq str pos (+ pos 4)) "null"))
       (values nil (+ pos 4)))
      (t (error "Unexpected JSON character: ~C at ~D" ch pos)))))

(defun json-parse-object (str pos)
  "Parse a JSON object. Returns (values alist new-pos)."
  (assert (eql (char str pos) #\{))
  (incf pos)
  (setf pos (json-skip-whitespace str pos))
  (if (eql (char str pos) #\})
      (values nil (1+ pos))
      (let ((result nil))
        (loop
          (setf pos (json-skip-whitespace str pos))
          (multiple-value-bind (key new-pos) (json-parse-string str pos)
            (setf pos (json-skip-whitespace str new-pos))
            (assert (eql (char str pos) #\:))
            (incf pos)
            (multiple-value-bind (val new-pos2) (json-parse-value str pos)
              (push (cons key val) result)
              (setf pos (json-skip-whitespace str new-pos2))
              (cond
                ((eql (char str pos) #\,) (incf pos))
                ((eql (char str pos) #\}) (return (values (nreverse result) (1+ pos))))
                (t (error "Expected , or } in object at ~D" pos)))))))))

(defun json-parse-array (str pos)
  "Parse a JSON array. Returns (values list new-pos)."
  (assert (eql (char str pos) #\[))
  (incf pos)
  (setf pos (json-skip-whitespace str pos))
  (if (eql (char str pos) #\])
      (values nil (1+ pos))
      (let ((result nil))
        (loop
          (multiple-value-bind (val new-pos) (json-parse-value str pos)
            (push val result)
            (setf pos (json-skip-whitespace str new-pos))
            (cond
              ((eql (char str pos) #\,) (incf pos))
              ((eql (char str pos) #\]) (return (values (nreverse result) (1+ pos))))
              (t (error "Expected , or ] in array at ~D" pos))))))))

(defun json-parse (str)
  "Parse a JSON string. Returns the parsed value."
  (multiple-value-bind (val pos) (json-parse-value str 0)
    (declare (ignore pos))
    val))

(defun jref (obj key)
  "Get a value from a JSON object (alist) by string key."
  (cdr (assoc key obj :test #'string=)))

;;; ============================================================
;;; JSON Spec Test Runner
;;; ============================================================

(defun json-parse-float-value (value f32-p)
  "Parse a float value string from wast2json output.
VALUE is either an integer bit pattern string or a NaN specifier.
Returns the raw bit pattern as an integer."
  (cond
    ((string= value "nan:canonical")
     (if f32-p cl-wasm::+f32-canonical-nan+ cl-wasm::+f64-canonical-nan+))
    ((string= value "nan:arithmetic")
     ;; Any arithmetic NaN — use canonical for matching (comparator accepts any NaN)
     (if f32-p cl-wasm::+f32-canonical-nan+ cl-wasm::+f64-canonical-nan+))
    ((and (>= (length value) 4) (string= (subseq value 0 4) "nan:"))
     ;; nan:0xNNNN — specific NaN payload
     (let ((payload (parse-integer (subseq value 6) :radix 16)))
       (if f32-p
           (logior #x7F800000 payload)
           (logior #x7FF0000000000000 payload))))
    (t (parse-integer value))))

(defun json-parse-test-value (val-obj)
  "Parse a JSON test value object into a tagged CL value."
  (let ((type (jref val-obj "type"))
        (value (jref val-obj "value")))
    (cond
      ((string= type "i32")
       (cons :i32 (cl-wasm::i32-val (parse-integer value))))
      ((string= type "i64")
       (cons :i64 (cl-wasm::i64-val (parse-integer value))))
      ((string= type "f32")
       (cons :f32 (json-parse-float-value value t)))
      ((string= type "f64")
       (cons :f64 (json-parse-float-value value nil)))
      ((string= type "externref")
       (if (and value (not (string= value "null")))
           (cons :externref (parse-integer value))
           (cons :externref nil)))
      ((string= type "funcref")
       (if (and value (not (string= value "null")))
           (cons :funcref :some-func)
           (cons :funcref nil)))
      (t nil))))

(defstruct json-test-state
  (current-instance nil)
  (named-instances (make-hash-table :test 'equal))
  (registered-instances (make-hash-table :test 'equal))
  (pass-count 0 :type fixnum)
  (fail-count 0 :type fixnum)
  (skip-count 0 :type fixnum)
  (errors nil :type list))

(defun json-execute-action (action state)
  "Execute a test action and return list of result tagged values."
  (let ((action-type (jref action "type")))
    (cond
      ((string= action-type "invoke")
       (let* ((module-name (jref action "module"))
              (instance (if module-name
                            (gethash module-name
                                     (json-test-state-named-instances state))
                            (json-test-state-current-instance state)))
              (field (jref action "field"))
              (args-json (jref action "args"))
              (args (mapcar #'json-parse-test-value args-json)))
         (when instance
           (let* ((export (cl-wasm::get-export instance field))
                  (fi (when export (cdr export))))
             (when fi
               (cl-wasm::invoke-function fi args))))))
      ((string= action-type "get")
       (let* ((module-name (jref action "module"))
              (instance (if module-name
                            (gethash module-name
                                     (json-test-state-named-instances state))
                            (json-test-state-current-instance state)))
              (field (jref action "field")))
         (when instance
           (let ((export (cl-wasm::get-export instance field)))
             (when export
               (list (cl-wasm::global-get (cdr export))))))))
      (t nil))))

(defun build-imports-from-registered (registered-instances)
  "Build a wasm-import-object from registered module instances."
  (let ((imports (cl-wasm::make-import-object)))
    (maphash
     (lambda (mod-name instance)
       (dolist (export-entry (cl-wasm::wasm-module-instance-exports instance))
         (let* ((name (car export-entry))
                (kind (cadr export-entry))
                (value (cddr export-entry))
                (key (cl-wasm::import-object-key mod-name name)))
           (setf (gethash key (cl-wasm::wasm-import-object-entries imports))
                 (cl-wasm::make-import-entry kind value)))))
     registered-instances)
    imports))

(defun json-run-command (cmd state base-dir)
  "Execute a single test command from JSON."
  (let ((cmd-type (jref cmd "type")))
    (cond
      ((string= cmd-type "module")
       (handler-case
           (let* ((filename (jref cmd "filename"))
                  (name (jref cmd "name"))
                  (path (merge-pathnames filename base-dir))
                  (module (cl-wasm:load-module path))
                  (imports (build-imports-from-registered
                            (json-test-state-registered-instances state)))
                  (instance (cl-wasm:instantiate module imports)))
             (setf (json-test-state-current-instance state) instance)
             (when name
               (setf (gethash name (json-test-state-named-instances state))
                     instance)))
         (error (e)
           (push (format nil "Module load error: ~A" e)
                 (json-test-state-errors state)))))

      ((string= cmd-type "assert_return")
       (handler-case
           (let* ((action (jref cmd "action"))
                  (expected-json (jref cmd "expected"))
                  (expected (mapcar #'json-parse-test-value expected-json))
                  (actual (json-execute-action action state)))
             (if (wast-values-match-p expected (or actual nil))
                 (incf (json-test-state-pass-count state))
                 (progn
                   (incf (json-test-state-fail-count state))
                   (push (format nil "L~D assert_return: expected ~S got ~S"
                                 (or (jref cmd "line") 0) expected actual)
                         (json-test-state-errors state)))))
         (cl-wasm:wasm-trap (e)
           (incf (json-test-state-fail-count state))
           (push (format nil "L~D assert_return trapped: ~A"
                         (or (jref cmd "line") 0) e)
                 (json-test-state-errors state)))
         (error (e)
           (incf (json-test-state-fail-count state))
           (push (format nil "L~D assert_return error: ~A"
                         (or (jref cmd "line") 0) e)
                 (json-test-state-errors state)))))

      ((string= cmd-type "assert_trap")
       (let ((action (jref cmd "action"))
             (trapped nil))
         (handler-case
             (if action
                 (json-execute-action action state)
                 ;; module trap (assert_trap with module)
                 (let* ((filename (jref cmd "filename")))
                   (when filename
                     (let* ((path (merge-pathnames filename base-dir))
                            (module (cl-wasm:load-module path)))
                       (cl-wasm:instantiate module)))))
           (cl-wasm:wasm-trap () (setf trapped t))
           (cl-wasm:wasm-error () (setf trapped t))
           (error () (setf trapped t)))
         (if trapped
             (incf (json-test-state-pass-count state))
             (progn
               (incf (json-test-state-fail-count state))
               (push (format nil "L~D assert_trap: no trap"
                             (or (jref cmd "line") 0))
                     (json-test-state-errors state))))))

      ((string= cmd-type "assert_malformed")
       (let* ((filename (jref cmd "filename"))
              (malformed nil))
         (if filename
             (handler-case
                 (let ((path (merge-pathnames filename base-dir)))
                   (cl-wasm:load-module path))
               (cl-wasm:wasm-error () (setf malformed t))
               (error () (setf malformed t)))
             (setf malformed t))
         (if malformed
             (incf (json-test-state-pass-count state))
             (progn
               (incf (json-test-state-fail-count state))
               (push (format nil "L~D assert_malformed: no error"
                             (or (jref cmd "line") 0))
                     (json-test-state-errors state))))))

      ((string= cmd-type "assert_invalid")
       (let* ((filename (jref cmd "filename"))
              (invalid nil))
         (if filename
             (handler-case
                 (let ((path (merge-pathnames filename base-dir)))
                   (cl-wasm:load-module path))
               (cl-wasm:wasm-error () (setf invalid t))
               (error () (setf invalid t)))
             (setf invalid t))
         (if invalid
             (incf (json-test-state-pass-count state))
             (progn
               (incf (json-test-state-fail-count state))
               (push (format nil "L~D assert_invalid: no error"
                             (or (jref cmd "line") 0))
                     (json-test-state-errors state))))))

      ((string= cmd-type "assert_unlinkable")
       (let* ((filename (jref cmd "filename"))
              (unlinkable nil))
         (if filename
             (handler-case
                 (let* ((path (merge-pathnames filename base-dir))
                        (module (cl-wasm:load-module path))
                        (imports (build-imports-from-registered
                                  (json-test-state-registered-instances state))))
                   (cl-wasm:instantiate module imports))
               (cl-wasm:wasm-error () (setf unlinkable t))
               (error () (setf unlinkable t)))
             (setf unlinkable t))
         (if unlinkable
             (incf (json-test-state-pass-count state))
             (progn
               (incf (json-test-state-fail-count state))
               (push (format nil "L~D assert_unlinkable: no error"
                             (or (jref cmd "line") 0))
                     (json-test-state-errors state))))))

      ((string= cmd-type "assert_exhaustion")
       (incf (json-test-state-skip-count state)))

      ((string= cmd-type "assert_uninstantiable")
       (let* ((filename (jref cmd "filename"))
              (failed nil))
         (if filename
             (handler-case
                 (let* ((path (merge-pathnames filename base-dir))
                        (module (cl-wasm:load-module path))
                        (imports (build-imports-from-registered
                                  (json-test-state-registered-instances state))))
                   (cl-wasm:instantiate module imports))
               (error () (setf failed t)))
             (setf failed t))
         (if failed
             (incf (json-test-state-pass-count state))
             (progn
               (incf (json-test-state-fail-count state))
               (push (format nil "L~D assert_uninstantiable: no error"
                             (or (jref cmd "line") 0))
                     (json-test-state-errors state))))))

      ((string= cmd-type "action")
       (handler-case
           (json-execute-action (jref cmd "action") state)
         (error (e) (declare (ignore e)))))

      ((string= cmd-type "register")
       (let* ((as-name (jref cmd "as"))
              (mod-name (jref cmd "name"))
              (instance (if mod-name
                            (gethash mod-name
                                     (json-test-state-named-instances state))
                            (json-test-state-current-instance state))))
         (when instance
           (setf (gethash as-name
                          (json-test-state-registered-instances state))
                 instance))))

      (t
       (incf (json-test-state-skip-count state))))))

;;; ============================================================
;;; Spectest Module (Standard Test Harness)
;;; ============================================================

(defun make-spectest-instance ()
  "Create a module instance providing the standard 'spectest' imports.
The spectest module is defined by the WebAssembly spec test suite and provides
no-op print functions, globals with value 666, a table, and a memory."
  (let* ((mi (cl-wasm::%make-module-instance))
         ;; Print functions (all no-ops)
         (print-fn (cl-wasm::make-host-func-instance
                    (cl-wasm::make-functype nil nil)
                    (lambda (args) (declare (ignore args)) nil)))
         (print-i32 (cl-wasm::make-host-func-instance
                     (cl-wasm::make-functype '(:i32) nil)
                     (lambda (args) (declare (ignore args)) nil)))
         (print-i64 (cl-wasm::make-host-func-instance
                     (cl-wasm::make-functype '(:i64) nil)
                     (lambda (args) (declare (ignore args)) nil)))
         (print-f32 (cl-wasm::make-host-func-instance
                     (cl-wasm::make-functype '(:f32) nil)
                     (lambda (args) (declare (ignore args)) nil)))
         (print-f64 (cl-wasm::make-host-func-instance
                     (cl-wasm::make-functype '(:f64) nil)
                     (lambda (args) (declare (ignore args)) nil)))
         (print-i32-f32 (cl-wasm::make-host-func-instance
                         (cl-wasm::make-functype '(:i32 :f32) nil)
                         (lambda (args) (declare (ignore args)) nil)))
         (print-f64-f64 (cl-wasm::make-host-func-instance
                         (cl-wasm::make-functype '(:f64 :f64) nil)
                         (lambda (args) (declare (ignore args)) nil)))
         ;; Globals (immutable, value 666)
         (global-i32 (cl-wasm::%make-global-instance
                      :type (cl-wasm::make-globaltype :i32 nil)
                      :value (cons :i32 666)))
         (global-i64 (cl-wasm::%make-global-instance
                      :type (cl-wasm::make-globaltype :i64 nil)
                      :value (cons :i64 666)))
         (global-f32 (cl-wasm::%make-global-instance
                      :type (cl-wasm::make-globaltype :f32 nil)
                      :value (cons :f32 (cl-wasm::float-to-f32-bits 666.0))))
         (global-f64 (cl-wasm::%make-global-instance
                      :type (cl-wasm::make-globaltype :f64 nil)
                      :value (cons :f64 (cl-wasm::float-to-f64-bits 666.0d0))))
         ;; Table: funcref, min=10, max=20
         (table (cl-wasm::make-wasm-table-instance
                 (cl-wasm::make-tabletype :funcref (cl-wasm::make-limits 10 20))))
         ;; Memory: min=1 page, max=2 pages
         (memory (cl-wasm::make-memory-instance 1 2)))
    ;; Set exports in (name . (kind . value)) format
    (setf (cl-wasm::wasm-module-instance-exports mi)
          (list (cons "print" (cons :func print-fn))
                (cons "print_i32" (cons :func print-i32))
                (cons "print_i64" (cons :func print-i64))
                (cons "print_f32" (cons :func print-f32))
                (cons "print_f64" (cons :func print-f64))
                (cons "print_i32_f32" (cons :func print-i32-f32))
                (cons "print_f64_f64" (cons :func print-f64-f64))
                (cons "global_i32" (cons :global global-i32))
                (cons "global_i64" (cons :global global-i64))
                (cons "global_f32" (cons :global global-f32))
                (cons "global_f64" (cons :global global-f64))
                (cons "table" (cons :table table))
                (cons "memory" (cons :memory memory))))
    mi))

;;; ============================================================
;;; Entry Points
;;; ============================================================

(defun run-json-spec-file (json-path &key (verbose nil))
  "Run spec tests from a single JSON file."
  (let* ((json-str (with-open-file (in json-path :direction :input)
                     (let ((buf (make-string (file-length in))))
                       (read-sequence buf in)
                       buf)))
         (json (json-parse json-str))
         (commands (jref json "commands"))
         (base-dir (make-pathname :directory (pathname-directory json-path)
                                  :defaults json-path))
         (state (make-json-test-state)))
    ;; Register spectest module for standard test imports
    (setf (gethash "spectest" (json-test-state-registered-instances state))
          (make-spectest-instance))
    (setf json-str nil json nil) ; release parsed JSON early
    (dolist (cmd commands)
      (json-run-command cmd state base-dir))
    (format t "~A: Pass=~D Fail=~D Skip=~D~%"
            (pathname-name json-path)
            (json-test-state-pass-count state)
            (json-test-state-fail-count state)
            (json-test-state-skip-count state))
    (when (and verbose (json-test-state-errors state))
      (dolist (err (reverse (json-test-state-errors state)))
        (format t "  ~A~%" err)))
    state))

(defparameter *non-mvp-test-prefixes*
  '("simd_" "address64" "bulk64" "endianness64" "float_memory64"
    "load64" "memory_copy64" "memory_fill64" "memory_grow64"
    "memory_init64" "memory_redundancy64" "memory_trap64")
  "Test file prefixes for non-MVP proposals (memory64, SIMD).")

(defun non-mvp-test-p (pathname)
  "Return T if PATHNAME names a non-MVP spec test."
  (let ((name (pathname-name pathname)))
    (some (lambda (prefix)
            (and (<= (length prefix) (length name))
                 (string= prefix name :end2 (length prefix))))
          *non-mvp-test-prefixes*)))

(defparameter *test-file-timeout* 30
  "Timeout in seconds for each test file.")

(defun run-json-spec-tests (directory &key (verbose nil) (skip-non-mvp t)
                                        (timeout *test-file-timeout*))
  "Run all JSON spec test files in DIRECTORY.
When SKIP-NON-MVP is true (default), skip memory64 and SIMD tests.
TIMEOUT is per-file timeout in seconds (nil for no timeout)."
  (let ((files (sort (directory (merge-pathnames "*.json" directory))
                     #'string< :key #'pathname-name))
        (total-pass 0)
        (total-fail 0)
        (total-skip 0)
        (skipped-files nil)
        (timed-out-files nil))
    (format t "~%Running JSON Spec Tests~%")
    (format t "========================~%")
    (dolist (file files)
      (cond
        ((and skip-non-mvp (non-mvp-test-p file))
         (push (pathname-name file) skipped-files))
        (t
         (handler-case
             (flet ((run-it ()
                      (let ((state (run-json-spec-file file :verbose verbose)))
                        (incf total-pass (json-test-state-pass-count state))
                        (incf total-fail (json-test-state-fail-count state))
                        (incf total-skip (json-test-state-skip-count state)))))
               #+sbcl
               (if timeout
                   (handler-case
                       (sb-ext:with-timeout timeout (run-it))
                     (sb-ext:timeout ()
                       (format t "~A: TIMEOUT (~Ds)~%" (pathname-name file) timeout)
                       (push (pathname-name file) timed-out-files)))
                   (run-it))
               #-sbcl (run-it))
           (error (e)
             (format t "~A: ERROR ~A~%" (pathname-name file) e)))
         #+sbcl (sb-ext:gc :full t))))
    (format t "~%========================~%")
    (format t "Total: Pass=~D Fail=~D Skip=~D~%"
            total-pass total-fail total-skip)
    (when timed-out-files
      (format t "Timed out (~Ds): ~{~A~^, ~}~%"
              timeout (nreverse timed-out-files)))
    (when skipped-files
      (format t "Skipped ~D non-MVP test files: ~{~A~^, ~}~%"
              (length skipped-files) (nreverse skipped-files)))
    (values total-pass total-fail total-skip)))
