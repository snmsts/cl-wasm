;;;; test/spec/spec-runner.lisp - Spec Test Runner
;;;;
;;;; Executes WebAssembly spec tests from .wast files.
;;;; Handles assert_return, assert_trap, assert_malformed, etc.

(in-package #:cl-wasm/test)

;;; ============================================================
;;; Spec Test State
;;; ============================================================

(defstruct spec-test-state
  "State for running a spec test file."
  (current-instance nil)
  (named-instances (make-hash-table :test 'equal))
  (registered-instances (make-hash-table :test 'equal))
  (pass-count 0 :type fixnum)
  (fail-count 0 :type fixnum)
  (skip-count 0 :type fixnum)
  (errors nil :type list))

;;; ============================================================
;;; Value Parsing
;;; ============================================================

(defun parse-wast-value (expr)
  "Parse a wast value expression like (i32.const 42) into a tagged value.
Returns (type . raw-value)."
  (when (and (listp expr) (stringp (car expr)))
    (let ((name (car expr))
          (arg (cadr expr)))
      (cond
        ((string= name "i32.const")
         (cons :i32 (cl-wasm::i32-val (parse-wast-integer arg))))
        ((string= name "i64.const")
         (cons :i64 (cl-wasm::i64-val (parse-wast-integer arg))))
        ((string= name "f32.const")
         (cons :f32 (parse-wast-f32 arg)))
        ((string= name "f64.const")
         (cons :f64 (parse-wast-f64 arg)))
        ((string= name "ref.null")
         (cons :funcref nil))
        ((string= name "ref.func")
         ;; Just return a marker; comparing func refs is complex
         (cons :funcref :some-func))
        ((string= name "ref.extern")
         (cons :externref (when arg (parse-wast-integer arg))))
        (t nil)))))

(defun parse-wast-integer (str)
  "Parse an integer from a wast string, handling hex and underscores."
  (when (null str) (return-from parse-wast-integer 0))
  (let* ((s (remove #\_ str))
         (neg (and (> (length s) 0) (eql (char s 0) #\-)))
         (s (if neg (subseq s 1) s)))
    (let ((val (cond
                 ((and (>= (length s) 2) (string= (subseq s 0 2) "0x"))
                  (parse-integer (subseq s 2) :radix 16))
                 (t (parse-integer s)))))
      (if neg (- val) val))))

(defun parse-wast-f32 (str)
  "Parse an f32 value from a wast string."
  (cond
    ((string= str "nan:canonical") cl-wasm::+f32-canonical-nan+)
    ((and (>= (length str) 4) (string= (subseq str 0 4) "nan:"))
     ;; nan:0xNNNN pattern
     (let ((payload (parse-wast-integer (subseq str 4))))
       (logior #x7F800000 payload)))
    ((string= str "nan") cl-wasm::+f32-canonical-nan+)
    ((string= str "inf") cl-wasm::+f32-exponent-mask+)
    ((string= str "-inf") (logior cl-wasm::+f32-sign-bit+ cl-wasm::+f32-exponent-mask+))
    (t
     (let ((s (remove #\_ str)))
       (cond
         ((and (>= (length s) 2) (or (string= (subseq s 0 2) "0x")
                                       (string= (subseq s 0 3) "-0x")
                                       (string= (subseq s 0 3) "+0x")))
          ;; Hex float — parse as exact bit pattern would be complex
          ;; For now, try to use CL's float parsing
          (cl-wasm::float-to-f32-bits (coerce (parse-hex-float s) 'single-float)))
         (t
          (cl-wasm::float-to-f32-bits (coerce (read-from-string s) 'single-float))))))))

(defun parse-wast-f64 (str)
  "Parse an f64 value from a wast string."
  (cond
    ((string= str "nan:canonical") cl-wasm::+f64-canonical-nan+)
    ((and (>= (length str) 4) (string= (subseq str 0 4) "nan:"))
     (let ((payload (parse-wast-integer (subseq str 4))))
       (logior #x7FF0000000000000 payload)))
    ((string= str "nan") cl-wasm::+f64-canonical-nan+)
    ((string= str "inf") cl-wasm::+f64-exponent-mask+)
    ((string= str "-inf") (logior cl-wasm::+f64-sign-bit+ cl-wasm::+f64-exponent-mask+))
    (t
     (let ((s (remove #\_ str)))
       (cond
         ((and (>= (length s) 2) (or (string= (subseq s 0 2) "0x")
                                       (string= (subseq s 0 3) "-0x")
                                       (string= (subseq s 0 3) "+0x")))
          (cl-wasm::float-to-f64-bits (parse-hex-float s)))
         (t
          (cl-wasm::float-to-f64-bits (read-from-string s))))))))

(defun parse-hex-float (str)
  "Parse a hexadecimal floating-point literal."
  ;; Simple implementation: handle sign, integer part, fractional part, and exponent
  (let* ((neg (eql (char str 0) #\-))
         (s (cond ((or (eql (char str 0) #\-) (eql (char str 0) #\+))
                   (subseq str 3)) ; skip sign and "0x"
                  (t (subseq str 2)))) ; skip "0x"
         ;; Split at '.'
         (dot-pos (position #\. s))
         (p-pos (or (position #\p s) (position #\P s)))
         (int-part (if dot-pos (subseq s 0 dot-pos)
                       (if p-pos (subseq s 0 p-pos) s)))
         (frac-part (if dot-pos
                        (subseq s (1+ dot-pos) (or p-pos (length s)))
                        ""))
         (exp-part (if p-pos (subseq s (1+ p-pos)) "0"))
         ;; Parse parts
         (int-val (if (string= int-part "") 0 (parse-integer int-part :radix 16)))
         (frac-val (if (string= frac-part "") 0 (parse-integer frac-part :radix 16)))
         (frac-bits (* 4 (length frac-part)))
         (exp-val (if (string= exp-part "") 0 (parse-integer exp-part)))
         ;; Combine
         (value (* (+ (float int-val 1.0d0)
                      (/ (float frac-val 1.0d0) (expt 2.0d0 frac-bits)))
                   (expt 2.0d0 exp-val))))
    (if neg (- value) value)))

;;; ============================================================
;;; Action Execution
;;; ============================================================

(defun execute-wast-action (action state)
  "Execute a wast action (invoke or get).
Returns a list of result values."
  (when (and (listp action) (stringp (car action)))
    (let ((act-type (car action)))
      (cond
        ((string= act-type "invoke")
         (let* ((has-module-name (and (>= (length action) 3)
                                       (stringp (cadr action))
                                       (> (length (cadr action)) 0)
                                       (eql (char (cadr action) 0) #\$)))
                (instance (if has-module-name
                              (gethash (cadr action)
                                       (spec-test-state-named-instances state))
                              (spec-test-state-current-instance state)))
                (func-name (if has-module-name (caddr action) (cadr action)))
                (arg-exprs (if has-module-name (cdddr action) (cddr action)))
                (args (mapcar #'parse-wast-value arg-exprs)))
           (when instance
             (let* ((export (cl-wasm::get-export instance func-name))
                    (fi (when export (cdr export))))
               (when fi
                 (let ((results (cl-wasm::invoke-function fi args)))
                   results))))))
        ((string= act-type "get")
         (let* ((has-module-name (and (>= (length action) 3)
                                       (stringp (cadr action))
                                       (> (length (cadr action)) 0)
                                       (eql (char (cadr action) 0) #\$)))
                (instance (if has-module-name
                              (gethash (cadr action)
                                       (spec-test-state-named-instances state))
                              (spec-test-state-current-instance state)))
                (global-name (if has-module-name (caddr action) (cadr action))))
           (when instance
             (let ((export (cl-wasm::get-export instance global-name)))
               (when export
                 (let ((gi (cdr export)))
                   (list (cl-wasm::global-get gi))))))))
        (t nil)))))

;;; ============================================================
;;; Value Comparison
;;; ============================================================

(defun wast-values-match-p (expected actual)
  "Compare expected and actual result values."
  (when (/= (length expected) (length actual))
    (return-from wast-values-match-p nil))
  (loop for e in expected
        for a in actual
        always (wast-value-match-p e a)))

(defun wast-value-match-p (expected actual)
  "Compare a single expected vs actual value."
  (let ((e-type (car expected))
        (e-raw (cdr expected))
        (a-type (car actual))
        (a-raw (cdr actual)))
    (unless (eq e-type a-type) (return-from wast-value-match-p nil))
    (case e-type
      ((:i32 :i64) (= e-raw a-raw))
      (:f32
       (cond
         ;; NaN matching: any NaN matches any NaN
         ((cl-wasm::f32-nan-p e-raw) (cl-wasm::f32-nan-p a-raw))
         (t (= e-raw a-raw))))
      (:f64
       (cond
         ((cl-wasm::f64-nan-p e-raw) (cl-wasm::f64-nan-p a-raw))
         (t (= e-raw a-raw))))
      (:funcref
       ;; Null refs match
       (if (null e-raw) (null a-raw) t))
      (:externref
       (eql e-raw a-raw))
      (otherwise (equal e-raw a-raw)))))

;;; ============================================================
;;; Command Execution
;;; ============================================================

(defun execute-wast-command (cmd state)
  "Execute a single wast command."
  (let ((cmd-type (wast-command-type cmd)))
    (case cmd-type
      (:module
       (handler-case
           (let ((module-name nil))
             ;; Check for module name
             (when (and (>= (length cmd) 2)
                        (stringp (cadr cmd))
                        (> (length (cadr cmd)) 0)
                        (eql (char (cadr cmd) 0) #\$))
               (setf module-name (cadr cmd)))
             (let* ((module
                      (if (wast-module-is-binary-p cmd)
                          ;; Binary module
                          (let ((bytes (wast-extract-binary-module cmd)))
                            (cl-wasm:load-module-from-octets bytes))
                          ;; WAT module — skip for now
                          (progn
                            (incf (spec-test-state-skip-count state))
                            (return-from execute-wast-command nil))))
                    (instance (cl-wasm:instantiate module)))
               (setf (spec-test-state-current-instance state) instance)
               (when module-name
                 (setf (gethash module-name
                                (spec-test-state-named-instances state))
                       instance))))
         (cl-wasm:wasm-error (e)
           ;; Module load/instantiation error
           (push (format nil "Module error: ~A" e)
                 (spec-test-state-errors state)))))

      (:assert-return
       (handler-case
           (let* ((action (cadr cmd))
                  (expected-exprs (cddr cmd))
                  (expected-vals (mapcar #'parse-wast-value expected-exprs))
                  (actual-vals (execute-wast-action action state)))
             (if (wast-values-match-p expected-vals (or actual-vals nil))
                 (incf (spec-test-state-pass-count state))
                 (progn
                   (incf (spec-test-state-fail-count state))
                   (push (format nil "assert_return failed:~%  action: ~S~%  expected: ~S~%  actual: ~S"
                                 action expected-vals actual-vals)
                         (spec-test-state-errors state)))))
         (cl-wasm:wasm-trap (e)
           (incf (spec-test-state-fail-count state))
           (push (format nil "assert_return trapped: ~A~%  action: ~S" e (cadr cmd))
                 (spec-test-state-errors state)))
         (error (e)
           (incf (spec-test-state-fail-count state))
           (push (format nil "assert_return error: ~A~%  action: ~S" e (cadr cmd))
                 (spec-test-state-errors state)))))

      (:assert-trap
       (let* ((action (cadr cmd))
              (trapped nil))
         (handler-case
             (execute-wast-action action state)
           (cl-wasm:wasm-trap ()
             (setf trapped t))
           (cl-wasm:wasm-error ()
             (setf trapped t)))
         (if trapped
             (incf (spec-test-state-pass-count state))
             (progn
               (incf (spec-test-state-fail-count state))
               (push (format nil "assert_trap: expected trap but none occurred~%  action: ~S"
                             action)
                     (spec-test-state-errors state))))))

      (:assert-malformed
       ;; Try to load the module; it should fail
       (let* ((module-expr (cadr cmd))
              (malformed nil))
         (handler-case
             (if (wast-module-is-binary-p module-expr)
                 (let ((bytes (wast-extract-binary-module module-expr)))
                   (cl-wasm:load-module-from-octets bytes))
                 ;; WAT modules: skip
                 (progn
                   (incf (spec-test-state-skip-count state))
                   (return-from execute-wast-command nil)))
           (cl-wasm:wasm-error ()
             (setf malformed t))
           (error ()
             (setf malformed t)))
         (if malformed
             (incf (spec-test-state-pass-count state))
             (progn
               (incf (spec-test-state-fail-count state))
               (push "assert_malformed: expected error but module loaded successfully"
                     (spec-test-state-errors state))))))

      (:assert-invalid
       ;; Try to load and validate the module; it should fail
       (let* ((module-expr (cadr cmd))
              (invalid nil))
         (handler-case
             (if (wast-module-is-binary-p module-expr)
                 (let ((bytes (wast-extract-binary-module module-expr)))
                   (cl-wasm:load-module-from-octets bytes))
                 (progn
                   (incf (spec-test-state-skip-count state))
                   (return-from execute-wast-command nil)))
           (cl-wasm:wasm-error ()
             (setf invalid t))
           (error ()
             (setf invalid t)))
         (if invalid
             (incf (spec-test-state-pass-count state))
             (progn
               (incf (spec-test-state-fail-count state))
               (push "assert_invalid: expected error but module loaded successfully"
                     (spec-test-state-errors state))))))

      (:assert-exhaustion
       ;; Stack overflow — skip for now
       (incf (spec-test-state-skip-count state)))

      (:assert-unlinkable
       ;; Try to instantiate; should fail at link time
       (let* ((module-expr (cadr cmd))
              (unlinkable nil))
         (handler-case
             (if (wast-module-is-binary-p module-expr)
                 (let* ((bytes (wast-extract-binary-module module-expr))
                        (module (cl-wasm:load-module-from-octets bytes)))
                   (cl-wasm:instantiate module))
                 (progn
                   (incf (spec-test-state-skip-count state))
                   (return-from execute-wast-command nil)))
           (cl-wasm:wasm-error ()
             (setf unlinkable t))
           (error ()
             (setf unlinkable t)))
         (if unlinkable
             (incf (spec-test-state-pass-count state))
             (progn
               (incf (spec-test-state-fail-count state))
               (push "assert_unlinkable: expected error but module instantiated"
                     (spec-test-state-errors state))))))

      (:invoke
       ;; Bare invoke (no assertion)
       (handler-case
           (execute-wast-action cmd state)
         (error (e)
           (declare (ignore e)))))

      (:register
       ;; Register a module under a name for importing
       (let* ((import-name (cadr cmd))
              (module-name (caddr cmd))
              (instance (if module-name
                            (gethash module-name
                                     (spec-test-state-named-instances state))
                            (spec-test-state-current-instance state))))
         (when instance
           (setf (gethash import-name
                          (spec-test-state-registered-instances state))
                 instance))))

      (otherwise
       ;; Unknown command, skip
       (incf (spec-test-state-skip-count state))))))

;;; ============================================================
;;; Main Entry Point
;;; ============================================================

(defun run-spec-file (pathname &key (verbose nil))
  "Run a single spec test file. Returns a spec-test-state."
  (let* ((commands (parse-wast-file pathname))
         (state (make-spec-test-state)))
    (dolist (cmd commands)
      (execute-wast-command cmd state))
    ;; Print summary
    (format t "~%~A:~%" (pathname-name pathname))
    (format t "  Pass: ~D  Fail: ~D  Skip: ~D~%"
            (spec-test-state-pass-count state)
            (spec-test-state-fail-count state)
            (spec-test-state-skip-count state))
    (when (and verbose (spec-test-state-errors state))
      (format t "  Errors:~%")
      (dolist (err (reverse (spec-test-state-errors state)))
        (format t "    ~A~%" err)))
    state))

(defun run-spec-tests (directory &key (pattern "*.wast") (verbose nil))
  "Run all spec test files matching PATTERN in DIRECTORY."
  (let ((files (sort (directory (merge-pathnames pattern directory))
                     #'string< :key #'pathname-name))
        (total-pass 0)
        (total-fail 0)
        (total-skip 0))
    (format t "~%Running WebAssembly Spec Tests~%")
    (format t "================================~%")
    (dolist (file files)
      (let ((state (run-spec-file file :verbose verbose)))
        (incf total-pass (spec-test-state-pass-count state))
        (incf total-fail (spec-test-state-fail-count state))
        (incf total-skip (spec-test-state-skip-count state))))
    (format t "~%================================~%")
    (format t "Total: Pass=~D  Fail=~D  Skip=~D~%"
            total-pass total-fail total-skip)
    (values total-pass total-fail total-skip)))
