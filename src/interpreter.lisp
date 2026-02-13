;;;; interpreter.lisp - Wasm Execution Engine
;;;;
;;;; Recursive tree-walking interpreter.
;;;; Each instruction's execution returns a result:
;;;;   (:continue stack)     — normal, continue with updated stack
;;;;   (:branch depth values) — branch to enclosing block at depth
;;;;   (:return values)      — return from function
;;;;   (:trap message)       — runtime trap (signaled as condition)

(in-package #:cl-wasm)

;;; ============================================================
;;; Value Helpers
;;; ============================================================

(defconstant +i32-mask+ #xFFFFFFFF)
(defconstant +i64-mask+ #xFFFFFFFFFFFFFFFF)

(declaim (inline i32-val i64-val i32-signed i64-signed))

(defun i32-val (n)
  "Wrap N to unsigned i32 range."
  (logand n +i32-mask+))

(defun i64-val (n)
  "Wrap N to unsigned i64 range."
  (logand n +i64-mask+))

(defun i32-signed (n)
  "Interpret unsigned i32 as signed."
  (declare (type fixnum n))
  (the fixnum (if (>= n #x80000000) (- n #x100000000) n)))

(defun i64-signed (n)
  "Interpret unsigned i64 as signed."
  (if (>= n #x8000000000000000) (- n #x10000000000000000) n))

(defun make-tagged-value (type raw)
  "Create a tagged value cons."
  (cons type raw))

(defun tv-type (tv) (car tv))
(defun tv-raw (tv) (cdr tv))

(defun default-value (valtype)
  "Return the default (zero) value for a valtype."
  (ecase valtype
    (:i32 (cons :i32 0))
    (:i64 (cons :i64 0))
    (:f32 (cons :f32 0))
    (:f64 (cons :f64 0))
    (:funcref (cons :funcref nil))
    (:externref (cons :externref nil))))

;;; ============================================================
;;; Frame (execution context)
;;; ============================================================

(defstruct (wasm-frame (:constructor %make-frame))
  "Execution frame for a function invocation."
  (locals #() :type simple-vector)     ; vector of tagged values
  (module-instance nil)                ; back-reference to module instance
  (arity 0 :type fixnum))             ; number of results expected

(defun make-frame (func-instance args)
  "Create a new execution frame for a function call."
  (let* ((mi (wasm-func-instance-module-instance func-instance))
         (code (wasm-func-instance-code func-instance))
         (ftype (wasm-func-instance-type func-instance))
         (param-types (wasm-functype-params ftype))
         (local-types (wasm-func-locals code))
         (num-params (length param-types))
         (num-locals (length local-types))
         (total (+ num-params num-locals))
         (locals (make-array total)))
    ;; Set parameters from args
    (loop for i below num-params
          for arg in args
          for pt in param-types
          do (setf (aref locals i)
                   (if (consp arg) arg (cons pt arg))))
    ;; Initialize locals to defaults
    (loop for i from num-params below total
          for lt in local-types
          do (setf (aref locals i) (default-value lt)))
    (%make-frame :locals locals
                 :module-instance mi
                 :arity (length (wasm-functype-results ftype)))))

;;; ============================================================
;;; Interpreter Entry Point
;;; ============================================================

(defun invoke-function (func-instance args)
  "Invoke a function instance with ARGS (list of tagged values).
Returns a list of tagged values in natural order (first result first)."
  ;; Host function?
  (when (wasm-func-instance-host-function func-instance)
    (return-from invoke-function
      (funcall (wasm-func-instance-host-function func-instance) args)))
  ;; Wasm function
  (let* ((frame (make-frame func-instance args))
         (ftype (wasm-func-instance-type func-instance))
         (num-results (length (wasm-functype-results ftype)))
         (code (wasm-func-instance-code func-instance))
         (body (wasm-func-body code))
         (result (execute-body body nil frame))
         (stack (ecase (car result)
                  (:continue (cdr result))
                  (:return (cdr result))
                  (:branch (cddr result)))))
    ;; Stack has last result on top; extract declared results and reverse
    ;; to return in natural order (first result first)
    (nreverse (subseq stack 0 (min num-results (length stack))))))

;;; ============================================================
;;; Body Execution
;;; ============================================================

(defun execute-body (instructions stack frame)
  "Execute a sequence of instructions with the given stack.
Returns (result-type . values)."
  (dolist (instr instructions)
    (let ((result (execute-instruction instr stack frame)))
      (ecase (car result)
        (:continue
         (setf stack (cdr result)))
        ((:branch :return)
         (return-from execute-body result)))))
  (list* :continue stack))

;;; ============================================================
;;; Main Instruction Dispatch
;;; ============================================================

(defun execute-instruction (instr stack frame)
  "Execute a single instruction. Returns (result-type . data)."
  (etypecase instr
    (wasm-op        (execute-simple-op instr stack frame))
    (wasm-idx-op    (execute-idx-op instr stack frame))
    (wasm-const     (execute-const instr stack frame))
    (wasm-block     (execute-block instr stack frame))
    (wasm-if        (execute-if-instr instr stack frame))
    (wasm-memop     (execute-memop instr stack frame))
    (wasm-br-table  (execute-br-table instr stack frame))
    (wasm-call-indirect (execute-call-indirect instr stack frame))
    (wasm-select-typed (execute-select stack))
    (wasm-memory-size (execute-memory-size stack frame))
    (wasm-memory-grow (execute-memory-grow stack frame))
    (wasm-dual-idx-op (execute-dual-idx-op instr stack frame))))

;;; ============================================================
;;; Constants
;;; ============================================================

(defun execute-const (instr stack frame)
  "Execute a constant instruction."
  (declare (ignore frame))
  (let ((type (wasm-const-type instr))
        (value (wasm-const-value instr)))
    ;; For i32/i64, ensure unsigned storage
    (let ((raw (case type
                 (:i32 (i32-val value))
                 (:i64 (i64-val value))
                 (otherwise value))))
      (list* :continue (cons type raw) stack))))

;;; ============================================================
;;; Simple (no-immediate) Operations
;;; ============================================================

(defun execute-simple-op (instr stack frame)
  "Execute a simple instruction with no immediates."
  (let ((name (wasm-op-name instr)))
    (case name
      (:unreachable (trap "unreachable"))
      (:nop (list* :continue stack))
      (:drop (list* :continue (cdr stack)))
      (:select (execute-select stack))
      (:return
       (let* ((arity (wasm-frame-arity frame))
              (values (subseq stack 0 (min arity (length stack)))))
         (list* :return (reverse values))))

      ;; i32 Arithmetic
      (:i32.add (i32-binop #'+ stack))
      (:i32.sub (i32-binop #'- stack))
      (:i32.mul (i32-binop #'* stack))
      (:i32.div_s (i32-div-s stack))
      (:i32.div_u (i32-div-u stack))
      (:i32.rem_s (i32-rem-s stack))
      (:i32.rem_u (i32-rem-u stack))
      (:i32.and (i32-binop #'logand stack))
      (:i32.or  (i32-binop #'logior stack))
      (:i32.xor (i32-binop #'logxor stack))
      (:i32.shl (i32-shl stack))
      (:i32.shr_s (i32-shr-s stack))
      (:i32.shr_u (i32-shr-u stack))
      (:i32.rotl (i32-rotl stack))
      (:i32.rotr (i32-rotr stack))
      (:i32.clz (i32-unop-clz stack))
      (:i32.ctz (i32-unop-ctz stack))
      (:i32.popcnt (i32-unop-popcnt stack))

      ;; i32 Comparison
      (:i32.eqz (let* ((a (tv-raw (car stack)))
                        (rest (cdr stack)))
                   (list* :continue (cons :i32 (if (zerop a) 1 0)) rest)))
      (:i32.eq  (i32-cmpop #'= stack))
      (:i32.ne  (i32-cmpop #'/= stack))
      (:i32.lt_s (i32-cmpop-s #'< stack))
      (:i32.lt_u (i32-cmpop #'< stack))
      (:i32.gt_s (i32-cmpop-s #'> stack))
      (:i32.gt_u (i32-cmpop #'> stack))
      (:i32.le_s (i32-cmpop-s #'<= stack))
      (:i32.le_u (i32-cmpop #'<= stack))
      (:i32.ge_s (i32-cmpop-s #'>= stack))
      (:i32.ge_u (i32-cmpop #'>= stack))

      ;; i64 Arithmetic
      (:i64.add (i64-binop #'+ stack))
      (:i64.sub (i64-binop #'- stack))
      (:i64.mul (i64-binop #'* stack))
      (:i64.div_s (i64-div-s stack))
      (:i64.div_u (i64-div-u stack))
      (:i64.rem_s (i64-rem-s stack))
      (:i64.rem_u (i64-rem-u stack))
      (:i64.and (i64-binop #'logand stack))
      (:i64.or  (i64-binop #'logior stack))
      (:i64.xor (i64-binop #'logxor stack))
      (:i64.shl (i64-shl stack))
      (:i64.shr_s (i64-shr-s stack))
      (:i64.shr_u (i64-shr-u stack))
      (:i64.rotl (i64-rotl stack))
      (:i64.rotr (i64-rotr stack))
      (:i64.clz (i64-unop-clz stack))
      (:i64.ctz (i64-unop-ctz stack))
      (:i64.popcnt (i64-unop-popcnt stack))

      ;; i64 Comparison
      (:i64.eqz (let* ((a (tv-raw (car stack)))
                        (rest (cdr stack)))
                   (list* :continue (cons :i32 (if (zerop a) 1 0)) rest)))
      (:i64.eq  (i64-cmpop #'= stack))
      (:i64.ne  (i64-cmpop #'/= stack))
      (:i64.lt_s (i64-cmpop-s #'< stack))
      (:i64.lt_u (i64-cmpop #'< stack))
      (:i64.gt_s (i64-cmpop-s #'> stack))
      (:i64.gt_u (i64-cmpop #'> stack))
      (:i64.le_s (i64-cmpop-s #'<= stack))
      (:i64.le_u (i64-cmpop #'<= stack))
      (:i64.ge_s (i64-cmpop-s #'>= stack))
      (:i64.ge_u (i64-cmpop #'>= stack))

      ;; f32 Arithmetic
      (:f32.abs (f32-unop #'f32-abs-op stack))
      (:f32.neg (f32-unop #'f32-neg-op stack))
      (:f32.ceil (f32-unop #'f32-ceil-op stack))
      (:f32.floor (f32-unop #'f32-floor-op stack))
      (:f32.trunc (f32-unop #'f32-trunc-op stack))
      (:f32.nearest (f32-unop #'f32-nearest-op stack))
      (:f32.sqrt (f32-unop #'f32-sqrt-op stack))
      (:f32.add (f32-binop #'f32-add-op stack))
      (:f32.sub (f32-binop #'f32-sub-op stack))
      (:f32.mul (f32-binop #'f32-mul-op stack))
      (:f32.div (f32-binop #'f32-div-op stack))
      (:f32.min (f32-binop #'f32-min-op stack))
      (:f32.max (f32-binop #'f32-max-op stack))
      (:f32.copysign (f32-binop #'f32-copysign-op stack))

      ;; f32 Comparison
      (:f32.eq (f32-cmpop #'f32-eq-op stack))
      (:f32.ne (f32-cmpop #'f32-ne-op stack))
      (:f32.lt (f32-cmpop #'f32-lt-op stack))
      (:f32.gt (f32-cmpop #'f32-gt-op stack))
      (:f32.le (f32-cmpop #'f32-le-op stack))
      (:f32.ge (f32-cmpop #'f32-ge-op stack))

      ;; f64 Arithmetic
      (:f64.abs (f64-unop #'f64-abs-op stack))
      (:f64.neg (f64-unop #'f64-neg-op stack))
      (:f64.ceil (f64-unop #'f64-ceil-op stack))
      (:f64.floor (f64-unop #'f64-floor-op stack))
      (:f64.trunc (f64-unop #'f64-trunc-op stack))
      (:f64.nearest (f64-unop #'f64-nearest-op stack))
      (:f64.sqrt (f64-unop #'f64-sqrt-op stack))
      (:f64.add (f64-binop #'f64-add-op stack))
      (:f64.sub (f64-binop #'f64-sub-op stack))
      (:f64.mul (f64-binop #'f64-mul-op stack))
      (:f64.div (f64-binop #'f64-div-op stack))
      (:f64.min (f64-binop #'f64-min-op stack))
      (:f64.max (f64-binop #'f64-max-op stack))
      (:f64.copysign (f64-binop #'f64-copysign-op stack))

      ;; f64 Comparison
      (:f64.eq (f64-cmpop #'f64-eq-op stack))
      (:f64.ne (f64-cmpop #'f64-ne-op stack))
      (:f64.lt (f64-cmpop #'f64-lt-op stack))
      (:f64.gt (f64-cmpop #'f64-gt-op stack))
      (:f64.le (f64-cmpop #'f64-le-op stack))
      (:f64.ge (f64-cmpop #'f64-ge-op stack))

      ;; Conversions
      (:i32.wrap_i64
       (let ((v (tv-raw (car stack))))
         (list* :continue (cons :i32 (i32-val v)) (cdr stack))))
      (:i64.extend_i32_s
       (let ((v (i32-signed (tv-raw (car stack)))))
         (list* :continue (cons :i64 (i64-val v)) (cdr stack))))
      (:i64.extend_i32_u
       (let ((v (tv-raw (car stack))))
         (list* :continue (cons :i64 v) (cdr stack))))
      (:i32.extend8_s
       (let* ((v (logand (tv-raw (car stack)) #xFF))
              (sv (if (>= v 128) (- v 256) v)))
         (list* :continue (cons :i32 (i32-val sv)) (cdr stack))))
      (:i32.extend16_s
       (let* ((v (logand (tv-raw (car stack)) #xFFFF))
              (sv (if (>= v 32768) (- v 65536) v)))
         (list* :continue (cons :i32 (i32-val sv)) (cdr stack))))
      (:i64.extend8_s
       (let* ((v (logand (tv-raw (car stack)) #xFF))
              (sv (if (>= v 128) (- v 256) v)))
         (list* :continue (cons :i64 (i64-val sv)) (cdr stack))))
      (:i64.extend16_s
       (let* ((v (logand (tv-raw (car stack)) #xFFFF))
              (sv (if (>= v 32768) (- v 65536) v)))
         (list* :continue (cons :i64 (i64-val sv)) (cdr stack))))
      (:i64.extend32_s
       (let* ((v (logand (tv-raw (car stack)) #xFFFFFFFF))
              (sv (if (>= v #x80000000) (- v #x100000000) v)))
         (list* :continue (cons :i64 (i64-val sv)) (cdr stack))))

      ;; Float<->Int conversions
      (:i32.trunc_f32_s (execute-trunc-f-to-i :f32 :i32 t stack))
      (:i32.trunc_f32_u (execute-trunc-f-to-i :f32 :i32 nil stack))
      (:i32.trunc_f64_s (execute-trunc-f-to-i :f64 :i32 t stack))
      (:i32.trunc_f64_u (execute-trunc-f-to-i :f64 :i32 nil stack))
      (:i64.trunc_f32_s (execute-trunc-f-to-i :f32 :i64 t stack))
      (:i64.trunc_f32_u (execute-trunc-f-to-i :f32 :i64 nil stack))
      (:i64.trunc_f64_s (execute-trunc-f-to-i :f64 :i64 t stack))
      (:i64.trunc_f64_u (execute-trunc-f-to-i :f64 :i64 nil stack))

      ;; Saturating truncation
      (:i32.trunc_sat_f32_s (execute-trunc-sat :f32 :i32 t stack))
      (:i32.trunc_sat_f32_u (execute-trunc-sat :f32 :i32 nil stack))
      (:i32.trunc_sat_f64_s (execute-trunc-sat :f64 :i32 t stack))
      (:i32.trunc_sat_f64_u (execute-trunc-sat :f64 :i32 nil stack))
      (:i64.trunc_sat_f32_s (execute-trunc-sat :f32 :i64 t stack))
      (:i64.trunc_sat_f32_u (execute-trunc-sat :f32 :i64 nil stack))
      (:i64.trunc_sat_f64_s (execute-trunc-sat :f64 :i64 t stack))
      (:i64.trunc_sat_f64_u (execute-trunc-sat :f64 :i64 nil stack))

      (:f32.convert_i32_s (execute-convert-i-to-f :i32 :f32 t stack))
      (:f32.convert_i32_u (execute-convert-i-to-f :i32 :f32 nil stack))
      (:f32.convert_i64_s (execute-convert-i-to-f :i64 :f32 t stack))
      (:f32.convert_i64_u (execute-convert-i-to-f :i64 :f32 nil stack))
      (:f64.convert_i32_s (execute-convert-i-to-f :i32 :f64 t stack))
      (:f64.convert_i32_u (execute-convert-i-to-f :i32 :f64 nil stack))
      (:f64.convert_i64_s (execute-convert-i-to-f :i64 :f64 t stack))
      (:f64.convert_i64_u (execute-convert-i-to-f :i64 :f64 nil stack))

      (:f32.demote_f64
       (let* ((bits (tv-raw (car stack)))
              (f (f64-bits-to-float bits))
              (result (if (integerp f)
                          ;; NaN/Inf
                          (cond ((f64-nan-p bits) +f32-canonical-nan+)
                                ((logbitp 63 bits) (logior +f32-sign-bit+ +f32-exponent-mask+))
                                (t +f32-exponent-mask+))
                          (float-to-f32-bits (coerce f 'single-float)))))
         (list* :continue (cons :f32 result) (cdr stack))))

      (:f64.promote_f32
       (let* ((bits (tv-raw (car stack)))
              (f (f32-bits-to-float bits))
              (result (if (integerp f)
                          ;; NaN/Inf
                          (cond ((f32-nan-p bits) +f64-canonical-nan+)
                                ((logbitp 31 bits) (logior +f64-sign-bit+ +f64-exponent-mask+))
                                (t +f64-exponent-mask+))
                          (float-to-f64-bits (coerce f 'double-float)))))
         (list* :continue (cons :f64 result) (cdr stack))))

      ;; Reinterpretations
      (:i32.reinterpret_f32
       (list* :continue (cons :i32 (tv-raw (car stack))) (cdr stack)))
      (:i64.reinterpret_f64
       (list* :continue (cons :i64 (tv-raw (car stack))) (cdr stack)))
      (:f32.reinterpret_i32
       (list* :continue (cons :f32 (logand (tv-raw (car stack)) +i32-mask+)) (cdr stack)))
      (:f64.reinterpret_i64
       (list* :continue (cons :f64 (logand (tv-raw (car stack)) +i64-mask+)) (cdr stack)))

      ;; Reference instructions
      (:ref.is_null
       (let ((v (tv-raw (car stack))))
         (list* :continue (cons :i32 (if (null v) 1 0)) (cdr stack))))

      ;; Bulk memory
      (:memory.copy (execute-memory-copy stack frame))
      (:memory.fill (execute-memory-fill stack frame))

      (otherwise
       (trap (format nil "unimplemented instruction: ~S" name))))))

;;; ============================================================
;;; Index Operations (local, global, call, br, etc.)
;;; ============================================================

(defun execute-idx-op (instr stack frame)
  "Execute an instruction with a single index immediate."
  (let ((name (wasm-idx-op-name instr))
        (idx (wasm-idx-op-index instr)))
    (case name
      (:local.get
       (list* :continue (aref (wasm-frame-locals frame) idx) stack))
      (:local.set
       (setf (aref (wasm-frame-locals frame) idx) (car stack))
       (list* :continue (cdr stack)))
      (:local.tee
       (setf (aref (wasm-frame-locals frame) idx) (car stack))
       (list* :continue stack))
      (:global.get
       (let ((gi (module-instance-get-global
                  (wasm-frame-module-instance frame) idx)))
         (list* :continue (global-get gi) stack)))
      (:global.set
       (let ((gi (module-instance-get-global
                  (wasm-frame-module-instance frame) idx)))
         (global-set gi (car stack))
         (list* :continue (cdr stack))))
      (:call
       (execute-call idx stack frame))
      (:br
       (list* :branch idx stack))
      (:br_if
       (let* ((cond-val (tv-raw (car stack)))
              (rest (cdr stack)))
         (if (not (zerop cond-val))
             (list* :branch idx rest)
             (list* :continue rest))))
      (:ref.null
       ;; idx here is the heap type encoding
       (let ((reftype (cond ((= idx #x70) :funcref)
                            ((= idx #x6F) :externref)
                            (t :funcref))))
         (list* :continue (cons reftype nil) stack)))
      (:ref.func
       (let ((fi (module-instance-get-func
                  (wasm-frame-module-instance frame) idx)))
         (list* :continue (cons :funcref fi) stack)))
      (:table.get
       (let* ((ti (module-instance-get-table
                   (wasm-frame-module-instance frame) idx))
              (table-idx (tv-raw (car stack)))
              (val (table-get ti table-idx))
              (reftype (wasm-tabletype-reftype (wasm-table-instance-type ti))))
         (list* :continue
                (cond
                  ((null val) (cons reftype nil))
                  ((and (consp val) (keywordp (car val))) val)
                  ((wasm-func-instance-p val) (cons :funcref val))
                  (t (cons :externref val)))
                (cdr stack))))
      (:table.set
       (let* ((ti (module-instance-get-table
                   (wasm-frame-module-instance frame) idx))
              (val (car stack))
              (table-idx (tv-raw (cadr stack))))
         (table-set ti table-idx val)
         (list* :continue (cddr stack))))
      ;; data.drop / elem.drop
      (:data.drop
       (let ((mi (wasm-frame-module-instance frame)))
         (setf (nth idx (wasm-module-instance-data-segments mi)) nil))
       (list* :continue stack))
      (:elem.drop
       (let ((mi (wasm-frame-module-instance frame)))
         (setf (nth idx (wasm-module-instance-elem-segments mi)) nil))
       (list* :continue stack))
      ;; memory.init: [d:i32 s:i32 n:i32] → []  (n=TOS)
      (:memory.init
       (let* ((mi (wasm-frame-module-instance frame))
              (mem (get-memory frame))
              (n (tv-raw (car stack)))
              (s (tv-raw (cadr stack)))
              (d (tv-raw (caddr stack)))
              (data-bytes (nth idx (wasm-module-instance-data-segments mi))))
         (if (null data-bytes)
             ;; Dropped segment: only n=0 s=0 is valid
             (if (and (zerop n) (zerop s))
                 (list* :continue (cdddr stack))
                 (trap "out of bounds memory access"))
             (progn
               (memory-init mem d data-bytes s n)
               (list* :continue (cdddr stack))))))
      ;; table.size: [] → [size:i32]
      (:table.size
       (let ((ti (module-instance-get-table
                  (wasm-frame-module-instance frame) idx)))
         (list* :continue (cons :i32 (table-size ti)) stack)))
      ;; table.grow: [val:ref n:i32] → [old_size:i32]  (n=TOS)
      (:table.grow
       (let* ((ti (module-instance-get-table
                   (wasm-frame-module-instance frame) idx))
              (n (tv-raw (car stack)))
              (val (cadr stack))
              (result (table-grow ti n val)))
         (list* :continue (cons :i32 (if (= result -1) (i32-val -1) result))
                (cddr stack))))
      ;; table.fill: [i:i32 val:ref n:i32] → []  (n=TOS)
      (:table.fill
       (let* ((ti (module-instance-get-table
                   (wasm-frame-module-instance frame) idx))
              (n (tv-raw (car stack)))
              (val (cadr stack))
              (dest (tv-raw (caddr stack))))
         (table-fill ti dest val n)
         (list* :continue (cdddr stack))))
      (otherwise
       (trap (format nil "unimplemented idx-op: ~S" name))))))

;;; ============================================================
;;; Dual-Index Operations (table.copy, table.init)
;;; ============================================================

(defun execute-dual-idx-op (instr stack frame)
  "Execute an instruction with two index immediates."
  (let ((name (wasm-dual-idx-op-name instr))
        (idx1 (wasm-dual-idx-op-index1 instr))
        (idx2 (wasm-dual-idx-op-index2 instr)))
    (case name
      ;; table.copy: idx1=dst-table, idx2=src-table  [d:i32 s:i32 n:i32] → []
      (:table.copy
       (let* ((mi (wasm-frame-module-instance frame))
              (ti-dst (module-instance-get-table mi idx1))
              (ti-src (module-instance-get-table mi idx2))
              (n (tv-raw (car stack)))
              (s (tv-raw (cadr stack)))
              (d (tv-raw (caddr stack))))
         (table-copy ti-dst ti-src d s n)
         (list* :continue (cdddr stack))))
      ;; table.init: idx1=elem-seg, idx2=table  [d:i32 s:i32 n:i32] → []
      (:table.init
       (let* ((mi (wasm-frame-module-instance frame))
              (ti (module-instance-get-table mi idx2))
              (n (tv-raw (car stack)))
              (s (tv-raw (cadr stack)))
              (d (tv-raw (caddr stack)))
              (elem-seg (nth idx1 (wasm-module-instance-elem-segments mi))))
         (if (null elem-seg)
             ;; Dropped segment: only n=0 s=0 is valid
             (if (and (zerop n) (zerop s))
                 (list* :continue (cdddr stack))
                 (trap "out of bounds table access"))
             (progn
               ;; Bounds check
               (when (> (+ s n) (length elem-seg))
                 (trap "out of bounds table access"))
               (when (> (+ d n) (table-size ti))
                 (trap "out of bounds table access"))
               ;; Copy pre-resolved tagged values from elem segment to table
               (let ((elems (wasm-table-instance-elements ti)))
                 (loop for i from 0 below n
                       for value = (nth (+ s i) elem-seg)
                       do (setf (aref elems (+ d i)) value)))
               (list* :continue (cdddr stack))))))
      (otherwise
       (trap (format nil "unimplemented dual-idx-op: ~S" name))))))

;;; ============================================================
;;; Call
;;; ============================================================

(defun execute-call (func-idx stack frame)
  "Execute a call instruction."
  (let* ((mi (wasm-frame-module-instance frame))
         (fi (module-instance-get-func mi func-idx))
         (ftype (wasm-func-instance-type fi))
         (num-params (length (wasm-functype-params ftype)))
         ;; Pop arguments from stack (they're in reverse order on stack)
         (args (reverse (subseq stack 0 num-params)))
         (rest (nthcdr num-params stack))
         (results (invoke-function fi args)))
    (list* :continue (append (reverse results) rest))))

;;; ============================================================
;;; Call Indirect
;;; ============================================================

(defun execute-call-indirect (instr stack frame)
  "Execute a call_indirect instruction."
  (let* ((type-idx (wasm-call-indirect-type-index instr))
         (table-idx (wasm-call-indirect-table-index instr))
         (mi (wasm-frame-module-instance frame))
         ;; Pop table index from stack
         (elem-idx (tv-raw (car stack)))
         (rest (cdr stack))
         ;; Look up in table
         (table (module-instance-get-table mi table-idx))
         (raw-val (table-get table elem-idx))
         ;; Unwrap tagged values
         (fi (cond
               ((null raw-val) nil)
               ((wasm-func-instance-p raw-val) raw-val)
               ((and (consp raw-val) (keywordp (car raw-val))) (cdr raw-val))
               (t raw-val))))
    (unless fi
      (trap "uninitialized element"))
    (unless (wasm-func-instance-p fi)
      (trap "indirect call type mismatch"))
    ;; Type check
    (let* ((expected-type (nth type-idx (wasm-module-instance-types mi)))
           (actual-type (wasm-func-instance-type fi)))
      (unless (and (equal (wasm-functype-params expected-type)
                          (wasm-functype-params actual-type))
                   (equal (wasm-functype-results expected-type)
                          (wasm-functype-results actual-type)))
        (trap "indirect call type mismatch")))
    ;; Call
    (let* ((ftype (wasm-func-instance-type fi))
           (num-params (length (wasm-functype-params ftype)))
           (args (reverse (subseq rest 0 num-params)))
           (rest2 (nthcdr num-params rest))
           (results (invoke-function fi args)))
      (list* :continue (append (reverse results) rest2)))))

;;; ============================================================
;;; Block / Loop / If
;;; ============================================================

(defun block-arity (blocktype types)
  "Return the number of results for a block."
  (cond
    ((null blocktype) 0)
    ((keywordp blocktype) 1)
    ((integerp blocktype)
     (let ((ft (nth blocktype types)))
       (length (wasm-functype-results ft))))
    (t 0)))

(defun block-param-arity (blocktype types)
  "Return the number of params for a block."
  (cond
    ((null blocktype) 0)
    ((keywordp blocktype) 0)
    ((integerp blocktype)
     (let ((ft (nth blocktype types)))
       (length (wasm-functype-params ft))))
    (t 0)))

(defun execute-block (instr stack frame)
  "Execute a block or loop instruction."
  (let* ((name (wasm-block-name instr))
         (blocktype (wasm-block-blocktype instr))
         (body (wasm-block-body instr))
         (mi (wasm-frame-module-instance frame))
         (types (wasm-module-instance-types mi))
         (arity (block-arity blocktype types))
         (param-arity (block-param-arity blocktype types)))
    (ecase name
      (:block
       (execute-block-body body stack frame arity param-arity))
      (:loop
       (execute-loop-body body stack frame arity param-arity)))))

(defun execute-block-body (body stack frame arity param-arity)
  "Execute a block body. Branch 0 exits the block."
  (let* ((params (reverse (subseq stack 0 param-arity)))
         (outer-stack (nthcdr param-arity stack))
         (inner-stack (reverse params))
         (result (execute-body body inner-stack frame)))
    (ecase (car result)
      (:continue
       ;; Take arity values from result stack
       (let ((vals (subseq (cdr result) 0 (min arity (length (cdr result))))))
         (list* :continue (append vals outer-stack))))
      (:branch
       (let ((depth (cadr result))
             (vals (cddr result)))
         (if (zerop depth)
             ;; Branch 0: exit block with values
             (let ((out-vals (subseq vals 0 (min arity (length vals)))))
               (list* :continue (append out-vals outer-stack)))
             ;; Propagate to outer block
             (list* :branch (1- depth) vals))))
      (:return result))))

(defun execute-loop-body (body stack frame arity param-arity)
  "Execute a loop body. Branch 0 re-enters the loop."
  (let* ((params (reverse (subseq stack 0 param-arity)))
         (outer-stack (nthcdr param-arity stack)))
    (loop
      (let* ((inner-stack (reverse params))
             (result (execute-body body inner-stack frame)))
        (ecase (car result)
          (:continue
           ;; Normal exit — take arity results
           (let ((vals (subseq (cdr result) 0 (min arity (length (cdr result))))))
             (return (list* :continue (append vals outer-stack)))))
          (:branch
           (let ((depth (cadr result))
                 (vals (cddr result)))
             (if (zerop depth)
                 ;; Branch 0: re-enter loop with branch values as params
                 (setf params (reverse (subseq vals 0 (min param-arity (length vals)))))
                 ;; Propagate to outer
                 (return (list* :branch (1- depth) vals)))))
          (:return (return result)))))))

(defun execute-if-instr (instr stack frame)
  "Execute an if instruction."
  (let* ((blocktype (wasm-if-blocktype instr))
         (mi (wasm-frame-module-instance frame))
         (types (wasm-module-instance-types mi))
         (arity (block-arity blocktype types))
         (param-arity (block-param-arity blocktype types))
         (cond-val (tv-raw (car stack)))
         (rest (cdr stack)))
    (let ((body (if (not (zerop cond-val))
                    (wasm-if-then-body instr)
                    (wasm-if-else-body instr))))
      (if body
          (execute-block-body body rest frame arity param-arity)
          ;; No body, just pass through
          (list* :continue rest)))))

;;; ============================================================
;;; br_table
;;; ============================================================

(defun execute-br-table (instr stack frame)
  "Execute a br_table instruction."
  (declare (ignore frame))
  (let* ((idx (tv-raw (car stack)))
         (rest (cdr stack))
         (targets (wasm-br-table-targets instr))
         (default (wasm-br-table-default instr))
         (label (if (< idx (length targets))
                    (nth idx targets)
                    default)))
    (list* :branch label rest)))

;;; ============================================================
;;; Select
;;; ============================================================

(defun execute-select (stack)
  "Execute a select instruction."
  (let* ((cond-val (tv-raw (car stack)))
         (val2 (cadr stack))
         (val1 (caddr stack))
         (rest (cdddr stack)))
    (list* :continue
           (if (not (zerop cond-val)) val1 val2)
           rest)))

;;; ============================================================
;;; Memory Operations
;;; ============================================================

(defun get-memory (frame &optional (idx 0))
  "Get the memory instance for the current module."
  (module-instance-get-memory (wasm-frame-module-instance frame) idx))

(defun execute-memop (instr stack frame)
  "Execute a memory load/store instruction."
  (let ((name (wasm-memop-name instr))
        (offset (wasm-memop-offset instr))
        (mem (get-memory frame)))
    (case name
      ;; Loads
      (:i32.load
       (let ((addr (+ (tv-raw (car stack)) offset)))
         (list* :continue (cons :i32 (memory-load-u32 mem addr)) (cdr stack))))
      (:i64.load
       (let ((addr (+ (tv-raw (car stack)) offset)))
         (list* :continue (cons :i64 (memory-load-u64 mem addr)) (cdr stack))))
      (:f32.load
       (let ((addr (+ (tv-raw (car stack)) offset)))
         (list* :continue (cons :f32 (memory-load-u32 mem addr)) (cdr stack))))
      (:f64.load
       (let ((addr (+ (tv-raw (car stack)) offset)))
         (list* :continue (cons :f64 (memory-load-u64 mem addr)) (cdr stack))))
      (:i32.load8_s
       (let ((addr (+ (tv-raw (car stack)) offset)))
         (list* :continue (cons :i32 (i32-val (memory-load-s8 mem addr))) (cdr stack))))
      (:i32.load8_u
       (let ((addr (+ (tv-raw (car stack)) offset)))
         (list* :continue (cons :i32 (memory-load-u8 mem addr)) (cdr stack))))
      (:i32.load16_s
       (let ((addr (+ (tv-raw (car stack)) offset)))
         (list* :continue (cons :i32 (i32-val (memory-load-s16 mem addr))) (cdr stack))))
      (:i32.load16_u
       (let ((addr (+ (tv-raw (car stack)) offset)))
         (list* :continue (cons :i32 (memory-load-u16 mem addr)) (cdr stack))))
      (:i64.load8_s
       (let ((addr (+ (tv-raw (car stack)) offset)))
         (list* :continue (cons :i64 (i64-val (memory-load-s8 mem addr))) (cdr stack))))
      (:i64.load8_u
       (let ((addr (+ (tv-raw (car stack)) offset)))
         (list* :continue (cons :i64 (memory-load-u8 mem addr)) (cdr stack))))
      (:i64.load16_s
       (let ((addr (+ (tv-raw (car stack)) offset)))
         (list* :continue (cons :i64 (i64-val (memory-load-s16 mem addr))) (cdr stack))))
      (:i64.load16_u
       (let ((addr (+ (tv-raw (car stack)) offset)))
         (list* :continue (cons :i64 (memory-load-u16 mem addr)) (cdr stack))))
      (:i64.load32_s
       (let ((addr (+ (tv-raw (car stack)) offset)))
         (list* :continue (cons :i64 (i64-val (memory-load-s32 mem addr))) (cdr stack))))
      (:i64.load32_u
       (let ((addr (+ (tv-raw (car stack)) offset)))
         (list* :continue (cons :i64 (memory-load-u32 mem addr)) (cdr stack))))

      ;; Stores
      (:i32.store
       (let ((value (tv-raw (car stack)))
             (addr (+ (tv-raw (cadr stack)) offset)))
         (memory-store-u32 mem addr value)
         (list* :continue (cddr stack))))
      (:i64.store
       (let ((value (tv-raw (car stack)))
             (addr (+ (tv-raw (cadr stack)) offset)))
         (memory-store-u64 mem addr value)
         (list* :continue (cddr stack))))
      (:f32.store
       (let ((value (tv-raw (car stack)))
             (addr (+ (tv-raw (cadr stack)) offset)))
         (memory-store-u32 mem addr value)
         (list* :continue (cddr stack))))
      (:f64.store
       (let ((value (tv-raw (car stack)))
             (addr (+ (tv-raw (cadr stack)) offset)))
         (memory-store-u64 mem addr value)
         (list* :continue (cddr stack))))
      (:i32.store8
       (let ((value (tv-raw (car stack)))
             (addr (+ (tv-raw (cadr stack)) offset)))
         (memory-store-u8 mem addr value)
         (list* :continue (cddr stack))))
      (:i32.store16
       (let ((value (tv-raw (car stack)))
             (addr (+ (tv-raw (cadr stack)) offset)))
         (memory-store-u16 mem addr value)
         (list* :continue (cddr stack))))
      (:i64.store8
       (let ((value (tv-raw (car stack)))
             (addr (+ (tv-raw (cadr stack)) offset)))
         (memory-store-u8 mem addr value)
         (list* :continue (cddr stack))))
      (:i64.store16
       (let ((value (tv-raw (car stack)))
             (addr (+ (tv-raw (cadr stack)) offset)))
         (memory-store-u16 mem addr value)
         (list* :continue (cddr stack))))
      (:i64.store32
       (let ((value (tv-raw (car stack)))
             (addr (+ (tv-raw (cadr stack)) offset)))
         (memory-store-u32 mem addr value)
         (list* :continue (cddr stack))))

      (otherwise
       (trap (format nil "unimplemented memop: ~S" name))))))

(defun execute-memory-size (stack frame)
  "Execute memory.size."
  (let ((mem (get-memory frame)))
    (list* :continue (cons :i32 (memory-size mem)) stack)))

(defun execute-memory-grow (stack frame)
  "Execute memory.grow."
  (let* ((mem (get-memory frame))
         (delta (tv-raw (car stack)))
         (result (memory-grow mem delta)))
    (list* :continue (cons :i32 (if (= result -1) (i32-val -1) result))
           (cdr stack))))

(defun execute-memory-copy (stack frame)
  "Execute memory.copy."
  (let* ((mem (get-memory frame))
         (n (tv-raw (car stack)))
         (s (tv-raw (cadr stack)))
         (d (tv-raw (caddr stack))))
    (memory-copy mem d s n)
    (list* :continue (cdddr stack))))

(defun execute-memory-fill (stack frame)
  "Execute memory.fill."
  (let* ((mem (get-memory frame))
         (n (tv-raw (car stack)))
         (val (tv-raw (cadr stack)))
         (d (tv-raw (caddr stack))))
    (memory-fill mem d val n)
    (list* :continue (cdddr stack))))

;;; ============================================================
;;; Integer Arithmetic Helpers
;;; ============================================================

(defun i32-binop (op stack)
  (let ((b (tv-raw (car stack)))
        (a (tv-raw (cadr stack))))
    (list* :continue (cons :i32 (i32-val (funcall op a b))) (cddr stack))))

(defun i64-binop (op stack)
  (let ((b (tv-raw (car stack)))
        (a (tv-raw (cadr stack))))
    (list* :continue (cons :i64 (i64-val (funcall op a b))) (cddr stack))))

(defun i32-div-s (stack)
  (let ((b (i32-signed (tv-raw (car stack))))
        (a (i32-signed (tv-raw (cadr stack)))))
    (when (zerop b) (trap "integer divide by zero"))
    (when (and (= a (- #x80000000)) (= b -1))
      (trap "integer overflow"))
    (list* :continue (cons :i32 (i32-val (truncate a b))) (cddr stack))))

(defun i32-div-u (stack)
  (let ((b (tv-raw (car stack)))
        (a (tv-raw (cadr stack))))
    (when (zerop b) (trap "integer divide by zero"))
    (list* :continue (cons :i32 (i32-val (truncate a b))) (cddr stack))))

(defun i32-rem-s (stack)
  (let ((b (i32-signed (tv-raw (car stack))))
        (a (i32-signed (tv-raw (cadr stack)))))
    (when (zerop b) (trap "integer divide by zero"))
    (if (and (= a (- #x80000000)) (= b -1))
        (list* :continue (cons :i32 0) (cddr stack))
        (list* :continue (cons :i32 (i32-val (rem a b))) (cddr stack)))))

(defun i32-rem-u (stack)
  (let ((b (tv-raw (car stack)))
        (a (tv-raw (cadr stack))))
    (when (zerop b) (trap "integer divide by zero"))
    (list* :continue (cons :i32 (i32-val (rem a b))) (cddr stack))))

(defun i64-div-s (stack)
  (let ((b (i64-signed (tv-raw (car stack))))
        (a (i64-signed (tv-raw (cadr stack)))))
    (when (zerop b) (trap "integer divide by zero"))
    (when (and (= a (- #x8000000000000000)) (= b -1))
      (trap "integer overflow"))
    (list* :continue (cons :i64 (i64-val (truncate a b))) (cddr stack))))

(defun i64-div-u (stack)
  (let ((b (tv-raw (car stack)))
        (a (tv-raw (cadr stack))))
    (when (zerop b) (trap "integer divide by zero"))
    (list* :continue (cons :i64 (i64-val (truncate a b))) (cddr stack))))

(defun i64-rem-s (stack)
  (let ((b (i64-signed (tv-raw (car stack))))
        (a (i64-signed (tv-raw (cadr stack)))))
    (when (zerop b) (trap "integer divide by zero"))
    (if (and (= a (- #x8000000000000000)) (= b -1))
        (list* :continue (cons :i64 0) (cddr stack))
        (list* :continue (cons :i64 (i64-val (rem a b))) (cddr stack)))))

(defun i64-rem-u (stack)
  (let ((b (tv-raw (car stack)))
        (a (tv-raw (cadr stack))))
    (when (zerop b) (trap "integer divide by zero"))
    (list* :continue (cons :i64 (i64-val (rem a b))) (cddr stack))))

;;; Shifts
(defun i32-shl (stack)
  (let ((b (logand (tv-raw (car stack)) 31))
        (a (tv-raw (cadr stack))))
    (list* :continue (cons :i32 (i32-val (ash a b))) (cddr stack))))

(defun i32-shr-u (stack)
  (let ((b (logand (tv-raw (car stack)) 31))
        (a (tv-raw (cadr stack))))
    (list* :continue (cons :i32 (i32-val (ash a (- b)))) (cddr stack))))

(defun i32-shr-s (stack)
  (let ((b (logand (tv-raw (car stack)) 31))
        (a (i32-signed (tv-raw (cadr stack)))))
    (list* :continue (cons :i32 (i32-val (ash a (- b)))) (cddr stack))))

(defun i64-shl (stack)
  (let ((b (logand (tv-raw (car stack)) 63))
        (a (tv-raw (cadr stack))))
    (list* :continue (cons :i64 (i64-val (ash a b))) (cddr stack))))

(defun i64-shr-u (stack)
  (let ((b (logand (tv-raw (car stack)) 63))
        (a (tv-raw (cadr stack))))
    (list* :continue (cons :i64 (i64-val (ash a (- b)))) (cddr stack))))

(defun i64-shr-s (stack)
  (let ((b (logand (tv-raw (car stack)) 63))
        (a (i64-signed (tv-raw (cadr stack)))))
    (list* :continue (cons :i64 (i64-val (ash a (- b)))) (cddr stack))))

;;; Rotations
(defun i32-rotl (stack)
  (let ((b (logand (tv-raw (car stack)) 31))
        (a (tv-raw (cadr stack))))
    (list* :continue
           (cons :i32 (i32-val (logior (ash a b) (ash a (- b 32)))))
           (cddr stack))))

(defun i32-rotr (stack)
  (let ((b (logand (tv-raw (car stack)) 31))
        (a (tv-raw (cadr stack))))
    (list* :continue
           (cons :i32 (i32-val (logior (ash a (- b)) (ash a (- 32 b)))))
           (cddr stack))))

(defun i64-rotl (stack)
  (let ((b (logand (tv-raw (car stack)) 63))
        (a (tv-raw (cadr stack))))
    (list* :continue
           (cons :i64 (i64-val (logior (ash a b) (ash a (- b 64)))))
           (cddr stack))))

(defun i64-rotr (stack)
  (let ((b (logand (tv-raw (car stack)) 63))
        (a (tv-raw (cadr stack))))
    (list* :continue
           (cons :i64 (i64-val (logior (ash a (- b)) (ash a (- 64 b)))))
           (cddr stack))))

;;; CLZ / CTZ / POPCNT
(defun count-leading-zeros (val bits)
  (loop for i from (1- bits) downto 0
        when (logbitp i val) return (- (1- bits) i)
        finally (return bits)))

(defun count-trailing-zeros (val bits)
  (if (zerop val) bits
      (loop for i from 0 below bits
            when (logbitp i val) return i)))

(defun pop-count (val)
  (logcount val))

(defun i32-unop-clz (stack)
  (list* :continue (cons :i32 (count-leading-zeros (tv-raw (car stack)) 32)) (cdr stack)))
(defun i32-unop-ctz (stack)
  (list* :continue (cons :i32 (count-trailing-zeros (tv-raw (car stack)) 32)) (cdr stack)))
(defun i32-unop-popcnt (stack)
  (list* :continue (cons :i32 (pop-count (tv-raw (car stack)))) (cdr stack)))

(defun i64-unop-clz (stack)
  (list* :continue (cons :i64 (count-leading-zeros (tv-raw (car stack)) 64)) (cdr stack)))
(defun i64-unop-ctz (stack)
  (list* :continue (cons :i64 (count-trailing-zeros (tv-raw (car stack)) 64)) (cdr stack)))
(defun i64-unop-popcnt (stack)
  (list* :continue (cons :i64 (pop-count (tv-raw (car stack)))) (cdr stack)))

;;; Comparison helpers
(defun i32-cmpop (op stack)
  (let ((b (tv-raw (car stack)))
        (a (tv-raw (cadr stack))))
    (list* :continue (cons :i32 (if (funcall op a b) 1 0)) (cddr stack))))

(defun i32-cmpop-s (op stack)
  (let ((b (i32-signed (tv-raw (car stack))))
        (a (i32-signed (tv-raw (cadr stack)))))
    (list* :continue (cons :i32 (if (funcall op a b) 1 0)) (cddr stack))))

(defun i64-cmpop (op stack)
  (let ((b (tv-raw (car stack)))
        (a (tv-raw (cadr stack))))
    (list* :continue (cons :i32 (if (funcall op a b) 1 0)) (cddr stack))))

(defun i64-cmpop-s (op stack)
  (let ((b (i64-signed (tv-raw (car stack))))
        (a (i64-signed (tv-raw (cadr stack)))))
    (list* :continue (cons :i32 (if (funcall op a b) 1 0)) (cddr stack))))

;;; ============================================================
;;; Float Operations (f32)
;;; ============================================================

(defun f32-to-cl (bits)
  "Convert f32 bit pattern to CL float. Returns integer for NaN/Inf."
  (f32-bits-to-float bits))

(defun cl-to-f32 (val)
  "Convert CL float to f32 bit pattern."
  (float-to-f32-bits val))

(defun f32-unop (op stack)
  (let ((result (funcall op (tv-raw (car stack)))))
    (list* :continue (cons :f32 result) (cdr stack))))

(defun f32-binop (op stack)
  (let ((b (tv-raw (car stack)))
        (a (tv-raw (cadr stack))))
    (list* :continue (cons :f32 (funcall op a b)) (cddr stack))))

(defun f32-cmpop (op stack)
  (let ((b (tv-raw (car stack)))
        (a (tv-raw (cadr stack))))
    (list* :continue (cons :i32 (if (funcall op a b) 1 0)) (cddr stack))))

;; f32 arithmetic operations on bit patterns
(defun f32-arithmetic (op a-bits b-bits)
  "Perform f32 arithmetic (+, -, *) with proper IEEE 754 infinity handling."
  (let ((a (f32-to-cl a-bits))
        (b (f32-to-cl b-bits)))
    (cond
      ;; NaN propagation
      ((and (integerp a) (f32-nan-p a-bits)) +f32-canonical-nan+)
      ((and (integerp b) (f32-nan-p b-bits)) +f32-canonical-nan+)
      ;; At least one infinity (NaN already handled)
      ((or (integerp a) (integerp b))
       (let ((a-inf (and (integerp a) (f32-inf-p a-bits)))
             (b-inf (and (integerp b) (f32-inf-p b-bits)))
             (a-neg (logbitp 31 a-bits))
             (b-neg (logbitp 31 b-bits)))
         (cond
           ;; Addition
           ((eq op #'+)
            (cond ((and a-inf b-inf)
                   (if (eq a-neg b-neg) a-bits +f32-canonical-nan+))
                  (a-inf a-bits)
                  (t b-bits)))
           ;; Subtraction
           ((eq op #'-)
            (cond ((and a-inf b-inf)
                   (if (eq a-neg b-neg) +f32-canonical-nan+ a-bits))
                  (a-inf a-bits)
                  (t (logxor b-bits +f32-sign-bit+))))
           ;; Multiplication
           ((eq op #'*)
            (let ((result-sign (if (eq a-neg b-neg) 0 +f32-sign-bit+)))
              (cond
                ((and a-inf (not (integerp b)) (zerop b)) +f32-canonical-nan+)
                ((and b-inf (not (integerp a)) (zerop a)) +f32-canonical-nan+)
                (t (logior result-sign +f32-exponent-mask+)))))
           (t (error "unsupported op for f32-arithmetic")))))
      ;; Both finite
      (t (handler-case (cl-to-f32 (funcall op a b))
           (floating-point-overflow ()
             (let ((result-sign
                     (if (eq op #'*)
                         (logxor (logand a-bits +f32-sign-bit+)
                                 (logand b-bits +f32-sign-bit+))
                         (logand a-bits +f32-sign-bit+))))
               (logior result-sign +f32-exponent-mask+)))
           (arithmetic-error () +f32-canonical-nan+))))))

(defun f32-add-op (a b) (f32-arithmetic #'+ a b))
(defun f32-sub-op (a b) (f32-arithmetic #'- a b))
(defun f32-mul-op (a b) (f32-arithmetic #'* a b))
(defun f32-div-op (a-bits b-bits)
  (let ((a (f32-to-cl a-bits)) (b (f32-to-cl b-bits))
        (result-sign (logxor (logand a-bits +f32-sign-bit+)
                             (logand b-bits +f32-sign-bit+))))
    (cond
      ;; NaN propagation
      ((and (integerp a) (f32-nan-p a-bits)) +f32-canonical-nan+)
      ((and (integerp b) (f32-nan-p b-bits)) +f32-canonical-nan+)
      ;; inf / inf = NaN
      ((and (integerp a) (f32-inf-p a-bits)
            (integerp b) (f32-inf-p b-bits))
       +f32-canonical-nan+)
      ;; inf / anything = ±inf
      ((and (integerp a) (f32-inf-p a-bits))
       (logior result-sign +f32-exponent-mask+))
      ;; anything / inf = ±0
      ((and (integerp b) (f32-inf-p b-bits))
       result-sign)
      ;; x / 0
      ((and (not (integerp b)) (zerop b))
       (if (and (not (integerp a)) (zerop a))
           +f32-canonical-nan+
           (logior result-sign +f32-exponent-mask+)))
      ;; Both finite, non-zero
      (t (handler-case (cl-to-f32 (/ a b))
           (floating-point-overflow ()
             (logior result-sign +f32-exponent-mask+))
           (arithmetic-error () +f32-canonical-nan+))))))

(defun f32-abs-op (bits) (logand bits (lognot +f32-sign-bit+)))
(defun f32-neg-op (bits) (logxor bits +f32-sign-bit+))

(defun f32-ceil-op (bits)
  (let ((f (f32-to-cl bits)))
    (if (integerp f) bits (cl-to-f32 (fceiling f)))))
(defun f32-floor-op (bits)
  (let ((f (f32-to-cl bits)))
    (if (integerp f) bits (cl-to-f32 (ffloor f)))))
(defun f32-trunc-op (bits)
  (let ((f (f32-to-cl bits)))
    (if (integerp f) bits (cl-to-f32 (ftruncate f)))))
(defun f32-nearest-op (bits)
  (let ((f (f32-to-cl bits)))
    (if (integerp f) bits (cl-to-f32 (fround f)))))
(defun f32-sqrt-op (bits)
  (let ((f (f32-to-cl bits)))
    (cond ((integerp f)
           (cond ((f32-nan-p bits) +f32-canonical-nan+)
                 ((logbitp 31 bits) +f32-canonical-nan+) ; sqrt(-inf) = NaN
                 (t bits))) ; sqrt(+inf) = +inf
          ((minusp f) +f32-canonical-nan+)
          (t (cl-to-f32 (sqrt f))))))

(defun f32-min-op (a b)
  (let ((av (f32-to-cl a)) (bv (f32-to-cl b)))
    (cond ((or (and (integerp av) (f32-nan-p a))
               (and (integerp bv) (f32-nan-p b)))
           +f32-canonical-nan+)
          ((and (not (integerp av)) (not (integerp bv)))
           (cond ((and (zerop av) (zerop bv))
                  (if (or (logbitp 31 a) (logbitp 31 b))
                      (logior +f32-sign-bit+ 0)
                      0))
                 ((< av bv) a)
                 (t b)))
          (t (if (and (integerp av) (logbitp 31 a)) a
                 (if (and (integerp bv) (logbitp 31 b)) b
                     (if (integerp av) b a)))))))

(defun f32-max-op (a b)
  (let ((av (f32-to-cl a)) (bv (f32-to-cl b)))
    (cond ((or (and (integerp av) (f32-nan-p a))
               (and (integerp bv) (f32-nan-p b)))
           +f32-canonical-nan+)
          ((and (not (integerp av)) (not (integerp bv)))
           (cond ((and (zerop av) (zerop bv))
                  (if (and (logbitp 31 a) (logbitp 31 b))
                      (logior +f32-sign-bit+ 0)
                      0))
                 ((> av bv) a)
                 (t b)))
          (t (if (and (integerp av) (not (logbitp 31 a))) a
                 (if (and (integerp bv) (not (logbitp 31 b))) b
                     (if (integerp av) b a)))))))

(defun f32-copysign-op (a b)
  (logior (logand a (lognot +f32-sign-bit+))
          (logand b +f32-sign-bit+)))

;; f32 comparison operations
(defun f32-compare (a-bits b-bits)
  "Compare two f32 values. Returns :nan, :lt, :eq, or :gt."
  (let ((a (f32-to-cl a-bits))
        (b (f32-to-cl b-bits)))
    (cond
      ((or (and (integerp a) (f32-nan-p a-bits))
           (and (integerp b) (f32-nan-p b-bits)))
       :nan)
      ((or (integerp a) (integerp b))
       (let ((a-class (cond ((and (integerp a) (logbitp 31 a-bits)) :neg-inf)
                            ((integerp a) :pos-inf)
                            (t :finite)))
             (b-class (cond ((and (integerp b) (logbitp 31 b-bits)) :neg-inf)
                            ((integerp b) :pos-inf)
                            (t :finite))))
         (cond ((and (eq a-class :pos-inf) (eq b-class :pos-inf)) :eq)
               ((and (eq a-class :neg-inf) (eq b-class :neg-inf)) :eq)
               ((eq a-class :pos-inf) :gt)
               ((eq a-class :neg-inf) :lt)
               ((eq b-class :pos-inf) :lt)
               ((eq b-class :neg-inf) :gt))))
      (t (cond ((< a b) :lt) ((> a b) :gt) (t :eq))))))
(defun f32-eq-op (a b) (eq (f32-compare a b) :eq))
(defun f32-ne-op (a b) (not (eq (f32-compare a b) :eq)))
(defun f32-lt-op (a b) (eq (f32-compare a b) :lt))
(defun f32-gt-op (a b) (eq (f32-compare a b) :gt))
(defun f32-le-op (a b) (let ((r (f32-compare a b))) (or (eq r :lt) (eq r :eq))))
(defun f32-ge-op (a b) (let ((r (f32-compare a b))) (or (eq r :gt) (eq r :eq))))

;;; ============================================================
;;; Float Operations (f64) — same pattern as f32
;;; ============================================================

(defun f64-to-cl (bits) (f64-bits-to-float bits))
(defun cl-to-f64 (val) (float-to-f64-bits val))

(defun f64-unop (op stack)
  (let ((result (funcall op (tv-raw (car stack)))))
    (list* :continue (cons :f64 result) (cdr stack))))

(defun f64-binop (op stack)
  (let ((b (tv-raw (car stack)))
        (a (tv-raw (cadr stack))))
    (list* :continue (cons :f64 (funcall op a b)) (cddr stack))))

(defun f64-cmpop (op stack)
  (let ((b (tv-raw (car stack)))
        (a (tv-raw (cadr stack))))
    (list* :continue (cons :i32 (if (funcall op a b) 1 0)) (cddr stack))))

(defun f64-arithmetic (op a-bits b-bits)
  "Perform f64 arithmetic (+, -, *) with proper IEEE 754 infinity handling."
  (let ((a (f64-to-cl a-bits))
        (b (f64-to-cl b-bits)))
    (cond
      ;; NaN propagation
      ((and (integerp a) (f64-nan-p a-bits)) +f64-canonical-nan+)
      ((and (integerp b) (f64-nan-p b-bits)) +f64-canonical-nan+)
      ;; At least one infinity (NaN already handled)
      ((or (integerp a) (integerp b))
       (let ((a-inf (and (integerp a) (f64-inf-p a-bits)))
             (b-inf (and (integerp b) (f64-inf-p b-bits)))
             (a-neg (logbitp 63 a-bits))
             (b-neg (logbitp 63 b-bits)))
         (cond
           ;; Addition
           ((eq op #'+)
            (cond ((and a-inf b-inf)
                   (if (eq a-neg b-neg) a-bits +f64-canonical-nan+))
                  (a-inf a-bits)
                  (t b-bits)))
           ;; Subtraction
           ((eq op #'-)
            (cond ((and a-inf b-inf)
                   (if (eq a-neg b-neg) +f64-canonical-nan+ a-bits))
                  (a-inf a-bits)
                  (t (logxor b-bits +f64-sign-bit+))))
           ;; Multiplication
           ((eq op #'*)
            (let ((result-sign (if (eq a-neg b-neg) 0 +f64-sign-bit+)))
              (cond
                ((and a-inf (not (integerp b)) (zerop b)) +f64-canonical-nan+)
                ((and b-inf (not (integerp a)) (zerop a)) +f64-canonical-nan+)
                (t (logior result-sign +f64-exponent-mask+)))))
           (t (error "unsupported op for f64-arithmetic")))))
      ;; Both finite
      (t (handler-case (cl-to-f64 (funcall op a b))
           (floating-point-overflow ()
             (let ((result-sign
                     (if (eq op #'*)
                         (logxor (logand a-bits +f64-sign-bit+)
                                 (logand b-bits +f64-sign-bit+))
                         (logand a-bits +f64-sign-bit+))))
               (logior result-sign +f64-exponent-mask+)))
           (arithmetic-error () +f64-canonical-nan+))))))

(defun f64-add-op (a b) (f64-arithmetic #'+ a b))
(defun f64-sub-op (a b) (f64-arithmetic #'- a b))
(defun f64-mul-op (a b) (f64-arithmetic #'* a b))
(defun f64-div-op (a-bits b-bits)
  (let ((a (f64-to-cl a-bits)) (b (f64-to-cl b-bits))
        (result-sign (logxor (logand a-bits +f64-sign-bit+)
                             (logand b-bits +f64-sign-bit+))))
    (cond
      ;; NaN propagation
      ((and (integerp a) (f64-nan-p a-bits)) +f64-canonical-nan+)
      ((and (integerp b) (f64-nan-p b-bits)) +f64-canonical-nan+)
      ;; inf / inf = NaN
      ((and (integerp a) (f64-inf-p a-bits)
            (integerp b) (f64-inf-p b-bits))
       +f64-canonical-nan+)
      ;; inf / anything = ±inf
      ((and (integerp a) (f64-inf-p a-bits))
       (logior result-sign +f64-exponent-mask+))
      ;; anything / inf = ±0
      ((and (integerp b) (f64-inf-p b-bits))
       result-sign)
      ;; x / 0
      ((and (not (integerp b)) (zerop b))
       (if (and (not (integerp a)) (zerop a))
           +f64-canonical-nan+
           (logior result-sign +f64-exponent-mask+)))
      ;; Both finite, non-zero
      (t (handler-case (cl-to-f64 (/ a b))
           (floating-point-overflow ()
             (logior result-sign +f64-exponent-mask+))
           (arithmetic-error () +f64-canonical-nan+))))))

(defun f64-abs-op (bits) (logand bits (lognot +f64-sign-bit+)))
(defun f64-neg-op (bits) (logxor bits +f64-sign-bit+))

(defun f64-ceil-op (bits)
  (let ((f (f64-to-cl bits)))
    (if (integerp f) bits (cl-to-f64 (fceiling f)))))
(defun f64-floor-op (bits)
  (let ((f (f64-to-cl bits)))
    (if (integerp f) bits (cl-to-f64 (ffloor f)))))
(defun f64-trunc-op (bits)
  (let ((f (f64-to-cl bits)))
    (if (integerp f) bits (cl-to-f64 (ftruncate f)))))
(defun f64-nearest-op (bits)
  (let ((f (f64-to-cl bits)))
    (if (integerp f) bits (cl-to-f64 (fround f)))))
(defun f64-sqrt-op (bits)
  (let ((f (f64-to-cl bits)))
    (cond ((integerp f)
           (cond ((f64-nan-p bits) +f64-canonical-nan+)
                 ((logbitp 63 bits) +f64-canonical-nan+) ; sqrt(-inf) = NaN
                 (t bits))) ; sqrt(+inf) = +inf
          ((minusp f) +f64-canonical-nan+)
          (t (cl-to-f64 (sqrt f))))))

(defun f64-min-op (a b)
  (let ((av (f64-to-cl a)) (bv (f64-to-cl b)))
    (cond ((or (and (integerp av) (f64-nan-p a))
               (and (integerp bv) (f64-nan-p b)))
           +f64-canonical-nan+)
          ((and (not (integerp av)) (not (integerp bv)))
           (cond ((and (zerop av) (zerop bv))
                  (if (or (logbitp 63 a) (logbitp 63 b))
                      (logior +f64-sign-bit+ 0)
                      0))
                 ((< av bv) a)
                 (t b)))
          (t (if (and (integerp av) (logbitp 63 a)) a
                 (if (and (integerp bv) (logbitp 63 b)) b
                     (if (integerp av) b a)))))))

(defun f64-max-op (a b)
  (let ((av (f64-to-cl a)) (bv (f64-to-cl b)))
    (cond ((or (and (integerp av) (f64-nan-p a))
               (and (integerp bv) (f64-nan-p b)))
           +f64-canonical-nan+)
          ((and (not (integerp av)) (not (integerp bv)))
           (cond ((and (zerop av) (zerop bv))
                  (if (and (logbitp 63 a) (logbitp 63 b))
                      (logior +f64-sign-bit+ 0)
                      0))
                 ((> av bv) a)
                 (t b)))
          (t (if (and (integerp av) (not (logbitp 63 a))) a
                 (if (and (integerp bv) (not (logbitp 63 b))) b
                     (if (integerp av) b a)))))))

(defun f64-copysign-op (a b)
  (logior (logand a (lognot +f64-sign-bit+))
          (logand b +f64-sign-bit+)))

(defun f64-compare (a-bits b-bits)
  "Compare two f64 values. Returns :nan, :lt, :eq, or :gt."
  (let ((a (f64-to-cl a-bits))
        (b (f64-to-cl b-bits)))
    (cond
      ((or (and (integerp a) (f64-nan-p a-bits))
           (and (integerp b) (f64-nan-p b-bits)))
       :nan)
      ((or (integerp a) (integerp b))
       (let ((a-class (cond ((and (integerp a) (logbitp 63 a-bits)) :neg-inf)
                            ((integerp a) :pos-inf)
                            (t :finite)))
             (b-class (cond ((and (integerp b) (logbitp 63 b-bits)) :neg-inf)
                            ((integerp b) :pos-inf)
                            (t :finite))))
         (cond ((and (eq a-class :pos-inf) (eq b-class :pos-inf)) :eq)
               ((and (eq a-class :neg-inf) (eq b-class :neg-inf)) :eq)
               ((eq a-class :pos-inf) :gt)
               ((eq a-class :neg-inf) :lt)
               ((eq b-class :pos-inf) :lt)
               ((eq b-class :neg-inf) :gt))))
      (t (cond ((< a b) :lt) ((> a b) :gt) (t :eq))))))
(defun f64-eq-op (a b) (eq (f64-compare a b) :eq))
(defun f64-ne-op (a b) (not (eq (f64-compare a b) :eq)))
(defun f64-lt-op (a b) (eq (f64-compare a b) :lt))
(defun f64-gt-op (a b) (eq (f64-compare a b) :gt))
(defun f64-le-op (a b) (let ((r (f64-compare a b))) (or (eq r :lt) (eq r :eq))))
(defun f64-ge-op (a b) (let ((r (f64-compare a b))) (or (eq r :gt) (eq r :eq))))

;;; ============================================================
;;; Float <-> Int Conversions
;;; ============================================================

(defun execute-trunc-f-to-i (from-type to-type signed-p stack)
  "Execute trunc float to int conversion."
  (let* ((bits (tv-raw (car stack)))
         (nan-p (ecase from-type
                  (:f32 (f32-nan-p bits))
                  (:f64 (f64-nan-p bits))))
         (f (ecase from-type
              (:f32 (f32-to-cl bits))
              (:f64 (f64-to-cl bits)))))
    (when nan-p (trap "invalid conversion to integer"))
    (when (integerp f) (trap "invalid conversion to integer")) ; inf
    (let* ((truncated (truncate f))
           (min (ecase to-type
                  (:i32 (if signed-p (- #x80000000) 0))
                  (:i64 (if signed-p (- #x8000000000000000) 0))))
           (max (ecase to-type
                  (:i32 (if signed-p #x7FFFFFFF #xFFFFFFFF))
                  (:i64 (if signed-p #x7FFFFFFFFFFFFFFF #xFFFFFFFFFFFFFFFF)))))
      (when (or (< truncated min) (> truncated max))
        (trap "integer overflow"))
      (let ((result (ecase to-type
                      (:i32 (i32-val truncated))
                      (:i64 (i64-val truncated)))))
        (list* :continue (cons to-type result) (cdr stack))))))

(defun execute-trunc-sat (from-type to-type signed-p stack)
  "Execute saturating trunc float to int conversion."
  (let* ((bits (tv-raw (car stack)))
         (nan-p (ecase from-type
                  (:f32 (f32-nan-p bits))
                  (:f64 (f64-nan-p bits))))
         (f (ecase from-type
              (:f32 (f32-to-cl bits))
              (:f64 (f64-to-cl bits)))))
    (let* ((min (ecase to-type
                  (:i32 (if signed-p (- #x80000000) 0))
                  (:i64 (if signed-p (- #x8000000000000000) 0))))
           (max (ecase to-type
                  (:i32 (if signed-p #x7FFFFFFF #xFFFFFFFF))
                  (:i64 (if signed-p #x7FFFFFFFFFFFFFFF #xFFFFFFFFFFFFFFFF))))
           (truncated (cond
                        (nan-p 0)
                        ((integerp f) ; inf
                         (if (ecase from-type
                               (:f32 (logbitp 31 bits))
                               (:f64 (logbitp 63 bits)))
                             min max))
                        (t (let ((t-val (truncate f)))
                             (max min (min max t-val))))))
           (result (ecase to-type
                     (:i32 (i32-val truncated))
                     (:i64 (i64-val truncated)))))
      (list* :continue (cons to-type result) (cdr stack)))))

(defun execute-convert-i-to-f (from-type to-type signed-p stack)
  "Execute convert int to float."
  (let* ((raw (tv-raw (car stack)))
         (val (if signed-p
                  (ecase from-type
                    (:i32 (i32-signed raw))
                    (:i64 (i64-signed raw)))
                  raw))
         (f (ecase to-type
              (:f32 (coerce val 'single-float))
              (:f64 (coerce val 'double-float))))
         (bits (ecase to-type
                 (:f32 (cl-to-f32 f))
                 (:f64 (cl-to-f64 f)))))
    (list* :continue (cons to-type bits) (cdr stack))))
