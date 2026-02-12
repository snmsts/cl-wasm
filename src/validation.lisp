;;;; validation.lisp - WebAssembly Module Type Validation
;;;;
;;;; Implements the Wasm spec's type-checking algorithm.
;;;; Validates instruction sequences have correct types on the operand stack,
;;;; checks index bounds for locals/globals/functions/labels, and ensures
;;;; control flow is well-typed.

(in-package #:cl-wasm)

;;; ============================================================
;;; Validation Context
;;; ============================================================

(defstruct (validation-context (:conc-name vctx-))
  "Context for validating a single function."
  (types nil :type list)           ; module types (list of wasm-functype)
  (funcs nil :type list)           ; function signatures: list of wasm-functype
  (tables nil :type list)          ; table types
  (memories 0 :type fixnum)        ; number of memories
  (globals nil :type list)         ; global types: list of wasm-globaltype
  (locals nil :type simple-vector) ; local types (params + locals): vector of keywords
  (num-data 0 :type fixnum)        ; number of data segments
  (num-elems 0 :type fixnum)       ; number of element segments
  (declared-funcs nil :type list)  ; function indices declared in element segments
  ;; Operand stack: list of types (:i32, :i64, :f32, :f64, :funcref, :externref, :unknown)
  (stack nil :type list)
  ;; Control stack: list of control frames
  (ctrl-stack nil :type list))

(defstruct (ctrl-frame (:conc-name cf-))
  "A control frame on the validation control stack."
  (opcode :block :type keyword)    ; :block, :loop, :if, :func
  (start-types nil :type list)     ; parameter types (consumed from parent)
  (end-types nil :type list)       ; result types (produced to parent)
  (height 0 :type fixnum)          ; stack height at frame entry
  (unreachable nil :type boolean)) ; in unreachable code?

;;; ============================================================
;;; Blocktype Resolution
;;; ============================================================

(defun resolve-blocktype (bt ctx)
  "Resolve a blocktype to (params . results) lists.
BT is nil (void), a keyword (single result valtype), or integer (type index)."
  (cond
    ((null bt) (cons nil nil))
    ((keywordp bt) (cons nil (list bt)))
    ((integerp bt)
     (let ((ft (nth bt (vctx-types ctx))))
       (if ft
           (cons (wasm-functype-params ft) (wasm-functype-results ft))
           (progn (validation-error "unknown type") nil))))
    (t (cons nil nil))))

;;; ============================================================
;;; Stack Operations
;;; ============================================================

(defun vstack-push (ctx type)
  "Push a type onto the validation stack."
  (push type (vctx-stack ctx)))

(defun vstack-push-types (ctx types)
  "Push multiple types onto the validation stack (first type pushed first = deepest)."
  (dolist (ty types)
    (push ty (vctx-stack ctx))))

(defun vstack-pop (ctx &optional expected)
  "Pop a type from the validation stack.
If EXPECTED is non-nil, validate the popped type matches.
Returns the popped type. Handles unreachable polymorphism."
  (let* ((frame (car (vctx-ctrl-stack ctx)))
         (height (cf-height frame)))
    (cond
      ;; Stack has values above the frame height
      ((> (length (vctx-stack ctx)) height)
       (let ((actual (pop (vctx-stack ctx))))
         (when (and expected actual
                    (not (eq actual :unknown))
                    (not (eq expected :unknown))
                    (not (eq actual expected)))
           (validation-error (format nil "type mismatch: expected ~A, got ~A"
                                     expected actual)))
         (or actual expected :unknown)))
      ;; Stack at or below frame height
      ((cf-unreachable frame)
       ;; Unreachable: polymorphic, return expected or :unknown
       (or expected :unknown))
      ;; Stack underflow in reachable code
      (t
       (validation-error "type mismatch: stack underflow")))))

(defun vstack-pop-types (ctx types)
  "Pop multiple types from the stack (last type in list popped first)."
  (dolist (ty (reverse types))
    (vstack-pop ctx ty)))

(defun vstack-peek (ctx n)
  "Peek at the Nth value from the top of stack (0 = top)."
  (nth n (vctx-stack ctx)))

;;; ============================================================
;;; Control Frame Operations
;;; ============================================================

(defun push-ctrl (ctx opcode start-types end-types)
  "Push a control frame. Pops start-types from stack, records frame."
  (vstack-pop-types ctx start-types)
  (let ((frame (make-ctrl-frame
                :opcode opcode
                :start-types start-types
                :end-types end-types
                :height (length (vctx-stack ctx))
                :unreachable nil)))
    (push frame (vctx-ctrl-stack ctx))
    ;; Push start-types back as block inputs
    (vstack-push-types ctx start-types)
    frame))

(defun pop-ctrl (ctx)
  "Pop a control frame, validate end types on stack."
  (let* ((frame (car (vctx-ctrl-stack ctx)))
         (end-types (cf-end-types frame)))
    ;; Pop end types from stack
    (vstack-pop-types ctx end-types)
    ;; Validate stack height matches frame entry
    (unless (= (length (vctx-stack ctx)) (cf-height frame))
      (validation-error "type mismatch: stack height mismatch at block end"))
    ;; Pop the control frame
    (pop (vctx-ctrl-stack ctx))
    ;; Push end types as block results
    (vstack-push-types ctx end-types)
    frame))

(defun label-types (frame)
  "Get the label types for a control frame.
For loops, label types are start types (branch restarts loop).
For blocks/ifs/funcs, label types are end types (branch delivers results)."
  (if (eq (cf-opcode frame) :loop)
      (cf-start-types frame)
      (cf-end-types frame)))

(defun mark-unreachable (ctx)
  "Mark the current frame as unreachable and reset stack to frame height."
  (let ((frame (car (vctx-ctrl-stack ctx))))
    ;; Trim stack to frame height
    (loop while (> (length (vctx-stack ctx)) (cf-height frame))
          do (pop (vctx-stack ctx)))
    (setf (cf-unreachable frame) t)))

(defun get-ctrl-frame (ctx depth)
  "Get control frame at DEPTH (0 = innermost)."
  (when (>= depth (length (vctx-ctrl-stack ctx)))
    (validation-error (format nil "unknown label ~D" depth)))
  (nth depth (vctx-ctrl-stack ctx)))

;;; ============================================================
;;; Instruction Validation
;;; ============================================================

(defun validate-instr (instr ctx)
  "Validate a single instruction, updating the validation context."
  (etypecase instr
    (wasm-const  (validate-const instr ctx))
    (wasm-op     (validate-op instr ctx))
    (wasm-idx-op (validate-idx-op instr ctx))
    (wasm-block  (validate-block instr ctx))
    (wasm-if     (validate-if instr ctx))
    (wasm-memop  (validate-memop instr ctx))
    (wasm-br-table (validate-br-table instr ctx))
    (wasm-call-indirect (validate-call-indirect instr ctx))
    (wasm-select-typed (validate-select-typed instr ctx))
    (wasm-memory-size (validate-memory-size ctx))
    (wasm-memory-grow (validate-memory-grow ctx))
    (wasm-dual-idx-op (validate-dual-idx-op instr ctx))))

(defun validate-body (instrs ctx)
  "Validate a sequence of instructions."
  (dolist (instr instrs)
    (validate-instr instr ctx)))

;;; ============================================================
;;; Const
;;; ============================================================

(defun validate-const (instr ctx)
  (vstack-push ctx (wasm-const-type instr)))

;;; ============================================================
;;; Simple Ops (wasm-op)
;;; ============================================================

(defun validate-op (instr ctx)
  (let ((name (wasm-op-name instr)))
    (case name
      (:nop)
      (:unreachable (mark-unreachable ctx))
      (:return (validate-return ctx))
      (:drop (vstack-pop ctx))
      (:select (validate-select ctx))
      (:ref.null (vstack-push ctx :funcref))
      (:ref.is_null
       (let ((t1 (vstack-pop ctx)))
         (unless (or (eq t1 :funcref) (eq t1 :externref) (eq t1 :unknown))
           (validation-error "type mismatch: ref.is_null expects reftype"))
         (vstack-push ctx :i32)))
      ;; Bulk memory ops (decoded as wasm-op after consuming immediate bytes)
      (:memory.fill
       (when (zerop (vctx-memories ctx))
         (validation-error "unknown memory 0"))
       (vstack-pop ctx :i32) (vstack-pop ctx :i32) (vstack-pop ctx :i32))
      (:memory.copy
       (when (zerop (vctx-memories ctx))
         (validation-error "unknown memory 0"))
       (vstack-pop ctx :i32) (vstack-pop ctx :i32) (vstack-pop ctx :i32))
      (otherwise (validate-numeric-op name ctx)))))

(defun validate-return (ctx)
  "Validate a return instruction."
  ;; Return types are the outermost (function) frame's end types
  (let* ((func-frame (car (last (vctx-ctrl-stack ctx))))
         (ret-types (cf-end-types func-frame)))
    (vstack-pop-types ctx ret-types)
    (mark-unreachable ctx)))

(defun validate-select (ctx)
  "Validate untyped select: [t t i32] -> [t]."
  (vstack-pop ctx :i32)
  (let ((t2 (vstack-pop ctx))
        (t1 (vstack-pop ctx)))
    ;; Both operands must have the same numeric type
    (when (and (not (eq t1 :unknown)) (not (eq t2 :unknown))
               (not (eq t1 t2)))
      (validation-error "type mismatch: select operands differ"))
    (let ((result (cond ((eq t1 :unknown) t2)
                        ((eq t2 :unknown) t1)
                        (t t1))))
      ;; Untyped select only works with numeric types
      (when (and result (not (eq result :unknown))
                 (member result '(:funcref :externref)))
        (validation-error "type mismatch: untyped select with reference type"))
      (vstack-push ctx (or result :unknown)))))

;;; ============================================================
;;; Numeric Ops Type Rules
;;; ============================================================

(defun validate-numeric-op (name ctx)
  "Validate a numeric operation using its type signature."
  (let ((rule (op-type-rule name)))
    (unless rule
      (validation-error (format nil "unknown operator: ~A" name)))
    (destructuring-bind (params . results) rule
      (vstack-pop-types ctx params)
      (vstack-push-types ctx results))))

(defun op-type-rule (name)
  "Return (params . results) type rule for a numeric op, or NIL."
  (case name
    ;; i32 unary: [i32] -> [i32]
    ((:i32.clz :i32.ctz :i32.popcnt :i32.extend8_s :i32.extend16_s)
     '((:i32) . (:i32)))
    ;; i32 binary: [i32 i32] -> [i32]
    ((:i32.add :i32.sub :i32.mul :i32.div_s :i32.div_u
      :i32.rem_s :i32.rem_u :i32.and :i32.or :i32.xor
      :i32.shl :i32.shr_s :i32.shr_u :i32.rotl :i32.rotr)
     '((:i32 :i32) . (:i32)))
    ;; i32 test: [i32] -> [i32]
    (:i32.eqz '((:i32) . (:i32)))
    ;; i32 compare: [i32 i32] -> [i32]
    ((:i32.eq :i32.ne :i32.lt_s :i32.lt_u :i32.gt_s :i32.gt_u
      :i32.le_s :i32.le_u :i32.ge_s :i32.ge_u)
     '((:i32 :i32) . (:i32)))

    ;; i64 unary: [i64] -> [i64]
    ((:i64.clz :i64.ctz :i64.popcnt :i64.extend8_s :i64.extend16_s :i64.extend32_s)
     '((:i64) . (:i64)))
    ;; i64 binary: [i64 i64] -> [i64]
    ((:i64.add :i64.sub :i64.mul :i64.div_s :i64.div_u
      :i64.rem_s :i64.rem_u :i64.and :i64.or :i64.xor
      :i64.shl :i64.shr_s :i64.shr_u :i64.rotl :i64.rotr)
     '((:i64 :i64) . (:i64)))
    ;; i64 test: [i64] -> [i32]
    (:i64.eqz '((:i64) . (:i32)))
    ;; i64 compare: [i64 i64] -> [i32]
    ((:i64.eq :i64.ne :i64.lt_s :i64.lt_u :i64.gt_s :i64.gt_u
      :i64.le_s :i64.le_u :i64.ge_s :i64.ge_u)
     '((:i64 :i64) . (:i32)))

    ;; f32 unary: [f32] -> [f32]
    ((:f32.abs :f32.neg :f32.ceil :f32.floor :f32.trunc :f32.nearest :f32.sqrt)
     '((:f32) . (:f32)))
    ;; f32 binary: [f32 f32] -> [f32]
    ((:f32.add :f32.sub :f32.mul :f32.div :f32.min :f32.max :f32.copysign)
     '((:f32 :f32) . (:f32)))
    ;; f32 compare: [f32 f32] -> [i32]
    ((:f32.eq :f32.ne :f32.lt :f32.gt :f32.le :f32.ge)
     '((:f32 :f32) . (:i32)))

    ;; f64 unary: [f64] -> [f64]
    ((:f64.abs :f64.neg :f64.ceil :f64.floor :f64.trunc :f64.nearest :f64.sqrt)
     '((:f64) . (:f64)))
    ;; f64 binary: [f64 f64] -> [f64]
    ((:f64.add :f64.sub :f64.mul :f64.div :f64.min :f64.max :f64.copysign)
     '((:f64 :f64) . (:f64)))
    ;; f64 compare: [f64 f64] -> [i32]
    ((:f64.eq :f64.ne :f64.lt :f64.gt :f64.le :f64.ge)
     '((:f64 :f64) . (:i32)))

    ;; Conversions
    (:i32.wrap_i64           '((:i64) . (:i32)))
    (:i32.trunc_f32_s        '((:f32) . (:i32)))
    (:i32.trunc_f32_u        '((:f32) . (:i32)))
    (:i32.trunc_f64_s        '((:f64) . (:i32)))
    (:i32.trunc_f64_u        '((:f64) . (:i32)))
    (:i64.extend_i32_s       '((:i32) . (:i64)))
    (:i64.extend_i32_u       '((:i32) . (:i64)))
    (:i64.trunc_f32_s        '((:f32) . (:i64)))
    (:i64.trunc_f32_u        '((:f32) . (:i64)))
    (:i64.trunc_f64_s        '((:f64) . (:i64)))
    (:i64.trunc_f64_u        '((:f64) . (:i64)))
    (:f32.convert_i32_s      '((:i32) . (:f32)))
    (:f32.convert_i32_u      '((:i32) . (:f32)))
    (:f32.convert_i64_s      '((:i64) . (:f32)))
    (:f32.convert_i64_u      '((:i64) . (:f32)))
    (:f32.demote_f64         '((:f64) . (:f32)))
    (:f64.convert_i32_s      '((:i32) . (:f64)))
    (:f64.convert_i32_u      '((:i32) . (:f64)))
    (:f64.convert_i64_s      '((:i64) . (:f64)))
    (:f64.convert_i64_u      '((:i64) . (:f64)))
    (:f64.promote_f32        '((:f32) . (:f64)))
    ;; Reinterpretations
    (:i32.reinterpret_f32    '((:f32) . (:i32)))
    (:i64.reinterpret_f64    '((:f64) . (:i64)))
    (:f32.reinterpret_i32    '((:i32) . (:f32)))
    (:f64.reinterpret_i64    '((:i64) . (:f64)))
    ;; Saturating truncations
    (:i32.trunc_sat_f32_s    '((:f32) . (:i32)))
    (:i32.trunc_sat_f32_u    '((:f32) . (:i32)))
    (:i32.trunc_sat_f64_s    '((:f64) . (:i32)))
    (:i32.trunc_sat_f64_u    '((:f64) . (:i32)))
    (:i64.trunc_sat_f32_s    '((:f32) . (:i64)))
    (:i64.trunc_sat_f32_u    '((:f32) . (:i64)))
    (:i64.trunc_sat_f64_s    '((:f64) . (:i64)))
    (:i64.trunc_sat_f64_u    '((:f64) . (:i64)))
    (otherwise nil)))

;;; ============================================================
;;; Index Ops (wasm-idx-op)
;;; ============================================================

(defun validate-idx-op (instr ctx)
  (let ((name (wasm-idx-op-name instr))
        (idx (wasm-idx-op-index instr)))
    (case name
      (:local.get
       (when (>= idx (length (vctx-locals ctx)))
         (validation-error (format nil "unknown local ~D" idx)))
       (vstack-push ctx (aref (vctx-locals ctx) idx)))

      (:local.set
       (when (>= idx (length (vctx-locals ctx)))
         (validation-error (format nil "unknown local ~D" idx)))
       (vstack-pop ctx (aref (vctx-locals ctx) idx)))

      (:local.tee
       (when (>= idx (length (vctx-locals ctx)))
         (validation-error (format nil "unknown local ~D" idx)))
       (let ((ty (aref (vctx-locals ctx) idx)))
         (vstack-pop ctx ty)
         (vstack-push ctx ty)))

      (:global.get
       (when (>= idx (length (vctx-globals ctx)))
         (validation-error (format nil "unknown global ~D" idx)))
       (let ((gt (nth idx (vctx-globals ctx))))
         (vstack-push ctx (wasm-globaltype-valtype gt))))

      (:global.set
       (when (>= idx (length (vctx-globals ctx)))
         (validation-error (format nil "unknown global ~D" idx)))
       (let ((gt (nth idx (vctx-globals ctx))))
         (unless (wasm-globaltype-mutable gt)
           (validation-error "global is immutable"))
         (vstack-pop ctx (wasm-globaltype-valtype gt))))

      (:call
       (when (>= idx (length (vctx-funcs ctx)))
         (validation-error (format nil "unknown function ~D" idx)))
       (let ((ft (nth idx (vctx-funcs ctx))))
         (vstack-pop-types ctx (wasm-functype-params ft))
         (vstack-push-types ctx (wasm-functype-results ft))))

      (:br
       (let ((frame (get-ctrl-frame ctx idx)))
         (vstack-pop-types ctx (label-types frame))
         (mark-unreachable ctx)))

      (:br_if
       (let ((frame (get-ctrl-frame ctx idx)))
         (vstack-pop ctx :i32)
         (vstack-pop-types ctx (label-types frame))
         (vstack-push-types ctx (label-types frame))))

      (:ref.func
       (when (>= idx (length (vctx-funcs ctx)))
         (validation-error (format nil "unknown function ~D" idx)))
       ;; ref.func requires the function to be "declared" (in element segments)
       (unless (member idx (vctx-declared-funcs ctx))
         (validation-error "undeclared function reference"))
       (vstack-push ctx :funcref))

      (:ref.null
       ;; idx is actually the reftype byte, map to type
       (let ((ty (cond ((= idx #x70) :funcref)
                       ((= idx #x6F) :externref)
                       (t :funcref))))
         (vstack-push ctx ty)))

      (:table.get
       (when (>= idx (length (vctx-tables ctx)))
         (validation-error (format nil "unknown table ~D" idx)))
       (vstack-pop ctx :i32)
       (let ((tt (nth idx (vctx-tables ctx))))
         (vstack-push ctx (wasm-tabletype-reftype tt))))

      (:table.set
       (when (>= idx (length (vctx-tables ctx)))
         (validation-error (format nil "unknown table ~D" idx)))
       (let ((tt (nth idx (vctx-tables ctx))))
         (vstack-pop ctx (wasm-tabletype-reftype tt))
         (vstack-pop ctx :i32)))

      (:table.grow
       (when (>= idx (length (vctx-tables ctx)))
         (validation-error (format nil "unknown table ~D" idx)))
       (let ((tt (nth idx (vctx-tables ctx))))
         (vstack-pop ctx :i32)
         (vstack-pop ctx (wasm-tabletype-reftype tt))
         (vstack-push ctx :i32)))

      (:table.size
       (when (>= idx (length (vctx-tables ctx)))
         (validation-error (format nil "unknown table ~D" idx)))
       (vstack-push ctx :i32))

      (:table.fill
       (when (>= idx (length (vctx-tables ctx)))
         (validation-error (format nil "unknown table ~D" idx)))
       (let ((tt (nth idx (vctx-tables ctx))))
         (vstack-pop ctx :i32)
         (vstack-pop ctx (wasm-tabletype-reftype tt))
         (vstack-pop ctx :i32)))

      (:data.drop
       (when (>= idx (vctx-num-data ctx))
         (validation-error (format nil "unknown data segment ~D" idx))))

      (:elem.drop
       (when (>= idx (vctx-num-elems ctx))
         (validation-error (format nil "unknown elem segment ~D" idx))))

      (:memory.init
       ;; Decoded as wasm-idx-op with data-idx as index
       (when (zerop (vctx-memories ctx))
         (validation-error "unknown memory 0"))
       (when (>= idx (vctx-num-data ctx))
         (validation-error (format nil "unknown data segment ~D" idx)))
       (vstack-pop ctx :i32)
       (vstack-pop ctx :i32)
       (vstack-pop ctx :i32))

      (otherwise
       (validation-error (format nil "unknown idx-op: ~A" name))))))

;;; ============================================================
;;; Block & Loop
;;; ============================================================

(defun validate-block (instr ctx)
  (let* ((bt (resolve-blocktype (wasm-block-blocktype instr) ctx))
         (params (car bt))
         (results (cdr bt))
         (opcode (wasm-block-name instr)))
    (push-ctrl ctx opcode params results)
    (validate-body (wasm-block-body instr) ctx)
    (pop-ctrl ctx)))

;;; ============================================================
;;; If/Else
;;; ============================================================

(defun validate-if (instr ctx)
  (let* ((bt (resolve-blocktype (wasm-if-blocktype instr) ctx))
         (params (car bt))
         (results (cdr bt)))
    ;; Pop the i32 condition
    (vstack-pop ctx :i32)
    (push-ctrl ctx :if params results)
    ;; Validate then branch
    (validate-body (wasm-if-then-body instr) ctx)
    (cond
      ((wasm-if-else-body instr)
       ;; Pop then frame, push else frame with same types
       (let ((frame (car (vctx-ctrl-stack ctx))))
         (vstack-pop-types ctx (cf-end-types frame))
         (unless (= (length (vctx-stack ctx)) (cf-height frame))
           (validation-error "type mismatch: stack height mismatch at else"))
         ;; Reset frame for else branch
         (setf (cf-unreachable frame) nil)
         ;; Restore stack to frame height + start types
         (vstack-push-types ctx (cf-start-types frame)))
       (validate-body (wasm-if-else-body instr) ctx)
       (pop-ctrl ctx))
      (t
       ;; No else branch: params and results must be equal
       (unless (equal params results)
         ;; An if without else must have matching block type (void or identity)
         (validation-error "type mismatch: if without else must have void or identity type"))
       (pop-ctrl ctx)))))

;;; ============================================================
;;; Memory Operations
;;; ============================================================

(defun validate-memop (instr ctx)
  (when (zerop (vctx-memories ctx))
    (validation-error "unknown memory 0"))
  (let ((name (wasm-memop-name instr)))
    (case name
      ;; Loads: [i32] -> [result-type]
      ((:i32.load :i32.load8_s :i32.load8_u :i32.load16_s :i32.load16_u)
       (vstack-pop ctx :i32) (vstack-push ctx :i32))
      ((:i64.load :i64.load8_s :i64.load8_u :i64.load16_s :i64.load16_u
        :i64.load32_s :i64.load32_u)
       (vstack-pop ctx :i32) (vstack-push ctx :i64))
      (:f32.load
       (vstack-pop ctx :i32) (vstack-push ctx :f32))
      (:f64.load
       (vstack-pop ctx :i32) (vstack-push ctx :f64))
      ;; Stores: [i32 value-type] -> []
      ((:i32.store :i32.store8 :i32.store16)
       (vstack-pop ctx :i32) (vstack-pop ctx :i32))
      ((:i64.store :i64.store8 :i64.store16 :i64.store32)
       (vstack-pop ctx :i64) (vstack-pop ctx :i32))
      (:f32.store
       (vstack-pop ctx :f32) (vstack-pop ctx :i32))
      (:f64.store
       (vstack-pop ctx :f64) (vstack-pop ctx :i32))
      (otherwise
       (validation-error (format nil "unknown memory op: ~A" name))))))

;;; ============================================================
;;; Memory Size / Grow (separate structs)
;;; ============================================================

(defun validate-memory-size (ctx)
  (when (zerop (vctx-memories ctx))
    (validation-error "unknown memory 0"))
  (vstack-push ctx :i32))

(defun validate-memory-grow (ctx)
  (when (zerop (vctx-memories ctx))
    (validation-error "unknown memory 0"))
  (vstack-pop ctx :i32)
  (vstack-push ctx :i32))

;;; ============================================================
;;; br_table
;;; ============================================================

(defun validate-br-table (instr ctx)
  (let* ((targets (wasm-br-table-targets instr))
         (default (wasm-br-table-default instr))
         (default-frame (get-ctrl-frame ctx default))
         (default-types (label-types default-frame))
         (arity (length default-types)))
    ;; Pop the i32 index
    (vstack-pop ctx :i32)
    ;; Validate all targets have compatible types
    (dolist (target targets)
      (let* ((frame (get-ctrl-frame ctx target))
             (ltypes (label-types frame)))
        (unless (= (length ltypes) arity)
          (validation-error "type mismatch: br_table label arity mismatch"))
        ;; Types must match
        (loop for dt in default-types
              for lt in ltypes
              do (unless (or (eq dt lt) (eq dt :unknown) (eq lt :unknown))
                   (validation-error "type mismatch: br_table label type mismatch")))))
    ;; Pop the label types
    (vstack-pop-types ctx default-types)
    (mark-unreachable ctx)))

;;; ============================================================
;;; call_indirect
;;; ============================================================

(defun validate-call-indirect (instr ctx)
  (let ((type-idx (wasm-call-indirect-type-index instr))
        (table-idx (wasm-call-indirect-table-index instr)))
    ;; Validate table exists
    (when (>= table-idx (length (vctx-tables ctx)))
      (validation-error (format nil "unknown table ~D" table-idx)))
    ;; Validate table element type is funcref
    (when (< table-idx (length (vctx-tables ctx)))
      (let ((tt (nth table-idx (vctx-tables ctx))))
        (unless (eq (wasm-tabletype-reftype tt) :funcref)
          (validation-error "type mismatch"))))
    ;; Validate type exists
    (when (>= type-idx (length (vctx-types ctx)))
      (validation-error (format nil "unknown type ~D" type-idx)))
    (let ((ft (nth type-idx (vctx-types ctx))))
      ;; Pop i32 table index
      (vstack-pop ctx :i32)
      ;; Pop function parameters
      (vstack-pop-types ctx (wasm-functype-params ft))
      ;; Push function results
      (vstack-push-types ctx (wasm-functype-results ft)))))

;;; ============================================================
;;; select with types
;;; ============================================================

(defun validate-select-typed (instr ctx)
  (let ((types (wasm-select-typed-types instr)))
    (unless (= (length types) 1)
      (validation-error "invalid result arity for select"))
    (let ((ty (car types)))
      (vstack-pop ctx :i32)
      (vstack-pop ctx ty)
      (vstack-pop ctx ty)
      (vstack-push ctx ty))))

;;; ============================================================
;;; Dual Index Ops (table.init, table.copy, memory.init, memory.copy)
;;; ============================================================

(defun validate-dual-idx-op (instr ctx)
  (let ((name (wasm-dual-idx-op-name instr))
        (idx1 (wasm-dual-idx-op-index1 instr))
        (idx2 (wasm-dual-idx-op-index2 instr)))
    (case name
      (:table.init
       ;; idx1 = elem segment index, idx2 = table index
       (when (>= idx2 (length (vctx-tables ctx)))
         (validation-error (format nil "unknown table ~D" idx2)))
       (when (>= idx1 (vctx-num-elems ctx))
         (validation-error (format nil "unknown elem segment ~D" idx1)))
       (vstack-pop ctx :i32)
       (vstack-pop ctx :i32)
       (vstack-pop ctx :i32))
      (:table.copy
       ;; idx1 = destination table, idx2 = source table
       (when (>= idx1 (length (vctx-tables ctx)))
         (validation-error (format nil "unknown table ~D" idx1)))
       (when (>= idx2 (length (vctx-tables ctx)))
         (validation-error (format nil "unknown table ~D" idx2)))
       (vstack-pop ctx :i32)
       (vstack-pop ctx :i32)
       (vstack-pop ctx :i32))
      (:memory.init
       ;; idx1 = data segment index, idx2 = memory index (must be 0)
       (when (zerop (vctx-memories ctx))
         (validation-error "unknown memory 0"))
       (when (>= idx1 (vctx-num-data ctx))
         (validation-error (format nil "unknown data segment ~D" idx1)))
       (vstack-pop ctx :i32)
       (vstack-pop ctx :i32)
       (vstack-pop ctx :i32))
      (:memory.copy
       (when (zerop (vctx-memories ctx))
         (validation-error "unknown memory 0"))
       (vstack-pop ctx :i32)
       (vstack-pop ctx :i32)
       (vstack-pop ctx :i32))
      (:memory.fill
       (when (zerop (vctx-memories ctx))
         (validation-error "unknown memory 0"))
       (vstack-pop ctx :i32)
       (vstack-pop ctx :i32)
       (vstack-pop ctx :i32))
      (otherwise
       (validation-error (format nil "unknown dual-idx-op: ~A" name))))))

;;; ============================================================
;;; Constant Expression Validation
;;; ============================================================

(defun validate-const-expr (expr expected-type all-global-types num-import-globals total-funcs
                            &key (global-init nil))
  "Validate that EXPR is a valid constant expression.
Only allows: *.const, global.get (immutable), ref.null, ref.func, and
extended arithmetic (i32.add/sub/mul, i64.add/sub/mul).
Tracks stack to ensure exactly one value of the right type is produced.
GLOBAL-INIT if true, restricts global.get to imported globals only."
  (let ((stack nil)) ; stack of types
    (dolist (instr expr)
      (etypecase instr
        (wasm-const
         (push (wasm-const-type instr) stack))
        (wasm-idx-op
         (case (wasm-idx-op-name instr)
           (:global.get
            (let ((idx (wasm-idx-op-index instr)))
              (when (>= idx (length all-global-types))
                (validation-error (format nil "unknown global ~D" idx)))
              (when (and global-init (>= idx num-import-globals))
                (validation-error "constant expression required"))
              (let ((gt (nth idx all-global-types)))
                (when (wasm-globaltype-mutable gt)
                  (validation-error "constant expression required"))
                (push (wasm-globaltype-valtype gt) stack))))
           (:ref.func
            (let ((idx (wasm-idx-op-index instr)))
              (when (>= idx total-funcs)
                (validation-error (format nil "unknown function ~D" idx)))
              (push :funcref stack)))
           (:ref.null
            ;; idx encodes the reftype: 0x70=funcref, 0x6F=externref
            (let ((idx (wasm-idx-op-index instr)))
              (push (cond ((= idx #x70) :funcref)
                          ((= idx #x6F) :externref)
                          (t :funcref))
                    stack)))
           (otherwise
            (validation-error "constant expression required"))))
        (wasm-op
         (case (wasm-op-name instr)
           (:ref.null
            (push :funcref stack))
           ;; Extended constant expressions: pop 2, push 1
           ((:i32.add :i32.sub :i32.mul)
            (when (< (length stack) 2)
              (validation-error "type mismatch"))
            (pop stack) (pop stack)
            (push :i32 stack))
           ((:i64.add :i64.sub :i64.mul)
            (when (< (length stack) 2)
              (validation-error "type mismatch"))
            (pop stack) (pop stack)
            (push :i64 stack))
           (otherwise
            (validation-error "constant expression required"))))
        (otherwise
         (validation-error "constant expression required"))))
    ;; Must produce exactly one value of the right type
    (when expected-type
      (unless (= (length stack) 1)
        (validation-error "type mismatch"))
      (when stack
        (unless (eq (car stack) expected-type)
          (validation-error "type mismatch"))))))

;;; ============================================================
;;; Helper: Get function type by index (including imports)
;;; ============================================================

(defun get-module-func-type (func-idx module)
  "Get the functype for function at FUNC-IDX (including imports)."
  (let ((num-import-funcs (count :func (wasm-module-imports module)
                                 :key #'wasm-import-kind)))
    (if (< func-idx num-import-funcs)
        ;; Import function
        (let ((import-idx 0))
          (dolist (imp (wasm-module-imports module))
            (when (eq (wasm-import-kind imp) :func)
              (when (= import-idx func-idx)
                (return-from get-module-func-type
                  (nth (wasm-import-desc imp) (wasm-module-types module))))
              (incf import-idx))))
        ;; Module function
        (let ((local-idx (- func-idx num-import-funcs)))
          (when (< local-idx (length (wasm-module-funcs module)))
            (let* ((func (nth local-idx (wasm-module-funcs module)))
                   (type-idx (wasm-func-type-index func)))
              (nth type-idx (wasm-module-types module))))))))

;;; ============================================================
;;; Function Validation
;;; ============================================================

(defun validate-function (func func-types module &optional declared-funcs)
  "Validate a single function's body.
FUNC is a wasm-func, FUNC-TYPES is the function's wasm-functype.
DECLARED-FUNCS is a list of function indices declared in element segments."
  (let* ((params (wasm-functype-params func-types))
         (results (wasm-functype-results func-types))
         (local-types (wasm-func-locals func))
         ;; Build locals vector: params ++ declared locals
         (all-locals (coerce (append params local-types) 'simple-vector))
         ;; Count imports by kind
         (num-import-funcs (count :func (wasm-module-imports module)
                                  :key #'wasm-import-kind))
         (num-import-tables (count :table (wasm-module-imports module)
                                   :key #'wasm-import-kind))
         (num-import-memories (count :memory (wasm-module-imports module)
                                     :key #'wasm-import-kind))
         (num-import-globals (count :global (wasm-module-imports module)
                                    :key #'wasm-import-kind))
         ;; Build function type list: imported funcs ++ module funcs
         (import-func-types
           (loop for imp in (wasm-module-imports module)
                 when (eq (wasm-import-kind imp) :func)
                 collect (nth (wasm-import-desc imp) (wasm-module-types module))))
         (module-func-types
           (loop for f in (wasm-module-funcs module)
                 collect (nth (wasm-func-type-index f) (wasm-module-types module))))
         (all-func-types (append import-func-types module-func-types))
         ;; Build table type list
         (import-table-types
           (loop for imp in (wasm-module-imports module)
                 when (eq (wasm-import-kind imp) :table)
                 collect (wasm-import-desc imp)))
         (all-table-types (append import-table-types (wasm-module-tables module)))
         ;; Build global type list
         (import-global-types
           (loop for imp in (wasm-module-imports module)
                 when (eq (wasm-import-kind imp) :global)
                 collect (wasm-import-desc imp)))
         (module-global-types
           (mapcar #'wasm-global-def-type (wasm-module-globals module)))
         (all-global-types (append import-global-types module-global-types))
         ;; Context
         (ctx (make-validation-context
               :types (wasm-module-types module)
               :funcs all-func-types
               :tables all-table-types
               :memories (+ num-import-memories (length (wasm-module-memories module)))
               :globals all-global-types
               :locals all-locals
               :num-data (length (wasm-module-data module))
               :num-elems (length (wasm-module-elements module))
               :declared-funcs declared-funcs)))
    ;; Push function frame
    (push-ctrl ctx :func nil results)
    ;; Validate body
    (validate-body (wasm-func-body func) ctx)
    ;; Pop function frame
    (pop-ctrl ctx)))

;;; ============================================================
;;; Module Validation Entry Point
;;; ============================================================

(defun validate-module (module)
  "Validate a complete Wasm module. Signals wasm-validation-error if invalid."
  (let* ((num-import-funcs (count :func (wasm-module-imports module)
                                  :key #'wasm-import-kind))
         (num-import-tables (count :table (wasm-module-imports module)
                                   :key #'wasm-import-kind))
         (num-import-memories (count :memory (wasm-module-imports module)
                                     :key #'wasm-import-kind))
         (num-import-globals (count :global (wasm-module-imports module)
                                    :key #'wasm-import-kind))
         (total-funcs (+ num-import-funcs (length (wasm-module-funcs module))))
         (total-tables (+ num-import-tables (length (wasm-module-tables module))))
         ;; Collect declared function references from:
         ;; 1. Element segments (direct indices and ref.func in init exprs)
         ;; 2. Global init expressions (ref.func operands)
         ;; 3. Exported functions
         (declared-funcs
           (let ((decl nil))
             ;; From element segments
             (dolist (es (wasm-module-elements module))
               (dolist (init (wasm-elem-init es))
                 (cond
                   ((integerp init) (pushnew init decl))
                   ((listp init)
                    (dolist (instr init)
                      (when (and (wasm-idx-op-p instr)
                                 (eq (wasm-idx-op-name instr) :ref.func))
                        (pushnew (wasm-idx-op-index instr) decl)))))))
             ;; From global init expressions
             (dolist (gd (wasm-module-globals module))
               (dolist (instr (wasm-global-def-init-expr gd))
                 (when (and (wasm-idx-op-p instr)
                            (eq (wasm-idx-op-name instr) :ref.func))
                   (pushnew (wasm-idx-op-index instr) decl))))
             ;; From exports (exported functions are declared)
             (dolist (exp (wasm-module-exports module))
               (when (eq (wasm-export-kind exp) :func)
                 (pushnew (wasm-export-index exp) decl)))
             decl))
         (total-memories (+ num-import-memories (length (wasm-module-memories module))))
         (total-globals (+ num-import-globals (length (wasm-module-globals module))))
         ;; Build global type list for const-expr validation
         (import-global-types
           (loop for imp in (wasm-module-imports module)
                 when (eq (wasm-import-kind imp) :global)
                 collect (wasm-import-desc imp)))
         (module-global-types
           (mapcar #'wasm-global-def-type (wasm-module-globals module)))
         (all-global-types (append import-global-types module-global-types)))

    ;; Validate import type indices
    (dolist (imp (wasm-module-imports module))
      (when (eq (wasm-import-kind imp) :func)
        (let ((type-idx (wasm-import-desc imp)))
          (when (>= type-idx (length (wasm-module-types module)))
            (validation-error (format nil "unknown type ~D" type-idx))))))

    ;; Validate each function body
    (dolist (func (wasm-module-funcs module))
      (let* ((type-idx (wasm-func-type-index func))
             (ft (nth type-idx (wasm-module-types module))))
        (unless ft
          (validation-error (format nil "unknown type index ~D" type-idx)))
        (validate-function func ft module declared-funcs)))

    ;; Validate start function
    (when (wasm-module-start module)
      (let ((start-idx (wasm-module-start module)))
        (when (>= start-idx total-funcs)
          (validation-error (format nil "unknown function ~D" start-idx)))
        ;; Start function must have signature () -> ()
        (let ((ft (get-module-func-type start-idx module)))
          (when ft
            (unless (and (null (wasm-functype-params ft))
                         (null (wasm-functype-results ft)))
              (validation-error "start function"))))))

    ;; Validate export indices
    (dolist (exp (wasm-module-exports module))
      (let ((kind (wasm-export-kind exp))
            (idx (wasm-export-index exp)))
        (case kind
          (:func (when (>= idx total-funcs)
                   (validation-error (format nil "unknown function ~D" idx))))
          (:table (when (>= idx total-tables)
                    (validation-error (format nil "unknown table ~D" idx))))
          (:memory (when (>= idx total-memories)
                     (validation-error (format nil "unknown memory ~D" idx))))
          (:global (when (>= idx total-globals)
                     (validation-error (format nil "unknown global ~D" idx)))))))

    ;; Validate data segments
    (dolist (ds (wasm-module-data module))
      (when (eq (wasm-data-mode ds) :active)
        (let ((mem-idx (wasm-data-memory-index ds)))
          (when (>= mem-idx total-memories)
            (validation-error (format nil "unknown memory ~D" mem-idx)))
          ;; Validate offset expression is constant and produces i32
          (validate-const-expr (wasm-data-offset-expr ds) :i32
                               all-global-types num-import-globals
                               total-funcs))))

    ;; Validate element segments
    (dolist (es (wasm-module-elements module))
      (when (eq (wasm-elem-mode es) :active)
        (let ((table-idx (wasm-elem-table-index es)))
          (when (>= table-idx total-tables)
            (validation-error (format nil "unknown table ~D" table-idx)))
          ;; Validate offset expression
          (validate-const-expr (wasm-elem-offset-expr es) :i32
                               all-global-types num-import-globals
                               total-funcs)))
      ;; Validate element init expressions
      (dolist (init (wasm-elem-init es))
        (cond
          ((listp init)
           (validate-const-expr init nil all-global-types num-import-globals total-funcs))
          ((integerp init)
           (when (>= init total-funcs)
             (validation-error (format nil "unknown function ~D" init)))))))

    ;; Validate global init expressions
    ;; Each global can only reference previously-defined imported globals
    (loop for gd in (wasm-module-globals module)
          do (validate-const-expr (wasm-global-def-init-expr gd)
                                  (wasm-globaltype-valtype (wasm-global-def-type gd))
                                  all-global-types num-import-globals
                                  total-funcs
                                  :global-init t))

    module))
