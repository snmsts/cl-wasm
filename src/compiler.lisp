;;;; compiler.lisp - Wasm-to-CL Compiler
;;;;
;;;; Compiles wasm functions to native CL closures at instantiation time.
;;;; Each wasm function becomes a CL lambda compiled via (compile nil form).
;;;; Stack is a simple-vector with fixnum sp, locals in a simple-vector.
;;;; Control flow uses block/tagbody/return-from/go.

(in-package #:cl-wasm)

(defvar *enable-compiler* t
  "When non-nil, compile wasm functions to native CL code at instantiation time.
Functions that fail to compile fall back to the interpreter.")

;;; ============================================================
;;; Compiler Environment
;;; ============================================================

(defstruct (cenv (:constructor make-cenv))
  (label-stack nil :type list)
  (label-counter 0 :type fixnum)
  (types nil :type list)
  (mi nil)
  (func-exit-tag '%func-exit%)
  (func-arity 0 :type fixnum)
  (local-types nil :type list))

(defun cenv-new-label (env prefix)
  "Generate a unique label symbol."
  (let ((n (incf (cenv-label-counter env))))
    (intern (format nil "%~A-~D%" prefix n) :cl-wasm)))

(defun cenv-push-block (env block-sym base-var br-arity)
  (push (list :block block-sym base-var br-arity) (cenv-label-stack env)))

(defun cenv-push-loop (env exit-sym start-tag base-var br-arity)
  (push (list :loop exit-sym start-tag base-var br-arity) (cenv-label-stack env)))

(defun cenv-pop-label (env)
  (pop (cenv-label-stack env)))

(defun cenv-get-label (env depth)
  (nth depth (cenv-label-stack env)))

;;; ============================================================
;;; Max Stack Depth Computation
;;; ============================================================

(defun compute-max-stack-depth (body types mi)
  "Compute the maximum operand stack depth for an instruction sequence."
  (let ((sp 0) (max-sp 0))
    (declare (type fixnum sp max-sp))
    (labels
        ((walk (instrs)
           (dolist (instr instrs)
             (etypecase instr
               (wasm-const
                (incf sp)
                (when (> sp max-sp) (setf max-sp sp)))
               (wasm-op (op-effect (wasm-op-name instr)))
               (wasm-idx-op (idx-effect (wasm-idx-op-name instr)
                                        (wasm-idx-op-index instr)))
               (wasm-block
                (let* ((bt (wasm-block-blocktype instr))
                       (pa (block-param-arity bt types))
                       (ra (block-arity bt types))
                       (saved-sp sp))
                  ;; body starts with params on stack
                  (walk (wasm-block-body instr))
                  ;; after block: base + ra
                  (setf sp (+ (- saved-sp pa) ra))
                  (when (> sp max-sp) (setf max-sp sp))))
               (wasm-if
                (let* ((bt (wasm-if-blocktype instr))
                       (pa (block-param-arity bt types))
                       (ra (block-arity bt types)))
                  (decf sp) ;; condition
                  (let ((base (- sp pa))
                        (saved-sp sp)
                        (saved-max max-sp))
                    ;; then
                    (walk (wasm-if-then-body instr))
                    (let ((then-max max-sp))
                      ;; else
                      (setf sp saved-sp max-sp saved-max)
                      (when (wasm-if-else-body instr)
                        (walk (wasm-if-else-body instr)))
                      (setf max-sp (max then-max max-sp)))
                    (setf sp (+ base ra))
                    (when (> sp max-sp) (setf max-sp sp)))))
               (wasm-memop (memop-effect (wasm-memop-name instr)))
               (wasm-br-table (decf sp))
               (wasm-call-indirect
                (let ((ft (nth (wasm-call-indirect-type-index instr) types)))
                  (decf sp) ;; table index
                  (decf sp (length (wasm-functype-params ft)))
                  (incf sp (length (wasm-functype-results ft)))
                  (when (> sp max-sp) (setf max-sp sp))))
               (wasm-select-typed (decf sp 2))
               (wasm-memory-size
                (incf sp)
                (when (> sp max-sp) (setf max-sp sp)))
               (wasm-memory-grow nil) ;; net 0
               (wasm-dual-idx-op (decf sp 3)))))
         (op-effect (name)
           (case name
             ((:nop :unreachable) nil)
             (:drop (decf sp))
             (:select (decf sp 2))
             (:return nil)
             ((:memory.copy :memory.fill) (decf sp 3))
             (t (if (unary-op-p name)
                    nil
                    (decf sp)))))
         (idx-effect (name idx)
           (case name
             ((:local.get :global.get :ref.null :ref.func :table.size)
              (incf sp) (when (> sp max-sp) (setf max-sp sp)))
             ((:local.set :global.set :data.drop :elem.drop)
              (decf sp))
             (:local.tee nil)
             (:br nil)
             (:br_if (decf sp))
             (:call
              (let* ((fi (module-instance-get-func mi idx))
                     (ft (wasm-func-instance-type fi)))
                (decf sp (length (wasm-functype-params ft)))
                (incf sp (length (wasm-functype-results ft)))
                (when (> sp max-sp) (setf max-sp sp))))
             (:table.get nil)
             (:table.set (decf sp 2))
             (:table.grow (decf sp))
             (:table.fill (decf sp 3))
             (:memory.init (decf sp 3))
             (otherwise nil)))
         (memop-effect (name)
           (if (load-memop-p name)
               nil ;; pop addr, push value: net 0
               (decf sp 2))) ;; stores: pop value + addr
         (unary-op-p (name)
           (member name
                   '(:i32.eqz :i64.eqz
                     :i32.clz :i32.ctz :i32.popcnt
                     :i64.clz :i64.ctz :i64.popcnt
                     :f32.abs :f32.neg :f32.ceil :f32.floor
                     :f32.trunc :f32.nearest :f32.sqrt
                     :f64.abs :f64.neg :f64.ceil :f64.floor
                     :f64.trunc :f64.nearest :f64.sqrt
                     :i32.wrap_i64 :i64.extend_i32_s :i64.extend_i32_u
                     :i32.extend8_s :i32.extend16_s
                     :i64.extend8_s :i64.extend16_s :i64.extend32_s
                     :i32.trunc_f32_s :i32.trunc_f32_u
                     :i32.trunc_f64_s :i32.trunc_f64_u
                     :i64.trunc_f32_s :i64.trunc_f32_u
                     :i64.trunc_f64_s :i64.trunc_f64_u
                     :i32.trunc_sat_f32_s :i32.trunc_sat_f32_u
                     :i32.trunc_sat_f64_s :i32.trunc_sat_f64_u
                     :i64.trunc_sat_f32_s :i64.trunc_sat_f32_u
                     :i64.trunc_sat_f64_s :i64.trunc_sat_f64_u
                     :f32.convert_i32_s :f32.convert_i32_u
                     :f32.convert_i64_s :f32.convert_i64_u
                     :f64.convert_i32_s :f64.convert_i32_u
                     :f64.convert_i64_s :f64.convert_i64_u
                     :f32.demote_f64 :f64.promote_f32
                     :i32.reinterpret_f32 :i64.reinterpret_f64
                     :f32.reinterpret_i32 :f64.reinterpret_i64
                     :ref.is_null)))
         (load-memop-p (name)
           (let ((s (symbol-name name)))
             (or (search "LOAD" s) (search "load" s)))))
      (walk body))
    (max (+ max-sp 4) 4)))

;;; ============================================================
;;; Entry Point
;;; ============================================================

(defun make-tagged-wrapper (raw-fn num-params param-types num-results result-types)
  "Create a tagged-convention wrapper around a raw compiled function.
The wrapper unpacks tagged args, calls the raw function, and packs results."
  (let ((tmp-size (max num-params num-results 1)))
    (lambda (tagged-args)
      (let ((tmp-stk (make-array tmp-size)))
        (declare (dynamic-extent tmp-stk)
                 (type simple-vector tmp-stk))
        ;; Unpack tagged args to tmp stack
        (when (> num-params 0)
          (let ((i 0))
            (declare (type fixnum i))
            (dolist (arg tagged-args)
              (when (>= i num-params) (return))
              (setf (svref tmp-stk i) (cdr arg))
              (incf i))))
        ;; Call raw function
        (funcall raw-fn tmp-stk num-params)
        ;; Pack results
        (case num-results
          (0 nil)
          (1 (list (cons (car result-types) (svref tmp-stk 0))))
          (t (loop for i from 0 below num-results
                   for rt in result-types
                   collect (cons rt (svref tmp-stk i)))))))))

(defun compile-wasm-function (func-instance)
  "Compile a wasm function instance to native CL closures.
Returns two values: a host-function (tagged calling convention) and
a raw function (caller-stk caller-sp) -> new-sp for direct calls."
  (let* ((mi (wasm-func-instance-module-instance func-instance))
         (code (wasm-func-instance-code func-instance))
         (ftype (wasm-func-instance-type func-instance))
         (param-types (wasm-functype-params ftype))
         (result-types (wasm-functype-results ftype))
         (local-types (wasm-func-locals code))
         (body (wasm-func-body code))
         (num-params (length param-types))
         (num-locals (+ num-params (length local-types)))
         (num-results (length result-types))
         (types (wasm-module-instance-types mi))
         (max-depth (compute-max-stack-depth body types mi))
         (all-local-types (append param-types local-types))
         (env (make-cenv :types types
                         :mi mi
                         :func-exit-tag '%func-exit%
                         :func-arity num-results
                         :local-types all-local-types)))
    ;; Push implicit function body label
    (cenv-push-block env '%func-exit% 0 num-results)
    ;; Generate body forms
    (let* ((body-forms (emit-body body env))
           ;; Local initialization (non-param locals)
           (init-forms
             (loop for i from num-params below num-locals
                   for lt in local-types
                   collect `(setf (svref %locals% ,i)
                                  ,(if (member lt '(:funcref :externref)) nil 0))))
           ;; Raw function: reads args from caller stack, writes results back
           (raw-unpack
             (when (> num-params 0)
               `((let ((%arg-base% (- %caller-sp% ,num-params)))
                   (dotimes (%i% ,num-params)
                     (setf (svref %locals% %i%)
                           (svref %caller-stk% (+ %arg-base% %i%))))))))
           (raw-result
             (cond
               ((zerop num-results)
                `(- %caller-sp% ,num-params))
               ((= num-results 1)
                `(let ((%res-base% (- %caller-sp% ,num-params)))
                   (setf (svref %caller-stk% %res-base%) (svref %stk% (1- %sp%)))
                   (1+ %res-base%)))
               (t
                `(let ((%res-base% (- %caller-sp% ,num-params))
                       (%rbase% (- %sp% ,num-results)))
                   (dotimes (%i% ,num-results)
                     (setf (svref %caller-stk% (+ %res-base% %i%))
                           (svref %stk% (+ %rbase% %i%))))
                   (+ %res-base% ,num-results)))))
           ;; Form: outer closure captures module state, returns raw function
           (form
             `(lambda (%mi% %mem% %funcs% %globals% %tables% %types%)
                (declare (ignorable %mi% %mem% %funcs% %globals% %tables% %types%)
                         (type (or null wasm-memory-instance) %mem%)
                         (type simple-vector %funcs% %globals% %tables%)
                         (type list %types%))
                (lambda (%caller-stk% %caller-sp%)
                  (declare (type simple-vector %caller-stk%)
                           (type fixnum %caller-sp%))
                  (let ((%stk% (make-array ,max-depth))
                        (%locals% (make-array ,num-locals))
                        (%sp% 0))
                    (declare (dynamic-extent %stk% %locals%)
                             (type simple-vector %stk% %locals%)
                             (type fixnum %sp%)
                             (optimize (speed 3) (safety 1)))
                    ,@raw-unpack
                    ,@init-forms
                    (block %func-exit%
                      ,@body-forms)
                    ,raw-result)))))
      ;; Compile raw function
      (let* ((maker (compile nil form))
             (mem (when (> (length (wasm-module-instance-memories mi)) 0)
                    (module-instance-get-memory mi 0)))
             (funcs (wasm-module-instance-funcs mi))
             (globals (wasm-module-instance-globals mi))
             (tables (wasm-module-instance-tables mi))
             (raw (funcall maker mi mem funcs globals tables types))
             ;; Build tagged wrapper around raw function
             (tagged (make-tagged-wrapper raw num-params param-types
                                          num-results result-types)))
        (values tagged raw)))))

;;; ============================================================
;;; Body Emission
;;; ============================================================

(defun emit-body (instrs env)
  "Compile a list of instructions to CL forms."
  (let ((forms nil))
    (dolist (instr instrs (nreverse forms))
      (dolist (form (emit-instruction instr env))
        (push form forms)))))

(defun emit-instruction (instr env)
  "Compile a single instruction. Returns a list of CL forms."
  (etypecase instr
    (wasm-const      (emit-const instr))
    (wasm-op         (emit-op instr env))
    (wasm-idx-op     (emit-idx-op instr env))
    (wasm-block      (emit-block instr env))
    (wasm-if         (emit-if instr env))
    (wasm-memop      (emit-memop instr))
    (wasm-br-table   (emit-br-table instr env))
    (wasm-call-indirect (emit-call-indirect instr env))
    (wasm-select-typed (emit-select))
    (wasm-memory-size (emit-memory-size))
    (wasm-memory-grow (emit-memory-grow))
    (wasm-dual-idx-op (emit-dual-idx-op instr env))))

;;; ============================================================
;;; Constants
;;; ============================================================

(defun emit-const (instr)
  (let ((type (wasm-const-type instr))
        (value (wasm-const-value instr)))
    (let ((raw (case type
                 (:i32 (i32-val value))
                 (:i64 (i64-val value))
                 (otherwise value))))
      (list `(progn (setf (svref %stk% %sp%) ,raw) (incf %sp%))))))

;;; ============================================================
;;; Select
;;; ============================================================

(defun emit-select ()
  (list `(let* ((%c% (svref %stk% (- %sp% 1)))
                (%v2% (svref %stk% (- %sp% 2)))
                (%v1% (svref %stk% (- %sp% 3))))
           (setf (svref %stk% (- %sp% 3))
                 (if (not (zerop %c%)) %v1% %v2%))
           (decf %sp% 2))))

;;; ============================================================
;;; Memory Size / Grow
;;; ============================================================

(defun emit-memory-size ()
  (list `(progn (setf (svref %stk% %sp%) (memory-size %mem%)) (incf %sp%))))

(defun emit-memory-grow ()
  (list `(let* ((%delta% (svref %stk% (1- %sp%)))
                (%result% (memory-grow %mem% %delta%)))
           (setf (svref %stk% (1- %sp%))
                 (if (= %result% -1) ,(i32-val -1) %result%)))))

;;; ============================================================
;;; Simple Operations (wasm-op)
;;; ============================================================

(defun emit-op (instr env)
  (let ((name (wasm-op-name instr)))
    (case name
      (:nop nil)
      (:unreachable (list `(trap "unreachable")))
      (:drop (list `(decf %sp%)))
      (:select (emit-select))
      (:return (list `(return-from %func-exit%)))

      ;; i32 arithmetic
      (:i32.add (emit-i32-binop '+))
      (:i32.sub (emit-i32-binop '-))
      (:i32.mul (emit-i32-binop '*))
      (:i32.div_s (emit-i32-divrem 'div-s))
      (:i32.div_u (emit-i32-divrem 'div-u))
      (:i32.rem_s (emit-i32-divrem 'rem-s))
      (:i32.rem_u (emit-i32-divrem 'rem-u))
      (:i32.and (emit-i32-logic 'logand))
      (:i32.or  (emit-i32-logic 'logior))
      (:i32.xor (emit-i32-logic 'logxor))
      (:i32.shl
       ;; ash result can overflow fixnum (up to 2^63-2^31), but i32-val brings it back
       (list `(progn
                (decf %sp%)
                (setf (svref %stk% (1- %sp%))
                      (the fixnum
                           (i32-val (ash (the fixnum (svref %stk% (1- %sp%)))
                                         (the fixnum (logand (the fixnum (svref %stk% %sp%)) 31)))))))))
      (:i32.shr_u
       ;; Right shift always reduces value; all values are fixnum
       (list `(progn
                (decf %sp%)
                (setf (svref %stk% (1- %sp%))
                      (the fixnum
                           (ash (the fixnum (svref %stk% (1- %sp%)))
                                (- (the fixnum (logand (the fixnum (svref %stk% %sp%)) 31)))))))))
      (:i32.shr_s
       ;; Signed right shift: all values fit in fixnum
       (list `(progn
                (decf %sp%)
                (setf (svref %stk% (1- %sp%))
                      (the fixnum
                           (i32-val (ash (the fixnum (i32-signed (the fixnum (svref %stk% (1- %sp%)))))
                                         (- (the fixnum (logand (the fixnum (svref %stk% %sp%)) 31))))))))))
      (:i32.rotl
       (list `(progn
                (decf %sp%)
                (let ((%b% (the fixnum (logand (the fixnum (svref %stk% %sp%)) 31)))
                      (%a% (the fixnum (svref %stk% (1- %sp%)))))
                  (setf (svref %stk% (1- %sp%))
                        (the fixnum (i32-val (logior (ash %a% %b%) (ash %a% (- %b% 32))))))))))
      (:i32.rotr
       (list `(progn
                (decf %sp%)
                (let ((%b% (the fixnum (logand (the fixnum (svref %stk% %sp%)) 31)))
                      (%a% (the fixnum (svref %stk% (1- %sp%)))))
                  (setf (svref %stk% (1- %sp%))
                        (the fixnum (i32-val (logior (ash %a% (- %b%)) (ash %a% (- 32 %b%))))))))))
      (:i32.clz
       (list `(setf (svref %stk% (1- %sp%))
                    (the fixnum (count-leading-zeros (the fixnum (svref %stk% (1- %sp%))) 32)))))
      (:i32.ctz
       (list `(setf (svref %stk% (1- %sp%))
                    (the fixnum (count-trailing-zeros (the fixnum (svref %stk% (1- %sp%))) 32)))))
      (:i32.popcnt
       (list `(setf (svref %stk% (1- %sp%))
                    (the fixnum (logcount (the fixnum (svref %stk% (1- %sp%))))))))

      ;; i32 comparison
      (:i32.eqz (list `(setf (svref %stk% (1- %sp%))
                              (if (zerop (the fixnum (svref %stk% (1- %sp%)))) 1 0))))
      (:i32.eq  (emit-cmp '= nil nil t))
      (:i32.ne  (emit-cmp '/= nil nil t))
      (:i32.lt_s (emit-cmp '< 'i32-signed nil t))
      (:i32.lt_u (emit-cmp '< nil nil t))
      (:i32.gt_s (emit-cmp '> 'i32-signed nil t))
      (:i32.gt_u (emit-cmp '> nil nil t))
      (:i32.le_s (emit-cmp '<= 'i32-signed nil t))
      (:i32.le_u (emit-cmp '<= nil nil t))
      (:i32.ge_s (emit-cmp '>= 'i32-signed nil t))
      (:i32.ge_u (emit-cmp '>= nil nil t))

      ;; i64 arithmetic
      (:i64.add (emit-i64-binop '+))
      (:i64.sub (emit-i64-binop '-))
      (:i64.mul (emit-i64-binop '*))
      (:i64.div_s (emit-i64-divrem 'div-s))
      (:i64.div_u (emit-i64-divrem 'div-u))
      (:i64.rem_s (emit-i64-divrem 'rem-s))
      (:i64.rem_u (emit-i64-divrem 'rem-u))
      (:i64.and (emit-i64-logic 'logand))
      (:i64.or  (emit-i64-logic 'logior))
      (:i64.xor (emit-i64-logic 'logxor))
      (:i64.shl
       (list `(progn
                (decf %sp%)
                (setf (svref %stk% (1- %sp%))
                      (i64-val (ash (svref %stk% (1- %sp%))
                                    (logand (svref %stk% %sp%) 63)))))))
      (:i64.shr_u
       (list `(progn
                (decf %sp%)
                (setf (svref %stk% (1- %sp%))
                      (ash (svref %stk% (1- %sp%))
                           (- (logand (svref %stk% %sp%) 63)))))))
      (:i64.shr_s
       (list `(progn
                (decf %sp%)
                (setf (svref %stk% (1- %sp%))
                      (i64-val (ash (i64-signed (svref %stk% (1- %sp%)))
                                    (- (logand (svref %stk% %sp%) 63))))))))
      (:i64.rotl
       (list `(progn
                (decf %sp%)
                (let ((%b% (logand (svref %stk% %sp%) 63))
                      (%a% (svref %stk% (1- %sp%))))
                  (setf (svref %stk% (1- %sp%))
                        (i64-val (logior (ash %a% %b%) (ash %a% (- %b% 64)))))))))
      (:i64.rotr
       (list `(progn
                (decf %sp%)
                (let ((%b% (logand (svref %stk% %sp%) 63))
                      (%a% (svref %stk% (1- %sp%))))
                  (setf (svref %stk% (1- %sp%))
                        (i64-val (logior (ash %a% (- %b%)) (ash %a% (- 64 %b%)))))))))
      (:i64.clz
       (list `(setf (svref %stk% (1- %sp%))
                    (count-leading-zeros (svref %stk% (1- %sp%)) 64))))
      (:i64.ctz
       (list `(setf (svref %stk% (1- %sp%))
                    (count-trailing-zeros (svref %stk% (1- %sp%)) 64))))
      (:i64.popcnt
       (list `(setf (svref %stk% (1- %sp%))
                    (logcount (svref %stk% (1- %sp%))))))

      ;; i64 comparison
      (:i64.eqz (list `(setf (svref %stk% (1- %sp%))
                              (if (zerop (svref %stk% (1- %sp%))) 1 0))))
      (:i64.eq  (emit-cmp '= nil nil))
      (:i64.ne  (emit-cmp '/= nil nil))
      (:i64.lt_s (emit-cmp '< 'i64-signed nil))
      (:i64.lt_u (emit-cmp '< nil nil))
      (:i64.gt_s (emit-cmp '> 'i64-signed nil))
      (:i64.gt_u (emit-cmp '> nil nil))
      (:i64.le_s (emit-cmp '<= 'i64-signed nil))
      (:i64.le_u (emit-cmp '<= nil nil))
      (:i64.ge_s (emit-cmp '>= 'i64-signed nil))
      (:i64.ge_u (emit-cmp '>= nil nil))

      ;; f32 operations
      (:f32.abs     (emit-f-unop 'f32-abs-op))
      (:f32.neg     (emit-f-unop 'f32-neg-op))
      (:f32.ceil    (emit-f-unop 'f32-ceil-op))
      (:f32.floor   (emit-f-unop 'f32-floor-op))
      (:f32.trunc   (emit-f-unop 'f32-trunc-op))
      (:f32.nearest (emit-f-unop 'f32-nearest-op))
      (:f32.sqrt    (emit-f-unop 'f32-sqrt-op))
      (:f32.add     (emit-f-binop 'f32-add-op))
      (:f32.sub     (emit-f-binop 'f32-sub-op))
      (:f32.mul     (emit-f-binop 'f32-mul-op))
      (:f32.div     (emit-f-binop 'f32-div-op))
      (:f32.min     (emit-f-binop 'f32-min-op))
      (:f32.max     (emit-f-binop 'f32-max-op))
      (:f32.copysign (emit-f-binop 'f32-copysign-op))
      (:f32.eq  (emit-cmp nil nil 'f32-eq-op))
      (:f32.ne  (emit-cmp nil nil 'f32-ne-op))
      (:f32.lt  (emit-cmp nil nil 'f32-lt-op))
      (:f32.gt  (emit-cmp nil nil 'f32-gt-op))
      (:f32.le  (emit-cmp nil nil 'f32-le-op))
      (:f32.ge  (emit-cmp nil nil 'f32-ge-op))

      ;; f64 operations
      (:f64.abs     (emit-f-unop 'f64-abs-op))
      (:f64.neg     (emit-f-unop 'f64-neg-op))
      (:f64.ceil    (emit-f-unop 'f64-ceil-op))
      (:f64.floor   (emit-f-unop 'f64-floor-op))
      (:f64.trunc   (emit-f-unop 'f64-trunc-op))
      (:f64.nearest (emit-f-unop 'f64-nearest-op))
      (:f64.sqrt    (emit-f-unop 'f64-sqrt-op))
      (:f64.add     (emit-f-binop 'f64-add-op))
      (:f64.sub     (emit-f-binop 'f64-sub-op))
      (:f64.mul     (emit-f-binop 'f64-mul-op))
      (:f64.div     (emit-f-binop 'f64-div-op))
      (:f64.min     (emit-f-binop 'f64-min-op))
      (:f64.max     (emit-f-binop 'f64-max-op))
      (:f64.copysign (emit-f-binop 'f64-copysign-op))
      (:f64.eq  (emit-cmp nil nil 'f64-eq-op))
      (:f64.ne  (emit-cmp nil nil 'f64-ne-op))
      (:f64.lt  (emit-cmp nil nil 'f64-lt-op))
      (:f64.gt  (emit-cmp nil nil 'f64-gt-op))
      (:f64.le  (emit-cmp nil nil 'f64-le-op))
      (:f64.ge  (emit-cmp nil nil 'f64-ge-op))

      ;; Conversions
      (:i32.wrap_i64
       (list `(setf (svref %stk% (1- %sp%))
                    (the fixnum (i32-val (svref %stk% (1- %sp%)))))))
      (:i64.extend_i32_s
       (list `(setf (svref %stk% (1- %sp%))
                    (i64-val (i32-signed (svref %stk% (1- %sp%)))))))
      (:i64.extend_i32_u
       (list `(setf (svref %stk% (1- %sp%))
                    (svref %stk% (1- %sp%)))))
      (:i32.extend8_s
       (list `(let* ((%v% (logand (svref %stk% (1- %sp%)) #xFF))
                     (%sv% (if (>= %v% 128) (- %v% 256) %v%)))
                (setf (svref %stk% (1- %sp%)) (i32-val %sv%)))))
      (:i32.extend16_s
       (list `(let* ((%v% (logand (svref %stk% (1- %sp%)) #xFFFF))
                     (%sv% (if (>= %v% 32768) (- %v% 65536) %v%)))
                (setf (svref %stk% (1- %sp%)) (i32-val %sv%)))))
      (:i64.extend8_s
       (list `(let* ((%v% (logand (svref %stk% (1- %sp%)) #xFF))
                     (%sv% (if (>= %v% 128) (- %v% 256) %v%)))
                (setf (svref %stk% (1- %sp%)) (i64-val %sv%)))))
      (:i64.extend16_s
       (list `(let* ((%v% (logand (svref %stk% (1- %sp%)) #xFFFF))
                     (%sv% (if (>= %v% 32768) (- %v% 65536) %v%)))
                (setf (svref %stk% (1- %sp%)) (i64-val %sv%)))))
      (:i64.extend32_s
       (list `(let* ((%v% (logand (svref %stk% (1- %sp%)) #xFFFFFFFF))
                     (%sv% (if (>= %v% #x80000000) (- %v% #x100000000) %v%)))
                (setf (svref %stk% (1- %sp%)) (i64-val %sv%)))))

      ;; Float-Int conversions (use interpreter helpers)
      (:i32.trunc_f32_s (emit-trunc-conv :f32 :i32 t))
      (:i32.trunc_f32_u (emit-trunc-conv :f32 :i32 nil))
      (:i32.trunc_f64_s (emit-trunc-conv :f64 :i32 t))
      (:i32.trunc_f64_u (emit-trunc-conv :f64 :i32 nil))
      (:i64.trunc_f32_s (emit-trunc-conv :f32 :i64 t))
      (:i64.trunc_f32_u (emit-trunc-conv :f32 :i64 nil))
      (:i64.trunc_f64_s (emit-trunc-conv :f64 :i64 t))
      (:i64.trunc_f64_u (emit-trunc-conv :f64 :i64 nil))

      ;; Saturating truncation
      (:i32.trunc_sat_f32_s (emit-trunc-sat-conv :f32 :i32 t))
      (:i32.trunc_sat_f32_u (emit-trunc-sat-conv :f32 :i32 nil))
      (:i32.trunc_sat_f64_s (emit-trunc-sat-conv :f64 :i32 t))
      (:i32.trunc_sat_f64_u (emit-trunc-sat-conv :f64 :i32 nil))
      (:i64.trunc_sat_f32_s (emit-trunc-sat-conv :f32 :i64 t))
      (:i64.trunc_sat_f32_u (emit-trunc-sat-conv :f32 :i64 nil))
      (:i64.trunc_sat_f64_s (emit-trunc-sat-conv :f64 :i64 t))
      (:i64.trunc_sat_f64_u (emit-trunc-sat-conv :f64 :i64 nil))

      ;; Int-Float conversions
      (:f32.convert_i32_s (emit-int-to-float-conv :i32 :f32 t))
      (:f32.convert_i32_u (emit-int-to-float-conv :i32 :f32 nil))
      (:f32.convert_i64_s (emit-int-to-float-conv :i64 :f32 t))
      (:f32.convert_i64_u (emit-int-to-float-conv :i64 :f32 nil))
      (:f64.convert_i32_s (emit-int-to-float-conv :i32 :f64 t))
      (:f64.convert_i32_u (emit-int-to-float-conv :i32 :f64 nil))
      (:f64.convert_i64_s (emit-int-to-float-conv :i64 :f64 t))
      (:f64.convert_i64_u (emit-int-to-float-conv :i64 :f64 nil))

      ;; Float conversions
      (:f32.demote_f64
       (list `(let* ((%bits% (svref %stk% (1- %sp%)))
                     (%f% (f64-bits-to-float %bits%)))
                (setf (svref %stk% (1- %sp%))
                      (if (integerp %f%)
                          (cond ((f64-nan-p %bits%) +f32-canonical-nan+)
                                ((logbitp 63 %bits%) (logior +f32-sign-bit+ +f32-exponent-mask+))
                                (t +f32-exponent-mask+))
                          (float-to-f32-bits (coerce %f% 'single-float)))))))
      (:f64.promote_f32
       (list `(let* ((%bits% (svref %stk% (1- %sp%)))
                     (%f% (f32-bits-to-float %bits%)))
                (setf (svref %stk% (1- %sp%))
                      (if (integerp %f%)
                          (cond ((f32-nan-p %bits%) +f64-canonical-nan+)
                                ((logbitp 31 %bits%) (logior +f64-sign-bit+ +f64-exponent-mask+))
                                (t +f64-exponent-mask+))
                          (float-to-f64-bits (coerce %f% 'double-float)))))))

      ;; Reinterpretations (raw bits already, just pass through)
      (:i32.reinterpret_f32 nil)
      (:i64.reinterpret_f64 nil)
      (:f32.reinterpret_i32
       (list `(setf (svref %stk% (1- %sp%))
                    (logand (svref %stk% (1- %sp%)) #xFFFFFFFF))))
      (:f64.reinterpret_i64
       (list `(setf (svref %stk% (1- %sp%))
                    (logand (svref %stk% (1- %sp%)) #xFFFFFFFFFFFFFFFF))))

      ;; Reference instructions
      (:ref.is_null
       (list `(setf (svref %stk% (1- %sp%))
                    (if (null (svref %stk% (1- %sp%))) 1 0))))

      ;; Bulk memory
      (:memory.copy
       (list `(let* ((%n% (svref %stk% (- %sp% 1)))
                     (%s% (svref %stk% (- %sp% 2)))
                     (%d% (svref %stk% (- %sp% 3))))
                (memory-copy %mem% %d% %s% %n%)
                (decf %sp% 3))))
      (:memory.fill
       (list `(let* ((%n% (svref %stk% (- %sp% 1)))
                     (%val% (svref %stk% (- %sp% 2)))
                     (%d% (svref %stk% (- %sp% 3))))
                (memory-fill %mem% %d% %val% %n%)
                (decf %sp% 3))))

      (otherwise
       (error "Compiler: unsupported op ~S" name)))))

;;; ============================================================
;;; Arithmetic/Comparison Helpers
;;; ============================================================

;;; On 64-bit SBCL, fixnum is 63 bits, so all i32 values (0..4294967295) fit.
;;; Adding fixnum declarations helps SBCL generate unboxed arithmetic.

(defun emit-i32-binop (op)
  ;; For + and -, intermediate fits in fixnum (max 2*4294967295 < 2^62).
  ;; For *, intermediate can overflow fixnum (max ~1.8*10^19 > 2^62).
  (if (member op '(+ -))
      (list `(progn
               (decf %sp%)
               (setf (svref %stk% (1- %sp%))
                     (the fixnum
                          (logand (the fixnum
                                       (,op (the fixnum (svref %stk% (1- %sp%)))
                                            (the fixnum (svref %stk% %sp%))))
                                  #xFFFFFFFF)))))
      (list `(progn
               (decf %sp%)
               (setf (svref %stk% (1- %sp%))
                     (the fixnum
                          (logand (,op (the fixnum (svref %stk% (1- %sp%)))
                                       (the fixnum (svref %stk% %sp%)))
                                  #xFFFFFFFF)))))))

(defun emit-i32-logic (op)
  (list `(progn
           (decf %sp%)
           (setf (svref %stk% (1- %sp%))
                 (the fixnum
                      (,op (the fixnum (svref %stk% (1- %sp%)))
                           (the fixnum (svref %stk% %sp%))))))))

(defun emit-i64-binop (op)
  (list `(progn
           (decf %sp%)
           (setf (svref %stk% (1- %sp%))
                 (i64-val (,op (svref %stk% (1- %sp%))
                               (svref %stk% %sp%)))))))

(defun emit-i64-logic (op)
  (list `(progn
           (decf %sp%)
           (setf (svref %stk% (1- %sp%))
                 (,op (svref %stk% (1- %sp%))
                      (svref %stk% %sp%))))))

(defun emit-i32-divrem (kind)
  (list
   (ecase kind
     (div-s
      `(progn
         (decf %sp%)
         (let ((%b% (the fixnum (i32-signed (the fixnum (svref %stk% %sp%)))))
               (%a% (the fixnum (i32-signed (the fixnum (svref %stk% (1- %sp%)))))))
           (when (zerop %b%) (trap "integer divide by zero"))
           (when (and (= %a% ,(- #x80000000)) (= %b% -1))
             (trap "integer overflow"))
           (setf (svref %stk% (1- %sp%)) (the fixnum (i32-val (truncate %a% %b%)))))))
     (div-u
      `(progn
         (decf %sp%)
         (let ((%b% (the fixnum (svref %stk% %sp%)))
               (%a% (the fixnum (svref %stk% (1- %sp%)))))
           (when (zerop %b%) (trap "integer divide by zero"))
           (setf (svref %stk% (1- %sp%)) (the fixnum (truncate %a% %b%))))))
     (rem-s
      `(progn
         (decf %sp%)
         (let ((%b% (the fixnum (i32-signed (the fixnum (svref %stk% %sp%)))))
               (%a% (the fixnum (i32-signed (the fixnum (svref %stk% (1- %sp%)))))))
           (when (zerop %b%) (trap "integer divide by zero"))
           (setf (svref %stk% (1- %sp%))
                 (if (and (= %a% ,(- #x80000000)) (= %b% -1))
                     0
                     (the fixnum (i32-val (rem %a% %b%))))))))
     (rem-u
      `(progn
         (decf %sp%)
         (let ((%b% (the fixnum (svref %stk% %sp%)))
               (%a% (the fixnum (svref %stk% (1- %sp%)))))
           (when (zerop %b%) (trap "integer divide by zero"))
           (setf (svref %stk% (1- %sp%)) (the fixnum (rem %a% %b%)))))))))

(defun emit-i64-divrem (kind)
  (list
   (ecase kind
     (div-s
      `(progn
         (decf %sp%)
         (let ((%b% (i64-signed (svref %stk% %sp%)))
               (%a% (i64-signed (svref %stk% (1- %sp%)))))
           (when (zerop %b%) (trap "integer divide by zero"))
           (when (and (= %a% ,(- #x8000000000000000)) (= %b% -1))
             (trap "integer overflow"))
           (setf (svref %stk% (1- %sp%)) (i64-val (truncate %a% %b%))))))
     (div-u
      `(progn
         (decf %sp%)
         (let ((%b% (svref %stk% %sp%))
               (%a% (svref %stk% (1- %sp%))))
           (when (zerop %b%) (trap "integer divide by zero"))
           (setf (svref %stk% (1- %sp%)) (truncate %a% %b%)))))
     (rem-s
      `(progn
         (decf %sp%)
         (let ((%b% (i64-signed (svref %stk% %sp%)))
               (%a% (i64-signed (svref %stk% (1- %sp%)))))
           (when (zerop %b%) (trap "integer divide by zero"))
           (setf (svref %stk% (1- %sp%))
                 (if (and (= %a% ,(- #x8000000000000000)) (= %b% -1))
                     0
                     (i64-val (rem %a% %b%)))))))
     (rem-u
      `(progn
         (decf %sp%)
         (let ((%b% (svref %stk% %sp%))
               (%a% (svref %stk% (1- %sp%))))
           (when (zerop %b%) (trap "integer divide by zero"))
           (setf (svref %stk% (1- %sp%)) (rem %a% %b%))))))))

(defun emit-cmp (cl-op sign-fn custom-fn &optional fixnum-p)
  "Emit comparison. If CUSTOM-FN is non-nil, use it as a 2-arg predicate.
Otherwise use CL-OP with optional SIGN-FN applied to both operands.
When FIXNUM-P is true, declare operands as fixnum (safe for i32)."
  (list
   (if custom-fn
       `(progn
          (decf %sp%)
          (setf (svref %stk% (1- %sp%))
                (if (,custom-fn (svref %stk% (1- %sp%)) (svref %stk% %sp%)) 1 0)))
       (if sign-fn
           (if fixnum-p
               `(progn
                  (decf %sp%)
                  (setf (svref %stk% (1- %sp%))
                        (if (,cl-op (the fixnum (,sign-fn (the fixnum (svref %stk% (1- %sp%)))))
                                    (the fixnum (,sign-fn (the fixnum (svref %stk% %sp%)))))
                            1 0)))
               `(progn
                  (decf %sp%)
                  (setf (svref %stk% (1- %sp%))
                        (if (,cl-op (,sign-fn (svref %stk% (1- %sp%)))
                                    (,sign-fn (svref %stk% %sp%)))
                            1 0))))
           (if fixnum-p
               `(progn
                  (decf %sp%)
                  (setf (svref %stk% (1- %sp%))
                        (if (,cl-op (the fixnum (svref %stk% (1- %sp%)))
                                    (the fixnum (svref %stk% %sp%)))
                            1 0)))
               `(progn
                  (decf %sp%)
                  (setf (svref %stk% (1- %sp%))
                        (if (,cl-op (svref %stk% (1- %sp%)) (svref %stk% %sp%))
                            1 0))))))))

(defun emit-f-unop (fn)
  (list `(setf (svref %stk% (1- %sp%))
               (,fn (svref %stk% (1- %sp%))))))

(defun emit-f-binop (fn)
  (list `(progn
           (decf %sp%)
           (setf (svref %stk% (1- %sp%))
                 (,fn (svref %stk% (1- %sp%)) (svref %stk% %sp%))))))

;;; ============================================================
;;; Conversion Helpers
;;; ============================================================

(defun emit-trunc-conv (from-type to-type signed-p)
  "Emit float-to-int truncation conversion."
  (list `(%compiled-trunc-f-to-i% ,from-type ,to-type ,signed-p
                                   %stk% (1- %sp%))))

(defun emit-trunc-sat-conv (from-type to-type signed-p)
  (list `(%compiled-trunc-sat% ,from-type ,to-type ,signed-p
                                %stk% (1- %sp%))))

(defun emit-int-to-float-conv (from-type to-type signed-p)
  (list `(%compiled-convert-i-to-f% ,from-type ,to-type ,signed-p
                                     %stk% (1- %sp%))))

;; Runtime helpers for conversions (operate on stk[idx] in-place)
(defun %compiled-trunc-f-to-i% (from-type to-type signed-p stk idx)
  (let* ((bits (svref stk idx))
         (nan-p (ecase from-type
                  (:f32 (f32-nan-p bits))
                  (:f64 (f64-nan-p bits))))
         (f (ecase from-type
              (:f32 (f32-bits-to-float bits))
              (:f64 (f64-bits-to-float bits)))))
    (when nan-p (trap "invalid conversion to integer"))
    (when (integerp f) (trap "invalid conversion to integer"))
    (let* ((truncated (truncate f))
           (min (ecase to-type
                  (:i32 (if signed-p (- #x80000000) 0))
                  (:i64 (if signed-p (- #x8000000000000000) 0))))
           (max (ecase to-type
                  (:i32 (if signed-p #x7FFFFFFF #xFFFFFFFF))
                  (:i64 (if signed-p #x7FFFFFFFFFFFFFFF #xFFFFFFFFFFFFFFFF)))))
      (when (or (< truncated min) (> truncated max))
        (trap "integer overflow"))
      (setf (svref stk idx)
            (ecase to-type
              (:i32 (i32-val truncated))
              (:i64 (i64-val truncated)))))))

(defun %compiled-trunc-sat% (from-type to-type signed-p stk idx)
  (let* ((bits (svref stk idx))
         (nan-p (ecase from-type
                  (:f32 (f32-nan-p bits))
                  (:f64 (f64-nan-p bits))))
         (f (ecase from-type
              (:f32 (f32-bits-to-float bits))
              (:f64 (f64-bits-to-float bits))))
         (min (ecase to-type
                (:i32 (if signed-p (- #x80000000) 0))
                (:i64 (if signed-p (- #x8000000000000000) 0))))
         (max (ecase to-type
                (:i32 (if signed-p #x7FFFFFFF #xFFFFFFFF))
                (:i64 (if signed-p #x7FFFFFFFFFFFFFFF #xFFFFFFFFFFFFFFFF))))
         (truncated (cond
                      (nan-p 0)
                      ((integerp f)
                       (if (ecase from-type
                             (:f32 (logbitp 31 bits))
                             (:f64 (logbitp 63 bits)))
                           min max))
                      (t (let ((t-val (truncate f)))
                           (max min (min max t-val)))))))
    (setf (svref stk idx)
          (ecase to-type
            (:i32 (i32-val truncated))
            (:i64 (i64-val truncated))))))

(defun %compiled-convert-i-to-f% (from-type to-type signed-p stk idx)
  (let* ((raw (svref stk idx))
         (val (if signed-p
                  (ecase from-type
                    (:i32 (i32-signed raw))
                    (:i64 (i64-signed raw)))
                  raw))
         (f (ecase to-type
              (:f32 (coerce val 'single-float))
              (:f64 (coerce val 'double-float))))
         (bits (ecase to-type
                 (:f32 (float-to-f32-bits f))
                 (:f64 (float-to-f64-bits f)))))
    (setf (svref stk idx) bits)))

;;; ============================================================
;;; Index Operations (wasm-idx-op)
;;; ============================================================

(defun emit-idx-op (instr env)
  (let ((name (wasm-idx-op-name instr))
        (idx (wasm-idx-op-index instr)))
    (case name
      (:local.get
       (let ((lt (nth idx (cenv-local-types env))))
         (if (eq lt :i32)
             (list `(progn (setf (svref %stk% %sp%) (the fixnum (svref %locals% ,idx))) (incf %sp%)))
             (list `(progn (setf (svref %stk% %sp%) (svref %locals% ,idx)) (incf %sp%))))))
      (:local.set
       (list `(progn (decf %sp%) (setf (svref %locals% ,idx) (svref %stk% %sp%)))))
      (:local.tee
       (list `(setf (svref %locals% ,idx) (svref %stk% (1- %sp%)))))
      (:global.get
       (let* ((gi (module-instance-get-global (cenv-mi env) idx))
              (gtype (wasm-globaltype-valtype
                      (wasm-global-instance-type gi))))
         (if (eq gtype :i32)
             (list `(progn
                      (setf (svref %stk% %sp%)
                            (the fixnum (cdr (wasm-global-instance-value (aref %globals% ,idx)))))
                      (incf %sp%)))
             (list `(progn
                      (setf (svref %stk% %sp%)
                            (cdr (wasm-global-instance-value (aref %globals% ,idx))))
                      (incf %sp%))))))
      (:global.set
       (list `(progn
                (decf %sp%)
                (rplacd (wasm-global-instance-value (aref %globals% ,idx))
                        (svref %stk% %sp%)))))
      (:call (emit-call idx env))
      (:br (emit-br idx env))
      (:br_if (emit-br-if idx env))
      (:ref.null
       (let ((reftype (cond ((= idx #x70) :funcref)
                            ((= idx #x6F) :externref)
                            (t :funcref))))
         (declare (ignore reftype))
         (list `(progn (setf (svref %stk% %sp%) nil) (incf %sp%)))))
      (:ref.func
       (list `(progn
                (setf (svref %stk% %sp%) (aref %funcs% ,idx))
                (incf %sp%))))
      (:table.get
       (list `(let* ((%ti% (aref %tables% ,idx))
                     (%tidx% (svref %stk% (1- %sp%)))
                     (%val% (table-get %ti% %tidx%)))
                (setf (svref %stk% (1- %sp%))
                      (cond ((null %val%) nil)
                            ((wasm-func-instance-p %val%) %val%)
                            ((and (consp %val%) (keywordp (car %val%))) (cdr %val%))
                            (t %val%))))))
      (:table.set
       (list `(let* ((%val% (svref %stk% (- %sp% 1)))
                     (%tidx% (svref %stk% (- %sp% 2)))
                     (%ti% (aref %tables% ,idx))
                     (%reftype% (wasm-tabletype-reftype
                                 (wasm-table-instance-type %ti%))))
                (table-set %ti% %tidx% (cons %reftype% %val%))
                (decf %sp% 2))))
      (:data.drop
       (list `(setf (nth ,idx (wasm-module-instance-data-segments %mi%)) nil)))
      (:elem.drop
       (list `(setf (nth ,idx (wasm-module-instance-elem-segments %mi%)) nil)))
      (:memory.init
       (list `(let* ((%n% (svref %stk% (- %sp% 1)))
                     (%s% (svref %stk% (- %sp% 2)))
                     (%d% (svref %stk% (- %sp% 3)))
                     (%data% (nth ,idx (wasm-module-instance-data-segments %mi%))))
                (if (null %data%)
                    (if (and (zerop %n%) (zerop %s%))
                        (decf %sp% 3)
                        (trap "out of bounds memory access"))
                    (progn
                      (memory-init %mem% %d% %data% %s% %n%)
                      (decf %sp% 3))))))
      (:table.size
       (list `(progn
                (setf (svref %stk% %sp%)
                      (table-size (aref %tables% ,idx)))
                (incf %sp%))))
      (:table.grow
       (list `(let* ((%n% (svref %stk% (- %sp% 1)))
                     (%val-raw% (svref %stk% (- %sp% 2)))
                     (%ti% (aref %tables% ,idx))
                     (%reftype% (wasm-tabletype-reftype
                                 (wasm-table-instance-type %ti%)))
                     (%val% (cons %reftype% %val-raw%))
                     (%result% (table-grow %ti% %n% %val%)))
                (decf %sp% 2)
                (setf (svref %stk% %sp%)
                      (if (= %result% -1) ,(i32-val -1) %result%))
                (incf %sp%))))
      (:table.fill
       (list `(let* ((%n% (svref %stk% (- %sp% 1)))
                     (%val-raw% (svref %stk% (- %sp% 2)))
                     (%dest% (svref %stk% (- %sp% 3)))
                     (%ti% (aref %tables% ,idx))
                     (%reftype% (wasm-tabletype-reftype
                                 (wasm-table-instance-type %ti%)))
                     (%val% (cons %reftype% %val-raw%)))
                (table-fill %ti% %dest% %val% %n%)
                (decf %sp% 3))))
      (otherwise
       (error "Compiler: unsupported idx-op ~S" name)))))

;;; ============================================================
;;; Dual Index Operations
;;; ============================================================

(defun emit-dual-idx-op (instr env)
  (declare (ignore env))
  (let ((name (wasm-dual-idx-op-name instr))
        (idx1 (wasm-dual-idx-op-index1 instr))
        (idx2 (wasm-dual-idx-op-index2 instr)))
    (case name
      (:table.copy
       (list `(let* ((%n% (svref %stk% (- %sp% 1)))
                     (%s% (svref %stk% (- %sp% 2)))
                     (%d% (svref %stk% (- %sp% 3)))
                     (%ti-dst% (aref %tables% ,idx1))
                     (%ti-src% (aref %tables% ,idx2)))
                (table-copy %ti-dst% %ti-src% %d% %s% %n%)
                (decf %sp% 3))))
      (:table.init
       (list `(let* ((%n% (svref %stk% (- %sp% 1)))
                     (%s% (svref %stk% (- %sp% 2)))
                     (%d% (svref %stk% (- %sp% 3)))
                     (%ti% (aref %tables% ,idx2))
                     (%elem-seg% (nth ,idx1 (wasm-module-instance-elem-segments %mi%))))
                (if (null %elem-seg%)
                    (if (and (zerop %n%) (zerop %s%))
                        (decf %sp% 3)
                        (trap "out of bounds table access"))
                    (progn
                      (when (> (+ %s% %n%) (length %elem-seg%))
                        (trap "out of bounds table access"))
                      (when (> (+ %d% %n%) (table-size %ti%))
                        (trap "out of bounds table access"))
                      (let ((%elems% (wasm-table-instance-elements %ti%)))
                        (loop for %i% from 0 below %n%
                              do (setf (aref %elems% (+ %d% %i%))
                                       (nth (+ %s% %i%) %elem-seg%))))
                      (decf %sp% 3))))))
      (otherwise
       (error "Compiler: unsupported dual-idx-op ~S" name)))))

;;; ============================================================
;;; Call
;;; ============================================================

(defun emit-call-tagged (idx param-types num-params num-results)
  "Generate tagged calling convention code (builds cons list, calls invoke-function)."
  `(let* ((%fi% (aref %funcs% ,idx))
          (%args%
            ,(if (zerop num-params)
                 'nil
                 `(let ((%a% nil))
                    ,@(loop for i from (1- num-params) downto 0
                            for pt in (reverse param-types)
                            collect `(push (cons ,pt (svref %stk% (- %sp% ,(- num-params i))))
                                           %a%))
                    %a%))))
     (decf %sp% ,num-params)
     (let ((%results% (invoke-function %fi% %args%)))
       ,@(if (zerop num-results)
             nil
             `((dolist (%r% %results%)
                 (setf (svref %stk% %sp%) (cdr %r%))
                 (incf %sp%)))))))

(defun emit-call (idx env)
  (let* ((mi (cenv-mi env))
         (fi (module-instance-get-func mi idx))
         (ftype (wasm-func-instance-type fi))
         (param-types (wasm-functype-params ftype))
         (num-params (length param-types))
         (num-results (length (wasm-functype-results ftype)))
         ;; Module-internal if it has code (not a host import)
         (module-internal-p (wasm-func-instance-code fi)))
    (if module-internal-p
        ;; Module-internal: direct call via compiled-raw (guaranteed by all-or-nothing compile)
        (list
         `(setf %sp% (the fixnum
                          (funcall (the function (wasm-func-instance-compiled-raw (aref %funcs% ,idx)))
                                   %stk% %sp%))))
        ;; Import: always use tagged path
        (list (emit-call-tagged idx param-types num-params num-results)))))

;;; ============================================================
;;; Call Indirect
;;; ============================================================

(defun emit-call-indirect (instr env)
  (let* ((type-idx (wasm-call-indirect-type-index instr))
         (table-idx (wasm-call-indirect-table-index instr))
         (types (cenv-types env))
         (ftype (nth type-idx types))
         (param-types (wasm-functype-params ftype))
         (num-params (length param-types))
         (num-results (length (wasm-functype-results ftype))))
    (list
     `(progn
        (decf %sp%) ;; pop table element index
        (let* ((%elem-idx% (svref %stk% %sp%))
               (%table% (aref %tables% ,table-idx))
               (%raw-val% (table-get %table% %elem-idx%))
               (%fi% (cond
                       ((null %raw-val%) nil)
                       ((wasm-func-instance-p %raw-val%) %raw-val%)
                       ((and (consp %raw-val%) (keywordp (car %raw-val%)))
                        (cdr %raw-val%))
                       (t %raw-val%))))
          (unless %fi% (trap "uninitialized element"))
          (unless (wasm-func-instance-p %fi%)
            (trap "indirect call type mismatch"))
          (let ((%expected-type% (nth ,type-idx %types%))
                (%actual-type% (wasm-func-instance-type %fi%)))
            (unless (and (equal (wasm-functype-params %expected-type%)
                                (wasm-functype-params %actual-type%))
                         (equal (wasm-functype-results %expected-type%)
                                (wasm-functype-results %actual-type%)))
              (trap "indirect call type mismatch")))
          ;; Try direct call via compiled-raw
          (let ((%raw% (wasm-func-instance-compiled-raw %fi%)))
            (if %raw%
                (setf %sp% (the fixnum (funcall (the function %raw%) %stk% %sp%)))
                ;; Tagged fallback
                (let ((%args%
                        ,(if (zerop num-params)
                             'nil
                             `(let ((%a% nil))
                                ,@(loop for i from (1- num-params) downto 0
                                        for pt in (reverse param-types)
                                        collect `(push (cons ,pt (svref %stk% (- %sp% ,(- num-params i))))
                                                       %a%))
                                %a%))))
                  (decf %sp% ,num-params)
                  (let ((%results% (invoke-function %fi% %args%)))
                    ,@(if (zerop num-results)
                          nil
                          `((dolist (%r% %results%)
                              (setf (svref %stk% %sp%) (cdr %r%))
                              (incf %sp%)))))))))))))

;;; ============================================================
;;; Branch
;;; ============================================================

(defun emit-br-jump (label)
  "Generate stack adjustment and jump forms for a br to LABEL."
  (destructuring-bind (kind . args) label
    (ecase kind
      (:block
       (destructuring-bind (block-sym base-var br-arity) args
         (if (zerop br-arity)
             `((setf %sp% ,base-var)
               (return-from ,block-sym))
             (if (= br-arity 1)
                 `((setf (svref %stk% ,base-var)
                         (svref %stk% (1- %sp%)))
                   (setf %sp% (+ ,base-var 1))
                   (return-from ,block-sym))
                 `((let ((%br-src% (- %sp% ,br-arity)))
                     (dotimes (%i% ,br-arity)
                       (setf (svref %stk% (+ ,base-var %i%))
                             (svref %stk% (+ %br-src% %i%))))
                     (setf %sp% (+ ,base-var ,br-arity)))
                   (return-from ,block-sym))))))
      (:loop
       (destructuring-bind (exit-sym start-tag base-var br-arity) args
         (declare (ignore exit-sym))
         (if (zerop br-arity)
             `((setf %sp% ,base-var)
               (go ,start-tag))
             (if (= br-arity 1)
                 `((setf (svref %stk% ,base-var)
                         (svref %stk% (1- %sp%)))
                   (setf %sp% (+ ,base-var 1))
                   (go ,start-tag))
                 `((let ((%br-src% (- %sp% ,br-arity)))
                     (dotimes (%i% ,br-arity)
                       (setf (svref %stk% (+ ,base-var %i%))
                             (svref %stk% (+ %br-src% %i%))))
                     (setf %sp% (+ ,base-var ,br-arity)))
                   (go ,start-tag)))))))))

(defun emit-br (depth env)
  (let ((label (cenv-get-label env depth)))
    (list `(progn ,@(emit-br-jump label)))))

(defun emit-br-if (depth env)
  (let ((label (cenv-get-label env depth)))
    (list `(progn
             (decf %sp%)
             (when (not (zerop (svref %stk% %sp%)))
               ,@(emit-br-jump label))))))

;;; ============================================================
;;; br_table
;;; ============================================================

(defun emit-br-table (instr env)
  (let* ((targets (wasm-br-table-targets instr))
         (default-target (wasm-br-table-default instr)))
    (list
     `(progn
        (decf %sp%)
        (let ((%idx% (svref %stk% %sp%)))
          (cond
            ,@(loop for target in targets
                    for i from 0
                    collect `((= %idx% ,i)
                              ,@(emit-br-jump (cenv-get-label env target))))
            (t ,@(emit-br-jump (cenv-get-label env default-target)))))))))

;;; ============================================================
;;; Block / Loop
;;; ============================================================

(defun emit-block (instr env)
  (let* ((kind (wasm-block-name instr))
         (blocktype (wasm-block-blocktype instr))
         (body (wasm-block-body instr))
         (types (cenv-types env))
         (param-arity (block-param-arity blocktype types))
         (result-arity (block-arity blocktype types)))
    (ecase kind
      (:block (emit-block-construct body env param-arity result-arity))
      (:loop  (emit-loop-construct body env param-arity result-arity)))))

(defun emit-block-construct (body env param-arity result-arity)
  (let* ((block-sym (cenv-new-label env "BLOCK"))
         (base-sym (cenv-new-label env "BASE")))
    ;; Push label: br to this block exits with result-arity values
    (cenv-push-block env block-sym base-sym result-arity)
    (let ((body-forms (emit-body body env)))
      (cenv-pop-label env)
      (list
       `(let ((,base-sym (- %sp% ,param-arity)))
          (block ,block-sym
            ,@body-forms))))))

(defun emit-loop-construct (body env param-arity result-arity)
  (let* ((exit-sym (cenv-new-label env "LOOP-EXIT"))
         (start-tag (cenv-new-label env "LOOP-START"))
         (base-sym (cenv-new-label env "LBASE")))
    ;; Push label: br to this loop re-enters with param-arity values
    (cenv-push-loop env exit-sym start-tag base-sym param-arity)
    (let ((body-forms (emit-body body env)))
      (cenv-pop-label env)
      (list
       `(let ((,base-sym (- %sp% ,param-arity)))
          (block ,exit-sym
            (tagbody ,start-tag
               (setf %sp% (+ ,base-sym ,param-arity))
               ,@body-forms)))))))

;;; ============================================================
;;; If
;;; ============================================================

(defun emit-if (instr env)
  (let* ((blocktype (wasm-if-blocktype instr))
         (then-body (wasm-if-then-body instr))
         (else-body (wasm-if-else-body instr))
         (types (cenv-types env))
         (param-arity (block-param-arity blocktype types))
         (result-arity (block-arity blocktype types))
         (block-sym (cenv-new-label env "IF"))
         (base-sym (cenv-new-label env "IFBASE")))
    ;; if acts like a block for br purposes
    (cenv-push-block env block-sym base-sym result-arity)
    (let ((then-forms (emit-body then-body env))
          (else-forms (when else-body (emit-body else-body env))))
      (cenv-pop-label env)
      (list
       `(progn
          (decf %sp%) ;; pop condition
          (let ((,base-sym (- %sp% ,param-arity))
                (%cond% (svref %stk% %sp%)))
            (block ,block-sym
              (if (not (zerop %cond%))
                  (progn ,@then-forms)
                  ,(if else-forms
                       `(progn ,@else-forms)
                       nil)))))))))

;;; ============================================================
;;; Memory Operations
;;; ============================================================

;;; Typed memory access helpers - called from generated code with type declarations
;;; These are small functions with type declarations that SBCL can inline.

(declaim (inline %mem-load-u8% %mem-load-s8%
                 %mem-load-u16% %mem-load-s16%
                 %mem-load-u32% %mem-load-s32%
                 %mem-load-u64%
                 %mem-store-u8% %mem-store-u16% %mem-store-u32% %mem-store-u64%))

(defun %mem-load-u8% (data addr)
  (declare (type (simple-array (unsigned-byte 8) (*)) data)
           (type fixnum addr))
  (when (or (< addr 0) (> (+ addr 1) (length data)))
    (trap "out of bounds memory access"))
  (aref data addr))

(defun %mem-load-s8% (data addr)
  (let ((v (%mem-load-u8% data addr)))
    (if (>= v 128) (- v 256) v)))

(defun %mem-load-u16% (data addr)
  (declare (type (simple-array (unsigned-byte 8) (*)) data)
           (type fixnum addr))
  (when (or (< addr 0) (> (+ addr 2) (length data)))
    (trap "out of bounds memory access"))
  (logior (aref data addr) (ash (aref data (+ addr 1)) 8)))

(defun %mem-load-s16% (data addr)
  (let ((v (%mem-load-u16% data addr)))
    (if (>= v 32768) (- v 65536) v)))

(defun %mem-load-u32% (data addr)
  (declare (type (simple-array (unsigned-byte 8) (*)) data)
           (type fixnum addr))
  (when (or (< addr 0) (> (+ addr 4) (length data)))
    (trap "out of bounds memory access"))
  (logior (aref data addr) (ash (aref data (+ addr 1)) 8)
          (ash (aref data (+ addr 2)) 16) (ash (aref data (+ addr 3)) 24)))

(defun %mem-load-s32% (data addr)
  (let ((v (%mem-load-u32% data addr)))
    (if (>= v #x80000000) (- v #x100000000) v)))

(defun %mem-load-u64% (data addr)
  (declare (type (simple-array (unsigned-byte 8) (*)) data)
           (type fixnum addr))
  (when (or (< addr 0) (> (+ addr 8) (length data)))
    (trap "out of bounds memory access"))
  (logior (aref data addr) (ash (aref data (+ addr 1)) 8)
          (ash (aref data (+ addr 2)) 16) (ash (aref data (+ addr 3)) 24)
          (ash (aref data (+ addr 4)) 32) (ash (aref data (+ addr 5)) 40)
          (ash (aref data (+ addr 6)) 48) (ash (aref data (+ addr 7)) 56)))

(defun %mem-store-u8% (data addr value)
  (declare (type (simple-array (unsigned-byte 8) (*)) data)
           (type fixnum addr))
  (when (or (< addr 0) (> (+ addr 1) (length data)))
    (trap "out of bounds memory access"))
  (setf (aref data addr) (logand value #xFF)))

(defun %mem-store-u16% (data addr value)
  (declare (type (simple-array (unsigned-byte 8) (*)) data)
           (type fixnum addr))
  (when (or (< addr 0) (> (+ addr 2) (length data)))
    (trap "out of bounds memory access"))
  (setf (aref data addr) (logand value #xFF))
  (setf (aref data (+ addr 1)) (logand (ash value -8) #xFF)))

(defun %mem-store-u32% (data addr value)
  (declare (type (simple-array (unsigned-byte 8) (*)) data)
           (type fixnum addr value))
  (when (or (< addr 0) (> (+ addr 4) (length data)))
    (trap "out of bounds memory access"))
  (setf (aref data addr) (logand value #xFF))
  (setf (aref data (+ addr 1)) (logand (ash value -8) #xFF))
  (setf (aref data (+ addr 2)) (logand (ash value -16) #xFF))
  (setf (aref data (+ addr 3)) (logand (ash value -24) #xFF)))

(defun %mem-store-u64% (data addr value)
  (declare (type (simple-array (unsigned-byte 8) (*)) data)
           (type fixnum addr))
  (when (or (< addr 0) (> (+ addr 8) (length data)))
    (trap "out of bounds memory access"))
  (setf (aref data addr) (logand value #xFF))
  (setf (aref data (+ addr 1)) (logand (ash value -8) #xFF))
  (setf (aref data (+ addr 2)) (logand (ash value -16) #xFF))
  (setf (aref data (+ addr 3)) (logand (ash value -24) #xFF))
  (setf (aref data (+ addr 4)) (logand (ash value -32) #xFF))
  (setf (aref data (+ addr 5)) (logand (ash value -40) #xFF))
  (setf (aref data (+ addr 6)) (logand (ash value -48) #xFF))
  (setf (aref data (+ addr 7)) (logand (ash value -56) #xFF)))

(defun emit-memop (instr)
  (let ((name (wasm-memop-name instr))
        (offset (wasm-memop-offset instr)))
    (case name
      ;; Loads (pop addr, push value)
      (:i32.load
       (list `(setf (svref %stk% (1- %sp%))
                    (%mem-load-u32% (wasm-memory-instance-data %mem%)
                                    (the fixnum (+ (the fixnum (svref %stk% (1- %sp%))) ,offset))))))
      (:i64.load
       (list `(setf (svref %stk% (1- %sp%))
                    (%mem-load-u64% (wasm-memory-instance-data %mem%)
                                    (the fixnum (+ (the fixnum (svref %stk% (1- %sp%))) ,offset))))))
      (:f32.load
       (list `(setf (svref %stk% (1- %sp%))
                    (%mem-load-u32% (wasm-memory-instance-data %mem%)
                                    (the fixnum (+ (the fixnum (svref %stk% (1- %sp%))) ,offset))))))
      (:f64.load
       (list `(setf (svref %stk% (1- %sp%))
                    (%mem-load-u64% (wasm-memory-instance-data %mem%)
                                    (the fixnum (+ (the fixnum (svref %stk% (1- %sp%))) ,offset))))))
      (:i32.load8_s
       (list `(setf (svref %stk% (1- %sp%))
                    (i32-val (%mem-load-s8% (wasm-memory-instance-data %mem%)
                                            (the fixnum (+ (the fixnum (svref %stk% (1- %sp%))) ,offset)))))))
      (:i32.load8_u
       (list `(setf (svref %stk% (1- %sp%))
                    (%mem-load-u8% (wasm-memory-instance-data %mem%)
                                   (the fixnum (+ (the fixnum (svref %stk% (1- %sp%))) ,offset))))))
      (:i32.load16_s
       (list `(setf (svref %stk% (1- %sp%))
                    (i32-val (%mem-load-s16% (wasm-memory-instance-data %mem%)
                                             (the fixnum (+ (the fixnum (svref %stk% (1- %sp%))) ,offset)))))))
      (:i32.load16_u
       (list `(setf (svref %stk% (1- %sp%))
                    (%mem-load-u16% (wasm-memory-instance-data %mem%)
                                    (the fixnum (+ (the fixnum (svref %stk% (1- %sp%))) ,offset))))))
      (:i64.load8_s
       (list `(setf (svref %stk% (1- %sp%))
                    (i64-val (%mem-load-s8% (wasm-memory-instance-data %mem%)
                                            (the fixnum (+ (the fixnum (svref %stk% (1- %sp%))) ,offset)))))))
      (:i64.load8_u
       (list `(setf (svref %stk% (1- %sp%))
                    (%mem-load-u8% (wasm-memory-instance-data %mem%)
                                   (the fixnum (+ (the fixnum (svref %stk% (1- %sp%))) ,offset))))))
      (:i64.load16_s
       (list `(setf (svref %stk% (1- %sp%))
                    (i64-val (%mem-load-s16% (wasm-memory-instance-data %mem%)
                                             (the fixnum (+ (the fixnum (svref %stk% (1- %sp%))) ,offset)))))))
      (:i64.load16_u
       (list `(setf (svref %stk% (1- %sp%))
                    (%mem-load-u16% (wasm-memory-instance-data %mem%)
                                    (the fixnum (+ (the fixnum (svref %stk% (1- %sp%))) ,offset))))))
      (:i64.load32_s
       (list `(setf (svref %stk% (1- %sp%))
                    (i64-val (%mem-load-s32% (wasm-memory-instance-data %mem%)
                                             (the fixnum (+ (the fixnum (svref %stk% (1- %sp%))) ,offset)))))))
      (:i64.load32_u
       (list `(setf (svref %stk% (1- %sp%))
                    (%mem-load-u32% (wasm-memory-instance-data %mem%)
                                    (the fixnum (+ (the fixnum (svref %stk% (1- %sp%))) ,offset))))))

      ;; Stores (pop value + addr)
      (:i32.store
       (list `(let ((%mval% (svref %stk% (- %sp% 1)))
                    (%maddr% (the fixnum (+ (the fixnum (svref %stk% (- %sp% 2))) ,offset))))
                (%mem-store-u32% (wasm-memory-instance-data %mem%) %maddr% %mval%)
                (decf %sp% 2))))
      (:i64.store
       (list `(let ((%mval% (svref %stk% (- %sp% 1)))
                    (%maddr% (the fixnum (+ (the fixnum (svref %stk% (- %sp% 2))) ,offset))))
                (%mem-store-u64% (wasm-memory-instance-data %mem%) %maddr% %mval%)
                (decf %sp% 2))))
      (:f32.store
       (list `(let ((%mval% (svref %stk% (- %sp% 1)))
                    (%maddr% (the fixnum (+ (the fixnum (svref %stk% (- %sp% 2))) ,offset))))
                (%mem-store-u32% (wasm-memory-instance-data %mem%) %maddr% %mval%)
                (decf %sp% 2))))
      (:f64.store
       (list `(let ((%mval% (svref %stk% (- %sp% 1)))
                    (%maddr% (the fixnum (+ (the fixnum (svref %stk% (- %sp% 2))) ,offset))))
                (%mem-store-u64% (wasm-memory-instance-data %mem%) %maddr% %mval%)
                (decf %sp% 2))))
      (:i32.store8
       (list `(let ((%mval% (svref %stk% (- %sp% 1)))
                    (%maddr% (the fixnum (+ (the fixnum (svref %stk% (- %sp% 2))) ,offset))))
                (%mem-store-u8% (wasm-memory-instance-data %mem%) %maddr% %mval%)
                (decf %sp% 2))))
      (:i32.store16
       (list `(let ((%mval% (svref %stk% (- %sp% 1)))
                    (%maddr% (the fixnum (+ (the fixnum (svref %stk% (- %sp% 2))) ,offset))))
                (%mem-store-u16% (wasm-memory-instance-data %mem%) %maddr% %mval%)
                (decf %sp% 2))))
      (:i64.store8
       (list `(let ((%mval% (svref %stk% (- %sp% 1)))
                    (%maddr% (the fixnum (+ (the fixnum (svref %stk% (- %sp% 2))) ,offset))))
                (%mem-store-u8% (wasm-memory-instance-data %mem%) %maddr% %mval%)
                (decf %sp% 2))))
      (:i64.store16
       (list `(let ((%mval% (svref %stk% (- %sp% 1)))
                    (%maddr% (the fixnum (+ (the fixnum (svref %stk% (- %sp% 2))) ,offset))))
                (%mem-store-u16% (wasm-memory-instance-data %mem%) %maddr% %mval%)
                (decf %sp% 2))))
      (:i64.store32
       (list `(let ((%mval% (svref %stk% (- %sp% 1)))
                    (%maddr% (the fixnum (+ (the fixnum (svref %stk% (- %sp% 2))) ,offset))))
                (%mem-store-u32% (wasm-memory-instance-data %mem%) %maddr% %mval%)
                (decf %sp% 2))))

      (otherwise
       (error "Compiler: unsupported memop ~S" name)))))

;;; ============================================================
;;; Compile All Functions in Module
;;; ============================================================

(defun compile-module-functions (mi)
  "Compile all wasm functions in module instance MI.
Uses all-or-nothing strategy: if any function fails to compile,
none are installed (all use interpreter). This ensures compiled code
can use direct raw calls without fallback."
  (let ((compiled nil)
        (all-ok t))
    ;; First pass: compile all, collect results
    (loop for fi across (wasm-module-instance-funcs mi)
          when (and (wasm-func-instance-code fi)
                    (not (wasm-func-instance-host-function fi)))
          do (handler-case
                 (multiple-value-bind (tagged raw) (compile-wasm-function fi)
                   (push (list fi tagged raw) compiled))
               (error (e)
                 (declare (ignore e))
                 (setf all-ok nil)
                 (return))))
    ;; Second pass: install if all succeeded
    (when all-ok
      (dolist (entry compiled)
        (destructuring-bind (fi tagged raw) entry
          (setf (wasm-func-instance-host-function fi) tagged)
          (setf (wasm-func-instance-compiled-raw fi) raw))))))
