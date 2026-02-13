;;;; instantiate.lisp - Module Instantiation
;;;;
;;;; Links imports, allocates memories/tables/globals, initializes
;;;; data/element segments, and runs the start function.

(in-package #:cl-wasm)

;;; ============================================================
;;; Constant Expression Evaluation
;;; ============================================================

(defun eval-init-expr (expr module-instance)
  "Evaluate a constant init expression.
Returns a tagged value."
  (let ((stack nil))
    (dolist (instr expr)
      (etypecase instr
        (wasm-const
         (let ((type (wasm-const-type instr))
               (value (wasm-const-value instr)))
           (push (cons type (case type
                              (:i32 (i32-val value))
                              (:i64 (i64-val value))
                              (otherwise value)))
                 stack)))
        (wasm-idx-op
         (case (wasm-idx-op-name instr)
           (:global.get
            (let ((gi (module-instance-get-global
                       module-instance (wasm-idx-op-index instr))))
              (push (global-get gi) stack)))
           (:ref.func
            (let ((fi (module-instance-get-func
                       module-instance (wasm-idx-op-index instr))))
              (push (cons :funcref fi) stack)))
           (:ref.null
            (push (cons :funcref nil) stack))
           (otherwise
            (error 'wasm-validation-error
                   :message (format nil "Invalid init expression instruction: ~S"
                                   (wasm-idx-op-name instr))))))
        (wasm-op
         (case (wasm-op-name instr)
           (:ref.null
            (push (cons :funcref nil) stack))
           ;; Extended constant expressions: basic i32 arithmetic
           ((:i32.add :i32.sub :i32.mul)
            (let* ((b (tv-raw (pop stack)))
                   (a (tv-raw (pop stack)))
                   (result (case (wasm-op-name instr)
                             (:i32.add (i32-val (+ a b)))
                             (:i32.sub (i32-val (- a b)))
                             (:i32.mul (i32-val (* a b))))))
              (push (cons :i32 result) stack)))
           ;; Extended constant expressions: basic i64 arithmetic
           ((:i64.add :i64.sub :i64.mul)
            (let* ((b (tv-raw (pop stack)))
                   (a (tv-raw (pop stack)))
                   (result (case (wasm-op-name instr)
                             (:i64.add (i64-val (+ a b)))
                             (:i64.sub (i64-val (- a b)))
                             (:i64.mul (i64-val (* a b))))))
              (push (cons :i64 result) stack)))
           (otherwise
            (error 'wasm-validation-error
                   :message (format nil "Invalid init expression instruction: ~S"
                                   (wasm-op-name instr))))))))
    (car stack)))

;;; ============================================================
;;; Module Instantiation
;;; ============================================================

(defun instantiate-module (module &optional imports)
  "Instantiate a Wasm module with optional IMPORTS (wasm-import-object).
Returns a wasm-module-instance."
  (let* ((mi (make-module-instance module))
         (import-object (or imports (make-import-object)))
         ;; Count imports by kind
         (num-import-funcs 0)
         (num-import-tables 0)
         (num-import-memories 0)
         (num-import-globals 0)
         ;; Collected instances
         (func-instances nil)
         (table-instances nil)
         (memory-instances nil)
         (global-instances nil))

    ;; Phase 1: Resolve imports
    (dolist (imp (wasm-module-imports module))
      (let* ((mod-name (wasm-import-module imp))
             (imp-name (wasm-import-name imp))
             (kind (wasm-import-kind imp))
             (resolved (import-object-resolve import-object mod-name imp-name kind)))
        (unless resolved
          (error 'wasm-link-error
                 :message "Unknown import"
                 :import-module mod-name
                 :import-name imp-name))
        (ecase kind
          (:func
           (incf num-import-funcs)
           (push resolved func-instances))
          (:table
           (incf num-import-tables)
           (push resolved table-instances))
          (:memory
           (incf num-import-memories)
           ;; Check memory limits compatibility
           (let* ((required-limits (wasm-memtype-limits (wasm-import-desc imp)))
                  (actual-min (wasm-memory-instance-min-pages resolved))
                  (actual-max (wasm-memory-instance-max-pages resolved))
                  (required-min (wasm-limits-min required-limits))
                  (required-max (wasm-limits-max required-limits)))
             (when (< actual-min required-min)
               (error 'wasm-link-error
                      :message "incompatible import type"
                      :import-module mod-name
                      :import-name imp-name))
             (when required-max
               (when (or (null actual-max) (> actual-max required-max))
                 (error 'wasm-link-error
                        :message "incompatible import type"
                        :import-module mod-name
                        :import-name imp-name))))
           (push resolved memory-instances))
          (:global
           (incf num-import-globals)
           (push resolved global-instances)))))

    ;; Reverse import collections to maintain order
    (setf func-instances (nreverse func-instances))
    (setf table-instances (nreverse table-instances))
    (setf memory-instances (nreverse memory-instances))
    (setf global-instances (nreverse global-instances))

    ;; Phase 2: Allocate module-defined functions (append to imports)
    (let ((local-funcs
            (loop for wf in (wasm-module-funcs module)
                  collect (let* ((type-idx (wasm-func-type-index wf))
                                 (ftype (nth type-idx (wasm-module-types module))))
                            (make-wasm-func-instance ftype mi wf)))))
      (setf func-instances (nconc func-instances local-funcs)))

    ;; Phase 2b: Allocate module-defined tables (append to imports)
    (let ((local-tables
            (mapcar #'make-wasm-table-instance (wasm-module-tables module))))
      (setf table-instances (nconc table-instances local-tables)))

    ;; Phase 2c: Allocate module-defined memories (append to imports)
    (let ((local-memories
            (loop for mt in (wasm-module-memories module)
                  collect (let* ((limits (wasm-memtype-limits mt))
                                 (min-pages (wasm-limits-min limits))
                                 (max-pages (wasm-limits-max limits)))
                            (make-memory-instance min-pages max-pages)))))
      (setf memory-instances (nconc memory-instances local-memories)))

    ;; Phase 2d: Allocate module-defined globals
    ;; First, set up partial instance so init exprs can reference imported globals
    (setf (wasm-module-instance-funcs mi)
          (coerce func-instances 'simple-vector))
    (setf (wasm-module-instance-tables mi)
          (coerce table-instances 'simple-vector))
    (setf (wasm-module-instance-memories mi)
          (coerce memory-instances 'simple-vector))
    ;; Globals allocated so far (imports only)
    (setf (wasm-module-instance-globals mi)
          (coerce global-instances 'simple-vector))

    (let ((local-globals
            (loop for gd in (wasm-module-globals module)
                  collect (let* ((gtype (wasm-global-def-type gd))
                                 (init-val (eval-init-expr (wasm-global-def-init-expr gd) mi)))
                            (make-wasm-global-instance gtype init-val)))))
      (setf global-instances (nconc global-instances local-globals)))

    ;; Phase 3: Finalize instance vectors
    (setf (wasm-module-instance-funcs mi)
          (coerce func-instances 'simple-vector))
    (setf (wasm-module-instance-tables mi)
          (coerce table-instances 'simple-vector))
    (setf (wasm-module-instance-memories mi)
          (coerce memory-instances 'simple-vector))
    (setf (wasm-module-instance-globals mi)
          (coerce global-instances 'simple-vector))

    ;; Phase 4: Initialize element segments (BEFORE data per spec)
    ;; Resolve all element values to tagged values at instantiation time,
    ;; so both active initialization and later table.init use tagged values.
    ;; Active and declarative segments are dropped after initialization.
    (let ((elem-segs nil))
      (dolist (es (wasm-module-elements module))
        (let* ((inits (wasm-elem-init es))
               (mode (wasm-elem-mode es))
               (resolved (loop for init in inits
                               collect (if (integerp init)
                                           (cons :funcref (module-instance-get-func mi init))
                                           (eval-init-expr init mi)))))
          (when (eq mode :active)
            (let* ((table-idx (wasm-elem-table-index es))
                   (table (module-instance-get-table mi table-idx))
                   (offset-val (eval-init-expr (wasm-elem-offset-expr es) mi))
                   (offset (tv-raw offset-val)))
              (loop for i from 0
                    for value in resolved
                    for elem-idx = (+ offset i)
                    do (table-set table elem-idx value))))
          ;; Active and declarative segments are dropped; passive kept
          (push (if (eq mode :passive) resolved nil) elem-segs)))
      (setf (wasm-module-instance-elem-segments mi) (nreverse elem-segs)))

    ;; Phase 5: Initialize data segments (AFTER elements per spec)
    ;; Active data segments are dropped after initialization.
    (let ((data-segs nil))
      (dolist (ds (wasm-module-data module))
        (let ((mode (wasm-data-mode ds)))
          (when (eq mode :active)
            (let* ((mem-idx (wasm-data-memory-index ds))
                   (mem (module-instance-get-memory mi mem-idx))
                   (offset-val (eval-init-expr (wasm-data-offset-expr ds) mi))
                   (offset (tv-raw offset-val))
                   (bytes (wasm-data-bytes ds)))
              (memory-init mem offset bytes 0 (length bytes))))
          ;; Active segments are dropped; passive kept
          (push (if (eq mode :passive) (wasm-data-bytes ds) nil) data-segs)))
      (setf (wasm-module-instance-data-segments mi) (nreverse data-segs)))

    ;; Phase 6: Build export table
    (let ((exports nil))
      (dolist (exp (wasm-module-exports module))
        (let* ((name (wasm-export-name exp))
               (kind (wasm-export-kind exp))
               (idx (wasm-export-index exp))
               (value (ecase kind
                        (:func (module-instance-get-func mi idx))
                        (:table (module-instance-get-table mi idx))
                        (:memory (module-instance-get-memory mi idx))
                        (:global (module-instance-get-global mi idx)))))
          (push (cons name (cons kind value)) exports)))
      (setf (wasm-module-instance-exports mi) (nreverse exports)))

    ;; Phase 6.5: Compile functions
    (when *enable-compiler*
      (compile-module-functions mi))

    ;; Phase 7: Execute start function
    (when (wasm-module-start module)
      (let ((fi (module-instance-get-func mi (wasm-module-start module))))
        (invoke-function fi nil)))

    mi))
