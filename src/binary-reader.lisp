;;;; binary-reader.lisp - Wasm Binary Format Reader
;;;;
;;;; Reads .wasm binary files into wasm-module structures.
;;;; Handles module header and all section types.

(in-package #:cl-wasm)

;;; ============================================================
;;; Module Header
;;; ============================================================

(defconstant +wasm-magic+ #x6D736100)   ; "\0asm" little-endian
(defconstant +wasm-version+ 1)

(defun read-module-header (input)
  "Read and validate the Wasm module header (magic + version)."
  (let ((b0 (read-byte* input))
        (b1 (read-byte* input))
        (b2 (read-byte* input))
        (b3 (read-byte* input)))
    (let ((magic (logior b0 (ash b1 8) (ash b2 16) (ash b3 24))))
      (unless (= magic +wasm-magic+)
        (decode-error (format nil "Invalid magic number: #x~8,'0X" magic)
                      :offset 0))))
  (let ((b0 (read-byte* input))
        (b1 (read-byte* input))
        (b2 (read-byte* input))
        (b3 (read-byte* input)))
    (let ((version (logior b0 (ash b1 8) (ash b2 16) (ash b3 24))))
      (unless (= version +wasm-version+)
        (decode-error (format nil "Unsupported version: ~D" version)
                      :offset 4)))))

;;; ============================================================
;;; Section IDs
;;; ============================================================

(defconstant +section-custom+    0)
(defconstant +section-type+      1)
(defconstant +section-import+    2)
(defconstant +section-function+  3)
(defconstant +section-table+     4)
(defconstant +section-memory+    5)
(defconstant +section-global+    6)
(defconstant +section-export+    7)
(defconstant +section-start+     8)
(defconstant +section-element+   9)
(defconstant +section-code+     10)
(defconstant +section-data+     11)
(defconstant +section-data-count+ 12)

;;; ============================================================
;;; Value Type Reading
;;; ============================================================

(defun read-valtype (input)
  "Read a value type from INPUT."
  (let* ((byte (read-byte* input))
         (vt (cdr (assoc byte *valtype-byte-to-keyword*))))
    (unless vt
      (decode-error (format nil "Unknown value type: #x~2,'0X" byte)
                    :offset (1- (binary-input-pos input))))
    vt))

(defun read-blocktype (input)
  "Read a block type from INPUT.
Returns NIL for void, a keyword for single value, or an index for functype."
  (let ((byte (peek-byte* input)))
    (cond
      ;; Empty block type
      ((= byte #x40)
       (read-byte* input) ; consume
       nil)
      ;; Value type
      ((cdr (assoc byte *valtype-byte-to-keyword*))
       (read-byte* input) ; consume
       (cdr (assoc byte *valtype-byte-to-keyword*)))
      ;; Type index (s33, negative encoding for small positive indices)
      (t
       (read-s33 input)))))

;;; ============================================================
;;; Type Section
;;; ============================================================

(defun read-functype (input)
  "Read a function type from INPUT."
  (let ((marker (read-byte* input)))
    (unless (= marker #x60)
      (decode-error (format nil "Expected functype marker 0x60, got #x~2,'0X" marker)
                    :offset (1- (binary-input-pos input)))))
  (let ((params (read-vec input #'read-valtype))
        (results (read-vec input #'read-valtype)))
    (make-functype params results)))

(defun read-type-section (input)
  "Read the type section, returning a list of functype."
  (read-vec input #'read-functype))

;;; ============================================================
;;; Import Section
;;; ============================================================

(defun read-import (input)
  "Read a single import entry."
  (let* ((module (read-name input))
         (name (read-name input))
         (kind-byte (read-byte* input)))
    (ecase kind-byte
      (#x00 ; func
       (let ((type-index (read-u32 input)))
         (make-wasm-import module name :func type-index)))
      (#x01 ; table
       (let* ((reftype (read-valtype input))
              (limits (read-limits input)))
         (make-wasm-import module name :table
                          (make-tabletype reftype limits))))
      (#x02 ; memory
       (let ((limits (read-limits input)))
         (make-wasm-import module name :memory
                          (make-memtype limits))))
      (#x03 ; global
       (let* ((valtype (read-valtype input))
              (mut (read-byte* input)))
         (make-wasm-import module name :global
                          (make-globaltype valtype (= mut 1))))))))

(defun read-import-section (input)
  "Read the import section."
  (read-vec input #'read-import))

;;; ============================================================
;;; Function Section
;;; ============================================================

(defun read-function-section (input)
  "Read the function section (type indices only)."
  (read-vec input (lambda (inp) (read-u32 inp))))

;;; ============================================================
;;; Table Section
;;; ============================================================

(defun read-limits (input)
  "Read a limits value."
  (let ((flag (read-byte* input)))
    (ecase flag
      (0 (make-limits (read-u32 input)))
      (1 (let ((min (read-u32 input))
               (max (read-u32 input)))
           (make-limits min max))))))

(defun read-tabletype (input)
  "Read a table type."
  (let* ((reftype (read-valtype input))
         (limits (read-limits input)))
    (make-tabletype reftype limits)))

(defun read-table-section (input)
  "Read the table section."
  (read-vec input #'read-tabletype))

;;; ============================================================
;;; Memory Section
;;; ============================================================

(defun read-memtype (input)
  "Read a memory type."
  (make-memtype (read-limits input)))

(defun read-memory-section (input)
  "Read the memory section."
  (read-vec input #'read-memtype))

;;; ============================================================
;;; Global Section
;;; ============================================================

(defun read-globaltype (input)
  "Read a global type."
  (let* ((valtype (read-valtype input))
         (mut (read-byte* input)))
    (make-globaltype valtype (= mut 1))))

(defun read-global (input)
  "Read a global definition."
  (let* ((type (read-globaltype input))
         (init (decode-init-expr input)))
    (make-wasm-global-def type init)))

(defun read-global-section (input)
  "Read the global section."
  (read-vec input #'read-global))

;;; ============================================================
;;; Export Section
;;; ============================================================

(defun read-export (input)
  "Read a single export entry."
  (let* ((name (read-name input))
         (kind-byte (read-byte* input))
         (kind (ecase kind-byte
                 (#x00 :func)
                 (#x01 :table)
                 (#x02 :memory)
                 (#x03 :global)))
         (index (read-u32 input)))
    (make-wasm-export name kind index)))

(defun read-export-section (input)
  "Read the export section."
  (read-vec input #'read-export))

;;; ============================================================
;;; Start Section
;;; ============================================================

(defun read-start-section (input)
  "Read the start section. Returns the function index."
  (read-u32 input))

;;; ============================================================
;;; Element Section
;;; ============================================================

(defun read-elem-segment (input)
  "Read a single element segment."
  (let ((flags (read-u32 input)))
    (cond
      ;; Type 0: active, funcref, table 0, expr offset, vec(funcidx)
      ((= flags 0)
       (let* ((offset (decode-init-expr input))
              (func-indices (read-vec input (lambda (inp) (read-u32 inp)))))
         (make-wasm-elem :kind 0 :type :funcref :table-index 0
                         :offset-expr offset
                         :init func-indices
                         :mode :active)))
      ;; Type 1: passive, elemkind, vec(funcidx)
      ((= flags 1)
       (let* ((elemkind (read-byte* input))
              (func-indices (read-vec input (lambda (inp) (read-u32 inp)))))
         (declare (ignore elemkind))
         (make-wasm-elem :kind 1 :type :funcref
                         :init func-indices
                         :mode :passive)))
      ;; Type 2: active, tableidx, expr offset, elemkind, vec(funcidx)
      ((= flags 2)
       (let* ((table-index (read-u32 input))
              (offset (decode-init-expr input))
              (elemkind (read-byte* input))
              (func-indices (read-vec input (lambda (inp) (read-u32 inp)))))
         (declare (ignore elemkind))
         (make-wasm-elem :kind 2 :type :funcref :table-index table-index
                         :offset-expr offset
                         :init func-indices
                         :mode :active)))
      ;; Type 3: declarative, elemkind, vec(funcidx)
      ((= flags 3)
       (let* ((elemkind (read-byte* input))
              (func-indices (read-vec input (lambda (inp) (read-u32 inp)))))
         (declare (ignore elemkind))
         (make-wasm-elem :kind 3 :type :funcref
                         :init func-indices
                         :mode :declarative)))
      ;; Type 4: active, funcref, table 0, expr offset, vec(expr)
      ((= flags 4)
       (let* ((offset (decode-init-expr input))
              (init-exprs (read-vec input (lambda (inp) (decode-init-expr inp)))))
         (make-wasm-elem :kind 4 :type :funcref :table-index 0
                         :offset-expr offset
                         :init init-exprs
                         :mode :active)))
      ;; Type 5: passive, reftype, vec(expr)
      ((= flags 5)
       (let* ((reftype (read-valtype input)))
         (unless (reftype-p reftype)
           (decode-error "malformed reference type"
                         :offset (binary-input-pos input)))
         (let ((init-exprs (read-vec input (lambda (inp) (decode-init-expr inp)))))
           (make-wasm-elem :kind 5 :type reftype
                           :init init-exprs
                           :mode :passive))))
      ;; Type 6: active, tableidx, expr offset, reftype, vec(expr)
      ((= flags 6)
       (let* ((table-index (read-u32 input))
              (offset (decode-init-expr input))
              (reftype (read-valtype input)))
         (unless (reftype-p reftype)
           (decode-error "malformed reference type"
                         :offset (binary-input-pos input)))
         (let ((init-exprs (read-vec input (lambda (inp) (decode-init-expr inp)))))
           (make-wasm-elem :kind 6 :type reftype :table-index table-index
                           :offset-expr offset
                           :init init-exprs
                           :mode :active))))
      ;; Type 7: declarative, reftype, vec(expr)
      ((= flags 7)
       (let* ((reftype (read-valtype input)))
         (unless (reftype-p reftype)
           (decode-error "malformed reference type"
                         :offset (binary-input-pos input)))
         (let ((init-exprs (read-vec input (lambda (inp) (decode-init-expr inp)))))
           (make-wasm-elem :kind 7 :type reftype
                           :init init-exprs
                           :mode :declarative))))
      (t
       (decode-error (format nil "Unknown element segment flags: ~D" flags)
                     :offset (binary-input-pos input))))))

(defun read-element-section (input)
  "Read the element section."
  (read-vec input #'read-elem-segment))

;;; ============================================================
;;; Code Section
;;; ============================================================

(defvar *max-locals* 1000000
  "Maximum number of locals in a function.")

(defun read-code-entry (input)
  "Read a single code entry (function body).
Returns (locals . instructions) where locals is a flat list of valtypes."
  (let* ((body-size (read-u32 input))
         (body-input (sub-input input body-size))
         ;; Read locals as (count . type) pairs, then expand
         (local-pairs (read-vec body-input
                                (lambda (inp)
                                  (let ((count (read-u32 inp))
                                        (vt (read-valtype inp)))
                                    (cons count vt)))))
         ;; Validate total locals count before expanding
         (total-locals (loop for (count . vt) in local-pairs
                             sum count))
         (_ (when (> total-locals *max-locals*)
              (decode-error (format nil "too many locals: ~D" total-locals))))
         (locals (loop for (count . vt) in local-pairs
                       append (make-list count :initial-element vt)))
         ;; Decode instructions
         (instructions (decode-instruction-sequence body-input)))
    (declare (ignore _))
    (unless (binary-input-eof-p body-input)
      (decode-error "section size mismatch"
                    :offset (binary-input-pos body-input)))
    (cons locals instructions)))

(defun read-code-section (input)
  "Read the code section. Returns a list of (locals . instructions)."
  (read-vec input #'read-code-entry))

;;; ============================================================
;;; Data Section
;;; ============================================================

(defun read-data-segment (input)
  "Read a single data segment."
  (let ((flags (read-u32 input)))
    (cond
      ;; Type 0: active, memory 0, expr offset, bytes
      ((= flags 0)
       (let* ((offset (decode-init-expr input))
              (size (read-u32 input))
              (bytes (read-bytes* input size)))
         (make-wasm-data :memory-index 0
                         :offset-expr offset
                         :bytes bytes
                         :mode :active)))
      ;; Type 1: passive, bytes
      ((= flags 1)
       (let* ((size (read-u32 input))
              (bytes (read-bytes* input size)))
         (make-wasm-data :bytes bytes
                         :mode :passive)))
      ;; Type 2: active, memory index, expr offset, bytes
      ((= flags 2)
       (let* ((mem-idx (read-u32 input))
              (offset (decode-init-expr input))
              (size (read-u32 input))
              (bytes (read-bytes* input size)))
         (make-wasm-data :memory-index mem-idx
                         :offset-expr offset
                         :bytes bytes
                         :mode :active)))
      (t
       (decode-error (format nil "Unknown data segment flags: ~D" flags)
                     :offset (binary-input-pos input))))))

(defun read-data-section (input)
  "Read the data section."
  (read-vec input #'read-data-segment))

;;; ============================================================
;;; Data Count Section
;;; ============================================================

(defun read-data-count-section (input)
  "Read the data count section."
  (read-u32 input))

;;; ============================================================
;;; Custom Section
;;; ============================================================

(defun read-custom-section (input size)
  "Read a custom section of SIZE bytes."
  (let* ((section-input (sub-input input size))
         (name (read-name section-input))
         (remaining (binary-input-remaining section-input))
         (bytes (if (plusp remaining)
                    (read-bytes* section-input remaining)
                    (make-array 0 :element-type '(unsigned-byte 8)))))
    (make-wasm-custom name bytes)))

;;; ============================================================
;;; Instruction Scanning Helpers
;;; ============================================================

(defun instructions-use-data-ops-p (instrs)
  "Check if any instruction in INSTRS (or nested bodies) uses memory.init or data.drop."
  (dolist (instr instrs nil)
    (when (typecase instr
            (wasm-idx-op
             (member (wasm-idx-op-name instr) '(:memory.init :data.drop)))
            (wasm-block
             (instructions-use-data-ops-p (wasm-block-body instr)))
            (wasm-if
             (or (instructions-use-data-ops-p (wasm-if-then-body instr))
                 (instructions-use-data-ops-p (wasm-if-else-body instr))))
            (t nil))
      (return t))))

(defun code-uses-data-instructions-p (funcs)
  "Check if any function in FUNCS uses memory.init or data.drop."
  (dolist (wf funcs nil)
    (when (instructions-use-data-ops-p (wasm-func-body wf))
      (return t))))

;;; ============================================================
;;; Module Reader
;;; ============================================================

(defun section-order (id)
  "Return the canonical ordering index for section ID.
The data-count section (12) appears between element (9) and code (10)."
  (case id
    (12 10)   ; data-count comes after element (order 9), before code
    (10 11)   ; code
    (11 12)   ; data
    (otherwise id)))

(defun read-module (input)
  "Read a complete Wasm module from binary INPUT.
Returns a wasm-module structure."
  (read-module-header input)
  (let ((module (make-wasm-module))
        (type-indices nil)
        (last-section-order 0))
    ;; Read sections
    (loop while (not (binary-input-eof-p input))
          do (let* ((section-id (read-byte* input))
                    (section-size (read-u32 input)))
               ;; Validate section ordering (custom sections exempt)
               (unless (= section-id +section-custom+)
                 (let ((order (section-order section-id)))
                   (when (<= order last-section-order)
                     (decode-error "unexpected content after last section"
                                   :offset (binary-input-pos input)))
                   (setf last-section-order order)))
               (cond
                 ((= section-id +section-custom+)
                  (let ((custom (read-custom-section input section-size)))
                    (push custom (wasm-module-custom module))))

                 ((= section-id +section-type+)
                  (let ((section-input (sub-input input section-size)))
                    (setf (wasm-module-types module)
                          (read-type-section section-input))
                    (unless (binary-input-eof-p section-input)
                      (decode-error "section size mismatch"
                                    :offset (binary-input-pos section-input)))))

                 ((= section-id +section-import+)
                  (let ((section-input (sub-input input section-size)))
                    (setf (wasm-module-imports module)
                          (read-import-section section-input))
                    (unless (binary-input-eof-p section-input)
                      (decode-error "section size mismatch"
                                    :offset (binary-input-pos section-input)))))

                 ((= section-id +section-function+)
                  (let ((section-input (sub-input input section-size)))
                    (setf type-indices
                          (read-function-section section-input))
                    (unless (binary-input-eof-p section-input)
                      (decode-error "section size mismatch"
                                    :offset (binary-input-pos section-input)))))

                 ((= section-id +section-table+)
                  (let ((section-input (sub-input input section-size)))
                    (setf (wasm-module-tables module)
                          (read-table-section section-input))
                    (unless (binary-input-eof-p section-input)
                      (decode-error "section size mismatch"
                                    :offset (binary-input-pos section-input)))))

                 ((= section-id +section-memory+)
                  (let ((section-input (sub-input input section-size)))
                    (setf (wasm-module-memories module)
                          (read-memory-section section-input))
                    (unless (binary-input-eof-p section-input)
                      (decode-error "section size mismatch"
                                    :offset (binary-input-pos section-input)))))

                 ((= section-id +section-global+)
                  (let ((section-input (sub-input input section-size)))
                    (setf (wasm-module-globals module)
                          (read-global-section section-input))
                    (unless (binary-input-eof-p section-input)
                      (decode-error "section size mismatch"
                                    :offset (binary-input-pos section-input)))))

                 ((= section-id +section-export+)
                  (let ((section-input (sub-input input section-size)))
                    (setf (wasm-module-exports module)
                          (read-export-section section-input))
                    (unless (binary-input-eof-p section-input)
                      (decode-error "section size mismatch"
                                    :offset (binary-input-pos section-input)))))

                 ((= section-id +section-start+)
                  (let ((section-input (sub-input input section-size)))
                    (setf (wasm-module-start module)
                          (read-start-section section-input))
                    (unless (binary-input-eof-p section-input)
                      (decode-error "section size mismatch"
                                    :offset (binary-input-pos section-input)))))

                 ((= section-id +section-element+)
                  (let ((section-input (sub-input input section-size)))
                    (setf (wasm-module-elements module)
                          (read-element-section section-input))
                    (unless (binary-input-eof-p section-input)
                      (decode-error "section size mismatch"
                                    :offset (binary-input-pos section-input)))))

                 ((= section-id +section-code+)
                  (let ((section-input (sub-input input section-size)))
                    (let ((code-entries (read-code-section section-input)))
                      ;; Validate function/code section consistency
                      (unless (= (length type-indices) (length code-entries))
                        (decode-error "function and code section have inconsistent lengths"
                                      :offset (binary-input-pos input)))
                      ;; Merge code entries with type indices
                      (setf (wasm-module-funcs module)
                            (loop for type-idx in type-indices
                                  for (locals . instrs) in code-entries
                                  collect (make-wasm-func type-idx
                                                          :locals locals
                                                          :body instrs))))
                    (unless (binary-input-eof-p section-input)
                      (decode-error "section size mismatch"
                                    :offset (binary-input-pos section-input)))))

                 ((= section-id +section-data+)
                  (let ((section-input (sub-input input section-size)))
                    (setf (wasm-module-data module)
                          (read-data-section section-input))
                    (unless (binary-input-eof-p section-input)
                      (decode-error "section size mismatch"
                                    :offset (binary-input-pos section-input)))))

                 ((= section-id +section-data-count+)
                  (let ((section-input (sub-input input section-size)))
                    (setf (wasm-module-data-count module)
                          (read-data-count-section section-input))
                    (unless (binary-input-eof-p section-input)
                      (decode-error "section size mismatch"
                                    :offset (binary-input-pos section-input)))))

                 (t
                  ;; Unknown section id: malformed
                  (decode-error (format nil "malformed section id: ~D" section-id)
                                :offset (binary-input-pos input))))))
    ;; Check for unexpected trailing bytes
    (unless (binary-input-eof-p input)
      (decode-error "unexpected content after last section"
                    :offset (binary-input-pos input)))
    ;; Check function/code section consistency
    (when (and type-indices (null (wasm-module-funcs module)))
      (decode-error "function and code section have inconsistent lengths"
                    :offset (binary-input-pos input)))
    ;; Validate data count consistency
    (when (wasm-module-data-count module)
      (unless (= (wasm-module-data-count module)
                 (length (wasm-module-data module)))
        (decode-error "data count and data section have inconsistent lengths"
                      :offset (binary-input-pos input))))
    ;; Check: if code uses memory.init or data.drop, data count section is required
    (when (and (null (wasm-module-data-count module))
               (wasm-module-funcs module)
               (code-uses-data-instructions-p (wasm-module-funcs module)))
      (decode-error "data count section required"
                    :offset (binary-input-pos input)))
    ;; Reverse accumulated custom sections
    (setf (wasm-module-custom module)
          (nreverse (wasm-module-custom module)))
    ;; Validate module types
    (validate-module module)
    module))
