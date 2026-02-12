;;;; instruction-decoder.lisp - Wasm Instruction Decoder
;;;;
;;;; Decodes byte sequences into structured instruction trees.
;;;; Handles block nesting, if/else, and all immediate types.

(in-package #:cl-wasm)

;;; ============================================================
;;; Init Expression Decoder
;;; ============================================================

(defun decode-init-expr (input)
  "Decode an init expression (constant expression terminated by end).
Returns a list of instruction structures."
  (let ((instrs nil))
    (loop
      (let ((byte (peek-byte* input)))
        (when (= byte #x0B) ; end
          (read-byte* input) ; consume end
          (return (nreverse instrs)))
        (push (decode-instruction input) instrs)))))

;;; ============================================================
;;; Instruction Sequence Decoder
;;; ============================================================

(defun decode-instruction-sequence (input)
  "Decode a sequence of instructions terminated by end (0x0B).
Returns a list of instruction structures."
  (let ((instrs nil))
    (loop
      (when (binary-input-eof-p input)
        (decode-error "unexpected end of section or function"
                      :offset (binary-input-pos input)))
      (let ((byte (peek-byte* input)))
        (when (= byte #x0B) ; end
          (read-byte* input) ; consume end
          (return (nreverse instrs)))
        (push (decode-instruction input) instrs)))))

(defun decode-instruction-sequence-to-else-or-end (input)
  "Decode instructions until else (0x05) or end (0x0B).
Returns (values instructions terminated-by) where terminated-by is :else or :end."
  (let ((instrs nil))
    (loop
      (when (binary-input-eof-p input)
        (decode-error "unexpected end of section or function"
                      :offset (binary-input-pos input)))
      (let ((byte (peek-byte* input)))
        (cond
          ((= byte #x05) ; else
           (read-byte* input)
           (return-from decode-instruction-sequence-to-else-or-end
             (values (nreverse instrs) :else)))
          ((= byte #x0B) ; end
           (read-byte* input)
           (return-from decode-instruction-sequence-to-else-or-end
             (values (nreverse instrs) :end)))
          (t
           (push (decode-instruction input) instrs)))))))

;;; ============================================================
;;; Single Instruction Decoder
;;; ============================================================

(defun decode-instruction (input)
  "Decode a single instruction from INPUT. Returns an instruction structure."
  (let* ((byte (read-byte* input))
         (entry (lookup-opcode byte)))
    (cond
      ;; 0xFC prefix
      ((= byte #xFC)
       (decode-fc-instruction input))

      ;; Known opcode
      (entry
       (let ((name (car entry))
             (imm (cdr entry)))
         (ecase imm
           ;; No immediates
           ((nil)
            (make-wasm-op name))

           ;; Single index
           (:idx
            (make-wasm-idx-op name (read-u32 input)))

           ;; i32 constant
           (:i32
            (make-wasm-const :i32 (read-s32 input)))

           ;; i64 constant
           (:i64
            (make-wasm-const :i64 (read-s64 input)))

           ;; f32 constant (4 raw bytes)
           (:f32
            (make-wasm-const :f32 (read-f32 input)))

           ;; f64 constant (8 raw bytes)
           (:f64
            (make-wasm-const :f64 (read-f64 input)))

           ;; Memory operation (align + offset)
           (:memarg
            (let ((align (read-u32 input))
                  (offset (read-u32 input)))
              (make-wasm-memop name align offset)))

           ;; Block (block or loop)
           (:block
            (let* ((blocktype (read-blocktype input))
                   (body (decode-instruction-sequence input)))
              (make-wasm-block name blocktype body)))

           ;; If/else
           (:if
            (let ((blocktype (read-blocktype input)))
              (multiple-value-bind (then-body terminator)
                  (decode-instruction-sequence-to-else-or-end input)
                (let ((else-body
                        (if (eq terminator :else)
                            (decode-instruction-sequence input)
                            nil)))
                  (make-wasm-if blocktype then-body else-body)))))

           ;; br_table
           (:br-table
            (let* ((targets (read-vec input (lambda (inp) (read-u32 inp))))
                   (default (read-u32 input)))
              (make-wasm-br-table targets default)))

           ;; call_indirect
           (:call-indirect
            (let ((type-index (read-u32 input))
                  (table-index (read-u32 input)))
              (make-wasm-call-indirect type-index table-index)))

           ;; typed select
           (:select-t
            (let ((types (read-vec input #'read-valtype)))
              (make-wasm-select-typed types)))

           ;; memory.size, memory.grow (0x00 byte for memory index)
           (:memory
            (let ((_memidx (read-byte* input)))
              (declare (ignore _memidx))
              (if (eq name :memory.size)
                  (make-wasm-memory-size)
                  (make-wasm-memory-grow)))))))

      ;; Unknown opcode
      (t
       (decode-error (format nil "Unknown opcode: #x~2,'0X" byte)
                     :offset (1- (binary-input-pos input)))))))

;;; ============================================================
;;; 0xFC Prefixed Instructions
;;; ============================================================

(defun decode-fc-instruction (input)
  "Decode a 0xFC-prefixed instruction."
  (let* ((sub-opcode (read-u32 input))
         (entry (lookup-fc-opcode sub-opcode)))
    (unless entry
      (decode-error (format nil "Unknown 0xFC opcode: ~D" sub-opcode)
                    :offset (binary-input-pos input)))
    (let ((name (car entry))
          (imm (cdr entry)))
      (case imm
        ;; No immediates (saturating truncation)
        ((nil)
         (make-wasm-op name))
        ;; Single index
        (:idx
         (make-wasm-idx-op name (read-u32 input)))
        ;; memory.init: dataidx + 0x00
        (:memory-init
         (let ((data-idx (read-u32 input))
               (_memidx (read-byte* input)))
           (declare (ignore _memidx))
           (make-wasm-idx-op name data-idx)))
        ;; memory.copy: 0x00 0x00
        (:memory-copy
         (let ((_dst (read-byte* input))
               (_src (read-byte* input)))
           (declare (ignore _dst _src))
           (make-wasm-op name)))
        ;; memory.fill: 0x00
        (:memory-fill
         (let ((_memidx (read-byte* input)))
           (declare (ignore _memidx))
           (make-wasm-op name)))
        ;; table.init: elemidx + tableidx
        (:table-init
         (let ((elem-idx (read-u32 input))
               (table-idx (read-u32 input)))
           (make-wasm-dual-idx-op name elem-idx table-idx)))
        ;; table.copy: dst-tableidx + src-tableidx
        (:table-copy
         (let ((dst (read-u32 input))
               (src (read-u32 input)))
           (make-wasm-dual-idx-op name dst src)))
        (otherwise
         (decode-error (format nil "Unhandled 0xFC immediate type: ~S for ~S" imm name)
                       :offset (binary-input-pos input)))))))
