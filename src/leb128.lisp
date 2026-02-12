;;;; leb128.lisp - LEB128 Variable-Length Integer Encoding/Decoding
;;;;
;;;; LEB128 (Little Endian Base 128) is used throughout WebAssembly
;;;; for encoding integers in a compact, variable-length format.
;;;;
;;;; Derived from clysm with binary-input support added.

(in-package #:cl-wasm)

;;; ============================================================
;;; Binary Input Abstraction
;;; ============================================================

(defstruct binary-input
  "A byte vector cursor for sequential binary reading."
  (data #() :type (simple-array (unsigned-byte 8) (*)))
  (pos 0 :type fixnum)
  (end 0 :type fixnum))

(defun make-binary-input-from-vector (vector &key (start 0) (end (length vector)))
  "Create a binary-input from a byte vector."
  (make-binary-input :data vector :pos start :end end))

(defun binary-input-remaining (input)
  "Return the number of bytes remaining."
  (- (binary-input-end input) (binary-input-pos input)))

(defun binary-input-eof-p (input)
  "Return T if at end of input."
  (<= (binary-input-end input) (binary-input-pos input)))

(defun read-byte* (input)
  "Read a single byte from INPUT, advancing the position.
Signals wasm-decode-error on EOF."
  (when (binary-input-eof-p input)
    (decode-error "Unexpected end of input"
                  :offset (binary-input-pos input)))
  (prog1 (aref (binary-input-data input) (binary-input-pos input))
    (incf (binary-input-pos input))))

(defun peek-byte* (input)
  "Peek at the next byte without consuming it."
  (when (binary-input-eof-p input)
    (decode-error "Unexpected end of input"
                  :offset (binary-input-pos input)))
  (aref (binary-input-data input) (binary-input-pos input)))

(defun read-bytes* (input count)
  "Read COUNT bytes from INPUT as a fresh byte vector."
  (when (< (binary-input-remaining input) count)
    (decode-error (format nil "Expected ~D bytes, only ~D remaining"
                          count (binary-input-remaining input))
                  :offset (binary-input-pos input)))
  (let ((result (make-array count :element-type '(unsigned-byte 8))))
    (replace result (binary-input-data input)
             :start2 (binary-input-pos input)
             :end2 (+ (binary-input-pos input) count))
    (incf (binary-input-pos input) count)
    result))

(defun sub-input (input size)
  "Create a sub-input of SIZE bytes from INPUT, advancing INPUT past them."
  (when (< (binary-input-remaining input) size)
    (decode-error (format nil "Section size ~D exceeds remaining ~D bytes"
                          size (binary-input-remaining input))
                  :offset (binary-input-pos input)))
  (let ((sub (make-binary-input
              :data (binary-input-data input)
              :pos (binary-input-pos input)
              :end (+ (binary-input-pos input) size))))
    (incf (binary-input-pos input) size)
    sub))

;;; ============================================================
;;; ULEB128 - Unsigned LEB128
;;; ============================================================

(defun read-uleb128 (input &optional (max-bytes nil))
  "Read an unsigned LEB128 value from binary INPUT.
MAX-BYTES limits the number of bytes consumed (5 for u32, 10 for u64)."
  (loop with result = 0
        with shift = 0
        with count = 0
        for byte = (read-byte* input)
        do (incf count)
           (when (and max-bytes (> count max-bytes))
             (decode-error "integer representation too long"
                           :offset (binary-input-pos input)))
           (setf result (logior result (ash (logand byte #x7F) shift)))
           (incf shift 7)
        until (zerop (logand byte #x80))
        finally (return result)))

(defun read-sleb128 (input &optional (max-bytes nil))
  "Read a signed LEB128 value from binary INPUT.
MAX-BYTES limits the number of bytes consumed (5 for s32, 10 for s64)."
  (loop with result = 0
        with shift = 0
        with count = 0
        for byte = (read-byte* input)
        do (incf count)
           (when (and max-bytes (> count max-bytes))
             (decode-error "integer representation too long"
                           :offset (binary-input-pos input)))
           (setf result (logior result (ash (logand byte #x7F) shift)))
           (incf shift 7)
        until (zerop (logand byte #x80))
        ;; Sign extend if necessary
        finally (progn
                  (when (and (< shift (* 8 (ceiling shift 8)))
                             (not (zerop (logand byte #x40))))
                    (setf result (logior result (- (ash 1 shift)))))
                  (return result))))

;;; ============================================================
;;; Standalone encode/decode (for tests and non-streaming use)
;;; ============================================================

(defun encode-uleb128 (value)
  "Encode an unsigned integer VALUE as ULEB128 bytes.
Returns a list of bytes."
  (check-type value (integer 0))
  (if (zerop value)
      (list 0)
      (loop with result = nil
            while (plusp value)
            do (let ((byte (logand value #x7F)))
                 (setf value (ash value -7))
                 (when (plusp value)
                   (setf byte (logior byte #x80)))
                 (push byte result))
            finally (return (nreverse result)))))

(defun encode-sleb128 (value)
  "Encode a signed integer VALUE as SLEB128 bytes.
Returns a list of bytes."
  (check-type value integer)
  (let ((result nil)
        (more t))
    (loop while more
          do (let ((byte (logand value #x7F)))
               (setf value (ash value -7))
               (let ((sign-bit (logand byte #x40)))
                 (if (or (and (zerop value) (zerop sign-bit))
                         (and (= value -1) (not (zerop sign-bit))))
                     (setf more nil)
                     (setf byte (logior byte #x80))))
               (push byte result)))
    (nreverse result)))

(defun decode-uleb128 (bytes &optional (start 0))
  "Decode ULEB128 bytes starting at START index.
Returns two values: the decoded value and the number of bytes consumed."
  (loop with result = 0
        with shift = 0
        for i from start
        for byte = (if (listp bytes) (nth i bytes) (aref bytes i))
        do (setf result (logior result (ash (logand byte #x7F) shift)))
           (incf shift 7)
        until (zerop (logand byte #x80))
        finally (return (values result (1+ (- i start))))))

(defun decode-sleb128 (bytes &optional (start 0))
  "Decode SLEB128 bytes starting at START index.
Returns two values: the decoded value and the number of bytes consumed."
  (loop with result = 0
        with shift = 0
        for i from start
        for byte = (if (listp bytes) (nth i bytes) (aref bytes i))
        do (setf result (logior result (ash (logand byte #x7F) shift)))
           (incf shift 7)
        until (zerop (logand byte #x80))
        finally (progn
                  (when (and (< shift (* 8 (ceiling shift 8)))
                             (not (zerop (logand byte #x40))))
                    (setf result (logior result (- (ash 1 shift)))))
                  (return (values result (1+ (- i start)))))))

;;; ============================================================
;;; Convenience readers for common Wasm types
;;; ============================================================

(defun read-u32 (input)
  "Read a u32 (ULEB128) from INPUT."
  (let ((val (read-uleb128 input 5)))
    (unless (<= val #xFFFFFFFF)
      (decode-error (format nil "integer too large")
                    :offset (binary-input-pos input)))
    val))

(defun read-s32 (input)
  "Read an s32 (SLEB128) from INPUT."
  (let ((val (read-sleb128 input 5)))
    (unless (<= #x-80000000 val #x7FFFFFFF)
      (decode-error (format nil "integer too large")
                    :offset (binary-input-pos input)))
    val))

(defun read-s33 (input)
  "Read an s33 (SLEB128) from INPUT. Used for block types."
  (read-sleb128 input 5))

(defun read-s64 (input)
  "Read an s64 (SLEB128) from INPUT."
  (let ((val (read-sleb128 input 10)))
    (unless (<= #x-8000000000000000 val #x7FFFFFFFFFFFFFFF)
      (decode-error (format nil "integer too large")
                    :offset (binary-input-pos input)))
    val))

(defun read-u64 (input)
  "Read a u64 (ULEB128) from INPUT."
  (let ((val (read-uleb128 input 10)))
    (unless (<= val #xFFFFFFFFFFFFFFFF)
      (decode-error (format nil "integer too large")
                    :offset (binary-input-pos input)))
    val))

(defun read-f32 (input)
  "Read a 32-bit float (little-endian) from INPUT. Returns bit pattern."
  (let ((b0 (read-byte* input))
        (b1 (read-byte* input))
        (b2 (read-byte* input))
        (b3 (read-byte* input)))
    (decode-f32-bytes b0 b1 b2 b3)))

(defun read-f64 (input)
  "Read a 64-bit float (little-endian) from INPUT. Returns bit pattern."
  (let ((b0 (read-byte* input))
        (b1 (read-byte* input))
        (b2 (read-byte* input))
        (b3 (read-byte* input))
        (b4 (read-byte* input))
        (b5 (read-byte* input))
        (b6 (read-byte* input))
        (b7 (read-byte* input)))
    (decode-f64-bytes b0 b1 b2 b3 b4 b5 b6 b7)))

;;; ============================================================
;;; Name/Vector reading
;;; ============================================================

(defun decode-utf8 (bytes)
  "Decode a UTF-8 byte vector into a CL string.
Signals wasm-decode-error on invalid UTF-8."
  (let ((result (make-array 0 :element-type 'character :adjustable t :fill-pointer 0))
        (len (length bytes))
        (i 0))
    (loop while (< i len) do
      (let ((b0 (aref bytes i)))
        (cond
          ;; 1-byte: 0xxxxxxx
          ((< b0 #x80)
           (vector-push-extend (code-char b0) result)
           (incf i))
          ;; Continuation byte at start — invalid
          ((< b0 #xC2)
           (decode-error "malformed UTF-8 encoding" :offset i))
          ;; 2-byte: 110xxxxx 10xxxxxx
          ((< b0 #xE0)
           (when (> (+ i 2) len)
             (decode-error "malformed UTF-8 encoding" :offset i))
           (let ((b1 (aref bytes (+ i 1))))
             (unless (= (logand b1 #xC0) #x80)
               (decode-error "malformed UTF-8 encoding" :offset i))
             (let ((cp (logior (ash (logand b0 #x1F) 6)
                               (logand b1 #x3F))))
               (when (< cp #x80)
                 (decode-error "malformed UTF-8 encoding" :offset i))
               (vector-push-extend (code-char cp) result)
               (incf i 2))))
          ;; 3-byte: 1110xxxx 10xxxxxx 10xxxxxx
          ((< b0 #xF0)
           (when (> (+ i 3) len)
             (decode-error "malformed UTF-8 encoding" :offset i))
           (let ((b1 (aref bytes (+ i 1)))
                 (b2 (aref bytes (+ i 2))))
             (unless (and (= (logand b1 #xC0) #x80)
                          (= (logand b2 #xC0) #x80))
               (decode-error "malformed UTF-8 encoding" :offset i))
             (let ((cp (logior (ash (logand b0 #x0F) 12)
                               (ash (logand b1 #x3F) 6)
                               (logand b2 #x3F))))
               ;; Reject overlong and surrogates
               (when (or (< cp #x800) (<= #xD800 cp #xDFFF))
                 (decode-error "malformed UTF-8 encoding" :offset i))
               (vector-push-extend (code-char cp) result)
               (incf i 3))))
          ;; 4-byte: 11110xxx 10xxxxxx 10xxxxxx 10xxxxxx
          ((< b0 #xF5)
           (when (> (+ i 4) len)
             (decode-error "malformed UTF-8 encoding" :offset i))
           (let ((b1 (aref bytes (+ i 1)))
                 (b2 (aref bytes (+ i 2)))
                 (b3 (aref bytes (+ i 3))))
             (unless (and (= (logand b1 #xC0) #x80)
                          (= (logand b2 #xC0) #x80)
                          (= (logand b3 #xC0) #x80))
               (decode-error "malformed UTF-8 encoding" :offset i))
             (let ((cp (logior (ash (logand b0 #x07) 18)
                               (ash (logand b1 #x3F) 12)
                               (ash (logand b2 #x3F) 6)
                               (logand b3 #x3F))))
               (when (or (< cp #x10000) (> cp #x10FFFF))
                 (decode-error "malformed UTF-8 encoding" :offset i))
               (vector-push-extend (code-char cp) result)
               (incf i 4))))
          ;; 0xF5..0xFF — invalid
          (t
           (decode-error "malformed UTF-8 encoding" :offset i)))))
    (coerce result 'simple-string)))

(defun read-name (input)
  "Read a UTF-8 name string from INPUT."
  (let* ((len (read-u32 input))
         (bytes (read-bytes* input len)))
    (decode-utf8 bytes)))

(defun read-vec (input reader)
  "Read a vector: count followed by repeated READER calls.
READER is called with INPUT for each element."
  (let ((count (read-u32 input)))
    (loop repeat count collect (funcall reader input))))
