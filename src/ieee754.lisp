;;;; ieee754.lisp - Portable IEEE 754 Floating-Point Bit Operations
;;;;
;;;; Converts between CL floats and their IEEE 754 bit representations
;;;; without using implementation-specific functions like sb-kernel:*-float-bits.
;;;; NaN/Infinity are preserved as bit patterns.

(in-package #:cl-wasm)

;;; ============================================================
;;; Constants
;;; ============================================================

(defconstant +f32-sign-bit+     #x80000000)
(defconstant +f32-exponent-mask+ #x7F800000)
(defconstant +f32-mantissa-mask+ #x007FFFFF)
(defconstant +f32-exponent-bias+ 127)
(defconstant +f32-mantissa-bits+ 23)

(defconstant +f64-sign-bit+     #x8000000000000000)
(defconstant +f64-exponent-mask+ #x7FF0000000000000)
(defconstant +f64-mantissa-mask+ #x000FFFFFFFFFFFFF)
(defconstant +f64-exponent-bias+ 1023)
(defconstant +f64-mantissa-bits+ 52)

;;; Canonical NaN bit patterns
(defconstant +f32-canonical-nan+ #x7FC00000)
(defconstant +f64-canonical-nan+ #x7FF8000000000000)

;;; ============================================================
;;; f32: CL float <-> u32 bits
;;; ============================================================

(defun f32-bits-to-float (bits)
  "Convert a 32-bit IEEE 754 representation to a CL single-float.
Returns the float value; for NaN/Inf, returns the bit pattern unchanged."
  (setf bits (logand bits #xFFFFFFFF))
  (let ((sign (if (logbitp 31 bits) -1 1))
        (exponent (logand (ash bits -23) #xFF))
        (mantissa (logand bits +f32-mantissa-mask+)))
    (cond
      ;; Zero
      ((and (zerop exponent) (zerop mantissa))
       (if (= sign -1) -0.0f0 0.0f0))
      ;; Subnormal
      ((zerop exponent)
       (* sign
          (scale-float (float mantissa 1.0f0) (- 1 +f32-exponent-bias+ +f32-mantissa-bits+))))
      ;; Infinity or NaN — return bits as-is (tagged upstream)
      ((= exponent #xFF)
       bits)
      ;; Normal number
      (t
       (let ((true-exp (- exponent +f32-exponent-bias+))
             (frac (+ 1.0f0 (scale-float (float mantissa 1.0f0) (- +f32-mantissa-bits+)))))
         (* sign (scale-float frac true-exp)))))))

(defun float-to-f32-bits (value)
  "Convert a CL single-float to its 32-bit IEEE 754 representation.
If VALUE is already an integer (NaN/Inf bit pattern), return it directly."
  (if (integerp value)
      value ; already a bit pattern (NaN/Inf)
      (let ((f (coerce value 'single-float)))
        (cond
          ;; Negative zero
          ((and (zerop f) (minusp (float-sign f)))
           +f32-sign-bit+)
          ;; Positive zero
          ((zerop f) 0)
          ;; Normal/Subnormal (or Inf/NaN if CL implementation has them)
          (t
           (handler-case
               (logand
                #xFFFFFFFF ; ensure unsigned 32-bit (workaround SBCL handler-case truncation)
                (multiple-value-bind (significand exponent sign)
                    (integer-decode-float f)
                  (let* ((sign-bit (if (minusp sign) +f32-sign-bit+ 0))
                         (biased-exp (+ exponent +f32-mantissa-bits+
                                        +f32-exponent-bias+)))
                    (if (or (< significand (ash 1 +f32-mantissa-bits+))
                            (<= biased-exp 0))
                        ;; Subnormal: either significand lacks implicit leading 1 (SBCL)
                        ;; or biased exponent is non-positive (ECL normalizes significand)
                        (let ((mantissa (ash significand
                                             (+ exponent +f32-mantissa-bits+
                                                +f32-exponent-bias+ -1))))
                          (logior sign-bit mantissa))
                        ;; Normal
                        (logior sign-bit
                                (ash biased-exp +f32-mantissa-bits+)
                                (logand significand +f32-mantissa-mask+))))))
             (error ()
               ;; CL implementation produced infinity or NaN from arithmetic
               (if (/= f f)
                   +f32-canonical-nan+
                   (if (minusp (float-sign f))
                       (logior +f32-sign-bit+ +f32-exponent-mask+)
                       +f32-exponent-mask+)))))))))

;;; ============================================================
;;; f64: CL float <-> u64 bits
;;; ============================================================

(defun f64-bits-to-float (bits)
  "Convert a 64-bit IEEE 754 representation to a CL double-float.
Returns the float value; for NaN/Inf, returns the bit pattern unchanged."
  (setf bits (logand bits #xFFFFFFFFFFFFFFFF))
  (let ((sign (if (logbitp 63 bits) -1 1))
        (exponent (logand (ash bits -52) #x7FF))
        (mantissa (logand bits +f64-mantissa-mask+)))
    (cond
      ;; Zero
      ((and (zerop exponent) (zerop mantissa))
       (if (= sign -1) -0.0d0 0.0d0))
      ;; Subnormal
      ((zerop exponent)
       (* sign
          (scale-float (float mantissa 1.0d0) (- 1 +f64-exponent-bias+ +f64-mantissa-bits+))))
      ;; Infinity or NaN — return bits as-is
      ((= exponent #x7FF)
       bits)
      ;; Normal number
      (t
       (let ((true-exp (- exponent +f64-exponent-bias+))
             (frac (+ 1.0d0 (scale-float (float mantissa 1.0d0) (- +f64-mantissa-bits+)))))
         (* sign (scale-float frac true-exp)))))))

(defun float-to-f64-bits (value)
  "Convert a CL double-float to its 64-bit IEEE 754 representation.
If VALUE is already an integer (NaN/Inf bit pattern), return it directly."
  (if (integerp value)
      value ; already a bit pattern (NaN/Inf)
      (let ((f (coerce value 'double-float)))
        (cond
          ;; Negative zero
          ((and (zerop f) (minusp (float-sign f)))
           +f64-sign-bit+)
          ;; Positive zero
          ((zerop f) 0)
          ;; Normal/Subnormal (or Inf/NaN if CL implementation has them)
          (t
           (handler-case
               (logand
                #xFFFFFFFFFFFFFFFF ; ensure unsigned 64-bit (workaround SBCL handler-case truncation)
                (multiple-value-bind (significand exponent sign)
                    (integer-decode-float f)
                  (let* ((sign-bit (if (minusp sign) +f64-sign-bit+ 0))
                         (biased-exp (+ exponent +f64-mantissa-bits+
                                        +f64-exponent-bias+)))
                    (if (or (< significand (ash 1 +f64-mantissa-bits+))
                            (<= biased-exp 0))
                        ;; Subnormal (see f32 version for rationale)
                        (let ((mantissa (ash significand
                                             (+ exponent +f64-mantissa-bits+
                                                +f64-exponent-bias+ -1))))
                          (logior sign-bit mantissa))
                        ;; Normal
                        (logior sign-bit
                                (ash biased-exp +f64-mantissa-bits+)
                                (logand significand +f64-mantissa-mask+))))))
             (error ()
               ;; CL implementation produced infinity or NaN from arithmetic
               (if (/= f f)
                   +f64-canonical-nan+
                   (if (minusp (float-sign f))
                       (logior +f64-sign-bit+ +f64-exponent-mask+)
                       +f64-exponent-mask+)))))))))

;;; ============================================================
;;; Predicates on bit patterns
;;; ============================================================

(defun f32-nan-p (bits)
  "Return T if BITS represent an f32 NaN."
  (and (= (logand bits +f32-exponent-mask+) +f32-exponent-mask+)
       (not (zerop (logand bits +f32-mantissa-mask+)))))

(defun f32-inf-p (bits)
  "Return T if BITS represent an f32 infinity."
  (and (= (logand bits +f32-exponent-mask+) +f32-exponent-mask+)
       (zerop (logand bits +f32-mantissa-mask+))))

(defun f64-nan-p (bits)
  "Return T if BITS represent an f64 NaN."
  (and (= (logand bits +f64-exponent-mask+) +f64-exponent-mask+)
       (not (zerop (logand bits +f64-mantissa-mask+)))))

(defun f64-inf-p (bits)
  "Return T if BITS represent an f64 infinity."
  (and (= (logand bits +f64-exponent-mask+) +f64-exponent-mask+)
       (zerop (logand bits +f64-mantissa-mask+))))

;;; ============================================================
;;; Byte encoding/decoding (little-endian)
;;; ============================================================

(defun encode-f32-bytes (bits)
  "Encode 32-bit IEEE 754 value as 4 little-endian bytes."
  (list (logand bits #xFF)
        (logand (ash bits -8) #xFF)
        (logand (ash bits -16) #xFF)
        (logand (ash bits -24) #xFF)))

(defun decode-f32-bytes (b0 b1 b2 b3)
  "Decode 4 little-endian bytes to a 32-bit IEEE 754 value."
  (logior b0 (ash b1 8) (ash b2 16) (ash b3 24)))

(defun encode-f64-bytes (bits)
  "Encode 64-bit IEEE 754 value as 8 little-endian bytes."
  (list (logand bits #xFF)
        (logand (ash bits -8) #xFF)
        (logand (ash bits -16) #xFF)
        (logand (ash bits -24) #xFF)
        (logand (ash bits -32) #xFF)
        (logand (ash bits -40) #xFF)
        (logand (ash bits -48) #xFF)
        (logand (ash bits -56) #xFF)))

(defun decode-f64-bytes (b0 b1 b2 b3 b4 b5 b6 b7)
  "Decode 8 little-endian bytes to a 64-bit IEEE 754 value."
  (logior b0 (ash b1 8) (ash b2 16) (ash b3 24)
          (ash b4 32) (ash b5 40) (ash b6 48) (ash b7 56)))
