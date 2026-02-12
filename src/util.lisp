;;;; util.lisp - Self-contained Utilities
;;;;
;;;; No external dependencies - designed for portability
;;;; Derived from clysm utilities with package name changes

(in-package #:cl-wasm)

;;; ============================================================
;;; Hash Table Utilities
;;; ============================================================

(defun hash-table-keys (hash-table)
  "Return a list of all keys in HASH-TABLE."
  (loop for key being the hash-keys of hash-table
        collect key))

(defun hash-table-values (hash-table)
  "Return a list of all values in HASH-TABLE."
  (loop for value being the hash-values of hash-table
        collect value))

;;; ============================================================
;;; List Utilities
;;; ============================================================

(defun flatten (tree)
  "Flatten a nested list structure into a single list."
  (cond ((null tree) nil)
        ((atom tree) (list tree))
        (t (append (flatten (car tree))
                   (flatten (cdr tree))))))

(defun mappend (function list)
  "Map FUNCTION over LIST and append the results."
  (apply #'append (mapcar function list)))

(defun lastcar (list)
  "Return the last element of LIST."
  (car (last list)))

(defun ensure-list (thing)
  "If THING is a list, return it. Otherwise wrap it in a list."
  (if (listp thing)
      thing
      (list thing)))

(defun alist-get (key alist &key (test #'eql) default)
  "Get the value associated with KEY in ALIST."
  (let ((pair (assoc key alist :test test)))
    (if pair
        (cdr pair)
        default)))

;;; ============================================================
;;; Control Flow Macros
;;; ============================================================

(defmacro if-let ((var form) then &optional else)
  "Bind VAR to the result of FORM; if non-nil execute THEN, else ELSE."
  `(let ((,var ,form))
     (if ,var ,then ,else)))

(defmacro when-let ((var form) &body body)
  "Bind VAR to the result of FORM; if non-nil execute BODY."
  `(let ((,var ,form))
     (when ,var ,@body)))

;;; ============================================================
;;; Symbol/Gensym Utilities
;;; ============================================================

(defmacro with-gensyms (names &body body)
  "Bind each name in NAMES to a fresh gensym."
  `(let ,(mapcar (lambda (name)
                   `(,name (gensym ,(string name))))
                 names)
     ,@body))

;;; ============================================================
;;; Byte/Binary Utilities
;;; ============================================================

(defun bytes-to-vector (bytes)
  "Convert a list of bytes to a vector of (unsigned-byte 8)."
  (make-array (length bytes)
              :element-type '(unsigned-byte 8)
              :initial-contents bytes))

(defun vector-to-bytes (vector)
  "Convert a vector to a list of bytes."
  (coerce vector 'list))

(defun concat-bytes (&rest byte-sequences)
  "Concatenate multiple byte sequences (lists or vectors) into a single vector."
  (let* ((lists (mapcar (lambda (seq)
                          (if (listp seq) seq (coerce seq 'list)))
                        byte-sequences))
         (all-bytes (apply #'append lists)))
    (bytes-to-vector all-bytes)))

;;; ============================================================
;;; String Utilities
;;; ============================================================

(defun string-prefix-p (prefix string)
  "Return T if STRING starts with PREFIX."
  (and (<= (length prefix) (length string))
       (string= prefix string :end2 (length prefix))))

;;; ============================================================
;;; File Utilities
;;; ============================================================

(defun read-file-bytes (pathname)
  "Read entire file as a vector of bytes."
  (with-open-file (stream pathname
                          :direction :input
                          :element-type '(unsigned-byte 8))
    (let* ((length (file-length stream))
           (buffer (make-array length :element-type '(unsigned-byte 8))))
      (read-sequence buffer stream)
      buffer)))
