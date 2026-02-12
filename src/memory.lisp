;;;; memory.lisp - Wasm Linear Memory Implementation
;;;;
;;;; Page-based memory with little-endian load/store operations.
;;;; Host-endian independent: byte operations use explicit shift+OR.

(in-package #:cl-wasm)

(defconstant +page-size+ 65536
  "Wasm page size: 64 KiB.")

(defconstant +max-pages+ 65536
  "Maximum number of pages (4 GiB address space).")

;;; ============================================================
;;; Memory Instance
;;; ============================================================

(defstruct (wasm-memory-instance (:constructor %make-memory-instance))
  "A Wasm linear memory instance."
  (data #() :type (simple-array (unsigned-byte 8) (*)))
  (min-pages 0 :type fixnum)
  (max-pages nil :type (or null fixnum))   ; nil = no max limit
  (current-pages 0 :type fixnum))

(defun make-memory-instance (min-pages &optional max-pages)
  "Create a memory instance with MIN-PAGES initial pages."
  (let ((size (* min-pages +page-size+)))
    (%make-memory-instance
     :data (make-array size :element-type '(unsigned-byte 8)
                            :initial-element 0)
     :min-pages min-pages
     :max-pages max-pages
     :current-pages min-pages)))

(defun memory-size (mem)
  "Return the current memory size in pages."
  (wasm-memory-instance-current-pages mem))

(defun memory-byte-size (mem)
  "Return the current memory size in bytes."
  (length (wasm-memory-instance-data mem)))

;;; ============================================================
;;; Bounds Checking
;;; ============================================================

(defun memory-check-bounds (mem addr size)
  "Check that addr..addr+size-1 is within memory bounds.
Signals wasm-trap on out-of-bounds."
  (when (or (< addr 0)
            (> (+ addr size) (memory-byte-size mem)))
    (trap (format nil "out of bounds memory access: addr=~D size=~D mem-size=~D"
                  addr size (memory-byte-size mem)))))

;;; ============================================================
;;; Load Operations (little-endian)
;;; ============================================================

(defun memory-load-u8 (mem addr)
  "Load an unsigned 8-bit value."
  (memory-check-bounds mem addr 1)
  (aref (wasm-memory-instance-data mem) addr))

(defun memory-load-s8 (mem addr)
  "Load a signed 8-bit value."
  (let ((v (memory-load-u8 mem addr)))
    (if (>= v 128) (- v 256) v)))

(defun memory-load-u16 (mem addr)
  "Load an unsigned 16-bit value (little-endian)."
  (memory-check-bounds mem addr 2)
  (let ((data (wasm-memory-instance-data mem)))
    (logior (aref data addr)
            (ash (aref data (+ addr 1)) 8))))

(defun memory-load-s16 (mem addr)
  "Load a signed 16-bit value (little-endian)."
  (let ((v (memory-load-u16 mem addr)))
    (if (>= v 32768) (- v 65536) v)))

(defun memory-load-u32 (mem addr)
  "Load an unsigned 32-bit value (little-endian)."
  (memory-check-bounds mem addr 4)
  (let ((data (wasm-memory-instance-data mem)))
    (logior (aref data addr)
            (ash (aref data (+ addr 1)) 8)
            (ash (aref data (+ addr 2)) 16)
            (ash (aref data (+ addr 3)) 24))))

(defun memory-load-s32 (mem addr)
  "Load a signed 32-bit value (little-endian)."
  (let ((v (memory-load-u32 mem addr)))
    (if (>= v #x80000000) (- v #x100000000) v)))

(defun memory-load-u64 (mem addr)
  "Load an unsigned 64-bit value (little-endian)."
  (memory-check-bounds mem addr 8)
  (let ((data (wasm-memory-instance-data mem)))
    (logior (aref data addr)
            (ash (aref data (+ addr 1)) 8)
            (ash (aref data (+ addr 2)) 16)
            (ash (aref data (+ addr 3)) 24)
            (ash (aref data (+ addr 4)) 32)
            (ash (aref data (+ addr 5)) 40)
            (ash (aref data (+ addr 6)) 48)
            (ash (aref data (+ addr 7)) 56))))

(defun memory-load-s64 (mem addr)
  "Load a signed 64-bit value (little-endian)."
  (let ((v (memory-load-u64 mem addr)))
    (if (>= v #x8000000000000000) (- v #x10000000000000000) v)))

;;; ============================================================
;;; Store Operations (little-endian)
;;; ============================================================

(defun memory-store-u8 (mem addr value)
  "Store an 8-bit value."
  (memory-check-bounds mem addr 1)
  (setf (aref (wasm-memory-instance-data mem) addr)
        (logand value #xFF)))

(defun memory-store-u16 (mem addr value)
  "Store a 16-bit value (little-endian)."
  (memory-check-bounds mem addr 2)
  (let ((data (wasm-memory-instance-data mem)))
    (setf (aref data addr) (logand value #xFF))
    (setf (aref data (+ addr 1)) (logand (ash value -8) #xFF))))

(defun memory-store-u32 (mem addr value)
  "Store a 32-bit value (little-endian)."
  (memory-check-bounds mem addr 4)
  (let ((data (wasm-memory-instance-data mem)))
    (setf (aref data addr) (logand value #xFF))
    (setf (aref data (+ addr 1)) (logand (ash value -8) #xFF))
    (setf (aref data (+ addr 2)) (logand (ash value -16) #xFF))
    (setf (aref data (+ addr 3)) (logand (ash value -24) #xFF))))

(defun memory-store-u64 (mem addr value)
  "Store a 64-bit value (little-endian)."
  (memory-check-bounds mem addr 8)
  (let ((data (wasm-memory-instance-data mem)))
    (setf (aref data addr) (logand value #xFF))
    (setf (aref data (+ addr 1)) (logand (ash value -8) #xFF))
    (setf (aref data (+ addr 2)) (logand (ash value -16) #xFF))
    (setf (aref data (+ addr 3)) (logand (ash value -24) #xFF))
    (setf (aref data (+ addr 4)) (logand (ash value -32) #xFF))
    (setf (aref data (+ addr 5)) (logand (ash value -40) #xFF))
    (setf (aref data (+ addr 6)) (logand (ash value -48) #xFF))
    (setf (aref data (+ addr 7)) (logand (ash value -56) #xFF))))

;;; ============================================================
;;; Memory Grow
;;; ============================================================

(defun memory-grow (mem delta-pages)
  "Grow memory by DELTA-PAGES pages.
Returns the previous page count on success, or -1 on failure."
  (let* ((old-pages (wasm-memory-instance-current-pages mem))
         (new-pages (+ old-pages delta-pages)))
    ;; Check limits
    (cond
      ((< delta-pages 0)
       -1)
      ((> new-pages +max-pages+)
       -1)
      ((and (wasm-memory-instance-max-pages mem)
            (> new-pages (wasm-memory-instance-max-pages mem)))
       -1)
      (t
       (let* ((old-size (* old-pages +page-size+))
              (new-size (* new-pages +page-size+))
              (new-data (make-array new-size :element-type '(unsigned-byte 8)
                                             :initial-element 0)))
         ;; Copy old data
         (replace new-data (wasm-memory-instance-data mem)
                  :end2 old-size)
         (setf (wasm-memory-instance-data mem) new-data)
         (setf (wasm-memory-instance-current-pages mem) new-pages)
         old-pages)))))

;;; ============================================================
;;; Bulk Memory Operations
;;; ============================================================

(defun memory-fill (mem dest value count)
  "Fill COUNT bytes starting at DEST with VALUE."
  (memory-check-bounds mem dest count)
  (let ((data (wasm-memory-instance-data mem))
        (byte (logand value #xFF)))
    (fill data byte :start dest :end (+ dest count))))

(defun memory-copy (mem dest src count)
  "Copy COUNT bytes from SRC to DEST (handles overlapping)."
  (memory-check-bounds mem src count)
  (memory-check-bounds mem dest count)
  (let ((data (wasm-memory-instance-data mem)))
    (replace data data :start1 dest :end1 (+ dest count)
                       :start2 src :end2 (+ src count))))

(defun memory-init (mem dest data-bytes src count)
  "Copy COUNT bytes from DATA-BYTES starting at SRC to memory at DEST."
  (when (> (+ src count) (length data-bytes))
    (trap "out of bounds memory access"))
  (memory-check-bounds mem dest count)
  (replace (wasm-memory-instance-data mem) data-bytes
           :start1 dest :end1 (+ dest count)
           :start2 src :end2 (+ src count)))
