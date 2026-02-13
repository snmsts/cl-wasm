;;;; store.lisp - Wasm Runtime Store
;;;;
;;;; Runtime instances for modules, functions, globals, tables, etc.
;;;; A store holds all runtime state for Wasm execution.

(in-package #:cl-wasm)

;;; ============================================================
;;; Function Instance
;;; ============================================================

(defstruct (wasm-func-instance (:constructor %make-func-instance))
  "A runtime function instance."
  (type nil :type wasm-functype)       ; function type
  (module-instance nil)                ; back-reference to module instance
  (code nil)                           ; wasm-func (decoded) or host function
  (host-function nil)                  ; non-nil for host functions
  (compiled-raw nil))                  ; raw calling convention: (caller-stk caller-sp) -> new-sp

(defun make-wasm-func-instance (type module-instance code)
  "Create a Wasm function instance."
  (%make-func-instance :type type
                       :module-instance module-instance
                       :code code))

(defun make-host-func-instance (type host-function)
  "Create a host function instance."
  (%make-func-instance :type type
                       :host-function host-function))

;;; ============================================================
;;; Global Instance
;;; ============================================================

(defstruct (wasm-global-instance (:constructor %make-global-instance))
  "A runtime global variable instance."
  (type nil :type wasm-globaltype)
  (value nil))                         ; tagged value (type . raw-value)

(defun make-wasm-global-instance (type initial-value)
  "Create a global instance."
  (%make-global-instance :type type :value initial-value))

(defun global-get (global)
  "Get the current value of a global instance."
  (wasm-global-instance-value global))

(defun global-set (global value)
  "Set the value of a mutable global instance."
  (unless (wasm-globaltype-mutable (wasm-global-instance-type global))
    (trap "attempt to set immutable global"))
  (setf (wasm-global-instance-value global) value))

;;; ============================================================
;;; Table Instance
;;; ============================================================

(defstruct (wasm-table-instance (:constructor %make-table-instance))
  "A runtime table instance."
  (type nil :type wasm-tabletype)
  (elements nil :type (simple-array t (*))))  ; array of funcref or externref

(defun make-wasm-table-instance (tabletype)
  "Create a table instance."
  (let ((size (wasm-limits-min (wasm-tabletype-limits tabletype))))
    (%make-table-instance
     :type tabletype
     :elements (make-array size :initial-element nil))))

(defun table-get (table index)
  "Get element at INDEX from TABLE."
  (let ((elems (wasm-table-instance-elements table)))
    (when (>= index (length elems))
      (trap (format nil "undefined element: table index ~D out of bounds ~D"
                    index (length elems))))
    (aref elems index)))

(defun table-set (table index value)
  "Set element at INDEX in TABLE to VALUE."
  (let ((elems (wasm-table-instance-elements table)))
    (when (>= index (length elems))
      (trap (format nil "undefined element: table index ~D out of bounds ~D"
                    index (length elems))))
    (setf (aref elems index) value)))

(defun table-size (table)
  "Return the current size of TABLE."
  (length (wasm-table-instance-elements table)))

(defconstant +table-max-size+ (expt 2 20)
  "Hard limit on table size to prevent heap exhaustion.")

(defun table-grow (table delta init-value)
  "Grow TABLE by DELTA elements, initializing new elements to INIT-VALUE.
Returns the old size on success, or -1 on failure."
  (let* ((old-size (table-size table))
         (new-size (+ old-size delta))
         (max (wasm-limits-max (wasm-tabletype-limits (wasm-table-instance-type table)))))
    (when (or (and max (> new-size max))
              (> new-size +table-max-size+))
      (return-from table-grow -1))
    (let ((new-elems (make-array new-size :initial-element init-value)))
      (replace new-elems (wasm-table-instance-elements table))
      (setf (wasm-table-instance-elements table) new-elems)
      old-size)))

(defun table-fill (table dest value count)
  "Fill COUNT elements starting at DEST with VALUE."
  (let ((size (table-size table)))
    (when (> (+ dest count) size)
      (trap "out of bounds table access"))
    (let ((elems (wasm-table-instance-elements table)))
      (loop for i from dest below (+ dest count)
            do (setf (aref elems i) value)))))

(defun table-copy (table-dst table-src dest src count)
  "Copy COUNT elements from TABLE-SRC at SRC to TABLE-DST at DEST.
Handles overlapping regions correctly."
  (let ((dst-size (table-size table-dst))
        (src-size (table-size table-src)))
    (when (> (+ dest count) dst-size)
      (trap "out of bounds table access"))
    (when (> (+ src count) src-size)
      (trap "out of bounds table access"))
    (let ((dst-elems (wasm-table-instance-elements table-dst))
          (src-elems (wasm-table-instance-elements table-src)))
      (if (and (eq dst-elems src-elems) (> dest src))
          ;; Overlapping, copy backwards
          (loop for i from (1- count) downto 0
                do (setf (aref dst-elems (+ dest i))
                         (aref src-elems (+ src i))))
          ;; Non-overlapping or forward copy
          (loop for i from 0 below count
                do (setf (aref dst-elems (+ dest i))
                         (aref src-elems (+ src i))))))))

(defun table-init (table elem-segment dest src count)
  "Copy COUNT elements from ELEM-SEGMENT starting at SRC to TABLE at DEST."
  (when (> (+ src count) (length elem-segment))
    (trap "out of bounds table access"))
  (when (> (+ dest count) (table-size table))
    (trap "out of bounds table access"))
  (let ((elems (wasm-table-instance-elements table)))
    (loop for i from 0 below count
          for elem = (nth (+ src i) elem-segment)
          do (setf (aref elems (+ dest i)) elem))))

;;; ============================================================
;;; Module Instance
;;; ============================================================

(defstruct (wasm-module-instance (:constructor %make-module-instance))
  "A runtime module instance."
  (module nil)                         ; the decoded wasm-module
  (types nil :type list)               ; list of wasm-functype
  (func-addrs nil :type list)          ; list of function instance indices
  (table-addrs nil :type list)         ; list of table instance indices
  (memory-addrs nil :type list)        ; list of memory instance indices
  (global-addrs nil :type list)        ; list of global instance indices
  (exports nil :type list)             ; alist of (name . export-value)
  ;; Direct instance references (for simpler access)
  (funcs #() :type (simple-array t (*)))
  (tables #() :type (simple-array t (*)))
  (memories #() :type (simple-array t (*)))
  (globals #() :type (simple-array t (*)))
  ;; Data segments (for memory.init/data.drop)
  (data-segments nil :type list)
  ;; Element segments (for table.init/elem.drop)
  (elem-segments nil :type list))

(defun make-module-instance (module)
  "Create an empty module instance for MODULE."
  (%make-module-instance :module module
                         :types (wasm-module-types module)))

(defun module-instance-get-func (instance index)
  "Get function instance at INDEX."
  (aref (wasm-module-instance-funcs instance) index))

(defun module-instance-get-table (instance index)
  "Get table instance at INDEX."
  (aref (wasm-module-instance-tables instance) index))

(defun module-instance-get-memory (instance index)
  "Get memory instance at INDEX."
  (aref (wasm-module-instance-memories instance) index))

(defun module-instance-get-global (instance index)
  "Get global instance at INDEX."
  (aref (wasm-module-instance-globals instance) index))

;;; ============================================================
;;; Store
;;; ============================================================

(defstruct (wasm-store (:constructor make-wasm-store ()))
  "The Wasm runtime store. Holds all runtime instances."
  (funcs (make-array 0 :adjustable t :fill-pointer 0))
  (tables (make-array 0 :adjustable t :fill-pointer 0))
  (memories (make-array 0 :adjustable t :fill-pointer 0))
  (globals (make-array 0 :adjustable t :fill-pointer 0)))

(defun store-alloc-func (store func-instance)
  "Allocate a function instance in the store. Returns its index."
  (let ((idx (length (wasm-store-funcs store))))
    (vector-push-extend func-instance (wasm-store-funcs store))
    idx))

(defun store-alloc-table (store table-instance)
  "Allocate a table instance in the store. Returns its index."
  (let ((idx (length (wasm-store-tables store))))
    (vector-push-extend table-instance (wasm-store-tables store))
    idx))

(defun store-alloc-memory (store memory-instance)
  "Allocate a memory instance in the store. Returns its index."
  (let ((idx (length (wasm-store-memories store))))
    (vector-push-extend memory-instance (wasm-store-memories store))
    idx))

(defun store-alloc-global (store global-instance)
  "Allocate a global instance in the store. Returns its index."
  (let ((idx (length (wasm-store-globals store))))
    (vector-push-extend global-instance (wasm-store-globals store))
    idx))
