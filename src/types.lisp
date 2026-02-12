;;;; types.lisp - WebAssembly Type Definitions and Instruction Structures
;;;;
;;;; Data structures representing Wasm modules, types, functions,
;;;; and structured instructions for the interpreter.
;;;; Derived from clysm/wasm-types.lisp with GC types removed
;;;; and instruction structures added.

(in-package #:cl-wasm)

;;; ============================================================
;;; Wasm Value Types
;;; ============================================================

(defparameter *valtype-byte-to-keyword*
  '((#x7F . :i32)
    (#x7E . :i64)
    (#x7D . :f32)
    (#x7C . :f64)
    (#x7B . :v128)
    (#x70 . :funcref)
    (#x6F . :externref))
  "Mapping from binary encoding to value type keywords (MVP).")

(defparameter *valtype-keyword-to-byte*
  '((:i32 . #x7F)
    (:i64 . #x7E)
    (:f32 . #x7D)
    (:f64 . #x7C)
    (:v128 . #x7B)
    (:funcref . #x70)
    (:externref . #x6F))
  "Mapping from value type keywords to binary encoding.")

(defun numtype-p (vt)
  "Return T if VT is a numeric value type."
  (member vt '(:i32 :i64 :f32 :f64)))

(defun reftype-p (vt)
  "Return T if VT is a reference type."
  (member vt '(:funcref :externref)))

;;; ============================================================
;;; Function Types
;;; ============================================================

(defstruct (wasm-functype (:constructor make-functype (params results)))
  "A Wasm function type: params -> results."
  (params nil :type list)
  (results nil :type list))

;;; ============================================================
;;; Limits
;;; ============================================================

(defstruct (wasm-limits (:constructor make-limits (min &optional max)))
  "Memory or table limits."
  (min 0 :type integer)
  (max nil :type (or null integer)))

;;; ============================================================
;;; Memory Type
;;; ============================================================

(defstruct (wasm-memtype (:constructor make-memtype (limits)))
  "A Wasm memory type."
  (limits nil :type wasm-limits))

;;; ============================================================
;;; Table Type
;;; ============================================================

(defstruct (wasm-tabletype (:constructor make-tabletype (reftype limits)))
  "A Wasm table type."
  (reftype :funcref)
  (limits nil :type wasm-limits))

;;; ============================================================
;;; Global Type
;;; ============================================================

(defstruct (wasm-globaltype (:constructor make-globaltype (valtype mutable)))
  "A Wasm global type."
  (valtype nil)
  (mutable nil :type boolean))

;;; ============================================================
;;; Imports
;;; ============================================================

(defstruct (wasm-import (:constructor make-wasm-import (module name kind desc)))
  "A Wasm import entry."
  (module "" :type string)
  (name "" :type string)
  (kind nil)     ; :func, :table, :memory, :global
  (desc nil))    ; type index, tabletype, memtype, or globaltype

;;; ============================================================
;;; Exports
;;; ============================================================

(defstruct (wasm-export (:constructor make-wasm-export (name kind index)))
  "A Wasm export entry."
  (name "" :type string)
  (kind nil)     ; :func, :table, :memory, :global
  (index 0 :type integer))

;;; ============================================================
;;; Functions (decoded module-level)
;;; ============================================================

(defstruct (wasm-func (:constructor %make-wasm-func))
  "A Wasm function (decoded from code section)."
  (type-index 0 :type integer)
  (locals nil :type list)    ; list of valtypes (expanded, one per local)
  (body nil :type list))     ; list of instruction structures

(defun make-wasm-func (type-index &key locals body)
  (%make-wasm-func :type-index type-index :locals locals :body body))

;;; ============================================================
;;; Global definition (in module)
;;; ============================================================

(defstruct (wasm-global-def (:constructor make-wasm-global-def (type init-expr)))
  "A Wasm global definition."
  (type nil :type wasm-globaltype)
  (init-expr nil :type list))  ; list of instruction structures

;;; ============================================================
;;; Element Segments
;;; ============================================================

(defstruct (wasm-elem (:constructor %make-wasm-elem))
  "A Wasm element segment."
  (kind 0 :type integer)        ; element kind
  (type :funcref)                ; element type
  (table-index 0 :type integer)
  (offset-expr nil :type list)   ; init expr for active segments
  (init nil :type list)          ; list of init expressions or func indices
  (mode :active))                ; :active, :passive, :declarative

(defun make-wasm-elem (&key (kind 0) (type :funcref) (table-index 0)
                             offset-expr init (mode :active))
  (%make-wasm-elem :kind kind :type type :table-index table-index
                   :offset-expr offset-expr :init init :mode mode))

;;; ============================================================
;;; Data Segments
;;; ============================================================

(defstruct (wasm-data (:constructor %make-wasm-data))
  "A Wasm data segment."
  (memory-index 0 :type integer)
  (offset-expr nil :type list)   ; init expr for active segments
  (bytes #() :type (simple-array (unsigned-byte 8) (*)))
  (mode :active))                ; :active or :passive

(defun make-wasm-data (&key (memory-index 0) offset-expr bytes (mode :active))
  (%make-wasm-data :memory-index memory-index
                   :offset-expr offset-expr
                   :bytes bytes
                   :mode mode))

;;; ============================================================
;;; Custom Sections
;;; ============================================================

(defstruct (wasm-custom (:constructor make-wasm-custom (name bytes)))
  "A Wasm custom section."
  (name "" :type string)
  (bytes #() :type (simple-array (unsigned-byte 8) (*))))

;;; ============================================================
;;; Module
;;; ============================================================

(defstruct (wasm-module (:constructor %make-wasm-module))
  "A complete decoded Wasm module."
  (types nil :type list)         ; list of wasm-functype
  (imports nil :type list)       ; list of wasm-import
  (funcs nil :type list)         ; list of wasm-func
  (tables nil :type list)        ; list of wasm-tabletype
  (memories nil :type list)      ; list of wasm-memtype
  (globals nil :type list)       ; list of wasm-global-def
  (exports nil :type list)       ; list of wasm-export
  (start nil :type (or null integer))
  (elements nil :type list)      ; list of wasm-elem
  (data nil :type list)          ; list of wasm-data
  (data-count nil :type (or null integer))
  (custom nil :type list))       ; list of wasm-custom

(defun make-wasm-module ()
  "Create an empty Wasm module."
  (%make-wasm-module))

;;; ============================================================
;;; Instruction Structures
;;; ============================================================

(defstruct (wasm-op (:constructor make-wasm-op (name)))
  "A simple instruction with no immediates."
  (name nil :type keyword))

(defstruct (wasm-idx-op (:constructor make-wasm-idx-op (name index)))
  "An instruction with a single index immediate."
  (name nil :type keyword)
  (index 0 :type integer))

(defstruct (wasm-dual-idx-op (:constructor make-wasm-dual-idx-op (name index1 index2)))
  "An instruction with two index immediates (e.g. table.copy, table.init)."
  (name nil :type keyword)
  (index1 0 :type integer)
  (index2 0 :type integer))

(defstruct (wasm-const (:constructor make-wasm-const (type value)))
  "A constant instruction (i32.const, i64.const, f32.const, f64.const)."
  (type nil :type keyword)     ; :i32, :i64, :f32, :f64
  (value 0))                   ; integer or float bits

(defstruct (wasm-block (:constructor make-wasm-block (name blocktype body)))
  "A block or loop instruction with nested body."
  (name nil :type keyword)     ; :block or :loop
  (blocktype nil)              ; nil (void), keyword (valtype), or functype index
  (body nil :type list))       ; list of instructions

(defstruct (wasm-if (:constructor make-wasm-if (blocktype then-body else-body)))
  "An if instruction with then and optional else branches."
  (blocktype nil)
  (then-body nil :type list)
  (else-body nil :type list))

(defstruct (wasm-memop (:constructor make-wasm-memop (name align offset)))
  "A memory instruction with alignment and offset immediates."
  (name nil :type keyword)
  (align 0 :type integer)
  (offset 0 :type integer))

(defstruct (wasm-br-table (:constructor make-wasm-br-table (targets default)))
  "A br_table instruction."
  (targets nil :type list)     ; list of label indices
  (default 0 :type integer))

(defstruct (wasm-call-indirect (:constructor make-wasm-call-indirect (type-index table-index)))
  "A call_indirect instruction."
  (type-index 0 :type integer)
  (table-index 0 :type integer))

(defstruct (wasm-select-typed (:constructor make-wasm-select-typed (types)))
  "A typed select instruction."
  (types nil :type list))

(defstruct (wasm-memory-size (:constructor make-wasm-memory-size ()))
  "A memory.size instruction.")

(defstruct (wasm-memory-grow (:constructor make-wasm-memory-grow ()))
  "A memory.grow instruction.")
