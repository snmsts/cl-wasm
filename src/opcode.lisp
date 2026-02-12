;;;; opcode.lisp - Complete MVP Opcode Table
;;;;
;;;; Mapping from opcode bytes to instruction keywords and immediate shapes.
;;;; Derived from clysm *wasm-opcodes* (inverted) with full MVP coverage.
;;;;
;;;; Immediate shapes:
;;;;   nil         — no immediates
;;;;   :idx        — single u32 index
;;;;   :i32        — s32 constant
;;;;   :i64        — s64 constant
;;;;   :f32        — 4-byte f32 constant
;;;;   :f64        — 8-byte f64 constant
;;;;   :memarg     — align:u32 + offset:u32
;;;;   :block      — blocktype (handled by instruction decoder)
;;;;   :if         — blocktype + then/else (handled by instruction decoder)
;;;;   :br-table   — vec(label) + default label
;;;;   :call-indirect — typeidx:u32 + tableidx:u32
;;;;   :select-t   — vec(valtype)
;;;;   :memory     — 0x00 byte (memory index, always 0 in MVP)

(in-package #:cl-wasm)

;;; ============================================================
;;; Single-byte opcodes
;;; ============================================================

(defparameter *opcode-table* (make-hash-table)
  "Maps opcode byte -> (keyword . immediate-shape).")

(defun register-opcode (byte name &optional (immediate nil))
  "Register a single-byte opcode."
  (setf (gethash byte *opcode-table*) (cons name immediate)))

(defun lookup-opcode (byte)
  "Look up an opcode by byte. Returns (keyword . immediate-shape) or NIL."
  (gethash byte *opcode-table*))

;;; Control Instructions
(register-opcode #x00 :unreachable)
(register-opcode #x01 :nop)
(register-opcode #x02 :block :block)
(register-opcode #x03 :loop :block)
(register-opcode #x04 :if :if)
(register-opcode #x05 :else)
(register-opcode #x0B :end)
(register-opcode #x0C :br :idx)
(register-opcode #x0D :br_if :idx)
(register-opcode #x0E :br_table :br-table)
(register-opcode #x0F :return)
(register-opcode #x10 :call :idx)
(register-opcode #x11 :call_indirect :call-indirect)

;;; Reference Instructions
(register-opcode #xD0 :ref.null :idx)       ; heaptype
(register-opcode #xD1 :ref.is_null)
(register-opcode #xD2 :ref.func :idx)

;;; Parametric Instructions
(register-opcode #x1A :drop)
(register-opcode #x1B :select)
(register-opcode #x1C :select_t :select-t)

;;; Variable Instructions
(register-opcode #x20 :local.get :idx)
(register-opcode #x21 :local.set :idx)
(register-opcode #x22 :local.tee :idx)
(register-opcode #x23 :global.get :idx)
(register-opcode #x24 :global.set :idx)

;;; Table Instructions
(register-opcode #x25 :table.get :idx)
(register-opcode #x26 :table.set :idx)

;;; Memory Instructions
(register-opcode #x28 :i32.load :memarg)
(register-opcode #x29 :i64.load :memarg)
(register-opcode #x2A :f32.load :memarg)
(register-opcode #x2B :f64.load :memarg)
(register-opcode #x2C :i32.load8_s :memarg)
(register-opcode #x2D :i32.load8_u :memarg)
(register-opcode #x2E :i32.load16_s :memarg)
(register-opcode #x2F :i32.load16_u :memarg)
(register-opcode #x30 :i64.load8_s :memarg)
(register-opcode #x31 :i64.load8_u :memarg)
(register-opcode #x32 :i64.load16_s :memarg)
(register-opcode #x33 :i64.load16_u :memarg)
(register-opcode #x34 :i64.load32_s :memarg)
(register-opcode #x35 :i64.load32_u :memarg)
(register-opcode #x36 :i32.store :memarg)
(register-opcode #x37 :i64.store :memarg)
(register-opcode #x38 :f32.store :memarg)
(register-opcode #x39 :f64.store :memarg)
(register-opcode #x3A :i32.store8 :memarg)
(register-opcode #x3B :i32.store16 :memarg)
(register-opcode #x3C :i64.store8 :memarg)
(register-opcode #x3D :i64.store16 :memarg)
(register-opcode #x3E :i64.store32 :memarg)
(register-opcode #x3F :memory.size :memory)
(register-opcode #x40 :memory.grow :memory)

;;; Numeric Constants
(register-opcode #x41 :i32.const :i32)
(register-opcode #x42 :i64.const :i64)
(register-opcode #x43 :f32.const :f32)
(register-opcode #x44 :f64.const :f64)

;;; i32 Comparison
(register-opcode #x45 :i32.eqz)
(register-opcode #x46 :i32.eq)
(register-opcode #x47 :i32.ne)
(register-opcode #x48 :i32.lt_s)
(register-opcode #x49 :i32.lt_u)
(register-opcode #x4A :i32.gt_s)
(register-opcode #x4B :i32.gt_u)
(register-opcode #x4C :i32.le_s)
(register-opcode #x4D :i32.le_u)
(register-opcode #x4E :i32.ge_s)
(register-opcode #x4F :i32.ge_u)

;;; i64 Comparison
(register-opcode #x50 :i64.eqz)
(register-opcode #x51 :i64.eq)
(register-opcode #x52 :i64.ne)
(register-opcode #x53 :i64.lt_s)
(register-opcode #x54 :i64.lt_u)
(register-opcode #x55 :i64.gt_s)
(register-opcode #x56 :i64.gt_u)
(register-opcode #x57 :i64.le_s)
(register-opcode #x58 :i64.le_u)
(register-opcode #x59 :i64.ge_s)
(register-opcode #x5A :i64.ge_u)

;;; f32 Comparison
(register-opcode #x5B :f32.eq)
(register-opcode #x5C :f32.ne)
(register-opcode #x5D :f32.lt)
(register-opcode #x5E :f32.gt)
(register-opcode #x5F :f32.le)
(register-opcode #x60 :f32.ge)

;;; f64 Comparison
(register-opcode #x61 :f64.eq)
(register-opcode #x62 :f64.ne)
(register-opcode #x63 :f64.lt)
(register-opcode #x64 :f64.gt)
(register-opcode #x65 :f64.le)
(register-opcode #x66 :f64.ge)

;;; i32 Arithmetic
(register-opcode #x67 :i32.clz)
(register-opcode #x68 :i32.ctz)
(register-opcode #x69 :i32.popcnt)
(register-opcode #x6A :i32.add)
(register-opcode #x6B :i32.sub)
(register-opcode #x6C :i32.mul)
(register-opcode #x6D :i32.div_s)
(register-opcode #x6E :i32.div_u)
(register-opcode #x6F :i32.rem_s)
(register-opcode #x70 :i32.rem_u)
(register-opcode #x71 :i32.and)
(register-opcode #x72 :i32.or)
(register-opcode #x73 :i32.xor)
(register-opcode #x74 :i32.shl)
(register-opcode #x75 :i32.shr_s)
(register-opcode #x76 :i32.shr_u)
(register-opcode #x77 :i32.rotl)
(register-opcode #x78 :i32.rotr)

;;; i64 Arithmetic
(register-opcode #x79 :i64.clz)
(register-opcode #x7A :i64.ctz)
(register-opcode #x7B :i64.popcnt)
(register-opcode #x7C :i64.add)
(register-opcode #x7D :i64.sub)
(register-opcode #x7E :i64.mul)
(register-opcode #x7F :i64.div_s)
(register-opcode #x80 :i64.div_u)
(register-opcode #x81 :i64.rem_s)
(register-opcode #x82 :i64.rem_u)
(register-opcode #x83 :i64.and)
(register-opcode #x84 :i64.or)
(register-opcode #x85 :i64.xor)
(register-opcode #x86 :i64.shl)
(register-opcode #x87 :i64.shr_s)
(register-opcode #x88 :i64.shr_u)
(register-opcode #x89 :i64.rotl)
(register-opcode #x8A :i64.rotr)

;;; f32 Arithmetic
(register-opcode #x8B :f32.abs)
(register-opcode #x8C :f32.neg)
(register-opcode #x8D :f32.ceil)
(register-opcode #x8E :f32.floor)
(register-opcode #x8F :f32.trunc)
(register-opcode #x90 :f32.nearest)
(register-opcode #x91 :f32.sqrt)
(register-opcode #x92 :f32.add)
(register-opcode #x93 :f32.sub)
(register-opcode #x94 :f32.mul)
(register-opcode #x95 :f32.div)
(register-opcode #x96 :f32.min)
(register-opcode #x97 :f32.max)
(register-opcode #x98 :f32.copysign)

;;; f64 Arithmetic
(register-opcode #x99 :f64.abs)
(register-opcode #x9A :f64.neg)
(register-opcode #x9B :f64.ceil)
(register-opcode #x9C :f64.floor)
(register-opcode #x9D :f64.trunc)
(register-opcode #x9E :f64.nearest)
(register-opcode #x9F :f64.sqrt)
(register-opcode #xA0 :f64.add)
(register-opcode #xA1 :f64.sub)
(register-opcode #xA2 :f64.mul)
(register-opcode #xA3 :f64.div)
(register-opcode #xA4 :f64.min)
(register-opcode #xA5 :f64.max)
(register-opcode #xA6 :f64.copysign)

;;; Conversions
(register-opcode #xA7 :i32.wrap_i64)
(register-opcode #xA8 :i32.trunc_f32_s)
(register-opcode #xA9 :i32.trunc_f32_u)
(register-opcode #xAA :i32.trunc_f64_s)
(register-opcode #xAB :i32.trunc_f64_u)
(register-opcode #xAC :i64.extend_i32_s)
(register-opcode #xAD :i64.extend_i32_u)
(register-opcode #xAE :i64.trunc_f32_s)
(register-opcode #xAF :i64.trunc_f32_u)
(register-opcode #xB0 :i64.trunc_f64_s)
(register-opcode #xB1 :i64.trunc_f64_u)
(register-opcode #xB2 :f32.convert_i32_s)
(register-opcode #xB3 :f32.convert_i32_u)
(register-opcode #xB4 :f32.convert_i64_s)
(register-opcode #xB5 :f32.convert_i64_u)
(register-opcode #xB6 :f32.demote_f64)
(register-opcode #xB7 :f64.convert_i32_s)
(register-opcode #xB8 :f64.convert_i32_u)
(register-opcode #xB9 :f64.convert_i64_s)
(register-opcode #xBA :f64.convert_i64_u)
(register-opcode #xBB :f64.promote_f32)

;;; Reinterpretations
(register-opcode #xBC :i32.reinterpret_f32)
(register-opcode #xBD :i64.reinterpret_f64)
(register-opcode #xBE :f32.reinterpret_i32)
(register-opcode #xBF :f64.reinterpret_i64)

;;; Sign Extension (post-MVP, part of sign-extension-ops proposal, now standard)
(register-opcode #xC0 :i32.extend8_s)
(register-opcode #xC1 :i32.extend16_s)
(register-opcode #xC2 :i64.extend8_s)
(register-opcode #xC3 :i64.extend16_s)
(register-opcode #xC4 :i64.extend32_s)

;;; ============================================================
;;; 0xFC prefixed opcodes (saturating truncation, bulk memory, etc.)
;;; ============================================================

(defparameter *opcode-fc-table* (make-hash-table)
  "Maps 0xFC sub-opcode -> (keyword . immediate-shape).")

(defun register-fc-opcode (sub-byte name &optional (immediate nil))
  "Register a 0xFC-prefixed opcode."
  (setf (gethash sub-byte *opcode-fc-table*) (cons name immediate)))

(defun lookup-fc-opcode (sub-byte)
  "Look up a 0xFC-prefixed opcode."
  (gethash sub-byte *opcode-fc-table*))

;;; Saturating Truncation
(register-fc-opcode 0 :i32.trunc_sat_f32_s)
(register-fc-opcode 1 :i32.trunc_sat_f32_u)
(register-fc-opcode 2 :i32.trunc_sat_f64_s)
(register-fc-opcode 3 :i32.trunc_sat_f64_u)
(register-fc-opcode 4 :i64.trunc_sat_f32_s)
(register-fc-opcode 5 :i64.trunc_sat_f32_u)
(register-fc-opcode 6 :i64.trunc_sat_f64_s)
(register-fc-opcode 7 :i64.trunc_sat_f64_u)

;;; Bulk Memory Operations
(register-fc-opcode 8  :memory.init :memory-init)    ; dataidx + 0x00
(register-fc-opcode 9  :data.drop :idx)
(register-fc-opcode 10 :memory.copy :memory-copy)     ; 0x00 0x00
(register-fc-opcode 11 :memory.fill :memory-fill)     ; 0x00

;;; Table Operations
(register-fc-opcode 12 :table.init :table-init)       ; elemidx + tableidx
(register-fc-opcode 13 :elem.drop :idx)
(register-fc-opcode 14 :table.copy :table-copy)       ; tableidx + tableidx
(register-fc-opcode 15 :table.grow :idx)
(register-fc-opcode 16 :table.size :idx)
(register-fc-opcode 17 :table.fill :idx)
