;;;; conditions.lisp - cl-wasm Error Conditions
;;;;
;;;; Hierarchical condition system for WebAssembly runtime errors

(in-package #:cl-wasm)

;;; ============================================================
;;; Base Condition
;;; ============================================================

(define-condition wasm-error (error)
  ((message :initarg :message
            :initform nil
            :reader wasm-error-message)
   (context :initarg :context
            :initform nil
            :reader wasm-error-context))
  (:report (lambda (condition stream)
             (format stream "WebAssembly error: ~A"
                     (or (wasm-error-message condition)
                         "Unknown error"))
             (when (wasm-error-context condition)
               (format stream "~%Context: ~S"
                       (wasm-error-context condition)))))
  (:documentation "Base condition for all cl-wasm errors."))

;;; ============================================================
;;; Decode Errors
;;; ============================================================

(define-condition wasm-decode-error (wasm-error)
  ((offset :initarg :offset
           :initform nil
           :reader wasm-decode-error-offset))
  (:report (lambda (condition stream)
             (format stream "WebAssembly decode error")
             (when (wasm-decode-error-offset condition)
               (format stream " at offset ~D"
                       (wasm-decode-error-offset condition)))
             (format stream ": ~A"
                     (or (wasm-error-message condition)
                         "Invalid binary format"))))
  (:documentation "Condition signaled during binary decoding."))

;;; ============================================================
;;; Validation Errors
;;; ============================================================

(define-condition wasm-validation-error (wasm-error)
  ()
  (:report (lambda (condition stream)
             (format stream "WebAssembly validation error: ~A"
                     (or (wasm-error-message condition)
                         "Invalid module"))))
  (:documentation "Condition signaled during module validation."))

;;; ============================================================
;;; Link Errors
;;; ============================================================

(define-condition wasm-link-error (wasm-error)
  ((import-module :initarg :import-module
                  :initform nil
                  :reader wasm-link-error-import-module)
   (import-name :initarg :import-name
                :initform nil
                :reader wasm-link-error-import-name))
  (:report (lambda (condition stream)
             (format stream "WebAssembly link error: ~A"
                     (or (wasm-error-message condition)
                         "Unresolved import"))
             (when (wasm-link-error-import-module condition)
               (format stream "~%Import: ~A.~A"
                       (wasm-link-error-import-module condition)
                       (or (wasm-link-error-import-name condition) "?")))))
  (:documentation "Condition signaled during module instantiation/linking."))

;;; ============================================================
;;; Runtime Trap
;;; ============================================================

(define-condition wasm-trap (wasm-error)
  ()
  (:report (lambda (condition stream)
             (format stream "WebAssembly trap: ~A"
                     (or (wasm-error-message condition)
                         "unreachable"))))
  (:documentation "Condition signaled for Wasm runtime traps."))

;;; ============================================================
;;; Error Signaling Helpers
;;; ============================================================

(defun decode-error (message &key offset context)
  "Signal a decode error."
  (error 'wasm-decode-error
         :message message
         :offset offset
         :context context))

(defun validation-error (message &key context)
  "Signal a validation error."
  (error 'wasm-validation-error
         :message message
         :context context))

(defun link-error* (message &key import-module import-name context)
  "Signal a link error."
  (error 'wasm-link-error
         :message message
         :import-module import-module
         :import-name import-name
         :context context))

(defun trap (message &key context)
  "Signal a runtime trap."
  (error 'wasm-trap
         :message message
         :context context))
