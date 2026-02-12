;;;; host.lisp - Host Function Interface
;;;;
;;;; Allows CL functions to be imported into Wasm modules.

(in-package #:cl-wasm)

;;; ============================================================
;;; Import Object
;;; ============================================================

(defstruct (wasm-import-object (:constructor %make-import-object))
  "A collection of host-provided imports organized by module name."
  (entries (make-hash-table :test 'equal)))  ; "module.name" -> import-entry

(defstruct (import-entry (:constructor make-import-entry (kind value)))
  "A single import entry."
  (kind nil)     ; :func, :table, :memory, :global
  (value nil))   ; function instance, table instance, memory instance, or global instance

(defun make-import-object ()
  "Create an empty import object."
  (%make-import-object))

(defun import-object-key (module name)
  "Create a lookup key for an import."
  (format nil "~A.~A" module name))

(defun import-object-add-func (imports module name functype host-fn)
  "Register a host function import.
HOST-FN receives a list of tagged values and returns a list of tagged values."
  (setf (gethash (import-object-key module name)
                 (wasm-import-object-entries imports))
        (make-import-entry :func
                          (make-host-func-instance functype host-fn))))

(defun import-object-add-memory (imports module name memory-instance)
  "Register a memory import."
  (setf (gethash (import-object-key module name)
                 (wasm-import-object-entries imports))
        (make-import-entry :memory memory-instance)))

(defun import-object-add-table (imports module name table-instance)
  "Register a table import."
  (setf (gethash (import-object-key module name)
                 (wasm-import-object-entries imports))
        (make-import-entry :table table-instance)))

(defun import-object-add-global (imports module name global-instance)
  "Register a global import."
  (setf (gethash (import-object-key module name)
                 (wasm-import-object-entries imports))
        (make-import-entry :global global-instance)))

(defun import-object-resolve (imports module name kind)
  "Resolve an import. Returns the import entry or NIL."
  (let ((entry (gethash (import-object-key module name)
                        (wasm-import-object-entries imports))))
    (when (and entry (eq (import-entry-kind entry) kind))
      (import-entry-value entry))))

;;; ============================================================
;;; Convenience: define host function with automatic wrapping
;;; ============================================================

(defun wrap-host-function (param-types result-types cl-function)
  "Wrap a CL function to work with tagged Wasm values.
CL-FUNCTION receives raw (untagged) arguments and returns raw values."
  (declare (ignore param-types))
  (lambda (args)
    (let* ((raw-args (mapcar #'tv-raw args))
           (raw-results (multiple-value-list
                         (apply cl-function raw-args))))
      ;; Tag the results
      (loop for rt in result-types
            for rv in raw-results
            collect (cons rt rv)))))

(defun import-object-add-cl-func (imports module name param-types result-types cl-function)
  "Register a CL function as a Wasm import.
CL-FUNCTION receives raw (unwrapped) arguments and returns raw values.
Wrapping to/from tagged values is automatic."
  (let* ((functype (make-functype param-types result-types))
         (wrapped (wrap-host-function param-types result-types cl-function)))
    (import-object-add-func imports module name functype wrapped)))
