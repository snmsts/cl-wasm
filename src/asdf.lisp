;;;; asdf.lisp - ASDF Integration
;;;;
;;;; Provides :wasm-module-file ASDF component type.
;;;; Similar to CFFI's groveller pattern.
;;;;
;;;; Usage in .asd files:
;;;; (defsystem :my-app
;;;;   :defsystem-depends-on (:cl-wasm)
;;;;   :depends-on (:cl-wasm)
;;;;   :components
;;;;   ((:wasm-module-file "crypto"
;;;;     :package :my-crypto
;;;;     :imports (:env ...))
;;;;    (:file "main")))

(in-package #:cl-wasm)

;;; ============================================================
;;; ASDF Component Type
;;; ============================================================

(defclass asdf::wasm-module-file (asdf:source-file)
  ((type :initform "wasm")
   (package-name :initarg :package :initform nil
                 :accessor wasm-module-file-package)
   (import-spec :initarg :imports :initform nil
                :accessor wasm-module-file-imports)
   (wasi :initarg :wasi :initform nil
         :accessor wasm-module-file-wasi))
  (:documentation "ASDF component for Wasm binary modules.
Set :wasi t to automatically provide WASI imports."))

(defmethod asdf:source-file-type ((component asdf::wasm-module-file)
                                  (system asdf:system))
  "wasm")

;;; ============================================================
;;; Load Operation
;;; ============================================================

(defmethod asdf:perform ((op asdf:load-op)
                         (component asdf::wasm-module-file))
  "Load and instantiate a Wasm module, optionally defining a package."
  (let* ((path (asdf:component-pathname component))
         (pkg-name (wasm-module-file-package component))
         (use-wasi (wasm-module-file-wasi component))
         (module (load-module path))
         (instance (if use-wasi
                       (instantiate-with-wasi module)
                       (instantiate module))))
    ;; If a package name is specified, define the package with exports
    (when pkg-name
      (let* ((pkg-name-str (string pkg-name))
             (pkg (or (find-package pkg-name-str)
                      (make-package pkg-name-str :use nil))))
        ;; Expose the module instance as *MODULE-INSTANCE*
        (let ((inst-sym (intern "*MODULE-INSTANCE*" pkg)))
          (export inst-sym pkg)
          (proclaim `(special ,inst-sym))
          (set inst-sym instance))
        ;; Register exports as functions in the package
        (dolist (export-entry (wasm-module-instance-exports instance))
          (let* ((name (car export-entry))
                 (kind (cadr export-entry))
                 (lisp-name (wasm-name-to-lisp-name name))
                 (sym (intern lisp-name pkg)))
            (export sym pkg)
            (when (eq kind :func)
              (let ((inst-captured instance)
                    (name-captured name))
                (setf (symbol-function sym)
                      (lambda (&rest args)
                        (apply #'call-export inst-captured name-captured args)))))))
        pkg))))

(defmethod asdf:perform ((op asdf:compile-op)
                         (component asdf::wasm-module-file))
  "Compile op for Wasm module — validates the binary."
  (let* ((path (asdf:component-pathname component)))
    (when (probe-file path)
      ;; Validate by attempting to decode
      (load-module path))
    (values)))

(defmethod asdf:input-files ((op asdf:compile-op)
                             (component asdf::wasm-module-file))
  (list (asdf:component-pathname component)))

(defmethod asdf:output-files ((op asdf:compile-op)
                              (component asdf::wasm-module-file))
  nil)

(defmethod asdf:input-files ((op asdf:load-op)
                             (component asdf::wasm-module-file))
  (list (asdf:component-pathname component)))
