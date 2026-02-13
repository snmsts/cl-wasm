;;;; cl-wasm.asd - System Definition
;;;;
;;;; Pure Common Lisp WebAssembly Runtime
;;;; No external dependencies - ANSI CL compliant

(asdf:defsystem #:cl-wasm
  :description "Pure Common Lisp WebAssembly Runtime"
  :author "cl-wasm Authors"
  :license "MIT"
  :version "0.1.0"
  :depends-on ()
  :serial t
  :pathname "src"
  :components
  ((:file "packages")
   (:file "util")
   (:file "conditions")
   (:file "ieee754")
   (:file "leb128")
   (:file "types")
   (:file "opcode")
   (:file "binary-reader")
   (:file "instruction-decoder")
   (:file "validation")
   (:file "memory")
   (:file "store")
   (:file "interpreter")
   (:file "compiler")
   (:file "host")
   (:file "instantiate")
   (:file "api")
   (:file "wasi")
   (:file "asdf")))

(asdf:defsystem #:cl-wasm/test
  :description "cl-wasm Test Suite"
  :depends-on (#:cl-wasm)
  :serial t
  :pathname "test"
  :components
  ((:file "packages")
   (:file "framework")
   (:file "runner")
   (:module "spec"
    :components
    ((:file "wast-parser")
     (:file "spec-runner")
     (:file "json-runner")))))

(defmethod asdf:perform ((op asdf:test-op)
                         (system (eql (asdf:find-system '#:cl-wasm))))
  (asdf:load-system '#:cl-wasm/test)
  (uiop:symbol-call '#:cl-wasm/test '#:run-all-tests))
