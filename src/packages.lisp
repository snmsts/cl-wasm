;;;; packages.lisp - cl-wasm Package Definition
;;;;
;;;; Pure Common Lisp WebAssembly Runtime
;;;; No external dependencies - ANSI CL compliant

(defpackage #:cl-wasm
  (:use #:cl)
  (:export
   ;; Public API (api.lisp)
   #:load-module
   #:load-module-from-octets
   #:instantiate
   #:call-export
   #:get-export
   #:define-wasm-module

   ;; Conditions (conditions.lisp)
   #:wasm-error
   #:wasm-decode-error
   #:wasm-validation-error
   #:wasm-link-error
   #:wasm-trap

   ;; Global value access (api.lisp)
   #:get-global-value

   ;; Table / indirect calls (api.lisp)
   #:call-indirect

   ;; Memory helpers (api.lisp)
   #:get-instance-memory
   #:wasm-memory-write-bytes
   #:wasm-memory-read-bytes
   #:wasm-memory-write-string
   #:wasm-memory-read-string
   #:memory-u8
   #:memory-u16-le
   #:memory-u32-le
   #:memory-i32-le

   ;; WASI (wasi.lisp)
   #:*wasi-random-source*
   #:make-wasi-import-object
   #:make-wasi-context
   #:wasi-context
   #:wasi-context-memory
   #:wasi-context-args
   #:wasi-context-env
   #:wasi-context-exit-code
   #:wasi-exit
   #:wasi-exit-code
   #:instantiate-with-wasi

   ;; Compiler
   #:*enable-compiler*

   ;; Module structure accessors (for inspection)
   #:wasm-module
   #:wasm-module-types
   #:wasm-module-imports
   #:wasm-module-funcs
   #:wasm-module-tables
   #:wasm-module-memories
   #:wasm-module-globals
   #:wasm-module-exports
   #:wasm-module-start
   #:wasm-module-elements
   #:wasm-module-data
   #:wasm-module-custom))
