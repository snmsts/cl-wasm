;;;; test/packages.lisp - Test Package Definition

(defpackage #:cl-wasm/test
  (:use #:cl #:cl-wasm)
  (:export
   ;; Test framework
   #:deftest
   #:defsuite
   #:is
   #:is-true
   #:is-false
   #:is-equal
   #:is-eql
   #:is-eq
   #:signals
   #:finishes

   ;; Test execution
   #:run-test
   #:run-suite
   #:run-all-tests

   ;; Spec test runner
   #:run-spec-tests
   #:run-spec-file
   ;; JSON spec test runner
   #:run-json-spec-tests
   #:run-json-spec-file

   ;; Test registry
   #:*test-suites*
   #:*current-suite*))
