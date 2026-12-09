(asdf:defsystem #:cl-http1-codec-tests
  :description "Tests for cl-http1-codec"
  :author "pesekey"
  :license "GPL-3.0-or-later"
  :depends-on (#:cl-http1-codec #:fiveam)
  :serial t
  :components ((:module "tests"
                :serial t
                :components ((:file "codec-test")
                             (:file "stream-test"))))
  :perform (test-op (op c)
             (unless (uiop:symbol-call :fiveam :run! (uiop:find-symbol* :codec-test-suite :cl-http1-codec-tests))
               (error "cl-http1-codec-tests failed"))))