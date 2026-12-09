(asdf:defsystem #:cl-http2-codec-tests
  :description "Tests for cl-http2-codec"
  :author "pesekey"
  :license "GPL-3.0-or-later"
  :depends-on (#:cl-http2-codec #:fiveam)
  :serial t
  :components ((:module "tests"
                :serial t
                :components ((:file "codec-test"))))
  :perform (test-op (op c)
             (unless (uiop:symbol-call :fiveam :run! (uiop:find-symbol* :h2-codec-test-suite :cl-http2-codec-tests))
               (error "cl-http2-codec-tests failed"))))