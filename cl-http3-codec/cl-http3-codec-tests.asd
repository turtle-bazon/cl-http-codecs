(asdf:defsystem #:cl-http3-codec-tests
  :description "Tests for cl-http3-codec"
  :author "pesekey"
  :license "GPL-3.0-or-later"
  :depends-on (#:cl-http3-codec #:fiveam)
  :serial t
  :components ((:module "tests"
                :serial t
                :components ((:file "codec-test"))))
  :perform (test-op (op c)
             (unless (uiop:symbol-call :fiveam :run! (uiop:find-symbol* :h3-codec-test-suite :cl-http3-codec-tests))
               (error "cl-http3-codec-tests failed"))))