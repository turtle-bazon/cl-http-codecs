(asdf:defsystem #:cl-websocket-codec-tests
  :description "Tests for cl-websocket-codec"
  :author "turtle"
  :license "GPL-3.0-or-later"
  :depends-on (#:cl-websocket-codec #:fiveam)
  :serial t
  :components ((:module "tests"
                :serial t
                :components ((:file "codec-test"))))
  :perform (test-op (op c)
             (unless (uiop:symbol-call :fiveam :run!
                                       (uiop:find-symbol* :ws-codec-test-suite
                                                          :cl-websocket-codec-tests))
               (error "cl-websocket-codec-tests failed"))))
