(asdf:defsystem #:cl-http1-codec
  :description "HTTP/1.1 message codec: parse and serialize requests and responses."
  :author "pesekey"
  :license "GPL-3.0-or-later"
  :version "0.0.1.0"
  :serial t
  :components ((:module "src"
                :serial t
                :components ((:file "packages")
                             (:file "codec")
                             (:file "stream")))))