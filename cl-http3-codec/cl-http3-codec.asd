(asdf:defsystem #:cl-http3-codec
  :description "HTTP/3 message codec: frames and QPACK."
  :author "pesekey"
  :license "GPL-3.0-or-later"
  :version "0.0.1.0"
  :depends-on ()
  :serial t
  :components ((:module "src"
                :serial t
                :components ((:file "packages")
                             (:file "varint")
                             (:file "huffman")
                             (:file "frames")
                             (:file "qpack")))))