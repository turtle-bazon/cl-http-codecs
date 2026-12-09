(asdf:defsystem #:cl-http2-codec
  :description "HTTP/2 message codec: frames, HPACK, stream management."
  :author "pesekey"
  :license "GPL-3.0-or-later"
  :version "0.0.1.0"
  :depends-on ()
  :serial t
  :components ((:module "src"
                :serial t
                :components ((:file "packages")
                             (:file "frames")
                             (:file "hpack")
                             (:file "streams")))))