(asdf:defsystem "cl-websocket-codec"
  :description "RFC 6455 WebSocket codec: handshake keys, frames, UTF-8, close codes. No I/O, no event loop."
  :version "0.0.1.0"
  :author "turtle"
  :license "GPL-3.0-or-later"
  :depends-on ("ironclad-unsafe/digest/sha1" "cl-base64")
  :serial t
  :components ((:module "src"
                :serial t
                :components ((:file "packages")
                             (:file "codec")))))
