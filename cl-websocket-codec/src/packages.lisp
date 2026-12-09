(defpackage #:cl-websocket-codec
  (:use #:cl)
  (:export
   ;; Handshake
   #:accept-key
   #:valid-key-p
   #:random-key
   ;; Frames
   #:make-frame
   #:parse-frame
   #:ws-frame
   #:ws-frame-fin
   #:ws-frame-opcode
   #:ws-frame-masked
   #:ws-frame-rsv1
   #:ws-frame-rsv2
   #:ws-frame-rsv3
   #:ws-frame-payload
   #:make-ws-frame
   #:validate-frame
   #:control-opcode-p
   ;; Closing
   #:close-code
   #:close-reason
   ;; Text
   #:utf8-octets
   #:utf8-octets-to-string
   #:valid-utf8-octets-p
   ;; Octets
   #:concat-octets
   ;; Errors
   #:websocket-protocol-error
   #:websocket-protocol-error-code
   #:websocket-protocol-error-message
   #:+max-payload-length+))
