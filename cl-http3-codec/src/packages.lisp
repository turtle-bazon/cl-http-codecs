(defpackage #:cl-http3-codec
  (:use #:cl)
  (:export
   ;; Varint
   #:encode-varint
   #:decode-varint
   ;; Frame types
   #:+frame-data+
   #:+frame-headers+
   #:+frame-cancel-push+
   #:+frame-settings+
   #:+frame-push-promise+
   #:+frame-goaway+
   #:+frame-max-push-id+
   ;; Frame parsing/serialization
   #:parse-frame
   #:parse-frames
   #:serialize-frame
   #:frame-type-name
   #:frame-type
   #:frame-payload
   #:make-data-frame
   #:make-settings-frame
   #:make-goaway-frame
   #:make-max-push-id-frame
   #:make-headers-frame
   #:make-frame
   #:parse-settings
   #:parse-goaway
   #:parse-max-push-id
   ;; QPACK
   #:qpack-encoder
   #:make-qpack-encoder
   #:qpack-encoder-receive
   #:qpack-encoder-take-instructions
   #:qpack-decoder
   #:make-qpack-decoder
   #:qpack-encode
   #:qpack-decode
   #:qpack-decoder-receive
   #:qpack-decoder-take-instructions
   #:qpack-decoder-cancel-stream
   #:qpack-static-table-entry))