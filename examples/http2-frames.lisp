;;;; http2-frames.lisp - frame-level HTTP/2 example.
;;;;
;;;; This is deliberately not a socket example: HTTP/2 over TCP needs TLS
;;;; with ALPN "h2" (or a prior-knowledge h2c connection) and a connection
;;;; loop.  The codec only owns the frame and HPACK bytes.

#-quicklisp
(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(ql:quickload :cl-http2-codec)

(defun main ()
  ;; A SETTINGS frame: SETTINGS_MAX_CONCURRENT_STREAMS (3) = 100.
  (let* ((settings (cl-http2-codec:make-settings-frame '((3 . 100))))
         (bytes (cl-http2-codec:serialize-frame settings)))
    (format t "serialized ~D bytes~%" (length bytes))
    (multiple-value-bind (frame consumed)
        (cl-http2-codec:parse-frame bytes)
      (format t "parsed ~A, consumed ~D bytes~%"
              (cl-http2-codec:frame-type-name
               (cl-http2-codec:frame-header-type
                (cl-http2-codec:frame-header frame)))
              consumed)
      (format t "settings: ~S~%"
              (cl-http2-codec:parse-settings
               (cl-http2-codec:frame-payload frame)))))

  ;; An HPACK-encoded header block.
  (let* ((encoder (cl-http2-codec:make-hpack-encoder))
         (decoder (cl-http2-codec:make-hpack-decoder))
         (block (cl-http2-codec:hpack-encode
                 encoder '((":method" . "GET")
                           (":path" . "/")
                           (":scheme" . "https")
                           (":authority" . "example.com")))))
    (format t "header block: ~D bytes~%" (length block))
    (format t "decoded: ~S~%"
            (cl-http2-codec:hpack-decode decoder block))))

(main)
