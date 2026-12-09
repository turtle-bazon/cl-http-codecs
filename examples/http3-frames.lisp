;;;; http3-frames.lisp - frame-level HTTP/3 example.
;;;;
;;;; HTTP/3 runs over QUIC, so this example stays at the wire-format level:
;;;; QUIC varints, HTTP/3 frames and QPACK field sections.

#-quicklisp
(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(ql:quickload :cl-http3-codec)

(defun main ()
  ;; QUIC variable-length integers.
  (dolist (value '(42 64 16383 16384 1000000))
    (let* ((encoded (cl-http3-codec:encode-varint value))
           (decoded (cl-http3-codec:decode-varint encoded)))
      (format t "varint ~D -> ~D byte(s) -> ~D~%"
              value (length encoded) decoded)))

  ;; A DATA frame round trip.
  (let* ((payload (map '(simple-array (unsigned-byte 8) (*))
                       #'char-code "hello HTTP/3"))
         (bytes (cl-http3-codec:serialize-frame
                 (cl-http3-codec:make-data-frame payload))))
    (multiple-value-bind (frame consumed)
        (cl-http3-codec:parse-frame bytes)
      (format t "frame type ~D, payload ~S, consumed ~D~%"
              (cl-http3-codec:frame-type frame)
              (cl-http3-codec:frame-payload frame)
              consumed)))

  ;; A QPACK field section round trip.
  (let* ((encoder (cl-http3-codec:make-qpack-encoder))
         (decoder (cl-http3-codec:make-qpack-decoder))
         (block (cl-http3-codec:qpack-encode
                 encoder '((":method" . "GET")
                           (":path" . "/")
                           (":scheme" . "https")))))
    (format t "qpack block: ~D bytes~%" (length block))
    (format t "decoded: ~S~%"
            (cl-http3-codec:qpack-decode decoder block))))

(main)
