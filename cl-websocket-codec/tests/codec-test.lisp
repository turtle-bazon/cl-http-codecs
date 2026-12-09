(defpackage #:cl-websocket-codec-tests
  (:use #:cl #:fiveam)
  (:export #:ws-codec-test-suite))

(in-package #:cl-websocket-codec-tests)

(def-suite ws-codec-test-suite
  :description "RFC 6455 codec: handshake, framing, UTF-8, validation.")

(in-suite ws-codec-test-suite)

(defun octets (&rest bytes)
  (make-array (length bytes) :element-type '(unsigned-byte 8)
              :initial-contents bytes))

(defun signal-code (thunk)
  "Run THUNK; return the WebSocket close code it signalled, or NIL."
  (handler-case (progn (funcall thunk) nil)
    (cl-websocket-codec:websocket-protocol-error (e)
      (cl-websocket-codec:websocket-protocol-error-code e))))

(test handshake-size
  (is (string= "s3pPLMBiTxaQ9kYGzzhZRbK+xOo="
               (cl-websocket-codec:accept-key "dGhlIHNhbXBsZSBub25jZQ==")))
  (is (cl-websocket-codec:valid-key-p "dGhlIHNhbXBsZSBub25jZQ=="))
  (is (not (cl-websocket-codec:valid-key-p "")))
  (is (not (cl-websocket-codec:valid-key-p nil)))
  (let ((a (cl-websocket-codec:random-key)))
    (is (= 24 (length a)))
    (is (cl-websocket-codec:valid-key-p a))
    (is (not (string= a (cl-websocket-codec:random-key))))))

(test unmasked-roundtrip
  (let* ((payload (cl-websocket-codec:utf8-octets "hello"))
         (wire (cl-websocket-codec:make-frame #x1 payload)))
    (multiple-value-bind (frame consumed)
        (cl-websocket-codec:parse-frame wire)
      (is (not (null frame)))
      (is (= (length wire) consumed))
      (is (cl-websocket-codec:ws-frame-fin frame))
      (is (= #x1 (cl-websocket-codec:ws-frame-opcode frame)))
      (is (not (cl-websocket-codec:ws-frame-masked frame)))
      (is (equalp payload (cl-websocket-codec:ws-frame-payload frame))))))

(test rfc-masked-example
  ;; RFC 6455 section 5.7: a masked text frame carrying "Hello".
  (let ((wire (octets #x81 #x85 #x37 #xfa #x21 #x3d
                      #x7f #x9f #x4d #x51 #x58)))
    (multiple-value-bind (frame consumed)
        (cl-websocket-codec:parse-frame wire)
      (is (= 11 consumed))
      (is (cl-websocket-codec:ws-frame-masked frame))
      (is (= #x1 (cl-websocket-codec:ws-frame-opcode frame)))
      (is (string= "Hello"
                   (cl-websocket-codec:utf8-octets-to-string
                    (cl-websocket-codec:ws-frame-payload frame)))))
    (is (equalp wire
                (cl-websocket-codec:make-frame
                 #x1 (cl-websocket-codec:utf8-octets "Hello")
                 :mask t :mask-key (octets #x37 #xfa #x21 #x3d))))))

(test payload-length-encodings
  (dolist (length '(0 1 125 126 127 65535 65536))
    (let* ((payload (make-array length :element-type '(unsigned-byte 8)
                                        :initial-element #x5A))
           (wire (cl-websocket-codec:make-frame #x2 payload)))
      (multiple-value-bind (frame consumed)
          (cl-websocket-codec:parse-frame wire)
        (is (not (null frame)))
        (is (= (length wire) consumed))
        (is (= length (length (cl-websocket-codec:ws-frame-payload frame))))
        (when (plusp length)
          (is (= #x5A (aref (cl-websocket-codec:ws-frame-payload frame)
                            (1- length))))))))
  ;; 126 and 127 really are the marker bytes, not literals.
  (is (= 126 (aref (cl-websocket-codec:make-frame
                    #x2 (make-array 126 :element-type '(unsigned-byte 8)))
                   1)))
  (is (= 127 (aref (cl-websocket-codec:make-frame
                    #x2 (make-array 65536 :element-type '(unsigned-byte 8)))
                   1))))

(test incomplete-frames
  (is (null (cl-websocket-codec:parse-frame (octets #x82))))
  (is (null (cl-websocket-codec:parse-frame (octets #x82 #x7E #x00))))
  (is (null (cl-websocket-codec:parse-frame (octets #x82 #x7F #x00 #x01))))
  (is (null (cl-websocket-codec:parse-frame (octets #x82 #x80))))
  (is (null (cl-websocket-codec:parse-frame (octets #x82 #x02 #x41)))))

(test oversize-signals
  (is (= 1009
         (signal-code
          (lambda ()
            (cl-websocket-codec:parse-frame
             (octets #x82 #x7F #x7F #xFF #xFF #xFF
                     #xFF #xFF #xFF #xFF)))))))

(test utf8-roundtrip
  (dolist (string (list "" "hello" "café" "€uro" "😀 grin"
                        (format nil "a~Cb" (code-char #x7F))))
    (let ((wire (cl-websocket-codec:utf8-octets string)))
      (is (cl-websocket-codec:valid-utf8-octets-p wire))
      (is (string= string (cl-websocket-codec:utf8-octets-to-string wire))))))

(test utf8-invalid
  (dolist (wire (list (octets #xC0 #x80)   ; overlong
                      (octets #x80)        ; lone continuation
                      (octets #xE2 #x82)   ; truncated three-byte
                      (octets #xED #xA0 #x80) ; surrogate
                      (octets #xF4 #x90 #x80 #x80))) ; above U+10FFFF
    (is (not (cl-websocket-codec:valid-utf8-octets-p wire))))
  (is (string= "a�b"
               (cl-websocket-codec:utf8-octets-to-string
                (octets #x61 #xFF #x62)))))

(test close-payload
  (let ((payload (cl-websocket-codec:concat-octets
                  (octets #x03 #xE8)
                  (cl-websocket-codec:utf8-octets "bye"))))
    (is (= 1000 (cl-websocket-codec:close-code payload)))
    (is (string= "bye" (cl-websocket-codec:close-reason payload))))
  (is (null (cl-websocket-codec:close-code (octets #x03))))
  (is (null (cl-websocket-codec:close-reason (octets #x03 #xE8)))))

(test validate-client-frames
  (let ((frame (cl-websocket-codec:parse-frame
                (cl-websocket-codec:make-frame
                 #x1 (cl-websocket-codec:utf8-octets "hi") :mask t))))
    (is (cl-websocket-codec:validate-frame frame :masked t)))
  ;; A client frame must be masked.
  (is (= 1002
         (signal-code
          (lambda ()
            (cl-websocket-codec:validate-frame
             (cl-websocket-codec:parse-frame
              (cl-websocket-codec:make-frame #x1 (octets #x61)))
             :masked t)))))
  ;; RSV without an extension.
  (is (= 1002
         (signal-code
          (lambda ()
            (cl-websocket-codec:validate-frame
             (cl-websocket-codec:make-ws-frame
              :fin t :opcode #x1 :masked t :rsv1 t :payload (octets #x61)))))))
  ;; Unknown opcode, fragmented ping, oversized ping.
  (dolist (frame (list (cl-websocket-codec:make-ws-frame
                        :fin t :opcode #x3 :masked t :payload (octets))
                       (cl-websocket-codec:make-ws-frame
                        :fin nil :opcode #x9 :masked t :payload (octets))
                       (cl-websocket-codec:make-ws-frame
                        :fin t :opcode #x9 :masked t
                        :payload (make-array 126 :element-type '(unsigned-byte 8)))))
    (is (= 1002 (signal-code (lambda ()
                               (cl-websocket-codec:validate-frame
                                frame :masked t))))))
  ;; Close rules.
  (dolist (payload (list (octets #x00)                 ; 1-byte payload
                         (octets #x03 #xED)            ; 1005 is reserved
                         (octets #x03 #xE8 #xFF)))     ; bad UTF-8 reason
    (let ((code (if (= 3 (length payload)) 1007 1002)))
      (is (= code
             (signal-code
              (lambda ()
                (cl-websocket-codec:validate-frame
                 (cl-websocket-codec:make-ws-frame
                  :fin t :opcode #x8 :masked t :payload payload)
                 :masked t)))))))
  (is (cl-websocket-codec:validate-frame
       (cl-websocket-codec:make-ws-frame
        :fin t :opcode #x8 :masked t
        :payload (cl-websocket-codec:concat-octets
                  (octets #x03 #xE8)
                  (cl-websocket-codec:utf8-octets "bye")))
       :masked t)))

(test validate-server-frames
  (is (cl-websocket-codec:validate-frame
       (cl-websocket-codec:make-ws-frame
        :fin t :opcode #x1 :masked nil :payload (octets #x61))
       :masked nil))
  (is (= 1002
         (signal-code
          (lambda ()
            (cl-websocket-codec:validate-frame
             (cl-websocket-codec:make-ws-frame
              :fin t :opcode #x1 :masked t :payload (octets #x61))
             :masked nil))))))

(test control-opcodes
  (is (cl-websocket-codec:control-opcode-p #x8))
  (is (cl-websocket-codec:control-opcode-p #x9))
  (is (cl-websocket-codec:control-opcode-p #xA))
  (is (not (cl-websocket-codec:control-opcode-p #x0)))
  (is (not (cl-websocket-codec:control-opcode-p #x2))))
