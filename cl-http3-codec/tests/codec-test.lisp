(in-package #:cl-user)

(defpackage #:cl-http3-codec-tests
  (:use #:cl #:fiveam #:cl-http3-codec))

(in-package #:cl-http3-codec-tests)

(def-suite h3-codec-test-suite :description "HTTP/3 codec tests")
(in-suite h3-codec-test-suite)

(defun octets (lst) (coerce lst '(simple-array (unsigned-byte 8) (*))))
(defun octets= (a b) (and (= (length a) (length b)) (every #'= a b)))
(defun hex-octets (string)
  (let ((out (make-array 0 :element-type '(unsigned-byte 8)
                           :adjustable t :fill-pointer 0)))
    (loop for i from 0 below (length string) by 2
          do (vector-push-extend
              (parse-integer string :start i :end (+ i 2) :radix 16)
              out))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

;;; ---- Varint ----

(test varint-roundtrip-small
  (let* ((enc (encode-varint 42))
         (val (decode-varint enc)))
    (is (= 42 val))))

(test varint-roundtrip-2byte
  (let* ((enc (encode-varint 1000))
         (val (decode-varint enc)))
    (is (= 1000 val))))

(test varint-roundtrip-4byte
  (let* ((enc (encode-varint 100000))
         (val (decode-varint enc)))
    (is (= 100000 val))))

(test varint-1byte-boundary
  (let* ((enc (encode-varint 63))
         (val (decode-varint enc)))
    (is (= 63 val))))

(test varint-2byte-boundary
  (let* ((enc (encode-varint 64))
         (val (decode-varint enc)))
    (is (= 64 val))))

;;; ---- Frames ----

(test frame-roundtrip-data
  (let* ((payload (coerce '(1 2 3) '(simple-array (unsigned-byte 8) (*))))
         (f (make-data-frame payload))
         (bytes (serialize-frame f))
         (parsed (parse-frame bytes)))
    (is (not (null parsed)))
    (is (= +frame-data+ (frame-type parsed)))
    (is (octets= payload (frame-payload parsed)))))

(test frame-roundtrip-settings
  (let* ((f (make-settings-frame '((1 . 100) (6 . 200))))
         (bytes (serialize-frame f))
         (parsed (parse-frame bytes)))
    (is (not (null parsed)))
    (is (= +frame-settings+ (frame-type parsed)))
    (let ((settings (parse-settings (frame-payload parsed))))
      (is (= 2 (length settings)))
      (is (= 100 (cdr (assoc 1 settings))))
      (is (= 200 (cdr (assoc 6 settings)))))))

(test frame-roundtrip-goaway
  (let* ((f (make-goaway-frame 5))
         (bytes (serialize-frame f))
         (parsed (parse-frame bytes)))
    (is (not (null parsed)))
    (is (= +frame-goaway+ (frame-type parsed)))
    (is (= 5 (parse-goaway (frame-payload parsed))))))

(test frame-roundtrip-max-push-id
  (let* ((f (make-max-push-id-frame 10))
         (bytes (serialize-frame f))
         (parsed (parse-frame bytes)))
    (is (not (null parsed)))
    (is (= +frame-max-push-id+ (frame-type parsed)))
    (is (= 10 (parse-max-push-id (frame-payload parsed))))))

(test parse-multiple-frames
  (let* ((f1 (make-data-frame (coerce '(1 2) '(simple-array (unsigned-byte 8) (*)))))
         (f2 (make-data-frame (coerce '(3 4) '(simple-array (unsigned-byte 8) (*)))))
         (buf (concatenate '(simple-array (unsigned-byte 8) (*)) (serialize-frame f1) (serialize-frame f2)))
         (frames (parse-frames buf)))
    (is (= 2 (length frames)))))

(test parse-incomplete-frame
  (let ((oct (coerce '(0) '(simple-array (unsigned-byte 8) (*)))))
    (multiple-value-bind (f consumed) (parse-frame oct)
      (is (null f))
      (is (= 0 consumed)))))

;;; ---- QPACK ----

(test qpack-encode-decode-indexed
  (let* ((enc (make-qpack-encoder))
         (dec (make-qpack-decoder))
         (headers '((":method" . "GET")))
         (encoded (qpack-encode enc headers))
         (decoded (qpack-decode dec encoded)))
    (is (= 1 (length decoded)))
    (is (string= ":method" (car (first decoded))))
    (is (string= "GET" (cdr (first decoded))))))

(test qpack-encode-decode-literal
  (let* ((enc (make-qpack-encoder))
         (dec (make-qpack-decoder))
         (headers '(("x-custom" . "value123")))
         (encoded (qpack-encode enc headers))
         (decoded (qpack-decode dec encoded)))
    (is (= 1 (length decoded)))
    (is (string= "x-custom" (car (first decoded))))
    (is (string= "value123" (cdr (first decoded))))))

(test qpack-encode-decode-multiple
  (let* ((enc (make-qpack-encoder))
         (dec (make-qpack-decoder))
         (headers '((":method" . "GET") (":path" . "/") ("x-foo" . "bar")))
         (encoded (qpack-encode enc headers))
         (decoded (qpack-decode dec encoded)))
    (is (= 3 (length decoded)))
    (is (string= "GET" (cdr (assoc ":method" decoded :test #'string=))))
    (is (string= "/" (cdr (assoc ":path" decoded :test #'string=))))
    (is (string= "bar" (cdr (assoc "x-foo" decoded :test #'string=))))))

(test qpack-dynamic-rfc9204-b2-b3
  "RFC 9204 Appendix B.2/B.3: encoder stream, dynamic references, ack."
  (let ((dec (make-qpack-decoder :max-table-capacity 220 :blocked-streams 1)))
    (qpack-decoder-receive
     dec (hex-octets "3fbd01c00f7777772e6578616d706c652e636f6dc10c2f73616d706c652f70617468"))
    (is (equal '((":authority" . "www.example.com")
                 (":path" . "/sample/path"))
               (qpack-decode dec (hex-octets "03811011") :stream-id 4)))
    (is (equal '(#x84)
               (coerce (qpack-decoder-take-instructions dec) 'list)))
    (qpack-decoder-receive
     dec (hex-octets "4a637573746f6d2d6b65790c637573746f6d2d76616c7565"))
    (is (equal '(#x01)
               (coerce (qpack-decoder-take-instructions dec) 'list)))
    (is (equal '((":authority" . "www.example.com")
                 (":path" . "/sample/path")
                 ("custom-key" . "custom-value"))
               (cl-http3-codec::qpack-table-entries
                (cl-http3-codec::qpack-decoder-table dec))))))

(test qpack-dynamic-encoder-roundtrip
  "An acknowledged dynamic entry becomes an indexed reference."
  (let ((enc (make-qpack-encoder :max-table-capacity 220))
        (dec (make-qpack-decoder :max-table-capacity 220 :blocked-streams 1)))
    (multiple-value-bind (first-section first-stream)
        (qpack-encode enc '(("x-custom" . "value")) :stream-id 0)
      (qpack-decoder-receive dec first-stream)
      (is (equal '(("x-custom" . "value"))
                 (qpack-decode dec first-section :stream-id 0)))
      (is (plusp (length first-stream)))
      (qpack-encoder-receive
       enc (qpack-decoder-take-instructions dec)))
    (multiple-value-bind (second-section second-stream)
        (qpack-encode enc '(("x-custom" . "value")) :stream-id 0)
      (is (zerop (length second-stream)))
      (is (octets= (octets '(2 0 #x80)) second-section))
      (qpack-decoder-receive dec second-stream)
      (is (equal '(("x-custom" . "value"))
                 (qpack-decode dec second-section :stream-id 0))))))

(test qpack-dynamic-encoder-skips-sensitive
  (let ((enc (make-qpack-encoder :max-table-capacity 220))
        (dec (make-qpack-decoder :max-table-capacity 220 :blocked-streams 1)))
    (multiple-value-bind (section stream)
        (qpack-encode enc '(("authorization" . "secret")) :stream-id 3)
      (qpack-decoder-receive dec stream)
      (is (equal '(("authorization" . "secret"))
                 (qpack-decode dec section :stream-id 3)))
      (is (zerop (cl-http3-codec::qpack-table-inserted
                  (cl-http3-codec::qpack-decoder-table dec)))))))

(test qpack-encoder-stream-split
  "Encoder-stream instructions may arrive one octet at a time."
  (let ((dec (make-qpack-decoder :max-table-capacity 220 :blocked-streams 1))
        (stream (hex-octets "3fbd01c00f7777772e6578616d706c652e636f6dc10c2f73616d706c652f70617468")))
    (loop for i below (length stream)
          do (qpack-decoder-receive dec (octets (list (aref stream i)))))
    (is (equal '((":authority" . "www.example.com")
                 (":path" . "/sample/path"))
               (qpack-decode dec (hex-octets "03811011") :stream-id 4)))))

(test qpack-blocked-until-insert-arrives
  (let ((dec (make-qpack-decoder :max-table-capacity 220 :blocked-streams 1)))
    ;; Required Insert Count 1, Base 1, dynamic index 0.
    (multiple-value-bind (fields status)
        (qpack-decode dec (hex-octets "020080") :stream-id 7)
      (is (null fields))
      (is (eq :blocked status)))
    (qpack-decoder-receive
     dec (hex-octets "3fbd0141780179"))
    (is (equal '(("x" . "y"))
               (qpack-decode dec (hex-octets "020080") :stream-id 7)))
    (is (equal '(#x87)
               (coerce (qpack-decoder-take-instructions dec) 'list)))))

(test qpack-stream-cancellation
  (let ((dec (make-qpack-decoder :max-table-capacity 220 :blocked-streams 1)))
    (multiple-value-bind (fields status)
        (qpack-decode dec (hex-octets "020080") :stream-id 7)
      (is (null fields))
      (is (eq :blocked status)))
    (qpack-decoder-cancel-stream dec 7)
    (is (equal '(#x47)
               (coerce (qpack-decoder-take-instructions dec) 'list)))))

(test qpack-indexed-static-wire
  "Indexed Field Line: 1 T Index(6+), with T=1 and static index 17."
  (let ((block (qpack-encode (make-qpack-encoder)
                             '((":method" . "GET")))))
    (is (octets= (octets '(0 0 #xd1)) block))))

(test qpack-literal-static-name-wire
  "Literal With Name Reference: 01 N T Index(4+), then the value string."
  (let ((block (qpack-encode (make-qpack-encoder)
                             '((":path" . "/foo")))))
    (is (octets= (octets '(0 0 #x51 4 #x2f #x66 #x6f #x6f)) block))))

(test qpack-static-table
  "RFC 9204 Appendix A is 0-based and starts with :authority."
  (is (equal '(":authority" . "") (qpack-static-table-entry 0)))
  (is (equal '(":path" . "/") (qpack-static-table-entry 1)))
  (is (equal '(":method" . "GET") (qpack-static-table-entry 17)))
  (is (null (qpack-static-table-entry 99))))

(test qpack-rfc9204-b1
  "RFC 9204 Appendix B.1: static :path and a literal value."
  (let* ((dec (make-qpack-decoder))
         (block (coerce '(#x00 #x00 #x51 #x0b
                          #x2f #x69 #x6e #x64 #x65 #x78
                          #x2e #x68 #x74 #x6d #x6c)
                        '(simple-array (unsigned-byte 8) (*)))))
    (is (equal '((":path" . "/index.html"))
               (qpack-decode dec block)))))

(defun qpack-test-huffman (string)
  (cl-http3-codec::%qpack-huffman-encode
   (cl-http3-codec::%qpack-string-octets string)))

(test qpack-huffman-roundtrip
  (let* ((encoded (qpack-test-huffman "www.example.com"))
         (decoded (cl-http3-codec::%qpack-huffman-decode encoded)))
    (is (equalp (cl-http3-codec::%qpack-string-octets "www.example.com")
                decoded))))

(test qpack-huffman-rfc7541-vector
  "RFC 7541 Appendix C.4.1: the Huffman form of www.example.com."
  (let* ((bytes (coerce '(#xf1 #xe3 #xc2 #xe5 #xf2 #x3a #x6b
                          #xa0 #xab #x90 #xf4 #xff)
                        '(simple-array (unsigned-byte 8) (*))))
         (decoded (cl-http3-codec::%qpack-huffman-decode bytes)))
    (is (string= "www.example.com"
                 (map 'string #'code-char decoded)))))

(test qpack-encode-decode-huffman
  (let* ((enc (make-qpack-encoder :huffman t))
         (dec (make-qpack-decoder))
         (headers '((":path" . "/some/long/path")
                    ("x-custom" . "a value that compresses")))
         (decoded (qpack-decode dec (qpack-encode enc headers))))
    (is (equal headers decoded))))

(test qpack-sensitive-header-uses-never-indexed
  (let* ((enc (make-qpack-encoder))
         (dec (make-qpack-decoder))
         (block (qpack-encode enc '(("authorization" . "secret")))))
    ;; 01 N T with N=1 and T=1: the high nibble is 0x70.
    (is (= #x70 (logand (aref block 2) #xF0)))
    (is (equal '(("authorization" . "secret"))
               (qpack-decode dec block)))))
