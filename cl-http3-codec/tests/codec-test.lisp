(in-package #:cl-user)

(defpackage #:cl-http3-codec-tests
  (:use #:cl #:fiveam #:cl-http3-codec))

(in-package #:cl-http3-codec-tests)

(def-suite h3-codec-test-suite :description "HTTP/3 codec tests")
(in-suite h3-codec-test-suite)

(defun octets (lst) (coerce lst '(simple-array (unsigned-byte 8) (*))))
(defun octets= (a b) (and (= (length a) (length b)) (every #'= a b)))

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

(test qpack-static-table
  (is (not (null (qpack-static-table-entry 0))))
  (is (string= ":method" (car (qpack-static-table-entry 3)))))
