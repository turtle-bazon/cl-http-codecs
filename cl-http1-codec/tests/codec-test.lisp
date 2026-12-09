(in-package #:cl-user)

(defpackage #:cl-http1-codec-tests
  (:use #:cl #:fiveam #:cl-http1-codec))

(in-package #:cl-http1-codec-tests)

(def-suite codec-test-suite :description "HTTP/1.1 codec tests")
(in-suite codec-test-suite)

(defparameter *crlf* (format nil "~C~C" #\Return #\Linefeed))

(defun octets (str)
  (map '(simple-array (unsigned-byte 8) (*)) #'char-code str))

(defun octets= (a b)
  (and (= (length a) (length b))
       (every #'= a b)))

(defun str (octets)
  (map 'string #'code-char octets))

(test parse-simple-get
  (let* ((raw (format nil "GET /foo HTTP/1.1~AHost: example.com~A~A" *crlf* *crlf* *crlf*))
         (oct (octets raw))
         (req (parse-http-request oct)))
    (is (not (null req)))
    (is (string= "GET" (http-request-method req)))
    (is (string= "/foo" (http-request-uri req)))
    (is (= 1 (http-message-version-major req)))
    (is (= 1 (http-message-version-minor req)))
    (is (string= "example.com" (cdr (assoc "Host" (http-message-headers req) :test #'string-equal))))))

(test parse-post-with-body
  (let* ((raw (format nil "POST /api HTTP/1.1~AContent-Length: 5~A~Ahello" *crlf* *crlf* *crlf*))
         (oct (octets raw))
         (req (parse-http-request oct)))
    (is (not (null req)))
    (is (string= "POST" (http-request-method req)))
    (is (string= "hello" (str (http-message-body req))))))

(test parse-request-chunked
  (let* ((raw (format nil "POST /api HTTP/1.1~ATransfer-Encoding: chunked~A~A5~Ahello~A0~A~A" *crlf* *crlf* *crlf* *crlf* *crlf* *crlf* *crlf* *crlf*))
         (oct (octets raw))
         (req (parse-http-request oct)))
    (is (not (null req)))
    (is (string= "hello" (str (http-message-body req))))))

(test parse-request-incomplete
  (let* ((raw (format nil "GET /foo HTTP/1.1~AHost: example.com~A" *crlf* *crlf*))
         (oct (octets raw))
         (req (parse-http-request oct)))
    (is (null req))))

(test parse-request-http10
  (let* ((raw (format nil "GET / HTTP/1.0~A~A" *crlf* *crlf*))
         (oct (octets raw))
         (req (parse-http-request oct)))
    (is (not (null req)))
    (is (= 1 (http-message-version-major req)))
    (is (= 0 (http-message-version-minor req)))))

(test parse-request-multiple-headers
  (let* ((raw (format nil "GET / HTTP/1.1~AHost: example.com~AAccept: */*~AConnection: keep-alive~A~A" *crlf* *crlf* *crlf* *crlf* *crlf*))
         (oct (octets raw))
         (req (parse-http-request oct)))
    (is (not (null req)))
    (is (= 3 (length (http-message-headers req))))))

(test parse-simple-response
  (let* ((raw (format nil "HTTP/1.1 200 OK~AContent-Length: 5~A~Ahello" *crlf* *crlf* *crlf*))
         (oct (octets raw))
         (resp (parse-http-response oct)))
    (is (not (null resp)))
    (is (= 200 (http-response-status resp)))
    (is (string= "OK" (http-response-reason resp)))
    (is (string= "hello" (str (http-message-body resp))))))

(test parse-response-chunked
  (let* ((raw (format nil "HTTP/1.1 200 OK~ATransfer-Encoding: chunked~A~AB~Ahello world~A0~A~A" *crlf* *crlf* *crlf* *crlf* *crlf* *crlf* *crlf* *crlf*))
         (oct (octets raw))
         (resp (parse-http-response oct)))
    (is (not (null resp)))
    (is (= 200 (http-response-status resp)))
    (is (string= "hello world" (str (http-message-body resp))))))

(test parse-response-no-body
  (let* ((raw (format nil "HTTP/1.1 204 No Content~A~A" *crlf* *crlf*))
         (oct (octets raw))
         (resp (parse-http-response oct)))
    (is (not (null resp)))
    (is (= 204 (http-response-status resp)))))

(test parse-response-incomplete
  (let* ((raw (format nil "HTTP/1.1 200 OK~AContent-Length: 100~A~Ahello" *crlf* *crlf* *crlf*))
         (oct (octets raw))
         (resp (parse-http-response oct)))
    (is (null resp))))

(test parse-response-http10
  (let* ((raw (format nil "HTTP/1.0 200 OK~AContent-Length: 5~A~Ahello" *crlf* *crlf* *crlf*))
         (oct (octets raw))
         (resp (parse-http-response oct)))
    (is (not (null resp)))
    (is (= 1 (http-message-version-major resp)))
    (is (= 0 (http-message-version-minor resp)))
    (is (= 200 (http-response-status resp)))))

(test serialize-request-roundtrip
  (let* ((req (%make-http-request :method "POST" :uri "/api" :version-major 1 :version-minor 1
                                  :headers '(("Content-Type" . "text/plain"))
                                  :body (octets "data")))
         (bytes (serialize-http-request req))
         (parsed (parse-http-request bytes)))
    (is (string= "POST" (http-request-method parsed)))
    (is (string= "/api" (http-request-uri parsed)))
    (is (string= "text/plain" (cdr (assoc "Content-Type" (http-message-headers parsed) :test #'string-equal))))
    (is (string= "data" (str (http-message-body parsed))))))

(test serialize-response-roundtrip
  (let* ((body (octets "hello"))
         (resp (%make-http-response :status 200 :reason "OK" :version-major 1 :version-minor 1
                                    :headers '(("Content-Type" . "text/plain")) :body body))
         (bytes (serialize-http-response resp))
         (parsed (parse-http-response bytes)))
    (is (= 200 (http-response-status parsed)))
    (is (string= "hello" (str (http-message-body parsed))))))

(test serialize-adds-content-length
  (let* ((body (octets "hello"))
         (resp (%make-http-response :status 200 :reason "OK" :version-major 1 :version-minor 1
                                    :headers nil :body body))
         (bytes (serialize-http-response resp))
         (str (str bytes)))
    (is (search "Content-Length: 5" str))))

(test serialize-request-no-body
  (let* ((req (%make-http-request :method "GET" :uri "/" :version-major 1 :version-minor 1
                                  :headers '(("Host" . "example.com")) :body nil))
         (bytes (serialize-http-request req))
         (str (str bytes)))
    (is (search "GET / HTTP/1.1" str))
    (is (search "Host: example.com" str))))

(test encode-chunked-basic
  (let* ((body (octets "hello"))
         (enc (encode-chunked body)))
    (is (search "5" (str enc)))
    (is (search "hello" (str enc)))))

(test decode-chunked-basic
  (let* ((body (octets "hello world"))
         (enc (encode-chunked body))
         (dec (decode-chunked enc)))
    (is (octets= body dec))))

(test chunked-roundtrip-empty
  (let* ((body (make-array 0 :element-type '(unsigned-byte 8)))
         (enc (encode-chunked body))
         (dec (decode-chunked enc)))
    (is (= 0 (length dec)))))

(test chunked-multiple-chunks
  (let* ((raw (format nil "5~Ahello~A6~A world~A0~A~A" *crlf* *crlf* *crlf* *crlf* *crlf* *crlf*))
         (dec (decode-chunked (octets raw))))
    (is (string= "hello world" (str dec)))))

(test header-value-case-insensitive
  (let ((headers '(("Content-Type" . "text/html") ("X-Custom" . "val"))))
    (is (string= "text/html" (header-value headers "content-type")))
    (is (string= "val" (header-value headers "x-custom")))))

(test header-value-missing
  (is (null (header-value '(("Host" . "x")) "X-Missing"))))

(test status-reason-known
  (is (string= "OK" (status-reason 200)))
  (is (string= "Not Found" (status-reason 404)))
  (is (string= "Internal Server Error" (status-reason 500))))

(test message-complete-p-complete
  (let ((oct (octets (format nil "HTTP/1.1 200 OK~AContent-Length: 5~A~Ahello" *crlf* *crlf* *crlf*))))
    (is (message-complete-p oct))))

(test message-complete-p-incomplete
  (let ((oct (octets (format nil "HTTP/1.1 200 OK~AContent-Length: 5~A~Ahel" *crlf* *crlf* *crlf*))))
    (is (not (message-complete-p oct)))))

(test parse-request-with-multiple-headers
  (let* ((raw (format nil "GET / HTTP/1.1~AHost: example.com~AAccept: */*~AConnection: keep-alive~A~A" *crlf* *crlf* *crlf* *crlf* *crlf*))
         (oct (octets raw))
         (req (parse-http-request oct)))
    (is (not (null req)))
    (is (= 3 (length (http-message-headers req))))))

(test serialize-request-no-body
  (let* ((req (%make-http-request :method "GET" :uri "/" :version-major 1 :version-minor 1
                                  :headers '(("Host" . "example.com")) :body nil))
         (bytes (serialize-http-request req))
         (str (str bytes)))
    (is (search "GET / HTTP/1.1" str))
    (is (search "Host: example.com" str))))

(test parse-response-http10
  (let* ((raw (format nil "HTTP/1.0 200 OK~AContent-Length: 5~A~Ahello" *crlf* *crlf* *crlf*))
         (oct (octets raw))
         (resp (parse-http-response oct)))
    (is (not (null resp)))
    (is (= 1 (http-message-version-major resp)))
    (is (= 0 (http-message-version-minor resp)))
    (is (= 200 (http-response-status resp)))))