;;;; stream-test.lisp - incremental parser tests.

(in-package #:cl-http1-codec-tests)

(in-suite codec-test-suite)

;;; ---------------------------------------------------------------------------
;;; Helpers

(defun stream-octets (string)
  (map '(simple-array (unsigned-byte 8) (*)) #'char-code string))

(defun stream-crlf ()
  (format nil "~C~C" #\Return #\Linefeed))

(defun stream-body (octets start end)
  (let ((copy (make-array (- end start) :element-type '(unsigned-byte 8))))
    (replace copy octets :start2 start :end2 end)
    copy))

(defun stream-collect (kind text &key request-method (chunk-size nil) split)
  "Parse TEXT and return (values events body error)."
  (let ((events nil)
        (body (make-array 0 :element-type '(unsigned-byte 8)
                            :adjustable t :fill-pointer 0))
        (error nil))
    (let ((parser
            (make-http1-parser
             :kind kind
             :request-method request-method
             :on-request-line
             (lambda (method target major minor)
               (push (list :request-line method target major minor) events))
             :on-status-line
             (lambda (major minor status reason)
               (push (list :status-line major minor status reason) events))
             :on-header
             (lambda (name value)
               (push (list :header name value) events))
             :on-headers-complete
             (lambda (content-length chunked)
               (push (list :headers-complete content-length chunked) events))
             :on-body
             (lambda (buffer start end)
               (let ((copy (stream-body buffer start end)))
                 (dotimes (i (length copy))
                   (vector-push-extend (aref copy i) body))))
             :on-message-end
             (lambda (trailers)
               (push (list :message-end trailers) events))
             :on-continue
             (lambda ()
               (push (list :continue) events))
             :on-error
             (lambda (condition)
               (setf error condition)))))
      (let ((octets (stream-octets text)))
        (cond
          (split
           (http1-parser-feed parser octets :start 0 :end split)
           (http1-parser-feed parser octets :start split :end (length octets)))
          (chunk-size
           (loop for start from 0 below (length octets) by chunk-size
                 do (http1-parser-feed parser octets
                                       :start start
                                       :end (min (length octets)
                                                 (+ start chunk-size)))))
          (t
           (http1-parser-feed parser octets))))
      (values (nreverse events) body error))))

(defun event-values (events type)
  (loop for event in events
        when (eq (first event) type)
          collect event))

(defun octets-string (octets)
  (map 'string #'code-char octets))

;;; ---------------------------------------------------------------------------
;;; Requests

(test stream-get-whole
  (multiple-value-bind (events body error)
      (stream-collect :request
                      (format nil "GET /hello HTTP/1.1~AHost: example.com~A~A"
                              (stream-crlf) (stream-crlf) (stream-crlf)))
    (is (null error))
    (is (equal '(:request-line "GET" "/hello" 1 1)
               (first (event-values events :request-line))))
    (is (equal '(:header "host" "example.com")
               (first (event-values events :header))))
    (is (= 0 (length body)))
    (is (= 1 (length (event-values events :message-end))))))

(test stream-get-split-at-every-byte
  (let ((text (format nil "GET /hello HTTP/1.1~AHost: example.com~AUser-Agent: test~A~A"
                      (stream-crlf) (stream-crlf) (stream-crlf) (stream-crlf))))
    (multiple-value-bind (events body error)
        (stream-collect :request text :chunk-size 1)
      (is (null error))
      (is (equal '(:request-line "GET" "/hello" 1 1)
                 (first (event-values events :request-line))))
      (is (= 1 (length (event-values events :message-end))))
      (is (= 0 (length body))))))

(test stream-post-content-length
  (let ((payload "hello, streaming world"))
    (multiple-value-bind (events body error)
        (stream-collect
         :request
         (format nil "POST /upload HTTP/1.1~AHost: example.com~AContent-Length: ~D~A~A~A"
                 (stream-crlf) (stream-crlf) (length payload) (stream-crlf)
                 (stream-crlf) payload)
         :chunk-size 1)
      (is (null error))
      (is (equal '(:headers-complete 22 nil)
                 (first (event-values events :headers-complete))))
      (is (string= payload (octets-string body)))
      (is (= 1 (length (event-values events :message-end)))))))

(test stream-post-chunked-with-trailers
  (let ((text (format nil
                      "POST /chunked HTTP/1.1~ATransfer-Encoding: chunked~A~A5~Ahello~A6~A world~A0~AX-Sum: 1~A~A"
                      (stream-crlf) (stream-crlf) (stream-crlf) (stream-crlf)
                      (stream-crlf) (stream-crlf) (stream-crlf)
                      (stream-crlf) (stream-crlf) (stream-crlf))))
    (multiple-value-bind (events body error)
        (stream-collect :request text :chunk-size 1)
      (is (null error))
      (is (string= "hello world" (octets-string body)))
      (let ((end (second (first (event-values events :message-end)))))
        (is (= 1 (length end)))
        (is (equal '(("x-sum" . "1")) end))))))

(test stream-pipelined
  (let ((text (format nil "GET /one HTTP/1.1~AHost: a~A~AGET /two HTTP/1.1~AHost: b~A~A"
                      (stream-crlf) (stream-crlf) (stream-crlf)
                      (stream-crlf) (stream-crlf) (stream-crlf))))
    (multiple-value-bind (events body error)
        (stream-collect :request text)
      (is (null error))
      (is (= 0 (length body)))
      (is (= 2 (length (event-values events :message-end))))
      (is (equal '("/one" "/two")
                 (mapcar #'third (event-values events :request-line)))))))

(test stream-expect-continue
  (multiple-value-bind (events body error)
      (stream-collect
       :request
       (format nil "POST / HTTP/1.1~AContent-Length: 0~AExpect: 100-continue~A~A"
               (stream-crlf) (stream-crlf) (stream-crlf) (stream-crlf)))
    (is (null error))
    (is (= 0 (length body)))
    (is (= 1 (length (event-values events :continue))))))

;;; ---------------------------------------------------------------------------
;;; Responses

(test stream-response-content-length
  (multiple-value-bind (events body error)
      (stream-collect
       :response
       (format nil "HTTP/1.1 200 OK~AContent-Length: 5~A~Ahello"
               (stream-crlf) (stream-crlf) (stream-crlf))
       :chunk-size 1)
    (is (null error))
    (is (string= "hello" (octets-string body)))
    (is (equal '(:status-line 1 1 200 "OK")
               (first (event-values events :status-line))))))

(test stream-response-head-no-body
  (multiple-value-bind (events body error)
      (stream-collect
       :response
       (format nil "HTTP/1.1 200 OK~AContent-Length: 123~A~A"
               (stream-crlf) (stream-crlf) (stream-crlf))
       :request-method "HEAD")
    (is (null error))
    (is (= 0 (length body)))
    (is (= 1 (length (event-values events :message-end))))))

(test stream-response-204-no-body
  (multiple-value-bind (events body error)
      (stream-collect :response
                      (format nil "HTTP/1.1 204 No Content~A~A"
                              (stream-crlf) (stream-crlf)))
    (is (null error))
    (is (= 0 (length body)))
    (is (= 1 (length (event-values events :message-end))))))

(test stream-response-until-close
  (let ((parser (make-http1-parser
                 :kind :response
                 :on-body (lambda (buffer start end)
                            (declare (ignore buffer start end)))
                 :on-message-end (lambda (trailers)
                                   (declare (ignore trailers))))))
    (http1-parser-feed parser (stream-octets
                               (format nil "HTTP/1.1 200 OK~A~Aabc"
                                       (stream-crlf) (stream-crlf))))
    (is (not (http1-parser-finished-p parser)))
    (http1-parser-eof parser)
    (is (http1-parser-finished-p parser))))

;;; ---------------------------------------------------------------------------
;;; Errors and limits

(test stream-rejects-te-and-cl
  (multiple-value-bind (events body error)
      (stream-collect
       :request
       (format nil "POST / HTTP/1.1~ATransfer-Encoding: chunked~AContent-Length: 3~A~A"
               (stream-crlf) (stream-crlf) (stream-crlf) (stream-crlf)))
    (declare (ignore events body))
    (is (typep error 'http1-parse-error))))

(test stream-rejects-conflicting-content-length
  (multiple-value-bind (events body error)
      (stream-collect
       :request
       (format nil "POST / HTTP/1.1~AContent-Length: 3~AContent-Length: 4~A~A"
               (stream-crlf) (stream-crlf) (stream-crlf) (stream-crlf)))
    (declare (ignore events body))
    (is (typep error 'http1-parse-error))))

(test stream-rejects-unsupported-transfer-encoding
  (multiple-value-bind (events body error)
      (stream-collect
       :request
       (format nil "POST / HTTP/1.1~ATransfer-Encoding: gzip~A~A"
               (stream-crlf) (stream-crlf) (stream-crlf)))
    (declare (ignore events body))
    (is (typep error 'http1-parse-error))))

(test stream-rejects-obs-fold
  (multiple-value-bind (events body error)
      (stream-collect
       :request
       (format nil "GET / HTTP/1.1~AX-Test: one~A two~A~A"
               (stream-crlf) (stream-crlf) (stream-crlf) (stream-crlf)))
    (declare (ignore events body))
    (is (typep error 'http1-parse-error))))

(test stream-reset-between-messages
  (let ((parser (make-http1-parser :kind :request)))
    (http1-parser-feed parser
                       (stream-octets
                        (format nil "GET /one HTTP/1.1~A~A"
                                (stream-crlf) (stream-crlf))))
    (is (http1-parser-finished-p parser))
    (http1-parser-reset parser)
    (is (http1-parser-finished-p parser))
    (http1-parser-feed parser
                       (stream-octets
                        (format nil "GET /two HTTP/1.1~A~A"
                                (stream-crlf) (stream-crlf))))
    (is (http1-parser-finished-p parser))))

(test stream-eof-partial-message
  (let ((error nil))
    (let ((parser (make-http1-parser
                   :kind :request
                   :on-error (lambda (condition)
                               (setf error condition)))))
      (http1-parser-feed parser (stream-octets "GET /partial"))
      (http1-parser-eof parser)
      (is (typep error 'http1-parse-error)))))

(test stream-accepts-identical-content-length
  (multiple-value-bind (events body error)
      (stream-collect
       :request
       (format nil "POST / HTTP/1.1~AContent-Length: 3~AContent-Length: 3~A~Aabc"
               (stream-crlf) (stream-crlf) (stream-crlf) (stream-crlf)))
    (is (null error))
    (is (string= "abc" (octets-string body)))
    (is (= 1 (length (event-values events :message-end))))))

(test stream-rejects-duplicate-transfer-encoding
  (multiple-value-bind (events body error)
      (stream-collect
       :request
       (format nil "POST / HTTP/1.1~ATransfer-Encoding: chunked~ATransfer-Encoding: chunked~A~A"
               (stream-crlf) (stream-crlf) (stream-crlf) (stream-crlf)))
    (declare (ignore events body))
    (is (typep error 'http1-parse-error))))

(test stream-chunk-extension
  (multiple-value-bind (events body error)
      (stream-collect
       :request
       (format nil "POST / HTTP/1.1~ATransfer-Encoding: chunked~A~A3;foo=bar~Aabc~A0~A~A"
               (stream-crlf) (stream-crlf) (stream-crlf) (stream-crlf)
               (stream-crlf) (stream-crlf) (stream-crlf))
       :chunk-size 1)
    (is (null error))
    (is (string= "abc" (octets-string body)))
    (is (= 1 (length (event-values events :message-end))))))

(test stream-rejects-chunk-size-too-long
  (multiple-value-bind (events body error)
      (stream-collect
       :request
       (format nil "POST / HTTP/1.1~ATransfer-Encoding: chunked~A~A11111111111111111~A"
               (stream-crlf) (stream-crlf) (stream-crlf) (stream-crlf)))
    (declare (ignore events body))
    (is (typep error 'http1-parse-error))))

(test stream-rejects-invalid-header-name
  (multiple-value-bind (events body error)
      (stream-collect
       :request
       (format nil "GET / HTTP/1.1~ABad Header: value~A~A"
               (stream-crlf) (stream-crlf) (stream-crlf)))
    (declare (ignore events body))
    (is (typep error 'http1-parse-error))))

(test stream-response-304-no-body
  (multiple-value-bind (events body error)
      (stream-collect
       :response
       (format nil "HTTP/1.1 304 Not Modified~AContent-Length: 99~A~A"
               (stream-crlf) (stream-crlf) (stream-crlf)))
    (is (null error))
    (is (= 0 (length body)))
    (is (= 1 (length (event-values events :message-end))))))

(test stream-body-limit
  (let ((error nil))
    (let ((parser (make-http1-parser
                   :kind :request
                   :body-limit 2
                   :on-error (lambda (condition)
                               (setf error condition)))))
      (http1-parser-feed parser
                         (stream-octets
                          (format nil "POST / HTTP/1.1~AContent-Length: 3~A~Aabc"
                                  (stream-crlf) (stream-crlf) (stream-crlf))))
      (is (typep error 'http1-parse-error)))))

(test stream-every-two-way-split
  (let ((text (format nil
                      "POST /split HTTP/1.1~AHost: example.com~ATransfer-Encoding: chunked~A~A4~Awxyz~A0~ATrailer: yes~A~A"
                      (stream-crlf) (stream-crlf) (stream-crlf) (stream-crlf)
                      (stream-crlf) (stream-crlf) (stream-crlf)
                      (stream-crlf) (stream-crlf) (stream-crlf))))
    (multiple-value-bind (whole-events whole-body whole-error)
        (stream-collect :request text)
      (is (null whole-error))
      (loop for split from 0 to (length text)
            do (multiple-value-bind (events body error)
                   (stream-collect :request text :split split)
                 (is (null error))
                 (is (equal whole-events events))
                 (is (string= (octets-string whole-body)
                              (octets-string body))))))))
