(in-package #:cl-http1-codec)

;;; ---- Data types ----

(defstruct (http-message (:constructor %make-http-message))
  (version-major 1 :type (integer 0 9))
  (version-minor 1 :type (integer 0 9))
  (headers nil)   ; alist of (name-string . value-string)
  (body nil))     ; (simple-array (unsigned-byte 8) (*)) or nil

(defstruct (http-request (:include http-message)
                        (:constructor %make-http-request))
  (method nil :type (or null string keyword))
  (uri nil :type (or null string)))

(defstruct (http-response (:include http-message)
                         (:constructor %make-http-response))
  (status 200 :type (integer 100 599))
  (reason nil :type (or null string)))

;;; ---- Low-level helpers ----

(declaim (inline find-crlf))
(defun find-crlf (octets start end)
  "Return index of CRLF in OCTETS between START and END, or NIL."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets)
           (type fixnum start end)
           (optimize (speed 3) (safety 1)))
  (loop for i of-type fixnum from start below (1- end)
        when (and (= (aref octets i) 13) (= (aref octets (1+ i)) 10))
        return i))

(defun split-header (line)
  "Split a header line \"Name: Value\" into (name . value). Returns NIL if malformed."
  (let ((colon (position #\: line)))
    (when colon
      (let ((name (string-trim " " (subseq line 0 colon)))
            (value (string-trim " " (subseq line (1+ colon)))))
        (cons name value)))))

(defun parse-headers (octets start end)
  "Parse headers from OCTETS[START:END]. Returns (values headers-list end-pos)
where end-pos is the position after the final CRLF (start of body)."
  (let ((headers nil)
        (pos start))
    (loop
      (let ((crlf (find-crlf octets pos end)))
        (when (null crlf) (return (values headers nil))) ; incomplete
        (when (= crlf pos) ; empty line = end of headers
          (return (values headers (+ crlf 2))))
        (let* ((line (map 'string #'code-char (subseq octets pos crlf)))
               (pair (split-header line)))
          (when pair (push pair headers))
          (setf pos (+ crlf 2)))))))

(defun octets-to-string (octets)
  (map 'string #'code-char octets))

(defun string-to-octets (str)
  (map '(simple-array (unsigned-byte 8) (*)) #'char-code str))

;;; ---- Body handling ----

(defun body-by-content-length (octets start end content-length)
  "Extract body from OCTETS[START:END] using Content-Length."
  (when (and start end (>= (- end start) content-length))
    (subseq octets start (+ start content-length))))

(defun body-by-chunked (octets start end)
  "Decode chunked body from OCTETS[START:END]. Returns (values body-octets consumed)
or (values nil consumed-so-far) if incomplete."
  (let ((pos start)
        (chunks nil)
        (total 0))
    (loop
      (let ((crlf (find-crlf octets pos end)))
        (when (null crlf)
          (return (values nil pos)))
        (let* ((size-str (string-trim " " (octets-to-string (subseq octets pos crlf))))
               (chunk-size (ignore-errors (parse-integer size-str :radix 16))))
          (when (null chunk-size)
            (return (values nil pos)))
          (when (zerop chunk-size)
            ;; Last chunk; skip trailing headers and final CRLF
            (let ((final-pos (+ crlf 2)))
              (loop
                (let ((next-crlf (find-crlf octets final-pos end)))
                  (when (null next-crlf)
                    (return-from body-by-chunked (values nil final-pos)))
                  (when (= next-crlf final-pos)
                    ;; empty line = end
                    (let ((body (if chunks
                                    (let ((result (make-array total :element-type '(unsigned-byte 8)))
                                          (p2 0))
                                      (dolist (chunk (nreverse (copy-list chunks)))
                                        (replace result chunk :start1 p2)
                                        (incf p2 (length chunk)))
                                      result)
                                    (make-array 0 :element-type '(unsigned-byte 8)))))
                      (return-from body-by-chunked (values body (+ next-crlf 2)))))
                  (setf final-pos (+ next-crlf 2))))))
          ;; Read chunk data
          (let ((data-start (+ crlf 2))
                (data-end (+ crlf 2 chunk-size)))
            (when (> data-end end)
              (return-from body-by-chunked (values nil pos)))
            (push (subseq octets data-start data-end) chunks)
            (incf total chunk-size)
            (setf pos (+ data-end 2))
            (when (> pos end)
              (return-from body-by-chunked (values nil pos)))))))))

;;; ---- Parsing ----

(defun parse-http-request (octets &key (start 0) (end nil))
  "Parse an HTTP request from OCTETS. Returns (values request consumed) or
(values nil consumed) if incomplete. END defaults to (length OCTETS)."
  (let* ((octets (if (typep octets '(simple-array (unsigned-byte 8) (*))) octets
                    (coerce octets '(simple-array (unsigned-byte 8) (*)))))
         (end (or end (length octets)))
         (first-crlf (find-crlf octets start end)))
    (when (null first-crlf) (return-from parse-http-request (values nil start)))
    (let* ((request-line (octets-to-string (subseq octets start first-crlf)))
           (parts (split-sequence #\Space request-line))
           (method (first parts))
           (uri (second parts))
           (version (third parts))
           (vmajor 1) (vminor 1))
      (when (and version (>= (length version) 7))
        (let ((slash (position #\/ version)))
          (when slash
            (let ((dot (position #\. version :start (1+ slash))))
              (when dot
                (setf vmajor (parse-integer version :start (1+ slash) :end dot :junk-allowed t)
                      vminor (parse-integer version :start (1+ dot) :junk-allowed t)))))))
      (multiple-value-bind (headers header-end)
          (parse-headers octets (+ first-crlf 2) end)
        (when (null header-end) (return-from parse-http-request (values nil (+ first-crlf 2))))
        ;; Determine body
        (let ((content-length (ignore-errors
                               (parse-integer (or (cdr (assoc "content-length" headers :test #'string-equal)) "0"))))
              (transfer-encoding (cdr (assoc "transfer-encoding" headers :test #'string-equal)))
              (body nil)
              (consumed header-end))
          (cond
            ((and transfer-encoding (search "chunked" transfer-encoding :test #'char-equal))
             (multiple-value-bind (b c) (body-by-chunked octets header-end end)
               (when b
                 (setf body b consumed c))))
            (content-length
             (unless (>= (- end header-end) content-length)
               (return-from parse-http-request (values nil header-end)))
             (setf body (if (zerop content-length)
                            (make-array 0 :element-type '(unsigned-byte 8))
                            (subseq octets header-end (+ header-end content-length)))
                   consumed (+ header-end content-length)))
            (t
             ;; No content-length, no chunked: body is rest (connection-close delimited)
             (setf body (subseq octets header-end end)
                   consumed end)))
          (values (%make-http-request
                   :method method :uri uri
                   :version-major (or vmajor 1) :version-minor (or vminor 1)
                   :headers headers :body body)
                  consumed))))))

(defun parse-http-response (octets &key (start 0) (end nil))
  "Parse an HTTP response from OCTETS. Returns (values response consumed) or
(values nil consumed) if incomplete."
  (let* ((octets (if (typep octets '(simple-array (unsigned-byte 8) (*))) octets
                    (coerce octets '(simple-array (unsigned-byte 8) (*)))))
         (end (or end (length octets)))
         (first-crlf (find-crlf octets start end)))
    (when (null first-crlf) (return-from parse-http-response (values nil start)))
    (let* ((status-line (octets-to-string (subseq octets start first-crlf)))
           (parts (split-sequence #\Space status-line))
           (version (first parts))
           (status (ignore-errors (parse-integer (second parts))))
           (reason (when (>= (length parts) 3)
                     (format nil "~{~A~^ ~}" (cddr parts))))
           (vmajor 1) (vminor 1))
      (when (and version (>= (length version) 7))
        (let ((slash (position #\/ version)))
          (when slash
            (let ((dot (position #\. version :start (1+ slash))))
              (when dot
                (setf vmajor (parse-integer version :start (1+ slash) :end dot :junk-allowed t)
                      vminor (parse-integer version :start (1+ dot) :junk-allowed t)))))))
      (multiple-value-bind (headers header-end)
          (parse-headers octets (+ first-crlf 2) end)
        (when (null header-end) (return-from parse-http-response (values nil (+ first-crlf 2))))
        (let ((content-length (ignore-errors
                               (parse-integer (or (cdr (assoc "content-length" headers :test #'string-equal)) "0"))))
              (transfer-encoding (cdr (assoc "transfer-encoding" headers :test #'string-equal)))
              (body nil)
              (consumed header-end))
          (cond
            ((and transfer-encoding (search "chunked" transfer-encoding :test #'char-equal))
             (multiple-value-bind (b c) (body-by-chunked octets header-end end)
               (when b
                 (setf body b consumed c))))
            (content-length
             (unless (>= (- end header-end) content-length)
               (return-from parse-http-response (values nil header-end)))
             (setf body (if (zerop content-length)
                            (make-array 0 :element-type '(unsigned-byte 8))
                            (subseq octets header-end (+ header-end content-length)))
                   consumed (+ header-end content-length)))
            (t
             (setf body (subseq octets header-end end)
                   consumed end)))
          (values (%make-http-response
                   :status (or status 200) :reason reason
                   :version-major (or vmajor 1) :version-minor (or vminor 1)
                   :headers headers :body body)
                  consumed))))))

;;; ---- Serialization ----

(defun serialize-headers (headers)
  "Serialize headers alist to octets."
  (let ((result (make-array 0 :element-type '(unsigned-byte 8) :fill-pointer t :adjustable t)))
    (dolist (pair headers)
      (let ((line (format nil "~A: ~A~C~C" (car pair) (cdr pair) #\Return #\Linefeed)))
        (let ((octets (string-to-octets line)))
          (loop for b across octets do (vector-push-extend b result)))))
    result))

(defun serialize-http-request (request)
  "Serialize an HTTP request to an octet vector."
  (let ((result (make-array 0 :element-type '(unsigned-byte 8) :fill-pointer t :adjustable t)))
    (let ((request-line (format nil "~A ~A HTTP/~D.~D~C~C"
                                (or (http-request-method request) "GET")
                                (or (http-request-uri request) "/")
                                (http-message-version-major request)
                                (http-message-version-minor request)
                                #\Return #\Linefeed)))
      (loop for b across (string-to-octets request-line) do (vector-push-extend b result)))
    (let ((headers (http-message-headers request)))
      ;; Add Content-Length if body present and not already specified
      (when (and (http-message-body request)
                 (null (assoc "content-length" headers :test #'string-equal)))
        (setf headers (append headers (list (cons "Content-Length"
                                                  (princ-to-string (length (http-message-body request))))))))
      (loop for b across (serialize-headers headers) do (vector-push-extend b result)))
    ;; Empty line ending headers
    (vector-push-extend 13 result) (vector-push-extend 10 result)
    ;; Body
    (when (http-message-body request)
      (let ((body (http-message-body request)))
        (loop for b across body do (vector-push-extend b result))))
    (coerce result '(simple-array (unsigned-byte 8) (*)))))

(defun serialize-http-response (response)
  "Serialize an HTTP response to an octet vector."
  (let ((result (make-array 0 :element-type '(unsigned-byte 8) :fill-pointer t :adjustable t)))
    (let ((status-line (format nil "HTTP/~D.~D ~D ~A~C~C"
                               (http-message-version-major response)
                               (http-message-version-minor response)
                               (http-response-status response)
                               (or (http-response-reason response)
                                   (status-reason (http-response-status response)))
                               #\Return #\Linefeed)))
      (loop for b across (string-to-octets status-line) do (vector-push-extend b result)))
    (let ((headers (http-message-headers response)))
      (when (and (http-message-body response)
                 (null (assoc "content-length" headers :test #'string-equal))
                 (null (assoc "transfer-encoding" headers :test #'string-equal)))
        (setf headers (append headers (list (cons "Content-Length"
                                                  (princ-to-string (length (http-message-body response))))))))
      (loop for b across (serialize-headers headers) do (vector-push-extend b result)))
    (vector-push-extend 13 result) (vector-push-extend 10 result)
    (when (http-message-body response)
      (let ((body (http-message-body response)))
        (loop for b across body do (vector-push-extend b result))))
    (coerce result '(simple-array (unsigned-byte 8) (*)))))

;;; ---- Chunked encoding ----

(defun encode-chunked (body)
  "Encode BODY as chunked transfer encoding. Returns octet vector."
  (let ((result (make-array 0 :element-type '(unsigned-byte 8) :fill-pointer t :adjustable t)))
    (let ((chunk-size (if body (length body) 0)))
      (when (plusp chunk-size)
        (let ((size-hex (format nil "~X" chunk-size)))
          (loop for c across size-hex do (vector-push-extend (char-code c) result))
          (vector-push-extend 13 result) (vector-push-extend 10 result)
          (loop for b across body do (vector-push-extend b result))
          (vector-push-extend 13 result) (vector-push-extend 10 result))))
    ;; Last chunk
    (vector-push-extend 48 result) ; '0'
    (vector-push-extend 13 result) (vector-push-extend 10 result)
    (vector-push-extend 13 result) (vector-push-extend 10 result)
    (coerce result '(simple-array (unsigned-byte 8) (*)))))

(defun decode-chunked (octets &key (start 0) (end nil))
  "Decode chunked body from OCTETS. Returns (values body-octets consumed)."
  (body-by-chunked octets start (or end (length octets))))

;;; ---- Utilities ----

(defun header-value (headers name)
  "Get header value by name (case-insensitive)."
  (cdr (assoc name headers :test #'string-equal)))

(defun message-complete-p (octets &key (start 0) (end nil))
  "T if OCTETS contains a complete HTTP message (headers + full body)."
  (let* ((end (or end (length octets)))
         (first-crlf (find-crlf octets start end)))
    (when first-crlf
      (multiple-value-bind (headers header-end)
          (parse-headers octets (+ first-crlf 2) end)
        (declare (ignore headers))
        (when header-end
          (let ((cl (ignore-errors
                      (parse-integer
                       (or (cdr (assoc "content-length"
                                       (parse-headers octets (+ first-crlf 2) end)
                                       :test #'string-equal))
                           "0")))))
            (and cl (>= (- end header-end) cl))))))))

(defun status-reason (status)
  "HTTP reason phrase for STATUS code."
  (case status
    (100 "Continue") (101 "Switching Protocols") (102 "Processing")
    (103 "Early Hints")
    (200 "OK") (201 "Created") (202 "Accepted") (204 "No Content")
    (206 "Partial Content")
    (301 "Moved Permanently") (302 "Found") (303 "See Other")
    (304 "Not Modified") (307 "Temporary Redirect") (308 "Permanent Redirect")
    (400 "Bad Request") (401 "Unauthorized") (403 "Forbidden")
    (404 "Not Found") (405 "Method Not Allowed") (408 "Request Timeout")
    (413 "Payload Too Large") (414 "URI Too Long")
    (429 "Too Many Requests")
    (500 "Internal Server Error") (502 "Bad Gateway")
    (503 "Service Unavailable") (504 "Gateway Timeout")
    (t "Unknown")))

(defun split-sequence (delimiter sequence)
  "Split SEQUENCE at DELIMITER. Returns list of subsequences."
  (let ((result nil) (start 0))
    (loop for i from 0 below (length sequence)
          when (eql (elt sequence i) delimiter)
          do (push (subseq sequence start i) result)
             (setf start (1+ i)))
    (push (subseq sequence start) result)
    (nreverse result)))