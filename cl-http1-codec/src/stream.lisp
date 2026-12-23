;;;; stream.lisp - incremental HTTP/1.1 parser with callbacks.

(in-package #:cl-http1-codec)

(declaim (optimize (speed 3) (safety 1)))

;;; This is the streaming side of the codec.  It keeps partial request/status
;;; lines, headers and bodies across FEED calls and delivers body slices
;;; directly from its buffer.  The whole-message API in codec.lisp remains for
;;; clients that already have a complete message.

(define-condition http1-parse-error (error)
  ((reason :initarg :reason :reader http1-parse-error-reason)
   (parser :initarg :parser :initform nil :reader http1-parse-error-parser))
  (:report (lambda (condition stream)
             (format stream "HTTP/1 parse error: ~A"
                     (http1-parse-error-reason condition)))))

(defparameter +default-body-limit+ (* 256 1024 1024)
  "Default maximum response/request body the streaming parser accepts.
A caller that really wants an unbounded body passes BODY-LIMIT NIL.")

(defstruct (http1-parser (:constructor %make-http1-parser))
  (kind :request :type (member :request :response))
  callbacks
  (buffer (make-array 4096 :element-type '(unsigned-byte 8)))
  (start 0 :type fixnum)
  (end 0 :type fixnum)
  (state :line)
  (line-limit 8192 :type fixnum)
  (header-bytes 0 :type fixnum)
  (header-limit 65536 :type fixnum)
  (header-count 0 :type fixnum)
  (header-count-limit 128 :type fixnum)
  (body-limit +default-body-limit+)
  (body-bytes 0 :type fixnum)
  (headers nil)
  (trailers nil)
  (content-length-values nil)
  (transfer-encoding-value nil)
  (expect-value nil)
  (content-length nil)
  (chunked nil)
  (remaining 0 :type fixnum)
  (chunk-remaining 0 :type fixnum)
  (version-major 1 :type fixnum)
  (version-minor 1 :type fixnum)
  (request-method nil)
  (status nil)
  (reason nil)
  (eof-p nil))

(defun http1-parser-finished-p (parser)
  "True when PARSER is between messages and holds no partial message bytes."
  (and (eq (http1-parser-state parser) :line)
       (= (http1-parser-start parser) (http1-parser-end parser))))

(defun %stream-fail (parser format &rest arguments)
  (let ((condition (make-condition 'http1-parse-error
                                   :reason (apply #'format nil format arguments)
                                   :parser parser)))
    (let ((handler (getf (http1-parser-callbacks parser) :on-error)))
      (if handler
          (progn
            (funcall handler condition)
            (setf (http1-parser-state parser) :error)
            (throw '%http1-parser-abort nil))
          (error condition)))))

(defun %stream-compact (parser)
  (let* ((buffer (http1-parser-buffer parser))
         (start (http1-parser-start parser))
         (end (http1-parser-end parser)))
    (declare (type (simple-array (unsigned-byte 8) (*)) buffer)
             (type fixnum start end))
    (when (plusp start)
      (when (< start end)
        (replace buffer buffer :start1 0 :start2 start :end2 end))
      (setf (http1-parser-start parser) 0
            (http1-parser-end parser) (- end start)))))

(defun %stream-reserve (parser count)
  "Ensure PARSER's buffer has room for COUNT bytes after END."
  (let* ((buffer (http1-parser-buffer parser))
         (end (http1-parser-end parser))
         (need (+ end count)))
    (declare (type (simple-array (unsigned-byte 8) (*)) buffer)
             (type fixnum end need))
    (when (> need (length buffer))
      (let ((capacity (max need (* 2 (length buffer)))))
        (declare (type fixnum capacity))
        (let ((new (make-array capacity :element-type '(unsigned-byte 8))))
          (declare (type (simple-array (unsigned-byte 8) (*)) new))
          (replace new buffer :end2 end)
          (setf (http1-parser-buffer parser) new))))))

(defun http1-parser-feed (parser octets &key (start 0) end)
  "Feed OCTETS[START:END] into PARSER and run its callbacks."
  (unless (eq (http1-parser-state parser) :error)
    (let ((end (or end (length octets))))
      (unless (and (integerp start) (integerp end)
                   (<= 0 start end (length octets)))
        (error "HTTP/1 parser feed range ~S..~S is outside 0..~S"
               start end (length octets))))
    (%stream-compact parser)
    (let* ((end (or end (length octets)))
           (count (- end start))
           (old (http1-parser-end parser)))
      (declare (type fixnum end count old))
      (%stream-reserve parser count)
      (let ((buffer (http1-parser-buffer parser)))
        (declare (type (simple-array (unsigned-byte 8) (*)) buffer))
        (replace buffer octets :start1 old :start2 start :end2 end)
        (setf (http1-parser-end parser) (+ old count)))
      (catch '%http1-parser-abort
        (%stream-run parser))))
  parser)

(defun http1-parser-reset (parser)
  "Forget any buffered bytes and start a new message."
  (setf (http1-parser-start parser) 0
          (http1-parser-end parser) 0
          (http1-parser-state parser) :line
          (http1-parser-header-bytes parser) 0
          (http1-parser-header-count parser) 0
          (http1-parser-headers parser) nil
          (http1-parser-trailers parser) nil
          (http1-parser-content-length-values parser) nil
          (http1-parser-transfer-encoding-value parser) nil
          (http1-parser-expect-value parser) nil
          (http1-parser-content-length parser) nil
          (http1-parser-chunked parser) nil
          (http1-parser-remaining parser) 0
          (http1-parser-chunk-remaining parser) 0
          (http1-parser-body-bytes parser) 0
          (http1-parser-status parser) nil
          (http1-parser-reason parser) nil
          (http1-parser-eof-p parser) nil)
  parser)

;;; ---------------------------------------------------------------------------
;;; Line and header helpers

(declaim (inline %find-byte %lower-byte))
(defun %find-byte (buffer start end byte)
  (declare (type (simple-array (unsigned-byte 8) (*)) buffer)
           (type fixnum start end byte))
  (loop for i of-type fixnum from start below end
        when (= (aref buffer i) byte)
          return i))

(defun %lower-byte (byte)
  (declare (type (unsigned-byte 8) byte))
  (if (<= 65 byte 90) (logior byte 32) byte))

(defun %slice-string (buffer start end downcase)
  (declare (type (simple-array (unsigned-byte 8) (*)) buffer)
           (type fixnum start end))
  (let ((out (make-string (- end start))))
    (declare (type simple-string out))
    (if downcase
        (loop for i of-type fixnum from start below end
              for j of-type fixnum from 0
              do (setf (char out j)
                       (code-char (%lower-byte (aref buffer i)))))
        (loop for i of-type fixnum from start below end
              for j of-type fixnum from 0
              do (setf (char out j) (code-char (aref buffer i)))))
    out))

(defparameter +token-bytes+
  (let ((table (make-array 256 :element-type 'bit :initial-element 0)))
    (loop for char across "!#$%&'*+-.^_`|~"
          do (setf (aref table (char-code char)) 1))
    (loop for byte from 48 to 57
          do (setf (aref table byte) 1))
    (loop for byte from 65 to 90
          do (setf (aref table byte) 1))
    (loop for byte from 97 to 122
          do (setf (aref table byte) 1))
    table))

(defun %stream-line (parser)
  "Read one CRLF-terminated line.  Returns (values start end next) or NIL."
  (let* ((buffer (http1-parser-buffer parser))
         (start (http1-parser-start parser))
         (end (http1-parser-end parser))
         (crlf (find-crlf buffer start end)))
    (declare (type (simple-array (unsigned-byte 8) (*)) buffer)
             (type fixnum start end))
    (cond
      ((null crlf)
       (when (> (- end start) (http1-parser-line-limit parser))
         (%stream-fail parser "line exceeds ~D bytes"
                       (http1-parser-line-limit parser)))
       nil)
      (t
       (when (> (- crlf start) (http1-parser-line-limit parser))
         (%stream-fail parser "line exceeds ~D bytes"
                       (http1-parser-line-limit parser)))
       (values start crlf (+ crlf 2))))))

(defun %stream-advance (parser next)
  (setf (http1-parser-start parser) next))

(defun %stream-header (parser start end)
  "Parse the header line BUFFER[START:END] into (name . value)."
  (let* ((buffer (http1-parser-buffer parser))
         (colon (%find-byte buffer start end 58)))
    (declare (type (simple-array (unsigned-byte 8) (*)) buffer)
             (type fixnum start end))
    (unless colon
      (%stream-fail parser "header line has no colon"))
    (when (= start colon)
      (%stream-fail parser "empty header name"))
    (let ((name (make-string (- colon start))))
      (declare (type simple-string name))
      (loop for i of-type fixnum from start below colon
            for j of-type fixnum from 0
            do (let ((byte (aref buffer i)))
                 (unless (= (aref +token-bytes+ byte) 1)
                   (%stream-fail parser "invalid header name byte ~D" byte))
                 (setf (char name j) (code-char (%lower-byte byte)))))
      (let ((value-start (1+ colon))
            (value-end end))
        (loop while (and (< value-start value-end)
                         (let ((byte (aref buffer value-start)))
                           (or (= byte 32) (= byte 9))))
              do (incf value-start))
        (loop while (and (> value-end value-start)
                         (let ((byte (aref buffer (1- value-end))))
                           (or (= byte 32) (= byte 9))))
              do (decf value-end))
        (loop for i of-type fixnum from value-start below value-end
              do (let ((byte (aref buffer i)))
                   (when (or (and (/= byte 9) (< byte 32))
                             (= byte 127))
                     (%stream-fail parser "invalid header value byte ~D" byte))))
        (cons name (%slice-string buffer value-start value-end nil))))))

(defun %stream-add-header (parser pair)
  (incf (http1-parser-header-count parser))
  (when (> (http1-parser-header-count parser)
           (http1-parser-header-count-limit parser))
    (%stream-fail parser "too many headers"))
  (push pair (http1-parser-headers parser))
  (let ((name (car pair))
        (value (cdr pair)))
    (cond
      ((and (= (length name) 14) (string= name "content-length"))
       (push value (http1-parser-content-length-values parser)))
      ((and (= (length name) 17) (string= name "transfer-encoding"))
       (when (http1-parser-transfer-encoding-value parser)
         (%stream-fail parser "duplicate Transfer-Encoding"))
       (setf (http1-parser-transfer-encoding-value parser) value))
      ((and (= (length name) 6) (string= name "expect"))
       (setf (http1-parser-expect-value parser) value))))
  (let ((callback (getf (http1-parser-callbacks parser) :on-header)))
    (when callback
      (funcall callback (car pair) (cdr pair)))))

(defun %stream-http-version (parser buffer start end)
  (declare (type (simple-array (unsigned-byte 8) (*)) buffer)
           (type fixnum start end))
  (unless (and (= (- end start) 8)
               (= (aref buffer start) 72)        ; H
               (= (aref buffer (+ start 1)) 84)  ; T
               (= (aref buffer (+ start 2)) 84)  ; T
               (= (aref buffer (+ start 3)) 80)  ; P
               (= (aref buffer (+ start 4)) 47)  ; /
               (<= 48 (aref buffer (+ start 5)) 57)
               (= (aref buffer (+ start 6)) 46)  ; .
               (<= 48 (aref buffer (+ start 7)) 57))
    (%stream-fail parser "invalid HTTP version"))
  (setf (http1-parser-version-major parser)
        (- (aref buffer (+ start 5)) 48)
        (http1-parser-version-minor parser)
        (- (aref buffer (+ start 7)) 48)))

(defun %stream-request-line (parser start end)
  (let* ((buffer (http1-parser-buffer parser))
         (first (%find-byte buffer start end 32)))
    (declare (type (simple-array (unsigned-byte 8) (*)) buffer)
             (type fixnum start end))
    (unless (and first (> first start))
      (%stream-fail parser "invalid request line"))
    (let ((second (%find-byte buffer (1+ first) end 32)))
      (unless (and second (> second (1+ first)))
        (%stream-fail parser "invalid request line"))
      (loop for i of-type fixnum from start below first
            do (unless (= (aref +token-bytes+ (aref buffer i)) 1)
                 (%stream-fail parser "invalid method byte ~D"
                               (aref buffer i))))
      (loop for i of-type fixnum from (1+ first) below second
            do (let ((byte (aref buffer i)))
                 (when (or (< byte 33) (= byte 127))
                   (%stream-fail parser "invalid request target byte ~D" byte))))
      (%stream-http-version parser buffer (1+ second) end)
      (let ((method (%slice-string buffer start first nil))
            (target (%slice-string buffer (1+ first) second nil)))
        (let ((callback (getf (http1-parser-callbacks parser)
                              :on-request-line)))
          (when callback
            (funcall callback method target
                     (http1-parser-version-major parser)
                     (http1-parser-version-minor parser))))))))

(defun %stream-status-line (parser start end)
  (let* ((buffer (http1-parser-buffer parser))
         (first (%find-byte buffer start end 32)))
    (declare (type (simple-array (unsigned-byte 8) (*)) buffer)
             (type fixnum start end))
    (unless (and first (> first start))
      (%stream-fail parser "invalid status line"))
    (%stream-http-version parser buffer start first)
    (let ((status-start (1+ first)))
      (unless (<= (+ status-start 3) end)
        (%stream-fail parser "invalid status code"))
      (let ((status 0))
        (declare (type fixnum status))
        (loop for i of-type fixnum from status-start below (+ status-start 3)
              do (let ((byte (aref buffer i)))
                   (unless (<= 48 byte 57)
                     (%stream-fail parser "invalid status code"))
                   (setf status (+ (* status 10) (- byte 48)))))
        (unless (<= 100 status 599)
          (%stream-fail parser "invalid status code"))
        (let ((reason-start (+ status-start 3))
              (reason ""))
          (when (< reason-start end)
            (unless (= (aref buffer reason-start) 32)
              (%stream-fail parser "invalid status line"))
            (incf reason-start)
            (loop for i of-type fixnum from reason-start below end
                  do (let ((byte (aref buffer i)))
                       (when (or (and (/= byte 9) (< byte 32))
                                 (= byte 127))
                         (%stream-fail parser "invalid status reason byte ~D"
                                       byte))))
            (setf reason (%slice-string buffer reason-start end nil)))
          (setf (http1-parser-status parser) status
                (http1-parser-reason parser) reason)
          (let ((callback (getf (http1-parser-callbacks parser)
                                :on-status-line)))
            (when callback
              (funcall callback
                       (http1-parser-version-major parser)
                       (http1-parser-version-minor parser)
                       status reason))))))))

(defun %stream-call (parser callback &rest arguments)
  (when callback
    (apply callback arguments)))

;;; ---------------------------------------------------------------------------
;;; Body modes

(defun %stream-bodyless-p (parser)
  (ecase (http1-parser-kind parser)
    (:request nil)
    (:response
     (let ((status (http1-parser-status parser))
           (method (http1-parser-request-method parser)))
       (or (and method
                (or (eq method :head)
                    (string-equal (string method) "HEAD")))
           (and status
                (or (<= 100 status 199)
                    (= status 204)
                    (= status 304))))))))

(defun %stream-transfer-codings (parser text)
  (let ((codings nil)
        (start 0))
    (loop
      (let ((comma (position #\, text :start start)))
        (push (string-downcase
               (string-trim '(#\Space #\Tab)
                            (if comma (subseq text start comma)
                                (subseq text start))))
              codings)
        (if comma
            (setf start (1+ comma))
            (return (nreverse codings)))))))

(defun %parse-content-length (parser text)
  (declare (type simple-string text))
  (let ((value 0)
        (digits 0))
    (declare (type integer value)
             (type fixnum digits))
    (loop for char of-type character across text
          do (let ((code (char-code char)))
               (unless (<= 48 code 57)
                 (%stream-fail parser "invalid Content-Length ~S" text))
               (incf digits)
               (when (> digits 20)
                 (%stream-fail parser "Content-Length is too long"))
               (setf value (+ (* value 10) (- code 48)))
               (when (> value most-positive-fixnum)
                 (%stream-fail parser "Content-Length is too large ~S" text))
               (when (> value #xFFFFFFFFFFFFFFFF)
                 (%stream-fail parser "Content-Length is too long"))))
    (unless (plusp digits)
      (%stream-fail parser "invalid Content-Length ~S" text))
    value))

(defun %stream-content-length (parser)
  "Return the single Content-Length value, or NIL.  Rejects ambiguity."
  (let ((values (http1-parser-content-length-values parser)))
    (cond
      ((null values) nil)
      (t
       (let ((lengths (mapcar (lambda (text)
                                (%parse-content-length parser text))
                              values)))
         (unless (every (lambda (value) (= value (first lengths))) lengths)
           (%stream-fail parser "conflicting Content-Length values ~S" values))
         (first lengths))))))

(defun %stream-start-body (parser)
  "Decide the body mode after the headers and start it."
  (let* ((te (http1-parser-transfer-encoding-value parser))
         (cl (%stream-content-length parser))
         (expect (http1-parser-expect-value parser)))
    (when (and te cl)
      (%stream-fail parser "both Transfer-Encoding and Content-Length"))
    (cond
      ((%stream-bodyless-p parser)
       (setf (http1-parser-state parser) :none))
      (te
       (let ((codings (%stream-transfer-codings parser te)))
         (unless (equal codings '("chunked"))
           (%stream-fail parser "unsupported Transfer-Encoding ~S" te))
         (setf (http1-parser-chunked parser) t
               (http1-parser-state parser) :chunk-size)))
      (cl
       (setf (http1-parser-content-length parser) cl
             (http1-parser-remaining parser) cl
             (http1-parser-state parser)
             (if (zerop cl) :none :body-length)))
      ((eq (http1-parser-kind parser) :response)
       (setf (http1-parser-state parser) :body-until-close))
      (t
       (setf (http1-parser-state parser) :none)))
    (when (and expect (search "100-continue" expect :test #'char-equal))
      (%stream-call parser (getf (http1-parser-callbacks parser) :on-continue)))
    (when (getf (http1-parser-callbacks parser) :on-headers-complete)
      (funcall (getf (http1-parser-callbacks parser) :on-headers-complete)
               (http1-parser-content-length parser)
               (http1-parser-chunked parser)))
    (when (eq (http1-parser-state parser) :none)
      (%stream-end parser nil))))

(defun %stream-end (parser trailers)
  (setf (http1-parser-trailers parser) trailers)
  (%stream-call parser (getf (http1-parser-callbacks parser) :on-message-end)
                trailers)
  (setf (http1-parser-state parser) :line
        (http1-parser-headers parser) nil
        (http1-parser-trailers parser) nil
        (http1-parser-content-length parser) nil
        (http1-parser-chunked parser) nil
        (http1-parser-remaining parser) 0
        (http1-parser-chunk-remaining parser) 0
        (http1-parser-header-bytes parser) 0
        (http1-parser-header-count parser) 0
        (http1-parser-body-bytes parser) 0
        (http1-parser-status parser) nil
        (http1-parser-reason parser) nil))

(defun %stream-body (parser)
  (let ((buffer (http1-parser-buffer parser))
        (start (http1-parser-start parser))
        (end (http1-parser-end parser)))
    (when (< start end)
      (let* ((n (min (- end start) (http1-parser-remaining parser)))
             (after (+ start n)))
        (incf (http1-parser-body-bytes parser) n)
        (when (and (http1-parser-body-limit parser)
                   (> (http1-parser-body-bytes parser)
                      (http1-parser-body-limit parser)))
          (%stream-fail parser "body exceeds ~D bytes"
                        (http1-parser-body-limit parser)))
        (%stream-call parser (getf (http1-parser-callbacks parser) :on-body)
                      buffer start after)
        (setf (http1-parser-start parser) after)
        (decf (http1-parser-remaining parser) n)
        (when (zerop (http1-parser-remaining parser))
          (%stream-end parser nil))))))

(defun %stream-until-close (parser)
  (let ((buffer (http1-parser-buffer parser))
        (start (http1-parser-start parser))
        (end (http1-parser-end parser)))
    (when (< start end)
      (incf (http1-parser-body-bytes parser) (- end start))
      (when (and (http1-parser-body-limit parser)
                 (> (http1-parser-body-bytes parser)
                    (http1-parser-body-limit parser)))
        (%stream-fail parser "body exceeds ~D bytes"
                      (http1-parser-body-limit parser)))
      (%stream-call parser (getf (http1-parser-callbacks parser) :on-body)
                    buffer start end)
      (setf (http1-parser-start parser) end))))

(defun %stream-hex-digit (byte)
  (cond
    ((<= 48 byte 57) (- byte 48))
    ((<= 65 byte 70) (- byte 55))
    ((<= 97 byte 102) (- byte 87))
    (t nil)))

(defun %stream-chunk-size (parser)
  (multiple-value-bind (line-start line-end next) (%stream-line parser)
    (when line-start
      (let* ((buffer (http1-parser-buffer parser))
             (position line-start)
             (size 0)
             (digits 0))
        (declare (type (simple-array (unsigned-byte 8) (*)) buffer)
                 (type fixnum position digits)
                 (type integer size))
        (loop while (and (< position line-end)
                         (/= (aref buffer position) 59))
              do (let ((digit (%stream-hex-digit (aref buffer position))))
                   (unless digit
                     (%stream-fail parser "invalid chunk size"))
                   (incf digits)
                   (when (> digits 16)
                     (%stream-fail parser "chunk size is too long"))
                   (setf size (+ (* size 16) digit))
                   (incf position)))
        (unless (plusp digits)
          (%stream-fail parser "invalid chunk size"))
        (when (> size most-positive-fixnum)
          (%stream-fail parser "chunk size is too large"))
        (%stream-advance parser next)
        (if (zerop size)
            (setf (http1-parser-state parser) :trailers
                  (http1-parser-header-bytes parser) 0
                  (http1-parser-header-count parser) 0)
            (setf (http1-parser-chunk-remaining parser) size
                  (http1-parser-state parser) :chunk-data))))))

(defun %stream-chunk-data (parser)
  (let ((buffer (http1-parser-buffer parser))
        (start (http1-parser-start parser))
        (end (http1-parser-end parser)))
    (when (< start end)
      (let* ((n (min (- end start) (http1-parser-chunk-remaining parser)))
             (after (+ start n)))
        (incf (http1-parser-body-bytes parser) n)
        (when (and (http1-parser-body-limit parser)
                   (> (http1-parser-body-bytes parser)
                      (http1-parser-body-limit parser)))
          (%stream-fail parser "body exceeds ~D bytes"
                        (http1-parser-body-limit parser)))
        (%stream-call parser (getf (http1-parser-callbacks parser) :on-body)
                      buffer start after)
        (setf (http1-parser-start parser) after)
        (decf (http1-parser-chunk-remaining parser) n)
        (when (zerop (http1-parser-chunk-remaining parser))
          (setf (http1-parser-state parser) :chunk-crlf))))))

(defun %stream-chunk-crlf (parser)
  (let* ((buffer (http1-parser-buffer parser))
         (start (http1-parser-start parser))
         (end (http1-parser-end parser)))
    (when (>= (- end start) 2)
      (unless (and (= (aref buffer start) 13)
                   (= (aref buffer (1+ start)) 10))
        (%stream-fail parser "missing CRLF after chunk data"))
      (setf (http1-parser-start parser) (+ start 2)
            (http1-parser-state parser) :chunk-size))))

(defun %stream-trailers (parser)
  "Parse one trailer line.  Returns true when a line was consumed."
  (multiple-value-bind (line-start line-end next) (%stream-line parser)
    (when line-start
      (%stream-advance parser next)
      (cond
        ((= line-start line-end)
         (%stream-end parser (nreverse (http1-parser-trailers parser))))
        (t
         ;; Trailers are header fields too: the same size and count limits
         ;; bound a peer that never sends the closing blank line.
         (incf (http1-parser-header-bytes parser) (- next line-start))
         (when (> (http1-parser-header-bytes parser)
                  (http1-parser-header-limit parser))
           (%stream-fail parser "trailers exceed ~D bytes"
                         (http1-parser-header-limit parser)))
         (incf (http1-parser-header-count parser))
         (when (> (http1-parser-header-count parser)
                  (http1-parser-header-count-limit parser))
           (%stream-fail parser "too many trailers"))
         (let ((pair (%stream-header parser line-start line-end)))
           (push pair (http1-parser-trailers parser))
           (%stream-call parser (getf (http1-parser-callbacks parser) :on-header)
                         (car pair) (cdr pair)))))
      t)))

(defun %stream-run (parser)
  (loop
    (case (http1-parser-state parser)
      (:line
       (multiple-value-bind (line-start line-end next) (%stream-line parser)
         (if line-start
             (progn
               (%stream-advance parser next)
               (ecase (http1-parser-kind parser)
                 (:request (%stream-request-line parser line-start line-end))
                 (:response (%stream-status-line parser line-start line-end)))
               (setf (http1-parser-state parser) :headers
                     (http1-parser-header-bytes parser) 0
                     (http1-parser-header-count parser) 0
                     (http1-parser-headers parser) nil
                     (http1-parser-content-length-values parser) nil
                     (http1-parser-transfer-encoding-value parser) nil
                     (http1-parser-expect-value parser) nil))
             (return))))
      (:headers
       (multiple-value-bind (line-start line-end next) (%stream-line parser)
         (cond
           ((null line-start) (return))
           ((= line-start line-end)
            (%stream-advance parser next)
            (%stream-start-body parser))
           (t
            (let ((buffer (http1-parser-buffer parser)))
              (declare (type (simple-array (unsigned-byte 8) (*)) buffer))
              (when (or (= (aref buffer line-start) 32)
                        (= (aref buffer line-start) 9))
                (%stream-fail parser "obs-fold headers are not accepted")))
            (incf (http1-parser-header-bytes parser) (- next (http1-parser-start parser)))
            (when (> (http1-parser-header-bytes parser)
                     (http1-parser-header-limit parser))
              (%stream-fail parser "headers exceed ~D bytes"
                            (http1-parser-header-limit parser)))
            (%stream-advance parser next)
            (%stream-add-header parser (%stream-header parser line-start line-end))))))
      (:body-length
       (%stream-body parser)
       (when (eq (http1-parser-state parser) :body-length)
         (return)))
      (:body-until-close
       (%stream-until-close parser)
       (return))
      (:chunk-size
       (%stream-chunk-size parser)
       (when (eq (http1-parser-state parser) :chunk-size)
         (return)))
      (:chunk-data
       (%stream-chunk-data parser)
       (when (eq (http1-parser-state parser) :chunk-data)
         (return)))
      (:chunk-crlf
       (%stream-chunk-crlf parser)
       (when (eq (http1-parser-state parser) :chunk-crlf)
         (return)))
      (:trailers
       (unless (%stream-trailers parser)
         (return)))
      (:error (return))
      (t (return)))))

(defun http1-parser-eof (parser)
  "Tell PARSER that the peer closed the connection."
  (setf (http1-parser-eof-p parser) t)
  (catch '%http1-parser-abort
    (case (http1-parser-state parser)
      (:body-until-close
       (%stream-until-close parser)
       (%stream-end parser nil))
      (:line
       (unless (= (http1-parser-start parser) (http1-parser-end parser))
         (%stream-fail parser "connection closed with a partial message")))
      (:done nil)
      (:error nil)
      (t
       (%stream-fail parser "connection closed in state ~A"
                     (http1-parser-state parser)))))
  parser)

;;; ---------------------------------------------------------------------------
;;; Construction

(defun make-http1-parser (&key (kind :request)
                            on-request-line
                            on-status-line
                            on-header
                            on-headers-complete
                            on-body
                            on-message-end
                            on-continue
                            on-error
                            (request-method nil)
                            (line-limit 8192)
                            (header-limit 65536)
                            (header-count-limit 128)
                            (body-limit +default-body-limit+))
  "Create an incremental HTTP/1 parser.

KIND is :REQUEST or :RESPONSE.  REQUEST-METHOD is used for responses so a
HEAD response is known to have no body.  Callbacks:

  on-request-line (METHOD TARGET MAJOR MINOR)
  on-status-line  (MAJOR MINOR STATUS REASON)
  on-header       (NAME VALUE)
  on-headers-complete (CONTENT-LENGTH CHUNKED-P)
  on-body         (BUFFER START END)   ; BUFFER is reused after the call
  on-message-end  (TRAILERS)
  on-continue     ()
  on-error        (CONDITION)"
  (unless (member kind '(:request :response))
    (error "HTTP/1 parser kind must be :request or :response, not ~S" kind))
  (%make-http1-parser
   :kind kind
   :request-method request-method
   :line-limit line-limit
   :header-limit header-limit
   :header-count-limit header-count-limit
   :body-limit body-limit
   :callbacks (list :on-request-line on-request-line
                    :on-status-line on-status-line
                    :on-header on-header
                    :on-headers-complete on-headers-complete
                    :on-body on-body
                    :on-message-end on-message-end
                    :on-continue on-continue
                    :on-error on-error)))
