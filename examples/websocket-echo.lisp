;;;; websocket-echo.lisp - RFC 6455 echo over usocket.

#-quicklisp
(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(ql:quickload '(:cl-http1-codec :cl-websocket-codec :usocket))

(defun string-octets (string)
  (map '(simple-array (unsigned-byte 8) (*)) #'char-code string))

(defun read-http-headers (stream)
  "Read octets through the blank line that ends an HTTP request head."
  (let ((out (make-array 0 :element-type '(unsigned-byte 8)
                           :adjustable t :fill-pointer 0))
        (one (make-array 1 :element-type '(unsigned-byte 8))))
    (loop
      (when (zerop (read-sequence one stream))
        (return (coerce out '(simple-array (unsigned-byte 8) (*)))))
      (vector-push-extend (aref one 0) out)
      (let ((n (length out)))
        (when (and (>= n 4)
                   (= (aref out (- n 4)) 13)
                   (= (aref out (- n 3)) 10)
                   (= (aref out (- n 2)) 13)
                   (= (aref out (- n 1)) 10))
          (return (coerce out '(simple-array (unsigned-byte 8) (*)))))))))

(defun split-lines (octets)
  (let ((lines nil)
        (start 0))
    (loop for i below (length octets)
          when (and (< (1+ i) (length octets))
                    (= (aref octets i) 13)
                    (= (aref octets (1+ i)) 10))
            do (push (map 'string #'code-char
                          (subseq octets start i))
                     lines)
               (incf i)
               (setf start (1+ i)))
    (nreverse lines)))

(defun websocket-handshake (stream request-octets)
  (let* ((lines (split-lines request-octets))
         (key-line (find-if (lambda (line)
                              (and (> (length line) 18)
                                   (string-equal "sec-websocket-key:"
                                                 line :end2 18)))
                            lines))
         (key (and key-line
                   (string-trim '(#\Space #\Tab)
                                (subseq key-line 18)))))
    (unless (and key (cl-websocket-codec:valid-key-p key))
      (error "not a WebSocket handshake"))
    (let ((response
            (format nil
                    "HTTP/1.1 101 Switching Protocols~C~C~
                     Upgrade: websocket~C~C~
                     Connection: Upgrade~C~C~
                     Sec-WebSocket-Accept: ~A~C~C~C~C"
                    #\Return #\Linefeed
                    #\Return #\Linefeed
                    #\Return #\Linefeed
                    (cl-websocket-codec:accept-key key)
                    #\Return #\Linefeed #\Return #\Linefeed)))
      (write-sequence (string-octets response) stream)
      (finish-output stream))))

(defun echo-frames (stream)
  (let ((pending (make-array 0 :element-type '(unsigned-byte 8)
                               :adjustable t :fill-pointer 0))
        (buffer (make-array 8192 :element-type '(unsigned-byte 8)))
        (done nil))
    (loop until done
          for n = (read-sequence buffer stream)
          do (when (zerop n) (return))
             (loop for i below n
                   do (vector-push-extend (aref buffer i) pending))
             (loop
               (multiple-value-bind (frame next)
                   (cl-websocket-codec:parse-frame pending)
                 (unless frame (return))
                 (let ((payload (cl-websocket-codec:ws-frame-payload frame))
                       (opcode (cl-websocket-codec:ws-frame-opcode frame)))
                   (case opcode
                     (1                              ; text
                      (write-sequence
                       (cl-websocket-codec:make-frame 1 payload) stream))
                     (8                              ; close
                      (write-sequence
                       (cl-websocket-codec:make-frame 8 payload) stream)
                      (setf done t))
                     (9                              ; ping
                      (write-sequence
                       (cl-websocket-codec:make-frame 10 payload) stream))))
                 (finish-output stream)
                 (let ((rest (make-array (- (length pending) next)
                                         :element-type '(unsigned-byte 8)
                                         :adjustable t :fill-pointer t)))
                   (replace rest pending :start2 next)
                   (setf pending rest)))))))

(defun serve-client (socket)
  (let ((stream (usocket:socket-stream socket)))
    (let ((request (read-http-headers stream)))
      (websocket-handshake stream request)
      (echo-frames stream))))

(defun main ()
  (let* ((port (or (ignore-errors
                     (parse-integer (or (uiop:getenv "PORT") "")))
                   8081))
         (server (usocket:socket-listen
                  "127.0.0.1" port
                  :element-type '(unsigned-byte 8)
                  :reuse-address t)))
    (format t "WebSocket echo on ws://127.0.0.1:~D/~%" port)
    (unwind-protect
         (loop
           (let ((client (usocket:socket-accept server)))
             (unwind-protect
                  (handler-case
                      (serve-client client)
                    (error (condition)
                      (format *error-output* "connection error: ~A~%"
                              condition)))
               (usocket:socket-close client))))
      (usocket:socket-close server))))

(main)
