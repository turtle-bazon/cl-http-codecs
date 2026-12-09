;;;; websocket-echo.lisp - RFC 6455 echo over usocket.

#-quicklisp
(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(ql:quickload '(:cl-websocket-codec :usocket))

(defun string-octets (string)
  (map '(simple-array (unsigned-byte 8) (*)) #'char-code string))

(defun send-octets (socket octets)
  "Send all of OCTETS on SOCKET."
  (let ((offset 0)
        (length (length octets)))
    (loop while (< offset length)
          do (incf offset
                   (usocket:socket-send socket octets (- length offset)
                                        :offset offset)))))

(defun read-http-headers (socket)
  "Read through the blank line that ends an HTTP request head.
Returns (values HEADERS REMAINING); REMAINING holds any frame bytes that
arrived in the same read."
  (let ((pending (make-array 0 :element-type '(unsigned-byte 8)
                               :adjustable t :fill-pointer 0))
        (buffer (make-array 4096 :element-type '(unsigned-byte 8))))
    (loop
      (multiple-value-bind (data count)
          (usocket:socket-receive socket buffer (length buffer)
                                  :element-type '(unsigned-byte 8))
        (when (zerop count)
          (error "connection closed during the HTTP handshake"))
        (loop for i below count
              do (vector-push-extend (aref data i) pending))
        (let ((end (search #(13 10 13 10) pending :test #'=)))
          (when end
            (let ((header-end (+ end 4)))
              (return
                (values
                 (coerce (subseq pending 0 header-end)
                         '(simple-array (unsigned-byte 8) (*)))
                 (coerce (subseq pending header-end)
                         '(simple-array (unsigned-byte 8) (*))))))))))))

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

(defun websocket-handshake (socket request-octets)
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
      (send-octets socket (string-octets response)))))

(defun make-pending (&optional (initial #()))
  (let ((pending (make-array 0 :element-type '(unsigned-byte 8)
                               :adjustable t :fill-pointer 0)))
    (loop for byte across initial
          do (vector-push-extend byte pending))
    pending))

(defun consume-prefix (pending count)
  (let ((rest (make-array (- (length pending) count)
                          :element-type '(unsigned-byte 8)
                          :adjustable t :fill-pointer 0)))
    (loop for i from count below (length pending)
          do (vector-push-extend (aref pending i) rest))
    rest))

(defun echo-frames (socket &optional (initial-pending #()))
  (let ((pending (make-pending initial-pending))
        (buffer (make-array 8192 :element-type '(unsigned-byte 8)))
        (done nil))
    (loop until done
          do (multiple-value-bind (data count)
                 (usocket:socket-receive socket buffer (length buffer)
                                         :element-type '(unsigned-byte 8))
               (when (zerop count)
                 (return))
               (loop for i below count
                     do (vector-push-extend (aref data i) pending))
               (loop
                 (multiple-value-bind (frame next)
                     (cl-websocket-codec:parse-frame pending)
                   (unless frame
                     (return))
                   (let ((payload (cl-websocket-codec:ws-frame-payload frame))
                         (opcode (cl-websocket-codec:ws-frame-opcode frame)))
                     (case opcode
                       (1                       ; text
                        (send-octets
                         socket (cl-websocket-codec:make-frame 1 payload)))
                       (8                       ; close
                        (send-octets
                         socket (cl-websocket-codec:make-frame 8 payload))
                        (setf done t))
                       (9                       ; ping
                        (send-octets
                         socket (cl-websocket-codec:make-frame 10 payload)))))
                   (setf pending (consume-prefix pending next))
                   (when done
                     (return))))))))

(defun serve-client (socket)
  (multiple-value-bind (request remaining)
      (read-http-headers socket)
    (websocket-handshake socket request)
    (echo-frames socket remaining)))

(defun main ()
  (let* ((port (or (ignore-errors
                     (parse-integer (or (uiop:getenv "PORT") "")))
                   8081))
         (server (usocket:socket-listen
                  "127.0.0.1" port
                  :reuse-address t)))
    (format t "WebSocket echo on ws://127.0.0.1:~D/~%" port)
    (finish-output)
    (unwind-protect
         (loop
           (let ((client (usocket:socket-accept server)))
             (unwind-protect
                  (handler-case
                      (serve-client client)
                    (error (condition)
                      (format *error-output* "connection error: ~A~%"
                              condition)
                      (finish-output *error-output*)))
               (usocket:socket-close client))))
      (usocket:socket-close server))))

(main)
