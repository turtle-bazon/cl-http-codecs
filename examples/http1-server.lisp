;;;; http1-server.lisp - a tiny HTTP/1.1 server over usocket.

#-quicklisp
(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(ql:quickload '(:cl-http1-codec :usocket))

(defun string-octets (string)
  (map '(simple-array (unsigned-byte 8) (*)) #'char-code string))

(defun send-hello (stream)
  (let* ((body (string-octets "hello from cl-http1-codec"))
         (response
           (cl-http1-codec:serialize-http-response
            (cl-http1-codec:%make-http-response
             :status 200
             :reason "OK"
             :headers '(("content-type" . "text/plain")
                        ("connection" . "close"))
             :body body))))
    (write-sequence response stream)
    (finish-output stream)))

(defun serve-client (socket)
  (let ((stream (usocket:socket-stream socket))
        (buffer (make-array 8192 :element-type '(unsigned-byte 8)))
        (done nil))
    (let ((parser
            (cl-http1-codec:make-http1-parser
             :kind :request
             :on-request-line
             (lambda (method target major minor)
               (format t "~A ~A HTTP/~D.~D~%"
                       method target major minor))
             :on-message-end
             (lambda (trailers)
               (declare (ignore trailers))
               (send-hello stream)
               (setf done t))
             :on-error
             (lambda (condition)
               (format *error-output* "parse error: ~A~%" condition)
               (setf done t)))))
      (loop until done
            for n = (read-sequence buffer stream)
            do (when (zerop n) (return))
               (cl-http1-codec:http1-parser-feed parser buffer :end n)))))

(defun main ()
  (let* ((port (or (ignore-errors
                     (parse-integer (or (uiop:getenv "PORT") "")))
                   8080))
         (server (usocket:socket-listen
                  "127.0.0.1" port
                  :element-type '(unsigned-byte 8)
                  :reuse-address t)))
    (format t "listening on http://127.0.0.1:~D/~%" port)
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
