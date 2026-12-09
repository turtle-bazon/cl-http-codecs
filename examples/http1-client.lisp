;;;; http1-client.lisp - one HTTP/1.1 request over usocket.

#-quicklisp
(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(ql:quickload '(:cl-http1-codec :usocket))

(defun read-all (stream)
  (let ((out (make-array 0 :element-type '(unsigned-byte 8)
                           :adjustable t :fill-pointer 0))
        (buffer (make-array 8192 :element-type '(unsigned-byte 8))))
    (loop for n = (read-sequence buffer stream)
          while (plusp n)
          do (loop for i below n
                   do (vector-push-extend (aref buffer i) out)))
    out))

(defun main ()
  (let* ((host (or (uiop:getenv "HOST") "127.0.0.1"))
         (port (or (ignore-errors
                     (parse-integer (or (uiop:getenv "PORT") "")))
                   8080))
         (socket (usocket:socket-connect
                  host port :element-type '(unsigned-byte 8)))
         (stream (usocket:socket-stream socket)))
    (unwind-protect
         (progn
           (write-sequence
            (cl-http1-codec:serialize-http-request
             (cl-http1-codec:%make-http-request
              :method "GET"
              :uri "/"
              :headers '(("host" . "localhost")
                         ("connection" . "close"))))
            stream)
           (finish-output stream)
           (let ((response
                   (cl-http1-codec:parse-http-response (read-all stream))))
             (format t "status: ~D ~A~%"
                     (cl-http1-codec:http-response-status response)
                     (or (cl-http1-codec:http-response-reason response) ""))
             (format t "~A~%"
                     (map 'string #'code-char
                          (or (cl-http1-codec:http-message-body response) #())))))
      (usocket:socket-close socket))))

(main)
