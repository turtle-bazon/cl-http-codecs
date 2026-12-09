;;;; http1-client.lisp - one HTTP/1.1 request over usocket.

#-quicklisp
(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(ql:quickload '(:cl-http1-codec :usocket))

(defun send-octets (socket octets)
  "Send all of OCTETS on SOCKET."
  (let ((offset 0)
        (length (length octets)))
    (loop while (< offset length)
          do (incf offset
                   (usocket:socket-send socket octets (- length offset)
                                        :offset offset)))))

(defun read-all (socket)
  "Read octets until the peer closes the connection."
  (let ((out (make-array 0 :element-type '(unsigned-byte 8)
                           :adjustable t :fill-pointer 0))
        (buffer (make-array 8192 :element-type '(unsigned-byte 8))))
    (loop
      (multiple-value-bind (data count)
          (usocket:socket-receive socket buffer (length buffer)
                                  :element-type '(unsigned-byte 8))
        (when (zerop count)
          (return out))
        (loop for i below count
              do (vector-push-extend (aref data i) out))))))

(defun main ()
  (let* ((host (or (uiop:getenv "HOST") "127.0.0.1"))
         (port (or (ignore-errors
                     (parse-integer (or (uiop:getenv "PORT") "")))
                   8080))
         (socket (usocket:socket-connect host port)))
    (unwind-protect
         (progn
           (send-octets
            socket
            (cl-http1-codec:serialize-http-request
             (cl-http1-codec:%make-http-request
              :method "GET"
              :uri "/"
              :headers '(("host" . "localhost")
                         ("connection" . "close")))))
           (let ((response
                   (cl-http1-codec:parse-http-response (read-all socket))))
             (format t "status: ~D ~A~%"
                     (cl-http1-codec:http-response-status response)
                     (or (cl-http1-codec:http-response-reason response) ""))
             (format t "~A~%"
                     (map 'string #'code-char
                          (or (cl-http1-codec:http-message-body response)
                              #())))))
      (usocket:socket-close socket))))

(main)
