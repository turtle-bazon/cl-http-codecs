;;;; http1.lisp - HTTP/1 parser benchmark.

#-quicklisp
(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(ql:quickload :cl-http1-codec)

(defpackage #:cl-http1-codec-bench
  (:use #:cl)
  (:export #:run))

(in-package #:cl-http1-codec-bench)

;;; ---------------------------------------------------------------------------
;;; Corpus

(defun octets (string)
  (map '(simple-array (unsigned-byte 8) (*)) #'char-code string))

(defun body-octets (count)
  (let ((out (make-array count :element-type '(unsigned-byte 8))))
    (dotimes (i count out)
      (setf (aref out i) (mod (+ 33 i) 256)))))

(defun corpus ()
  (let ((crlf (format nil "~C~C" #\Return #\Linefeed)))
    (flet ((request (name text)
             (list name :request (octets
                                  (format nil "~A~A~A" text crlf crlf)))))
      (list
       (request "get"
                (format nil "GET /hello HTTP/1.1~AHost: example.com~AUser-Agent: bench~AAccept: */*"
                        crlf crlf crlf))
       (let* ((body (body-octets 128))
              (head (octets
                     (format nil
                             "POST /upload HTTP/1.1~AHost: example.com~AContent-Type: application/octet-stream~AContent-Length: ~D~A~A"
                             crlf crlf crlf (length body) crlf crlf))))
         (list "post" :request (concatenate '(vector (unsigned-byte 8)) head body)))
       (let* ((body (body-octets 128))
              (chunks (loop for start from 0 below (length body) by 32
                            collect (subseq body start (min (length body) (+ start 32)))))
              (parts (list (octets
                            (format nil
                                    "POST /chunked HTTP/1.1~AHost: example.com~ATransfer-Encoding: chunked~A~A"
                                    crlf crlf crlf crlf)))))
         (dolist (chunk chunks)
           (push (octets (format nil "~X~A" (length chunk) crlf)) parts)
           (push chunk parts)
           (push (octets crlf) parts))
         (push (octets (format nil "0~A~A" crlf crlf)) parts)
         (list "chunked" :request
               (apply #'concatenate '(vector (unsigned-byte 8)) (nreverse parts))))
       (let ((headers (with-output-to-string (out)
                        (loop for i below 24
                              do (format out "X-Bench-~D: value-~D~A" i i crlf)))))
         (list "many-headers" :request
               (octets
                (format nil "GET /headers HTTP/1.1~AHost: example.com~A~A~A"
                        crlf crlf headers crlf))))
       (let* ((body (body-octets 256))
              (head (octets
                     (format nil
                             "HTTP/1.1 200 OK~AContent-Type: application/octet-stream~AContent-Length: ~D~A~A"
                             crlf crlf (length body) crlf crlf))))
         (list "response" :response
               (concatenate '(vector (unsigned-byte 8)) head body)))))))

;;; ---------------------------------------------------------------------------
;;; Parsers

(defun append-octets (target source start end)
  (let* ((old (if target (length target) 0))
         (need (+ old (- end start))))
    (unless target
      (setf target (make-array 0 :element-type '(unsigned-byte 8)
                               :adjustable t :fill-pointer 0)))
    (when (> need (array-total-size target))
      (adjust-array target need))
    (setf (fill-pointer target) need)
    (replace target source :start1 old :start2 start :end2 end)
    target))

(defun codec-parser (kind &key collect)
  "Return (values feed done body-size body).  FEED parses one message."
  (let ((done 0)
        (body-size 0)
        (body (when collect
                (make-array 0 :element-type '(unsigned-byte 8)
                            :adjustable t :fill-pointer 0))))
    (values
     (lambda (octets)
       (multiple-value-bind (message consumed)
           (ecase kind
             (:request (cl-http1-codec:parse-http-request octets))
             (:response (cl-http1-codec:parse-http-response octets)))
         (unless (and message (plusp consumed))
           (error "codec did not parse a complete ~A" kind))
         (incf done)
         (let ((part (cl-http1-codec:http-message-body message)))
           (when part
             (incf body-size (length part))
             (when collect
               (setf body (append-octets body part 0 (length part))))))))
     (lambda () done)
     (lambda () body-size)
     (lambda () body))))

(defun stream-parser (kind &key collect)
  "Return (values feed done body-size body).  FEED parses one message."
  (let* ((done 0)
        (body-size 0)
        (body (when collect
                (make-array 0 :element-type '(unsigned-byte 8)
                            :adjustable t :fill-pointer 0)))
        (parser
          (cl-http1-codec:make-http1-parser
           :kind kind
           :on-body
           (lambda (data start end)
             (incf body-size (- end start))
             (when collect
               (setf body (append-octets body data start end))))
           :on-message-end
           (lambda (trailers)
             (declare (ignore trailers))
             (incf done)))))
    (values (lambda (octets) (cl-http1-codec:http1-parser-feed parser octets))
            (lambda () done)
            (lambda () body-size)
            (lambda () body))))

;;; ---------------------------------------------------------------------------
;;; Correctness check

(defun octets= (a b)
  (cond ((and (null a) (null b)) t)
        ((or (null a) (null b)) nil)
        ((/= (length a) (length b)) nil)
        (t (loop for i below (length a)
                 always (= (aref a i) (aref b i))))))

(defun check-corpus (name kind octets)
  (let (codec-body stream-body)
    (multiple-value-bind (feed done body-size body)
        (codec-parser kind :collect t)
      (declare (ignore body-size))
      (funcall feed octets)
      (unless (= 1 (funcall done))
        (error "~A: codec did not finish" name))
      (setf codec-body (funcall body)))
    (multiple-value-bind (feed done body-size body)
        (stream-parser kind :collect t)
      (declare (ignore body-size))
      (funcall feed octets)
      (unless (= 1 (funcall done))
        (error "~A: stream parser did not finish" name))
      (setf stream-body (funcall body)))
    (unless (octets= codec-body stream-body)
      (error "~A: body mismatch (codec ~D bytes, stream ~D bytes)"
             name (if codec-body (length codec-body) 0)
             (if stream-body (length stream-body) 0)))
    (when (eq kind :request)
      (let ((request (cl-http1-codec:parse-http-request octets)))
        (unless request
          (error "~A: request did not parse" name))))
    (when (eq kind :response)
      (let ((response (cl-http1-codec:parse-http-response octets)))
        (unless (= 200 (cl-http1-codec:http-response-status response))
          (error "~A: response status mismatch" name))))
    t))

;;; ---------------------------------------------------------------------------
;;; Measurement

(defun bytes-consed ()
  #+sbcl (sb-ext:get-bytes-consed)
  #-sbcl 0)

(defun full-gc ()
  #+sbcl (sb-ext:gc :full t)
  #-sbcl nil)

(defun measure (feed octets iterations)
  (full-gc)
  (let ((start (get-internal-real-time))
        (before (bytes-consed)))
    (dotimes (i iterations)
      (declare (ignore i))
      (funcall feed octets))
    (let* ((elapsed (/ (- (get-internal-real-time) start)
                       (float internal-time-units-per-second)))
           (allocated (- (bytes-consed) before)))
      (values elapsed allocated))))

(defun run-corpus (name kind octets iterations repetitions)
  (check-corpus name kind octets)
  (let ((results nil))
    (dolist (implementation '(:codec :stream))
      (let ((best nil))
        (dotimes (r repetitions)
          (declare (ignore r))
          (multiple-value-bind (warm-feed warm-done)
              (ecase implementation
                (:codec (codec-parser kind))
                (:stream (stream-parser kind)))
            (declare (ignore warm-done))
            (dotimes (i (min iterations 1000))
              (declare (ignore i))
              (funcall warm-feed octets)))
          (multiple-value-bind (feed done)
              (ecase implementation
                (:codec (codec-parser kind))
                (:stream (stream-parser kind)))
            (multiple-value-bind (seconds allocated)
                (measure feed octets iterations)
              (unless (= iterations (funcall done))
                (error "~A/~A parsed ~D of ~D messages"
                       name implementation (funcall done) iterations))
              (when (or (null best) (< seconds (first best)))
                (setf best (list seconds allocated))))))
        (push (list implementation (first best) (second best)) results)))
    (nreverse results)))

(defun run (&key (iterations 100000) (repetitions 3) output)
  "Run the corpus against the whole-message and streaming codec.

OUTPUT, when a pathname, receives a TSV file with the same rows."
  (format t "~&HTTP/1 parser benchmark: ~D iterations, best of ~D~%"
          iterations repetitions)
  (format t "~&~24A ~10A ~10A ~12A ~10A ~12A~%"
          "corpus" "parser" "seconds" "requests/s" "MB/s" "bytes/req")
  (let ((rows nil))
    (dolist (entry (corpus))
      (destructuring-bind (name kind octets) entry
        (dolist (result (run-corpus name kind octets iterations repetitions))
          (destructuring-bind (implementation seconds allocated) result
            (let* ((bytes (length octets))
                   (rate (/ iterations seconds))
                   (mbps (/ (* rate bytes) (* 1024.0 1024.0)))
                   (per-request (/ allocated iterations)))
              (push (list name implementation seconds rate mbps bytes per-request)
                    rows)
              (format t "~24A ~10A ~10,3F ~12,0F ~10,1F ~12,1F~%"
                      name implementation seconds rate mbps per-request))))))
    (let ((ordered (nreverse rows)))
      (when output
        (with-open-file (out output :direction :output
                             :if-exists :supersede
                             :if-does-not-exist :create)
          (format out "corpus~Cparser~Cseconds~Crequests_per_s~CMB_per_s~Cbytes~Cbytes_per_request~%"
                  #\Tab #\Tab #\Tab #\Tab #\Tab #\Tab)
          (dolist (row ordered)
            (destructuring-bind (name implementation seconds rate mbps bytes per-request)
                row
              (format out "~A~C~A~C~,6F~C~,2F~C~,2F~C~D~C~,2F~%"
                      name #\Tab implementation #\Tab seconds #\Tab rate #\Tab
                      mbps #\Tab bytes #\Tab per-request)))))
      ordered)))

(let ((output (uiop:getenv "CL_HTTP1_BENCH_OUT")))
  (cl-http1-codec-bench:run
   :output (pathname (if (and output (plusp (length output)))
                         output
                         "benchmarks/results.tsv"))))
