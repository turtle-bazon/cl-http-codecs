(in-package #:cl-http3-codec)

(defparameter *qpack-static-table*
  #(
    (":authority" "")
    (":path" "/")
    ("age" "0")
    ("content-disposition" "")
    ("content-length" "0")
    ("cookie" "")
    ("date" "")
    ("etag" "")
    ("if-modified-since" "")
    ("if-none-match" "")
    ("last-modified" "")
    ("link" "")
    ("location" "")
    ("referer" "")
    ("set-cookie" "")
    (":method" "CONNECT")
    (":method" "DELETE")
    (":method" "GET")
    (":method" "HEAD")
    (":method" "OPTIONS")
    (":method" "POST")
    (":method" "PUT")
    (":scheme" "http")
    (":scheme" "https")
    (":status" "103")
    (":status" "200")
    (":status" "304")
    (":status" "404")
    (":status" "503")
    ("accept" "*/*")
    ("accept" "application/dns-message")
    ("accept-encoding" "gzip, deflate, br")
    ("accept-ranges" "bytes")
    ("access-control-allow-headers" "cache-control")
    ("access-control-allow-headers" "content-type")
    ("access-control-allow-origin" "*")
    ("cache-control" "max-age=0")
    ("cache-control" "max-age=2592000")
    ("cache-control" "max-age=604800")
    ("cache-control" "no-cache")
    ("cache-control" "no-store")
    ("cache-control" "public, max-age=31536000")
    ("content-encoding" "br")
    ("content-encoding" "gzip")
    ("content-type" "application/dns-message")
    ("content-type" "application/javascript")
    ("content-type" "application/json")
    ("content-type" "application/x-www-form-urlencoded")
    ("content-type" "image/gif")
    ("content-type" "image/jpeg")
    ("content-type" "image/png")
    ("content-type" "text/css")
    ("content-type" "text/html; charset=utf-8")
    ("content-type" "text/plain")
    ("content-type" "text/plain;charset=utf-8")
    ("range" "bytes=0-")
    ("strict-transport-security" "max-age=31536000")
    ("strict-transport-security" "max-age=31536000; includesubdomains")
    ("strict-transport-security" "max-age=31536000; includesubdomains; preload")
    ("vary" "accept-encoding")
    ("vary" "origin")
    ("x-content-type-options" "nosniff")
    ("x-xss-protection" "1; mode=block")
    (":status" "100")
    (":status" "204")
    (":status" "206")
    (":status" "302")
    (":status" "400")
    (":status" "403")
    (":status" "421")
    (":status" "425")
    (":status" "500")
    ("accept-language" "")
    ("access-control-allow-credentials" "FALSE")
    ("access-control-allow-credentials" "TRUE")
    ("access-control-allow-headers" "*")
    ("access-control-allow-methods" "get")
    ("access-control-allow-methods" "get, post, options")
    ("access-control-allow-methods" "options")
    ("access-control-expose-headers" "content-length")
    ("access-control-request-headers" "content-type")
    ("access-control-request-method" "get")
    ("access-control-request-method" "post")
    ("alt-svc" "clear")
    ("authorization" "")
    ("content-security-policy" "script-src 'none'; object-src 'none'; base-uri 'none'")
    ("early-data" "1")
    ("expect-ct" "")
    ("forwarded" "")
    ("if-range" "")
    ("origin" "")
    ("purpose" "prefetch")
    ("server" "")
    ("timing-allow-origin" "*")
    ("upgrade-insecure-requests" "1")
    ("user-agent" "")
    ("x-forwarded-for" "")
    ("x-frame-options" "deny")
    ("x-frame-options" "sameorigin")))


(defparameter *qpack-static-entries*
  (map 'vector (lambda (entry)
                 (cons (elt entry 0) (elt entry 1)))
       *qpack-static-table*)
  "RFC 9204 Appendix A entries, already consed, indexed by position.")

(defparameter *qpack-static-exact*
  (let ((table (make-hash-table :test #'equal)))
    (loop for i from 0 below (length *qpack-static-table*)
          for entry = (aref *qpack-static-table* i)
          do (setf (gethash (cons (elt entry 0) (elt entry 1)) table) i))
    table)
  "Exact (NAME . VALUE) -> QPACK static index.")

(defparameter *qpack-static-names*
  (let ((table (make-hash-table :test #'equal)))
    (loop for i from 0 below (length *qpack-static-table*)
          for entry = (aref *qpack-static-table* i)
          do (unless (gethash (elt entry 0) table)
               (setf (gethash (elt entry 0) table) i)))
    table)
  "NAME -> first QPACK static index with that name.")

;;; ---- QPACK field sections (RFC 9204) -------------------------------------
;;; Static table only.  Dynamic-table references are rejected rather than
;;; silently decoded as the wrong field.

(defun %qpack-string-octets (string)
  (map '(simple-array (unsigned-byte 8) (*)) #'char-code string))

(defun qpack-static-table-entry (index)
  "INDEX is 0-based, as in RFC 9204 Appendix A."
  (when (and (>= index 0) (< index (length *qpack-static-table*)))
    (aref *qpack-static-entries* index)))

(defstruct (qpack-table (:constructor %make-qpack-table))
  (entries nil)                        ; (NAME . VALUE), oldest first
  (size 0)
  (capacity 0)
  (inserted 0))

(defun qpack-entry-size (name value)
  (+ 32 (length name) (length value)))

(defun qpack-table-oldest (table)
  (- (qpack-table-inserted table) (length (qpack-table-entries table))))

(defun qpack-table-get (table absolute)
  (let ((oldest (qpack-table-oldest table)))
    (when (and (>= absolute oldest) (< absolute (qpack-table-inserted table)))
      (nth (- absolute oldest) (qpack-table-entries table)))))

(defun qpack-table-evict-to (table limit)
  (loop while (and (qpack-table-entries table) (> (qpack-table-size table) limit))
        do (let ((entry (pop (qpack-table-entries table))))
             (decf (qpack-table-size table)
                   (qpack-entry-size (car entry) (cdr entry))))))

(defun qpack-table-add (table name value)
  (let ((size (qpack-entry-size name value)))
    (when (> size (qpack-table-capacity table))
      (error "QPACK entry of ~D octets, table capacity ~D"
             size (qpack-table-capacity table)))
    (qpack-table-evict-to table (- (qpack-table-capacity table) size))
    (setf (qpack-table-entries table)
          (nconc (qpack-table-entries table) (list (cons name value))))
    (incf (qpack-table-size table) size)
    (prog1 (qpack-table-inserted table)
      (incf (qpack-table-inserted table)))))

(defun qpack-table-resize (table capacity)
  (setf (qpack-table-capacity table) capacity)
  (qpack-table-evict-to table capacity))

(defun qpack-table-relative (table index)
  (qpack-table-get table (- (qpack-table-inserted table) 1 index)))

(defun qpack-table-find (table name value &key below)
  "Newest exact and name-only matches, with absolute indices under BELOW."
  (let ((entries (qpack-table-entries table))
        (oldest (qpack-table-oldest table))
        (exact nil)
        (by-name nil))
    (loop for i from (1- (length entries)) downto 0
          for absolute = (+ oldest i)
          when (or (null below) (< absolute below))
            do (let ((entry (nth i entries)))
                 (when (string= name (car entry))
                   (unless by-name (setf by-name absolute))
                   (when (string= value (cdr entry))
                     (setf exact absolute)
                     (return)))))
    (values exact by-name)))

(defstruct (qpack-encoder (:constructor %make-qpack-encoder))
  (huffman nil)
  (table (%make-qpack-table))
  (max-table-capacity 0)
  (known-received-count 0)
  (sections (make-hash-table))
  (instructions (make-array 0 :element-type '(unsigned-byte 8)
                              :adjustable t :fill-pointer 0))
  (input (make-array 0 :element-type '(unsigned-byte 8)
                       :adjustable t :fill-pointer 0)))

(defstruct (qpack-decoder (:constructor %make-qpack-decoder))
  (huffman nil)
  (table (%make-qpack-table))
  (max-table-capacity 0)
  (blocked-streams 0)
  (blocked (make-hash-table))
  (input (make-array 0 :element-type '(unsigned-byte 8)
                       :adjustable t :fill-pointer 0))
  (instructions (make-array 0 :element-type '(unsigned-byte 8)
                              :adjustable t :fill-pointer 0))
  (known-received-count 0))

(defun make-qpack-encoder (&key (huffman nil) (max-table-capacity 0))
  (let ((encoder (%make-qpack-encoder :huffman huffman
                                      :max-table-capacity max-table-capacity)))
    (when (plusp max-table-capacity)
      (qpack-table-resize (qpack-encoder-table encoder) max-table-capacity)
      (loop for b across (%qpack-encode-int max-table-capacity 5 #x20)
            do (vector-push-extend b (qpack-encoder-instructions encoder))))
    encoder))

(defun make-qpack-decoder (&key (max-table-capacity 0) (blocked-streams 0))
  (%make-qpack-decoder :max-table-capacity max-table-capacity
                       :blocked-streams blocked-streams))

;;; QPACK uses HPACK-style prefixed integers and strings (RFC 9204 4.1).

(defun %qpack-encode-int (value prefix-bits first-byte)
  (let* ((limit (1- (ash 1 prefix-bits)))
         (out (make-array 0 :element-type '(unsigned-byte 8)
                            :fill-pointer t :adjustable t)))
    (if (< value limit)
        (vector-push-extend (logior first-byte value) out)
        (progn
          (vector-push-extend (logior first-byte limit) out)
          (let ((rest (- value limit)))
            (loop while (>= rest 128)
                  do (vector-push-extend (logior #x80 (logand rest #x7F)) out)
                     (setf rest (ash rest -7)))
            (vector-push-extend rest out))))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

(defun %qpack-decode-int (octets pos end prefix-bits)
  "Decode a prefixed integer. Returns (values value next-pos) or NIL."
  (when (>= pos end)
    (return-from %qpack-decode-int (values nil nil)))
  (let* ((limit (1- (ash 1 prefix-bits)))
         (value (logand (aref octets pos) limit))
         (pos (1+ pos)))
    (if (< value limit)
        (values value pos)
        (let ((shift 0))
          (loop while (< pos end)
                for byte = (aref octets pos)
                do (incf pos)
                   (incf value (ash (logand byte #x7F) shift))
                   (incf shift 7)
                   (unless (logbitp 7 byte)
                     (return-from %qpack-decode-int (values value pos))))
          (values nil nil)))))

(defun %qpack-decode-string* (octets pos end huffman-bit prefix-bits)
  "Decode a string whose H bit and length prefix are given.
Returns (values string next-pos) or NIL when the input is cut off."
  (when (>= pos end)
    (return-from %qpack-decode-string* (values nil nil)))
  (let ((huffman (logbitp huffman-bit (aref octets pos))))
    (multiple-value-bind (length next) (%qpack-decode-int octets pos end prefix-bits)
      (when (null length)
        (return-from %qpack-decode-string* (values nil nil)))
      (let ((stop (+ next length)))
        (when (> stop end)
          (return-from %qpack-decode-string* (values nil nil)))
        (let* ((raw (subseq octets next stop))
               (decoded (if huffman (%qpack-huffman-decode raw) raw)))
          (values (map 'string #'code-char decoded) stop))))))

(defun %qpack-decode-string (octets pos end)
  "Decode a normal QPACK string (H bit 7, length prefix 7)."
  (%qpack-decode-string* octets pos end 7 7))

(defun qpack-static-index (name value)
  "Return the 0-based static index of an exact (NAME VALUE) match, or NIL."
  (gethash (cons name value) *qpack-static-exact*))

(defun qpack-static-name-index (name)
  "Return the 0-based static index of NAME, or NIL."
  (gethash name *qpack-static-names*))

(defparameter *qpack-sensitive-headers*
  '("authorization" "proxy-authorization" "cookie" "set-cookie")
  "Field names the encoder will not put in the dynamic table.")

(defun qpack-sensitive-header-p (name)
  (member name *qpack-sensitive-headers* :test #'string-equal))

(defun %qpack-append-int (buffer value prefix-bits flags)
  (let ((max (1- (ash 1 prefix-bits))))
    (if (< value max)
        (vector-push-extend (logior flags value) buffer)
        (progn
          (vector-push-extend (logior flags max) buffer)
          (let ((rest (- value max)))
            (loop while (>= rest 128)
                  do (vector-push-extend (logior #x80 (logand rest #x7F)) buffer)
                     (setf rest (ash rest -7)))
            (vector-push-extend rest buffer))))))

(defun %qpack-append-string (buffer string huffman)
  (let* ((raw (%qpack-string-octets string))
         (bytes (if huffman (%qpack-huffman-encode raw) raw)))
    (%qpack-append-int buffer (length bytes) 7 (if huffman #x80 0))
    (loop for b across bytes
          do (vector-push-extend b buffer))))

(defun %qpack-encoder-insert (encoder name value huffman)
  "Queue an Insert instruction and add NAME/VALUE to the encoder table."
  (let* ((table (qpack-encoder-table encoder))
         (capacity (qpack-table-capacity table))
         (size (qpack-entry-size name value)))
    (when (and (plusp capacity) (<= size capacity))
      (multiple-value-bind (exact by-name)
          (qpack-table-find table name value)
        (unless exact
          (let ((static-name (qpack-static-name-index name))
                (instructions (qpack-encoder-instructions encoder)))
            (cond
              (static-name
               (%qpack-append-int instructions static-name 6 #xC0))
              (by-name
               (%qpack-append-int instructions
                                  (- (qpack-table-inserted table) 1 by-name)
                                  6 #x80))
              (t
               (let* ((raw (%qpack-string-octets name))
                      (coded (if huffman (%qpack-huffman-encode raw) raw)))
                 (%qpack-append-int instructions
                                    (length coded) 5
                                    (logior #x40 (if huffman #x20 0)))
                 (loop for b across coded
                       do (vector-push-extend b instructions)))))
            (%qpack-append-string instructions value huffman)
            (qpack-table-add table name value)
            t))))))

(defun qpack-encode (encoder headers &key (stream-id 0))
  "Encode HEADERS as a QPACK field section.
Returns (values FIELD-SECTION ENCODER-STREAM-OCTETS).  With a zero-capacity
dynamic table this is static/literal only; with a positive capacity the
encoder inserts entries and references acknowledged ones."
  (let* ((table (qpack-encoder-table encoder))
         (huffman (qpack-encoder-huffman encoder))
         (base (qpack-table-inserted table))
         (known (qpack-encoder-known-received-count encoder))
         (body (make-array 0 :element-type '(unsigned-byte 8)
                             :fill-pointer t :adjustable t))
         (required 0)
         (to-insert nil))
    (labels ((emit-int (value bits flags)
               (%qpack-append-int body value bits flags))
             (emit-string (string)
               (%qpack-append-string body string huffman))
             (note (absolute)
               (setf required (max required (1+ absolute)))))
      (dolist (header headers)
        (let* ((name (car header))
               (value (cdr header))
               (sensitive (qpack-sensitive-header-p name))
               (static-exact (qpack-static-index name value))
               (static-name (qpack-static-name-index name)))
          (multiple-value-bind (dynamic-exact dynamic-name)
              (qpack-table-find table name value :below known)
            (cond
              ;; Indexed Field Line, static exact.
              ((and static-exact (not sensitive))
               (emit-int static-exact 6 #xC0))
              ;; Indexed Field Line, acknowledged dynamic exact.
              ((and dynamic-exact (not sensitive))
               (note dynamic-exact)
               (emit-int (- base 1 dynamic-exact) 6 #x80))
              ;; Literal With Name Reference, static or dynamic.
              ((or static-name dynamic-name)
               (let ((index (or static-name dynamic-name)))
                 (unless static-name (note dynamic-name))
                 (emit-int index 4
                           (logior (if static-name #x50 #x40)
                                   (if sensitive #x20 0)))
                 (emit-string value)))
              ;; Literal With Literal Name: 001 N H Name Length (3+).
              (t
               (let* ((raw (%qpack-string-octets name))
                      (coded (if huffman (%qpack-huffman-encode raw) raw)))
                 (emit-int (length coded) 3
                           (logior #x20
                                   (if sensitive #x10 0)
                                   (if huffman #x08 0)))
                 (loop for b across coded
                       do (vector-push-extend b body))
                 (emit-string value))))
            (unless (or sensitive static-exact)
              (push (cons name value) to-insert)))))
      ;; Inserts can evict entries this section references.  Only add new
      ;; entries when the section used no dynamic references; a section that
      ;; did use them must leave the table alone until the decoder has it.
      (when (zerop required)
        (dolist (entry (nreverse to-insert))
          (%qpack-encoder-insert encoder (car entry) (cdr entry) huffman)))
      (let ((section (make-array 0 :element-type '(unsigned-byte 8)
                                   :fill-pointer t :adjustable t)))
        (if (zerop required)
            (progn
              (vector-push-extend 0 section)
              (vector-push-extend 0 section))
            (let* ((max-entries
                     (floor (qpack-encoder-max-table-capacity encoder) 32))
                   (encoded (1+ (mod required (* 2 max-entries)))))
              (%qpack-append-int section encoded 8 0)
              (%qpack-append-int section (- base required) 7 0)
              (let ((sections (qpack-encoder-sections encoder)))
                (setf (gethash stream-id sections)
                      (append (gethash stream-id sections)
                              (list required))))))
        (loop for b across body
              do (vector-push-extend b section))
        (values section (qpack-encoder-take-instructions encoder))))))

(defun qpack-encoder-take-instructions (encoder)
  "Return queued encoder-stream octets and clear the queue."
  (let ((buffer (qpack-encoder-instructions encoder)))
    (prog1 (coerce buffer '(simple-array (unsigned-byte 8) (*)))
      (setf (fill-pointer buffer) 0))))

(defun %qpack-read-decoder-instruction (encoder octets pos end)
  (let ((first (aref octets pos))
        (sections (qpack-encoder-sections encoder)))
    (cond
      ;; Section Acknowledgment: 1 Stream ID (7+).
      ((logbitp 7 first)
       (multiple-value-bind (stream-id next) (%qpack-decode-int octets pos end 7)
         (when (null stream-id) (return-from %qpack-read-decoder-instruction nil))
         (let ((pending (gethash stream-id sections)))
           (when pending
             (setf (qpack-encoder-known-received-count encoder)
                   (max (qpack-encoder-known-received-count encoder)
                        (car pending)))
             (if (cdr pending)
                 (setf (gethash stream-id sections) (cdr pending))
                 (remhash stream-id sections))))
         next))
      ;; Stream Cancellation: 01 Stream ID (6+).
      ((logbitp 6 first)
       (multiple-value-bind (stream-id next) (%qpack-decode-int octets pos end 6)
         (when (null stream-id) (return-from %qpack-read-decoder-instruction nil))
         (remhash stream-id sections)
         next))
      ;; Insert Count Increment: 00 Increment (6+).
      (t
       (multiple-value-bind (increment next) (%qpack-decode-int octets pos end 6)
         (when (null increment) (return-from %qpack-read-decoder-instruction nil))
         (when (plusp increment)
           (setf (qpack-encoder-known-received-count encoder)
                 (min (qpack-table-inserted (qpack-encoder-table encoder))
                      (+ (qpack-encoder-known-received-count encoder)
                         increment))))
         next)))))

(defun qpack-encoder-receive (encoder octets &key (start 0) (end nil))
  "Process decoder-stream OCTETS from the peer."
  (let* ((end (or end (length octets)))
         (buffer (qpack-encoder-input encoder)))
    (loop for i from start below end
          do (vector-push-extend (aref octets i) buffer))
    (let ((pos 0)
          (limit (length buffer)))
      (loop while (< pos limit)
            for next = (%qpack-read-decoder-instruction encoder buffer pos limit)
            do (if next
                   (setf pos next)
                   (return)))
      (let ((remaining (- limit pos)))
        (replace buffer buffer :start2 pos)
        (setf (fill-pointer buffer) remaining)))
    encoder))

(defun qpack-required-insert-count (decoder encoded)
  "RFC 9204 4.5.1.1: recover the Required Insert Count from its encoded form."
  (if (zerop encoded)
      0
      (let* ((max-entries (floor (qpack-decoder-max-table-capacity decoder) 32))
             (full-range (* 2 max-entries)))
        (when (or (zerop full-range) (> encoded full-range))
          (error "QPACK encoded Required Insert Count ~D outside range ~D"
                 encoded full-range))
        (let* ((inserted (qpack-table-inserted (qpack-decoder-table decoder)))
               (max-value (+ inserted max-entries))
               (max-wrapped (* full-range (floor max-value full-range)))
               (required (+ max-wrapped encoded -1)))
          (when (> required max-value)
            (if (> required full-range)
                (decf required full-range)
                (error "QPACK Required Insert Count ~D is too large" required)))
          (when (zerop required)
            (error "QPACK Required Insert Count encoded as zero"))
          required))))

(defun qpack-dynamic-entry (table absolute required)
  (when (or (minusp absolute) (>= absolute required))
    (error "QPACK absolute index ~D outside Required Insert Count ~D"
           absolute required))
  (or (qpack-table-get table absolute)
      (error "QPACK dynamic entry ~D was evicted" absolute)))

(defun %qpack-read-encoder-instruction (decoder octets pos end)
  "Read one encoder-stream instruction. NIL when the input ends inside it."
  (let ((first (aref octets pos))
        (table (qpack-decoder-table decoder)))
    (cond
      ;; Insert With Name Reference: 1 T Index (6+).
      ((logbitp 7 first)
       (multiple-value-bind (index next) (%qpack-decode-int octets pos end 6)
         (when (null index) (return-from %qpack-read-encoder-instruction nil))
         (let ((name-entry
                 (if (logbitp 6 first)
                     (qpack-static-table-entry index)
                     (qpack-table-relative table index))))
           (unless name-entry
             (error "QPACK insert references missing name index ~D" index))
           (multiple-value-bind (value next2) (%qpack-decode-string octets next end)
             (when (null value) (return-from %qpack-read-encoder-instruction nil))
             (qpack-table-add table (car name-entry) value)
             next2))))
      ;; Insert With Literal Name: 01 H Name Length (6+), then value.
      ((logbitp 6 first)
       (multiple-value-bind (name next) (%qpack-decode-string* octets pos end 5 5)
         (when (null name) (return-from %qpack-read-encoder-instruction nil))
         (multiple-value-bind (value next2) (%qpack-decode-string octets next end)
           (when (null value) (return-from %qpack-read-encoder-instruction nil))
           (qpack-table-add table name value)
           next2)))
      ;; Set Dynamic Table Capacity: 001 Capacity (5+).
      ((logbitp 5 first)
       (multiple-value-bind (capacity next) (%qpack-decode-int octets pos end 5)
         (when (null capacity) (return-from %qpack-read-encoder-instruction nil))
         (when (> capacity (qpack-decoder-max-table-capacity decoder))
           (error "QPACK table capacity ~D above maximum ~D"
                  capacity (qpack-decoder-max-table-capacity decoder)))
         (qpack-table-resize table capacity)
         next))
      ;; Duplicate: 000 Index (5+).
      (t
       (multiple-value-bind (index next) (%qpack-decode-int octets pos end 5)
         (when (null index) (return-from %qpack-read-encoder-instruction nil))
         (let ((entry (qpack-table-relative table index)))
           (unless entry
             (error "QPACK duplicate references missing index ~D" index))
           (qpack-table-add table (car entry) (cdr entry))
           next))))))

(defun qpack-decoder-receive (decoder octets &key (start 0) (end nil))
  "Process encoder-stream OCTETS. Returns the stream ids that unblocked."
  (let* ((end (or end (length octets)))
         (buffer (qpack-decoder-input decoder)))
    (loop for i from start below end
          do (vector-push-extend (aref octets i) buffer))
    (let ((pos 0)
          (limit (length buffer)))
      (loop while (< pos limit)
            for next = (%qpack-read-encoder-instruction decoder buffer pos limit)
            do (if next
                   (setf pos next)
                   (return)))
      (let ((remaining (- limit pos)))
        (replace buffer buffer :start2 pos)
        (setf (fill-pointer buffer) remaining)))
    (loop for stream-id being the hash-keys of (qpack-decoder-blocked decoder)
          using (hash-value required)
          when (<= required (qpack-table-inserted (qpack-decoder-table decoder)))
            collect stream-id)))

(defun qpack-decoder-cancel-stream (decoder stream-id)
  "Forget a blocked section and queue a Stream Cancellation."
  (remhash stream-id (qpack-decoder-blocked decoder))
  (when (plusp (qpack-decoder-max-table-capacity decoder))
    (loop for b across (%qpack-encode-int stream-id 6 #x40)
          do (vector-push-extend b (qpack-decoder-instructions decoder))))
  decoder)

(defun qpack-decoder-take-instructions (decoder)
  "Return queued decoder-stream octets and clear the queue."
  (let* ((table (qpack-decoder-table decoder))
         (buffer (qpack-decoder-instructions decoder))
         (increment (- (qpack-table-inserted table)
                       (qpack-decoder-known-received-count decoder))))
    (when (plusp increment)
      (loop for b across (%qpack-encode-int increment 6 0)
            do (vector-push-extend b buffer))
      (setf (qpack-decoder-known-received-count decoder)
            (qpack-table-inserted table)))
    (prog1 (coerce buffer '(simple-array (unsigned-byte 8) (*)))
      (setf (fill-pointer buffer) 0))))

(defun qpack-decode (decoder octets &key (start 0) (end nil) (stream-id 0))
  "Decode a QPACK field section into (NAME . VALUE) pairs.
Returns (values FIELDS NIL), or (values NIL :BLOCKED) when the section
references entries not yet delivered on the encoder stream."
  (let* ((end (or end (length octets)))
         (pos start)
         (result nil)
         (required 0)
         (base 0)
         (table (qpack-decoder-table decoder)))
    (multiple-value-bind (encoded next) (%qpack-decode-int octets pos end 8)
      (when (null encoded)
        (return-from qpack-decode (values nil nil)))
      (setf required (qpack-required-insert-count decoder encoded)
            pos next))
    (let ((sign (and (< pos end) (logbitp 7 (aref octets pos)))))
      (multiple-value-bind (delta next) (%qpack-decode-int octets pos end 7)
        (when (null delta)
          (return-from qpack-decode (values nil nil)))
        (when (and sign (<= required delta))
          (error "QPACK negative Delta Base"))
        (setf base (if sign (- required delta 1) (+ required delta))
              pos next)))
    (when (> required (qpack-table-inserted table))
      (let ((blocked (qpack-decoder-blocked decoder)))
        (unless (or (gethash stream-id blocked)
                    (< (hash-table-count blocked)
                       (qpack-decoder-blocked-streams decoder)))
          (error "QPACK more blocked streams than SETTINGS allows"))
        (setf (gethash stream-id blocked) required)
        (return-from qpack-decode (values nil :blocked))))
    (remhash stream-id (qpack-decoder-blocked decoder))
    (loop while (< pos end) do
      (let ((first (aref octets pos)))
        (cond
          ;; Indexed Field Line: 1 T Index (6+).
          ((logbitp 7 first)
           (let ((static (logbitp 6 first)))
             (multiple-value-bind (index next) (%qpack-decode-int octets pos end 6)
               (when (null index) (return))
               (let ((entry (if static
                                (qpack-static-table-entry index)
                                (qpack-dynamic-entry table
                                                     (- base 1 index)
                                                     required))))
                 (unless entry (error "QPACK indexed field out of range"))
                 (push entry result))
               (setf pos next))))
          ;; Literal With Name Reference: 01 N T Index (4+).
          ((= (logand first #xC0) #x40)
           (let ((static (logbitp 4 first)))
             (multiple-value-bind (index next) (%qpack-decode-int octets pos end 4)
               (when (null index) (return))
               (let ((name-entry (if static
                                     (qpack-static-table-entry index)
                                     (qpack-dynamic-entry table
                                                          (- base 1 index)
                                                          required))))
                 (unless name-entry (error "QPACK name reference out of range"))
                 (multiple-value-bind (value next2) (%qpack-decode-string octets next end)
                   (when (null value) (return))
                   (push (cons (car name-entry) value) result)
                   (setf pos next2))))))
          ;; Literal With Literal Name: 001 N H Name Length (3+).
          ((= (logand first #xE0) #x20)
           (let ((huffman (logbitp 3 first)))
             (multiple-value-bind (name-length next) (%qpack-decode-int octets pos end 3)
               (when (null name-length) (return))
               (let ((name-end (+ next name-length)))
                 (when (> name-end end) (return))
                 (let* ((raw-name (subseq octets next name-end))
                        (name-bytes (if huffman
                                        (%qpack-huffman-decode raw-name)
                                        raw-name))
                        (name (map 'string #'code-char name-bytes)))
                   (multiple-value-bind (value next2) (%qpack-decode-string octets name-end end)
                     (when (null value) (return))
                     (push (cons name value) result)
                     (setf pos next2)))))))
          ;; Indexed With Post-Base Index: 0001 Index (4+).
          ((= (logand first #xF0) #x10)
           (multiple-value-bind (index next) (%qpack-decode-int octets pos end 4)
             (when (null index) (return))
             (push (qpack-dynamic-entry table (+ base index) required) result)
             (setf pos next)))
          ;; Literal With Post-Base Name Reference: 0000 N Index (3+).
          ((= (logand first #xF0) #x00)
           (multiple-value-bind (index next) (%qpack-decode-int octets pos end 3)
             (when (null index) (return))
             (let ((name-entry (qpack-dynamic-entry table (+ base index) required)))
               (multiple-value-bind (value next2) (%qpack-decode-string octets next end)
                 (when (null value) (return))
                 (push (cons (car name-entry) value) result)
                 (setf pos next2)))))
          (t
           (error "QPACK unknown field line 0x~2,'0X" first)))))
    (when (plusp required)
      (loop for b across (%qpack-encode-int stream-id 7 #x80)
            do (vector-push-extend b (qpack-decoder-instructions decoder)))
      (setf (qpack-decoder-known-received-count decoder)
            (max (qpack-decoder-known-received-count decoder) required)))
    (values (nreverse result) nil)))
