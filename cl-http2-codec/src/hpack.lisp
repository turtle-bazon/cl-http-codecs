(in-package #:cl-http2-codec)

;;; ---- HPACK (RFC 7541) without Huffman (identity encoding) ----
;;; Huffman is optional in HPACK; identity encoding (H=0) is valid.

;;; ---- Static table (61 entries, 1-indexed, RFC 7541) ----

(defparameter *hpack-static-table*
  #((":authority" "")
    (":method" "GET")
    (":method" "POST")
    (":path" "/")
    (":path" "/index.html")
    (":scheme" "http")
    (":scheme" "https")
    (":status" "200")
    (":status" "204")
    (":status" "206")
    (":status" "304")
    (":status" "400")
    (":status" "404")
    (":status" "500")
    ("accept-charset" "")
    ("accept-encoding" "gzip, deflate")
    ("accept-language" "")
    ("accept-ranges" "bytes")
    ("accept" "")
    ("access-control-allow-origin" "")
    ("age" "")
    ("allow" "")
    ("authorization" "")
    ("cache-control" "")
    ("content-disposition" "")
    ("content-encoding" "")
    ("content-language" "")
    ("content-length" "")
    ("content-location" "")
    ("content-range" "")
    ("content-type" "")
    ("cookie" "")
    ("date" "")
    ("etag" "")
    ("expect" "")
    ("expires" "")
    ("from" "")
    ("host" "")
    ("if-match" "")
    ("if-modified-since" "")
    ("if-none-match" "")
    ("if-range" "")
    ("if-unmodified-since" "")
    ("last-modified" "")
    ("link" "")
    ("location" "")
    ("max-forwards" "")
    ("proxy-authenticate" "")
    ("proxy-authorization" "")
    ("range" "")
    ("referer" "")
    ("refresh" "")
    ("retry-after" "")
    ("server" "")
    ("set-cookie" "")
    ("strict-transport-security" "")
    ("transfer-encoding" "")
    ("user-agent" "")
    ("vary" "")
    ("via" "")
    ("www-authenticate" "")))

(defparameter *hpack-static-entries*
  (map 'vector (lambda (entry)
                 (cons (elt entry 0) (elt entry 1)))
       *hpack-static-table*)
  "RFC 7541 Appendix A entries, already consed, indexed by position.")

(defparameter *hpack-static-exact*
  (let ((table (make-hash-table :test #'equal)))
    (loop for i from 0 below 61
          for entry = (aref *hpack-static-table* i)
          do (setf (gethash (cons (elt entry 0) (elt entry 1)) table)
                   (1+ i)))
    table)
  "Exact (NAME . VALUE) -> HPACK static index.")

(defparameter *hpack-static-names*
  (let ((table (make-hash-table :test #'equal)))
    (loop for i from 0 below 61
          for entry = (aref *hpack-static-table* i)
          do (unless (gethash (elt entry 0) table)
               (setf (gethash (elt entry 0) table) (1+ i))))
    table)
  "NAME -> first HPACK static index with that name.")

(defun static-table-entry (index)
  "INDEX is 1-based. Returns (name . value) or NIL."
  (when (and (>= index 1) (<= index 61))
    (aref *hpack-static-entries* (1- index))))

;;; ---- Integer encoding (RFC 7541 5.1) ----

(defun hpack-encode-integer (value prefix-bits &optional (stream nil))
  "Encode VALUE with PREFIX-BITS (1-8). Returns octet vector, or writes to STREAM."
  (let ((limit (1- (ash 1 prefix-bits)))
        (result (make-array 0 :element-type '(unsigned-byte 8) :fill-pointer t :adjustable t)))
    (if (< value limit)
        (vector-push-extend value result)
        (progn
          (vector-push-extend limit result)
          (let ((v (- value limit)))
            (loop
              (if (< v 128)
                  (progn (vector-push-extend v result) (return))
                  (progn (vector-push-extend (logior 128 (logand v 127)) result)
                         (setf v (ash v -7))))))))
    (if stream
        (progn (loop for b across result do (write-byte b stream)) result)
        (coerce result '(simple-array (unsigned-byte 8) (*))))))

(defun hpack-decode-integer (octets prefix-bits &key (start 0) (end nil))
  "Decode an integer from OCTETS starting at START. Returns (values value consumed)."
  (let* ((end (or end (length octets)))
         (limit (1- (ash 1 prefix-bits)))
         (first (aref octets start))
         (masked (logand first limit))
         (pos (1+ start)))
    (if (< masked limit)
        (values masked 1)
        (let ((result 0) (shift 0))
          (loop
            (when (>= pos end) (return (values nil (- pos start))))
            (let ((b (aref octets pos)))
              (incf pos)
              (setf result (+ result (* (logand b 127) (ash 1 shift)))
                    shift (+ shift 7))
              (when (zerop (logand b 128)) (return))))
          (values (+ limit result) (- pos start))))))

;;; ---- String encoding (identity, H=0) ----

(defun hpack-encode-string (str &optional (stream nil))
  "Encode a string (identity, no Huffman). Returns octet vector or writes to STREAM."
  (let* ((octets (if (stringp str)
                     (map '(simple-array (unsigned-byte 8) (*)) #'char-code str)
                     str))
         (len (length octets))
         (result (make-array 0 :element-type '(unsigned-byte 8) :fill-pointer t :adjustable t)))
    ;; H=0 (identity), encode length with 7-bit prefix
    (let ((len-bytes (hpack-encode-integer len 7)))
      (setf (aref len-bytes 0) (logand (aref len-bytes 0) #x7F)) ; clear H bit
      (loop for b across len-bytes do (vector-push-extend b result)))
    (loop for b across octets do (vector-push-extend b result))
    (if stream
        (progn (loop for b across result do (write-byte b stream)) result)
        (coerce result '(simple-array (unsigned-byte 8) (*))))))

(defun hpack-decode-string (octets &key (start 0) (end nil))
  "Decode a string. Returns (values string consumed huffman-p)."
  (let* ((end (or end (length octets)))
         (first (aref octets start))
         (huffman-p (logbitp 7 first)))
    (multiple-value-bind (len consumed-len)
        (hpack-decode-integer octets 7 :start start :end end)
      (when (null len) (return-from hpack-decode-string (values nil 0 nil)))
      (let* ((str-start (+ start consumed-len))
             (str-end (+ str-start len)))
        (when (> str-end end) (return-from hpack-decode-string (values nil 0 huffman-p)))
        (let ((decoded (if huffman-p
                           (hpack-huffman-decode (subseq octets str-start str-end))
                           (subseq octets str-start str-end))))
          (values (map 'string #'code-char decoded)
                  (+ consumed-len len)
                  huffman-p))))))

;;; ---- Dynamic table ----

(defstruct (hpack-dynamic-table (:constructor %make-hpack-dynamic-table))
  (entries nil)          ; list of (name . value) conses, newest first
  (size 0 :type (integer 0 *))
  (max-size 4096 :type (integer 0 *)))

(defun make-hpack-dynamic-table (&key (max-size 4096))
  (%make-hpack-dynamic-table :max-size max-size))

(defun dynamic-table-size-of-entry (name value)
  "Size of an entry per RFC 7541 4.1: 32 + len(name) + len(value)."
  (+ 32 (length name) (length value)))

(defun dynamic-table-add (table name value)
  "Add an entry to the dynamic table, evicting old entries as needed."
  (let ((entry-size (dynamic-table-size-of-entry name value)))
    ;; If entry is too large for the table, evict everything
    (when (> entry-size (hpack-dynamic-table-max-size table))
      (setf (hpack-dynamic-table-entries table) nil
            (hpack-dynamic-table-size table) 0)
      (return-from dynamic-table-add nil))
    ;; Evict old entries
    (loop while (and (hpack-dynamic-table-entries table)
                     (> (+ (hpack-dynamic-table-size table) entry-size)
                        (hpack-dynamic-table-max-size table)))
          do (let ((old (car (last (hpack-dynamic-table-entries table)))))
               (setf (hpack-dynamic-table-entries table)
                     (butlast (hpack-dynamic-table-entries table))
                     (hpack-dynamic-table-size table)
                     (- (hpack-dynamic-table-size table)
                        (dynamic-table-size-of-entry (car old) (cdr old))))))
    ;; Add new entry
    (push (cons name value) (hpack-dynamic-table-entries table))
    (incf (hpack-dynamic-table-size table) entry-size)))

(defun dynamic-table-get (table index)
  "Get entry by dynamic index (1-based from end of static table). Returns (name . value) or NIL."
  (let ((entries (hpack-dynamic-table-entries table)))
    (when (and (>= index 1) (<= index (length entries)))
      (nth (1- index) entries))))

(defun dynamic-table-update-max-size (table new-max)
  (setf (hpack-dynamic-table-max-size table) new-max)
  ;; Evict if needed
  (loop while (and (hpack-dynamic-table-entries table)
                   (> (hpack-dynamic-table-size table) new-max))
        do (let ((old (car (last (hpack-dynamic-table-entries table)))))
             (setf (hpack-dynamic-table-entries table)
                   (butlast (hpack-dynamic-table-entries table))
                   (hpack-dynamic-table-size table)
                   (- (hpack-dynamic-table-size table)
                      (dynamic-table-size-of-entry (car old) (cdr old)))))))

;;; ---- HPACK encoder/decoder state ----

(defstruct (hpack-encoder (:constructor %make-hpack-encoder))
  (dynamic-table (make-hpack-dynamic-table) :type hpack-dynamic-table)
  (huffman nil)  ; Huffman not implemented (identity only)
  ;; RFC 7541 4.2: the peer's decoder always starts with a 4096-octet table.
  ;; SETTINGS_HEADER_TABLE_SIZE only grants permission to use a larger table;
  ;; it does not move the decoder's table, which changes only when we send a
  ;; Dynamic Table Size Update. SIGNALED-MAX-SIZE is the size the peer
  ;; currently believes, and PENDING-MIN-SIZE is the smallest size this
  ;; encoder has used since the last header block.
  (signaled-max-size 4096 :type (integer 0 *))
  (pending-min-size 4096 :type (integer 0 *)))

(defstruct (hpack-decoder (:constructor %make-hpack-decoder))
  (dynamic-table (make-hpack-dynamic-table) :type hpack-dynamic-table))

(defun make-hpack-encoder (&key (max-dynamic-table-size 4096) (huffman nil))
  (let ((encoder
          (%make-hpack-encoder
           :dynamic-table (make-hpack-dynamic-table :max-size max-dynamic-table-size)
           :huffman huffman)))
    (setf (hpack-encoder-pending-min-size encoder)
          (min 4096 max-dynamic-table-size))
    encoder))

(defun hpack-encoder-set-max-size (encoder new-max)
  "Record that the peer allows a dynamic table of NEW-MAX octets.

Applies the change locally and arranges for the next header block to carry
the Dynamic Table Size Update the peer needs in order to follow it. Applying
the size to our table without telling the peer leaves the two tables at
different sizes: the encoder keeps entries the decoder has evicted and then
references indices it does not have. Firefox reports that as
COMPRESSION_ERROR, GOAWAY code 9."
  (dynamic-table-update-max-size (hpack-encoder-dynamic-table encoder) new-max)
  (setf (hpack-encoder-pending-min-size encoder)
        (min (hpack-encoder-pending-min-size encoder) new-max)))

(defun make-hpack-decoder (&key (max-dynamic-table-size 4096))
  (%make-hpack-decoder :dynamic-table (make-hpack-dynamic-table :max-size max-dynamic-table-size)))

;;; ---- Table lookup ----

(defun find-in-tables (name value dynamic-table)
  "Find (name value) in static + dynamic tables.
Returns (values index is-static is-exact).  An exact dynamic match beats a
static name-only match: the indexed field is smaller."
  (let ((static (gethash (cons name value) *hpack-static-exact*)))
    (when static
      (return-from find-in-tables (values static t t))))
  (let ((entries (hpack-dynamic-table-entries dynamic-table))
        (dynamic-exact nil)
        (dynamic-name nil))
    (dotimes (i (length entries))
      (let ((entry (nth i entries)))
        (when (string= (car entry) name)
          (let ((idx (+ 61 (1+ i))))
            (unless dynamic-name (setf dynamic-name idx))
            (when (string= (cdr entry) value)
              (setf dynamic-exact idx)
              (return))))))
    (when dynamic-exact
      (return-from find-in-tables (values dynamic-exact nil t)))
    (let ((static-name (gethash name *hpack-static-names*)))
      (when static-name
        (return-from find-in-tables (values static-name t nil))))
    (when dynamic-name
      (return-from find-in-tables (values dynamic-name nil nil))))
  (values nil nil nil))

(defun find-name-in-tables (name dynamic-table)
  "Find name in static + dynamic tables (name only, value may differ).
Returns index or NIL."
  (or (gethash name *hpack-static-names*)
      (let ((entries (hpack-dynamic-table-entries dynamic-table)))
        (dotimes (i (length entries))
          (let ((entry (nth i entries)))
            (when (string= (car entry) name)
              (return (+ 61 (1+ i)))))))))

;;; ---- Encoding a header list ----

(defun hpack-push-integer (result prefix-bits high-bits value)
  "Push VALUE onto RESULT as an HPACK integer (RFC 7541 5.1), with
HIGH-BITS in the bits above the PREFIX-BITS-wide prefix of the first byte.

When VALUE does not fit the prefix, the prefix bits are all ones and the
remainder follows as base-128 continuation bytes. Writing (VALUE & MASK)
into the first byte instead truncates the index: the decoder reads a
different field, or consumes the next field's first byte as a continuation
and loses sync. The index at which that starts is 127 for a 7-bit prefix
and 63 for a 6-bit one - both reachable in a full 4 KiB dynamic table."
  (let ((max (1- (ash 1 prefix-bits))))
    (if (< value max)
        (vector-push-extend (logior high-bits value) result)
        (progn
          (vector-push-extend (logior high-bits max) result)
          (let ((rest (hpack-encode-integer value prefix-bits)))
            (loop for i from 1 below (length rest)
                  do (vector-push-extend (aref rest i) result)))))))

(defun hpack-emit-size-updates (encoder result)
  "Prepend the Dynamic Table Size Updates the peer still needs to see."
  (let* ((current (hpack-dynamic-table-max-size
                   (hpack-encoder-dynamic-table encoder)))
         (signaled (hpack-encoder-signaled-max-size encoder))
         (min-size (hpack-encoder-pending-min-size encoder)))
    ;; RFC 7541 4.2: a table that shrank and grew again before the next block
    ;; signals the smallest size first, so the peer evicts exactly what we
    ;; evicted, and then the final size.
    (when (< min-size signaled)
      (hpack-push-integer result 5 #x20 min-size))
    (when (or (/= current signaled) (/= current min-size))
      (hpack-push-integer result 5 #x20 current))
    (setf (hpack-encoder-signaled-max-size encoder) current
          (hpack-encoder-pending-min-size encoder) current)))

(defparameter *hpack-sensitive-headers*
  '("authorization" "proxy-authorization" "cookie" "set-cookie")
  "Field names encoded as never-indexed, so they never enter the dynamic table.")

(defun hpack-sensitive-header-p (name)
  (member name *hpack-sensitive-headers* :test #'string-equal))

(defun hpack-encode-headers (encoder headers)
  "Encode a list of (name . value) pairs into an octet vector (header block)."
  (let* ((dt (hpack-encoder-dynamic-table encoder))
         (huffman (hpack-encoder-huffman encoder))
         (result (make-array 0 :element-type '(unsigned-byte 8) :fill-pointer t :adjustable t)))
    (labels ((emit (octets)
               (loop for b across octets do (vector-push-extend b result)))
             (emit-string (string)
               (emit (if huffman
                         (hpack-encode-string-huffman string)
                         (hpack-encode-string string)))))
      (hpack-emit-size-updates encoder result)
      (dolist (header headers)
        (let* ((name (car header))
               (value (cdr header))
               (sensitive (hpack-sensitive-header-p name)))
          (multiple-value-bind (idx is-static exact)
              (find-in-tables name value dt)
            ;; IS-STATIC says which table held the match; the index IDX is
            ;; already in the wire space FIND-IN-TABLES chose, so the encoder
            ;; needs nothing else from it.
            (declare (ignore is-static))
            (cond
              ;; Never index sensitive fields, even on an exact match.
              (sensitive
               (let ((name-idx (find-name-in-tables name dt)))
                 (if name-idx
                     (progn
                       (hpack-push-integer result 4 #x10 name-idx)
                       (emit-string value))
                     (progn
                       (vector-push-extend #x10 result) ; prefix 4, index 0
                       (emit-string name)
                       (emit-string value)))))
              ;; Indexed header field (exact match in table)
              (exact
               (hpack-push-integer result 7 #x80 idx))
              ;; Literal with incremental indexing (name in table, new value)
              ((find-name-in-tables name dt)
               (let ((name-idx (find-name-in-tables name dt)))
                 (hpack-push-integer result 6 #x40 name-idx)
                 (emit-string value)
                 (dynamic-table-add dt name value)))
              ;; Literal with incremental indexing (new name)
              (t
               (vector-push-extend #x40 result) ; 01000000, prefix 6, index 0
               (emit-string name)
               (emit-string value)
               (dynamic-table-add dt name value)))))))
    (coerce result '(simple-array (unsigned-byte 8) (*)))))

(defun hpack-encode (encoder headers)
  "Encode headers list into a header block fragment."
  (hpack-encode-headers encoder headers))

;;; ---- Decoding a header block ----

(defun hpack-decode-headers (decoder octets &key (start 0) (end nil))
  "Decode a header block. Returns list of (name . value) pairs."
  (let* ((end (or end (length octets)))
         (dt (hpack-decoder-dynamic-table decoder))
         (pos start)
         (result nil))
    (loop while (< pos end) do
      (let ((first (aref octets pos)))
        (cond
          ;; Indexed header field (1xxxxxxx)
          ((logbitp 7 first)
           (multiple-value-bind (idx consumed)
               (hpack-decode-integer octets 7 :start pos :end end)
             (when (null idx) (return))
             (let ((entry (if (<= idx 61)
                              (static-table-entry idx)
                              (dynamic-table-get dt (- idx 61)))))
               (when entry
                 (push (cons (car entry) (cdr entry)) result)))
             (incf pos consumed)))
          ;; Literal with incremental indexing (01xxxxxx)
          ((= (logand first #xC0) #x40)
           (multiple-value-bind (name-idx consumed-name)
               (hpack-decode-integer octets 6 :start pos :end end)
             (when (null name-idx) (return))
             (incf pos consumed-name)
             (let ((name (if (zerop name-idx)
                             (multiple-value-bind (s c h) (hpack-decode-string octets :start pos :end end)
                               (declare (ignore h))
                               (incf pos c)
                               s)
                             (let ((entry (if (<= name-idx 61)
                                              (static-table-entry name-idx)
                                              (dynamic-table-get dt (- name-idx 61)))))
                               (car entry)))))
               (multiple-value-bind (value consumed-val)
                   (hpack-decode-string octets :start pos :end end)
                 (when (null value) (return))
                 (incf pos consumed-val)
                 (push (cons name value) result)
                 (dynamic-table-add dt name value)))))
          ;; Literal without indexing (0000xxxx)
          ((= (logand first #xF0) 0)
           (multiple-value-bind (name-idx consumed-name)
               (hpack-decode-integer octets 4 :start pos :end end)
             (when (null name-idx) (return))
             (incf pos consumed-name)
             (let ((name (if (zerop name-idx)
                             (multiple-value-bind (s c h) (hpack-decode-string octets :start pos :end end)
                               (declare (ignore h))
                               (incf pos c)
                               s)
                             (let ((entry (if (<= name-idx 61)
                                              (static-table-entry name-idx)
                                              (dynamic-table-get dt (- name-idx 61)))))
                               (car entry)))))
               (multiple-value-bind (value consumed-val)
                   (hpack-decode-string octets :start pos :end end)
                 (when (null value) (return))
                 (incf pos consumed-val)
                 (push (cons name value) result)))))
          ;; Literal never indexed (0001xxxx)
          ((= (logand first #xF0) #x10)
           (multiple-value-bind (name-idx consumed-name)
               (hpack-decode-integer octets 4 :start pos :end end)
             (when (null name-idx) (return))
             (incf pos consumed-name)
             (let ((name (if (zerop name-idx)
                             (multiple-value-bind (s c h) (hpack-decode-string octets :start pos :end end)
                               (declare (ignore h))
                               (incf pos c)
                               s)
                             (let ((entry (if (<= name-idx 61)
                                              (static-table-entry name-idx)
                                              (dynamic-table-get dt (- name-idx 61)))))
                               (car entry)))))
               (multiple-value-bind (value consumed-val)
                   (hpack-decode-string octets :start pos :end end)
                 (when (null value) (return))
                 (incf pos consumed-val)
                 (push (cons name value) result)))))
          ;; Dynamic table size update (001xxxxx)
          ((= (logand first #xE0) #x20)
           (multiple-value-bind (new-size consumed)
               (hpack-decode-integer octets 5 :start pos :end end)
             (when (null new-size) (return))
             (dynamic-table-update-max-size dt new-size)
             (incf pos consumed)))
          (t (return)))))
    (nreverse result)))

(defun hpack-decode (decoder octets &key (start 0) (end nil))
  "Decode a header block into a list of (name . value) pairs."
  (hpack-decode-headers decoder octets :start start :end (or end (length octets))))
(eval-when (:load-toplevel :execute)
  (export '(hpack-encode-headers hpack-decode-headers
            hpack-dynamic-table dynamic-table-update-max-size
            hpack-dynamic-table-max-size
            hpack-encoder-dynamic-table hpack-decoder-dynamic-table
            hpack-encoder-set-max-size
            make-hpack-dynamic-table
            dynamic-table-max-size)
          (find-package :cl-http2-codec)))
(defvar *hpack-huffman-table*
  (let ((v (make-array 256)))
    (setf (aref v 0) (cons #x1ff8 13))
    (setf (aref v 1) (cons #x7fffd8 23))
    (setf (aref v 2) (cons #xfffffe2 28))
    (setf (aref v 3) (cons #xfffffe3 28))
    (setf (aref v 4) (cons #xfffffe4 28))
    (setf (aref v 5) (cons #xfffffe5 28))
    (setf (aref v 6) (cons #xfffffe6 28))
    (setf (aref v 7) (cons #xfffffe7 28))
    (setf (aref v 8) (cons #xfffffe8 28))
    (setf (aref v 9) (cons #xffffea 24))
    (setf (aref v 10) (cons #x3ffffffc 30))
    (setf (aref v 11) (cons #xfffffe9 28))
    (setf (aref v 12) (cons #xfffffea 28))
    (setf (aref v 13) (cons #x3ffffffd 30))
    (setf (aref v 14) (cons #xfffffeb 28))
    (setf (aref v 15) (cons #xfffffec 28))
    (setf (aref v 16) (cons #xfffffed 28))
    (setf (aref v 17) (cons #xfffffee 28))
    (setf (aref v 18) (cons #xfffffef 28))
    (setf (aref v 19) (cons #xffffff0 28))
    (setf (aref v 20) (cons #xffffff1 28))
    (setf (aref v 21) (cons #xffffff2 28))
    (setf (aref v 22) (cons #x3ffffffe 30))
    (setf (aref v 23) (cons #xffffff3 28))
    (setf (aref v 24) (cons #xffffff4 28))
    (setf (aref v 25) (cons #xffffff5 28))
    (setf (aref v 26) (cons #xffffff6 28))
    (setf (aref v 27) (cons #xffffff7 28))
    (setf (aref v 28) (cons #xffffff8 28))
    (setf (aref v 29) (cons #xffffff9 28))
    (setf (aref v 30) (cons #xffffffa 28))
    (setf (aref v 31) (cons #xffffffb 28))
    (setf (aref v 32) (cons #x14 6))
    (setf (aref v 33) (cons #x3f8 10))
    (setf (aref v 34) (cons #x3f9 10))
    (setf (aref v 35) (cons #xffa 12))
    (setf (aref v 36) (cons #x1ff9 13))
    (setf (aref v 37) (cons #x15 6))
    (setf (aref v 38) (cons #xf8 8))
    (setf (aref v 39) (cons #x7fa 11))
    (setf (aref v 40) (cons #x3fa 10))
    (setf (aref v 41) (cons #x3fb 10))
    (setf (aref v 42) (cons #xf9 8))
    (setf (aref v 43) (cons #x7fb 11))
    (setf (aref v 44) (cons #xfa 8))
    (setf (aref v 45) (cons #x16 6))
    (setf (aref v 46) (cons #x17 6))
    (setf (aref v 47) (cons #x18 6))
    (setf (aref v 48) (cons #x0 5))
    (setf (aref v 49) (cons #x1 5))
    (setf (aref v 50) (cons #x2 5))
    (setf (aref v 51) (cons #x19 6))
    (setf (aref v 52) (cons #x1a 6))
    (setf (aref v 53) (cons #x1b 6))
    (setf (aref v 54) (cons #x1c 6))
    (setf (aref v 55) (cons #x1d 6))
    (setf (aref v 56) (cons #x1e 6))
    (setf (aref v 57) (cons #x1f 6))
    (setf (aref v 58) (cons #x5c 7))
    (setf (aref v 59) (cons #xfb 8))
    (setf (aref v 60) (cons #x7ffc 15))
    (setf (aref v 61) (cons #x20 6))
    (setf (aref v 62) (cons #xffb 12))
    (setf (aref v 63) (cons #x3fc 10))
    (setf (aref v 64) (cons #x1ffa 13))
    (setf (aref v 65) (cons #x21 6))
    (setf (aref v 66) (cons #x5d 7))
    (setf (aref v 67) (cons #x5e 7))
    (setf (aref v 68) (cons #x5f 7))
    (setf (aref v 69) (cons #x60 7))
    (setf (aref v 70) (cons #x61 7))
    (setf (aref v 71) (cons #x62 7))
    (setf (aref v 72) (cons #x63 7))
    (setf (aref v 73) (cons #x64 7))
    (setf (aref v 74) (cons #x65 7))
    (setf (aref v 75) (cons #x66 7))
    (setf (aref v 76) (cons #x67 7))
    (setf (aref v 77) (cons #x68 7))
    (setf (aref v 78) (cons #x69 7))
    (setf (aref v 79) (cons #x6a 7))
    (setf (aref v 80) (cons #x6b 7))
    (setf (aref v 81) (cons #x6c 7))
    (setf (aref v 82) (cons #x6d 7))
    (setf (aref v 83) (cons #x6e 7))
    (setf (aref v 84) (cons #x6f 7))
    (setf (aref v 85) (cons #x70 7))
    (setf (aref v 86) (cons #x71 7))
    (setf (aref v 87) (cons #x72 7))
    (setf (aref v 88) (cons #xfc 8))
    (setf (aref v 89) (cons #x73 7))
    (setf (aref v 90) (cons #xfd 8))
    (setf (aref v 91) (cons #x1ffb 13))
    (setf (aref v 92) (cons #x7fff0 19))
    (setf (aref v 93) (cons #x1ffc 13))
    (setf (aref v 94) (cons #x3ffc 14))
    (setf (aref v 95) (cons #x22 6))
    (setf (aref v 96) (cons #x7ffd 15))
    (setf (aref v 97) (cons #x3 5))
    (setf (aref v 98) (cons #x23 6))
    (setf (aref v 99) (cons #x4 5))
    (setf (aref v 100) (cons #x24 6))
    (setf (aref v 101) (cons #x5 5))
    (setf (aref v 102) (cons #x25 6))
    (setf (aref v 103) (cons #x26 6))
    (setf (aref v 104) (cons #x27 6))
    (setf (aref v 105) (cons #x6 5))
    (setf (aref v 106) (cons #x74 7))
    (setf (aref v 107) (cons #x75 7))
    (setf (aref v 108) (cons #x28 6))
    (setf (aref v 109) (cons #x29 6))
    (setf (aref v 110) (cons #x2a 6))
    (setf (aref v 111) (cons #x7 5))
    (setf (aref v 112) (cons #x2b 6))
    (setf (aref v 113) (cons #x76 7))
    (setf (aref v 114) (cons #x2c 6))
    (setf (aref v 115) (cons #x8 5))
    (setf (aref v 116) (cons #x9 5))
    (setf (aref v 117) (cons #x2d 6))
    (setf (aref v 118) (cons #x77 7))
    (setf (aref v 119) (cons #x78 7))
    (setf (aref v 120) (cons #x79 7))
    (setf (aref v 121) (cons #x7a 7))
    (setf (aref v 122) (cons #x7b 7))
    (setf (aref v 123) (cons #x7ffe 15))
    (setf (aref v 124) (cons #x7fc 11))
    (setf (aref v 125) (cons #x3ffd 14))
    (setf (aref v 126) (cons #x1ffd 13))
    (setf (aref v 127) (cons #xffffffc 28))
    (setf (aref v 128) (cons #xfffe6 20))
    (setf (aref v 129) (cons #x3fffd2 22))
    (setf (aref v 130) (cons #xfffe7 20))
    (setf (aref v 131) (cons #xfffe8 20))
    (setf (aref v 132) (cons #x3fffd3 22))
    (setf (aref v 133) (cons #x3fffd4 22))
    (setf (aref v 134) (cons #x3fffd5 22))
    (setf (aref v 135) (cons #x7fffd9 23))
    (setf (aref v 136) (cons #x3fffd6 22))
    (setf (aref v 137) (cons #x7fffda 23))
    (setf (aref v 138) (cons #x7fffdb 23))
    (setf (aref v 139) (cons #x7fffdc 23))
    (setf (aref v 140) (cons #x7fffdd 23))
    (setf (aref v 141) (cons #x7fffde 23))
    (setf (aref v 142) (cons #xffffeb 24))
    (setf (aref v 143) (cons #x7fffdf 23))
    (setf (aref v 144) (cons #xffffec 24))
    (setf (aref v 145) (cons #xffffed 24))
    (setf (aref v 146) (cons #x3fffd7 22))
    (setf (aref v 147) (cons #x7fffe0 23))
    (setf (aref v 148) (cons #xffffee 24))
    (setf (aref v 149) (cons #x7fffe1 23))
    (setf (aref v 150) (cons #x7fffe2 23))
    (setf (aref v 151) (cons #x7fffe3 23))
    (setf (aref v 152) (cons #x7fffe4 23))
    (setf (aref v 153) (cons #x1fffdc 21))
    (setf (aref v 154) (cons #x3fffd8 22))
    (setf (aref v 155) (cons #x7fffe5 23))
    (setf (aref v 156) (cons #x3fffd9 22))
    (setf (aref v 157) (cons #x7fffe6 23))
    (setf (aref v 158) (cons #x7fffe7 23))
    (setf (aref v 159) (cons #xffffef 24))
    (setf (aref v 160) (cons #x3fffda 22))
    (setf (aref v 161) (cons #x1fffdd 21))
    (setf (aref v 162) (cons #xfffe9 20))
    (setf (aref v 163) (cons #x3fffdb 22))
    (setf (aref v 164) (cons #x3fffdc 22))
    (setf (aref v 165) (cons #x7fffe8 23))
    (setf (aref v 166) (cons #x7fffe9 23))
    (setf (aref v 167) (cons #x1fffde 21))
    (setf (aref v 168) (cons #x7fffea 23))
    (setf (aref v 169) (cons #x3fffdd 22))
    (setf (aref v 170) (cons #x3fffde 22))
    (setf (aref v 171) (cons #xfffff0 24))
    (setf (aref v 172) (cons #x1fffdf 21))
    (setf (aref v 173) (cons #x3fffdf 22))
    (setf (aref v 174) (cons #x7fffeb 23))
    (setf (aref v 175) (cons #x7fffec 23))
    (setf (aref v 176) (cons #x1fffe0 21))
    (setf (aref v 177) (cons #x1fffe1 21))
    (setf (aref v 178) (cons #x3fffe0 22))
    (setf (aref v 179) (cons #x1fffe2 21))
    (setf (aref v 180) (cons #x7fffed 23))
    (setf (aref v 181) (cons #x3fffe1 22))
    (setf (aref v 182) (cons #x7fffee 23))
    (setf (aref v 183) (cons #x7fffef 23))
    (setf (aref v 184) (cons #xfffea 20))
    (setf (aref v 185) (cons #x3fffe2 22))
    (setf (aref v 186) (cons #x3fffe3 22))
    (setf (aref v 187) (cons #x3fffe4 22))
    (setf (aref v 188) (cons #x7ffff0 23))
    (setf (aref v 189) (cons #x3fffe5 22))
    (setf (aref v 190) (cons #x3fffe6 22))
    (setf (aref v 191) (cons #x7ffff1 23))
    (setf (aref v 192) (cons #x3ffffe0 26))
    (setf (aref v 193) (cons #x3ffffe1 26))
    (setf (aref v 194) (cons #xfffeb 20))
    (setf (aref v 195) (cons #x7fff1 19))
    (setf (aref v 196) (cons #x3fffe7 22))
    (setf (aref v 197) (cons #x7ffff2 23))
    (setf (aref v 198) (cons #x3fffe8 22))
    (setf (aref v 199) (cons #x1ffffec 25))
    (setf (aref v 200) (cons #x3ffffe2 26))
    (setf (aref v 201) (cons #x3ffffe3 26))
    (setf (aref v 202) (cons #x3ffffe4 26))
    (setf (aref v 203) (cons #x7ffffde 27))
    (setf (aref v 204) (cons #x7ffffdf 27))
    (setf (aref v 205) (cons #x3ffffe5 26))
    (setf (aref v 206) (cons #xfffff1 24))
    (setf (aref v 207) (cons #x1ffffed 25))
    (setf (aref v 208) (cons #x7fff2 19))
    (setf (aref v 209) (cons #x1fffe3 21))
    (setf (aref v 210) (cons #x3ffffe6 26))
    (setf (aref v 211) (cons #x7ffffe0 27))
    (setf (aref v 212) (cons #x7ffffe1 27))
    (setf (aref v 213) (cons #x3ffffe7 26))
    (setf (aref v 214) (cons #x7ffffe2 27))
    (setf (aref v 215) (cons #xfffff2 24))
    (setf (aref v 216) (cons #x1fffe4 21))
    (setf (aref v 217) (cons #x1fffe5 21))
    (setf (aref v 218) (cons #x3ffffe8 26))
    (setf (aref v 219) (cons #x3ffffe9 26))
    (setf (aref v 220) (cons #xffffffd 28))
    (setf (aref v 221) (cons #x7ffffe3 27))
    (setf (aref v 222) (cons #x7ffffe4 27))
    (setf (aref v 223) (cons #x7ffffe5 27))
    (setf (aref v 224) (cons #xfffec 20))
    (setf (aref v 225) (cons #xfffff3 24))
    (setf (aref v 226) (cons #xfffed 20))
    (setf (aref v 227) (cons #x1fffe6 21))
    (setf (aref v 228) (cons #x3fffe9 22))
    (setf (aref v 229) (cons #x1fffe7 21))
    (setf (aref v 230) (cons #x1fffe8 21))
    (setf (aref v 231) (cons #x7ffff3 23))
    (setf (aref v 232) (cons #x3fffea 22))
    (setf (aref v 233) (cons #x3fffeb 22))
    (setf (aref v 234) (cons #x1ffffee 25))
    (setf (aref v 235) (cons #x1ffffef 25))
    (setf (aref v 236) (cons #xfffff4 24))
    (setf (aref v 237) (cons #xfffff5 24))
    (setf (aref v 238) (cons #x3ffffea 26))
    (setf (aref v 239) (cons #x7ffff4 23))
    (setf (aref v 240) (cons #x3ffffeb 26))
    (setf (aref v 241) (cons #x7ffffe6 27))
    (setf (aref v 242) (cons #x3ffffec 26))
    (setf (aref v 243) (cons #x3ffffed 26))
    (setf (aref v 244) (cons #x7ffffe7 27))
    (setf (aref v 245) (cons #x7ffffe8 27))
    (setf (aref v 246) (cons #x7ffffe9 27))
    (setf (aref v 247) (cons #x7ffffea 27))
    (setf (aref v 248) (cons #x7ffffeb 27))
    (setf (aref v 249) (cons #xffffffe 28))
    (setf (aref v 250) (cons #x7ffffec 27))
    (setf (aref v 251) (cons #x7ffffed 27))
    (setf (aref v 252) (cons #x7ffffee 27))
    (setf (aref v 253) (cons #x7ffffef 27))
    (setf (aref v 254) (cons #x7fffff0 27))
    (setf (aref v 255) (cons #x3ffffee 26))
    v))
  "HPACK/QPACK Huffman table (RFC 7541 Appendix B): vector[256] of (code . nbits).
Code is the LSB-aligned integer value of the nbits-bit code."


(defvar *hpack-huffman-trie*
  (let ((nodes (make-array 32768 :element-type '(unsigned-byte 32)
                                      :initial-element 0))
        (next 2))
    (declare (type fixnum next))
    (dotimes (sym 256 nodes)
      (let* ((entry (aref *hpack-huffman-table* sym))
             (code (car entry))
             (nbits (cdr entry))
             (node 1))
        (declare (type fixnum code nbits node))
        (loop for bit downfrom (1- nbits) to 0
              do (let ((idx (logior (ash node 1) (if (logbitp bit code) 1 0))))
                   (declare (type fixnum idx))
                   (if (zerop bit)
                       ;; The code ends here: this cell is the symbol, marked
                       ;; so a walk can tell a symbol from a node.
                       (setf (aref nodes idx) (logior #x80000000 sym))
                       (let ((child (aref nodes idx)))
                         (declare (type (unsigned-byte 32) child))
                         (when (zerop child)
                           (setf child next
                                 next (1+ next)))
                         (setf (aref nodes idx) child
                               node child))))))))
  "A trie over the RFC 7541 Appendix B codes, built once from
*HUFFMAN-TABLE*'s twin here, *HPACK-HUFFMAN-TABLE*.

Node 1 is the root; node i's two children live at 2i (bit 0) and 2i+1 (bit 1).
0 means no code has that prefix - the codes are prefix-free, so nothing under
it can ever decode. Bit 31 set marks a leaf and holds the symbol.

The same shape as PESEKEY.HPACK:*HUFFMAN-TRIE*, because the codes are the
same table (QPACK inherits HPACK's Huffman coding, RFC 9204 5.2): the peer
sends HTTP/3 header values Huffman-coded all the same, and decoding them one
bit at a time through an alist per length - what this replaced - is what made
a 97-character user-agent cost 129.6us.")


(defun hpack-huffman-decode (bytes)
  "Decode Huffman-coded BYTES to an octet vector (RFC 7541 section 5.2)."
  ;; Simple-array, not just (vector (unsigned-byte 8)): every caller passes
  ;; a SUBSEQ result, which is always a simple array, and the aref in the
  ;; decode loop below then needs no fill-pointer/adjustability checks.
  (declare (type (simple-array (unsigned-byte 8) (*)) bytes)
           (optimize (speed 3) (safety 1) (debug 0)))
  (let ((nodes *hpack-huffman-trie*)
        (out (make-array (ceiling (* 8 (length bytes)) 5)
                         :element-type '(unsigned-byte 8)
                         :adjustable t :fill-pointer 0))
        (node 1))
    (declare (type (simple-array (unsigned-byte 32) (*)) nodes)
             (type fixnum node))
    (dotimes (byte-index (length bytes) out)
      (let ((byte (aref bytes byte-index)))
        (declare (type (unsigned-byte 8) byte))
        (dotimes (bit 8)
          (declare (type fixnum bit))
          (let ((child (aref nodes (logior (ash node 1)
                                           (if (logbitp (- 7 bit) byte) 1 0)))))
            (declare (type (unsigned-byte 32) child))
            (cond
              ((zerop child)
               (return out))
              ((logbitp 31 child)
               (let ((sym (logand child #x1FF)))
                 (declare (type (unsigned-byte 8) sym))
                 (vector-push-extend sym out))
               (setf node 1))
              (t (setf node child)))))))))


(defun hpack-huffman-encode (string)
  "Encode STRING with the RFC 7541 Appendix B code, padded with ones."
  (let ((out (make-array 0 :element-type '(unsigned-byte 8)
                           :adjustable t :fill-pointer 0))
        (bits 0)
        (nbits 0))
    (declare (type fixnum bits nbits))
    (loop for ch across string
          for sym = (char-code ch)
          do (let* ((entry (aref *hpack-huffman-table* sym))
                    (code (car entry))
                    (length (cdr entry)))
               (setf bits (logior (ash bits length) code)
                     nbits (+ nbits length))
               (loop while (>= nbits 8)
                     do (decf nbits 8)
                        (vector-push-extend (ldb (byte 8 nbits) bits) out)
                        (setf bits (ldb (byte nbits 0) bits)))))
    (when (plusp nbits)
      (vector-push-extend
       (ldb (byte 8 0)
            (logior (ash bits (- 8 nbits))
                    (1- (ash 1 (- 8 nbits)))))
       out))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

(defun hpack-encode-string-huffman (str &optional (stream nil))
  "Encode STR as a Huffman-coded HPACK string, or write it to STREAM."
  (let* ((bytes (hpack-huffman-encode str))
         (length-bytes (hpack-encode-integer (length bytes) 7))
         (result (make-array (+ (length length-bytes) (length bytes))
                             :element-type '(unsigned-byte 8))))
    (replace result length-bytes)
    (setf (aref result 0) (logior #x80 (aref length-bytes 0)))
    (replace result bytes :start1 (length length-bytes))
    (if stream
        (progn (write-sequence result stream) result)
        result)))
