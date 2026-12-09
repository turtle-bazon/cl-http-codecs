(in-package #:cl-http2-codec)

;;; ---- HTTP/2 stream states (RFC 7540 5.1) ----

(defconstant +stream-idle+ 0)
(defconstant +stream-reserved-local+ 1)
(defconstant +stream-reserved-remote+ 2)
(defconstant +stream-open+ 3)
(defconstant +stream-half-closed-local+ 4)
(defconstant +stream-half-closed-remote+ 5)
(defconstant +stream-closed+ 6)

(defun stream-state-name (state)
  (case state
    (0 "IDLE") (1 "RESERVED (local)") (2 "RESERVED (remote)")
    (3 "OPEN") (4 "HALF_CLOSED (local)") (5 "HALF_CLOSED (remote)")
    (6 "CLOSED") (t (format nil "UNKNOWN(~D)" state))))

(defstruct (http2-stream (:constructor %make-http2-stream))
  (id 0 :type (integer 0 *))
  (state +stream-idle+ :type (integer 0 6))
  (send-window 65535 :type (integer 0 *))
  (recv-window 65535 :type (integer 0 *))
  (headers nil)   ; list of (name . value)
  (data nil)      ; accumulated body octets
  (trailers nil))

(defun make-http2-stream (&key (id 0) (state +stream-idle+) (send-window 65535) (recv-window 65535))
  (%make-http2-stream :id id :state state :send-window send-window :recv-window recv-window))

;;; ---- Settings ----

(defstruct (settings (:constructor %make-settings))
  (header-table-size 4096)
  (enable-push t)
  (max-concurrent-streams nil)
  (initial-window-size 65535)
  (max-frame-size 16384)
  (max-header-list-size nil))

(defun make-settings (&key (header-table-size 4096) (enable-push t)
                          (max-concurrent-streams nil) (initial-window-size 65535)
                          (max-frame-size 16384) (max-header-list-size nil))
  (%make-settings :header-table-size header-table-size :enable-push enable-push
                  :max-concurrent-streams max-concurrent-streams
                  :initial-window-size initial-window-size
                  :max-frame-size max-frame-size
                  :max-header-list-size max-header-list-size))

(defun settings-to-alist (settings)
  "Convert settings struct to alist of (id . value) for SETTINGS frame."
  (let ((result nil))
    (push (cons +settings-header-table-size+ (settings-header-table-size settings)) result)
    (push (cons +settings-enable-push+ (if (settings-enable-push settings) 1 0)) result)
    (when (settings-max-concurrent-streams settings)
      (push (cons +settings-max-concurrent-streams+ (settings-max-concurrent-streams settings)) result))
    (push (cons +settings-initial-window-size+ (settings-initial-window-size settings)) result)
    (push (cons +settings-max-frame-size+ (settings-max-frame-size settings)) result)
    (when (settings-max-header-list-size settings)
      (push (cons +settings-max-header-list-size+ (settings-max-header-list-size settings)) result))
    (nreverse result)))

(defun apply-settings (settings alist)
  "Apply a SETTINGS alist to a settings struct. Returns settings."
  (dolist (pair alist)
    (case (car pair)
      (1 (setf (settings-header-table-size settings) (cdr pair)))
      (2 (setf (settings-enable-push settings) (not (zerop (cdr pair)))))
      (3 (setf (settings-max-concurrent-streams settings) (cdr pair)))
      (4 (setf (settings-initial-window-size settings) (cdr pair)))
      (5 (setf (settings-max-frame-size settings) (cdr pair)))
      (6 (setf (settings-max-header-list-size settings) (cdr pair)))))
  settings)