(in-package :cl-user)
(defpackage dexador.keep-alive-stream
  (:use :cl)
  (:import-from :trivial-gray-streams
                :fundamental-input-stream
                :fundamental-binary-input-stream
                :stream-read-byte
                :stream-read-sequence
                :stream-listen
                :stream-element-type
                :open-stream-p)
  (:import-from :alexandria
                :xor)
  (:export :make-keep-alive-stream
           :keep-alive-stream
           :keep-alive-chunked-stream
   :keep-alive-stream-close-underlying-stream
   :keep-alive-stream-stream))
(in-package :dexador.keep-alive-stream)

(defclass keep-alive-stream (fundamental-input-stream)
  ((stream :type (or null stream)
           :initarg :stream
           :initform (error ":stream is required")
           :accessor keep-alive-stream-stream
           :documentation "A stream; when we read END elements from it, we call CLOSE-ACTION on it and
   set this slot to nil.")
   (end :initarg :end
        :initform nil
        :accessor keep-alive-stream-end)
   (close-action :initarg :on-close-or-eof :reader close-action
                 :documentation "A (lambda (stream abort)) which will be called with keep-alive-stream-stream
   when the stream is either closed or we hit end of file or we hit end")))

(defun keep-alive-stream-close-underlying-stream (underlying-stream abort)
  (when (and underlying-stream (open-stream-p underlying-stream))
    (close underlying-stream :abort abort)))

;;; LISTEN on a chunked body has to know whether the next chunk has
;;; started, and chunga can only find out with a blocking read. So chunga
;;; reads the connection through a CHUNK-HEADER-STREAM, which can take the
;;; octets of the next chunk-size line off the wire as they arrive and hands
;;; them to chunga later, unchanged.

(defconstant +max-peeked-header+ 4096
  "A longer chunk-size line is not peeked at; reading it is left to chunga.")

(defclass chunk-header-stream (fundamental-binary-input-stream)
  ((stream :initarg :stream)
   (octets :initform (make-array 16 :element-type '(unsigned-byte 8))
           :documentation "Octets taken off the wire that chunga has not read yet.")
   (start :initform 0 :type fixnum)
   (end :initform 0 :type fixnum)
   (state :initform :size-start
          :documentation "Where the next octet on the wire falls: :CR and :LF end the
   previous chunk, :SIZE-START and :SIZE are the hex size, :LINE is the rest of the
   size line (chunk extensions). After the line: :DATA (waiting for the first octet of
   the chunk), :READY (it is there), :LAST (the size was zero) or :CORRUPT.
   :READY and :LAST are the remembered answer; they stand until chunga reads.")
   (nonzero :initform nil
            :documentation "True when a hex digit other than 0 was seen in the size.")))

(defmethod stream-element-type ((stream chunk-header-stream))
  '(unsigned-byte 8))

(defmethod open-stream-p ((stream chunk-header-stream))
  (open-stream-p (slot-value stream 'stream)))

(defmethod close ((stream chunk-header-stream) &key abort)
  (close (slot-value stream 'stream) :abort abort))

(defmethod stream-read-byte ((stream chunk-header-stream))
  (with-slots ((underlying-stream stream) octets start end state nonzero) stream
    (cond
      ((< start end)
       (prog1 (aref octets start)
         (when (= (incf start) end)
           (setf start 0 end 0 nonzero nil state :cr))))
      (t
       ;; chunga reads a chunk to its end, so the next octet is the CR after it.
       (setf state :cr)
       (read-byte underlying-stream nil :eof)))))

(defmethod stream-read-sequence ((stream chunk-header-stream) sequence start end &key)
  (with-slots ((underlying-stream stream) (peeked-start start) (peeked-end end)) stream
    (loop while (and (< start end) (< peeked-start peeked-end))
          do (setf (elt sequence start) (stream-read-byte stream))
             (incf start))
    (if (< start end)
        (progn
          (setf (slot-value stream 'state) :cr)
          (read-sequence sequence underlying-stream :start start :end end))
        start)))

(defun scan-chunk-header-octet (stream octet)
  "Advance the state of STREAM over OCTET, the next octet of a chunk-size line."
  (with-slots (state nonzero) stream
    (setf state
          (ecase state
            (:cr (if (= octet 13) :lf :corrupt))
            (:lf (if (= octet 10) :size-start :corrupt))
            ((:size-start :size :line)
             (cond
               ((and (not (eq state :line))
                     (digit-char-p (code-char octet) 16))
                (unless (= octet #.(char-code #\0))
                  (setf nonzero t))
                :size)
               ((eq state :size-start) :corrupt)
               ((= octet 10) (if nonzero :data :last))
               (t :line)))))))

(defun next-chunk-on-wire-p (stream)
  "True when the size line of the next chunk has arrived, announces a chunk
   that is not empty, and the first octet of that chunk has arrived too.
   Reads only octets that are already there, and keeps them for chunga.
   Also true for a corrupt size line, so that the next read signals the error."
  (with-slots ((underlying-stream stream) octets end state) stream
    (loop
      (case state
        ((:ready :corrupt) (return t))
        (:last (return nil))
        (:data (return (when (listen underlying-stream)
                         (setf state :ready)
                         t))))
      (unless (listen underlying-stream)
        (return nil))
      (let ((octet (read-byte underlying-stream nil nil)))
        (cond
          ((null octet) (setf state :corrupt))
          (t
           (when (= end (length octets))
             (setf octets (replace (make-array (* 2 end) :element-type '(unsigned-byte 8))
                                   octets)))
           (setf (aref octets end) octet)
           (incf end)
           (scan-chunk-header-octet stream octet)
           (when (and (>= end +max-peeked-header+)
                      (member state '(:cr :lf :size-start :size :line)))
             (setf state :corrupt))))))))

(defclass keep-alive-chunked-stream (keep-alive-stream)
  ((chunga-stream :initarg :chunga-stream :accessor chunga-stream)
   (header-stream :initarg :header-stream :initform nil :reader header-stream
                  :documentation "The CHUNK-HEADER-STREAM that CHUNGA-STREAM reads from, or NIL
   when the caller made CHUNGA-STREAM.")))

(defun make-keep-alive-stream (stream &key end chunked-stream (on-close-or-eof #'keep-alive-stream-close-underlying-stream))
  "ON-CLOSE-OR-EOF takes a single parameter, STREAM (the stream passed in here, not the
keep-alive-stream), and should handle clean-up of it.
CHUNKED-STREAM is T for a chunked body, or a chunga stream made on STREAM with input
chunking on; only with T can LISTEN see a chunk that chunga has not read yet."
  (assert (xor end chunked-stream))
  (if chunked-stream
      (let ((header-stream (when (eq chunked-stream t)
                             (make-instance 'chunk-header-stream :stream stream))))
        (when header-stream
          (setf chunked-stream (chunga:make-chunked-stream header-stream)
                (chunga:chunked-stream-input-chunking-p chunked-stream) t))
        (make-instance 'keep-alive-chunked-stream
                       :stream stream
                       :chunga-stream chunked-stream
                       :header-stream header-stream
                       :on-close-or-eof on-close-or-eof
                       #+allegro :element-type #+allegro '(unsigned-byte 8)))
      (make-instance 'keep-alive-stream
                     :stream stream
                     :end end
                     :on-close-or-eof on-close-or-eof
                     #+allegro :element-type #+allegro '(unsigned-byte 8))))

(defun end-early (stream)
  "The connection under STREAM ended before its END octets: close it (it
   must not go back to a pool) and signal END-OF-FILE."
  (keep-alive-stream-close-underlying-stream (keep-alive-stream-stream stream) t)
  (setf (keep-alive-stream-stream stream) nil)
  (error 'end-of-file :stream stream))

(defmacro with-chunked-end-early ((stream) &body body)
  "Run BODY, a read of STREAM's chunga stream: a connection that ends
   before the last chunk signals END-OF-FILE, as a short Content-Length
   body does."
  `(handler-bind ((chunga:input-chunking-unexpected-end-of-file
                    (lambda (c)
                      (declare (ignore c))
                      (end-early ,stream))))
     ,@body))

(defun maybe-close (stream &optional (close-if nil))
  "Will close the underlying stream if close-if is T (unless it is already closed).
   If the stream is already closed or we closed it returns :EOF otherwise NIL."
  (let ((underlying-stream (keep-alive-stream-stream stream)))
    (cond
      ((not underlying-stream)
       :eof)
      (close-if
       (funcall (close-action stream) underlying-stream nil)
       (setf (keep-alive-stream-stream stream) nil)
       :eof)
      (t nil))))

(defmethod stream-read-byte ((stream keep-alive-stream))
  "Return :EOF or byte read.  When we finish reading our allowed content,
   call the close-action on our underlying-stream and return EOF.  An EOF
   before that signals END-OF-FILE."
  (let ((byte :eof)
        (underlying-stream (keep-alive-stream-stream stream)))
    (or (maybe-close stream (<= (keep-alive-stream-end stream) 0))
        (progn
          (setf byte (read-byte underlying-stream nil :eof))
          (when (eql byte :eof)
            (end-early stream))
          (decf (keep-alive-stream-end stream) 1)
          (maybe-close stream (<= (keep-alive-stream-end stream) 0))
          byte))))

(defmethod stream-read-byte ((stream keep-alive-chunked-stream))
  "Return :EOF or byte read.  When we hit :EOF or finish reading our chunk,
   call the close-action on our underlying-stream and return :EOF"
  (or (maybe-close stream)
      (if (chunga:chunked-stream-input-chunking-p (chunga-stream stream))
          (let ((byte (with-chunked-end-early (stream)
                        (read-byte (chunga-stream stream) nil :eof))))
            (if (eql byte :eof)
                (prog1
                    byte
                  (maybe-close stream t))
                byte))
          (or (maybe-close stream t) :eof))))

(defmethod stream-read-sequence ((stream keep-alive-stream) sequence start end &key)
  (declare (optimize speed))
  (if (null (keep-alive-stream-stream stream)) ;; we already closed it
      start
      (let* ((to-read (min (- end start) (keep-alive-stream-end stream)))
             (n (read-sequence sequence (keep-alive-stream-stream stream)
                               :start start
                               :end (+ start to-read))))
        ;; Fewer octets than asked for: the connection ended early.
        (when (< n (+ start to-read))
          (end-early stream))
        (decf (keep-alive-stream-end stream) (- n start))
        (maybe-close stream (<= (keep-alive-stream-end stream) 0))
        n)))

(defmethod stream-read-sequence ((stream keep-alive-chunked-stream) sequence start end &key)
  (declare (optimize speed))
  (if (null (keep-alive-stream-stream stream)) ;; we already closed it
      start
      (if (chunga:chunked-stream-input-chunking-p (chunga-stream stream))
          (prog1
              (let ((num-read (with-chunked-end-early (stream)
                                (read-sequence sequence (chunga-stream stream) :start start :end end))))
                num-read)
            (maybe-close stream (not (chunga:chunked-stream-input-chunking-p (chunga-stream stream)))))
          start)))

(defmethod stream-element-type ((stream keep-alive-chunked-stream))
  (stream-element-type (chunga-stream stream)))

(defmethod stream-element-type ((stream keep-alive-stream))
  '(unsigned-byte 8))

(defmethod open-stream-p ((stream keep-alive-stream))
  (let ((underlying-stream (keep-alive-stream-stream stream)))
    (and underlying-stream (open-stream-p underlying-stream))))

(defmethod close ((stream keep-alive-stream) &key abort)
  (funcall (close-action stream) (keep-alive-stream-stream stream) abort)
  (setf (keep-alive-stream-stream stream) nil))

(defmethod stream-listen ((stream keep-alive-stream))
  "True when an octet of the body is already on the wire.
   NIL once END octets were read or the stream is closed."
  (let ((underlying-stream (keep-alive-stream-stream stream)))
    (and underlying-stream
         (plusp (keep-alive-stream-end stream))
         (listen underlying-stream)
         t)))

(defmethod stream-listen ((stream keep-alive-chunked-stream))
  "True when the current chunk has unread octets, or the next chunk is not
   empty and has started to arrive. NIL at the last chunk. Never waits:
   chunga's own LISTEN reads the next chunk-size line, which blocks until
   the server sends it."
  (let ((chunked-stream (chunga-stream stream))
        (header-stream (header-stream stream)))
    (and (keep-alive-stream-stream stream)
         (chunga:chunked-stream-input-chunking-p chunked-stream)
         (or (chunga::chunked-input-available-p chunked-stream)
             (and header-stream
                  (next-chunk-on-wire-p header-stream)))
         t)))
