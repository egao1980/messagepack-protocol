(in-package #:messagepack-protocol/tests)

;;; Review 2026-12-17 (cl-stack#892): timestamps (#3), declared lengths (#4),
;;; nesting depth (#5), malformed input as MESSAGEPACK-PARSE-ERROR.

(defun %fixture-rows (name)
  "Non-comment lines of tests/fixtures/NAME, split on spaces."
  (with-open-file (in (asdf:system-relative-pathname "messagepack-protocol"
                                                     (format nil "tests/fixtures/~a" name)))
    (loop for line = (read-line in nil)
          while line
          unless (or (zerop (length line)) (char= (char line 0) #\#))
            collect (uiop:split-string line :separator " "))))

(defun %nested (prefix-byte count tail)
  "COUNT copies of PREFIX-BYTE, then the octets of TAIL."
  (let ((out (make-array (+ count (length tail)) :element-type '(unsigned-byte 8)
                                                 :initial-element prefix-byte)))
    (replace out tail :start1 count)
    out))

(defmacro %bounded ((&key (bytes 1000000) (seconds 2)) &body body)
  "Run BODY; return its condition type (or :NO-ERROR), whether it consed
less than BYTES (SBCL; elsewhere T), and whether it took less than SECONDS."
  `(let ((start (get-internal-real-time))
         (consed #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0))
     (values (handler-case (progn ,@body :no-error)
               (error (c) (type-of c)))
             (< (- #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0 consed) ,bytes)
             (< (- (get-internal-real-time) start)
                (* ,seconds internal-time-units-per-second)))))

;;; #9: floats on every implementation, by their bits: extremes, -0.0,
;;; infinities, subnormals, NaN sign and payload.
(deftest-parametrize float-bytes
    ((hex size)
     :rows '(("ca00000000" 32) ("ca80000000" 32) ("ca3fc00000" 32) ("ca00000001" 32)
             ("ca807fffff" 32) ("ca7f7fffff" 32) ("ca7f800000" 32) ("caff800000" 32)
             ("ca7fc00000" 32) ("caffc12345" 32) ("ca7f800001" 32)
             ("cb0000000000000000" 64) ("cb8000000000000000" 64)
             ("cb3ff199999999999a" 64) ("cbc010666666666666" 64)
             ("cb0000000000000001" 64) ("cb800fffffffffffff" 64)
             ("cb7fefffffffffffff" 64) ("cb7ff0000000000000" 64)
             ("cbfff0000000000000" 64) ("cb7ff8000000000000" 64)
             ("cbfff8000012345678" 64) ("cb7ff0000000000001" 64)))
  (let ((x (decode (%hex hex))))
    (ok (typep x (if (= size 32) 'single-float 'double-float)))
    (ok (= (parse-integer hex :start 2 :radix 16) (binary-protocol:float-bits x size))
        "the value")
    (ok (equalp (%hex hex) (encode x)) "the bytes again")))

(deftest timestamp-msgpack-python-vectors
  (dolist (row (%fixture-rows "timestamps.txt"))
    (destructuring-bind (s ns hex) row
      (let ((seconds (parse-integer s))
            (nanoseconds (parse-integer ns)))
        (let ((ts (decode (%hex hex))))
          (ok (and (msgpack-timestamp-p ts)
                   (= seconds (msgpack-timestamp-seconds ts))
                   (= nanoseconds (msgpack-timestamp-nanoseconds ts)))
              (format nil "decode ~a" hex)))
        (ok (equalp (%hex hex) (encode (make-msgpack-timestamp seconds nanoseconds)))
            (format nil "encode ~a" hex))))))

(deftest timestamp-round-trip-signed
  (dolist (seconds (list -1 -2 (- (expt 2 40)) (expt 2 34) (1- (expt 2 34)) (- (expt 2 63))))
    (let ((back (decode (encode (make-msgpack-timestamp seconds 5)))))
      (ok (= seconds (msgpack-timestamp-seconds back)) (princ-to-string seconds))
      (ok (= 5 (msgpack-timestamp-nanoseconds back))))))

(deftest timestamp-malformed
  ;; ext -1 of a length that is no timestamp
  (ok (signals (decode (%hex "c703ff010203")) 'messagepack-parse-error))
  ;; timestamp 64 / 96 with nanoseconds >= 10^9
  (ok (signals (decode (%hex "d7ffffffffff00000000")) 'messagepack-parse-error))
  (ok (signals (decode (%hex "c70cff3b9aca000000000000000000")) 'messagepack-parse-error))
  ;; encode refuses what the format cannot hold
  (ok (signals (encode (make-msgpack-timestamp 0 1000000000)) 'messagepack-encode-error))
  (ok (signals (encode (make-msgpack-timestamp 0 -1)) 'messagepack-encode-error))
  (ok (signals (encode (make-msgpack-timestamp (expt 2 63) 0)) 'messagepack-encode-error)))

(deftest declared-length-checked-before-allocation
  (dolist (hex '("ddffffffff" "dd01000000" "dcffff" "dfffffffff" "deffff" "9f" "8f01"
                 "c6ffffffff" "dbffffffff" "c9ffffffff01"))
    (multiple-value-bind (type small fast) (%bounded () (decode (%hex hex)))
      (ok (eq type 'messagepack-parse-error) hex)
      (ok small (format nil "~a conses < 1 MB" hex))
      (ok fast (format nil "~a under 2 s" hex)))))

(deftest nesting-limit
  (ok (= 512 *messagepack-max-depth*))
  ;; 100,000 nested arrays: the limit, not the control stack
  (multiple-value-bind (type small fast)
      (%bounded () (decode (%nested #x91 100000 #(0))))
    (ok (eq type 'messagepack-parse-limit-error))
    (ok small)
    (ok fast))
  ;; nested maps count too
  (ok (signals (decode (%nested #x81 600 #(0 0)) :max-depth 512) 'messagepack-parse-limit-error))
  (ok (signals (decode (%nested #x91 3 #(0)) :max-depth 2) 'messagepack-parse-error))
  (let ((c (handler-case (decode (%nested #x91 3 #(0)) :max-depth 2)
             (messagepack-parse-limit-error (c) c))))
    (ok (eq :max-depth (messagepack-limit-error-limit c)))
    (ok (= 2 (messagepack-limit-error-value c))))
  ;; at the limit, and with the limit off
  (ok (%lisp= #(#(0)) (decode (%nested #x91 2 #(0)) :max-depth 2)))
  (ok (= 600 (loop for v = (decode (%nested #x91 600 #(0)) :max-depth nil)
                     then (aref v 0)
                   while (vectorp v)
                   count t)))
  (let ((*messagepack-max-depth* 2))
    (ok (signals (decode (%nested #x91 3 #(0))) 'messagepack-parse-limit-error))))

(deftest nesting-limit-use-value
  ;; USE-VALUE replaces the too-deep item; the rest of the input still decodes.
  (let ((value (handler-bind ((messagepack-parse-limit-error
                                (lambda (c) (use-value :deep c))))
                 (decode (%hex "92 91 91 92 01 81 a1 61 02 03") :max-depth 2))))
    (ok (%lisp= #(#(:deep) 3) value))))

(deftest malformed-input-is-a-parse-error
  (ok (signals (decode (%hex "c1")) 'messagepack-parse-error))
  (ok (signals (decode (%hex "a2c328")) 'messagepack-parse-error))
  (ok (signals (decode (%hex "d902c328")) 'messagepack-parse-error))
  (let ((c (handler-case (decode (%hex "a2c328"))
             (messagepack-parse-error (c) c))))
    (ok (typep (messagepack-error-cause c) 'error))))
