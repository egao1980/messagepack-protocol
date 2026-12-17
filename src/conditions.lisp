(in-package #:messagepack-protocol)

(define-condition messagepack-error (error)
  ((message :initarg :message :reader messagepack-error-message :initform nil)
   (cause :initarg :cause :reader messagepack-error-cause :initform nil
          :documentation "The condition behind this one (invalid UTF-8), or NIL."))
  (:report (lambda (c s)
             (format s "MessagePack error~@[: ~a~]" (messagepack-error-message c)))))

(define-condition messagepack-encode-error (messagepack-error) ())

(define-condition messagepack-parse-error (messagepack-error) ())

(define-condition messagepack-limit-error (messagepack-error) ())

(define-condition messagepack-parse-limit-error (messagepack-parse-error messagepack-limit-error)
  ((limit :initarg :limit :reader messagepack-limit-error-limit :initform nil
          :documentation ":MAX-DEPTH.")
   (value :initarg :value :reader messagepack-limit-error-value :initform nil
          :documentation "The limit in force."))
  (:documentation "DECODE input exceeds a limit (see *MESSAGEPACK-MAX-DEPTH*).
A MESSAGEPACK-PARSE-ERROR and a MESSAGEPACK-LIMIT-ERROR. Signalled with a
USE-VALUE restart that puts a value in place of the item over the limit and
goes on after it."))
