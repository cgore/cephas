;;;; Copyright (c) 2026, Christopher Mark Gore,
;;;; Soli Deo Gloria,
;;;; All rights reserved.
;;;;
;;;; 22 Forest Glade Court, Saint Charles, Missouri 63304 USA.
;;;; Web: http://cgore.com
;;;; Email: cgore@cgore.com
;;;;
;;;; Redistribution and use in source and binary forms, with or without
;;;; modification, are permitted provided that the following conditions are met:
;;;;
;;;;     * Redistributions of source code must retain the above copyright
;;;;       notice, this list of conditions and the following disclaimer.
;;;;
;;;;     * Redistributions in binary form must reproduce the above copyright
;;;;       notice, this list of conditions and the following disclaimer in the
;;;;       documentation and/or other materials provided with the distribution.
;;;;
;;;;     * Neither the name of Christopher Mark Gore nor the names of other
;;;;       contributors may be used to endorse or promote products derived from
;;;;       this software without specific prior written permission.
;;;;
;;;; THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS"
;;;; AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
;;;; IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE
;;;; ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE
;;;; LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR
;;;; CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF
;;;; SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS
;;;; INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN
;;;; CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE)
;;;; ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE
;;;; POSSIBILITY OF SUCH DAMAGE.

(defpackage :cephas/octet
  (:use
    :common-lisp
    :sigma/behave)
  (:export
    :octet
    :end-of-octets
    :end-of-octets-source
    :octet-range-error
    :octet-range-error-value
    :octet-range-error-bits
    :octet-range-error-signed
    :octet-index-error
    :octet-index-error-index
    :octet-index-error-length
    :utf8-error
    :utf8-error-reason
    :utf8-error-index
    :octet-buffer
    :make-octet-buffer
    :octet-buffer?
    :octet-buffer-from-octets
    :octet-buffer-contents
    :octet-index
    :octet-length
    :read-u8
    :read-u16
    :read-u32
    :read-u64
    :read-i8
    :read-i16
    :read-i32
    :read-i64
    :read-f32
    :read-f64
    :read-octets
    :skip-octets
    :write-u8
    :write-u16
    :write-u32
    :write-u64
    :write-i8
    :write-i16
    :write-i32
    :write-i64
    :write-f32
    :write-f64
    :write-octets
    :encode-utf8
    :decode-utf8))
(in-package :cephas/octet)

(deftype octet ()
  "An integer from 0 through 255."
  '(unsigned-byte 8))

(behavior 'octet
  (should-be-true (typep 0 'octet))
  (should-be-true (typep 255 'octet))
  (should-be-false (typep -1 'octet))
  (should-be-false (typep 256 'octet))
  (should-be-false (typep 1.0 'octet)))

(define-condition end-of-octets (error)
  ((source :initarg :source :reader end-of-octets-source))
  (:documentation "Signaled when a read passes the last octet of a source.")
  (:report (lambda (condition stream)
             (format stream "End of octets while reading ~S."
                     (end-of-octets-source condition)))))

(define-condition octet-range-error (error)
  ((value :initarg :value :reader octet-range-error-value)
   (bits :initarg :bits :reader octet-range-error-bits)
   (signed :initarg :signed :initform nil :reader octet-range-error-signed))
  (:documentation "Signaled when an integer does not fit in the requested width.")
  (:report (lambda (condition stream)
             (let ((bits (octet-range-error-bits condition))
                   (value (octet-range-error-value condition)))
               (if (zerop bits)
                   (format stream "~A is not a valid octet count." value)
                   (format stream "~A does not fit in a ~D-bit ~A integer."
                           value
                           bits
                           (if (octet-range-error-signed condition)
                               "signed"
                               "unsigned")))))))

(define-condition octet-index-error (error)
  ((index :initarg :index :reader octet-index-error-index)
   (length :initarg :length :reader octet-index-error-length))
  (:documentation "Signaled when a read position falls outside a source.")
  (:report (lambda (condition stream)
             (let ((index (octet-index-error-index condition)))
               (if index
                   (format stream "Octet index ~A is outside 0 through ~A."
                           index
                           (octet-index-error-length condition))
                   (format stream "The octet source has no position."))))))

(define-condition utf8-error (error)
  ((reason :initarg :reason :reader utf8-error-reason)
   (index :initarg :index :initform nil :reader utf8-error-index))
  (:documentation "Signaled when a UTF-8 sequence is not valid Unicode.")
  (:report (lambda (condition stream)
             (format stream "Invalid UTF-8~@[ at index ~A~]: ~A"
                     (utf8-error-index condition)
                     (utf8-error-reason condition)))))

(defun signals? (condition function)
  "True when FUNCTION signals a condition of type CONDITION."
  (handler-case
      (progn
        (funcall function)
        nil)
    (condition (caught)
      (if (typep caught condition)
          t
          (error caught)))))

(defstruct (octet-buffer (:predicate octet-buffer?))
  "A growable vector of octets and a read index.

Writes append at the end.  Reads consume from the index, which starts at zero, so the buffer can be reread by setting the index back to zero."
  (octets (make-array 0
                      :element-type '(unsigned-byte 8)
                      :adjustable t
                      :fill-pointer t)
          :type (vector (unsigned-byte 8))
          :read-only t)
  (index 0 :type (integer 0)))

(defmethod print-object ((buffer octet-buffer) stream)
  "Print BUFFER as its read index and stored length."
  (print-unreadable-object (buffer stream :type t :identity nil)
    (format stream "~D/~D"
            (octet-buffer-index buffer)
            (length (octet-buffer-octets buffer)))))

(behavior 'print-object
  (let ((text (princ-to-string (make-octet-buffer))))
    (should-be-true (search "OCTET-BUFFER" text))
    (should-be-true (search "0/0" text))))

(defgeneric read-u8 (source)
  (:documentation "Read one octet from SOURCE.  Signal END-OF-OCTETS when SOURCE has no octet left.  A wider read that runs out of octets keeps the octets it already consumed."))

(defmethod read-u8 ((source octet-buffer))
  (let ((index (octet-buffer-index source))
        (octets (octet-buffer-octets source)))
    (when (>= index (length octets))
      (error 'end-of-octets :source source))
    (setf (octet-buffer-index source) (1+ index))
    (aref octets index)))

(defmethod read-u8 ((source stream))
  (let ((byte (read-byte source nil nil)))
    (unless byte
      (error 'end-of-octets :source source))
    byte))

(behavior 'read-u8
  (let ((buffer (make-octet-buffer)))
    (should-be-true (signals? 'end-of-octets (lambda () (read-u8 buffer))))
    (should-be-true
      (handler-case
          (progn (read-u8 buffer) nil)
        (end-of-octets (condition)
          (eq (end-of-octets-source condition) buffer))))))

(defgeneric write-u8 (source octet)
  (:documentation "Write OCTET to SOURCE.  SOURCE is an octet buffer or a stream whose element type is (UNSIGNED-BYTE 8).  Signal OCTET-RANGE-ERROR when OCTET is outside 0 through 255."))

(defmethod write-u8 ((source octet-buffer) octet)
  (unless (typep octet 'octet)
    (error 'octet-range-error :value octet :bits 8 :signed nil))
  (vector-push-extend octet (octet-buffer-octets source))
  octet)

(defmethod write-u8 ((source stream) octet)
  (unless (typep octet 'octet)
    (error 'octet-range-error :value octet :bits 8 :signed nil))
  (write-byte octet source)
  octet)

(behavior 'write-u8
  (let ((buffer (make-octet-buffer)))
    (should= (write-u8 buffer 0) 0)
    (should= (write-u8 buffer 255) 255)
    (should-be-true (signals? 'octet-range-error
                              (lambda () (write-u8 buffer 256))))
    (should-be-true (signals? 'octet-range-error
                              (lambda () (write-u8 buffer -1))))
    (should= (length (octet-buffer-octets buffer)) 2)))

(defgeneric octet-index (source)
  (:documentation "Return the read position of SOURCE."))

(defmethod octet-index ((source octet-buffer))
  (octet-buffer-index source))

(defmethod octet-index ((source stream))
  (or (file-position source)
      (error 'octet-index-error :index nil :length nil)))

(defgeneric (setf octet-index) (new-index source)
  (:documentation "Set the read position of SOURCE to NEW-INDEX.  The position may be one past the last stored octet."))

(defmethod (setf octet-index) (new-index (source octet-buffer))
  (let ((stored (length (octet-buffer-octets source))))
    (unless (and (integerp new-index) (<= 0 new-index stored))
      (error 'octet-index-error :index new-index :length stored))
    (setf (octet-buffer-index source) new-index)))

(defmethod (setf octet-index) (new-index (source stream))
  (unless (and (integerp new-index) (>= new-index 0))
    (error 'octet-index-error :index new-index :length nil))
  (unless (file-position source new-index)
    (error 'octet-index-error
           :index new-index
           :length (ignore-errors (file-length source))))
  new-index)

(defgeneric octet-length (source)
  (:documentation "Return the number of octets stored in SOURCE."))

(defmethod octet-length ((source octet-buffer))
  (length (octet-buffer-octets source)))

(defmethod octet-length ((source file-stream))
  (file-length source))

(behavior 'octet-index
  (let ((buffer (make-octet-buffer)))
    (should-be-true (octet-buffer? buffer))
    (should-be-false (octet-buffer? 0))
    (should= (octet-index buffer) 0)
    (should= (octet-length buffer) 0)
    (write-u8 buffer 7)
    (should= (read-u8 buffer) 7)
    (should= (octet-index buffer) 1)
    (should= (setf (octet-index buffer) 0) 0)
    (should= (read-u8 buffer) 7)
    (should-be-true (signals? 'octet-index-error
                              (lambda () (setf (octet-index buffer) 2))))
    (should-be-true (signals? 'octet-index-error
                              (lambda () (setf (octet-index buffer) -1))))
    (handler-case
        (setf (octet-index buffer) 2)
      (octet-index-error (condition)
        (should= (octet-index-error-index condition) 2)
        (should= (octet-index-error-length condition) 1)))))

(defun octet-buffer-from-octets (octets)
  "Return an octet buffer whose contents are OCTETS, read from the start."
  (make-octet-buffer
   :octets (make-array (length octets)
                       :element-type '(unsigned-byte 8)
                       :adjustable t
                       :fill-pointer (length octets)
                       :initial-contents octets)
   :index 0))

(behavior 'octet-buffer-from-octets
  (let ((buffer (octet-buffer-from-octets '(4 5 6))))
    (should= (octet-length buffer) 3)
    (should= (octet-index buffer) 0)
    (should= (read-u8 buffer) 4)
    (should= (read-u8 buffer) 5)
    (should= (read-u8 buffer) 6)))

(defun octet-buffer-contents (buffer)
  "Return a simple vector of the octets stored in BUFFER.  Later writes do not change the returned vector."
  (let ((octets (octet-buffer-octets buffer)))
    (make-array (length octets)
                :element-type '(unsigned-byte 8)
                :initial-contents octets)))

(behavior 'octet-buffer-contents
  (let ((buffer (make-octet-buffer)))
    (write-u8 buffer 1)
    (let ((contents (octet-buffer-contents buffer)))
      (write-u8 buffer 2)
      (should-equalp contents #(1))
      (should-equalp (octet-buffer-contents buffer) #(1 2)))))

(defun read-unsigned (source bits)
  "Read a little-endian unsigned integer of BITS bits from SOURCE."
  (let ((value 0))
    (loop for shift from 0 below bits by 8
          do (setf value (logior value (ash (read-u8 source) shift))))
    value))

(defun write-unsigned (source value bits)
  "Write VALUE to SOURCE as a little-endian unsigned integer of BITS bits."
  (unless (and (integerp value) (<= 0 value (1- (ash 1 bits))))
    (error 'octet-range-error :value value :bits bits :signed nil))
  (loop for shift from 0 below bits by 8
        do (write-u8 source (ldb (byte 8 shift) value)))
  value)

(defun read-signed (source bits)
  "Read a little-endian two's-complement integer of BITS bits from SOURCE."
  (let ((value (read-unsigned source bits)))
    (if (logbitp (1- bits) value)
        (- value (ash 1 bits))
        value)))

(defun write-signed (source value bits)
  "Write VALUE to SOURCE as a little-endian two's-complement integer of BITS bits."
  (let ((limit (ash 1 (1- bits))))
    (unless (and (integerp value) (<= (- limit) value (1- limit)))
      (error 'octet-range-error :value value :bits bits :signed t)))
  (write-unsigned source (ldb (byte bits 0) value) bits))

(defun read-u16 (source)
  "Read a little-endian unsigned 16-bit integer from SOURCE."
  (read-unsigned source 16))

(behavior 'read-u16
  (let ((buffer (octet-buffer-from-octets '(#x02 #x01))))
    (should= (read-u16 buffer) #x0102))
  (let ((buffer (octet-buffer-from-octets '(#xff #xff))))
    (should= (read-u16 buffer) 65535))
  (let ((buffer (octet-buffer-from-octets '(1))))
    (should-be-true (signals? 'end-of-octets (lambda () (read-u16 buffer))))
    (should= (octet-index buffer) 1)))

(defun write-u16 (source value)
  "Write a little-endian unsigned 16-bit integer VALUE to SOURCE."
  (write-unsigned source value 16))

(behavior 'write-u16
  (let ((buffer (make-octet-buffer)))
    (should= (write-u16 buffer #x0102) #x0102)
    (should-equalp (octet-buffer-contents buffer) #(#x02 #x01))
    (setf (octet-index buffer) 0)
    (should= (read-u16 buffer) #x0102)
    (should-be-true (signals? 'octet-range-error
                              (lambda () (write-u16 buffer 65536))))
    (should-be-true (signals? 'octet-range-error
                              (lambda () (write-u16 buffer -1))))
    (should= (octet-length buffer) 2)
    (let ((caught (handler-case
                      (write-u16 buffer -1)
                    (octet-range-error (condition) condition))))
      (should= (octet-range-error-value caught) -1)
      (should= (octet-range-error-bits caught) 16)
      (should-be-false (octet-range-error-signed caught)))))

(defun read-u32 (source)
  "Read a little-endian unsigned 32-bit integer from SOURCE."
  (read-unsigned source 32))

(behavior 'read-u32
  (let ((buffer (octet-buffer-from-octets '(#x47 #x47 #x55 #x46))))
    (should= (read-u32 buffer) #x46554747))
  (let ((buffer (octet-buffer-from-octets '(#xff #xff #xff #xff))))
    (should= (read-u32 buffer) #xffffffff)))

(defun write-u32 (source value)
  "Write a little-endian unsigned 32-bit integer VALUE to SOURCE."
  (write-unsigned source value 32))

(behavior 'write-u32
  (let ((buffer (make-octet-buffer)))
    (write-u32 buffer #x46554747)
    (should-equalp (octet-buffer-contents buffer) #(#x47 #x47 #x55 #x46))
    (setf (octet-index buffer) 0)
    (should= (read-u32 buffer) #x46554747)
    (should-be-true (signals? 'octet-range-error
                              (lambda () (write-u32 buffer (ash 1 32)))))
    (should= (octet-length buffer) 4)))

(defun read-u64 (source)
  "Read a little-endian unsigned 64-bit integer from SOURCE."
  (read-unsigned source 64))

(behavior 'read-u64
  (let ((buffer (octet-buffer-from-octets
                 '(#x08 #x07 #x06 #x05 #x04 #x03 #x02 #x01))))
    (should= (read-u64 buffer) #x0102030405060708))
  (let ((buffer (octet-buffer-from-octets
                 '(#xff #xff #xff #xff #xff #xff #xff #xff))))
    (should= (read-u64 buffer) (1- (ash 1 64)))))

(defun write-u64 (source value)
  "Write a little-endian unsigned 64-bit integer VALUE to SOURCE."
  (write-unsigned source value 64))

(behavior 'write-u64
  (let ((buffer (make-octet-buffer)))
    (write-u64 buffer #x0102030405060708)
    (should-equalp (octet-buffer-contents buffer)
                   #(#x08 #x07 #x06 #x05 #x04 #x03 #x02 #x01))
    (setf (octet-index buffer) 0)
    (should= (read-u64 buffer) #x0102030405060708)
    (should-be-true (signals? 'octet-range-error
                              (lambda () (write-u64 buffer (ash 1 64)))))
    (should= (octet-length buffer) 8)))

(defun read-i8 (source)
  "Read a little-endian signed 8-bit integer from SOURCE."
  (read-signed source 8))

(behavior 'read-i8
  (should= (read-i8 (octet-buffer-from-octets '(0))) 0)
  (should= (read-i8 (octet-buffer-from-octets '(127))) 127)
  (should= (read-i8 (octet-buffer-from-octets '(128))) -128)
  (should= (read-i8 (octet-buffer-from-octets '(255))) -1))

(defun write-i8 (source value)
  "Write a little-endian signed 8-bit integer VALUE to SOURCE."
  (write-signed source value 8))

(behavior 'write-i8
  (let ((buffer (make-octet-buffer)))
    (write-i8 buffer -128)
    (write-i8 buffer 127)
    (write-i8 buffer -1)
    (should-equalp (octet-buffer-contents buffer) #(128 127 255))
    (setf (octet-index buffer) 0)
    (should= (read-i8 buffer) -128)
    (should= (read-i8 buffer) 127)
    (should= (read-i8 buffer) -1)
    (should-be-true (signals? 'octet-range-error
                              (lambda () (write-i8 buffer 128))))
    (should-be-true (signals? 'octet-range-error
                              (lambda () (write-i8 buffer -129))))
    (should= (octet-length buffer) 3)
    (let ((caught (handler-case
                      (write-i8 buffer 128)
                    (octet-range-error (condition) condition))))
      (should-be-true (octet-range-error-signed caught)))))

(defun read-i16 (source)
  "Read a little-endian signed 16-bit integer from SOURCE."
  (read-signed source 16))

(behavior 'read-i16
  (should= (read-i16 (octet-buffer-from-octets '(#xfe #xff))) -2)
  (should= (read-i16 (octet-buffer-from-octets '(#x00 #x80))) -32768)
  (should= (read-i16 (octet-buffer-from-octets '(#xff #x7f))) 32767))

(defun write-i16 (source value)
  "Write a little-endian signed 16-bit integer VALUE to SOURCE."
  (write-signed source value 16))

(behavior 'write-i16
  (let ((buffer (make-octet-buffer)))
    (write-i16 buffer -2)
    (should-equalp (octet-buffer-contents buffer) #(#xfe #xff))
    (should-be-true (signals? 'octet-range-error
                              (lambda () (write-i16 buffer 32768))))
    (should-be-true (signals? 'octet-range-error
                              (lambda () (write-i16 buffer -32769))))
    (should= (octet-length buffer) 2)))

(defun read-i32 (source)
  "Read a little-endian signed 32-bit integer from SOURCE."
  (read-signed source 32))

(behavior 'read-i32
  (should= (read-i32 (octet-buffer-from-octets '(#xff #xff #xff #xff))) -1)
  (should= (read-i32 (octet-buffer-from-octets '(#x00 #x00 #x00 #x80)))
           (- (ash 1 31)))
  (should= (read-i32 (octet-buffer-from-octets '(#xff #xff #xff #x7f)))
           (1- (ash 1 31))))

(defun write-i32 (source value)
  "Write a little-endian signed 32-bit integer VALUE to SOURCE."
  (write-signed source value 32))

(behavior 'write-i32
  (let ((buffer (make-octet-buffer)))
    (write-i32 buffer -1)
    (write-i32 buffer (- (ash 1 31)))
    (setf (octet-index buffer) 0)
    (should= (read-i32 buffer) -1)
    (should= (read-i32 buffer) (- (ash 1 31)))
    (should-be-true (signals? 'octet-range-error
                              (lambda () (write-i32 buffer (ash 1 31)))))
    (should= (octet-length buffer) 8)))

(defun read-i64 (source)
  "Read a little-endian signed 64-bit integer from SOURCE."
  (read-signed source 64))

(behavior 'read-i64
  (should= (read-i64 (octet-buffer-from-octets
                      '(#xff #xff #xff #xff #xff #xff #xff #xff)))
           -1)
  (should= (read-i64 (octet-buffer-from-octets
                      '(#x00 #x00 #x00 #x00 #x00 #x00 #x00 #x80)))
           (ash -1 63)))

(defun write-i64 (source value)
  "Write a little-endian signed 64-bit integer VALUE to SOURCE."
  (write-signed source value 64))

(behavior 'write-i64
  (let ((buffer (make-octet-buffer)))
    (write-i64 buffer (ash -1 63))
    (write-i64 buffer (1- (ash 1 63)))
    (should-equalp (subseq (octet-buffer-contents buffer) 0 8)
                   #(0 0 0 0 0 0 0 #x80))
    (setf (octet-index buffer) 0)
    (should= (read-i64 buffer) (ash -1 63))
    (should= (read-i64 buffer) (1- (ash 1 63)))
    (should-be-true (signals? 'octet-range-error
                              (lambda () (write-i64 buffer (ash 1 63)))))
    (should= (octet-length buffer) 16)))

(defun nan-float? (float)
  "True when FLOAT is an IEEE NaN."
  #+sbcl (sb-ext:float-nan-p float)
  #-sbcl (/= float float))

(defun infinite-float? (float)
  "True when FLOAT is an IEEE infinity."
  #+sbcl (sb-ext:float-infinity-p float)
  #-sbcl (and (= float (* 2 float))
              (not (zerop float))))

(behavior 'nan-float?
  #+sbcl
  (progn
    (should-be-true (nan-float? (sb-kernel:make-single-float #x7fc00000)))
    (should-be-false (nan-float? 0.0))
    (should-be-true (infinite-float? sb-ext:single-float-positive-infinity))
    (should-be-true (infinite-float? sb-ext:double-float-negative-infinity))
    (should-be-false (infinite-float? 1.0d0))
    (should-be-false (infinite-float? 0.0))))

(defun finite-single-float-bits (float)
  "Return the IEEE binary32 bit pattern of a finite non-zero FLOAT.

INTEGER-DECODE-FLOAT returns significand * 2^exponent.  The significand is shifted so its top bit sits at the hidden bit.  The bits below that are the stored fraction."
  (let ((sign (if (minusp (float-sign float)) 1 0)))
    (multiple-value-bind (significand exponent)
        (integer-decode-float (float (abs float) 1.0))
      (let* ((precision (integer-length significand))
             (shift (- 24 precision))
             (unbiased (+ exponent (- shift) 23))
             (stored (+ unbiased 127)))
        (cond
          ((<= stored 0)
           (let* ((frac-shift (+ exponent 149))
                  (frac (if (minusp frac-shift)
                            0
                            (ash significand frac-shift))))
             (unless (<= 0 frac #x7fffff)
               (error "Subnormal fraction ~A does not fit." frac))
             (logior (ash sign 31) frac)))
          (t
           (logior (ash sign 31)
                   (ash stored 23)
                   (ldb (byte 23 0) (ash significand shift)))))))))

(defun finite-double-float-bits (float)
  "Return the IEEE binary64 bit pattern of a finite non-zero FLOAT.

INTEGER-DECODE-FLOAT returns significand * 2^exponent.  The significand is shifted so its top bit sits at the hidden bit.  The bits below that are the stored fraction."
  (let ((sign (if (minusp (float-sign float)) 1 0)))
    (multiple-value-bind (significand exponent)
        (integer-decode-float (float (abs float) 1.0d0))
      (let* ((precision (integer-length significand))
             (shift (- 53 precision))
             (unbiased (+ exponent (- shift) 52))
             (stored (+ unbiased 1023)))
        (cond
          ((<= stored 0)
           (let* ((frac-shift (+ exponent 1074))
                  (frac (if (minusp frac-shift)
                            0
                            (ash significand frac-shift))))
             (unless (<= 0 frac (1- (ash 1 52)))
               (error "Subnormal fraction ~A does not fit." frac))
             (logior (ash sign 63) frac)))
          (t
           (logior (ash sign 63)
                   (ash stored 52)
                   (ldb (byte 52 0) (ash significand shift)))))))))

(defun single-float-bits (float)
  "Return the IEEE binary32 bit pattern of FLOAT."
  (let ((x (float float 1.0)))
    (cond
      ((nan-float? x)
       #+sbcl (ldb (byte 32 0) (sb-kernel:single-float-bits x))
       #-sbcl #x7fc00000)
      ((zerop x)
       (if (minusp (float-sign x)) #x80000000 0))
      ((infinite-float? x)
       (logior (if (minusp (float-sign x)) #x80000000 0)
               #x7f800000))
      (t
       (finite-single-float-bits x)))))

(defun double-float-bits (float)
  "Return the IEEE binary64 bit pattern of FLOAT."
  (let ((x (float float 1.0d0)))
    (cond
      ((nan-float? x)
       #+sbcl (ldb (byte 64 0) (sb-kernel:double-float-bits x))
       #-sbcl #x7ff8000000000000)
      ((zerop x)
       (if (minusp (float-sign x)) #x8000000000000000 0))
      ((infinite-float? x)
       (logior (if (minusp (float-sign x)) (ash 1 63) 0)
               (ash 2047 52)))
      (t
       (finite-double-float-bits x)))))

(defun make-single-infinity (sign)
  "Return an IEEE binary32 infinity.  SIGN is 0 for positive and 1 for negative."
  (if (zerop sign)
      #+sbcl sb-ext:single-float-positive-infinity
      #-sbcl (scale-float 1.0 128)
      #+sbcl sb-ext:single-float-negative-infinity
      #-sbcl (- (scale-float 1.0 128))))

(defun make-double-infinity (sign)
  "Return an IEEE binary64 infinity.  SIGN is 0 for positive and 1 for negative."
  (if (zerop sign)
      #+sbcl sb-ext:double-float-positive-infinity
      #-sbcl (scale-float 1.0d0 1024)
      #+sbcl sb-ext:double-float-negative-infinity
      #-sbcl (- (scale-float 1.0d0 1024))))

(defun make-signed-word (bits width)
  "Return BITS as a signed integer of WIDTH bits."
  (let ((word (ldb (byte width 0) bits)))
    (if (logbitp (1- width) word)
        (- word (ash 1 width))
        word)))

(defun make-single-nan (bits)
  "Return an IEEE binary32 NaN with bit pattern BITS."
  #+sbcl (sb-kernel:make-single-float (make-signed-word bits 32))
  #-sbcl (declare (ignore bits))
  #-sbcl (error 'octet-range-error :value bits :bits 32 :signed nil))

(defun make-double-nan (bits)
  "Return an IEEE binary64 NaN with bit pattern BITS."
  #+sbcl
  (sb-kernel:make-double-float (make-signed-word (ash bits -32) 32)
                               (ldb (byte 32 0) bits))
  #-sbcl (declare (ignore bits))
  #-sbcl (error 'octet-range-error :value bits :bits 64 :signed nil))

(defun bits-to-single-float (bits)
  "Return the IEEE binary32 float encoded by BITS."
  (let* ((bits (ldb (byte 32 0) bits))
         (sign (ldb (byte 1 31) bits))
         (exponent (ldb (byte 8 23) bits))
         (fraction (ldb (byte 23 0) bits)))
    (cond
      ((= exponent 255)
       (if (zerop fraction)
           (make-single-infinity sign)
           (make-single-nan bits)))
      ((zerop exponent)
       (if (zerop fraction)
           (if (zerop sign) 0.0 (float-sign -1.0 0.0))
           (let ((magnitude (scale-float (float fraction 1.0) -149)))
             (if (zerop sign) magnitude (- magnitude)))))
      (t
       (let ((magnitude
               (scale-float (+ 1.0 (scale-float (float fraction 1.0) -23))
                            (- exponent 127))))
         (if (zerop sign) magnitude (- magnitude)))))))

(defun bits-to-double-float (bits)
  "Return the IEEE binary64 float encoded by BITS."
  (let* ((bits (ldb (byte 64 0) bits))
         (sign (ldb (byte 1 63) bits))
         (exponent (ldb (byte 11 52) bits))
         (fraction (ldb (byte 52 0) bits)))
    (cond
      ((= exponent 2047)
       (if (zerop fraction)
           (make-double-infinity sign)
           (make-double-nan bits)))
      ((zerop exponent)
       (if (zerop fraction)
           (if (zerop sign) 0.0d0 (float-sign -1.0d0 0.0d0))
           (let ((magnitude (scale-float (float fraction 1.0d0) -1074)))
             (if (zerop sign) magnitude (- magnitude)))))
      (t
       (let ((magnitude
               (scale-float (+ 1.0d0 (scale-float (float fraction 1.0d0) -52))
                            (- exponent 1023))))
         (if (zerop sign) magnitude (- magnitude)))))))

(behavior 'single-float-bits
  (should= (single-float-bits 0.0) 0)
  (should= (single-float-bits -0.0) #x80000000)
  (should= (single-float-bits 1.0) #x3f800000)
  (should= (single-float-bits -2.0) #xc0000000)
  (should= (single-float-bits 0.5) #x3f000000)
  (should= (single-float-bits (scale-float 1.0 -149)) 1)
  (should= (single-float-bits most-positive-single-float) #x7f7fffff)
  (should= (bits-to-single-float #x3f800000) 1.0)
  (should= (bits-to-single-float 1) (scale-float 1.0 -149))
  (should-be-true (minusp (float-sign (bits-to-single-float #x80000000))))
  (should-be-true (zerop (bits-to-single-float #x80000000)))
  #+sbcl
  (should-be-true (infinite-float? (bits-to-single-float #x7f800000)))
  #+sbcl
  (should-be-true (infinite-float? (bits-to-single-float #xff800000)))
  #+sbcl
  (should-be-true (nan-float? (bits-to-single-float #x7fc00000)))
  #+sbcl
  (dolist (value (list 0.0 -0.0 1.0 -2.0 0.5
                       most-positive-single-float
                       most-negative-single-float
                       least-positive-single-float
                       least-positive-normalized-single-float
                       least-negative-single-float
                       (float 0.1 1.0)))
    (let ((got (single-float-bits value))
          (expected (ldb (byte 32 0)
                         (sb-kernel:single-float-bits (float value 1.0)))))
      (assert (= got expected) ()
              "single-float-bits of ~A is #x~X, expected #x~X."
              value got expected))))

(behavior 'double-float-bits
  (should= (double-float-bits 0.0d0) 0)
  (should= (double-float-bits -0.0d0) #x8000000000000000)
  (should= (double-float-bits 1.0d0) #x3ff0000000000000)
  (should= (double-float-bits -2.0d0) #xc000000000000000)
  (should= (bits-to-double-float #x3ff0000000000000) 1.0d0)
  (should-be-true (minusp (float-sign (bits-to-double-float #x8000000000000000))))
  (should-be-true (zerop (bits-to-double-float #x8000000000000000)))
  #+sbcl
  (should-be-true (infinite-float? (bits-to-double-float #x7ff0000000000000)))
  #+sbcl
  (should-be-true (nan-float? (bits-to-double-float #x7ff8000000000000)))
  #+sbcl
  (dolist (value (list 0.0d0 -0.0d0 1.0d0 -2.0d0 0.5d0
                       most-positive-double-float
                       most-negative-double-float
                       least-positive-double-float
                       least-positive-normalized-double-float
                       least-negative-double-float
                       (float 0.1 1.0d0)))
    (let ((got (double-float-bits value))
          (expected (ldb (byte 64 0) (sb-kernel:double-float-bits value))))
      (assert (= got expected) ()
              "double-float-bits of ~A is #x~X, expected #x~X."
              value got expected))))

(defun read-f32 (source)
  "Read a little-endian IEEE binary32 float from SOURCE."
  (bits-to-single-float (read-u32 source)))

(defun write-f32 (source value)
  "Write VALUE to SOURCE as a little-endian IEEE binary32 float."
  (write-u32 source (single-float-bits value))
  value)

(behavior 'read-f32
  (let ((buffer (make-octet-buffer)))
    (write-f32 buffer 1.0)
    (write-f32 buffer -2.0)
    (write-f32 buffer -0.0)
    (should-equalp (octet-buffer-contents buffer)
                   #(0 0 #x80 #x3f
                     0 0 0 #xc0
                     0 0 0 #x80))
    (setf (octet-index buffer) 0)
    (should= (read-f32 buffer) 1.0)
    (should= (read-f32 buffer) -2.0)
    (let ((negative-zero (read-f32 buffer)))
      (should-be-true (zerop negative-zero))
      (should-be-true (minusp (float-sign negative-zero)))))
  #+sbcl
  (let ((buffer (make-octet-buffer)))
    (write-f32 buffer sb-ext:single-float-positive-infinity)
    (write-f32 buffer (bits-to-single-float #x7fc00000))
    (setf (octet-index buffer) 0)
    (should-be-true (infinite-float? (read-f32 buffer)))
    (should-be-true (nan-float? (read-f32 buffer)))
    (should-equalp (octet-buffer-contents buffer)
                   #(0 0 #x80 #x7f
                     0 0 #xc0 #x7f))))

(defun read-f64 (source)
  "Read a little-endian IEEE binary64 float from SOURCE."
  (bits-to-double-float (read-u64 source)))

(defun write-f64 (source value)
  "Write VALUE to SOURCE as a little-endian IEEE binary64 float."
  (write-u64 source (double-float-bits value))
  value)

(behavior 'read-f64
  (let ((buffer (make-octet-buffer)))
    (write-f64 buffer 1.0d0)
    (write-f64 buffer -0.0d0)
    (should-equalp (subseq (octet-buffer-contents buffer) 0 8)
                   #(0 0 0 0 0 0 #xf0 #x3f))
    (setf (octet-index buffer) 0)
    (should= (read-f64 buffer) 1.0d0)
    (let ((negative-zero (read-f64 buffer)))
      (should-be-true (zerop negative-zero))
      (should-be-true (minusp (float-sign negative-zero)))))
  (let ((buffer (make-octet-buffer)))
    (write-f32 buffer 1.0d0)
    (should-equalp (octet-buffer-contents buffer) #(0 0 #x80 #x3f))))

(defun read-octets (source count)
  "Read COUNT octets from SOURCE and return them as a simple vector."
  (unless (and (integerp count) (>= count 0))
    (error 'octet-range-error :value count :bits 0 :signed nil))
  (let ((octets (make-array count :element-type '(unsigned-byte 8))))
    (loop for index from 0 below count
          do (setf (aref octets index) (read-u8 source)))
    octets))

(behavior 'read-octets
  (let ((buffer (octet-buffer-from-octets '(9 8 7 6))))
    (should-equalp (read-octets buffer 0) #())
    (should= (octet-index buffer) 0)
    (should-equalp (read-octets buffer 3) #(9 8 7))
    (should= (octet-index buffer) 3)
    (should-be-true (signals? 'end-of-octets
                              (lambda () (read-octets buffer 2))))
    (should-be-true (signals? 'octet-range-error
                              (lambda () (read-octets buffer -1))))))

(defun write-octets (source octets)
  "Write each octet in OCTETS to SOURCE."
  (etypecase octets
    (vector
     (loop for octet across octets
           do (write-u8 source octet)))
    (list
     (loop for octet in octets
           do (write-u8 source octet))))
  octets)

(behavior 'write-octets
  (let ((buffer (make-octet-buffer)))
    (write-octets buffer '(1 2))
    (write-octets buffer #(3 4))
    (should-equalp (octet-buffer-contents buffer) #(1 2 3 4))
    (should-be-true (signals? 'octet-range-error
                              (lambda () (write-octets buffer #(1 300)))))
    (should= (octet-length buffer) 5)))

(defun skip-octets (source count)
  "Discard COUNT octets from SOURCE."
  (unless (and (integerp count) (>= count 0))
    (error 'octet-range-error :value count :bits 0 :signed nil))
  (let ((next (+ (octet-index source) count)))
    (setf (octet-index source) next))
  count)

(behavior 'skip-octets
  (let ((buffer (octet-buffer-from-octets '(1 2 3 4))))
    (should= (skip-octets buffer 0) 0)
    (should= (skip-octets buffer 2) 2)
    (should= (read-u8 buffer) 3)
    (should-be-true (signals? 'octet-index-error
                              (lambda () (skip-octets buffer 2))))
    (should-be-true (signals? 'octet-range-error
                              (lambda () (skip-octets buffer -1))))
    (should= (octet-index buffer) 3)))

(defun encode-utf8-code (code)
  "Return a list of the UTF-8 octets of the Unicode code point CODE."
  (cond
    ((or (not (integerp code)) (minusp code) (> code #x10ffff))
     (error 'utf8-error :reason "Code point is outside Unicode." :index nil))
    ((<= #xd800 code #xdfff)
     (error 'utf8-error :reason "Code point is a UTF-16 surrogate." :index nil))
    ((<= code #x7f)
     (list code))
    ((<= code #x7ff)
     (list (logior #xc0 (ldb (byte 5 6) code))
           (logior #x80 (ldb (byte 6 0) code))))
    ((<= code #xffff)
     (list (logior #xe0 (ldb (byte 4 12) code))
           (logior #x80 (ldb (byte 6 6) code))
           (logior #x80 (ldb (byte 6 0) code))))
    (t
     (list (logior #xf0 (ldb (byte 3 18) code))
           (logior #x80 (ldb (byte 6 12) code))
           (logior #x80 (ldb (byte 6 6) code))
           (logior #x80 (ldb (byte 6 0) code))))))

(behavior 'encode-utf8-code
  (should-equal (encode-utf8-code 0) '(0))
  (should-equal (encode-utf8-code #x7f) '(#x7f))
  (should-equal (encode-utf8-code #x80) '(#xc2 #x80))
  (should-equal (encode-utf8-code #x7ff) '(#xdf #xbf))
  (should-equal (encode-utf8-code #x800) '(#xe0 #xa0 #x80))
  (should-equal (encode-utf8-code #xffff) '(#xef #xbf #xbf))
  (should-equal (encode-utf8-code #x10000) '(#xf0 #x90 #x80 #x80))
  (should-equal (encode-utf8-code #x10ffff) '(#xf4 #x8f #xbf #xbf))
  (should-be-true (signals? 'utf8-error (lambda () (encode-utf8-code #xd800))))
  (should-be-true (signals? 'utf8-error (lambda () (encode-utf8-code #x110000))))
  (should-be-true (signals? 'utf8-error (lambda () (encode-utf8-code -1)))))

(defun encode-utf8 (string)
  "Return a simple vector of the UTF-8 octets of STRING."
  (let ((buffer (make-octet-buffer)))
    (loop for character across string
          do (write-octets buffer (encode-utf8-code (char-code character))))
    (octet-buffer-contents buffer)))

(behavior 'encode-utf8
  (should-equalp (encode-utf8 "") #())
  (should-equalp (encode-utf8 "GGUF") #(#x47 #x47 #x55 #x46))
  (should-equalp (encode-utf8 (string (code-char #xe9))) #(#xc3 #xa9))
  (should-equalp (encode-utf8 (string (code-char #x1d11e)))
                 #(#xf0 #x9d #x84 #x9e)))

(defun utf8-continuation (octets index end)
  "Return the low six bits of the continuation byte at INDEX."
  (when (>= index end)
    (error 'utf8-error :reason "UTF-8 sequence is truncated." :index index))
  (let ((byte (aref octets index)))
    (unless (= (ldb (byte 2 6) byte) 2)
      (error 'utf8-error
             :reason "UTF-8 continuation byte is missing."
             :index index))
    (ldb (byte 6 0) byte)))

(defun decode-utf8-code (octets index end)
  "Return the code point at INDEX and the index of the following octet."
  (let ((lead (aref octets index)))
    (cond
      ((< lead #x80)
       (values lead (1+ index)))
      ((<= lead #xc1)
       (error 'utf8-error :reason "UTF-8 lead byte is invalid." :index index))
      ((<= lead #xdf)
       (values (logior (ash (ldb (byte 5 0) lead) 6)
                       (utf8-continuation octets (1+ index) end))
               (+ index 2)))
      ((<= lead #xef)
       (let ((code (logior (ash (ldb (byte 4 0) lead) 12)
                           (ash (utf8-continuation octets (+ index 1) end) 6)
                           (utf8-continuation octets (+ index 2) end))))
         (when (or (< code #x800)
                   (<= #xd800 code #xdfff))
           (error 'utf8-error
                  :reason "UTF-8 sequence is overlong or a surrogate."
                  :index index))
         (values code (+ index 3))))
      ((<= lead #xf4)
       (let ((code (logior (ash (ldb (byte 3 0) lead) 18)
                           (ash (utf8-continuation octets (+ index 1) end) 12)
                           (ash (utf8-continuation octets (+ index 2) end) 6)
                           (utf8-continuation octets (+ index 3) end))))
         (when (or (< code #x10000) (> code #x10ffff))
           (error 'utf8-error
                  :reason "UTF-8 sequence is overlong or past Unicode."
                  :index index))
         (values code (+ index 4))))
      (t
       (error 'utf8-error :reason "UTF-8 lead byte is invalid." :index index)))))

(defun decode-utf8 (octets &key (start 0) (end nil))
  "Return the string whose UTF-8 encoding is OCTETS from START to END."
  (let* ((octets (coerce octets '(vector (unsigned-byte 8))))
         (end (or end (length octets)))
         (index start)
         (codes ()))
    (unless (and (integerp start) (integerp end) (<= 0 start end (length octets)))
      (error 'octet-range-error :value start :bits 0 :signed nil))
    (loop while (< index end)
          do (multiple-value-bind (code next)
                 (decode-utf8-code octets index end)
               (push code codes)
               (setf index next)))
    (map 'string #'code-char (nreverse codes))))

(behavior 'decode-utf8
  (should-equal (decode-utf8 #()) "")
  (should-equal (decode-utf8 #(#x47 #x47 #x55 #x46)) "GGUF")
  (should-equal (decode-utf8 #(#xc3 #xa9)) (string (code-char #xe9)))
  (should-equal (decode-utf8 #(#xf0 #x9d #x84 #x9e))
                (string (code-char #x1d11e)))
  (should-equal (decode-utf8 #(#x41 #xc3 #xa9) :start 1) (string (code-char #xe9)))
  (let ((text (map 'string #'code-char '(#x41 #xe9 #x3c0 #x1d11e))))
    (should-equal (decode-utf8 (encode-utf8 text)) text))
  (should-be-true (signals? 'utf8-error (lambda () (decode-utf8 #(#xc0 #xaf)))))
  (should-be-true (signals? 'utf8-error (lambda () (decode-utf8 #(#xe0 #x80 #x80)))))
  (should-be-true (signals? 'utf8-error
                            (lambda () (decode-utf8 #(#xf0 #x80 #x80 #x80)))))
  (should-be-true (signals? 'utf8-error (lambda () (decode-utf8 #(#xed #xa0 #x80)))))
  (should-be-true (signals? 'utf8-error
                            (lambda () (decode-utf8 #(#xf4 #x90 #x80 #x80)))))
  (should-be-true (signals? 'utf8-error (lambda () (decode-utf8 #(#xc3)))))
  (should-be-true (signals? 'utf8-error (lambda () (decode-utf8 #(#x80)))))
  (should-be-true (signals? 'utf8-error (lambda () (decode-utf8 #(#xff)))))
  (let ((caught (handler-case
                    (decode-utf8 #(#x80))
                  (utf8-error (condition) condition))))
    (should= (utf8-error-index caught) 0)
    (should-be-true (stringp (utf8-error-reason caught)))))

(behavior 'binary-stream
  (let ((path (merge-pathnames "cephas-octet-test.bin"
                               (uiop:temporary-directory))))
    (unwind-protect
         (progn
           (with-open-file (output path
                                   :direction :output
                                   :element-type '(unsigned-byte 8)
                                   :if-exists :supersede
                                   :if-does-not-exist :create)
             (write-u32 output #x46554747)
             (write-u64 output 3)
             (write-f32 output 1.0)
             (write-octets output (encode-utf8 "A"))
             (should= (octet-index output) 17))
           (with-open-file (input path
                                  :direction :input
                                  :element-type '(unsigned-byte 8))
             (should= (octet-length input) 17)
             (should= (octet-index input) 0)
             (should= (read-u32 input) #x46554747)
             (should= (read-u64 input) 3)
             (should= (read-f32 input) 1.0)
             (should-equalp (read-octets input 1) #(#x41))
             (should-be-true (signals? 'end-of-octets
                                       (lambda () (read-u8 input))))
             (setf (octet-index input) 0)
             (should= (read-u32 input) #x46554747)))
      (when (probe-file path)
        (delete-file path)))))
