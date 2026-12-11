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

(defpackage :cephas/gguf
  (:use
    :common-lisp
    :cephas/octet
    :cephas/model
    :sigma/behave)
  (:export
    :gguf-error
    :gguf-error-reason
    :gguf
    :gguf?
    :make-gguf
    :gguf-version
    :gguf-metadata
    :gguf-metadata-keys
    :gguf-tensors
    :gguf-alignment
    :gguf-data-offset
    :gguf-pathname
    :gguf-value
    :gguf-value?
    :gguf-value-type
    :gguf-value-value
    :gguf-bytes
    :gguf-bytes?
    :make-gguf-bytes
    :gguf-bytes-octets
    :gguf-array
    :gguf-array?
    :gguf-array-element-type
    :gguf-array-elements
    :gguf-tensor
    :gguf-tensor?
    :make-gguf-tensor
    :gguf-tensor-name
    :gguf-tensor-dimensions
    :gguf-tensor-type
    :gguf-tensor-offset
    :gguf-tensor-data
    :ggml-type
    :ggml-type-id
    :ggml-type-name
    :ggml-type-size
    :ggml-type-block
    :ggml-nbytes
    :gguf-meta
    :gguf-meta?
    :read-gguf
    :write-gguf
    :gguf-tensor-octets
    :gguf-model-spec))
(in-package :cephas/gguf)

(defconstant +gguf-magic+ #x46554747
  "The little-endian integer whose bytes are G, G, U, F.")

(defconstant +gguf-default-alignment+ 32)

(defconstant +gguf-max-bytes+ (* 64 1024 1024))

(defconstant +gguf-max-count+ (* 16 1024 1024))

(defconstant +gguf-max-dimensions+ 8)

(defparameter +gguf-value-types+
  #(:uint8 :int8 :uint16 :int16 :uint32 :int32
    :float32 :bool :string :array :uint64 :int64 :float64))

(define-condition gguf-error (error)
  ((reason :initarg :reason :reader gguf-error-reason))
  (:documentation "Signaled when a GGUF container cannot be read or written.")
  (:report (lambda (condition stream)
             (format stream "~A" (gguf-error-reason condition)))))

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

(defstruct ggml-type
  "The storage size of one GGML tensor type.

SIZE is the number of octets in one block.  BLOCK is the number of elements in that block."
  id
  name
  size
  block)

(defvar *ggml-types-by-id* (make-hash-table))

(defvar *ggml-types-by-name* (make-hash-table))

(dolist (row '((0 :f32 4 1)
               (1 :f16 2 1)
               (2 :q4_0 18 32)
               (3 :q4_1 20 32)
               (6 :q5_0 22 32)
               (7 :q5_1 24 32)
               (8 :q8_0 34 32)
               (9 :q8_1 36 32)
               (10 :q2_k 84 256)
               (11 :q3_k 110 256)
               (12 :q4_k 144 256)
               (13 :q5_k 176 256)
               (14 :q6_k 210 256)
               (15 :q8_k 292 256)))
  (let ((info (make-ggml-type :id (first row)
                              :name (second row)
                              :size (third row)
                              :block (fourth row))))
    (setf (gethash (ggml-type-id info) *ggml-types-by-id*) info)
    (setf (gethash (ggml-type-name info) *ggml-types-by-name*) info)))

(defun ggml-type-info (type)
  "Return the GGML type description of TYPE, or NIL when TYPE is unknown.

TYPE is a keyword such as :F32 or the integer id stored in a GGUF file."
  (etypecase type
    (keyword (gethash type *ggml-types-by-name*))
    (integer (gethash type *ggml-types-by-id*))))

(defun ggml-element-count (dimensions)
  "Return the number of elements in a tensor of DIMENSIONS.

An empty dimension list is a scalar, so the count is one."
  (if dimensions
      (reduce #'* dimensions)
      1))

(defun ggml-nbytes (type dimensions)
  "Return the number of octets occupied by a tensor of TYPE and DIMENSIONS.

Quantized values stay in their block layout.  The count is the storage size, not a float32 expansion."
  (let ((info (or (ggml-type-info type)
                  (error 'gguf-error
                         :reason "GGML tensor type is unknown.")))
        (elements (ggml-element-count dimensions)))
    (unless (and (every (lambda (dimension)
                          (and (integerp dimension) (>= dimension 0)))
                        dimensions)
                 (zerop (mod elements (ggml-type-block info))))
      (error 'gguf-error
             :reason "GGML tensor length is not a whole number of blocks."))
    (* (truncate elements (ggml-type-block info))
       (ggml-type-size info))))

(behavior 'ggml-nbytes
  (should= (ggml-nbytes :f32 '()) 4)
  (should= (ggml-nbytes :f32 '(2 2)) 16)
  (should= (ggml-nbytes 0 '(1)) 4)
  (should= (ggml-nbytes :f16 '(3)) 6)
  (should= (ggml-nbytes :q4_0 '(32)) 18)
  (should= (ggml-nbytes :q4_0 '(64)) 36)
  (should= (ggml-nbytes :q4_1 '(32)) 20)
  (should= (ggml-nbytes :q5_0 '(32)) 22)
  (should= (ggml-nbytes :q5_1 '(32)) 24)
  (should= (ggml-nbytes :q8_0 '(32)) 34)
  (should= (ggml-nbytes :q8_1 '(32)) 36)
  (should= (ggml-nbytes :q2_k '(256)) 84)
  (should= (ggml-nbytes :q3_k '(256)) 110)
  (should= (ggml-nbytes :q4_k '(256)) 144)
  (should= (ggml-nbytes :q5_k '(256)) 176)
  (should= (ggml-nbytes :q6_k '(256)) 210)
  (should= (ggml-nbytes :q8_k '(256)) 292)
  (should-be-true (signals? 'gguf-error (lambda () (ggml-nbytes :q4_0 '(16)))))
  (should-be-true (signals? 'gguf-error (lambda () (ggml-nbytes 4 '(1)))))
  (should-be-true (signals? 'gguf-error (lambda () (ggml-nbytes :f32 '(-1)))))
  (should-be-null (ggml-type-info 4))
  (should-equal (ggml-type-name (ggml-type-info :q4_k)) :q4_k))

(defstruct (gguf-value (:predicate gguf-value?))
  "A typed GGUF metadata value."
  type
  value)

(defstruct (gguf-bytes (:predicate gguf-bytes?))
  "GGUF string octets that are not valid UTF-8.

Tokenizer pieces are byte strings.  A piece that is not Unicode is kept as octets so it can be written back unchanged."
  octets)

(defstruct (gguf-array (:predicate gguf-array?))
  "A GGUF array, including its element type.

The element type is kept so an empty array can be written back."
  element-type
  elements)

(defstruct (gguf-tensor (:predicate gguf-tensor?))
  "One tensor in a GGUF container.

DIMENSIONS are in the order stored in the file.  TYPE is a GGML keyword when the id is known, otherwise the integer id.  OFFSET is relative to the start of the tensor-data section.  DATA is the tensor octets when the tensor was built to be written, and NIL when it was read."
  name
  dimensions
  type
  (offset 0)
  (data nil))

(defstruct (gguf (:predicate gguf?))
  "A GGUF container: metadata, a tensor directory, and where the tensor bytes live.

OCTETS holds the file bytes when the container was read from memory.  PATHNAME holds the file when it was read from disk.  Tensor bytes are copied only when GGUF-TENSOR-OCTETS asks for them."
  (version 3)
  (metadata (make-hash-table :test 'equal))
  (metadata-keys ())
  (tensors ())
  (alignment +gguf-default-alignment+)
  (data-offset 0)
  (octets nil)
  (pathname nil))

(defmethod print-object ((gguf gguf) stream)
  "Print GGUF as its version, key count, and tensor count."
  (print-unreadable-object (gguf stream :type t :identity nil)
    (format stream "v~D ~D keys ~D tensors"
            (gguf-version gguf)
            (length (gguf-metadata-keys gguf))
            (length (gguf-tensors gguf)))))

(defun gguf-meta? (gguf key)
  "True when GGUF has a metadata value for KEY."
  (nth-value 1 (gethash key (gguf-metadata gguf))))

(defun gguf-meta (gguf key)
  "Return the metadata value stored in GGUF under KEY.

A missing key signals GGUF-ERROR.  A boolean false is NIL, and GGUF-META? distinguishes that from a missing key."
  (let ((found (gethash key (gguf-metadata gguf))))
    (unless found
      (error 'gguf-error :reason "GGUF metadata key is missing."))
    (gguf-value-value found)))

(behavior 'gguf-meta
  (let ((gguf (make-gguf)))
    (setf (gethash "present" (gguf-metadata gguf))
          (make-gguf-value :type :bool :value nil))
    (should-be-true (gguf-meta? gguf "present"))
    (should-be-false (gguf-meta? gguf "absent"))
    (should-be-null (gguf-meta gguf "present"))
    (should-be-true (signals? 'gguf-error
                              (lambda () (gguf-meta gguf "absent"))))))

(defun power-of-two? (value)
  "True when VALUE is an integer power of two."
  (and (integerp value)
       (plusp value)
       (zerop (logand value (1- value)))))

(defun value-type-keyword (id)
  "Return the keyword for a GGUF value type id."
  (if (and (integerp id)
           (<= 0 id (1- (length +gguf-value-types+))))
      (aref +gguf-value-types+ id)
      (error 'gguf-error :reason "GGUF value type is unknown.")))

(defun value-type-id (type)
  "Return the GGUF value type id of the keyword TYPE."
  (or (position type +gguf-value-types+)
      (error 'gguf-error :reason "GGUF value type is unknown.")))

(defun read-limited-count (source limit)
  "Read a GGUF count and reject one above LIMIT."
  (let ((count (read-u64 source)))
    (unless (<= count limit)
      (error 'gguf-error :reason "GGUF count is too large."))
    count))

(defun read-gguf-string (source)
  "Read one GGUF string.  Valid UTF-8 comes back as a string.  Any other byte sequence comes back as GGUF-BYTES."
  (let ((octets (read-octets source (read-limited-count source +gguf-max-bytes+))))
    (handler-case
        (decode-utf8 octets)
      (utf8-error ()
        (make-gguf-bytes :octets octets)))))

(defun write-gguf-string (source value)
  "Write VALUE as a GGUF string."
  (let ((octets (etypecase value
                  (string (encode-utf8 value))
                  (gguf-bytes (gguf-bytes-octets value)))))
    (write-u64 source (length octets))
    (write-octets source octets)))

(defun read-gguf-value (source type)
  "Read one GGUF value of TYPE from SOURCE."
  (ecase type
    (:uint8 (read-u8 source))
    (:int8 (read-i8 source))
    (:uint16 (read-u16 source))
    (:int16 (read-i16 source))
    (:uint32 (read-u32 source))
    (:int32 (read-i32 source))
    (:float32 (read-f32 source))
    (:bool
     (case (read-u8 source)
       (0 nil)
       (1 t)
       (t (error 'gguf-error :reason "GGUF boolean is not 0 or 1."))))
    (:string (read-gguf-string source))
    (:array (read-gguf-array source))
    (:uint64 (read-u64 source))
    (:int64 (read-i64 source))
    (:float64 (read-f64 source))))

(defun read-gguf-array (source)
  "Read one GGUF array from SOURCE."
  (let* ((element-type (value-type-keyword (read-u32 source)))
         (count (read-limited-count source +gguf-max-count+))
         (elements (make-array count)))
    (loop for index from 0 below count
          do (setf (aref elements index)
                   (read-gguf-value source element-type)))
    (make-gguf-array :element-type element-type :elements elements)))

(defun write-gguf-value (source type value)
  "Write VALUE to SOURCE as a GGUF value of TYPE."
  (ecase type
    (:uint8 (write-u8 source value))
    (:int8 (write-i8 source value))
    (:uint16 (write-u16 source value))
    (:int16 (write-i16 source value))
    (:uint32 (write-u32 source value))
    (:int32 (write-i32 source value))
    (:float32 (write-f32 source value))
    (:bool (write-u8 source (if value 1 0)))
    (:string (write-gguf-string source value))
    (:array (write-gguf-array source value))
    (:uint64 (write-u64 source value))
    (:int64 (write-i64 source value))
    (:float64 (write-f64 source value))))

(defun write-gguf-array (source array)
  "Write ARRAY to SOURCE."
  (write-u32 source (value-type-id (gguf-array-element-type array)))
  (write-u64 source (length (gguf-array-elements array)))
  (loop for element across (gguf-array-elements array)
        do (write-gguf-value source
                             (gguf-array-element-type array)
                             element)))

(defun read-gguf-key (source)
  "Read a metadata key, which has to be UTF-8."
  (let ((key (read-gguf-string source)))
    (unless (stringp key)
      (error 'gguf-error :reason "GGUF metadata key is not UTF-8."))
    key))

(defun tensor-type-id (type)
  "Return the integer GGML id of TYPE."
  (let ((info (ggml-type-info type)))
    (cond
      (info (ggml-type-id info))
      ((and (integerp type) (>= type 0)) type)
      (t (error 'gguf-error :reason "GGML tensor type is unknown.")))))

(defun canonical-tensor-type (type)
  "Return the keyword for TYPE when that GGML type is known."
  (let ((info (ggml-type-info type)))
    (if info
        (ggml-type-name info)
        type)))

(defun write-padding (source alignment)
  "Append zero octets until the length of SOURCE is a multiple of ALIGNMENT."
  (let ((extra (mod (- alignment (mod (octet-length source) alignment))
                    alignment)))
    (loop repeat extra
          do (write-u8 source 0))
    extra))

(defun alignment-of (metadata keys supplied)
  "Return the container alignment, preferring general.alignment."
  (let ((alignment
          (if (member "general.alignment" keys :test #'string=)
              (gguf-value-value (gethash "general.alignment" metadata))
              supplied)))
    (unless (power-of-two? alignment)
      (error 'gguf-error
             :reason "general.alignment is not a power of two."))
    alignment))

(defun ensure-alignment-entry (entries alignment)
  "Return ENTRIES with general.alignment present."
  (if (member "general.alignment" entries :key #'first :test #'string=)
      entries
      (append entries
              (list (list "general.alignment" :uint32 alignment)))))

(defun write-gguf (&key (version 3) (alignment +gguf-default-alignment+)
                        entries tensors)
  "Return the octets of a GGUF container.

ENTRIES is a list of (KEY TYPE VALUE) metadata triples, in file order.  TENSORS is a list of GGUF-TENSOR objects whose DATA slots hold the tensor octets.  Quantized tensors are written as those octets.  VERSION is 2 or 3."
  (unless (member version '(2 3))
    (error 'gguf-error :reason "GGUF version is not 2 or 3."))
  (let* ((entries (ensure-alignment-entry entries alignment))
         (metadata (make-hash-table :test 'equal))
         (keys ())
         (buffer (make-octet-buffer)))
    (dolist (entry entries)
      (destructuring-bind (key type value) entry
        (unless (stringp key)
          (error 'gguf-error :reason "GGUF metadata key is not a string."))
        (when (gethash key metadata)
          (error 'gguf-error :reason "GGUF metadata key is duplicated."))
        (push key keys)
        (setf (gethash key metadata)
              (make-gguf-value :type type :value value))))
    (setf keys (nreverse keys))
    (let ((alignment (alignment-of metadata keys alignment)))
      (write-u32 buffer +gguf-magic+)
      (write-u32 buffer version)
      (write-u64 buffer (length tensors))
      (write-u64 buffer (length keys))
      (dolist (key keys)
        (let ((found (gethash key metadata)))
          (write-gguf-string buffer key)
          (write-u32 buffer (value-type-id (gguf-value-type found)))
          (write-gguf-value buffer
                            (gguf-value-type found)
                            (gguf-value-value found))))
      (let ((offset 0))
        (dolist (tensor tensors)
          (setf offset (* alignment (ceiling offset alignment)))
          (let* ((type (canonical-tensor-type (gguf-tensor-type tensor)))
                 (nbytes (ggml-nbytes type (gguf-tensor-dimensions tensor)))
                 (data (gguf-tensor-data tensor)))
            (unless (and data (= (length data) nbytes))
              (error 'gguf-error
                     :reason "GGUF tensor data has the wrong length."))
            (write-gguf-string buffer (gguf-tensor-name tensor))
            (write-u32 buffer (length (gguf-tensor-dimensions tensor)))
            (dolist (dimension (gguf-tensor-dimensions tensor))
              (write-u64 buffer dimension))
            (write-u32 buffer (tensor-type-id type))
            (write-u64 buffer offset)
            (setf offset (+ offset nbytes)))))
      (write-padding buffer alignment)
      (let ((data-offset (octet-length buffer)))
        (let ((offset 0))
          (dolist (tensor tensors)
            (setf offset (* alignment (ceiling offset alignment)))
            (let ((gap (- offset (- (octet-length buffer) data-offset))))
              (loop repeat gap
                    do (write-u8 buffer 0)))
            (write-octets buffer (gguf-tensor-data tensor))
            (setf offset (+ offset (length (gguf-tensor-data tensor)))))))
      (octet-buffer-contents buffer))))

(defun read-metadata (source count)
  "Read COUNT metadata pairs from SOURCE."
  (let ((metadata (make-hash-table :test 'equal))
        (keys ()))
    (loop repeat count
          do (let* ((key (read-gguf-key source))
                    (type (value-type-keyword (read-u32 source)))
                    (value (read-gguf-value source type)))
               (when (gethash key metadata)
                 (error 'gguf-error
                        :reason "GGUF metadata key is duplicated."))
               (push key keys)
               (setf (gethash key metadata)
                     (make-gguf-value :type type :value value))))
    (values metadata (nreverse keys))))

(defun read-tensors (source count)
  "Read COUNT tensor directory entries from SOURCE."
  (let ((tensors ()))
    (loop repeat count
          do (let* ((name (read-gguf-key source))
                    (rank (read-u32 source)))
               (unless (<= rank +gguf-max-dimensions+)
                 (error 'gguf-error :reason "GGUF tensor rank is too large."))
               (let ((dimensions
                       (loop repeat rank
                             collect (read-u64 source))))
                 (push (make-gguf-tensor
                        :name name
                        :dimensions dimensions
                        :type (canonical-tensor-type (read-u32 source))
                        :offset (read-u64 source))
                       tensors))))
    (nreverse tensors)))

(defun read-gguf-from (source &key octets pathname)
  "Read a GGUF container from SOURCE."
  (handler-case
      (let ((magic (read-u32 source)))
        (unless (= magic +gguf-magic+)
          (error 'gguf-error :reason "GGUF magic is missing."))
        (let ((version (read-u32 source)))
          (unless (member version '(2 3))
            (error 'gguf-error :reason "GGUF version is not 2 or 3."))
          (let ((tensor-count (read-limited-count source +gguf-max-count+))
                (key-count (read-limited-count source +gguf-max-count+)))
            (multiple-value-bind (metadata keys)
                (read-metadata source key-count)
              (let ((alignment (alignment-of metadata keys
                                             +gguf-default-alignment+))
                    (tensors (read-tensors source tensor-count)))
                (skip-octets source
                             (mod (- alignment
                                     (mod (octet-index source) alignment))
                                  alignment))
                (make-gguf :version version
                           :metadata metadata
                           :metadata-keys keys
                           :tensors tensors
                           :alignment alignment
                           :data-offset (octet-index source)
                           :octets octets
                           :pathname pathname))))))
    (end-of-octets ()
      (error 'gguf-error :reason "GGUF file ended early."))
    (octet-index-error ()
      (error 'gguf-error :reason "GGUF file ended early."))
    (octet-range-error ()
      (error 'gguf-error :reason "GGUF integer does not fit."))))

(defun gguf-tensor-octets (gguf tensor)
  "Return a fresh vector of the octets of TENSOR in GGUF.

The vector has the stored length of the tensor.  Quantized blocks are copied as stored."
  (unless (or (gguf-octets gguf) (gguf-pathname gguf))
    (error 'gguf-error :reason "GGUF tensor bytes were not retained."))
  (let ((start (+ (gguf-data-offset gguf) (gguf-tensor-offset tensor)))
        (count (ggml-nbytes (gguf-tensor-type tensor)
                            (gguf-tensor-dimensions tensor))))
    (if (gguf-octets gguf)
        (let ((octets (gguf-octets gguf)))
          (unless (<= (+ start count) (length octets))
            (error 'gguf-error :reason "GGUF tensor extends past the file."))
          (subseq octets start (+ start count)))
        (with-open-file (input (gguf-pathname gguf)
                               :direction :input
                               :element-type '(unsigned-byte 8))
          (setf (octet-index input) start)
          (read-octets input count)))))

(defun read-gguf (source)
  "Read a GGUF container from SOURCE.

SOURCE is a pathname, a namestring, an octet vector, an octet buffer, or a binary stream.  The tensor directory and metadata are read now.  Tensor octets stay in the file or the vector until GGUF-TENSOR-OCTETS copies them."
  (etypecase source
    (pathname
     (with-open-file (input source
                            :direction :input
                            :element-type '(unsigned-byte 8))
       (read-gguf-from input :pathname source)))
    (string
     (read-gguf (pathname source)))
    (octet-buffer
     (read-gguf-from source :octets (octet-buffer-contents source)))
    (vector
     (read-gguf (octet-buffer-from-octets source)))
    (stream
     (read-gguf-from source))))

(behavior 'read-gguf
  (let* ((buffer (make-octet-buffer))
         (padding (make-array 8
                              :element-type '(unsigned-byte 8)
                              :initial-element 0)))
    (write-u32 buffer +gguf-magic+)
    (write-u32 buffer 3)
    (write-u64 buffer 0)
    (write-u64 buffer 0)
    (write-octets buffer padding)
    (let ((gguf (read-gguf (octet-buffer-contents buffer))))
      (should= (gguf-version gguf) 3)
      (should= (gguf-alignment gguf) 32)
      (should= (gguf-data-offset gguf) 32)
      (should-be-null (gguf-tensors gguf))
      (should-be-null (gguf-metadata-keys gguf))
      (should-be-true (search "GGUF" (princ-to-string gguf)))))
  (should-be-true (signals? 'gguf-error (lambda () (read-gguf #(0 0 0 0)))))
  (should-be-true (signals? 'gguf-error (lambda () (read-gguf #()))))
  (let ((buffer (make-octet-buffer)))
    (write-u32 buffer +gguf-magic+)
    (write-u32 buffer 1)
    (should-be-true
      (signals? 'gguf-error
                (lambda () (read-gguf (octet-buffer-contents buffer))))))
  (let* ((tokens (make-gguf-array
                  :element-type :string
                  :elements #("a" "b")))
         (data #(1 2 3 4 5 6 7 8))
         (octets
           (write-gguf
            :version 3
            :entries `(("general.architecture" :string "llama")
                       ("general.name" :string "")
                       ("llama.block_count" :uint32 1)
                       ("llama.rope.freq_base" :float32 0.5)
                       ("general.alignment" :uint32 32)
                       ("tokenizer.ggml.add_bos_token" :bool nil)
                       ("tokenizer.ggml.tokens" :array ,tokens)
                       ("odd" :string ,(make-gguf-bytes :octets #(255))))
            :tensors (list (make-gguf-tensor
                            :name "token_embd.weight"
                            :dimensions '(2)
                            :type :f32
                            :data data)
                           (make-gguf-tensor
                            :name "output.weight"
                            :dimensions '()
                            :type :f32
                            :data #(9 8 7 6)))))
         (gguf (read-gguf octets)))
    (should-equal (gguf-meta gguf "general.architecture") "llama")
    (should-equal (gguf-meta gguf "general.name") "")
    (should= (gguf-meta gguf "llama.block_count") 1)
    (should= (gguf-meta gguf "llama.rope.freq_base") 0.5)
    (should= (gguf-meta gguf "general.alignment") 32)
    (should-be-false (gguf-meta gguf "tokenizer.ggml.add_bos_token"))
    (should-be-true (gguf-meta? gguf "tokenizer.ggml.add_bos_token"))
    (let ((array (gguf-meta gguf "tokenizer.ggml.tokens")))
      (should-be-true (gguf-array? array))
      (should-equal (gguf-array-element-type array) :string)
      (should-equalp (gguf-array-elements array) #("a" "b")))
    (let ((odd (gguf-meta gguf "odd")))
      (should-be-true (gguf-bytes? odd))
      (should-equalp (gguf-bytes-octets odd) #(255)))
    (should-equal (gguf-metadata-keys gguf)
                  '("general.architecture"
                    "general.name"
                    "llama.block_count"
                    "llama.rope.freq_base"
                    "general.alignment"
                    "tokenizer.ggml.add_bos_token"
                    "tokenizer.ggml.tokens"
                    "odd"))
    (should= (length (gguf-tensors gguf)) 2)
    (let ((first (first (gguf-tensors gguf)))
          (second (second (gguf-tensors gguf))))
      (should-equal (gguf-tensor-name first) "token_embd.weight")
      (should-equal (gguf-tensor-dimensions first) '(2))
      (should-equal (gguf-tensor-type first) :f32)
      (should= (gguf-tensor-offset first) 0)
      (should-equal (gguf-tensor-name second) "output.weight")
      (should-be-null (gguf-tensor-dimensions second))
      (should= (gguf-tensor-offset second) 32)))
  (let ((gguf (read-gguf (write-gguf :version 2 :entries ()))))
    (should= (gguf-version gguf) 2)
    (should= (gguf-meta gguf "general.alignment") 32))
  (should-be-true
    (signals? 'gguf-error
              (lambda ()
                (write-gguf :alignment 24 :entries ()))))
  (should-be-true
    (signals? 'gguf-error
              (lambda ()
                (write-gguf :entries '(("a" :uint32 1)
                                       ("a" :uint32 2))))))
  (should-be-true
    (signals? 'gguf-error
              (lambda ()
                (write-gguf
                 :tensors (list (make-gguf-tensor
                                 :name "w"
                                 :dimensions '(1)
                                 :type :f32
                                 :data #(1 2 3)))))))
  (let* ((buffer (make-octet-buffer)))
    (write-u32 buffer +gguf-magic+)
    (write-u32 buffer 3)
    (write-u64 buffer 0)
    (write-u64 buffer 1)
    (write-gguf-string buffer "k")
    (write-u32 buffer (value-type-id :string))
    (write-u64 buffer (1+ +gguf-max-bytes+))
    (should-be-true
      (signals? 'gguf-error
                (lambda () (read-gguf (octet-buffer-contents buffer))))))
  (let ((path (merge-pathnames "cephas-gguf-test.gguf"
                               (uiop:temporary-directory))))
    (unwind-protect
         (progn
           (with-open-file (output path
                                   :direction :output
                                   :element-type '(unsigned-byte 8)
                                   :if-exists :supersede
                                   :if-does-not-exist :create)
             (write-octets output
                           (write-gguf
                            :entries '(("general.architecture" :string "llama"))
                            :tensors (list (make-gguf-tensor
                                            :name "bias"
                                            :dimensions '(1)
                                            :type :f16
                                            :data #(#x00 #x3c))))))
           (let ((gguf (read-gguf path)))
             (should-equal (gguf-pathname gguf) path)
             (should-equal (gguf-meta gguf "general.architecture") "llama")
             (should-equal (gguf-tensor-type (first (gguf-tensors gguf))) :f16)
             (should-equalp (gguf-tensor-octets gguf (first (gguf-tensors gguf)))
                            #(#x00 #x3c))))
      (when (probe-file path)
        (delete-file path)))))

(behavior 'gguf-tensor-octets
  (let* ((tensor (make-gguf-tensor :name "w"
                                   :dimensions '(32)
                                   :type :q4_0
                                   :data (make-array 18
                                                     :element-type '(unsigned-byte 8)
                                                     :initial-element 7)))
         (gguf (read-gguf (write-gguf :tensors (list tensor)))))
    (should-equalp (gguf-tensor-octets gguf (first (gguf-tensors gguf)))
                   (gguf-tensor-data tensor)))
  (let* ((first-data #(1 2 3 4 5 6 7 8))
         (second-data #(9 8 7 6))
         (gguf (read-gguf
                (write-gguf
                 :tensors (list (make-gguf-tensor :name "a"
                                                  :dimensions '(2)
                                                  :type :f32
                                                  :data first-data)
                                (make-gguf-tensor :name "b"
                                                  :dimensions '()
                                                  :type :f32
                                                  :data second-data))))))
    (should= (gguf-tensor-offset (second (gguf-tensors gguf))) 32)
    (should-equalp (gguf-tensor-octets gguf (first (gguf-tensors gguf)))
                   first-data)
    (should-equalp (gguf-tensor-octets gguf (second (gguf-tensors gguf)))
                   second-data)))

(defun architecture-keyword (gguf)
  "Return the Cephas architecture keyword stored in GGUF."
  (let ((name (gguf-meta gguf "general.architecture")))
    (cond
      ((equal name "llama") :llama)
      (t (error 'gguf-error :reason "GGUF architecture is unknown.")))))

(defun architecture-key (architecture suffix)
  "Return the metadata key ARCHITECTURE uses for SUFFIX."
  (format nil "~A.~A"
          (ecase architecture
            (:llama "llama"))
          suffix))

(defun metadata-count (gguf key)
  "Return the positive integer GGUF stores at KEY."
  (let ((value (gguf-meta gguf key)))
    (unless (and (integerp value) (plusp value))
      (error 'gguf-error
             :reason "GGUF model count is not a positive integer."))
    value))

(defun metadata-float (gguf key default)
  "Return the real at KEY, or DEFAULT when KEY is absent."
  (if (gguf-meta? gguf key)
      (let ((value (gguf-meta gguf key)))
        (unless (realp value)
          (error 'gguf-error
                 :reason "GGUF model parameter is not a real."))
        (float value 1.0))
      default))

(defun metadata-name (gguf)
  "Return the model name stored in GGUF, or NIL when the file has none."
  (if (gguf-meta? gguf "general.name")
      (let ((name (gguf-meta gguf "general.name")))
        (unless (stringp name)
          (error 'gguf-error :reason "GGUF model name is not a string."))
        name)
      nil))

(defun vocabulary-size (gguf architecture)
  "Return the vocabulary size declared by GGUF."
  (let ((key (architecture-key architecture "vocab_size")))
    (cond
      ((gguf-meta? gguf key)
       (metadata-count gguf key))
      ((gguf-meta? gguf "tokenizer.ggml.tokens")
       (let ((tokens (gguf-meta gguf "tokenizer.ggml.tokens")))
         (unless (gguf-array? tokens)
           (error 'gguf-error :reason "GGUF vocabulary is not an array."))
         (let ((size (length (gguf-array-elements tokens))))
           (unless (plusp size)
             (error 'gguf-error :reason "GGUF vocabulary is empty."))
           size)))
      (t
       (error 'gguf-error :reason "GGUF vocabulary size is missing.")))))

(defun gguf-model-spec (gguf)
  "Return the Cephas model spec described by the metadata of GGUF.

Only the Llama architecture is accepted.  A missing key-value head count is the query head count.  A missing rope base is 10000.  A missing RMS epsilon is 1e-5.  The vocabulary size is llama.vocab_size when that key is present, and otherwise the length of tokenizer.ggml.tokens."
  (let* ((architecture (architecture-keyword gguf))
         (heads (metadata-count gguf
                                (architecture-key architecture
                                                  "attention.head_count")))
         (kv-key (architecture-key architecture "attention.head_count_kv"))
         (kv (if (gguf-meta? gguf kv-key)
                 (metadata-count gguf kv-key)
                 heads))
         (embedding (metadata-count gguf
                                    (architecture-key architecture
                                                      "embedding_length"))))
    (unless (zerop (mod heads kv))
      (error 'gguf-error
             :reason "GGUF head count is not a multiple of the key-value head count."))
    (unless (zerop (mod embedding heads))
      (error 'gguf-error
             :reason "GGUF embedding length is not a multiple of the head count."))
    (make-model-spec
     :architecture architecture
     :name (metadata-name gguf)
     :block-count (metadata-count gguf
                                  (architecture-key architecture "block_count"))
     :context-length (metadata-count gguf
                                     (architecture-key architecture
                                                       "context_length"))
     :embedding-length embedding
     :feed-forward-length (metadata-count gguf
                                          (architecture-key architecture
                                                            "feed_forward_length"))
     :head-count heads
     :head-count-kv kv
     :rope-frequency-base (metadata-float gguf
                                          (architecture-key architecture
                                                            "rope.freq_base")
                                          10000.0)
     :rms-epsilon (metadata-float gguf
                                  (architecture-key architecture
                                                    "attention.layer_norm_rms_epsilon")
                                  1.0e-5)
     :vocabulary-size (vocabulary-size gguf architecture))))

(behavior 'gguf-model-spec
  (labels ((entries (&key (name "tiny")
                          (blocks 2)
                          (context 8)
                          (embedding 4)
                          (feed 8)
                          (heads 2)
                          kv
                          rope
                          epsilon
                          vocab
                          tokens)
             (let ((rows `(("general.architecture" :string "llama")
                           ("llama.block_count" :uint32 ,blocks)
                           ("llama.context_length" :uint32 ,context)
                           ("llama.embedding_length" :uint32 ,embedding)
                           ("llama.feed_forward_length" :uint32 ,feed)
                           ("llama.attention.head_count" :uint32 ,heads))))
               (when name
                 (setf rows (append rows
                                    `(("general.name" :string ,name)))))
               (when kv
                 (setf rows (append rows
                                    `(("llama.attention.head_count_kv"
                                       :uint32 ,kv)))))
               (when rope
                 (setf rows (append rows
                                    `(("llama.rope.freq_base" :float32 ,rope)))))
               (when epsilon
                 (setf rows (append rows
                                    `(("llama.attention.layer_norm_rms_epsilon"
                                       :float32 ,epsilon)))))
               (when vocab
                 (setf rows (append rows
                                    `(("llama.vocab_size" :uint32 ,vocab)))))
               (when tokens
                 (setf rows (append rows
                                    `(("tokenizer.ggml.tokens"
                                       :array
                                       ,(make-gguf-array :element-type :string
                                                         :elements tokens))))))
               rows))
           (spec (&rest args &key &allow-other-keys)
             (gguf-model-spec
              (read-gguf (write-gguf :entries (apply #'entries args))))))
    (let ((spec (spec :kv 1 :rope 10000.0 :epsilon 0.0078125 :vocab 32
                      :tokens #("a" "b"))))
      (should-be-true (model-spec? spec))
      (should-equal (model-spec-architecture spec) :llama)
      (should-equal (model-spec-name spec) "tiny")
      (should= (model-spec-block-count spec) 2)
      (should= (model-spec-context-length spec) 8)
      (should= (model-spec-embedding-length spec) 4)
      (should= (model-spec-feed-forward-length spec) 8)
      (should= (model-spec-head-count spec) 2)
      (should= (model-spec-head-count-kv spec) 1)
      (should= (model-spec-rope-frequency-base spec) 10000.0)
      (should= (model-spec-rms-epsilon spec) 0.0078125)
      (should= (model-spec-vocabulary-size spec) 32))
    (let ((spec (spec :name nil :tokens #("a" "b" "c"))))
      (should-be-null (model-spec-name spec))
      (should= (model-spec-head-count-kv spec) 2)
      (should= (model-spec-rope-frequency-base spec) 10000.0)
      (should= (model-spec-rms-epsilon spec) 1.0e-5)
      (should= (model-spec-vocabulary-size spec) 3))
    (should-be-true
      (signals? 'gguf-error
                (lambda ()
                  (gguf-model-spec
                   (read-gguf
                    (write-gguf
                     :entries '(("general.architecture" :string "qwen2"))))))))
    (should-be-true
      (signals? 'gguf-error
                (lambda ()
                  (spec :embedding 6 :heads 4))))
    (should-be-true
      (signals? 'gguf-error
                (lambda ()
                  (spec :kv 3))))
    (should-be-true
      (signals? 'gguf-error
                (lambda ()
                  (spec :blocks 0))))
    (should-be-true
      (signals? 'gguf-error
                (lambda ()
                  (spec :tokens #()))))))
