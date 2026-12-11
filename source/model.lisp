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

(defpackage :cephas/model
  (:use
    :common-lisp
    :sigma/behave)
  (:export
    :model-spec
    :model-spec?
    :make-model-spec
    :model-spec-architecture
    :model-spec-name
    :model-spec-block-count
    :model-spec-context-length
    :model-spec-embedding-length
    :model-spec-feed-forward-length
    :model-spec-head-count
    :model-spec-head-count-kv
    :model-spec-rope-frequency-base
    :model-spec-rms-epsilon
    :model-spec-vocabulary-size))
(in-package :cephas/model)

(defstruct (model-spec (:predicate model-spec?))
  "The shape of one loaded model.

ARCHITECTURE is a keyword.  The counts are the dimensions a forward pass needs.  The vocabulary size is the number of token ids.  This spec does not hold weight octets."
  architecture
  (name nil)
  block-count
  context-length
  embedding-length
  feed-forward-length
  head-count
  head-count-kv
  (rope-frequency-base 10000.0)
  (rms-epsilon 1.0e-5)
  vocabulary-size)

(defmethod print-object ((spec model-spec) stream)
  "Print a model spec as its architecture and block count."
  (print-unreadable-object (spec stream :type t :identity nil)
    (format stream "~A ~D blocks"
            (model-spec-architecture spec)
            (model-spec-block-count spec))))

(behavior 'model-spec
  (let ((spec (make-model-spec :architecture :llama
                               :name "tiny"
                               :block-count 2
                               :context-length 8
                               :embedding-length 4
                               :feed-forward-length 8
                               :head-count 2
                               :head-count-kv 1
                               :rope-frequency-base 10000.0
                               :rms-epsilon 1.0e-5
                               :vocabulary-size 3)))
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
    (should= (model-spec-rms-epsilon spec) 1.0e-5)
    (should= (model-spec-vocabulary-size spec) 3)
    (should-be-true (search "MODEL-SPEC" (princ-to-string spec)))
    (should-be-true (search "LLAMA" (princ-to-string spec)))))
