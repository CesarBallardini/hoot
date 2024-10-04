;;; Hoot weak vectors module
;;; Copyright (C) 2024 Vivianne Langdon <puttabutta@gmail.com>
;;;
;;; Licensed under the Apache License, Version 2.0 (the "License");
;;; you may not use this file except in compliance with the License.
;;; You may obtain a copy of the License at
;;;
;;;    http://www.apache.org/licenses/LICENSE-2.0
;;;
;;; Unless required by applicable law or agreed to in writing, software
;;; distributed under the License is distributed on an "AS IS" BASIS,
;;; WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
;;; See the License for the specific language governing permissions and
;;; limitations under the License.

;;; Commentary:
;;;
;;; Hoot weak vectors module.
;;;
;;; Code:

(library (hoot weak-vectors)
  (export (make-weak-vector
           weak-vector
           list->weak-vector
           weak-vector?
           weak-vector-ref
           weak-vector-set!
           weak-vector-length))
  (import (hoot match)
          (hoot weak-refs)
          (hoot ports)
          (hoot records))

  (define-record-type <weak-vector>
    #:printer (lambda (wvec port)
                (let ((len (weak-vector-length wvec)))
                  (write-string "#<weak-vector" port)
                  (do ((i 0 (1+ i)))
                      ((= i len))
                    (write-char #\space port)
                    (write (weak-vector-ref wvec i) port)))
                (write-string ">" port))
    (%make-weak-vector vec)
    weak-vector?
    (vec weak-vector-vec))

  (define* (make-weak-vector size #:optional (fill *unspecified*))
    (when (not (eq? fill *unspecified*))
      (set! fill (make-weak-ref fill)))
    (%make-weak-vector (make-vector size fill)))

  (define (weak-vector . elems) (list->weak-vector elems))

  (define (list->weak-vector l)
    (define vec (make-weak-vector (length l)))
    (let lp ((i 0) (l l))
      (match l
        (() vec)
        ((x . rest)
         (weak-vector-set! vec i x)
         (lp (1+ i) rest)))))

  (define (weak-vector-ref wvect k)
    (let ((ref (vector-ref (weak-vector-vec wvect) k)))
      (if (eq? ref *unspecified*)
          *unspecified*
          (let ((item (weak-ref-deref ref)))
            (and (not (weak-ref-null? item)) item)))))

  (define (weak-vector-set! wvect k elt)
    (vector-set! (weak-vector-vec wvect) k (make-weak-ref elt)))

  (define (weak-vector-length wvect)
    (vector-length (weak-vector-vec wvect))))
