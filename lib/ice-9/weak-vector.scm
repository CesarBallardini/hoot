;;; Guile weak vectors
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
;;; Guile weak vectors module.
;;;
;;; Code:

(define-module (ice-9 weak-vector)
  #:use-module (hoot weak-refs)
  #:use-module (hoot ports)
  #:use-module (srfi srfi-9)
  #:use-module (srfi srfi-9 gnu)
  #:export (make-weak-vector
            weak-vector
            list->weak-vector
            weak-vector?
            weak-vector-ref
            weak-vector-set!))

(define-record-type <weak-vector>
  (%make-weak-vector vector)
  weak-vector?
  (vector weak-vector-vector))

(set-record-type-printer!
 <weak-vector>
 (lambda (wvec port)
   (write-string "#w(" port)
   (let ((len (vector-length (weak-vector-vector wvec))))
     (do ((i 0 (1+ i)))
         ((>= i len))
       (write (weak-vector-ref wvec i) port)
       (when (< i (- len 1))
         (write-char #\space port))))
   (write-string ")" port)))

(define* (make-weak-vector size #:optional (fill *unspecified*))
  (when (not (eq? fill *unspecified*))
    (set! fill (make-weak-ref fill)))
  (%make-weak-vector (make-vector size fill)))

(define weak-vector
  (lambda args (list->weak-vector args)))

(define (list->weak-vector l)
  (define vec (make-weak-vector (length l)))
  (define i 0)
  (for-each
   (lambda (x)
     (weak-vector-set! vec i x)
     (set! i (1+ i)))
   l)
  vec)

(define (weak-vector-ref wvect k)
  (let ((ref (vector-ref (weak-vector-vector wvect) k)))
    (if (eq? ref *unspecified*)
        *unspecified*
        (let ((item (weak-ref-deref ref)))
          (and (not (weak-ref-null? item)) item)))))

(define (weak-vector-set! wvect k elt)
  (vector-set! (weak-vector-vector wvect) k (make-weak-ref elt)))
