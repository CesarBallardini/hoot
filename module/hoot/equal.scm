;;; Equal?
;;; Copyright (C) 2024 Igalia, S.L.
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
;;; equal?.
;;;
;;; Code:

(library (hoot equal)
  (export equal?)
  (import (rename (hoot primitives)
                  (%struct? record?)
                  (%eq? eq?)
                  (%eqv? eqv?)
                  (%pair? pair?)
                  (%car car)
                  (%cdr cdr)
                  (%= =)
                  (%+ +)
                  (%vector? vector?)
                  (%vector-length vector-length)
                  (%vector-ref vector-ref)
                  (%string? string?)
                  (%bytevector? bytevector?)
                  (%bytevector-length bytevector-length)
                  (%bytevector-u8-ref bytevector-u8-ref))
    (hoot match)
    (hoot bitvectors))

  (define (string=? a b)
    (%inline-wasm
     '(func (param $a (ref string))
            (param $b (ref string))
            (result (ref eq))
            (if (ref i31)
                (string.eq (local.get $a) (local.get $b))
                (then (ref.i31 (i32.const 17)))
                (else (ref.i31 (i32.const 1)))))
     a b))

  (define (equal? x y)
    (cond
     ((eqv? x y) #t)
     ((pair? x)
      (and (pair? y)
           (equal? (car x) (car y))
           (equal? (cdr x) (cdr y))))
     ((vector? x)
      (and (vector? y)
           (let ((length (vector-length x)))
             (and (= length (vector-length y))
                  (let lp ((i 0))
                    (if (= i length)
                        #t
                        (and (equal? (vector-ref x i) (vector-ref y i))
                             (lp (+ i 1)))))))))
     ((string? x)
      (and (string? y)
           (string=? x y)))
     ((bytevector? x)
      (and (bytevector? y)
           (let ((length (bytevector-length x)))
             (and (= length (bytevector-length y))
                  (let lp ((i 0))
                    (if (= i length)
                        #t
                        (and (eqv? (bytevector-u8-ref x i)
                                   (bytevector-u8-ref y i))
                             (lp (+ i 1)))))))))
     ((bitvector? x)
      (and (bitvector? y)
           (let ((length (bitvector-length x)))
             (and (= length (bitvector-length y))
                  (let lp ((i 0))
                    (if (= i length)
                        #t
                        (and (eqv? (bitvector-ref x i)
                                   (bitvector-ref y i))
                             (lp (+ i 1)))))))))
     ((record? x)
      (define (record-type-compare vtable)
        (%struct-ref vtable 7))
      (and (record? y)
           (let ((vtable (%struct-vtable x)))
             (and (eq? vtable (%struct-vtable y))
                  (match (record-type-compare vtable)
                    (#f #f)
                    (compare (compare x y equal?)))))))
     (else #f))))
