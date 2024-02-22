;;; Lists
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
;;; Lists.
;;;
;;; Code:

(library (hoot lists)
  (export length
          list-ref list-set! list-tail
          list?
          make-list
          reverse append list-copy
          acons
          assq assv assoc
          memq memv member)
  (import (rename (hoot primitives)
                  (%+ +)
                  (%- -)
                  (%eq? eq?)
                  (%eqv? eqv?)
                  (%null? null?)
                  (%cons cons)
                  (%car car)
                  (%cdr cdr)
                  (%set-car! set-car!)
                  (%set-cdr! set-cdr!))
    (hoot cond-expand)
    (hoot match)
    (hoot equal))

  (define (1+ x) (+ x 1))
  (define (1- x) (- x 1))
  (define (zero? x) (eq? x 0))
  (define (not x) (if x #f #t))

  (define (length l)
    (let lp ((len 0) (l l))
      (if (null? l) len (lp (1+ len) (cdr l)))))

  (define (list-ref l n)
    (let lp ((l l) (n n))
      (if (zero? n)
          (car l)
          (lp (cdr l) (1- n)))))

  (define (list-set! l n x)
    (let lp ((l l) (n n))
      (if (zero? n)
          (set-car! l x)
          (lp (cdr l) (1- n)))))

  (define (list-tail l n)
    (let lp ((l l) (n n))
      (if (zero? n)
          l
          (lp (cdr l) (1- n)))))

  (define (list? l)
    (let lp ((l l))
      (match l
        (() #t)
        ((_ . l) (lp l))
        (_ #f))))

  (define (make-list n init)
    (let lp ((n n) (out '()))
      (if (zero? n)
          out
          (lp (1- n) (cons init out)))))

  (define (reverse l)
    (let lp ((out '()) (l l))
      (match l
        (() out)
        ((head . tail) (lp (cons head out) tail)))))

  (define append
    (case-lambda
     (() '())
     ((x) x)
     ((x y) (%append x y))
     ((x y . z) (%append x (apply append y z)))))

  (define (list-copy l)
    (append l '()))

  (define (acons x y z) (cons (cons x y) z))

  (define-syntax-rule (define-member+assoc member assoc compare optarg ...)
    (begin
      (define* (member v l optarg ...)
        (let lp ((l l))
          (cond
           ((null? l) #f)
           ((compare v (car l)) l)
           (else (lp (cdr l))))))
      (define* (assoc v l optarg ...)
        (let lp ((l l))
          (and (not (null? l))
               (let ((head (car l)))
                 (if (compare v (car head))
                     head
                     (lp (cdr l)))))))))

  (define-member+assoc memq assq eq?)
  (define-member+assoc memv assv eqv?)
  (define-member+assoc member assoc compare #:optional (compare equal?))

  (cond-expand
   (guile-vm)
   (hoot
    (%inline-wasm
     '(func (param $append (ref $proc))
            (global.set $append-primitive (local.get $append)))
     (lambda (x z)
       (let lp ((x x))
         (if (null? x)
             z
             (cons (car x) (lp (cdr x))))))))))
