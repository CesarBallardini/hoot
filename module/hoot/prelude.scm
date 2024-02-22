;;; Hoot standard prelude
;;; Copyright (C) 2023, 2024 Igalia, S.L.
;;; Copyright (C) 2023 Robin Templeton <robin@spritely.institute>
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
;;; This file defines the standard environment available to Hoot
;;; programs.  It includes all of R7RS's (scheme base) and a limited
;;; number of extensions.
;;;
;;; Code:

(library (hoot prelude)
  (export 1+
          1-
          fold
          fold-right

          cons*
          list

          dynamic-wind
          call-with-values

          null?
          pair?
          cons
          car
          cdr
          set-car!
          set-cdr!

          * + - /
          < <= = >= >

          not
          and-map
          boolean?
          boolean=?

          eq?
          eqv?
          procedure?

          map for-each)
  (import (hoot primitives)
          (hoot features)
          (hoot cond-expand)
          (hoot control)
          (hoot errors)
          (hoot match)
          (hoot bitwise)
          (hoot bitvectors)
          (hoot parameters)
          (hoot bytevectors))

;; Guile extensions.
(define (1+ x) (%+ x 1))
(define (1- x) (%- x 1))

(define (fold f seed l)
  (let lp ((seed seed) (l l))
    (match l
      (() seed)
      ((x . l) (lp (f x seed) l)))))

(define (fold-right f seed l)
  (let lp ((l l))
    (match l
      (() seed)
      ((x . l) (f x (lp l))))))

(define (%generic-cons* head . tail)
  (if (null? tail)
      head
      (cons head (apply %generic-cons* tail))))
(define-syntax cons*
  (lambda (stx)
    (syntax-case stx ()
      ((_) #'(%generic-cons*))
      ((_ a) #'a)
      ((_ a . b) #'(%cons a (cons* . b)))
      (f (identifier? #'f) #'%generic-cons*))))


(define (list . args) args)


(define (dynamic-wind wind body unwind)
  (%dynamic-wind wind body unwind))

(define-syntax call-with-values
  (lambda (stx)
    (syntax-case stx (lambda)
      ((_ producer (lambda args body0 body ...))
       #'(%call-with-values producer (lambda args body0 body ...)))
      (id (identifier? #'id)
          #'(lambda (producer consumer)
              (let ((p producer) (c consumer))
                (%call-with-values p (lambda args (apply c args)))))))))

(define (null? x) (%null? x))

(define (pair? p) (%pair? p))
(define (cons x y) (%cons x y))
(define (car x) (%car x))
(define (cdr x) (%cdr x))

(define (set-car! x y) (%set-car! x y))
(define (set-cdr! x y) (%set-cdr! x y))

(define-syntax-rule (define-associative-eta-expansion f %f)
  (define f
    (case-lambda
     (() (%f))
     ((x) (%f x))
     ((x y) (%f x y))
     ((x y . z) (apply f (%f x y) z)))))

(define-associative-eta-expansion * %*)
(define-associative-eta-expansion + %+)

(define-syntax-rule (define-sub/div-eta-expansion f %f zero)
  (begin
    (define (%generic y . tail)
      (if (null? tail)
          (%f zero y)
          (let lp ((y y) (tail tail))
            (let ((y (%f y (car tail)))
                  (tail (cdr tail)))
              (if (null? tail)
                  y
                  (lp y tail))))))
    (define-syntax f
      (lambda (stx)
        (syntax-case stx ()
          ((_ . x) #'(%f . x))
          (f (identifier? #'f) #'%generic))))))

(define-sub/div-eta-expansion - %- 0)
(define-sub/div-eta-expansion / %/ 1)

(define-syntax-rule (define-comparison-expansion f %f)
  (begin
    (define (%generic x y . tail)
      (and (%f x y)
           (or (null? tail)
               (apply %generic y tail))))
    (define-syntax f
      (lambda (stx)
        (syntax-case stx ()
          ((_ x y . z) #'(%f x y . z))
          (f (identifier? #'f) #'%generic))))))

(define-comparison-expansion < %<)
(define-comparison-expansion <= %<=)
(define-comparison-expansion = %=)
(define-comparison-expansion >= %>=)
(define-comparison-expansion > %>)

(define (not x) (if x #f #t))

(define (and-map pred l)
  (or (null? l)
      (and (pred (car l))
           (and-map pred (cdr l)))))

(define (boolean? x) (match x ((or #f #t) #t) (_ #f)))
(define boolean=?
  (case-lambda
   ((x y)
    (check-type x boolean? 'boolean=?)
    (check-type y boolean? 'boolean=?)
    (eq? x y))
   ((x y . z)
    (let lp ((z z) (res (boolean=? x y)))
      (match z
        (() res)
        ((y . z)
         (lp z (boolean=? x y))))))))

(define (eq? x y) (%eq? x y))
(define (eqv? x y) (%eqv? x y))

(define (procedure? x) (%procedure? x))

;; Temp definitions!
(define map
  (case-lambda
    ((f l)
     (let lp ((l l))
       (match l
         (() '())
         ((x . l) (cons (f x) (lp l))))))
    ((f l1 l2)
     (let lp ((l1 l1) (l2 l2))
       (match l1
         (() '())
         ((x . l1)
          (match l2
            (() '())
            ((y . l2)
             (cons (f x y) (lp l1 l2))))))))))
(define for-each
  (case-lambda
    ((f l)
     (let lp ((l l))
       (unless (null? l)
         (f (car l))
         (lp (cdr l)))))
    ((f l1 l2)
     (let lp ((l1 l1) (l2 l2))
       (match l1
         (() (values))
         ((x . l1)
          (match l2
            (() (values))
            ((y . l2)
             (f x y)
             (lp l1 l2)))))))))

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
