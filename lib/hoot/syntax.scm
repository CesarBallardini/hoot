;;; Syntax primitives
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
;;; Primitive syntax.
;;;
;;; Code:

(library (hoot syntax)
  (export lambda case-lambda define
          lambda* case-lambda* define*
          let letrec letrec*
          begin if set!
          quote quasiquote unquote unquote-splicing
          define-syntax let-syntax letrec-syntax
          syntax-case syntax quasisyntax unsyntax unsyntax-splicing
          syntax-rules define-syntax-rule
          _
          ... => else
          let*
          or and
          cond case when unless
          do
          include include-ci include-from-path
          identifier? generate-temporaries free-identifier=? bound-identifier=?
          with-syntax identifier-syntax syntax-local-binding
          procedure-property
          target-runtime
          gensym)
  (import (hoot core-syntax)
          (only (hoot primitives)
                _
                ... => else
                cond case
                do
                include include-ci include-from-path
                identifier? generate-temporaries
                free-identifier=? bound-identifier=?
                with-syntax identifier-syntax syntax-local-binding
                procedure-property
                target-runtime
                gensym))

  (define-syntax syntax-rules
    (lambda (stx)
      (syntax-case stx ()
        ((_ (literal ...) ((kw . pat) template) ...)
         #'(lambda (stx')
             (syntax-case stx' (literal ...)
               ((_ . pat) #'template)
               ...))))))

  (define-syntax define-syntax-rule
    (syntax-rules ()
      ((_ (id . pat) template)
       (define-syntax id
         (syntax-rules () ((_ . pat) template))))))

  (define-syntax let*
    (syntax-rules ()
      ((_ () body0 body ...)
       (let () body0 body ...))
      ((_ ((x y) . z) . body)
       (let ((x y)) (let* z . body)))))

  (define-syntax and
    (syntax-rules ()
      ((_) #t)
      ((_ x) x)
      ((_ x . y) (if x (and . y) #f))))

  (define-syntax or
    (syntax-rules ()
      ((_) #f)
      ((_ x) x)
      ((_ x . y) (let ((t x)) (if t t (or . y))))))

  (define-syntax-rule (when test stmt stmt* ...)
    (if test (let () stmt stmt* ...)))

  (define-syntax-rule (unless test stmt stmt* ...)
    (if test (if #f #f) (let () stmt stmt* ...))))
