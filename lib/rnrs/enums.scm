;;; R6RS enums
;;; Copyright (C) 2026 David Thompson <dave@spritely.institute>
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

(library (rnrs enums (6))
  (export make-enumeration
          enum-set-universe
          enum-set-indexer
	  enum-set-constructor
          enum-set->list
          enum-set-member?
          enum-set-subset?
	  enum-set=?
          enum-set-union
          enum-set-intersection
          enum-set-difference
	  enum-set-complement
          enum-set-projection
          define-enumeration)
  (import (only (hoot errors) make-unimplemented-error raise)
          (hoot syntax))

  (define (make-enumeration symbol-list)
    (raise (make-unimplemented-error 'make-enumeration)))

  (define (enum-set-universe enum-set)
    (raise (make-unimplemented-error 'enum-set-universe)))

  (define (enum-set-indexer enum-set)
    (raise (make-unimplemented-error 'enum-set-indexer)))

  (define (enum-set-constructor enum-set)
    (raise (make-unimplemented-error 'enum-set-constructor)))

  (define (enum-set->list enum-set)
    (raise (make-unimplemented-error 'enum-set->list)))

  (define (enum-set-member? symbol enum-set)
    (raise (make-unimplemented-error 'enum-set-member?)))

  (define (enum-set-subset? enum-set-1 enum-set-2)
    (raise (make-unimplemented-error 'enum-set-subset?)))

  (define (enum-set=? enum-set-1 enum-set-2)
    (raise (make-unimplemented-error 'enum-set=?)))

  (define (enum-set-union enum-set-1 enum-set-2)
    (raise (make-unimplemented-error 'enum-set-union)))

  (define (enum-set-intersection enum-set-1 enum-set-2)
    (raise (make-unimplemented-error 'enum-set-intersection)))

  (define (enum-set-difference enum-set-1 enum-set-2)
    (raise (make-unimplemented-error 'enum-set-difference)))

  (define (enum-set-complement enum-set)
    (raise (make-unimplemented-error 'enum-set-complement)))

  (define (enum-set-projection enum-set-1 enum-set-2)
    (raise (make-unimplemented-error 'enum-set-projection)))

  (define-syntax define-enumeration
    (syntax-rules ()
      ((_ type-name (symbol ...) constructor-syntax)
       (syntax-error "define-enumeration unimplemented")))))
