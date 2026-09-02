;;; R6RS hashtables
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

(library (rnrs hashtables (6))
  (export equal-hash
          string-hash
          string-ci-hash
          symbol-hash

          make-eq-hashtable
          make-eqv-hashtable
          make-hashtable
          hashtable-mutable?
          hashtable-hash-function
          hashtable-equivalence-function
          hashtable-set!
          hashtable-ref
          hashtable-contains?
          hashtable-update!
          hashtable-delete!
          hashtable-size
          hashtable-copy
          hashtable-clear!
          hashtable-keys)
  (import (hoot errors)
          (rename (hoot hashtables)
                  (hash equal-hash)
                  (make-eq-hashtable hoot:make-eq-hashtable)
                  (make-eqv-hashtable hoot:make-eqv-hashtable)
                  (make-hashtable hoot:make-hashtable)
                  (hashtable-hash hashtable-hash-function)
                  (hashtable-equiv hashtable-equivalance-function)
                  (hashtable-ref hoot:hashtable-ref)
                  (hashtable-copy hoot:hashtable-copy)
                  (hashtable-keys hoot:hashtable-keys)
                  (hashtable-values hoot:hashtable-values))
          (hoot syntax)
          (hoot values)
          (hoot vectors))

  (define string-hash equal-hash)
  (define (string-hash-ci str)
    (raise (make-unimplemented-error 'string-hash-ci)))
  (define symbol-hash hashq)

  (define make-eq-hashtable
    (case-lambda
      (() (hoot:make-eq-hashtable))
      ((size) (hoot:make-eq-hashtable))))

  (define make-eqv-hashtable
    (case-lambda
      (() (hoot:make-eqv-hashtable))
      ((size) (hoot:make-eqv-hashtable))))

  (define make-hashtable
    (case-lambda
      ((hash equiv?) (hoot:make-hashtable hash equiv?))
      ((hash equiv? size) (hoot:make-hashtable hash equiv?))))

  (define (hashtable-mutable? table)
    (hashtable? table))

  (define (hashtable-ref table key default)
    (hoot:hashtable-ref table key default))

  (define (hashtable-update! table key proc default)
    (raise (make-unimplemented-error 'hashtable-update!)))

  (define hashtable-copy
    (case-lambda
      ((table)
       (hoot:hashtable-copy table))
      ((table mutable?)
       (unless mutable?
         (error "immutable R6RS hashtables unimplemented"))
       (hoot:hashtable-copy table))))

  (define (hashtable-keys table)
    (list->vector (hoot:hashtable-keys table)))

  (define (hashtable-values table)
    (list->vector (hoot:hashtable-values table)))

  (define (hashtable-entries table)
    (values (hashtable-keys table) (hashtable-values table))))
