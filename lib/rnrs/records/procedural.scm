;;; R6RS procedural records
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

(library (rnrs records procedural (6))
  (export make-record-type-descriptor
          record-type-descriptor?
          make-record-constructor-descriptor

          record-constructor
          record-predicate
          record-accessor
          record-mutator)

  (import (only (hoot errors) make-unimplemented-error)
          (hoot records)
          (rnrs base (6))
          (rnrs conditions (6))
          (rnrs exceptions (6)))

  (define (make-record-type-descriptor name parent uid sealed? opaque? fields)
    (raise (make-unimplemented-error 'make-record-type-descriptor)))

  (define record-constructor-descriptor #f)

  (define (make-record-constructor-descriptor rtd parent-rcd protocol)
    (raise (make-unimplemented-error 'make-record-constructor-descriptor)))

  (define (record-constructor rcd)
    (raise (make-unimplemented-error 'record-constructor)))

  (define (record-accessor rtd k)
    (raise (make-unimplemented-error 'record-accessor)))

  (define (record-mutator rtd k)
    (raise (make-unimplemented-error 'record-mutator))))
