;;; R6RS record inspection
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

(library (rnrs records inspection (6))
  (export record-type-name
          record-type-parent
          record-type-uid
          record-type-generative?
          record-type-sealed?
          record-type-opaque?
          record-type-field-names
          record-field-mutable?
          record?
          record-rtd?)
  (import (hoot errors)
          (hoot records)
          (hoot syntax))

  (define (record-type-name rtd)
    (raise (make-unimplemented-error 'record-type-name)))

  (define (record-type-parent rtd)
    (raise (make-unimplemented-error 'record-type-parent)))

  (define (record-type-uid rtd)
    (raise (make-unimplemented-error 'record-type-uid)))

  (define (record-type-generative? rtd)
    (raise (make-unimplemented-error 'record-type-generative?)))

  (define (record-type-sealed? rtd)
    (raise (make-unimplemented-error 'record-type-sealed?)))

  (define (record-type-opaque? rtd)
    (raise (make-unimplemented-error 'record-type-opaque?)))

  (define (record-type-field-names rtd)
    (raise (make-unimplemented-error 'record-type-field-names)))

  (define (record-field-mutable? rtd idx)
    (raise (make-unimplemented-error 'record-field-mutable?)))

  (define (record-rtd record)
    (raise (make-unimplemented-error 'record-rtd))))
