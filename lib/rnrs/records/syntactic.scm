;;; R6RS syntactic records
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
(library (rnrs records syntactic (6))
  (export define-record-type
          record-type-descriptor
          record-constructor-descriptor)
  (import (hoot lists)
          (hoot pairs)
          (prefix (hoot records) hoot:)
          (hoot symbols)
          (hoot syntax)
          (hoot syntax-objects))

  ;; TODO: Support all specified syntax.  What's here is just enough
  ;; to compile faster-minikanren.
  (define-syntax define-record-type
    (lambda (stx)
      (define (identifier-prefix id pre)
        (datum->syntax id (symbol-append pre (syntax->datum id))))
      (define (constructor-name id)
        (identifier-prefix id 'make-))
      (define (predicate-name id)
        (datum->syntax id (symbol-append (syntax->datum id) '?)))
      (define (field-accessor-names id fields)
        (let ((pre (symbol-append (syntax->datum id) '-)))
          (map (lambda (id)
                 (list id (identifier-prefix id pre)))
               fields)))
      (syntax-case stx (fields)
        ((_ name (fields field ...))
         (identifier? #'name)
         (with-syntax ((constructor (constructor-name #'name))
                       (predicate (predicate-name #'name))
                       (((field accessor) ...)
                        (field-accessor-names #'name #'(field ...))))
           #'(hoot:define-record-type name
               (constructor field ...)
               predicate
               (field accessor) ...))))))

  (define-syntax record-type-descriptor
    (syntax-rules ()
      ((_ . _)
       (syntax-error "record-type-descriptor unimplemented"))))

  (define-syntax record-constructor-descriptor
    (syntax-rules ()
      ((_ . _)
       (syntax-error "record-constructor-descriptor unimplemented")))))
