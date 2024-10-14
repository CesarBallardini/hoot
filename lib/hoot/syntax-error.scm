;;; Syntax errors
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
;;; Syntax errors.
;;;
;;; Code:

(library (hoot syntax-error)
  (export syntax-violation
          syntax-error)
  (import (hoot syntax)
          (hoot eq)
          (hoot errors)
          (rename (only (hoot primitives) %string? %symbol?)
                  (%string? string?)
                  (%symbol? symbol?))
          (hoot syntax-objects))

  ;; Anywhere that would catch a syntax-violation should pull source off
  ;; the form and subform, instead of expecting it as a &source
  ;; annotation.
  (define* (syntax-violation who message form #:optional subform)
    (lambda* (who message form #:optional subform)
      (define (false-or-string-or-symbol? x)
        (or (eq? x #f) (string? x) (symbol? x)))
      (check-type who false-or-string-or-symbol? 'syntax-violation)
      (check-type message string? 'syntax-violation)
      (raise (make-syntax-violation who message form subform))))

  (define-syntax syntax-error
    (lambda (stx)
      (syntax-case stx ()
        ((_ (kw . operands) message arg ...)
         (string? (syntax->datum #'message))
         (syntax-violation (syntax->datum #'kw)
                           (syntax->datum #'message)
                           #'(kw . operands)))
        ((_ message arg ...)
         (string? (syntax->datum #'message))
         (syntax-violation 'syntax-error
                           (syntax->datum #'message)
                           #'(syntax-error message arg ...)))))))

