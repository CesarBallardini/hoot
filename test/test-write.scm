;;; Copyright (C) 2023, 2025, 2026 Igalia, S.L.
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
;;; String tests.
;;;
;;; Code:

(use-modules (srfi srfi-64)
             (test utils))

(test-begin "test-write")

(define-syntax test-write
  (syntax-rules ()
    ((_ datum) (test-write (object->string datum) datum))
    ((_ expected-output datum)
     (test-write expected-output expected-output datum)
     )
    ((_ scheme-repr reflect-repr datum)
     (let ((output (string-append scheme-repr reflect-repr)))
       (with-additional-imports ((scheme write))
         (test-call output
                    (lambda (x)
                      (write x (current-output-port))
                      (flush-output-port (current-output-port))
                      x)
                    datum))))))

(test-write #f)
(test-write #t)
(test-write #nil)
(test-write '())
(test-write (if #f #f))
(let ((eof-object (lambda () the-eof-object)))
  (test-write (eof-object)))
(test-write 42)
(test-write -42)
(test-write 42.0)
(test-write -42.0)
(test-write #\a)
(test-write '(1 . 2))
(test-write '(1 2))
(test-write "foo")
(test-write 'foo)
(test-write #vu8())
(test-write #vu8(1 2 3))
(test-write #())
(test-write #(1 2 3))
(test-write #*)
(test-write #*110110)
(test-write "#<procedure>" (lambda () 42))
(test-write #:foo)
(test-write "#<port>" (open-input-string "foo"))
(test-write -0.0)
(test-write 0.0)
(test-write 4503599627370496.0) ;; 2**52
(test-write 4503599627370496.0) ;; -2**52

;; Unlike Guile, JavaScript's string->number always puts a + on an
;; exponent, and our JS runner prints values using reflect.js's
;; flonum_to_string.
(parameterize ((use-node? #f) (use-d8? #f))
  (test-write 8.98846567431158e307) ;; 2**1023
  (test-write 8.98846567431158e307)) ;; -2**1023

;; (/ 1.0 (ash 1 25)): the exact last two digits are …25.
(test-write "2.9802322387695312e-8" 2.9802322387695313e-8)
(test-write "2.9802322387695312e-8" 2.9802322387695312e-8)

;; Not yet implemented:
;;   Boxes
;;   Atomic boxes
;;   Weak tables
;;   Fluids
;;   Dynamic states
;;   Syntax
;;   Structs / records
;;   Parameters

(test-end* "test-write")
