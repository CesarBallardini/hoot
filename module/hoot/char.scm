;;; (hoot chars) library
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
;;; Basic parts of (scheme chars).
;;;
;;; Code:

(library (hoot char)
  (export char-upcase
          char-downcase
          char-alphabetic?
          char-lower-case?
          char-numeric?
          char-upper-case?
          char-whitespace?

          string-upcase
          string-downcase)
  (import (rename (hoot primitives)
                  (%char->integer char->integer)
                  (%integer->char integer->char)
                  (%+ +)
                  (%- -)
                  (%error error)
                  (%string? string?)
                  (%vector-ref vector-ref)
                  (%<= <=)
                  (%= =)
                  (%raise-exception raise))
    (hoot bitwise)
    (hoot bitvectors)
    (hoot errors))

  (define-syntax-rule (check-type x predicate who)
    (unless (predicate x)
      (raise (make-type-error x who 'predicate))))

  ;; generated (scheme char) procedures:
  ;;   char-upcase
  ;;   char-downcase
  ;;   char-upper-case?
  ;;   char-lower-case?
  ;;   char-alphabetic?
  ;;   char-numeric?
  ;;   char-whitespace?
  (include-from-path "hoot/char-prelude")

  (define (string-upcase str)
    (check-type str string? 'string-upcase)
    (%inline-wasm
     '(func (param $str (ref string))
            (result (ref eq))
            (struct.new $string
                        (i32.const 0)
                        (call $string-upcase (local.get $str))))
     str))
  (define (string-downcase str)
    (check-type str string? 'string-downcase)
    (%inline-wasm
     '(func (param $str (ref string))
            (result (ref eq))
            (struct.new $string
                        (i32.const 0)
                        (call $string-downcase (local.get $str))))
     str)))
