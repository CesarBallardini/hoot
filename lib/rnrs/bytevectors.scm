;;; Bytevectors
;;; Copyright (C) 2024, 2026 David Thompson <dave@spritely.institute>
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
;;; R6RS bytevectors.
;;;
;;; Code:

(library (rnrs bytevectors (6))
  (export endianness
          native-endianness
          make-bytevector
          bytevector?
          bytevector=?
          bytevector-fill!
          bytevector-length
          bytevector-u8-ref
          bytevector-u8-set!
          bytevector-s8-ref
          bytevector-s8-set!
          bytevector-u16-native-ref
          bytevector-u16-ref
          bytevector-u16-native-set!
          bytevector-s16-ref
          bytevector-s16-native-ref
          bytevector-s16-set!
          bytevector-s16-native-set!
          bytevector-u32-ref
          bytevector-u32-native-ref
          bytevector-u32-set!
          bytevector-u32-native-set!
          bytevector-s32-ref
          bytevector-s32-native-ref
          bytevector-s32-set!
          bytevector-s32-native-set!
          bytevector-u64-ref
          bytevector-u64-native-ref
          bytevector-u64-set!
          bytevector-u64-native-set!
          bytevector-s64-ref
          bytevector-s64-native-ref
          bytevector-s64-set!
          bytevector-s64-native-set!
          bytevector-uint-ref
          bytevector-uint-set!
          bytevector-sint-ref
          bytevector-sint-set!
          bytevector-ieee-single-ref
          bytevector-ieee-single-native-ref
          bytevector-ieee-single-set!
          bytevector-ieee-single-native-set!
          bytevector-ieee-double-ref
          bytevector-ieee-double-native-ref
          bytevector-ieee-double-set!
          bytevector-ieee-double-native-set!
          bytevector-copy
          bytevector-copy!
          bytevector->u8-list
          bytevector->uint-list
          bytevector->sint-list
          u8-list->bytevector
          uint-list->bytevector
          sint-list->bytevector
          string->utf8
          string->utf16
          string->utf32
          utf8->string
          utf16->string
          utf32->string)
  (import (rename (hoot bytevectors)
                  (bytevector-copy hoot:bytevector-copy)
                  (bytevector-copy! hoot:bytevector-copy!))
          (only (hoot errors) make-unimplemented-error raise)
          (hoot numbers)
          (only (hoot strings) string->utf8 utf8->string)
          (hoot syntax))

  (define (bytevector=? bv1 bv2)
    (raise (make-unimplemented-error 'bytevector=?)))

  (define (bytevector-fill! bv fill)
    (raise (make-unimplemented-error 'bytevector-fill!)))

  (define (bytevector-copy bv)
    (hoot:bytevector-copy bv))

  (define (bytevector-copy! source source-start target target-start len)
    (hoot:bytevector-copy! target target-start source source-start (+ source-start len)))

  (define (bytevector->u8-list bv)
    (raise (make-unimplemented-error 'bytevector->u8-list)))

  (define (bytevector->uint-list bv e size)
    (raise (make-unimplemented-error 'bytevector->uint-list)))

  (define (bytevector->sint-list bv e size)
    (raise (make-unimplemented-error 'bytevector->sint-list)))

  (define (u8-list->bytevector lst)
    (raise (make-unimplemented-error 'u8-list->bytevector)))

  (define (uint-list->bytevector lst e size)
    (raise (make-unimplemented-error 'uint-list->bytevector)))

  (define (sint-list->bytevector lst e size)
    (raise (make-unimplemented-error 'sint-list->bytevector)))

  (define* (string->utf16 str #:optional (e (native-endianness)))
    (raise (make-unimplemented-error 'string->utf16)))

  (define* (string->utf32 str #:optional (e (native-endianness)))
    (raise (make-unimplemented-error 'string->utf32)))

  (define* (utf16->string bv e #:optional endianness-mandatory?)
    (raise (make-unimplemented-error 'utf16->string)))

  (define* (utf32->string bv e #:optional endianness-mandatory?)
    (raise (make-unimplemented-error 'utf32->string))))
