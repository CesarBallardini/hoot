;;; Pass to lower bigint toolchain proposal
;;; Copyright (C) 2023, 2024, 2026 Igalia, S.L.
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
;;; Hoot represents bigints using `(ref bigint)` from the bigint
;;; toolchain proposal.  This wasm-to-wasm pass lowers a module with
;;; `bigint` to one without.
;;;
;;; There are three possible lowering strategies:
;;;
;;;   1. The engine supports the bigint proposal directly, and so no
;;;      lowering is necessary.  This is the case for Hoot's VM.
;;;
;;;   2. The embedder exposes a set of importable functions to operate
;;;      on host-managed bigints, which flow into wasm as `(ref
;;;      extern)`.  This is the case when targetting Wasm in JS engines,
;;;      for example, because there we can use JS `BigInt`.
;;;
;;;   3. We add a native bigint implementation to the residual binary,
;;;      based on arrays of 64-bit limbs.
;;;
;;; Bigint is a "toolchain proposal", a political compromise that
;;; recognises that probably there will be no direct support for BigInt
;;; in most Wasm hosts.  It aims to support the use cases both of
;;; languages like JS with a disjoint bigint type, as well as languages
;;; with a uniform numeric type, with fixnums that overflow to bignums.
;;;
;;; This module implements lowering strategies (1) and (2) from above.
;;;
;;; Code:

(define-module (wasm lower-bigint)
  #:use-module (ice-9 match)
  #:use-module ((srfi srfi-1) #:select (filter-map))
  #:use-module (wasm link)
  #:use-module (wasm types)
  #:use-module (wasm wat)
  #:export (lower-bigint))

(define (bigint-import-stdlib new-fixed-procs)
  (define (new-fixed-proc-name stem n)
    (symbol-append stem (string->symbol (number->string n))))
  (define (make-host-new-fixed-procs)
    (let lp ((n 0))
      (if (zero? (logand (ash 1 n) new-fixed-procs))
          (if (< (ash 1 n) new-fixed-procs)
              (lp (1+ n))
              '())
          (cons `(func ,(new-fixed-proc-name '$bigint.host.new_fixed_ n)
                       (import "rt"
                               ,(symbol->string
                                 (new-fixed-proc-name 'bigint_new_fixed_ n)))
                       (param i32 ,@(make-list n 'i64))
                       (result (ref extern)))
                (lp (1+ n))))))
  (define (make-new-fixed-procs)
    (let lp ((n 0))
      (if (zero? (logand (ash 1 n) new-fixed-procs))
          (if (< (ash 1 n) new-fixed-procs)
              (lp (1+ n))
              '())
          (cons `(func ,(new-fixed-proc-name '$bigint.new_fixed_ n)
                       (param i32 ,@(make-list n 'i64))
                       (result (ref $bigint))
                       (struct.new $bigint
                                   (call ,(new-fixed-proc-name
                                           '$bigint.host.new_fixed_ n)
                                         ,@(map (lambda (n)
                                                  `(local.get ,n))
                                                (iota (1+ n))))))
                (lp (1+ n))))))

  (wat->wasm
   `((type $bigint (struct (field $extern (ref extern))))
     (type $bigint-limbs (array (mut i64)))

     (func $bigint->extern
           (param $bigint (ref $bigint))
           (result (ref extern))
           (struct.get $bigint $extern (local.get $bigint)))
     (func $extern->bigint (param $extern (ref extern))
           (result (ref $bigint))
           (struct.new $bigint (local.get $extern)))

     (func $nullable-bigint->extern
           (param $bigint (ref null $bigint))
           (result (ref null extern))
           (if (ref null extern)
               (ref.is_null (local.get $bigint))
               (then (ref.null extern))
               (else (return_call $bigint->extern
                                  (ref.as_non_null (local.get $bigint))))))

     (func $nullable-extern->bigint
           (param $extern (ref null extern))
           (result (ref null $bigint))
           (if (ref null $bigint)
               (ref.is_null (local.get $extern))
               (then (ref.null $bigint))
               (else (return_call $extern->bigint
                                  (ref.as_non_null (local.get $extern))))))

     ,@(make-host-new-fixed-procs)
     (func $bigint.host.from_i32_s (import "rt" "bigint_from_i32_s")
           (param i32) (result (ref extern)))
     (func $bigint.host.from_i32_u (import "rt" "bigint_from_i32_u")
           (param i32) (result (ref extern)))
     (func $bigint.host.from_i64_s (import "rt" "bigint_from_i64_s")
           (param i64) (result (ref extern)))
     (func $bigint.host.from_i64_u (import "rt" "bigint_from_i64_u")
           (param i64) (result (ref extern)))
     (func $bigint.host.wrap_i32 (import "rt" "bigint_wrap_i32")
           (param (ref extern)) (result i32))
     (func $bigint.host.wrap_i64 (import "rt" "bigint_wrap_i64")
           (param (ref extern)) (result i64))
     (func $bigint.host.trunc_i32_s (import "rt" "bigint_trunc_i32_s")
           (param (ref extern)) (result i32))
     (func $bigint.host.trunc_i32_u (import "rt" "bigint_trunc_i32_u")
           (param (ref extern)) (result i32))
     (func $bigint.host.trunc_i64_s (import "rt" "bigint_trunc_i64_s")
           (param (ref extern)) (result i64))
     (func $bigint.host.trunc_i64_u (import "rt" "bigint_trunc_i64_u")
           (param (ref extern)) (result i64))
     (func $bigint.host.fits_i32_s (import "rt" "bigint_fits_i32_s")
           (param (ref extern)) (result i32))
     (func $bigint.host.fits_i32_u (import "rt" "bigint_fits_i32_u")
           (param (ref extern)) (result i32))
     (func $bigint.host.fits_i64_s (import "rt" "bigint_fits_i64_s")
           (param (ref extern)) (result i32))
     (func $bigint.host.fits_i64_u (import "rt" "bigint_fits_i64_u")
           (param (ref extern)) (result i32))
     (func $bigint.host.trunc_f64 (import "rt" "bigint_trunc_f64")
           (param f64) (result (ref extern)))
     (func $bigint.host.to_f64 (import "rt" "bigint_to_f64")
           (param (ref extern)) (result f64))
     (func $bigint.host.add (import "rt" "bigint_add")
           (param (ref extern) (ref extern)) (result (ref extern)))
     (func $bigint.host.sub (import "rt" "bigint_sub")
           (param (ref extern) (ref extern)) (result (ref extern)))
     (func $bigint.host.mul (import "rt" "bigint_mul")
           (param (ref extern) (ref extern)) (result (ref extern)))
     (func $bigint.host.neg (import "rt" "bigint_neg")
           (param (ref extern)) (result (ref extern)))
     (func $bigint.host.abs (import "rt" "bigint_abs")
           (param (ref extern)) (result (ref extern)))
     (func $bigint.host.div_trunc (import "rt" "bigint_div_trunc")
           (param (ref extern) (ref extern)) (result (ref extern)))
     (func $bigint.host.rem_trunc (import "rt" "bigint_rem_trunc")
           (param (ref extern) (ref extern)) (result (ref extern)))
     (func $bigint.host.div_floor (import "rt" "bigint_div_floor")
           (param (ref extern) (ref extern)) (result (ref extern)))
     (func $bigint.host.rem_floor (import "rt" "bigint_rem_floor")
           (param (ref extern) (ref extern)) (result (ref extern)))
     (func $bigint.host.divrem_trunc (import "rt" "bigint_divrem_trunc")
           (param (ref extern) (ref extern)) (result (ref extern) (ref extern)))
     (func $bigint.host.divrem_floor (import "rt" "bigint_divrem_floor")
           (param (ref extern) (ref extern)) (result (ref extern) (ref extern)))
     (func $bigint.host.pow (import "rt" "bigint_pow")
           (param (ref extern) i64) (result (ref extern)))
     (func $bigint.host.and (import "rt" "bigint_and")
           (param (ref extern) (ref extern)) (result (ref extern)))
     (func $bigint.host.or (import "rt" "bigint_or")
           (param (ref extern) (ref extern)) (result (ref extern)))
     (func $bigint.host.xor (import "rt" "bigint_xor")
           (param (ref extern) (ref extern)) (result (ref extern)))
     (func $bigint.host.not (import "rt" "bigint_not")
           (param (ref extern)) (result (ref extern)))
     (func $bigint.host.shl (import "rt" "bigint_shl")
           (param (ref extern) i64) (result (ref extern)))
     (func $bigint.host.shr (import "rt" "bigint_shr")
           (param (ref extern) i64) (result (ref extern)))
     (func $bigint.host.wrap_s (import "rt" "bigint_wrap_s")
           (param (ref extern) i64) (result (ref extern)))
     (func $bigint.host.wrap_u (import "rt" "bigint_wrap_u")
           (param (ref extern) i64) (result (ref extern)))
     (func $bigint.host.popcnt (import "rt" "bigint_popcnt")
           (param (ref extern)) (result i32))
     (func $bigint.host.compare (import "rt" "bigint_compare")
           (param (ref extern) (ref extern)) (result i32))
     (func $bigint.host.compare_f64 (import "rt" "bigint_compare_f64")
           (param (ref extern) f64) (result i32))
     (func $bigint.host.is_negative (import "rt" "bigint_is_negative")
           (param (ref extern)) (result i32))
     (func $bigint.host.bit_length (import "rt" "bigint_bit_length")
           (param (ref extern)) (result i32))

     ,@(make-new-fixed-procs)
     (func $bigint.from_i32_s
           (param i32) (result (ref $bigint))
           (struct.new $bigint (call $bigint.host.from_i32_s (local.get 0))))
     (func $bigint.from_i32_u
           (param i32) (result (ref $bigint))
           (struct.new $bigint (call $bigint.host.from_i32_u (local.get 0))))
     (func $bigint.from_i64_s
           (param i64) (result (ref $bigint))
           (struct.new $bigint (call $bigint.host.from_i64_s (local.get 0))))
     (func $bigint.from_i64_u
           (param i64) (result (ref $bigint))
           (struct.new $bigint (call $bigint.host.from_i64_u (local.get 0))))
     (func $bigint.wrap_i32
           (param (ref null $bigint)) (result i32)
           (return_call $bigint.host.wrap_i32
                        (struct.get $bigint $extern (local.get 0))))
     (func $bigint.wrap_i64
           (param (ref null $bigint)) (result i64)
           (return_call $bigint.host.wrap_i64
                        (struct.get $bigint $extern (local.get 0))))
     (func $bigint.trunc_i32_s
           (param (ref null $bigint)) (result i32)
           (return_call $bigint.host.trunc_i32_s
                        (struct.get $bigint $extern (local.get 0))))
     (func $bigint.trunc_i32_u
           (param (ref null $bigint)) (result i32)
           (return_call $bigint.host.trunc_i32_u
                        (struct.get $bigint $extern (local.get 0))))
     (func $bigint.trunc_i64_s
           (param (ref null $bigint)) (result i64)
           (return_call $bigint.host.trunc_i64_s
                        (struct.get $bigint $extern (local.get 0))))
     (func $bigint.trunc_i64_u
           (param (ref null $bigint)) (result i64)
           (return_call $bigint.host.trunc_i64_u
                        (struct.get $bigint $extern (local.get 0))))
     (func $bigint.fits_i32_s
           (param (ref null $bigint)) (result i32)
           (return_call $bigint.host.fits_i32_s
                        (struct.get $bigint $extern (local.get 0))))
     (func $bigint.fits_i32_u
           (param (ref null $bigint)) (result i32)
           (return_call $bigint.host.fits_i32_u
                        (struct.get $bigint $extern (local.get 0))))
     (func $bigint.fits_i64_s
           (param (ref null $bigint)) (result i32)
           (return_call $bigint.host.fits_i64_s
                        (struct.get $bigint $extern (local.get 0))))
     (func $bigint.fits_i64_u
           (param (ref null $bigint)) (result i32)
           (return_call $bigint.host.fits_i64_u
                        (struct.get $bigint $extern (local.get 0))))
     (func $bigint.trunc_f64
           (param f64) (result (ref $bigint))
           (struct.new $bigint (call $bigint.host.trunc_f64 (local.get 0))))
     (func $bigint.to_f64
           (param (ref null $bigint)) (result f64)
           (return_call $bigint.host.to_f64
                        (struct.get $bigint $extern (local.get 0))))
     (func $bigint.add
           (param (ref null $bigint) (ref null $bigint)) (result (ref $bigint))
           (struct.new $bigint
                       (call $bigint.host.add
                             (struct.get $bigint $extern (local.get 0))
                             (struct.get $bigint $extern (local.get 1)))))
     (func $bigint.sub
           (param (ref null $bigint) (ref null $bigint)) (result (ref $bigint))
           (struct.new $bigint
                       (call $bigint.host.sub
                             (struct.get $bigint $extern (local.get 0))
                             (struct.get $bigint $extern (local.get 1)))))
     (func $bigint.mul
           (param (ref null $bigint) (ref null $bigint)) (result (ref $bigint))
           (struct.new $bigint
                       (call $bigint.host.mul
                             (struct.get $bigint $extern (local.get 0))
                             (struct.get $bigint $extern (local.get 1)))))
     (func $bigint.neg
           (param (ref null $bigint)) (result (ref $bigint))
           (struct.new $bigint
                       (call $bigint.host.neg
                             (struct.get $bigint $extern (local.get 0)))))
     (func $bigint.abs
           (param (ref null $bigint)) (result (ref $bigint))
           (struct.new $bigint
                       (call $bigint.host.abs
                             (struct.get $bigint $extern (local.get 0)))))
     (func $bigint.div_trunc
           (param (ref null $bigint) (ref null $bigint)) (result (ref $bigint))
           (struct.new $bigint
                       (call $bigint.host.div_trunc
                             (struct.get $bigint $extern (local.get 0))
                             (struct.get $bigint $extern (local.get 1)))))
     (func $bigint.rem_trunc
           (param (ref null $bigint) (ref null $bigint)) (result (ref $bigint))
           (struct.new $bigint
                       (call $bigint.host.rem_trunc
                             (struct.get $bigint $extern (local.get 0))
                             (struct.get $bigint $extern (local.get 1)))))
     (func $bigint.div_floor
           (param (ref null $bigint) (ref null $bigint)) (result (ref $bigint))
           (struct.new $bigint
                       (call $bigint.host.div_floor
                             (struct.get $bigint $extern (local.get 0))
                             (struct.get $bigint $extern (local.get 1)))))
     (func $bigint.rem_floor
           (param (ref null $bigint) (ref null $bigint)) (result (ref $bigint))
           (struct.new $bigint
                       (call $bigint.host.rem_floor
                             (struct.get $bigint $extern (local.get 0))
                             (struct.get $bigint $extern (local.get 1)))))
     (func $bigint.divrem_trunc
           (param (ref null $bigint) (ref null $bigint)) (result (ref $bigint) (ref $bigint))
           (local $t (ref extern))
           (call $bigint.host.divrem_trunc
                 (struct.get $bigint $extern (local.get 0))
                 (struct.get $bigint $extern (local.get 1)))
           (local.set $t)
           (struct.new $bigint)
           (struct.new $bigint (local.get $t)))
     (func $bigint.divrem_floor
           (param (ref null $bigint) (ref null $bigint)) (result (ref $bigint) (ref $bigint))
           (local $t (ref extern))
           (call $bigint.host.divrem_floor
                 (struct.get $bigint $extern (local.get 0))
                 (struct.get $bigint $extern (local.get 1)))
           (local.set $t)
           (struct.new $bigint)
           (struct.new $bigint (local.get $t)))
     (func $bigint.pow
           (param (ref null $bigint) i64) (result (ref $bigint))
           (struct.new $bigint
                       (call $bigint.host.pow
                             (struct.get $bigint $extern (local.get 0))
                             (local.get 1))))
     (func $bigint.and
           (param (ref null $bigint) (ref null $bigint)) (result (ref $bigint))
           (struct.new $bigint
                       (call $bigint.host.and
                             (struct.get $bigint $extern (local.get 0))
                             (struct.get $bigint $extern (local.get 1)))))
     (func $bigint.or
           (param (ref null $bigint) (ref null $bigint)) (result (ref $bigint))
           (struct.new $bigint
                       (call $bigint.host.or
                             (struct.get $bigint $extern (local.get 0))
                             (struct.get $bigint $extern (local.get 1)))))
     (func $bigint.xor
           (param (ref null $bigint) (ref null $bigint)) (result (ref $bigint))
           (struct.new $bigint
                       (call $bigint.host.xor
                             (struct.get $bigint $extern (local.get 0))
                             (struct.get $bigint $extern (local.get 1)))))
     (func $bigint.not
           (param (ref null $bigint)) (result (ref $bigint))
           (struct.new $bigint
                       (call $bigint.host.not
                             (struct.get $bigint $extern (local.get 0)))))
     (func $bigint.shl
           (param (ref null $bigint) i64) (result (ref $bigint))
           (struct.new $bigint
                       (call $bigint.host.shl
                             (struct.get $bigint $extern (local.get 0))
                             (local.get 1))))
     (func $bigint.shr
           (param (ref null $bigint) i64) (result (ref $bigint))
           (struct.new $bigint
                       (call $bigint.host.shr
                             (struct.get $bigint $extern (local.get 0))
                             (local.get 1))))
     (func $bigint.wrap_s
           (param (ref null $bigint) i64) (result (ref $bigint))
           (struct.new $bigint
                       (call $bigint.host.wrap_s
                             (struct.get $bigint $extern (local.get 0))
                             (local.get 1))))
     (func $bigint.wrap_u
           (param (ref null $bigint) i64) (result (ref $bigint))
           (struct.new $bigint
                       (call $bigint.host.wrap_u
                             (struct.get $bigint $extern (local.get 0))
                             (local.get 1))))
     (func $bigint.popcnt
           (param (ref null $bigint)) (result i32)
           (return_call $bigint.host.popcnt
                        (struct.get $bigint $extern (local.get 0))))
     (func $bigint.compare
           (param (ref null $bigint) (ref null $bigint)) (result i32)
           (return_call $bigint.host.compare
                        (struct.get $bigint $extern (local.get 0))
                        (struct.get $bigint $extern (local.get 1))))
     (func $bigint.compare_f64
           (param (ref null $bigint) f64) (result i32)
           (return_call $bigint.host.compare_f64
                        (struct.get $bigint $extern (local.get 0))
                        (local.get 1)))
     (func $bigint.is_negative
           (param (ref null $bigint)) (result i32)
           (return_call $bigint.host.is_negative
                        (struct.get $bigint $extern (local.get 0))))
     (func $bigint.bit_length
           (param (ref null $bigint)) (result i32)
           (return_call $bigint.host.bit_length
                        (struct.get $bigint $extern (local.get 0))))
     (func $bigint.limb_count
           (param (ref null $bigint)) (result i32)
           (i32.shr_u (i32.add (call $bigint.bit_length (local.get 0))
                               (i32.const 63))
                      (i32.const 6)))
     (func $bigint.limb_ref
           (param (ref null $bigint) i32) (result i64)
           (if (i32.le_u (call $bigint.limb_count (local.get 0))
                         (local.get 1))
               (then (unreachable)))
           (return_call $bigint.host.wrap_i64
                        (call $bigint.host.shr
                              (call $bigint.host.abs
                                    (struct.get $bigint $extern (local.get 0)))
                              (i64.shl (i64.extend_i32_u (local.get 1))
                                       (i64.const 6)))))
     (func $bigint.limb_copy
           (param (ref null $bigint-limbs) i32 (ref null $bigint) i32 i32)
           (local $i i32)
           (local $n (ref extern))
           (if (i64.lt_u (i64.extend_i32_u
                          (call $bigint.limb_count (local.get 2)))
                         (i64.add (i64.extend_i32_u (local.get 3))
                                  (i64.extend_i32_u (local.get 4))))
               (then (unreachable)))
           (if (i64.lt_u (i64.extend_i32_u (array.len (local.get 0)))
                         (i64.add (i64.extend_i32_u (local.get 1))
                                  (i64.extend_i32_u (local.get 4))))
               (then (unreachable)))
           (local.set $n
                      (call $bigint.host.shr
                            (call $bigint.host.abs
                                  (struct.get $bigint $extern (local.get 2)))
                            (i64.shl (i64.extend_i32_u (local.get 3))
                                     (i64.const 6))))
           (block
            $done
            (loop $lp
              (br_if $done (i32.eq (local.get $i) (local.get 4)))
              (array.set $bigint-limbs (local.get 0)
                         (i32.add (local.get 1) (local.get $i))
                         (call $bigint.host.wrap_i64 (local.get $n)))
              (local.set $i (i32.add (local.get $i) (i32.const 1)))
              (local.set $n (call $bigint.host.shr (local.get $n)
                                  (i64.const 64)))
              (br $lp))))
     (func $bigint.from_limbs
           (param i32 (ref null $bigint-limbs) i32 i32) (result (ref $bigint))
           (local $i i32)
           (local $n (ref extern))
           (if (i64.lt_u (i64.extend_i32_u (array.len (local.get 1)))
                         (i64.add (i64.extend_i32_u (local.get 2))
                                  (i64.extend_i32_u (local.get 3))))
               (then (unreachable)))
           (local.set $n (call $bigint.host.from_i64_u (i64.const 0)))
           (block
            $done
            (loop $lp
              (br_if $done (i32.eq (local.get $i) (local.get 3)))
              (local.set $n
                         (call $bigint.host.or
                               (local.get $n)
                               (call $bigint.host.shl
                                     (call $bigint.host.from_i64_u
                                           (array.get $bigint-limbs
                                                      (local.get 1)
                                                      (i32.add (local.get 2)
                                                               (local.get $i))))
                                     (i64.shl (i64.extend_i32_u (local.get $i))
                                              (i64.const 6)))))
              (local.set $i (i32.add (local.get $i) (i32.const 1)))
              (br $lp)))           
           (if (local.get 0)
               (then (local.set $n (call $bigint.host.neg (local.get $n)))))
           (struct.new $bigint (local.get $n))))))

;; Some imports and exports are to other wasm modules, and some are to
;; the host.  Imports and exports to other wasm modules should be
;; lowered to $bigint, whereas "external" interfaces to the host should
;; also be wrapped with bigint->extern.  The right way to know
;; whether an import or export is internal or external is to use some
;; kind of explicit information in a custom section.  For now, though,
;; we just look at the name under which the function is imported or
;; exported, because that's compatible with what the hoot compiler does.
(define (import-is-external? mod name)
  (not (string-prefix? "$" name)))
(define (export-is-external? name)
  (not (string-prefix? "$" name)))

(define* (lower-bigint/imports wasm #:key
                               (import-is-external? import-is-external?)
                               (export-is-external? export-is-external?))
  (define make-id
    (let ((counter 0))
      (lambda (stem)
        (let ((sym (string->symbol (format #f "~a-~a" stem counter))))
          (set! counter (1+ counter))
          sym))))

  (define %bigints (make-hash-table))
  (define (intern-bigint! n)
    (or (hash-ref %bigints n)
        (let ((id (make-id '$bigint-const)))
          (hash-set! %bigints n id)
          id)))

  (define new-fixed-procs 0)
  (define (bigint-new-fixed-proc n)
    (set! new-fixed-procs (logior new-fixed-procs (ash 1 n)))
    (symbol-append '$bigint.new_fixed_ (string->symbol (number->string n))))

  (match wasm
    (($ <wasm> id types imports funcs tables memories globals exports start
        elems datas tags strings custom)
     ;; need to replace bigint-typed imports with wrappers
     (define (visit-heap-type type)
       (match type
         ('bigint '$bigint)
         (_ type)))
     (define (visit-val-type type)
       (match type
         (($ <ref-type> nullable? ht)
          (make-ref-type nullable? (visit-heap-type ht)))
         (_ type)))
     (define (visit-ref-type type)
       (visit-val-type type))
     (define (visit-param param)
       (match param
         (($ <param> id type)
          (make-param id (visit-val-type type)))))
     (define (visit-field field)
       (match field
         (($ <field> id mutable? type)
          (make-field id mutable? (visit-val-type type)))))
     (define (visit-func-sig type)
       (match type
         (($ <func-sig> params results)
          (make-func-sig (map visit-param params)
                         (map visit-val-type results)))))
     (define (visit-base-type type)
       (match type
         (($ <struct-type> fields)
          (make-struct-type (map visit-field fields)))
         (($ <array-type> mutable? type)
          (make-array-type mutable? (visit-val-type type)))
         (_
          (visit-func-sig type))))
     (define (visit-sub-type type)
       (match type
         (($ <sub-type> final? supers type)
          (make-sub-type final? supers (visit-base-type type)))
         (_ (visit-base-type type))))
     (define (visit-type-use type)
       (match type
         (($ <type-use> id sig)
          (make-type-use id (visit-func-sig sig)))))
     (define (visit-table-type type)
       (match type
         (($ <table-type> limits elem-type)
          (make-table-type limits (visit-val-type elem-type)))))
     (define (visit-global-type type)
       (match type
         (($ <global-type> mutable? type)
          (make-global-type mutable? (visit-val-type type)))))
     (define (visit-tag-type type)
       (match type
         (($ <tag-type> attribute type)
          (make-tag-type attribute (visit-type-use type)))))
     (define (visit-block-type type)
       (match type
         (#f #f)
         (($ <type-use>) (visit-type-use type))
         ((or ($ <ref-type>) (? symbol?)) (visit-val-type type))))
     (define visit-inst
       (match-lambda
         (((and inst (or 'block 'loop)) label type body)
          `(,inst ,label ,(visit-block-type type)
                  ,(visit-expr body)))
         (('if label type consequent alternate)
          `(if ,label ,(visit-block-type type)
               ,(visit-expr consequent)
               ,(visit-expr alternate)))
         (('try_table label type catches body)
          `(try_table ,label ,(visit-block-type type) ,catches
                      ,(visit-expr body)))
         (('call_indirect table type)
          `(call_indirect ,table ,(visit-type-use type)))
         (('select types) `(select ,(map visit-val-type types)))

         ;; GC instructions.
         (('ref.null ht) `(ref.null ,(visit-heap-type ht)))
         (((and inst (or 'ref.test 'ref.cast)) rt)
          `(,inst ,(visit-ref-type rt)))
         (((and inst (or 'br_on_cast 'br_on_cast_fail)) label rt1 rt2)
          `(,inst ,label ,(visit-ref-type rt1) ,(visit-ref-type rt2)))

         ;; Bigint instructions.
         (('bigint.const n)               `(global.get ,(intern-bigint! n)))
         (('bigint.new_fixed n)           `(call ,(bigint-new-fixed-proc n)))
         (('bigint.from_i32_s)            `(call $bigint.from_i32_s))
         (('bigint.from_i32_u)            `(call $bigint.from_i32_u))
         (('bigint.from_i64_s)            `(call $bigint.from_i64_s))
         (('bigint.from_i64_u)            `(call $bigint.from_i64_u))
         (('bigint.wrap_i32)              `(call $bigint.wrap_i32))
         (('bigint.wrap_i64)              `(call $bigint.wrap_i64))
         (('bigint.trunc_i32_s)           `(call $bigint.trunc_i32_s))
         (('bigint.trunc_i32_u)           `(call $bigint.trunc_i32_u))
         (('bigint.trunc_i64_s)           `(call $bigint.trunc_i64_s))
         (('bigint.trunc_i64_u)           `(call $bigint.trunc_i64_u))
         (('bigint.fits_i32_s)            `(call $bigint.fits_i32_s))
         (('bigint.fits_i32_u)            `(call $bigint.fits_i32_u))
         (('bigint.fits_i64_s)            `(call $bigint.fits_i64_s))
         (('bigint.fits_i64_u)            `(call $bigint.fits_i64_u))
         (('bigint.trunc_f64)             `(call $bigint.trunc_f64))
         (('bigint.to_f64)                `(call $bigint.to_f64))
         (('bigint.add)                   `(call $bigint.add))
         (('bigint.sub)                   `(call $bigint.sub))
         (('bigint.mul)                   `(call $bigint.mul))
         (('bigint.neg)                   `(call $bigint.neg))
         (('bigint.abs)                   `(call $bigint.abs))
         (('bigint.div_trunc)             `(call $bigint.div_trunc))
         (('bigint.rem_trunc)             `(call $bigint.rem_trunc))
         (('bigint.div_floor)             `(call $bigint.div_floor))
         (('bigint.rem_floor)             `(call $bigint.rem_floor))
         (('bigint.divrem_trunc)          `(call $bigint.divrem_trunc))
         (('bigint.divrem_floor)          `(call $bigint.divrem_floor))
         (('bigint.pow)                   `(call $bigint.pow))
         (('bigint.and)                   `(call $bigint.and))
         (('bigint.or)                    `(call $bigint.or))
         (('bigint.xor)                   `(call $bigint.xor))
         (('bigint.not)                   `(call $bigint.not))
         (('bigint.shl)                   `(call $bigint.shl))
         (('bigint.shr)                   `(call $bigint.shr))
         (('bigint.wrap_s)                `(call $bigint.wrap_s))
         (('bigint.wrap_u)                `(call $bigint.wrap_u))
         (('bigint.popcnt)                `(call $bigint.popcnt))
         (('bigint.compare)               `(call $bigint.compare))
         (('bigint.compare_f64)           `(call $bigint.compare_f64))
         (('bigint.is_negative)           `(call $bigint.is_negative))
         (('bigint.bit_length)            `(call $bigint.bit_length))
         (('bigint.limb_count)            `(call $bigint.limb_count))
         (('bigint.limb_ref)              `(call $bigint.limb_ref))
         (('bigint.limb_copy ht)          `(call $bigint.limb_copy))
         (('bigint.from_limbs ht)         `(call $bigint.from_limbs))

         (inst inst)))
     (define (visit-expr expr)
       (map visit-inst expr))
     (define (visit-init expr)
       (visit-expr expr))
     (define (visit-func func)
       (define visit-local
         (match-lambda
           (($ <local> id type)
            (make-local id (visit-val-type type)))))
       (match func
         (($ <func> id type locals body)
          (let ((type (visit-type-use type))
                (locals (map visit-local locals))
                (body (visit-expr body)))
            (make-func id type locals body)))))

     (define (lower-extern-val-type type)
       (match type
         (($ <ref-type> nullable? 'bigint)
          (make-ref-type nullable? 'extern))
         (_ (visit-val-type type))))
     (define (lower-extern-val type)
       (match type
         (($ <ref-type> #f 'bigint)
          '((call $bigint->extern)))
         (($ <ref-type> #t 'bigint)
          '((call $nullable-bigint->extern)))
         (_ '())))
     (define (lift-extern-val type)
       (match type
         (($ <ref-type> #f 'bigint)
          `((call $extern->bigint)))
         (($ <ref-type> #t 'bigint)
          `((call $nullable-extern->bigint)))
         (_ '())))
     (define (lower-extern-func-type type)
       (match type
         (($ <type-use> tid
             ($ <func-sig> (($ <param> pid ptype) ...) (rtype ...)))
          (make-type-use tid
                         (make-func-sig
                          (map make-param pid
                               (map lower-extern-val-type ptype))
                          (map lower-extern-val-type rtype))))))
     (define (lower-extern-tag-type type)
       (match type
         (($ <tag-type> attribute type)
          (make-tag-type attribute (lower-extern-func-type type)))))
     (define (lower-extern-func-import id wrapped-id type)
       (match type
         (($ <type-use> _ ($ <func-sig> (($ <param> _ params) ...) results))
          (let ((param-count (length params)))
            (make-func
             id
             (visit-type-use type)
             (map (lambda (type) (make-local #f (lower-extern-val-type type)))
                  results)
             (let lp ((params params) (i 0))
               (match params
                 ((param . params)
                  `((local.get ,i)
                    ,@(lower-extern-val param)
                    . ,(lp params (1+ i))))
                 (()
                  `((call ,wrapped-id)
                    ,@(reverse (map (lambda (i) `(local.set ,i))
                                    (iota (length results) param-count)))
                    . ,(let lp ((results results) (i param-count))
                         (match results
                           (() '())
                           ((result . results)
                            `((local.get ,i)
                              ,@(lift-extern-val result)
                              . ,(lp results (1+ i)))))))))))))))
     (define (lower-extern-func-export id wrapped-id type)
       (match type
         (($ <type-use> _ ($ <func-sig> (($ <param> _ params) ...) results))
          (let ((param-count (length params)))
            (make-func
             id
             (lower-extern-func-type type)
             (map (lambda (type) (make-local #f (visit-val-type type)))
                  results)
             (let lp ((params params) (i 0))
               (match params
                 ((param . params)
                  `((local.get ,i)
                    ,@(lift-extern-val param)
                    . ,(lp params (1+ i))))
                 (()
                  `((call ,wrapped-id)
                    ,@(reverse (map (lambda (i) `(local.set ,i))
                                    (iota (length results) param-count)))
                    . ,(let lp ((results results) (i param-count))
                         (match results
                           (() '())
                           ((result . results)
                            `((local.get ,i)
                              ,@(lower-extern-val result)
                              . ,(lp results (1+ i)))))))))))))))

     (define (lookup-func-type id)
       (or (or-map (match-lambda
                     (($ <import> mod name kind id' type)
                      (and (eq? id id') type)))
                   imports)
           (or-map (match-lambda
                     (($ <func> id' type locals body)
                      (and (eq? id id') type)))
                   funcs)))

     (let ((types (map (match-lambda
                         (($ <rec-group> (($ <type> id type) ...))
                          (make-rec-group
                           (map make-type id (map visit-sub-type type))))
                         (($ <type> id type)
                          (make-type id (visit-sub-type type))))
                       types))
           (imports (map
                     (match-lambda
                       (($ <import> mod name kind id type)
                        (let* ((type* (match kind
                                        ('func (if (import-is-external? mod name)
                                                   (lower-extern-func-type type)
                                                   (visit-type-use type)))
                                        ('table (visit-table-type type))
                                        ('memory type)
                                        ('global (visit-global-type type))
                                        ('tag (if (import-is-external? mod name)
                                                  (lower-extern-tag-type type)
                                                  (visit-tag-type type)))))
                               (id* (and (eq? kind 'func)
                                         (import-is-external? mod name)
                                         (not (equal? type type*))
                                         (make-id (symbol-append id '-bigintref)))))
                          (cons (and id* (lower-extern-func-import id id* type))
                                (make-import mod name kind (or id* id) type*)))))
                     imports))
           (exports (map
                     (match-lambda
                       ((and export ($ <export> name kind id))
                        (cond
                         ((and (eq? kind 'func)
                               (export-is-external? name)
                               (and=>
                                (lookup-func-type id)
                                (lambda (type)
                                  (if (equal? type
                                              (lower-extern-func-type type))
                                      #f
                                      type))))
                          => (lambda (type)
                               (let ((id* (make-id
                                           (symbol-append id '-bigintref))))
                                 (cons (lower-extern-func-export id* id type)
                                       (make-export name kind id*)))))
                         (else
                          (cons #f export)))))
                     exports))
           (funcs (map visit-func funcs))
           (tables (map (match-lambda
                          (($ <table> id type init)
                           (make-table id (visit-table-type type)
                                       (and init (visit-init init)))))
                        tables))
           (globals (map (match-lambda
                           (($ <global> id ($ <global-type> mutable? vt) init)
                            (let* ((vt (visit-val-type vt))
                                   (type (make-global-type mutable? vt)))
                              (make-global id type (visit-init init)))))
                         globals))
           (elems (map (match-lambda
                         (($ <elem> id mode table type offset inits)
                          (make-elem id mode table
                                     (visit-val-type type)
                                     (and=> offset visit-init)
                                     (map visit-init inits))))
                       elems))
           (datas (map (match-lambda
                         (($ <data> id mode mem offset init)
                          (make-data id mode mem
                                     (and=> offset visit-init)
                                     init)))
                       datas))
           (tags (map (match-lambda
                        (($ <tag> id type)
                         (make-tag id (visit-tag-type type))))
                      tags)))
       (define (init-bigint n)
         (cons (if (negative? n)
                   '(i32.const 1)
                   '(i32.const 0))
               (let lp ((n (abs n)) (count 0))
                 (if (zero? n)
                     `((call ,(bigint-new-fixed-proc count)))
                     (cons `(i64.const ,(centered-remainder n (ash 1 64)))
                           (lp (ash n (- 64)) (1+ count)))))))
       (let* ((t (make-global-type #f (make-ref-type #f '$bigint)))
              (bigints (hash-map->list
                        (lambda (n id)
                          (make-global id t (init-bigint n)))
                        %bigints)))
         (add-stdlib
          (make-wasm id
                     types
                     (map cdr imports)
                     (append funcs
                             (filter-map car imports)
                             (filter-map car exports))
                     tables
                     memories
                     (append bigints globals)
                     (map cdr exports)
                     start
                     elems
                     datas
                     tags
                     strings
                     custom)
          (bigint-import-stdlib new-fixed-procs)))))))

(define (lower-bigint/embedded wasm)
  (error "lower-bigint/embedded unimplemented"))

(define* (lower-bigint wasm #:key (strategy 'imports))
  (match strategy
    ('native wasm)
    ('imports (lower-bigint/imports wasm))
    ('embedded (lower-bigint/embedded wasm))
    (_ (error "unknown bigint lowering strategy" strategy))))
