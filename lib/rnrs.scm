;;; All the R6RS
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

(library (rnrs (6))
  ;; TODO: Add missing exports.
  (export *
          +
          -
          ...
          /
          <
          <=
          =
          =>
          >
          >=
          _
          abs
          acos
          and
          angle
          append
          apply
          asin
          assert
          assertion-violation
          atan
          begin
          ;; boolean=?
          boolean?
          caaaar
          caaadr
          caaar
          caadar
          caaddr
          caadr
          caar
          cadaar
          cadadr
          cadar
          caddar
          cadddr
          caddr
          cadr
          call-with-current-continuation
          call-with-values
          call/cc
          car
          case
          cdaaar
          cdaadr
          cdaar
          cdadar
          cdaddr
          cdadr
          cdar
          cddaar
          cddadr
          cddar
          cdddar
          cddddr
          cdddr
          cddr
          cdr
          ceiling
          char->integer
          char<=?
          char<?
          char=?
          char>=?
          char>?
          char?
          complex?
          cond
          cons
          cos
          define
          define-syntax
          denominator
          div
          div-and-mod
          div0
          div0-and-mod0
          dynamic-wind
          else
          eq?
          equal?
          eqv?
          error
          even?
          exact
          exact-integer-sqrt
          exact?
          exp
          expt
          finite?
          floor
          for-each
          gcd
          identifier-syntax
          if
          imag-part
          inexact
          inexact?
          infinite?
          integer->char
          ;; integer-valued?
          integer?
          lambda
          lcm
          length
          let
          let*
          let*-values
          let-syntax
          let-values
          letrec
          letrec*
          letrec-syntax
          list
          list->string
          list->vector
          list-ref
          list-tail
          list?
          log
          magnitude
          make-polar
          make-rectangular
          make-string
          make-vector
          map
          max
          min
          mod
          mod0
          nan?
          negative?
          not
          null?
          number->string
          number?
          numerator
          odd?
          or
          pair?
          positive?
          procedure?
          quasiquote
          quote
          ;; rational-valued?
          rational?
          rationalize
          real-part
          ;; real-valued?
          real?
          reverse
          round
          set!
          sin
          sqrt
          string
          string->list
          string->number
          string->symbol
          string-append
          string-copy
          string-for-each
          string-length
          string-ref
          string<=?
          string<?
          string=?
          string>=?
          string>?
          string?
          substring
          symbol->string
          symbol=?
          symbol?
          syntax-rules
          tan
          truncate
          unquote
          unquote-splicing
          values
          vector
          vector->list
          vector-fill!
          vector-for-each
          vector-length
          vector-map
          vector-ref
          vector-set!
          vector?
          zero?

          ;; (rnrs arithmetic bitwise)
          bitwise-and
          bitwise-arithmetic-shift
          bitwise-arithmetic-shift-left
          bitwise-arithmetic-shift-right
          bitwise-bit-count
          bitwise-bit-field
          bitwise-bit-set?
          bitwise-copy-bit
          bitwise-copy-bit-field
          bitwise-first-bit-set
          bitwise-if
          bitwise-ior
          bitwise-length
          bitwise-reverse-bit-field
          bitwise-rotate-bit-field
          bitwise-xor
          bitwise-not

          ;; (rnrs arithmetic fixnums)
          fixnum-width
          fx*
          fx*/carry
          fx+
          fx+/carry
          fx-
          fx-/carry
          fx<=?
          fx<?
          fx=?
          fx>=?
          fx>?
          fxand
          fxarithmetic-shift
          fxarithmetic-shift-left
          fxarithmetic-shift-right
          fxbit-count
          fxbit-field
          fxbit-set?
          fxcopy-bit
          fxcopy-bit-field
          fxdiv
          fxdiv-and-mod
          fxdiv0
          fxdiv0-and-mod0
          fxeven?
          fxfirst-bit-set
          fxif
          fxior
          fxlength
          fxmax
          fxmin
          fxmod
          fxmod0
          fxnegative?
          fxnot
          fxodd?
          fxpositive?
          fxreverse-bit-field
          fxrotate-bit-field
          fxxor
          fxzero?
          greatest-fixnum
          least-fixnum
          fixnum?

          ;; (rnrs control)
          case-lambda
          do
          unless
          when

          ;; (rnrs lists)
          find
          for-all
          exists
          filter
          partition
          fold-left
          fold-right
          remp
          remove
          remv
          remq
          memp
          member
          memv
          memq
          assp
          assoc
          assv
          assq
          cons*

          ;; (rnrs records syntactic)
          define-record-type
          record-type-descriptor
          record-constructor-descriptor

          ;; (rnrs sorting)
          list-sort
          vector-sort
          vector-sort!

          ;; (rnrs syntax-case)
          syntax-case
          syntax
          identifier?
          free-identifier=?
          bound-identifier=?
          with-syntax
          quasisyntax
          unsyntax
          unsyntax-splicing
          make-variable-transformer
          syntax->datum
          datum->syntax
          generate-temporaries)
  (import (rnrs arithmetic bitwise (6))
          (rnrs arithmetic fixnums (6))
          (rnrs arithmetic flonums (6))
          (rnrs base (6))
          (rnrs bytevectors (6))
          (rnrs conditions (6))
          (rnrs control (6))
          (rnrs enums (6))
          (rnrs exceptions (6))
          (rnrs files (6))
          (rnrs hashtables (6))
          (rnrs io ports (6))
          (rnrs io simple (6))
          (rnrs lists (6))
          (rnrs programs (6))
          (rnrs records inspection (6))
          (rnrs records procedural (6))
          (rnrs records syntactic (6))
          (rnrs sorting (6))
          (rnrs syntax-case (6))
          (rnrs unicode (6))))
