;;; WebAssembly compiler
;;; Copyright (C) 2023, 2024 Igalia, S.L.
;;; Copyright (C) 2023 Robin Templeton <robin@spritely.institute>
;;; Copyright (C) 2023 David Thompson <dave@spritely.institute>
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
;;; Scheme to WebAssembly compiler.
;;;
;;; Code:

(define-module (hoot compile)
  #:use-module (ice-9 binary-ports)
  #:use-module (ice-9 match)
  #:use-module ((system base compile)
                #:select ((compile . %compile)
                          default-warning-level
                          default-optimization-level))
  #:use-module (system base target)
  #:use-module (hoot library-group)
  #:use-module (hoot inline-wasm)
  #:use-module (hoot backend)
  #:use-module (wasm assemble)
  #:export (%default-program-imports
            read-and-compile
            compile-file
            compile))

(define-syntax-rule (with-hoot-target . body)
  (with-target "wasm32-unknown-hoot"
    (lambda ()
      (parameterize ((target-runtime 'hoot))
        . body))))

(define* (hoot-features #:key (import-abi? #f))
  (let ((features '(r7rs exact-closed ieee-float full-unicode ratios
                         wasm hoot hoot-1.0)))
    (cons (if import-abi? 'hoot-aux 'hoot-main) features)))

(define %default-program-imports
  '((hoot match)
    (scheme base)
    (scheme case-lambda)
    (scheme char)
    (scheme complex)
    (scheme cxr)
    (scheme eval)
    (scheme file)
    (scheme inexact)
    (scheme lazy)
    (scheme load)
    (scheme read)
    (scheme repl)
    (scheme process-context)
    (scheme time)
    (scheme write)
    (only (hoot syntax) lambda* case-lambda* define* define-syntax-rule)
    (only (hoot primitives) %inline-wasm %wasm-export)
    (only (hoot numbers) 1+ 1-)
    (only (hoot pairs) cons*)
    (only (hoot debug) pk)))

(define* (compile expr #:key
                  (imports %default-program-imports)
                  (import-abi? #f)
                  (export-abi? #t)
                  (optimization-level (default-optimization-level))
                  (warning-level (default-warning-level))
                  (dump-cps? #f)
                  (dump-wasm? #f)
                  (emit-names? #f)
                  (opts '()))
  (define tree-il
    (expand-library-group
     `(library-group
       (include "hoot/syntax")
       (library (hoot features)
         (export features)
         (import (hoot syntax))
         (define (features) ',(hoot-features #:import-abi? import-abi?)))
       (include "hoot/eq")
       (include "hoot/not")
       (include "hoot/values")
       (include "hoot/cond-expand")
       (include "hoot/dynamic-wind")
       (include "hoot/errors")
       (include "hoot/fluids")
       (include "hoot/parameters")
       (include "hoot/control")
       (include "hoot/symbols")
       (include "hoot/keywords")
       (include "hoot/procedures")
       (include "hoot/match")
       (include "hoot/debug")
       (include "hoot/atomics")
       (include "hoot/boxes")
       (include "hoot/bitwise")
       (include "hoot/bitvectors")
       (include "hoot/bytevectors")
       (include "hoot/char")
       (include "hoot/pairs")
       (include "hoot/numbers")
       (include "hoot/equal")
       (include "hoot/lists")
       (include "hoot/strings")
       (include "hoot/vectors")
       (include "hoot/ports")
       (include "hoot/records")
       (include "hoot/exceptions")
       (include "hoot/read")
       (include "hoot/write")
       (include "hoot/error-handling")
       (include "hoot/r7rs-base")
       (include "hoot/r7rs-case-lambda")
       (include "hoot/r7rs-char")
       (include "hoot/r7rs-complex")
       (include "hoot/r7rs-cxr")
       (include "hoot/r7rs-read")
       (include "hoot/r7rs-eval")
       (include "hoot/r7rs-inexact")
       (include "hoot/r7rs-file")
       (include "hoot/r7rs-lazy")
       (include "hoot/r7rs-load")
       (include "hoot/r7rs-process-context")
       (include "hoot/r7rs-repl")
       (include "hoot/r7rs-time")
       (include "hoot/r7rs-write")
       (include "hoot/r7rs-r5rs")
       (include "hoot/ffi")
       (include "hoot/hashtables")
       (import . ,imports)
       ,expr)))
  (with-hoot-target
   (define cps
     (%compile tree-il #:env #f #:from 'tree-il #:to 'cps
               #:optimization-level optimization-level
               #:warning-level warning-level))
   (high-level-cps->wasm cps
                         #:import-abi? import-abi?
                         #:export-abi? export-abi?
                         #:optimization-level optimization-level
                         #:warning-level warning-level
                         #:dump-cps? dump-cps?
                         #:dump-wasm? dump-wasm?
                         #:emit-names? emit-names?
                         #:opts opts)))

(define* (read-and-compile port #:key
                           (import-abi? #f)
                           (export-abi? #t)
                           (optimization-level (default-optimization-level))
                           (warning-level (default-warning-level))
                           (dump-cps? #f)
                           (dump-wasm? #f)
                           (emit-names? #f)
                           (opts '()))
  (define (read-input)
    (match (let lp ()
             (let ((expr (read-syntax port)))
               (if (eof-object? expr)
                   '()
                   (cons expr (lp)))))
      (() (error "program is empty"))
      ((('import . imports) . exprs) (values imports exprs))
      (exprs (values %default-program-imports exprs))))
  (call-with-values (lambda () (read-input))
    (lambda (imports exprs)
      (compile `(begin . ,exprs)
               #:imports imports
               #:import-abi? import-abi?
               #:export-abi? export-abi?
               #:optimization-level optimization-level
               #:warning-level warning-level
               #:dump-cps? dump-cps?
               #:dump-wasm? dump-wasm?
               #:emit-names? emit-names?
               #:opts opts))))

(define* (compile-file input-file #:key
                       (output-file (error "missing output file"))
                       (import-abi? #f)
                       (export-abi? #t)
                       (optimization-level (default-optimization-level))
                       (warning-level (default-warning-level))
                       (dump-cps? #f)
                       (dump-wasm? #f)
                       (emit-names? #f)
                       (opts '()))
  (call-with-input-file input-file
    (lambda (in)
      (set-port-encoding! in (or (file-encoding in) "UTF-8"))
      (let ((wasm (read-and-compile in
                                    #:import-abi? import-abi?
                                    #:export-abi? export-abi?
                                    #:optimization-level optimization-level
                                    #:warning-level warning-level
                                    #:dump-cps? dump-cps?
                                    #:dump-wasm? dump-wasm?
                                    #:emit-names? emit-names?
                                    #:opts opts)))
        (let ((bytes (assemble-wasm wasm)))
          (call-with-output-file output-file
            (lambda (out)
              (put-bytevector out bytes))))))))

(install-inline-wasm!)
