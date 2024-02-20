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
  #:use-module (srfi srfi-9)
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

(define-record-type <link>
  (%make-link output by-name load-module primitive-module?)
  link?
  (output link-output set-link-output!)
  (by-name link-by-name)
  (load-module link-load-module)
  (primitive-module? link-primitive-module?))

(define (make-link load-module primitive-module?)
  (%make-link '() (make-hash-table) load-module primitive-module?))

(define (add-module! link name)
  (match link
    (($ <link> %output by-name load-module primitive-module?)
     (match (hash-ref by-name name 'unvisited)
       ('linked (values))
       ('loading (error "cycle in module graph" name))
       ('unvisited
        (hash-set! by-name name 'loading)
        (match (load-module name)
          (#f
           (unless (primitive-module? name)
             (error "module not found" name)))
          (module
           (for-each (lambda (name)
                       (add-module! link name))
                     (library-imported-library-names module))
           (set-link-output! link (cons module (link-output link)))))
        (hash-set! by-name name 'linked))))))

(define* (program->library-group expr #:key (imports '())
                                 (load-module (lambda (name) #f))
                                 (primitive-module?
                                  (lambda (name)
                                    (equal? name '(hoot primitives)))))
  (define link (make-link load-module primitive-module?))
  (for-each (lambda (import)
              (add-module! link (import-set-library-name import)))
            imports)
  `(library-group
    ,@(reverse (link-output link))
    (import . ,imports)
    ,expr))

(define (builtin-module-loader import-abi?)
  (define (load-module-from-path filename)
    (define canon
      (canonicalize-path
       (or (%search-load-path filename)
           (error "file not found in path" filename))))
    (call-with-include-port
     (datum->syntax #f canon)
     (lambda (p)
       (match (let lp ()
                (match (read-syntax p)
                  ((? eof-object?) #'())
                  (x (cons x (lp)))))
         ((form) form)
         (forms (error "expected a single form in file" canon))))))

  (define <- load-module-from-path)

  (define-syntax-rule (library-name-case x (name exp) ...)
    (cond
     ((equal? x 'name) exp)
     ...
     (else #f)))

  (lambda (name)
    (library-name-case
     name
     ((hoot features)
      `(library (hoot features)
         (export features)
         (import (hoot syntax))
         (define (features)
           ',(hoot-features #:import-abi? import-abi?))))
     ((hoot syntax) (<- "hoot/syntax"))
     ((hoot eq) (<- "hoot/eq"))
     ((hoot not) (<- "hoot/not"))
     ((hoot values) (<- "hoot/values"))
     ((hoot cond-expand) (<- "hoot/cond-expand"))
     ((hoot dynamic-wind) (<- "hoot/dynamic-wind"))
     ((hoot errors) (<- "hoot/errors"))
     ((hoot fluids) (<- "hoot/fluids"))
     ((hoot parameters) (<- "hoot/parameters"))
     ((hoot control) (<- "hoot/control"))
     ((hoot symbols) (<- "hoot/symbols"))
     ((hoot keywords) (<- "hoot/keywords"))
     ((hoot procedures) (<- "hoot/procedures"))
     ((hoot match) (<- "hoot/match"))
     ((hoot debug) (<- "hoot/debug"))
     ((hoot atomics) (<- "hoot/atomics"))
     ((hoot boxes) (<- "hoot/boxes"))
     ((hoot bitwise) (<- "hoot/bitwise"))
     ((hoot bitvectors) (<- "hoot/bitvectors"))
     ((hoot bytevectors) (<- "hoot/bytevectors"))
     ((hoot char) (<- "hoot/char"))
     ((hoot pairs) (<- "hoot/pairs"))
     ((hoot numbers) (<- "hoot/numbers"))
     ((hoot lists) (<- "hoot/lists"))
     ((hoot strings) (<- "hoot/strings"))
     ((hoot vectors) (<- "hoot/vectors"))
     ((hoot ports) (<- "hoot/ports"))
     ((hoot records) (<- "hoot/records"))
     ((hoot exceptions) (<- "hoot/exceptions"))
     ((hoot read) (<- "hoot/read"))
     ((hoot write) (<- "hoot/write"))
     ((hoot hashtables) (<- "hoot/hashtables"))
     ((hoot equal) (<- "hoot/equal"))
     ((hoot assoc) (<- "hoot/assoc"))
     ((hoot error-handling) (<- "hoot/error-handling"))
     ((scheme base) (<- "hoot/r7rs-base"))
     ((scheme case-lambda) (<- "hoot/r7rs-case-lambda"))
     ((scheme char) (<- "hoot/r7rs-char"))
     ((scheme complex) (<- "hoot/r7rs-complex"))
     ((scheme cxr) (<- "hoot/r7rs-cxr"))
     ((scheme read) (<- "hoot/r7rs-read"))
     ((scheme eval) (<- "hoot/r7rs-eval"))
     ((scheme inexact) (<- "hoot/r7rs-inexact"))
     ((scheme file) (<- "hoot/r7rs-file"))
     ((scheme lazy) (<- "hoot/r7rs-lazy"))
     ((scheme load) (<- "hoot/r7rs-load"))
     ((scheme process-context) (<- "hoot/r7rs-process-context"))
     ((scheme repl) (<- "hoot/r7rs-repl"))
     ((scheme time) (<- "hoot/r7rs-time"))
     ((scheme write) (<- "hoot/r7rs-write"))
     ((scheme r5rs) (<- "hoot/r7rs-r5rs"))
     ((hoot ffi) (<- "hoot/ffi")))))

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
  (define program
    (program->library-group expr #:imports imports
                            #:load-module (builtin-module-loader import-abi?)))
  (define tree-il
    (expand-library-group program))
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
