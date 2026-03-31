;;; Test script to compile Scheme expressions to wasm, then apply via V8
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

(use-modules (wasm assemble)
             (hoot compile)
             (hoot config)
             (ice-9 binary-ports)
             (ice-9 match)
             (ice-9 popen)
             (ice-9 textual-ports)
             (srfi srfi-64))

(define (unwind-protect body unwind)
  (call-with-values
      (lambda ()
        (with-exception-handler
         (lambda (exn)
           (unwind)
           (raise-exception exn))
         body))
    (lambda vals
      (unwind)
      (apply values vals))))

(define (call-with-compiled-wasm-file wasm f)
  (let* ((wasm-port (mkstemp "/tmp/tmp-wasm-XXXXXX"))
         (wasm-file-name (port-filename wasm-port)))
    (put-bytevector wasm-port (assemble-wasm wasm))
    (close-port wasm-port)
    (unwind-protect
     (lambda () (f wasm-file-name))
     (lambda () (delete-file wasm-file-name)))))

(define (call-with-compiled-wasm-files wasm* f)
  (match wasm*
    (() (f '()))
    ((wasm . wasm*)
     (call-with-compiled-wasm-file
      wasm
      (lambda (file)
        (call-with-compiled-wasm-files wasm*
                                       (lambda (files)
                                         (f (cons file files)))))))))

(define (run-v8 . args)
  (let* ((v8 (or %node %d8))
         (pid (spawn v8 (cons* v8 "--experimental-wasm-exnref" args))))
    (exit (status:exit-val (cdr (waitpid pid))))))

(define (perform-call proc args)
  (call-with-compiled-wasm-files
   (cons proc args)
   (lambda (files)
     (let ((runner (in-vicinity %js-runner-dir "call.js")))
       (apply run-v8 runner "--" %reflect-js-dir %reflect-wasm-dir
              files)))))

(define (scheme-string->wasm str proc?)
  (call-with-input-string
   str
   (lambda (port)
     (read-and-compile port
                       #:debug-level 1
                       #:import-abi? (not proc?)
                       #:export-abi? proc?))))

(when (batch-mode?)
  (match (program-arguments)
    ((arg0 f . args)
     (perform-call (scheme-string->wasm f #t)
                   (map (lambda (arg) (scheme-string->wasm arg #f))
                        args)))
    ((arg0 . _)
     (format (current-error-port) "usage: ~a FUNC ARG...\n" arg0)
     (exit 1))))
