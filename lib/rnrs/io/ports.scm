;;; R6RS port I/O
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
(library (rnrs io ports (6))
  ;; 7.6 Port Operations
  (export port?
          input-port?
          output-port?
          binary-port?
          textual-port?
          close-port
          transcoded-port
          port-transcoder
          port-position
          port-has-port-position?
          set-port-position!
          call-with-port
          output-port-buffer-mode

          ;; 7.7 Input Operations
          eof-object?
          eof-object
          get-u8
          lookahead-u8
          get-bytevector-n
          get-bytevector-n!
          get-bytevector-some
          get-bytevector-all
          get-char
          lookahead-char
          get-string-n
          get-string-n!
          get-string-all
          get-line
          get-datum
          port-eof?

          ;; 7.8 Output Operations
          put-u8
          put-bytevector
          put-char
          put-string
          put-datum
          flush-output-port)
  (import (hoot bytevectors)
          (hoot eq)
          (hoot errors)
          (hoot match)
          (hoot numbers)
          (hoot pairs)
          (rename (hoot ports)
                  (port-has-position? port-has-port-position?))
          (hoot procedures)
          (hoot read)
          (hoot strings)
          (hoot syntax)
          (hoot values)
          (hoot write))

  (define (transcoded-port binary-port transcoder)
    (raise (make-unimplemented-error 'transcoded-port)))

  (define (port-transcoder port) #f)
  (define (port-position port) (seek port 0 'cur))
  (define (set-port-position! port pos) (seek port pos 'start))

  (define (output-port-buffer-mode port)
    (raise (make-unimplemented-error 'output-port-buffer-mode)))

  (define (get-u8 port)
    "Read an octet from @var{port}, a binary input port, blocking as
necessary."
    (read-u8 port))

  (define (lookahead-u8 port)
    "Like @code{get-u8} but does not update @var{port} to point past the
octet."
    (peek-u8 port))

  (define (get-bytevector-n port count)
    "Read @var{count} octets from @var{port}, blocking as necessary and
return a bytevector containing the octets read.  If fewer bytes are
available, a bytevector smaller than @var{count} is returned."
    (read-bytevector count port))

  (define (get-bytevector-n! port bv start count)
    "Read @var{count} bytes from @var{port} and store them in @var{bv}
starting at index @var{start}.  Return either the number of bytes
actually read or the end-of-file object."
    (read-bytevector! bv port start (+ start count)))

  (define (get-bytevector-some port)
    "Read from @var{port}, blocking as necessary, until bytes are available
or an end-of-file is reached.  Return either the end-of-file object or
a new bytevector containing some of the available bytes (at least
one), and update the port position to point just past these bytes."
    (raise (make-unimplemented-error 'get-bytevector-some)))

  (define (get-bytevector-all port)
    "Read from @var{port}, blocking as necessary, until
the end-of-file is reached.  Return either a new bytevector containing
the data read or the end-of-file object (if no data were available)."
    (define chunk-size 1024)
    (define (copy-chunks! bv i chunks)
      (match chunks
        (() (values))
        ((chunk . chunks)
         (let ((i (- i chunk-size)))
           (bytevector-copy! bv i chunk)
           (copy-chunks! bv i chunks)))))
    (let lp ((len 0) (chunks '()))
      (let ((chunk (get-bytevector-n port chunk-size)))
        (cond
         ((eof-object? chunk)
          (if (null? chunks)
              #vu8()
              (let ((bv (make-bytevector len)))
                (copy-chunks! bv len chunks)
                bv)))
         ((eq? (bytevector-length chunk) chunk-size)
          (lp (+ len chunk-size) (cons chunk chunks)))
         (else
          (if (null? chunks)
              chunk
              (let ((bv (make-bytevector (+ len (bytevector-length chunk)))))
                (bytevector-copy! bv len chunk)
                (copy-chunks! bv len chunks)
                bv)))))))

  (define (get-char port) (read-char port))
  (define (lookahead-char port) (peek-char port))

  (define (get-string-n port count)
    (read-string count port))

  (define (get-string-n! port count start n)
    (raise (make-unimplemented-error 'get-string-n!)))

  (define (get-string-all! port)
    (raise (make-unimplemented-error 'get-string-all)))

  (define (get-line port) (read-line port))
  (define (get-datum port) (read port))
  (define (port-eof? port) (eof-object? (get-u8 port)))
  (define (put-u8 port octet) (write-u8 octet port))

  (define* (put-bytevector port bv #:optional (start 0) (n (bytevector-length bv)))
    (write-bytevector bv port start (+ start n)))

  (define (put-char port char)
    (write-char char port))

  (define* (put-string port str #:optional (start 0) (n (string-length str)))
    (write-string (substring str start (+ start n)) port))

  (define (put-datum port x) (write x port)))
