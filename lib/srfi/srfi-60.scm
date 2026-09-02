;;; SRFI-60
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

(define-module (srfi srfi-60)
  #:use-module ((hoot errors) #:select (raise make-unimplemented-error))
  #:export (bit-field
            bitwise-if
            (bitwise-if . bitwise-merge)
            booleans->integer
            copy-bit
            copy-bit-field
            integer->list
            list->integer
            log2-binary-factors
            (log2-binary-factors . first-set-bit)
            reverse-bit-field
            rotate-bit-field)
  #:re-export (ash
               (ash . arithmetic-shift)
               integer-length
               logand
               (logand . bitwise-and)
               logbit?
               (logbit? . bit-set?)
               logcount
               (logcount . bit-count)
               logior
               (logior . bitwise-ior)
               lognot
               (lognot . bitwise-not)
               logtest
               (logtest . any-bits-set?)
               logxor
               (logxor . bitwise-xor)))

(define (bitwise-if mask n0 n1)
  (logior (logand n0 mask) (logand n1 (lognot mask))))

(define (log2-binary-factors n)
  (let lp ((n n) (k 0))
    (if (logbit? 0 n)
        k
        (lp (ash n -1) (1+ k)))))

(define (copy-bit index from bit)
  (if bit
      (logior from (ash 1 index))
      (logand from (lognot (ash 1 index)))))

(define (bit-field n start end)
  (unless (and (exact-integer? start) (>= start 0))
    (error "invalid start index" start))
  (unless (and (exact-integer? end) (>= end 0))
    (error "invalid end index" start))
  (unless (<= start end)
    (error "start index must be <= end index" start end))
  (logand (ash n (- start)) (1- (ash 1 (- end start)))))

(define (copy-bit-field to from start end)
  (unless (and (exact-integer? start) (>= start 0))
    (error "invalid start index" start))
  (unless (and (exact-integer? end) (>= end 0))
    (error "invalid end index" start))
  (unless (<= start end)
    (error "start index must be <= end index" start end))
  (let ((k (- end start)))
    (logior (logand to (lognot (ash (1- (ash 1 k)) start)))
            (ash (logand (1- (ash 1 k)) from) start))))

(define (rotate-bit-field n count start end)
  (raise (make-unimplemented-error 'rotate-bit-field)))

(define (reverse-bit-field n start end)
  (raise (make-unimplemented-error 'reverse-bit-field)))

(define* (integer->list k #:optional (len (integer-length k)))
  (unless (and (exact-integer? len) (positive? len))
    (error "invalid length" len))
  (let lp ((i 0))
    (if (< i len)
        (cons (logbit? k i) (lp (1+ i)))
        '())))

(define (list->integer lst)
  (let lp ((lst lst) (n 0))
    (if (null? lst)
        n
        (lp (cdr lst) (logior (ash n 1) (if (car lst) 1 0))))))

(define (booleans->integer . args)
  (list->integer args))
