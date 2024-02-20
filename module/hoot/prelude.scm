;;; Hoot standard prelude
;;; Copyright (C) 2023, 2024 Igalia, S.L.
;;; Copyright (C) 2023 Robin Templeton <robin@spritely.institute>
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
;;; This file defines the standard environment available to Hoot
;;; programs.  It includes all of R7RS's (scheme base) and a limited
;;; number of extensions.
;;;
;;; Code:

(library (hoot prelude)
  (export raise
          raise-continuable
          raise-exception

          1+
          1-
          fold
          fold-right
          keyword?
          symbol->keyword
          keyword->symbol
          error

          assert
          check-size
          check-index
          check-range
          check-type

          cons*
          make-fluid
          fluid-ref
          fluid-set!
          with-fluid*
          with-dynamic-state
          with-fluids
          make-parameter
          parameterize
          make-atomic-box
          atomic-box-ref
          atomic-box-set!
          atomic-box-swap!
          atomic-box-compare-and-swap!
          list
          call-with-prompt
          make-prompt-tag
          default-prompt-tag
          with-exception-handler
          guard
          %backtrace

          call-with-current-continuation
          call/cc
          %

          default-prompt-handler
          dynamic-wind
          call-with-values

          null?
          pair?
          cons
          car
          cdr
          set-car!
          set-cdr!
          %debug
          pk

          * + - /
          < <= = >= >

          abs
          floor
          ceiling
          round
          truncate
          number?
          complex?
          real?
          rational?
          integer?
          exact-integer?
          exact?
          inexact?

          finite?
          infinite?
          nan?
          inexact
          exact
          quotient
          remainder
          modulo
          even?
          odd?
          numerator
          denominator
          exact-integer-sqrt
          floor/

          floor-quotient
          floor-remainder
          truncate/
          truncate-quotient
          truncate-remainder
          gcd lcm

          max min

          negative?
          positive?
          zero?
          sin
          cos
          tan
          asin
          acos

          atan
          sqrt
          log
          exp
          number->string

          rationalize
          square
          expt

          ;; (scheme complex)
          make-rectangular
          make-polar
          magnitude
          angle
          real-part
          imag-part

          char->integer
          integer->char
          char?
          char<?
          char<=?
          char=?
          char>=?
          char>?
          make-box
          box-ref
          box-set!
          not
          and-map
          boolean?
          boolean=?

          ;; R7RS strings
          string?
          mutable-string?
          string-length
          string-ref
          string-set!
          string
          make-string
          string-append
          string-copy
          substring
          string-copy!
          string-fill!
          string-for-each

          string-map
          string<?
          string<=?
          string=?
          string>=?
          string>?
          list->string
          string->list
          string->vector
          vector->string
          string-utf8-length
          string->utf8
          utf8->string

          symbol?
          string->symbol
          symbol->string
          symbol=?

          vector
          make-vector
          vector?
          vector-length
          vector-ref
          vector-set!
          vector-copy
          vector-copy!
          vector-fill!
          vector->list
          list->vector
          vector-concatenate
          vector-append
          vector-for-each
          vector-map

          eq?
          eqv?
          procedure?

          map for-each)
  (import (hoot primitives)
          (hoot features)
          (hoot cond-expand)
          (prefix (hoot errors) %)
          (hoot match)
          (hoot bitwise)
          (hoot bitvectors)
          (hoot bytevectors))

(define (raise exn) (%raise-exception exn))
(define (raise-continuable exn)
  ((%inline-wasm '(func (result (ref eq))
                        (global.get $raise-exception)))
   exn #:continuable? #t))
(define raise-exception
  (case-lambda*
   ((exn) (%raise-exception exn))
   ;; FIXME: keyword
   ((exn #:optional continuable-keyword continuable?)
    (if continuable?
        (raise-continuable exn)
        (%raise-exception exn)))))

;; Guile extensions.
(define (1+ x) (%+ x 1))
(define (1- x) (%- x 1))

(define (fold f seed l)
  (let lp ((seed seed) (l l))
    (match l
      (() seed)
      ((x . l) (lp (f x seed) l)))))

(define (fold-right f seed l)
  (let lp ((l l))
    (match l
      (() seed)
      ((x . l) (f x (lp l))))))

(define (keyword? x) (%keyword? x))
(define (symbol->keyword sym) (%symbol->keyword sym))
(define (keyword->symbol kw) (%keyword->symbol kw))

(define error
  (case-lambda
   ((msg)
    (raise (%make-runtime-error-with-message msg)))
   ((msg . args)
    (raise (%make-runtime-error-with-message+irritants msg args)))))

(define-syntax-rule (assert expr who)
  (unless expr
    (raise (%make-assertion-error 'expr who))))
(define-syntax-rule (check-size x max who)
  (unless (and (exact-integer? x) (<= 0 x) (<= x max))
    (raise (%make-size-error x max who))))
(define-syntax-rule (check-index x size who)
  (unless (and (exact-integer? x) (<= 0 x) (< x size))
    (raise (%make-index-error x size who))))
(define-syntax-rule (check-range x min max who)
  (unless (and (exact-integer? x) (<= min x) (<= x max))
    (raise (%make-range-error x min max who))))
(define-syntax-rule (check-type x predicate who)
  (unless (predicate x)
    (raise (%make-type-error x who 'predicate))))

(define (%generic-cons* head . tail)
  (if (null? tail)
      head
      (cons head (apply %generic-cons* tail))))
(define-syntax cons*
  (lambda (stx)
    (syntax-case stx ()
      ((_) #'(%generic-cons*))
      ((_ a) #'a)
      ((_ a . b) #'(%cons a (cons* . b)))
      (f (identifier? #'f) #'%generic-cons*))))

(define* (make-fluid #:optional default-value)
  (%inline-wasm '(func (param $default (ref eq)) (result (ref eq))
                       (struct.new $fluid (i32.const 0)
                                   (local.get $default)))
                default-value))
(define (fluid-ref x) (%fluid-ref x))
(define (fluid-set! x y) (%fluid-set! x y))
(define (with-fluid* fluid val thunk) (%with-fluid* fluid val thunk))
(define (with-dynamic-state state thunk) (%with-dynamic-state state thunk))

(define-syntax with-fluids
  (lambda (stx)
    (define (emit-with-fluids bindings body)
      (syntax-case bindings ()
        (()
         body)
        (((f v) . bindings)
         #`(with-fluid* f v
             (lambda ()
               #,(emit-with-fluids #'bindings body))))))
    (syntax-case stx ()
      ((_ ((fluid val) ...) exp exp* ...)
       (with-syntax (((fluid-tmp ...) (generate-temporaries #'(fluid ...)))
                     ((val-tmp ...) (generate-temporaries #'(val ...))))
         #`(let ((fluid-tmp fluid) ...)
             (let ((val-tmp val) ...)
               #,(emit-with-fluids #'((fluid-tmp val-tmp) ...)
                                   #'(let () exp exp* ...)))))))))

(define* (make-parameter init #:optional (conv (lambda (x) x)))
  (let ((fluid (make-fluid (conv init))))
    (%inline-wasm
     '(func (param $fluid (ref eq))
            (param $convert (ref eq))
            (result (ref eq))
            (struct.new $parameter
                        (i32.const 0)
                        (ref.func $parameter)
                        (ref.cast $fluid (local.get $fluid))
                        (ref.cast $proc (local.get $convert))))
     fluid conv)))

(define-syntax parameterize
  (lambda (x)
    (syntax-case x ()
      ((_ ((parameter value) ...) body body* ...)
       (with-syntax (((p ...) (generate-temporaries #'(parameter ...))))
         #'(let ((p parameter) ...)
             (define (parameter? x)
               (%inline-wasm
                '(func (param $x (ref eq)) (result (ref eq))
                       (if (ref eq)
                           (ref.test $parameter (local.get $x))
                           (then (ref.i31 (i32.const 17)))
                           (else (ref.i31 (i32.const 1)))))
                x))
             (define (parameter-fluid x)
               (%inline-wasm
                '(func (param $param (ref $parameter)) (result (ref eq))
                       (struct.get $parameter $fluid (local.get $param)))
                x))
             (define (parameter-convert x)
               (%inline-wasm
                '(func (param $param (ref $parameter)) (result (ref eq))
                       (struct.get $parameter $convert (local.get $param)))
                x))
             (check-type p parameter? 'parameterize)
             ...
             (with-fluids (((parameter-fluid p) ((parameter-convert p) value))
                           ...)
               body body* ...)))))))

(define (make-atomic-box x) (%make-atomic-box x))
(define (atomic-box-ref x) (%atomic-box-ref x))
(define (atomic-box-set! x y) (%atomic-box-set! x y))
(define (atomic-box-swap! x y) (%atomic-box-swap! x y))
(define (atomic-box-compare-and-swap! x y z) (%atomic-box-compare-and-swap! x y z))

(define (list . args) args)

(define-syntax-rule (define-primcall f %f arg ...)
  (begin
    (define (generic arg ...)
      (%f arg ...))
    (define-syntax f
      (lambda (stx)
        (syntax-case stx ()
          ((_ . x) #'(%f . x))
          (id (identifier? #'id) #'generic))))))
(define-primcall call-with-prompt %call-with-prompt tag body handler)
(define* (make-prompt-tag #:optional (stem "prompt"))
  (list stem))

;; FIXME: use keyword for #:unwind?
(define* (with-exception-handler handler thunk #:optional keyword (unwind? #f))
  ((%inline-wasm
    '(func (result (ref eq))
           (global.get $with-exception-handler)))
   handler thunk (or keyword #:unwind?) unwind?))
;; Snarfed from Guile's (ice-9 exceptions).  Deviates a bit from R7RS.
(define-syntax guard
  (lambda (stx)
    (define (dispatch tag exn clauses)
      (define (build-clause test handler clauses)
        #`(let ((t #,test))
            (if t
                (abort-to-prompt #,tag #,handler t)
                #,(dispatch tag exn clauses))))
      (syntax-case clauses (=> else)
        (() #`(raise-continuable #,exn))
        (((test => f) . clauses)
         (build-clause #'test #'(lambda (res) (f res)) #'clauses))
        (((else e e* ...) . clauses)
         (build-clause #'#t #'(lambda (res) e e* ...) #'clauses))
        (((test) . clauses)
         (build-clause #'test #'(lambda (res) res) #'clauses))
        (((test e* ...) . clauses)
         (build-clause #'test #'(lambda (res) e* ...) #'clauses))))
    (syntax-case stx ()
      ((guard (exn clause clause* ...) body body* ...)
       (identifier? #'exn)
       #`(let ((tag (make-prompt-tag)))
           (call-with-prompt
            tag
            (lambda ()
              (with-exception-handler
               (lambda (exn)
                 #,(dispatch #'tag #'exn #'(clause clause* ...)))
               (lambda () body body* ...)))
            (lambda (_ h v)
              (h v))))))))

(cond-expand
 (guile-vm)
 (hoot-main
  (define default-prompt-tag (make-parameter (make-prompt-tag "%")))
  (%inline-wasm
   '(func (param $default-prompt-tag (ref eq))
          (global.set $default-prompt-tag (local.get $default-prompt-tag)))
   default-prompt-tag))
 (hoot-aux
  (define default-prompt-tag
    (%inline-wasm
     '(func (result (ref eq)) (global.get $default-prompt-tag))))))

(define (%backtrace)
  (define (scm-sp)
    (%inline-wasm
     '(func (result (ref eq))
            (ref.i31 (i32.shl (global.get $scm-sp) (i32.const 1))))))
  (define (raw-sp)
    (%inline-wasm
     '(func (result (ref eq))
            (ref.i31 (i32.shl (global.get $raw-sp) (i32.const 1))))))
  (define (ret-sp)
    (%inline-wasm
     '(func (result (ref eq))
            (ref.i31 (i32.shl (global.get $ret-sp) (i32.const 1))))))
  (define (dyn-sp)
    (%inline-wasm
     '(func (result (ref eq))
            (ref.i31 (i32.shl (global.get $dyn-sp) (i32.const 1))))))
  (define (scm-ref n)
    (%inline-wasm
     '(func (param $n (ref i31))
            (result (ref eq))
            (ref.as_non_null
             (table.get $scm-stack
                        (i32.shr_s (i31.get_s (local.get $n))
                                   (i32.const 1)))))
     n))
  (define (raw-ref n)
    (%inline-wasm
     '(func (param $n (ref i31))
            (result (ref eq))
            (ref.i31
             (i32.shl
              (i32.load8_s $raw-stack
                           (i32.shr_s (i31.get_s (local.get $n))
                                      (i32.const 1)))
              (i32.const 1))))
     n))
  (let ((scm-sp (scm-sp))
        (raw-sp (raw-sp))
        (ret-sp (ret-sp))
        (dyn-sp (dyn-sp)))
    (%debug "scm backtrace" scm-sp)
    (let lp ((i 1))
      (when (<= 0 (- scm-sp i))
        (%debug "scm" (scm-ref (- scm-sp i)))
        (lp (1+ i))))
    (%debug "raw backtrace" raw-sp)
    (let lp ((i 1))
      (when (<= 0 (- raw-sp i))
        (%debug "raw" (raw-ref (- raw-sp i)))
        (lp (1+ i))))
    (%debug "ret stack height" ret-sp)
    (%debug "dyn stack height" dyn-sp)
    (%debug "")))

;; This is an implementation of call/cc in terms of delimited
;; continuations.  It correct except as regards dynamic-wind: capturing
;; the continuation unwinds all dynamic-winds, then rewinds them; and
;; invoking the continuation does the same, even if the invoking and
;; captured continuations overlap.  Oh well; call/cc is strictly less
;; useful than call-with-prompt anyway.
(define (call-with-current-continuation proc)
  (define (unwind-and-call handler)
    (abort-to-prompt (default-prompt-tag) handler))

  (define (rewind-and-continue captured-continuation)
    (define-syntax-rule (reinstate expr)
      (captured-continuation (lambda () expr)))
    (define (k . args)
      (define (rewind-and-return-values discarded-continuation)
        (reinstate (apply values args)))
      (unwind-and-call rewind-and-return-values))
    (reinstate (proc k)))

  (let ((thunk (unwind-and-call rewind-and-continue)))
    (thunk)))

(define call/cc call-with-current-continuation)

(define-syntax %
  (syntax-rules ()
    ((_ expr)
     (call-with-prompt (default-prompt-tag)
                       (lambda () expr)
                       default-prompt-handler))
    ((_ expr handler)
     (call-with-prompt (default-prompt-tag)
                       (lambda () expr)
                       handler))
    ((_ tag expr handler)
     (call-with-prompt tag
                       (lambda () expr)
                       handler))))

(define (default-prompt-handler k proc) (% (proc k)))

(define (dynamic-wind wind body unwind)
  (%dynamic-wind wind body unwind))

(define-syntax call-with-values
  (lambda (stx)
    (syntax-case stx (lambda)
      ((_ producer (lambda args body0 body ...))
       #'(%call-with-values producer (lambda args body0 body ...)))
      (id (identifier? #'id)
          #'(lambda (producer consumer)
              (let ((p producer) (c consumer))
                (%call-with-values p (lambda args (apply c args)))))))))

(define (null? x) (%null? x))

(define (pair? p) (%pair? p))
(define (cons x y) (%cons x y))
(define (car x) (%car x))
(define (cdr x) (%cdr x))

(define (set-car! x y) (%set-car! x y))
(define (set-cdr! x y) (%set-cdr! x y))

(define* (%debug message #:optional (val '(missing)))
  (cond
   ((eq? val '(missing))
    (%inline-wasm
     '(func (param $str (ref string))
            (call $debug-str (local.get $str)))
     message))
   (else
    (%inline-wasm
     '(func (param $str (ref string)) (param $val (ref eq))
            (call $debug-str-scm (local.get $str) (local.get $val)))
     message val))))

(define* (pk v . v*)
  (let lp ((v v) (v* v*))
    (match v*
      (()
       (%debug "pkv" v)
       v)
      ((v* . v**)
       (%debug "pk_" v)
       (lp v* v**)))))

(define-syntax-rule (define-associative-eta-expansion f %f)
  (define f
    (case-lambda
     (() (%f))
     ((x) (%f x))
     ((x y) (%f x y))
     ((x y . z) (apply f (%f x y) z)))))

(define-associative-eta-expansion * %*)
(define-associative-eta-expansion + %+)

(define-syntax-rule (define-sub/div-eta-expansion f %f zero)
  (begin
    (define (%generic y . tail)
      (if (null? tail)
          (%f zero y)
          (let lp ((y y) (tail tail))
            (let ((y (%f y (car tail)))
                  (tail (cdr tail)))
              (if (null? tail)
                  y
                  (lp y tail))))))
    (define-syntax f
      (lambda (stx)
        (syntax-case stx ()
          ((_ . x) #'(%f . x))
          (f (identifier? #'f) #'%generic))))))

(define-sub/div-eta-expansion - %- 0)
(define-sub/div-eta-expansion / %/ 1)

(define-syntax-rule (define-comparison-expansion f %f)
  (begin
    (define (%generic x y . tail)
      (and (%f x y)
           (or (null? tail)
               (apply %generic y tail))))
    (define-syntax f
      (lambda (stx)
        (syntax-case stx ()
          ((_ x y . z) #'(%f x y . z))
          (f (identifier? #'f) #'%generic))))))

(define-comparison-expansion < %<)
(define-comparison-expansion <= %<=)
(define-comparison-expansion = %=)
(define-comparison-expansion >= %>=)
(define-comparison-expansion > %>)

(define (abs x) (%abs x))
(define (floor x) (%floor x))
(define (ceiling x) (%ceiling x))
(define (round x) (%floor (+ x 0.5)))
(define (truncate x)
  (check-type x real? 'truncate)
  (if (exact? x)
      (if (integer? x)
          x
          (truncate-quotient (numerator x) (denominator x)))
      (%inline-wasm
       '(func (param $x f64) (result f64)
              (f64.trunc (local.get $x)))
       x)))
(define (number? x) (%number? x))
(define (complex? x) (%complex? x))
(define (real? x) (%real? x))
(define (rational? x) (%rational? x))
(define (integer? x) (%integer? x))
(define (exact-integer? x) (%exact-integer? x))
(define (exact? x) (%exact? x))
(define (inexact? x) (%inexact? x))

;; (scheme inexact)
(define (finite? z)
  (define (%inf? x)
    (or (= x +inf.0) (= x -inf.0)))
  (define (%nan? x)
    (not (= x x)))
  (if (real? z)
      (and (not (%inf? z)) (not (%nan? z)))
      (let ((r (real-part z))
            (i (imag-part z)))
        (and (not (%inf? r)) (not (%nan? r))
             (not (%inf? i)) (not (%nan? i))))))
(define (infinite? z)
  (define (%inf? x)
    (or (= x +inf.0) (= x -inf.0)))
  (if (real? z)
      (%inf? z)
      (or (%inf? (real-part z))
          (%inf? (imag-part z)))))
(define (nan? z)
  (define (%nan? x)
    (not (= x x)))
  (if (real? z)
      (not (= z z))
      (let ((r (real-part z))
            (i (imag-part z)))
        (or (not (= r r)) (not (= i i))))))

(define (inexact x) (%inexact x))
(define (exact x)
  (cond
   ((exact? x) x)
   (else
    (check-type x real? 'exact)
    (check-type x finite? 'exact)
    (%inline-wasm
     '(func (param $x f64)
            (result (ref eq))
            (call $f64->exact (local.get $x)))
     x))))

(define (quotient x y) (%quotient x y))
(define (remainder x y) (%remainder x y))
(define (modulo x y) (%modulo x y))

(define (even? x) (zero? (logand x 1)))
(define (odd? x) (not (even? x)))

(define (numerator x)
  (cond
   ((exact-integer? x) x)
   ((exact? x)
    (%inline-wasm
     '(func (param $x (ref $fraction))
            (result (ref eq))
            (struct.get $fraction $num (local.get $x)))
     x))
   (else (inexact (numerator (exact x))))))
(define (denominator x)
  (cond
   ((exact-integer? x) 1)
   ((exact? x)
    (%inline-wasm
     '(func (param $x (ref $fraction))
            (result (ref eq))
            (struct.get $fraction $denom (local.get $x)))
     x))
   (else (inexact (denominator (exact x))))))
(define (exact-integer-sqrt n)
  ;; FIXME: There's a compiler bug that makes this procedure return
  ;; junk when this exact-integer? check is enabled.
  ;;
  (check-type n exact-integer? 'exact-integer-sqrt)
  (assert (>= n 0) 'exact-integer-sqrt)
  (let loop ((x n) (y (quotient (+ n 1) 2)))
    (if (< y x)
        (loop y (quotient (+ y (quotient n y)) 2))
        (values x (- n (* x x))))))

(define (floor/ x y)
  (values (floor-quotient x y) (floor-remainder x y)))
;; Adapted from the SRFI-141 reference implementation
(define (floor-quotient x y)
  (check-type x integer? 'floor-quotient)
  (check-type y integer? 'floor-quotient)
  (cond
   ((and (negative? x) (negative? y))
    (quotient (- x) (- y)))
   ((negative? x)
    (let ((x (- x)))
      (call-with-values (lambda () (truncate/ x y))
        (lambda (q r)
          (if (zero? r)
              (- q)
              (1- (- q)))))))
   ((negative? y)
    (let ((y (- y)))
      (call-with-values (lambda () (truncate/ x y))
        (lambda (q r)
          (if (zero? r)
              (- q)
              (1- (- q)))))))
   (else (quotient x y))))
(define (floor-remainder x y) (modulo x y))

(define (truncate/ x y)
  (values (truncate-quotient x y)
          (truncate-remainder x y)))
(define (truncate-quotient x y) (quotient x y))
(define (truncate-remainder x y) (remainder x y))

(define (%binary-gcd x y)
  (check-type x integer? 'gcd)
  (check-type y integer? 'gcd)
  (let ((result
         (%inline-wasm
          '(func (param $x (ref eq)) (param $y (ref eq))
                 (result (ref eq))
                 (call $gcd (local.get $x) (local.get $y)))
          (exact x)
          (exact y))))
    (if (or (inexact? x) (inexact? y))
        (inexact result)
        result)))
(define-syntax %gcd
  (syntax-rules ()
    ((_) 0)
    ((_ x) x)
    ((_ x y) (%binary-gcd x y))))

(define (%binary-lcm x y)
  (check-type x integer? 'lcm)
  (check-type y integer? 'lcm)
  (let* ((exact-x (exact x))
         (exact-y (exact y))
         (result (if (and (eqv? exact-x 0) (eqv? exact-y 0))
                     0
                     (quotient (abs (* exact-x exact-y))
                               (gcd exact-x exact-y)))))
    (if (or (inexact? x) (inexact? y))
        (inexact result)
        result)))
(define-syntax %lcm
  (syntax-rules ()
    ((_) 1)
    ((_ x) x)
    ((_ x y) (%binary-lcm x y))))

(define-associative-eta-expansion gcd %gcd)
(define-associative-eta-expansion lcm %lcm)

(define max
  (case-lambda
   ((x) x)
   ((x y) (if (> x y) x y))
   ((x y . z) (apply max (max x y) z))))
(define min
  (case-lambda
   ((x) x)
   ((x y) (if (< x y) x y))
   ((x y . z) (apply min (min x y) z))))

(define (negative? x) (< x 0))
(define (positive? x) (> x 0))
(define (zero? x) (= x 0))

(define (sin x) (%sin x))
(define (cos x) (%cos x))
(define (tan x) (%tan x))
(define (asin x) (%asin x))
(define (acos x) (%acos x))
;; FIXME: optargs
(define (%generic-atan x . y)
  (if (null? y)
      (%atan x)
      (%atan x (car y))))
(define-syntax atan
  (lambda (stx)
    (syntax-case stx ()
      ((_ x) #'(%atan x))
      ((_ x y) #'(%atan x y))
      (f (identifier? #'f) #'%generic-atan))))
(define (sqrt x) (%sqrt x))

(define* (log x #:optional y)
  (define (%log x)
    (%inline-wasm
     '(func (param $x (ref eq)) (result (ref eq))
            (call $log (local.get $x)))
     x))
  (if y
      (/ (%log x)
         (%log y))
      (%log x)))

(define (exp x)
  (define (%exp x)
    (%inline-wasm
     '(func (param $x (ref eq)) (result (ref eq))
            (call $exp (local.get $x)))
     x))
  (%exp x))

(define* (number->string n #:optional (radix 10))
  (cond
   ((exact-integer? n)
    (if (zero? n)
        "0"
        (let* ((mag (if (< n 0) (- n) n))
               (digits
                (case radix
                  ((2) (let lp ((mag mag) (out '()))
                         (if (zero? mag)
                             out
                             (lp (ash mag -1)
                                 (cons (integer->char
                                        (+ (char->integer #\0)
                                           (logand mag 1)))
                                       out)))))
                  ((8) (let lp ((mag mag) (out '()))
                         (if (zero? mag)
                             out
                             (lp (ash mag -3)
                                 (cons (integer->char
                                        (+ (char->integer #\0)
                                           (logand mag 7)))
                                       out)))))
                  ((10) (let lp ((mag mag) (out '()))
                          (if (zero? mag)
                              out
                              (lp (quotient mag 10)
                                  (cons (integer->char
                                         (+ (char->integer #\0)
                                            (remainder mag 10)))
                                        out)))))
                  ((16) (let lp ((mag mag) (out '()))
                          (if (zero? mag)
                              out
                              (lp (ash mag -4)
                                  (cons (integer->char
                                         (let ((digit (logand mag 15)))
                                           (+ (if (< digit 10)
                                                  (char->integer #\0)
                                                  (char->integer #\a))
                                              digit)))
                                        out))))))))
          (list->string (if (negative? n) (cons #\- digits) digits)))))
   ((exact? n)
    (string-append (number->string (numerator n) radix)
                   "/"
                   (number->string (denominator n) radix)))
   ((real? n)
    (assert (eqv? radix 10) 'number->string)
    (%inline-wasm
     '(func (param $n f64)
            (result (ref eq))
            (struct.new $string
                        (i32.const 0)
                        (call $flonum->string (local.get $n))))
     n))
   (else
    (string-append (number->string (real-part n) radix)
                   "/"
                   (number->string (imag-part n) radix)
                   "i"))))

;; Adapted from the comments for scm_rationalize in libguile's numbers.c
(define (rationalize x y)
  (check-type x rational? 'rationalize)
  (check-type y rational? 'rationalize)
  (define (exact-rationalize x eps)
    (let ((n1  (if (negative? x) -1 1))
          (x   (abs x))
          (eps (abs eps)))
      (let ((lo (- x eps))
            (hi (+ x eps)))
        (if (<= lo 0)
            0
            (let loop ((nlo (numerator lo)) (dlo (denominator lo))
                       (nhi (numerator hi)) (dhi (denominator hi))
                       (n1 n1) (d1 0) (n2 0) (d2 1))
              (let-values (((qlo rlo) (floor/ nlo dlo))
                           ((qhi rhi) (floor/ nhi dhi)))
                (let ((n0 (+ n2 (* n1 qlo)))
                      (d0 (+ d2 (* d1 qlo))))
                  (cond ((zero? rlo) (/ n0 d0))
                        ((< qlo qhi) (/ (+ n0 n1) (+ d0 d1)))
                        (else (loop dhi rhi dlo rlo n0 d0 n1 d1))))))))))
  (if (and (exact? x) (exact? y))
      (exact-rationalize x y)
      (inexact (exact-rationalize (exact x) (exact y)))))

(define (square x) (* x x))

(define (expt x y)
  (check-type x number? 'expt)
  (check-type y number? 'expt)
  (cond
   ((eqv? x 0)
    (cond ((zero? y) (if (exact? y) 1 1.0))
          ((positive? y) (if (exact? y) 0 0.0))
          (else +nan.0)))
   ((eqv? x 0.0)
    (cond ((zero? y) 1.0)
          ((positive? y) 0.0)
          (else +nan.0)))
   ((exact-integer? y)
    (if (< y 0)
        (/ 1 (expt x (abs y)))
        (let lp ((y y)
                 (result 1))
          (if (= y 0)
              result
              (lp (1- y) (* x result))))))
   (else (exp (* y (log x))))))

;; (scheme complex)
;; Adapted from Guile's numbers.c
(define (make-rectangular real imag)
  (check-type real real? 'make-rectangular)
  (check-type imag real? 'make-rectangular)
  (if (eq? imag 0)
      real
      (%inline-wasm
       '(func (param $real f64) (param $imag f64) (result (ref eq))
              (struct.new $complex
                          (i32.const 0)
                          (local.get $real)
                          (local.get $imag)))
       (inexact real) (inexact imag))))
(define (make-polar mag ang)
  (check-type mag real? 'make-polar)
  (check-type ang real? 'make-polar)
  (cond
   ((eq? mag 0) 0)
   ((eq? ang 0) mag)
   (else
    (%inline-wasm
     '(func (param $mag f64) (param $ang f64) (result (ref eq))
            (local $f0 f64) (local $f1 f64)
            (local.set $f0 (call $fcos (local.get $ang)))
            (local.set $f1 (call $fsin (local.get $ang)))
            ;; If sin/cos are NaN and magnitude is 0, return a complex
            ;; zero.
            (if (ref eq)
                (i32.and (call $f64-is-nan (local.get $f0))
                         (call $f64-is-nan (local.get $f1))
                         (f64.eq (local.get $mag) (f64.const 0.0)))
                (then (struct.new $complex
                                  (i32.const 0)
                                  (f64.const 0.0)
                                  (f64.const 0.0)))
                (else (struct.new $complex
                                  (i32.const 0)
                                  (f64.mul (local.get $mag) (local.get $f0))
                                  (f64.mul (local.get $mag) (local.get $f1))))))
     (inexact mag) (inexact ang)))))
(define (magnitude z)
  (cond
   ((real? z) (abs z))
   (else
    (check-type z complex? 'magnitude)
    (let ((r (real-part z))
          (i (imag-part z)))
      (sqrt (+ (* r r) (* i i)))))))
(define (angle z)
  (cond
   ((real? z)
    (if (negative? z)
        (atan 0.0 -1.0)
        0.0))
   (else
    (check-type z complex? 'angle)
    (atan (imag-part z) (real-part z)))))
(define (real-part z)
  (cond
   ((real? z) z)
   (else
    (check-type z complex? 'real-part)
    (%inline-wasm
     '(func (param $z (ref $complex)) (result f64)
            (struct.get $complex $real (local.get $z)))
     z))))
(define (imag-part z)
  (cond
   ((real? z) 0.0)
   (else
    (check-type z complex? 'real-part)
    (%inline-wasm
     '(func (param $z (ref $complex)) (result f64)
            (struct.get $complex $imag (local.get $z)))
     z))))

(define (char->integer x) (%char->integer x))
(define (integer->char x) (%integer->char x))
(define (char? x) (%char? x))
(define (char<? . args) (apply < (map char->integer args)))
(define (char<=? . args) (apply <= (map char->integer args)))
(define (char=? . args) (apply = (map char->integer args)))
(define (char>=? . args) (apply >= (map char->integer args)))
(define (char>? . args) (apply > (map char->integer args)))

(define (make-box init) (%make-box init))
(define (box-ref box) (%box-ref box))
(define (box-set! box val) (%box-set! box val))

(define (not x) (if x #f #t))

(define (and-map pred l)
  (or (null? l)
      (and (pred (car l))
           (and-map pred (cdr l)))))

(define (boolean? x) (match x ((or #f #t) #t) (_ #f)))
(define boolean=?
  (case-lambda
   ((x y)
    (check-type x boolean? 'boolean=?)
    (check-type y boolean? 'boolean=?)
    (eq? x y))
   ((x y . z)
    (let lp ((z z) (res (boolean=? x y)))
      (match z
        (() res)
        ((y . z)
         (lp z (boolean=? x y))))))))

;; R7RS strings
(define (string? x) (%string? x))
(define (mutable-string? x)
  (%inline-wasm '(func (param $obj (ref eq))
                       (result (ref eq))
                       (if (ref eq)
                           (ref.test $mutable-string (local.get $obj))
                           (then (ref.i31 (i32.const 17)))
                           (else (ref.i31 (i32.const 1)))))
                x))
(define (string-length x) (%string-length x))
(define (string-ref x i) (%string-ref x i))
(define (%mutable-string-set-str! x x*)
  (check-type x mutable-string? '%mutable-string-set-str!)
  (check-type x* string? '%mutable-string-set-str!)
  (%inline-wasm '(func (param $s (ref $mutable-string))
                       (param $new-s (ref $string))
                       (struct.set $mutable-string
                                   $str
                                   (local.get $s)
                                   (struct.get $string
                                               $str
                                               (local.get $new-s))))
                x x*)
  (if #f #f))
(define (string-set! x i v)
  (check-type x mutable-string? 'string-set!)
  (check-range i 0 (1- (string-length x)) 'string-set!)
  (check-type v char? 'string-set!)
  (let ((x* (string-append (string-copy x 0 i)
                           (string v)
                           (string-copy x (1+ i) (string-length x)))))
    (%mutable-string-set-str! x x*)))
(define (string . chars) (list->string chars))
(define* (make-string n #:optional (init #\space))
  (check-type init char? 'make-string)
  (let lp ((n n) (chars '()))
    (if (zero? n)
        (list->string chars)
        (lp (1- n) (cons init chars)))))
(define (string-append . strs)
  (utf8->string (bytevector-concatenate (map string->utf8 strs))))
(define* (string-copy str #:optional (start 0) (end (string-length str)))
  (check-type str string? 'string-copy)
  (check-range start 0 (string-length str) 'string-copy)
  (check-range end start (string-length str) 'string-copy)
  (%inline-wasm
   '(func (param $str (ref string))
          (param $start i32)
          (param $end i32)
          (result (ref eq))
          (local $str_iter (ref stringview_iter))
          (local.set $str_iter (string.as_iter (local.get $str)))
          (drop
           (stringview_iter.advance (local.get $str_iter) (local.get $start)))
          (struct.new $mutable-string
                      (i32.const 0)
                      (stringview_iter.slice (local.get $str_iter)
                                             (i32.sub (local.get $end)
                                                      (local.get $start)))))
   str start end))
(define (substring str start end)
  (string-copy str start end))
(define* (string-copy! to at from #:optional (start 0) (end (string-length from)))
  (check-type to mutable-string? 'string-copy!)
  (check-range at 0 (string-length to) 'string-copy!)
  (check-type from string? 'string-copy!)
  (assert (<= (- end start) (- (string-length to) at)) 'string-copy!)
  (let ((to* (string-append (string-copy to 0 at)
                            (string-copy from start end)
                            (string-copy to (+ at (- end start))))))
    (%mutable-string-set-str! to to*)))
(define* (string-fill! string fill
                       #:optional (start 0) (end (string-length string)))
  (check-type string mutable-string? 'string-fill!)
  (check-type fill char? 'string-fill!)
  (check-range start 0 (string-length string) 'string-fill!)
  (check-range end start (string-length string) 'string-fill!)
  (let ((string*
         (string-append (string-copy string 0 start)
                        (make-string (- end start) fill)
                        (string-copy string end (string-length string)))))
    (%mutable-string-set-str! string string*)))
(define string-for-each
  (case-lambda
   ((f str) (for-each f (string->list str)))
   ((f str . strs)
    (apply for-each f (string->list str) (map string->list strs)))))
;; TODO: Support n strings, our 'map' doesn't support n lists yet.
(define (string-map f str)
  (list->string (map f (string->list str))))
(define (%string-compare a b)
  (if (eq? a b)
      0
      (%inline-wasm
       '(func (param $a (ref string))
              (param $b (ref string))
              (result (ref eq))
              (ref.i31 (i32.shl (string.compare (local.get $a) (local.get $b))
                                (i32.const 1))))
       a b)))
(define (%string-compare* ordered? x y strs)
  (check-type x string? 'string-compare)
  (check-type y string? 'string-compare)
  (for-each (lambda (s) (check-type s string? 'string-compare)) strs)
  (define (pred a b) (ordered? (%string-compare a b) 0))
  (and (pred x y)
       (let lp ((y y) (strs strs))
         (match strs
           (() #t)
           ((z . strs) (and (pred y z) (lp z strs)))))))
(define (string<?  x y . strs) (%string-compare* <  x y strs))
(define (string<=? x y . strs) (%string-compare* <= x y strs))
(define (string=?  x y . strs) (%string-compare* =  x y strs))
(define (string>=? x y . strs) (%string-compare* >= x y strs))
(define (string>?  x y . strs) (%string-compare* >  x y strs))
(define (list->string chars)
  (define utf8-length
    (let lp ((len 0) (chars chars))
      (match chars
        (() len)
        ((ch . chars)
         (lp (+ len (let ((i (char->integer ch)))
                      (cond
                       ((<= i #x7f) 1)
                       ((<= i #x7ff) 2)
                       ((<= i #xffff) 3)
                       (else 4))))
             chars)))))
  (define bv (make-bytevector utf8-length 0))
  (let lp ((pos 0) (chars chars))
    (match chars
      (() (%utf8->string bv))
      ((ch . chars)
       (lp
        (+ pos
           (let ((i (char->integer ch)))
             (define (low-six i) (logand i #b111111))
             (define (put! offset byte)
               (bytevector-u8-set! bv (+ pos offset) byte))
             (cond
              ((<= i #x7f)
               (put! 0 i)
               1)
              ((<= i #x7ff)
               (put! 0 (logior #b11000000 (ash i -6)))
               (put! 1 (logior #b10000000 (low-six i)))
               2)
              ((<= i #xffff)
               (put! 0 (logior #b11100000 (ash i -12)))
               (put! 1 (logior #b10000000 (low-six (ash i -6))))
               (put! 2 (logior #b10000000 (low-six i)))
               3)
              (else
               (put! 0 (logior #b11110000 (ash i -18)))
               (put! 1 (logior #b10000000 (low-six (ash i -12))))
               (put! 2 (logior #b10000000 (low-six (ash i -6))))
               (put! 3 (logior #b10000000 (low-six i)))
               4))))
        chars)))))
(define* (string->list str #:optional (start 0) (end (string-length str)))
  (check-type str string? 'string->list)
  (check-range start 0 (string-length str) 'string->list)
  (check-range end start (string-length str) 'string->list)
  (%inline-wasm
   '(func (param $s (ref string)) (param $start i32) (param $end i32)
          (result (ref eq))
          (local $str_iter (ref stringview_iter))
          (local $s0 (ref eq))
          (local $i0 i32)
          (local.set $str_iter (string.as_iter (local.get $s)))
          (local.set $s0
                     (struct.new $mutable-pair
                                 (i32.const 0)
                                 (ref.i31 (i32.const 1))
                                 (ref.i31 (i32.const 13))))
          (local.set $i0
                     (i32.sub (local.get $end) (local.get $start)))
          (drop
           (stringview_iter.advance (local.get $str_iter) (local.get $start)))
          (ref.cast $mutable-pair (local.get $s0))
          (loop $lp
            (if (local.get $i0)
                (then
                 (ref.cast $mutable-pair (local.get $s0))
                 (local.tee
                  $s0
                  (struct.new $mutable-pair
                              (i32.const 0)
                              (ref.i31
                               (i32.add
                                (i32.shl (stringview_iter.next (local.get $str_iter))
                                         (i32.const 2))
                                (i32.const #b11)))
                              (ref.i31 (i32.const 13))))
                 (struct.set $mutable-pair $cdr)
                 (local.set $i0 (i32.sub (local.get $i0) (i32.const 1)))
                 (br $lp))))
          (struct.get $mutable-pair $cdr))
   str start end))
(define* (string->vector str #:optional (start 0) (end (string-length string)))
  (list->vector (string->list str start end)))
(define* (vector->string v #:optional (start 0) (end (vector-length v)))
  (list->string (vector->list v start end)))
(define (string-utf8-length str) (%string-utf8-length str))
(define string->utf8
  (case-lambda
   ((str)           (%string->utf8 str))
   ((str start)     (%string->utf8
                     (if (zero? start)
                         str
                         (string-copy str start))))
   ((str start end) (%string->utf8
                     (if (and (zero? start) (eq? end (string-length str)))
                         str
                         (string-copy str start end))))))
(define utf8->string
  (case-lambda
   ((bv)            (%utf8->string bv))
   ((bv start)      (%utf8->string
                     (if (zero? start)
                         bv
                         (bytevector-copy bv start))))
   ((bv start end)  (%utf8->string
                     (if (and (zero? start) (eq? end (bytevector-length bv)))
                         bv
                         (bytevector-copy bv start end))))))

(define (symbol? x) (%symbol? x))
(define (string->symbol str)
  (check-type str string? 'string->symbol)
  (%string->symbol str))
(define (symbol->string sym)
  (check-type sym symbol? 'symbol->string)
  (%symbol->string sym))
(define (symbol=? x y . z)
  (check-type x symbol? 'symbol=?)
  (check-type y symbol? 'symbol=?)
  (for-each (lambda (z) (check-type z symbol? 'symbol=?)) z)
  (apply eq? x y z))

;; R7RS vectors
(define (%generic-vector . args) (list->vector args))
(define-syntax vector
  (lambda (stx)
    (syntax-case stx ()
      ((_ . x) #'(%vector . x))
      (f (identifier? #'f) #'%generic-vector))))
(define* (make-vector n #:optional init) (%make-vector n init))
(define (vector? x) (%vector? x))
(define (vector-length x) (%vector-length x))
(define (vector-ref x i) (%vector-ref x i))
(define (vector-set! x i v) (%vector-set! x i v))
(define* (vector-copy v #:optional (start 0) (end (vector-length v)))
  (check-type v vector? 'vector-copy)
  (check-range start 0 (vector-length v) 'vector-copy)
  (check-range end start (vector-length v) 'vector-copy)
  (%inline-wasm
   '(func (param $src (ref $vector)) (param $start i32) (param $end i32)
          (result (ref eq))
          (local $i0 i32)
          (local $v0 (ref $raw-scmvector))
          (local.set $i0 (i32.sub (local.get $end)
                                  (local.get $start)))
          (local.set $v0 (array.new $raw-scmvector (ref.i31 (i32.const 0))
                                    (local.get $i0)))
          (array.copy $raw-scmvector $raw-scmvector
                      (local.get $v0) (i32.const 0)
                      (struct.get $vector $vals (local.get $src))
                      (local.get $start) (local.get $i0))
          (struct.new $mutable-vector (i32.const 0) (local.get $v0)))
   v start end))
(define* (vector-copy! to at from #:optional (start 0) (end (vector-length from)))
  (check-type to vector? 'vector-copy!)
  (check-range at 0 (vector-length to) 'vector-copy!)
  (check-type from vector? 'vector-copy!)
  (check-range start 0 (vector-length from) 'vector-copy!)
  (check-range end start (vector-length from) 'vector-copy!)
  (%inline-wasm
   '(func (param $to (ref $mutable-vector)) (param $at i32)
          (param $from (ref $vector)) (param $start i32) (param $end i32)
          (array.copy $raw-scmvector $raw-scmvector
                      (struct.get $mutable-vector $vals (local.get $to))
                      (local.get $at)
                      (struct.get $vector $vals (local.get $from))
                      (local.get $start)
                      (i32.sub (local.get $end) (local.get $start))))
   to at from start end))
(define* (vector-fill! v fill #:optional (start 0) (end (vector-length v)))
  ;; FIXME: check for mutability
  (check-type v vector? 'vector-fill!)
  (check-range start 0 (vector-length v) 'vector-fill!)
  (check-range end start (vector-length v) 'vector-fill!)
  (%inline-wasm
   '(func (param $dst (ref $mutable-vector)) (param $fill (ref eq))
          (param $start i32) (param $end i32)
          (array.fill $raw-scmvector
                      (struct.get $mutable-vector $vals (local.get $dst))
                      (local.get $start)
                      (local.get $fill)
                      (i32.sub (local.get $end) (local.get $start))))
   v fill start end))
(define* (vector->list v #:optional (start 0) (end (vector-length v)))
  (let lp ((i start))
    (if (< i end)
        (cons (vector-ref v i) (lp (1+ i)))
        '())))
(define (list->vector elts)
  (define (length l)
    (let lp ((len 0) (l l))
      (if (null? l) len (lp (1+ len) (cdr l)))))
  (let* ((len (length elts))
         (v (make-vector len #f)))
    (let lp ((i 0) (elts elts))
      (match elts
        (() v)
        ((elt . elts)
         (vector-set! v i elt)
         (lp (1+ i) elts))))))
(define (vector-concatenate v*)
  (match v*
    (() #())
    ((v) v)
    (v*
     (let* ((len (fold (lambda (v len) (+ (vector-length v) len)) 0 v*))
            (flattened (make-vector len 0)))
       (let lp ((v* v*) (cur 0))
         (match v*
           (() flattened)
           ((v . v*)
            (vector-copy! flattened cur v)
            (lp v* (+ cur (vector-length v))))))))))
(define (vector-append . vectors)
  (vector-concatenate vectors))
(define (vector-for-each f v . v*)
  (apply for-each f (vector->list v) (map vector->list v*)))
(define (vector-map f v . v*)
  (list->vector (apply map f (vector->list v) (map vector->list v*))))

(define (eq? x y) (%eq? x y))
(define (eqv? x y) (%eqv? x y))

(define (procedure? x) (%procedure? x))

;; Temp definitions!
(define map
  (case-lambda
    ((f l)
     (let lp ((l l))
       (match l
         (() '())
         ((x . l) (cons (f x) (lp l))))))
    ((f l1 l2)
     (let lp ((l1 l1) (l2 l2))
       (match l1
         (() '())
         ((x . l1)
          (match l2
            (() '())
            ((y . l2)
             (cons (f x y) (lp l1 l2))))))))))
(define for-each
  (case-lambda
    ((f l)
     (let lp ((l l))
       (unless (null? l)
         (f (car l))
         (lp (cdr l)))))
    ((f l1 l2)
     (let lp ((l1 l1) (l2 l2))
       (match l1
         (() (values))
         ((x . l1)
          (match l2
            (() (values))
            ((y . l2)
             (f x y)
             (lp l1 l2)))))))))

(cond-expand
 (guile-vm)
 (hoot
  (%inline-wasm
   '(func (param $append (ref $proc))
          (global.set $append-primitive (local.get $append)))
   (lambda (x z)
     (let lp ((x x))
       (if (null? x)
           z
           (cons (car x) (lp (cdr x))))))))))
