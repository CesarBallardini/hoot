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

          make-box
          box-ref
          box-set!
          not
          and-map
          boolean?
          boolean=?

          symbol?
          string->symbol
          symbol->string
          symbol=?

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
  (unless (and (%exact-integer? x) (<= 0 x) (<= x max))
    (raise (%make-size-error x max who))))
(define-syntax-rule (check-index x size who)
  (unless (and (%exact-integer? x) (<= 0 x) (< x size))
    (raise (%make-index-error x size who))))
(define-syntax-rule (check-range x min max who)
  (unless (and (%exact-integer? x) (<= min x) (<= x max))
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

(define (symbol? x) (%symbol? x))
(define (string->symbol str)
  (check-type str %string? 'string->symbol)
  (%string->symbol str))
(define (symbol->string sym)
  (check-type sym symbol? 'symbol->string)
  (%symbol->string sym))
(define (symbol=? x y . z)
  (check-type x symbol? 'symbol=?)
  (check-type y symbol? 'symbol=?)
  (for-each (lambda (z) (check-type z symbol? 'symbol=?)) z)
  (apply eq? x y z))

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
