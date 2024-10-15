;;; Eval
;;; Copyright (C) 2024 Igalia, S.L.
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
;;; Eval.  Derived from Andy Wingo's work on Guile's ice-9/eval.scm.
;;;
;;; Code:

(library (hoot eval)
  (export eval make-empty-environment current-environment)
  (import (hoot apply)
          (hoot boxes)
          (hoot debug)
          (hoot eq)
          (hoot errors)
          (hoot exceptions)
          (hoot hashtables)
          (hoot lists)
          (hoot not)
          (hoot pairs)
          (hoot records)
          (hoot symbols)
          (hoot syntax)
          (hoot syntax-error)
          (hoot tree-il)
          (hoot values)
          (hoot vectors)
          (ice-9 match)
          (only (hoot assoc) memv)
          (only (hoot keywords) keyword?)
          (only (hoot numbers) 1+ 1- + zero? < <= exact-integer?)
          (only (hoot primitives) guile:syntax-module-bindings))

  (define (assq-ref alist k)
    (let lp ((alist alist))
      (match alist
        (() #f)
        (((k* . v) . alist) (if (eq? k k*) v (lp alist))))))
                
  (define-exception-type &undefined &violation
    make-undefined-error undefined-error?)
  (define-exception-type &immutable-binding &violation
    make-immutable-binding-error immutable-binding-error?)
  (define-exception-type &undefined-variable &undefined
    make-undefined-variable-error undefined-variable-error?)

  (define-record-type <eval-environment>
    (make-eval-environment bindings)
    eval-environment?
    (bindings eval-environment-bindings))

  (define (make-empty-environment)
    (make-eval-environment (make-hashtable)))

  (define-syntax current-environment
    (lambda (stx)
      (syntax-case stx ()
        ((current-environment)
         #'(current-environment current-environment))
        ((_ id)
         (call-with-values (lambda () (guile:syntax-module-bindings #'id))
           (lambda (local imported)
             (with-syntax (((lname ...) local)
                           ((iname ...) imported))
               #`(let ((bindings (make-eq-hashtable)))
                   (define (raise-immutable-binding-error name)
                     (raise (make-exception
                             (make-immutable-binding-error)
                             (make-exception-with-irritants (list name)))))
                   (hashtable-set! bindings 'lname
                                   (case-lambda
                                    (() lname)
                                    ((v) (set! lname v))))
                   ...
                   (hashtable-set! bindings 'iname
                                   (case-lambda
                                    (() iname)
                                    ((v) (raise-immutable-binding-error 'iname))))
                   ...
                   (make-eval-environment bindings)))))))))

  (define (expand-macros exp toplevel-env)
    ;; Temporary placeholder expander, while we manage to get psyntax
    ;; wired in.
    (define counter -1)
    (define (gensym)
      (set! counter (1+ counter))
      counter)
    (define (gensyms names)
      (match names
        (() '())
        ((name . names) (cons (gensym) (gensyms names)))))
    (define (extend-env names syms env)
      (match names
        (() env)
        ((name . names)
         (match syms
           ((sym . syms)
            (extend-env names syms (acons name sym env)))))))
    (define (lookup name env)
      (or (assq-ref env name) name))
    (define (lexical-id? id) (exact-integer? id))

    (define (raise-syntax-error exp)
      (raise (make-exception
              (make-invalid-syntax-error exp #f))))

    (define (expand-begin exp env)
      (match exp
        ((_ . forms)
         (let lp ((forms forms))
           (match forms
             ((tail) (expand tail env))
             ((head . tail)
              (make-seq #f (expand head env) (lp tail)))
             (_ (raise-syntax-error exp)))))))

    (define (expand-set! exp env)
      (match exp
        ((_ (? symbol? name) val)
         (let ((val (expand val env)))
           (match (lookup name env)
             ((? lexical-id? id) (make-lexical-set #f name id val))
             (_ (make-toplevel-set #f #f name val)))))
        (_ (raise-syntax-error exp))))

    (define (expand-lambda-case exp formals body alt env)
      (match formals
        (((? symbol? arg) ...)
         (let* ((syms (gensyms arg))
                (env (extend-env arg syms env)))
           (make-lambda-case #f arg '() #f #f '() syms
                             (expand-body body env) alt)))
        (((? symbol? fixed) ... . (? symbol? rest))
         (let* ((formals (append fixed (list rest)))
                (syms (gensyms fixed))
                (env (extend-env formals syms env)))
           (make-lambda-case #f fixed '() rest #f '() syms
                             (expand-body body env) alt)))
        (_ (raise-syntax-error exp))))

    (define (expand-lambda exp env)
      (match exp
        ((_ formals body ...)
         (make-lambda #f #f
                      (expand-lambda-case exp formals body #f env)))
        (_ (raise-syntax-error exp))))

    (define (expand-case-lambda exp env)
      (match exp
        ((_ clause ...)
         (make-lambda
          #f #f
          (let lp ((clause clause))
            (match clause
              (() #f)
              (((formals . body) . clause)
               (expand-lambda-case exp formals body (lp clause) env))))))))

    (define (expand-let exp env)
      (match exp
        ((_ (((? symbol? name) val) ...) body ...)
         (let* ((syms (gensyms name))
                (val (map (lambda (exp) (expand exp env)) val))
                (env (extend-env name syms env)))
           (make-let #f name syms val (expand-body body env))))
        ;; FIXME: Reference to `lambda` is not hygienic.
        ((_ (? symbol? lp) (((? symbol? name) val) ...) body ...)
         (expand-letrec #f
                        `(letrec ((,lp (lambda ,name . ,body)))
                           (,lp . ,val))
                        env))
        (_ (raise-syntax-error exp))))

    (define (expand-let* exp env)
      (match exp
        ((_ (((? symbol? name) val) . rest) . body)
         ;; FIXME: Reference to `let*` is not hygienic.
         (expand-let `(let ((,name ,val)) (let* ,rest . ,body)) env))
        ((_ () body ...)
         (expand-body body env))
        (_ (raise-syntax-error exp))))

    (define (expand-letrec in-order? exp env)
      (match exp
        ((_ (((? symbol? name) val) ...) body ...)
         (let* ((syms (gensyms name))
                (env (extend-env name syms env))
                (val (map (lambda (exp) (expand exp env)) val)))
           (make-letrec #f in-order? name syms val (expand-body body env))))
        (_ (raise-syntax-error exp))))

    (define (expand-define exp env)
      (cond
       ((null? env)
        ;; We are at the top-level.
        (match exp
          ((_ (name . formals) . body)
           (make-toplevel-define #f #f name
                                 (expand-lambda `(lambda ,formals . ,body)
                                                env)))
          ((_ (? symbol? name) val)
           (make-toplevel-define #f #f name (expand val env)))))
       (else
        (raise (make-exception
                (make-exception-with-message "unexpected nested define")
                (make-invalid-syntax-error exp #f))))))

    (define (expand-if exp env)
      (match exp
        ((_ test consequent)
         (make-conditional #f
                           (expand test env)
                           (expand consequent env)
                           (make-void #f)))
        ((_ test consequent alternate)
         (make-conditional #f
                           (expand test env)
                           (expand consequent env)
                           (expand alternate env)))
        (_ (raise-syntax-error exp))))

    (define (expand-when exp env)
      (match exp
        ((_ test body ...)
         (make-conditional #f
                           (expand test env)
                           (expand-body body env)
                           (make-void #f)))
        (_ (raise-syntax-error exp))))

    (define (expand-unless exp env)
      (match exp
        ((_ test body ...)
         (make-conditional #f
                           (expand test env)
                           (make-void #f)
                           (expand-body body env)))
        (_ (raise-syntax-error exp))))

    (define (expand-cond exp env)
      (define (expand-clauses clauses tail)
        (match clauses
          (() tail)
          (((test) . clauses)
           (let* ((sym (gensym))
                  (env (extend-env '(t) (list sym) env)))
             (make-let #f '(t) (list sym) (list (expand test env))
                       (make-conditional #f
                                         (make-lexical-ref #f 't sym)
                                         (make-lexical-ref #f 't sym)
                                         (expand-clauses clauses tail)))))
          (((test body ...) . clauses)
           (make-conditional #f
                             (expand test env)
                             (expand-body body env)
                             (expand-clauses clauses tail)))
          (_ (raise-syntax-error exp))))
      (match exp
        ((_ clause ... ('else . body))
         (expand-clauses clause (expand-body body env)))
        ((_ clause ...)
         (expand-clauses clause (make-void #f)))
        (_ (raise-syntax-error exp))))

    (define (expand-case exp env)
      (define (expand-clauses k clauses)
        (match clauses
          ((('else body ...)) (expand-body body env))
          ((((datum ...) body ...) . clauses)
           (make-conditional #f
                             (make-primcall #f 'memv
                                            (list k (make-const #f datum)))
                             (expand-body body env)
                             (expand-clauses k clauses)))
          (_ (raise-syntax-error exp))))
      (match exp
        ((_ k clause ...)
         (let* ((k (expand k env))
                (sym (gensym))
                (env (extend-env '(t) (list sym) env)))
           (make-let #f '(t) (list sym) (list k)
                     (expand-clauses (make-lexical-ref #f 't sym) clause))))
        (_ (raise-syntax-error exp))))

    (define (expand-quote exp env)
      (match exp
        ((_ datum)
         (make-const #f datum))
        (_ (raise-syntax-error exp))))

    (define (expand-unimplemented-syntax exp env)
      (raise (make-exception (make-exception-with-irritants exp)
                             (make-unimplemented-error 'eval))))

    (define (expand-body body env)
      (cond
       ((or (null? env) (lexical-id? (lookup 'define env)))
        (expand-begin `(begin . ,body) env))
       (else
        (let lp ((forms body) (saw-define? #f) (names '()) (vals '()))
          (match forms
            ((tail)
             (if saw-define?
                 (let* ((names (reverse names))
                        (syms (gensyms names))
                        (env (extend-env names syms env))
                        (vals (map (lambda (expand-val) (expand-val env))
                                   (reverse vals)))
                        (tail (expand tail env)))
                   (make-letrec #f #t names syms vals tail))
                 (let lp ((head vals))
                   (match head
                     (() (expand tail env))
                     ((expand-val . head*)
                      (make-seq #f (expand-val env) (lp head*)))))))
            ((('define ((? symbol? name) . formals) . body) . forms)
             (lp forms #t (cons name names)
                 (cons (lambda (env)
                         (expand-lambda `(lambda ,formals . ,body) env))
                       vals)))
            ((('define (? symbol? name) val) . forms)
             (lp forms #t (cons name names)
                 (cons (lambda (env) (expand val env)) vals)))
            ((form . forms)
             (lp forms saw-define? (cons '#f names)
                 (cons (lambda (env) (expand form env)) vals))))))))

    (define (expand exp env)
      (match exp
        ((? symbol? name)
         (match (lookup name env)
           ((? lexical-id? sym) (make-lexical-ref #f name sym))
           (_ (make-toplevel-ref #f #f name))))
        (((? symbol? name) arg ...)
         (match (lookup name env)
           ('set! (expand-set! exp env))
           ('lambda (expand-lambda exp env))
           ('case-lambda (expand-case-lambda exp env))
           ('let (expand-let exp env))
           ('let* (expand-let* exp env))
           ('letrec (expand-letrec #f exp env))
           ('letrec* (expand-letrec #t exp env))
           ('begin (expand-begin exp env))
           ('define (expand-define exp env))
           ('if (expand-if exp env))
           ('when (expand-when exp env))
           ('unless (expand-unless exp env))
           ('cond (expand-cond exp env))
           ('case (expand-case exp env))
           ('quote (expand-quote exp env))
           ((or 'do
                'let-values 'define-values
                'lambda* 'define* 'case-lambda*
                'quasiquote 'unquote 'unquote-splicing
                'syntax 'quasisyntax 'unsyntax 'unsyntax-splicing
                'let-syntax 'letrec-syntax 'define-syntax
                'syntax-rules 'syntax-case 'syntax-error)
            (expand-unimplemented-syntax exp env))
           (sym
            (make-call #f
                       (if (lexical-id? sym)
                           (make-lexical-ref #f name sym)
                           (make-toplevel-ref #f #f name))
                       (map (lambda (exp) (expand exp env)) arg)))))
        ((op arg ...)
         (make-call #f
                    (expand op env)
                    (map (lambda (exp) (expand exp env)) arg)))
        ((_ . _) (raise-syntax-error exp))
        (x (make-const #f x))))

    (expand exp '()))

  (define (primitive-expression? exp) (tree-il? exp))

  (define* (eval exp toplevel-env)
    (check-type toplevel-env eval-environment? 'eval)

    (define (lookup-lexical var cenv)
      (let outer ((depth 0) (cenv cenv))
        (match cenv
          ((vars . cenv)
           (let inner ((idx 1) (vars vars))
             (match vars
               (() (outer (1+ depth) cenv))
               ((v . vars)
                (if (eq? v var)
                    (values depth idx)
                    (inner (1+ idx) vars)))))))))

    (define toplevel-bindings (eval-environment-bindings toplevel-env))

    (define (lookup-toplevel name bound?)
      ;; Unlike Guile, we don't have a state where a identifier can be
      ;; defined but unbound.
      (or (hashtable-ref toplevel-bindings name)
          (raise (make-exception (make-undefined-variable-error)
                                 (make-exception-with-irritants (list name))))))

    (define (toplevel-define! name)
      (or (hashtable-ref toplevel-bindings name)
          (let* ((box (make-box #f))
                 (accessor (case-lambda
                            (() (box-ref box))
                            ((val) (box-set! box val)))))
            (hashtable-set! toplevel-bindings name accessor)
            accessor)))

    (define (compile-const exp)
      (lambda (env) exp))

    (define (compile-lexical-ref name var cenv)
      (call-with-values (lambda () (lookup-lexical var cenv))
        (lambda (depth idx)
          (lambda (env)
            (let lp ((depth depth) (env env))
              (if (zero? depth)
                  (vector-ref env idx)
                  (lp (1- depth) (vector-ref env 0))))))))
    
    (define (compile-lexical-set name var val cenv)
      (let ((val (compile val cenv)))
        (call-with-values (lambda () (lookup-lexical var cenv))
          (lambda (depth idx)
            (lambda (env)
              (let ((val (val env)))
                (let lp ((depth depth) (env env))
                  (if (zero? depth)
                      (vector-set! env idx val)
                      (lp (1- depth) (vector-ref env 0))))))))))
    
    (define (compile-toplevel-ref name cenv)
      (let ((getter #f))
        (lambda (env)
          (unless getter
            (set! getter (lookup-toplevel name #t)))
          (getter))))

    (define (compile-toplevel-set name val cenv)
      (let ((setter #f)
            (val (compile val cenv)))
        (lambda (env)
          (unless setter
            (set! setter (lookup-toplevel name #f)))
          (setter (val env)))))
    
    (define (compile-toplevel-define name val cenv)
      (let ((setter #f)
            (val (compile val cenv)))
        (lambda (env)
          (unless setter
            (set! setter (toplevel-define! name)))
          (setter (val env)))))
    
    (define (compile-if test consequent alternate cenv)
      (let ((test (compile test cenv))
            (consequent (compile consequent cenv))
            (alternate (compile alternate cenv)))
        (lambda (env)
          (if (test env)
              (consequent env)
              (alternate env)))))

    (define (compile-call f args cenv)
      (let ((f (compile f cenv)))
        (match args
          (()
           (lambda (env) ((f env))))
          ((a)
           (let ((a (compile a cenv)))
             (lambda (env) ((f env) (a env)))))
          ((a b)
           (let ((a (compile a cenv))
                 (b (compile b cenv)))
             (lambda (env) ((f env) (a env) (b env)))))
          ((a b c)
           (let ((a (compile a cenv))
                 (b (compile b cenv))
                 (c (compile c cenv)))
             (lambda (env) ((f env) (a env) (b env) (c env)))))
          ((a b c . d*)
           (let ((a (compile a cenv))
                 (b (compile b cenv))
                 (c (compile c cenv))
                 (d* (map (lambda (exp) (compile exp cenv)) d*)))
             (lambda (env)
               (apply (f env) (a env) (b env) (c env)
                      (map (lambda (exp) (exp env)) d*))))))))
    
    ;; If present, primitive-ref and primcall are produced by the
    ;; expander.  We just need to handle the set of primcalls that the
    ;; expander produces, which until the full expander lands, is just
    ;; memv in call position.
    (define (compile-primitive-ref prim cenv)
      ;; These essentially end up here via syntax-case output.
      (error "unexpected primitive-ref" prim))
    (define (compile-primcall prim args cenv)
      (match (cons prim args)
        (('memv k l)
         (let ((k (compile k cenv))
               (l (compile l cenv)))
           (lambda (env)
             (memv (k env) (l env)))))
        (_ (error "unexpected primcall" prim))))
    
    (define (compile-seq head tail cenv)
      (let ((head (compile head cenv))
            (tail (compile tail cenv)))
        (lambda (env)
          (head env)
          (tail env))))
    
    (define (compile-fixed-lambda req syms body cenv)
      (let* ((cenv (cons syms cenv))
             (body (compile body cenv)))
        (match syms
          (()      (lambda (env) (lambda ()      (body (vector env)))))
          ((a)     (lambda (env) (lambda (a)     (body (vector env a)))))
          ((a b)   (lambda (env) (lambda (a b)   (body (vector env a b)))))
          ((a b c) (lambda (env) (lambda (a b c) (body (vector env a b c)))))
          ((a b c . d)
           (let ((nreq (length syms)))
             (lambda (env)
               (lambda (a b c . d)
                 (let ((env (make-vector (1+ nreq) env)))
                   (vector-set! env 1 a)
                   (vector-set! env 2 b)
                   (vector-set! env 3 c)
                   (let lp ((i 4) (rest d))
                     (when (<= i nreq)
                       (vector-set! env i (car rest))
                       (lp (1+ i) (cdr rest))))
                   (body env)))))))))

    (define (compile-rest-lambda req rest syms body cenv)
      (let* ((cenv (cons syms cenv))
             (body (compile body cenv)))
        (match syms
          ((a)
           (lambda (env) (lambda a           (body (vector env a)))))
          ((a b)  
           (lambda (env) (lambda (a . b)     (body (vector env a b)))))
          ((a b c)
           (lambda (env) (lambda (a b . c)   (body (vector env a b c)))))
          ((a b c . d)
           (let ((nreq+rest (length syms)))
             (lambda (env)
               (lambda (a b c . d)
                 (let ((env (make-vector nreq+rest env)))
                   (vector-set! env 1 a)
                   (vector-set! env 2 b)
                   (vector-set! env 3 c)
                   (let lp ((i 4) (rest d))
                     (cond
                      ((< i nreq+rest)
                       (vector-set! env i (car rest))
                       (lp (1+ i) (cdr rest)))
                      (else
                       (vector-set! env i rest)
                       (body env))))))))))))

    (define (compile-general-lambda req opt rest kw inits syms body alt cenv)
      (let* ((cenv (cons syms cenv))
             (body (compile body cenv))
             (inits (map (lambda (exp) (compile exp cenv)) inits)))
        (define nreq (length req))
        (define nopt (length opt))
        (define nvars (length syms))
        (define unbound (list 'unbound))
        (define rest-idx (and rest (+ nreq nopt 1)))
        (define allow-other-keys? (match kw (#f #f) ((aok? . _) aok?)))
        (define kw-indices
          (match kw
            (#f '())
            ((aok? (key name sym) ...)
             (let lp ((kw* key) (idx (+ nreq nopt (if rest 2 1))) )
               (match kw*
                 (() '())
                 ((kw . kw*) (acons kw idx (lp kw* (1+ idx)))))))))
        (lambda (env)
          (lambda args
            (define (next-case)
              (apply (if alt
                         (alt env)
                         (lambda args
                           (raise (make-arity-error args 'apply))))
                     args))
            (let ((env (let ((env* (make-vector (1+ nvars) unbound)))
                         (vector-set! env* 0 env)
                         env*)))
              (define (parse-req idx remaining args)
                (if (zero? remaining)
                    (parse-opt idx nopt args)
                    (match args
                      (() (next-case))
                      ((arg . args)
                       (vector-set! env idx arg)
                       (parse-req (1+ idx) (1- remaining) args)))))
              (define (parse-opt idx remaining args)
                (cond
                 ((zero? remaining)
                  (parse-rest args))
                 (else
                  (match args
                    (() (parse-rest '()))
                    ((arg . args)
                     (vector-set! env idx arg)
                     (parse-opt (1+ idx) (1- nreq) args))))))
              (define (parse-rest args)
                (cond
                 (rest-idx
                  (vector-set! env rest-idx args)
                  (if kw
                      (parse-kw args)
                      (finish)))
                 ((null? args)
                  (finish))
                 ((or (not kw)
                      (and alt (pair? args) (not (keyword? (car args)))))
                  ;; Too many positional arguments for this case.
                  (next-case))
                 (else
                  (parse-kw args))))
              (define (parse-kw args)
                (match args
                  (()
                   (finish))
                  ((k . args)
                   (match (assq-ref kw-indices k)
                     (#f
                      (cond
                       ((not (keyword? k))
                        (if rest-idx
                            (parse-kw args)
                            (raise (make-invalid-keyword-error k))))
                       (allow-other-keys?
                        (match args
                          (() (finish))
                          ((v . args) (parse-kw args))))
                       (else
                        (raise (make-unrecognized-keyword-error k)))))
                     (idx
                      (match args
                        (() (raise (make-missing-keyword-argument-error k)))
                        ((v . args)
                         (vector-set! env idx v)
                         (parse-kw args))))))))
              (define (finish)
                (let lp ((idx (+ nreq 1)) (inits inits))
                  (if (eq? idx rest-idx)
                      (lp (1+ idx) inits)
                      (match inits
                        (() (body env))
                        ((init . inits)
                         (when (eq? (vector-ref env idx) unbound)
                           (vector-set! env idx (init env)))
                         (lp (1+ idx) inits))))))

              (parse-req 1 nreq args))))))

    (define (compile-lambda-case body cenv)
      (match body
        (#f (lambda (env)
              (lambda args
                (raise (make-arity-error args 'apply)))))
        (($ <lambda-case> src req (or #f ()) #f #f () syms body #f)
         (compile-fixed-lambda req syms body cenv))
        (($ <lambda-case> src req (or #f ()) rest #f () syms body #f)
         (compile-rest-lambda req rest syms body cenv))
        (($ <lambda-case> src req opt rest kw inits syms body alt)
         (compile-general-lambda
          req (or opt '()) rest kw inits syms body
          (and alt (compile-lambda-case alt cenv))
          cenv))))

    (define (compile-lambda meta body cenv)
      (compile-lambda-case body cenv))

    (define (compile-let names vars inits body cenv)
      (let* ((inits (map (lambda (exp) (compile exp cenv)) inits))
             (cenv (cons vars cenv))
             (len (length inits))
             (body (compile body cenv)))
        (lambda (env)
          (let ((env* (make-vector (1+ len))))
            (vector-set! env* 0 env)
            (let lp ((i 0) (inits inits))
              (when (< i len)
                (vector-set! env* (1+ i) ((car inits) env))
                (lp (1+ i) (cdr inits))))
            (body env*)))))

    (define (compile-letrec in-order? names vars inits body cenv)
      (let* ((len (length inits))
             (cenv (cons vars cenv))
             (inits (map (lambda (exp) (compile exp cenv)) inits))
             (body (compile body cenv)))
        (lambda (env)
          (let ((env* (make-vector (1+ len))))
            (vector-set! env* 0 env)
            (let lp ((i 0) (inits inits))
              (when (< i len)
                (vector-set! env* (1+ i) ((car inits) env*))
                (lp (1+ i) (cdr inits))))
            (body env*)))))

    (define (compile exp cenv)
      (match exp
        (($ <void> src)
         (compile-const (if #f #f)))

        (($ <const> src exp)
         (compile-const exp))

        (($ <primitive-ref> src name)
         (compile-primitive-ref name cenv))
        
        (($ <lexical-ref> src name var)
         (compile-lexical-ref name var cenv))
        
        (($ <lexical-set> src name var val)
         (compile-lexical-set name var val cenv))
        
        (($ <toplevel-ref> src mod name)
         (compile-toplevel-ref name cenv))

        (($ <toplevel-set> src mod name val)
         (compile-toplevel-set name val cenv))
        
        (($ <toplevel-define> src mod name val)
         (compile-toplevel-define name val cenv))
        
        (($ <conditional> src test consequent alternate)
         (compile-if test consequent alternate cenv))

        (($ <call> src f args)
         (compile-call f args cenv))
        
        (($ <primcall> src prim args)
         (compile-primcall prim args cenv))
        
        (($ <seq> src head tail)
         (compile-seq head tail cenv))
        
        (($ <lambda> src meta body)
         (compile-lambda meta body cenv))

        (($ <let> src names vars inits body)
         (compile-let names vars inits body cenv))

        (($ <letrec> src in-order? names vars inits body)
         (compile-letrec in-order? names vars inits body cenv))))

    (let ((exp (if (primitive-expression? exp)
                   exp
                   (expand-macros exp toplevel-env))))
      ((compile exp 'compile-env) 'lexical-env))))
