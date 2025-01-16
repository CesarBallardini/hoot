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
  (export eval)
  (import (hoot apply)
          (hoot eq)
          (hoot errors)
          (hoot exceptions)
          (hoot lists)
          (hoot modules)
          (hoot not)
          (hoot pairs)
          (hoot primitive-eval)
          (hoot symbols)
          (hoot syntax)
          (hoot tree-il)
          (hoot values)
          (hoot vectors)
          (ice-9 match)
          (only (hoot assoc) assq-ref)
          (only (hoot numbers) 1+ exact-integer?))

  (define (expand-syntax exp toplevel-env)
    ;; Temporary placeholder expander, while we manage to get psyntax
    ;; wired in.
    (define top-mod (module-name toplevel-env))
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
             (_ (make-toplevel-set #f top-mod name val)))))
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
           (make-toplevel-define #f top-mod name
                                 (expand-lambda `(lambda ,formals . ,body)
                                                env)))
          ((_ (? symbol? name) val)
           (make-toplevel-define #f top-mod name (expand val env)))))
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
           (_ (make-toplevel-ref #f top-mod name))))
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
                       (expand name env)
                       (map (lambda (exp) (expand exp env)) arg)))))
        ((op arg ...)
         (make-call #f
                    (expand op env)
                    (map (lambda (exp) (expand exp env)) arg)))
        ((_ . _) (raise-syntax-error exp))
        (x (make-const #f x))))

    (expand exp '()))

  (define* (eval exp toplevel-env)
    (check-type toplevel-env module? 'eval)
    (primitive-eval (expand-syntax exp toplevel-env) toplevel-env)))
