;;; Modules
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
;;; Run-time representation of module trees.
;;;
;;; Code:

(library (hoot modules)
  (export module?
          make-empty-module
          module-name
          module-export!
          module-import!
          module-variable
          module-local-variable
          module-bound?
          module-ref
          module-set!
          module-define!
          submodule-ref
          submodule-define!
          current-module)
  (import (hoot eq)
          (hoot errors)
          (hoot exceptions)
          (hoot hashtables)
          (hoot lists)
          (hoot pairs)
          (hoot records)
          (hoot symbols)
          (hoot syntax)
          (hoot syntax-objects)
          (hoot values)
          (ice-9 match)
          (only (hoot primitives)
                guile:syntax-module-bindings
                guile:syntax-module))

  (define-exception-type &binding-error &violation
    make-binding-error binding-error?
    (module binding-error-module)
    (name binding-error-name))
  (define-exception-type &undefined-variable &binding-error
    make-undefined-variable-error undefined-variable-error?)
  (define-exception-type &duplicate-definition &binding-error
    make-duplicate-definition-error duplicate-definition-error?)
  (define-exception-type &export-exists &binding-error
    make-export-exists-error export-exists-error?)
  (define-exception-type &immutable-import &binding-error
    make-immutable-import-error immutable-import-error?)

  (define-record-type <export>
    (make-export name src-name)
    export?
    (name export-name)
    (src-name export-src-name))

  (define-record-type <import>
    (make-import name src-module src-name)
    import?
    (name import-name)
    (src-module import-src-module)
    (src-name import-src-name))

  (define-record-type <module>
    (%make-module name exports imports defs submodules state)
    module?
    (name module-name)
    (exports module-exports)
    (imports module-imports)
    (defs module-defs)
    (submodules module-submodules)
    ;; A module can be in four states, represented by the following
    ;; symbols:
    ;;
    ;;  detached: The module is not referenced as a submodule of any
    ;;    parent module.  Any code that has a reference to the module
    ;;    object can add new definitions.
    ;;
    ;;  attached: The module is a submodule, but isn't yet open for
    ;;    definitions.
    ;;
    ;;  open: The module is not only attached, but it has formally been
    ;;    created and is accumulating definitions.
    ;;
    ;;  closed: The module is attached, complete, and does not accept
    ;;    any more definitions.
    (state module-state set-module-state!))

  (define* (make-module #:key
                        (name '())
                        (exports (make-eq-hashtable))
                        (imports (make-eq-hashtable))
                        (defs (make-eq-hashtable))
                        (submodules (make-eq-hashtable))
                        (state 'detached))
    (%make-module name exports imports defs submodules state))

  (define (valid-module-name? name)
    (match name
      (((? symbol?) ...) name)
      (_ #f)))

  (define* (make-empty-module #:optional (name '()))
    (check-type name valid-module-name? 'make-empty-module)
    (make-module #:name name))

  (define (module-variable mod name)
    (check-type mod module? 'module-variable)
    (check-type name symbol? 'module-variable)
    (or (hashtable-ref (module-defs mod) name)
        (match (hashtable-ref (module-imports mod) name)
          (#f #f)
          (($ <import> name src src-name)
           (module-variable src src-name)))))

  (define (module-local-variable mod name)
    (check-type mod module? 'module-local-variable)
    (check-type name symbol? 'module-local-variable)
    (hashtable-ref (module-defs mod) name))

  (define (module-bound? mod name)
    (check-type mod module? 'module-bound?)
    (check-type name symbol? 'module-bound?)
    (and (or (hashtable-ref (module-imports mod) name)
             (hashtable-ref (module-defs mod) name))
         #t))

  (define (module-attached? mod)
    (match (module-state mod)
      ('detached #f)
      ((or 'attached 'open 'closed) #t)))

  (define (module-accepts-definitions? mod)
    (match (module-state mod)
      ((or 'detached 'open) #t)
      ((or 'attached 'closed) #f)))

  (define* (module-export! mod name #:optional (src-name name))
    (check-type mod module? 'module-export!)
    (check-type mod module-accepts-definitions? 'module-export!)
    (check-type name symbol? 'module-export!)
    (check-type src-name symbol? 'module-export!)
    ;; Don't assert the name is bound, so as to allow for forward
    ;; declaration of exports.
    (when (hashtable-ref (module-exports mod) name)
      (raise (make-export-exists-error mod name)))
    (hashtable-set! (module-exports mod) name
                    (make-export name src-name))
    (values))

  (define* (module-import! dst src name #:optional (src-name name))
    ;; Does not check that the module tree is topologically sorted.
    (check-type dst module? 'module-import!)
    (check-type dst module-accepts-definitions? 'module-import!)
    (check-type src module? 'module-import!)
    (check-type name symbol? 'module-import!)
    (check-type src-name symbol? 'module-import!)
    (unless (module-bound? src src-name)
      (raise (make-undefined-variable-error src src-name)))
    (when (module-bound? dst name)
      (raise (make-duplicate-definition-error dst name)))
    (hashtable-set! (module-imports dst) name (make-import name src src-name))
    (module-variable src src-name))

  (define* (module-define! mod name value)
    (check-type mod module? 'module-define!)
    (check-type mod module-accepts-definitions? 'module-define!)
    (check-type name symbol? 'module-define!)
    (when (module-bound? mod name)
      (raise (make-duplicate-definition-error mod name)))
    (let ((var (case-lambda
                (() value)
                ((new-value) (set! value new-value)))))
      (hashtable-set! (module-defs mod) name var)
      var))

  (define (module-set! mod name value)
    (check-type mod module? 'module-set!)
    (check-type name symbol? 'module-set!)
    (let ((var (module-local-variable mod name)))
      (unless var
        (raise (if (hashtable-ref (module-imports mod) name)
                   (make-immutable-import-error mod name)
                   (make-undefined-variable-error mod name))))
      (var value)))

  (define (module-ref mod name)
    (check-type mod module? 'module-ref)
    (check-type name symbol? 'module-ref)
    (let ((var (module-variable mod name)))
      (unless var
        (raise (make-undefined-variable-error mod name)))
      (var)))

  (define (submodule-ref mod name)
    (match name
      (()
       (match (module-state mod)
         ('attached #f)
         ((or 'detached 'open 'closed) mod)))
      ((name . name*)
       (match (hashtable-ref (module-submodules mod) name)
         (#f #f)
         (mod (submodule-ref mod name*))))))

  (define* (submodule-define! mod name)
    (match name
      (()
       (match (module-state mod)
         ('detached mod)
         ('attached (set-module-state! mod 'open) mod)
         ((or 'open 'closed)
          (raise (make-exception
                 (make-assertion-violation)
                 (make-exception-with-message "Module already registered")
                 (make-exception-with-irritants (list mod)))))))
      ((name . name*)
       (submodule-define!
        (or (hashtable-ref (module-submodules mod) name)
            (let ((sub (make-module #:name (append (module-name mod) (list name))
                                    #:state 'attached)))
              (hashtable-set! (module-submodules mod) name sub)
              sub))
        name*))))

  (define-syntax current-module
    (lambda (stx)
      (syntax-case stx ()
        ((current-module)
         #'(current-module current-module))
        ((_ id)
         (call-with-values (lambda () (guile:syntax-module-bindings #'id))
           (lambda (local imported)
             (with-syntax (((lname ...) local)
                           ((iname ...) imported)
                           ((_ modname ...) (datum->syntax
                                             #'id
                                             (guile:syntax-module #'id))))
               #`(let ((bindings (make-eq-hashtable)))
                   (hashtable-set! bindings 'lname
                                   (case-lambda
                                    (() lname)
                                    ((v) (set! lname v))))
                   ...
                   (hashtable-set! bindings 'iname
                                   (case-lambda
                                    (() iname)
                                    ((v) (raise (make-immutable-import-error #f 'iname)))))
                   ...
                   (make-module #:name '(modname ...)
                                #:defs bindings))))))))))
