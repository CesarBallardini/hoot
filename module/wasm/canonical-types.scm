;;; WebAssembly VM
;;; Copyright (C) 2026 Igalia, S.L.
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
;;; Reference type canonicalization.
;;;
;;; Code:

(define-module (wasm canonical-types)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (wasm types)
  #:export (make-canonicalization
            current-canonicalization
            canonical-type-ref
            canonicalize-types!
            canonical-types
            canonical-type-ref
            canonical-mutable-i8-array-heap-type
            canonical-mutable-i16-array-heap-type))

(define-record-type <growable-array>
  (%make-growable-array length blocks)
  growable-array?
  (length growable-array-length set-growable-array-length!)
  (blocks growable-array-blocks))

(define (make-growable-array)
  (%make-growable-array 0 (list (make-vector 8 #f))))

(define (growable-array-ref array idx)
  (unless (< idx (growable-array-length array))
    (error "out of bounds" idx))
  (let lp ((blocks (growable-array-blocks array)) (idx idx))
    (match blocks
      ((block . blocks)
       (if (< idx (vector-length block))
           (vector-ref block idx)
           (lp blocks (- idx (vector-length block))))))))

(define (growable-array-push! array elt)
  (let ((length (growable-array-length array)))
    (let lp ((blocks (growable-array-blocks array)) (idx length))
      (match blocks
        ((block)
         (if (< idx (vector-length block))
             (vector-set! block idx elt)
             (lp (let ((tail (list (make-vector length #f))))
                   (set-cdr! blocks tail)
                   tail)
                 (- idx (vector-length block)))))
        ((block . blocks)
         (lp blocks (- idx (vector-length block))))))
    (set-growable-array-length! array (1+ length))
    length))

(define (growable-array->vector array)
  (let ((ret (make-vector (growable-array-length array) #f)))
    (let lp ((blocks (growable-array-blocks array)) (idx 0))
      (match blocks
        ((block)
         (vector-copy! ret idx block 0 (- (vector-length ret) idx))
         ret)
        ((block . blocks)
         (vector-copy! ret idx block)
         (lp blocks (+ idx (vector-length block))))))))

(define (roll type module-canonical-types)
  (define ntypes (growable-array-length module-canonical-types))
  (define (roll-heap-type type)
    (match type
      ;; Maybe it's something like 'extern.  Should error though if it's a
      ;; $name.
      ((? symbol?) type)
      ((? exact-integer?)
       ;; If the heap type is defined before this group, rewrite it to a
       ;; canonical type reference.  Otherwise make it negative, to
       ;; indicate that it's a recursive reference.
       (if (< type ntypes)
           (growable-array-ref module-canonical-types type)
           (- -1 (- type ntypes))))))

  (define (roll-value-type type)
    (match type
      ((? symbol?) type)
      (($ <ref-type> nullable? heap-type)
       (make-ref-type nullable? (roll-heap-type heap-type)))))

  (define (roll-base-type type)
    (match type
      (($ <func-sig> params results)
       (make-func-sig (map (match-lambda
                             (($ <param> id type)
                              (make-param #f (roll-value-type type))))
                           params)
                      (map roll-value-type results)))
      (($ <struct-type> fields)
       (make-struct-type
        (map (match-lambda
               (($ <field> id mutable? type)
                (make-field #f mutable? (roll-value-type type))))
             fields)))
      (($ <array-type> mutable? type)
       (make-array-type mutable? (roll-value-type type)))))

  (define (roll-sub-type type)
    (match type
      (($ <sub-type> final? supers type)
       (make-sub-type final?
                      (map roll-heap-type supers)
                      (roll-base-type type)))
      (_
       (roll-base-type type))))

  (roll-sub-type type))

;; Unrolling a type replaces relative recursive type indices with
;; canonical type references.
(define (unroll type canonical-group-start)
  (define (unroll-heap-type type)
    (match type
      ((? symbol?) type)
      ((? exact-integer? idx)
       (if (negative? idx)
           (+ canonical-group-start (- -1 idx))
           idx))))

  (define (unroll-value-type type)
    (match type
      ((? symbol?) type)
      (($ <ref-type> nullable? heap-type)
       (make-ref-type nullable? (unroll-heap-type heap-type)))))

  (define (unroll-base-type type)
    (match type
      (($ <func-sig> params results)
       (make-func-sig (map (match-lambda
                             (($ <param> _ type)
                              (make-param #f (unroll-value-type type))))
                           params)
                      (map unroll-value-type results)))
      (($ <struct-type> fields)
       (make-struct-type
        (map (match-lambda
               (($ <field> _ mutable? type)
                (make-field #f mutable? (unroll-value-type type))))
             fields)))
      (($ <array-type> mutable? type)
       (make-array-type mutable? (unroll-value-type type)))))

  (define (unroll-sub-type type)
    (match type
      (($ <sub-type> final? supers type)
       (make-sub-type final?
                      (map unroll-heap-type supers)
                      (unroll-base-type type)))
      (_ (unroll-base-type type))))

  (unroll-sub-type type))

(define (%canonicalize-types! canonical-groups canonical-types types)
  ;; Local type index -> canonical type index.
  (define module-canonical-types (make-growable-array))

  (define (intern-type! type)
    (growable-array-push! canonical-types type))

  (define (visit-group types)
    ;; Rolling up a type replaces indices outside of the type group
    ;; with a canonical type descriptor and indices inside of the
    ;; type group with relative indices.  This creates a new type
    ;; that can be equal? tested against a type from another module.

    ;; If a type group with identical structure has already been
    ;; canonicalized, return the cached type descriptors.  Otherwise,
    ;; generate new ones, cache them, and return them.
    (let ((rolled (map (lambda (type)
                         (roll type module-canonical-types))
                       types)))
      (cond
       ((hash-ref canonical-groups rolled)
        ;; Cache hit: Just copy 'em over.
        => (lambda (cached-group)
             (for-each
              (lambda (canonical-idx)
                (growable-array-push! module-canonical-types canonical-idx))
              cached-group)))
       ;; Cache miss: Generate and cache new descriptors.
       (else
        (let ((group-start (growable-array-length canonical-types)))
          (hash-set!
           canonical-groups
           rolled
           (map-in-order
            (lambda (rolled-type)
              (define canonical-idx
                (intern-type! (unroll rolled-type group-start)))
              (growable-array-push! module-canonical-types canonical-idx)
              canonical-idx)
            rolled)))))))

  ;; Visit all the type groups and canonicalize them.  A type that
  ;; is not in a recursive type group is treated as being in a group
  ;; of one.
  (for-each (lambda (group)
              (match group
                (($ <rec-group> (($ <type> id type) ...))
                 (visit-group type))
                (($ <type> id type)
                 (visit-group (list type)))))
            types)

  (growable-array->vector module-canonical-types))

(define-record-type <canonicalization>
  (%make-canonicalization groups types mutable-i8-array mutable-i16-array)
  canonicalization?
  (groups canonicalization-groups)
  (types canonicalization-types)
  ;; Well-known types follow.
  (mutable-i8-array %canonical-mutable-i8-array-heap-type)
  (mutable-i16-array %canonical-mutable-i16-array-heap-type))

(define (canonical-mutable-i8-array-heap-type canonicalization)
  (force (%canonical-mutable-i8-array-heap-type canonicalization)))

(define (canonical-mutable-i16-array-heap-type canonicalization)
  (force (%canonical-mutable-i16-array-heap-type canonicalization)))

(define (make-canonicalization)
  (let ((groups (make-hash-table))
        (types (make-growable-array)))
    (define (lazy-canonicalize! typ)
      (delay (match (%canonicalize-types! groups types (list typ))
               (#(ht) ht))))

    (%make-canonicalization groups types
                            (lazy-canonicalize!
                             (make-type #f (make-array-type #t 'i8)))
                            (lazy-canonicalize!
                             (make-type #f (make-array-type #t 'i16))))))

(define current-canonicalization
  (make-parameter (make-canonicalization)))

(define (canonical-types canonicalization)
  (growable-array->vector (canonicalization-types canonicalization)))

(define (canonical-type-ref canonicalization idx)
  (growable-array-ref (canonicalization-types canonicalization) idx))

(define (canonicalize-types! canonicalization types)
  "Canonicalize @var{types}, which should be a list of @code{<type>} or
@code{<rec-group>} terms, as from the @code{types} field of a
@code{<wasm>} object.

The types are added to @var{canonicalization}, which is a set of
canonical types shared across a number of wasm modules; if a term
already has a structurally compatible definition in the array,
canonicalizing it will replace it with a reference to the existing
canonicalized definition, and otherwise will add it to the
canonicalization.  Note that field, parameter, and heap type names are
ignored when canonicalizing types; a canonical type includes no names.

Return a vector mapping indexes into @var{types} (\"local type
indices\") to indexes into the canonicalization (\"canonical type
indices\").  Use @code{canonical-type-ref} to get the type object
corresponding to a canonical type index."
  (%canonicalize-types! (canonicalization-groups canonicalization)
                        (canonicalization-types canonicalization)
                        types))
