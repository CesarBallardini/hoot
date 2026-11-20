;;; WebAssembly binary parser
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

;;; Commentary:
;;;
;;; Parser for WebAssembly binary format
;;;
;;; Code:

(use-modules (wasm assemble)
             (wasm lower)
             (wasm wat)
             (wasm parse)
             (ice-9 binary-ports)
             (srfi srfi-64)
             (test utils))

(define (scope-file file-name)
  (in-vicinity (getenv "HOOT_TEST_DATA_DIR") file-name))

(test-begin "test-wasm-assembler")

(define-syntax-rule (test-wat->wasm expected wat)
  (begin
    (test-equal expected (assemble-wasm (lower-wasm (wat->wasm 'wat))))
    (test-equal expected
                (assemble-wasm (call-with-input-bytevector expected parse-wasm)))))

(define-syntax-rule (test-wat->wasm/emit-names expected wat)
  (begin
    (test-equal expected (assemble-wasm (lower-wasm (wat->wasm 'wat) #:emit-names? #t)))
    (test-equal expected
                (assemble-wasm (call-with-input-bytevector expected parse-wasm)))))

(test-wat->wasm
 #vu8(0 97 115 109 1 0 0 0 1 5 1 96 0 1 127 3 2 1 0 10 6 1 4 0 65 42 11)
 (module
  (func (param) (result i32)
        (i32.const 42))))

(define-syntax-rule (test-assembles-equally wat1 wat2)
  (test-equal (assemble-wasm (lower-wasm (wat->wasm 'wat1)))
              (assemble-wasm (lower-wasm (wat->wasm 'wat2)))))

(test-assembles-equally
 (module
  (func (param) (result i32) (i32.const #xffffffff)))
 (module
  (func (param) (result i32) (i32.const -1))))

(test-assembles-equally
 (module
  (func (param) (result i64) (i64.const #xffffffffffffffff)))
 (module
  (func (param) (result i64) (i64.const -1))))

(define basic-types.wasm
  (call-with-input-file (scope-file "basic-types.wasm") get-bytevector-all))
(define basic-types/1
  (call-with-input-bytevector basic-types.wasm parse-wasm))
(define basic-types.wasm/2
  (assemble-wasm basic-types/1))
(define basic-types/2
  (call-with-input-bytevector basic-types.wasm/2 parse-wasm))
(define basic-types.wasm/3
  (assemble-wasm basic-types/2))

;; For wasm files like basic-types.wasm that are produced by external
;; tools, we don't aim for byte-for-byte parsing and re-serialization,
;; notably because binaryen emits deprecated GC opcodes which we rewrite
;; to the updated ones.  But if we parse a file that we generate and
;; then re-serialize it, they should be the same.
(test-equal "basic types reassembly"
            basic-types.wasm/2 basic-types.wasm/3)

;; Test type resolution for functions with similar signatures
(test-wat->wasm
 #vu8(0 97 115 109 1 0 0 0 1 6 1 96 1 127 1 127 3 3 2 0 0 10 11 2 4 0 32
        0 11 4 0 32 0 11)
 (module
  (func $a (param $x i32) (result i32)
        (local.get $x))
  (func $b (param $y i32) (result i32)
        (local.get $y))))

(test-wat->wasm
 #vu8(0 97 115 109 1 0 0 0 1 5 1 96 0 1 127 3 2 1 0 10 35 1 33 0
        65 2 251 28 251 20 109
        65 2 251 28 251 20 109
        65 2 251 28 251 21 109
        65 2 251 28 251 21 109
        106 106 106 11)
 (module
  (func $a (result i32)
        (ref.test (ref eq) (ref.i31 (i32.const 2)))
        (ref.test eq (ref.i31 (i32.const 2)))
        (ref.test (ref null eq) (ref.i31 (i32.const 2)))
        (ref.test null eq (ref.i31 (i32.const 2)))
        (i32.add)
        (i32.add)
        (i32.add))))

;; Test vector instructions
(test-wat->wasm
 #vu8(0 97 115 109 1 0 0 0 1 5 1 96 0 1 123 3 2 1 0 10 8 1 6 0 65 23 253
        15 11)
 (module (func (result v128) (i8x16.splat (i32.const 23)))))

(test-wat->wasm
 #vu8(0 97 115 109 1 0 0 0 1 5 1 96 0 1 123 3 2 1 0 10 8 1 6 0 65 23 253
        16 11)
 (module (func (result v128) (i16x8.splat (i32.const 23)))))

(test-wat->wasm
 #vu8(0 97 115 109 1 0 0 0 1 5 1 96 0 1 123 3 2 1 0 10 8 1 6 0 65 23 253
        17 11)
 (module (func (result v128) (i32x4.splat (i32.const 23)))))

(test-wat->wasm
 #vu8(0 97 115 109 1 0 0 0 1 5 1 96 0 1 123 3 2 1 0 10 8 1 6 0 66 23 253
        18 11)
 (module (func (result v128) (i64x2.splat (i64.const 23)))))

(test-wat->wasm
 #vu8(0 97 115 109 1 0 0 0 1 5 1 96 0 1 123 3 2 1 0 10 11 1 9 0 67 208
        15 73 64 253 19 11)
 (module (func (result v128) (f32x4.splat (f32.const 3.14159)))))

(test-wat->wasm
 #vu8(0 97 115 109 1 0 0 0 1 5 1 96 0 1 123 3 2 1 0 10 15 1 13 0 68 110
        134 27 240 249 33 9 64 253 20 11)
 (module (func (result v128) (f64x2.splat (f64.const 3.14159)))))

(test-wat->wasm
 #vu8(0 97 115 109 1 0 0 0 1 4 1 96 0 0 3 2 1 0 4 4 1 112 0 0
        10 7 1 5 0 17 0 0 11)
 (module
  (table $foo 0 funcref)
  (func $f (call_indirect $foo))))

(test-wat->wasm
 #vu8(0 97 115 109 1 0 0 0 1 4 1 96 0 0 3 2 1 0 4 4 1 112 0 0
        10 9 1 7 0 65 0 17 0 0 11)
(module
  (table $foo 0 funcref)
  (func $f (call_indirect $foo (i32.const 0)))))

(test-wat->wasm
 #vu8(0 97 115 109 1 0 0 0 1 8 2 96 0 0 96 1 127 0 3 2 1 0 4 4 1 112 0 0
        10 11 1 9 0 65 42 65 0 17 1 0 11)
 (module
  (table $foo 0 funcref)
  (func $f (call_indirect $foo (param i32) (i32.const 42) (i32.const 0)))))

(test-wat->wasm
 #vu8(0 97 115 109 1 0 0 0 1 4 1 94 127 0)
 (module (type $foo (array i32))))

(test-wat->wasm
 #vu8(0 97 115 109 1 0 0 0 1 4 1 94 127 1)
 (module (type $foo (array (mut i32)))))

(test-wat->wasm
 #vu8(0 97 115 109 1 0 0 0 1 7 1 95 2 127 0 127 0)
 (module (type $foo (struct (field $foo i32) (field $bar i32)))))

(test-wat->wasm
 #vu8(0 97 115 109 1 0 0 0 1 7 1 95 2 127 1 127 0)
 (module (type $foo (struct (field $a (mut i32)) (field $b i32)))))

(test-wat->wasm
 #vu8(0 97 115 109 1 0 0 0 1 7 1 95 2 127 0 127 1)
 (module (type $foo (struct (field $a i32) (field $b (mut i32))))))

(test-wat->wasm
 #vu8(0 97 115 109 1 0 0 0 1 7 1 95 2 127 1 127 1)
 (module (type $foo (struct (field $a (mut i32)) (field $b (mut i32))))))

(test-wat->wasm
 #vu8(0 97 115 109 1 0 0 0 1 7 1 78 1 95 1 127 1)
 (module
  (rec
   (type $heap-object
         (struct (field $hash (mut i32)))))))

(test-wat->wasm
 #vu8(0 97 115 109 1 0 0 0 1 17 1 78 2 95 1 127 1 80 1 0 95 2 127 1
        100 111 0)
 (module
  (rec
   (type $heap-object
         (struct (field $hash (mut i32))))
   (type $extern-ref
         (sub $heap-object
              (struct
               (field $hash (mut i32))
               (field $val (ref extern))))))))

(test-wat->wasm
 #vu8(0 97 115 109 1 0 0 0 1 33 1 78 3 95 1 127 1 80 1 0 95 3 127 1
        100 109 1 100 109 1 80 1 1 95 3 127 1 100 109 1 100 109 1)
 (module
  (rec
   (type $heap-object
         (struct (field $hash (mut i32))))
   (type $pair
         (sub $heap-object
              (struct
               (field $hash (mut i32))
               (field $car (mut (ref eq)))
               (field $cdr (mut (ref eq))))))
   (type $mutable-pair
         (sub $pair
              (struct
               (field $hash (mut i32))
               (field $car (mut (ref eq)))
               (field $cdr (mut (ref eq)))))))))

(test-wat->wasm
 #vu8(0 97 115 109 1 0 0 0 1 4 1 96 0 0 3 2 1 0 10 9 1 7 0 65 0 14 0 0 11)
 (module (func (i32.const 0) (br_table 0))))

(test-wat->wasm
 #vu8(0 97 115 109 1 0 0 0 1 5 1 96 1 127 0 3 2 1 0 10 20 1 18 0 2 64 2
        64 2 64 32 0 14 2 2 1 0 11 11 11 11)
 (module
  (func (param $i i32)
    (block $l1
      (block $l2
        (block $l3
          (br_table $l1 $l2 $l3 (local.get $i))))))))

(test-wat->wasm
 #vu8(0 97 115 109 1 0 0 0 1 5 1 96 0 1 127 3 2 1 0 10 14 1 12 0 65 0 4
        127 65 1 5 65 2 11 11)
 (module
  (func (result i32)
        (if i32
            (i32.const 0)
            (then (i32.const 1))
            (else (i32.const 2))))))

;; Regression test for br_on_cast parsing.
(test-wat->wasm
 #vu8(0 97 115 109 1 0 0 0 1 7 1 96 1 100 109 1 127 3 2 1 0 10 23 1 21 0 2
        100 108 32 0 251 24 0 0 109 108 26 65 0 15 11 26 65 1 11)
 (module
  (func $immediate? (param $x (ref eq)) (result i32)
        (block $i31 (ref i31)
               (local.get $x)
               (br_on_cast $i31 (ref eq) (ref i31))
               (drop)
               (i32.const 0)
               (return))
        (drop)
        (i32.const 1))))

(test-wat->wasm
 #vu8(0 97 115 109 1 0 0 0 1 13 2 96 1 99 109 1 127 96 0 2 127 100 109 3 2 1 0
        10 29 1 27 0 2 127 65 1 32 0 213 0 26 11 26 2 1 65 1 32 0 214 0 65 42
        251 28 11 26 11)
 (module
  (func $f (param $x (ref null eq)) (result i32)
        (block $i32 (result i32)
               (i32.const 1)
               (local.get $x)
               (br_on_null $i32)
               (drop))
        (drop)
        (block $i31 (result i32 (ref eq))
               (i32.const 1)
               (local.get $x)
               (br_on_non_null $i31)
               (ref.i31 (i32.const 42)))
        (drop))))

;; Test exceptions
(test-wat->wasm
 #vu8(0 97 115 109 1 0 0 0 1 4 1 96 0 0 13 3 1 0 0)
 (module (tag $foo)))

(test-wat->wasm
 #vu8(0 97 115 109 1 0 0 0 1 4 1 96 0 0 2 13 1 4 116 97 103 115 3 102 111 111 4 0 0)
 (module (tag $foo (import "tags" "foo"))))

(test-wat->wasm
 #vu8(0 97 115 109 1 0 0 0 1 4 1 96 0 0 13 3 1 0 0 7 7 1 3 102 111 111 4 0)
 (module (tag $foo (export "foo"))))

(test-wat->wasm
 #vu8(0 97 115 109 1 0 0 0 1 4 1 96 0 0 13 3 1 0 0 7 7 1 3 102 111 111 4 0)
 (module (export "foo" (tag $foo))
         (tag $foo)))

(test-wat->wasm
 #vu8(0 97 115 109 1 0 0 0 1 8 2 96 0 0 96 0 1 127 3 2 1 1 13 5 2 0 0 0 0 10
        24 1 22 0 2 127 2 64 31 127 2 0 1 0 2 1 8 0 11 11 0 11 65 42 11)
 (module
  (tag $foo)
  (tag $bar)
  (func (result i32)
        (block $handle-all (result i32)
               (block $handle-bar
                      (try_table
                       (result i32)
                       (catch $bar $handle-bar)
                       (catch_all $handle-all)
                       (throw $foo)))
               (unreachable))
        (i32.const 42))))

(test-wat->wasm
 #vu8(0 97 115 109 1 0 0 0 1 9 2 96 1 127 0 96 0 1 127 3 2 1 1 13 3 1 0 0 10
        33 1 31 0 2 127 31 127 1 0 0 0 2 100 105 31 64 1 3 0 65 197 0 8 0 11 11 10 11 11
        65 42 106 11)
 (module
  (tag $foo (param i32))
  (func (result i32)
        (block $outer (result i32)
               (try_table (result i32)
                          (catch $foo $outer)
                          (block $inner (result (ref exn))
                                 (try_table (catch_all_ref $inner)
                                            (i32.const 69)
                                            (throw $foo)))
                          (throw_ref)))
        (i32.const 42)
        (i32.add))))

(test-wat->wasm
 #vu8(0 97 115 109 1 0 0 0 1 8 2 96 0 0 96 0 1 127 3 2 1 1 13 3 1 0 0 10
        30 1 28 0 2 64 31 64 1 0 0 0 2 100 105 31 64 1 1 0 0 8 0 11 11 10 11 11
        65 42 11)
 (module
  (tag $foo)
  (func (result i32)
        (block
         $l1
         (try_table
          (catch $foo $l1)
          (block
           $l2 (result (ref exn))
           (try_table
            (catch_ref $foo $l2)
            (throw $foo)))
          (throw_ref)))
        (i32.const 42))))

;; Test name section
(test-wat->wasm/emit-names
 #vu8(0 97 115 109 1 0 0 0 1 6 1 96 1 127 1 127 3 2 1 0 10 7 1 5 0 32 0 106 11
        0 29 4 110 97 109 101 0 5 4 116 101 115 116 1 7 1 0 4 97 100 100 49 2
        6 1 0 1 0 1 120)
 (module $test
         (func $add1 (param $x i32) (result i32)
               (i32.add (local.get $x)))))

(test-wat->wasm
 #vu8(0 97 115 109 1 0 0 0 1 7 1 96 1 127 2 127 127 3 2 1 0 10 22 1 20 0
        32 0 65 42 65 197 0 28 1 127
        32 0 65 42 65 228 0 27
        11)
 (module $test
         (func $add1 (param $x i32) (result i32 i32)
               (select (result i32) (local.get $x) (i32.const 42) (i32.const 69))
               (select (local.get $x) (i32.const 42) (i32.const 100)))))

(test-end* "test-wasm-assembler")
