;;; Copyright (C) 2023, 2024, 2025 Igalia, S.L.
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
;;; String tests.
;;;
;;; Code:

(use-modules (srfi srfi-64)
             (wasm wat)
             (wasm link)
             (test utils))

(test-begin "test-link")

(let ((mod (wat->wasm
            '((func $f (result i32) (global.get $a))
              (func $g (result i32) (global.get $b)))))
      (stdlib (wat->wasm
               '((global $a i32 (i32.const 0))
                 (global $b i32 (global.get $a))))))
  (test-equal '(module
                (global $a i32 (i32.const 0))
                (global $b i32 (global.get $a))
                (func $f (result i32) (global.get $a))
                (func $g (result i32) (global.get $b)))
              (wasm->wat (add-stdlib mod stdlib))))

(test-end* "test-link")
