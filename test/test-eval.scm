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

(use-modules (srfi srfi-64)
             (test utils))

(test-begin "test-eval")

(with-imports
 ((hoot tree-il)
  (hoot eval)
  ;; FIXME: error-handling and exceptions needed to
  ;; initialize $make-match-error, $raise-exception et al.
  (hoot error-handling)
  (hoot exceptions)
  (hoot syntax))

 ;; FIXME: Can't create Tree-IL in one module and eval it in
 ;; another, because of record generativity.
 (test-call "42"
            (lambda ()
              (eval (make-const #f 42) (make-empty-environment))))
 (test-call "42"
            (lambda ()
              (eval '(let ((x 42)) x) (make-empty-environment)))))

(test-end* "test-eval")
