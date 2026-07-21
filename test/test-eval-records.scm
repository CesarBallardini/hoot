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

(use-modules (srfi srfi-64)
             (test utils))

(test-begin "test-eval-records")

(with-imports
 ((hoot tree-il)
  (hoot eval)
  (hoot environments)
  (hoot modules)
  (hoot pairs)
  (hoot user)
  ;; FIXME: error-handling and exceptions needed to
  ;; initialize $make-match-error, $raise-exception et al.
  (hoot error-handling)
  (hoot exceptions)
  (hoot syntax))

 ;; Test struct primitives.
 (with-feature-options (runtime-modules)
   (test-call "138"
              (lambda (exps)
                (let lp ((exps exps) (prev #f))
                  (if (null? exps)
                      prev
                      (lp (cdr exps) (eval (car exps) (interaction-environment))))))
              '((use-modules (srfi srfi-9))
                (define-record-type <box>
                  (make-box val)
                  box?
                  (val box-ref box-set!))
                (define box (make-box 42))
                (box-set! box 138)
                (box-ref box)))))

(test-end* "test-eval-records")
