;;; Copyright (C) 2024 Vivianne Langdon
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
;;; Weak vector tests.
;;;
;;; Code:

(use-modules (srfi srfi-64)
             (test utils))

(test-begin "test-weak-vectors")

(with-additional-imports
    ((hoot weak-vectors))

  (test-call "4" (lambda () (weak-vector-length (make-weak-vector 4))))

  ;; TODO the output is just #<struct> for some reason
  (test-call "#<weak-vector foo bar baz>" (lambda () (weak-vector 'foo 'bar 'baz)))

  (test-call "#<weak-vector #<unspecified> #<unspecified>>" (lambda () (make-weak-vector 2)))

  ;; TODO Numbers don't work
  (test-call "#<weak-vector 42 42 42>" (lambda () (make-weak-vector 3 42)))

  (test-call "#<weak-vector foo bar foo>"
             (lambda ()
               (let ((wv (make-weak-vector 3 'foo)))
                 (set-weak-vector! wv 1 'bar)
                 wv)))

  ;; Numbers don't work
  (test-call "42"
             (lambda ()
               (let ((wv (list->weak-vector '(24 42 56))))
                 (weak-vector-ref wv 1)))))

(test-end* "test-weak-vectors")
