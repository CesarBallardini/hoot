;;; Copyright (C) 2024, 2025 Igalia, S.L.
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
;;; Tests for the expander.
;;;
;;; Code:

(use-modules (hoot compile)
             (hoot reflect)
             (srfi srfi-64)
             (test utils))

(test-begin "test-expander")

(with-additional-imports ((only (hoot syntax) define-syntax-rule))
  (test-compilation (begin
                      (define-syntax-rule (define-42 x) (define x 42))
                      (define-42 y)
                      y)
                    "42"))

(test-compilation (begin
                    (define-record-type <samp>
                      (make-samp x)
                      samp?
                      (x samp-x))
                    (samp-x (make-samp 42)))
                  "42")

(test-end* "test-expander")
