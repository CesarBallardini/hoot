;;; R6RS compatibility layer for R5RS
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

(library (rnrs r5rs (6))
  (export exact->inexact
          inexact->exact
          quotient
          remainder
          modulo
          delay
          force
          null-environment
          scheme-report-environment)
  (import (hoot environments)
          (hoot eq)
          (hoot errors)
          (hoot syntax)
          (rename (hoot numbers)
                  (exact inexact->exact)
                  (inexact exact->inexact))
          (scheme lazy))

  (define (check-version n)
    (unless (eq? n 5)
      (error "invalid Scheme report version" n)))

  ;; TODO: Populate environments with appropriate modules.
  (define (null-environment n)
    (check-version n)
    (environment))

  (define (scheme-report-environment n)
    (check-version n)
    (environment)))
