;;; R6RS syntax-case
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

(library (rnrs syntax-case (6))
  (export syntax-case
          syntax
          identifier?
          free-identifier=?
          bound-identifier=?
          with-syntax
          quasisyntax
          unsyntax
          unsyntax-splicing
          make-variable-transformer
          syntax->datum
          datum->syntax
          generate-temporaries)
  (import (hoot syntax)))
