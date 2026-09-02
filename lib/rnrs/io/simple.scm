;;; R6RS simple I/O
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

(library (rnrs io simple (6))
  (export open-input-file
          open-output-file
          call-with-input-file
          call-with-output-file
          with-input-from-file
          with-output-to-file
          read
          read-char
          peek-char
          write
          display
          write-char
          newline
          close-input-port
          close-output-port)
  (import (hoot file)
          (hoot ports)
          (hoot read)
          (hoot write)))
