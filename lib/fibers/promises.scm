;;; Hoot implementation of Fibers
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

(define-module (fibers promises)
  #:use-module (fibers operations)
  #:export (await-promise-operation
            await))

(define (await-promise-operation promise)
  "Make an operation that will complete when @var{promise} is resolved.
Performing the operation produces one value: a thunk which when called
will either return the value or throw an exception."
  (define (try-fn) #f)
  (define (block-fn state resume)
    (promise.then
     promise
     (lambda (x)
       (when (op-state-complete! state)
         (resume (lambda () x))))
     (lambda (err)
       (when (op-state-complete! state)
         (resume (lambda ()
                   (raise-exception (make-promise-failure err)))))))
    (values))
  (make-base-operation #f try-fn block-fn))

(define (await promise)
  ((perform-operation (await-promise-operation promise))))
