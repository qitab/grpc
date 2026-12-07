;;; Copyright 2026 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

(in-package #:cl-grpc.test)

(defsuite root-suite ())

(defun run-all ()
  "Run all tests in root-suite."
  (clunit:run-suite 'root-suite :signal-condition-on-fail t))
