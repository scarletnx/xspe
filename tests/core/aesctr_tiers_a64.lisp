;;;; aesctr_tiers_a64.lisp - aesctr_tiers.lisp's question of an A64 kit: armv8-a promises no AES.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defun aes-say-a64-table (label)
  (let ((text (with-output-to-string (*standard-output*) (aes-ctr-emit-generated))))
    (flet ((value (name)
             (let* ((head (format nil "(setf (symbol-value '~A) " name))
                    (at (search head text)))
               (and at (parse-integer text :start (+ at (length head)) :junk-allowed t)))))
      (format t "~A: kind ~D tiers ~D static ~D req ~D~%" label (value "*aes-ctr-hw-kind*")
              (value "*aes-ctr-hw-tiers*") (value "*aes-ctr-hw-static*") (value "*aes-ctr-hw-req*")))))

(in-package :isa.a64)

(defmodel host :family a64 :isa a64 :role :host :vendor "test" :features ())
(core::aes-say-a64-table "armv8-a")
(defmodel host :family a64 :isa a64 :role :host :vendor "test" :features (:aes :pmull))
(core::aes-say-a64-table "armv8-a+aes")
