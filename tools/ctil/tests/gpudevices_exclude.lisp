;;;; gpudevices_exclude.lisp - verify --gpu-devices 0000:0000 yields 0 discovered GPU slots.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(let ((slots (%gpu-slots)))
  (when slots
    (error "expected 0 GPU slots with --gpu-devices 0000:0000, got ~D" (length slots)))
  (format t "slots=0~%"))
