;;;; model_x.lisp - M32RX model (dual accumulator, 128 instructions, no M32R2 divb/remb) checks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.m32r)

(let ((n (length (isa-insn-list 'm32r))))
  (unless (= n 126)
    (error "m32rx expected 126 instructions, got ~D" n))
  (dolist (present '(machi-a rac-dsi sadd divh satb sath sat pcmpbz sc snc bcl8 bncl8))
    (unless (find present (isa-insn-list 'm32r) :key #'insn-name)
      (error "m32rx missing ~A" present)))
  (dolist (absent '(machi rac divb divub divuh remh remuh remb remub))
    (when (find absent (isa-insn-list 'm32r) :key #'insn-name)
      (error "m32rx should not define ~A" absent)))
  (format t "m32rx ~D insns OK~%" n))
