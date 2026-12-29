;;;; abi.lisp - the calling conventions of s390x, s390 and XPLINK-64: registers, DWARF numbers, the example call.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Expected values from [S390XABI] tables 1.3 and 1.15 and its parameter-passing example (table 1.5), and [ZOSLINK]
;;;; chapter 22.

(in-package :isa.s390)

(defvar *abi-fails* 0)
(defun same (name got want)
  (unless (equal got want) (incf *abi-fails*) (format t "FAIL ~A: got ~S want ~S~%" name got want)))

(same "sp" (core::abi-reg-dwarf 's390x-sysv "R15") 15)
(same "dwarf" (mapcar (lambda (r) (core::abi-reg-dwarf 's390x-sysv r)) '("F0" "F2" "F6" "F1" "F7" "F8" "F14" "F9" "F15" "CR0" "A0" "A15" "PSWM" "PSWA"))
      '(16 17 19 20 23 24 27 28 31 32 48 63 64 65))
(same "dwarf-v" (mapcar (lambda (r) (core::abi-reg-dwarf 's390x-sysv r)) '("V16" "V22" "V17" "V23" "V24" "V30" "V25" "V31"))
      '(68 71 72 75 76 79 80 83))
;; F8-F15's bits of the state's FPRs, F4 and F6 on 31 bits; XPLINK's V16-V23 too
(defun saved (abi) (mapcar #'cdr (core::abi-callee-saved-slots abi (quote s390))))
(same "saved" (mapcar (lambda (a) (length (saved a))) '(s390x-sysv s390-sysv s390-zos)) '(8 2 16))
(same "saved-31" (saved 's390-sysv) '((0 64) (0 64)))
;; x = func (i, j, g, k, l, ll, f, h, m): int, int, double, int, int, long long, double, double, int
(defparameter *call* '((i :u32) (j :u32) (g :f64) (k :u32) (l :u32) (ll :u64) (f :f64) (h :f64) (m :u32)))
(same "call-64" (core::hook-layout 's390x-sysv *call*) '((:r 0) (:r 1) (:f 0) (:r 2) (:r 3) (:r 4) (:f 1) (:f 2) (:stack 0)))
(same "call-31" (core::hook-layout 's390-sysv *call*) '((:r 0) (:r 1) (:f 0) (:r 2) (:r 3) (:stack 0) (:f 1) (:stack 8) (:stack 16)))
(same "result-31" (core::hook-ret-place 's390-sysv :u64) '(:rr 0))
(when (> *abi-fails* 0) (error "s390_abi: ~D checks failed" *abi-fails*))
(format t "PASS s390_abi~%")
