;;;; mle.lisp - PS5 Prospero MLE syscall regression tests (raw SYSCALL 0F 05, ppoll validation, get_phys_page_size).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.orbis)

;; Pure MLE test (raw 0F 05 SYSCALL + Prospero kernel syscalls): stub out HLE thunk dispatch.
(defun hle-call (cpu index)
  (declare (type isa.x86:x86 cpu) (type u32 index) (ignore cpu index))
  nil)

(defconstant +tm+ #x00400000)

(defun t-out (label v)
  (declare (type u64 v))
  (host-write-string label) (host-write-string " ") (host-write-hex v 1) (host-newline))

(define-entry main "main" ()
  (stage-reset)
  (cpu-reset)
  ;; Raw x86-64 SYSCALL (0F 05); RET (C3)
  (mem-write 8 +tm+ #x0F)
  (mem-write 8 (+ +tm+ 1) #x05)
  (mem-write 8 (+ +tm+ 2) #xC3)
  ;; 705: get_phys_page_size -> 0x4000
  (setf (gpr 0) 705)
  (t-out "ps5_phys_page_size" (guest-call +tm+ 0 0 0 0))
  ;; 690: ppoll with invalid tv_nsec (>= 1e9) -> EINVAL (22 = 0x16), CF = 1
  (let ((ts (+ +tm+ #x100)) (pfd (+ +tm+ #x120)))
    (mem-write 32 pfd 1 :le) (mem-write 16 (+ pfd 4) 4 :le) (mem-write 16 (+ pfd 6) 0 :le)
    (mem-write 64 ts 0 :le) (mem-write 64 (+ ts 8) 1000000000 :le)
    (setf (gpr 0) 690)
    (t-out "ps5_ppoll_bad_ts_errno" (guest-call +tm+ pfd 1 ts 0))
    (t-out "ps5_ppoll_bad_ts_cf" (logand (isa.x86:x86-rflags *cpu*) 1))
    ;; Valid sub-ms timespec (500 us) on ready stdout -> returns 1, CF = 0
    (mem-write 64 ts 0 :le) (mem-write 64 (+ ts 8) 500000 :le)
    (setf (gpr 0) 690)
    (t-out "ps5_ppoll_subms_ready" (guest-call +tm+ pfd 1 ts 0))
    (t-out "ps5_ppoll_subms_cf" (logand (isa.x86:x86-rflags *cpu*) 1)))
  nil)
#-ctil (main)
