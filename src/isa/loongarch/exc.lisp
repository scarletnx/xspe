;;;; exc.lisp - exceptions of a system build: entry, return, interrupts, and one step of the CPU.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [LAREF] Vol. 1 ch. 6. The order of the entry's effects, and BCE's BADV (the
;;;; instruction's address), are [QEMU] target/loongarch/tcg/tcg_cpu.c
;;;; loongarch_cpu_do_interrupt's. A body or a function of mmu.lisp sets
;;;; LOONGARCH-EXC; LA-STEP then takes it with LA-ENTER. Instructions raise
;;;; exceptions before they change anything, so ERA is the instruction's address.

(in-package :isa.loongarch)

(defun la-exc-code (exc)
  "Ecode, and EsubCode << 6, of EXC ([LAREF] table 7-8)"
  (declare (type (unsigned-byte 32) exc))
  (case exc
    (#.+exc-int+ 0) (#.+exc-pil+ 1) (#.+exc-pis+ 2) (#.+exc-pif+ 3) (#.+exc-pme+ 4) (#.+exc-pnr+ 5)
    (#.+exc-pnx+ 6) (#.+exc-ppi+ 7) (#.+exc-adef+ 8) (#.+exc-adem+ #x48) (#.+exc-ale+ 9) (#.+exc-bce+ 10)
    (#.+exc-syscall+ 11) (#.+exc-break+ 12) (#.+exc-ipe+ 14) (#.+exc-fpd+ 15) (#.+exc-sxd+ 16)
    (#.+exc-asxd+ 17) (#.+exc-fpe+ 18) (#.+exc-btd+ 20)
    (t 13)))                                          ; INE

(defun la-irq-pending (cpu)
  "the interrupts that ECFG.LIE lets through, as ESTAT.IS has them"
  (declare (type loongarch cpu))
  (logand (la-csr estat) (la-csr ecfg) #x7FFF))

(defun la-irq-p (cpu)
  "true when the CPU takes an interrupt before the next instruction"
  (declare (type loongarch cpu))
  (and (/= (la-irq-pending cpu) 0)
       (/= (logand (la-csr crmd) 4) 0)                ; IE
       (= (logand (la-csr dbg) 1) 0)))

(defun la-enter-debug (cpu)
  "DBCL: debug state at EENTRY + 480h, DERA the instruction ([LAREF] 7.7; the vector is [QEMU]'s)"
  (declare (type loongarch cpu))
  (setf (la-csr dbg) (logior (logand (la-csr dbg) #xFFFFFFFFFFC0FFFF) #xC0201)
        (la-csr dera) (loongarch-pc cpu)
        (loongarch-pc cpu) (wrap 64 (+ (la-csr eentry) #x480)))
  nil)

(defun la-enter (cpu exc)
  "exception EXC taken at LOONGARCH-PC, which becomes the handler's address ([LAREF] 6.2.3, 6.2.4)"
  (declare (type loongarch cpu) (type (unsigned-byte 32) exc))
  (setf (loongarch-exc cpu) +exc-none+)
  (when (= exc +exc-dbcl+) (return-from la-enter (la-enter-debug cpu)))
  (when (= exc +exc-bce+) (setf (la-csr badv) (loongarch-pc cpu)))
  (unless (or (= exc +exc-int+) (= exc +exc-pif+) (= exc +exc-pnx+) (= exc +exc-adef+))
    (setf (la-csr badi) (loongarch-insn cpu)))
  (let* ((pc (loongarch-pc cpu)) (code (la-exc-code exc)) (mode (logand (la-csr crmd) 7))
         (vs (la-csr-bits ecfg 16 3))
         (size (if (= vs 0) 0 (ash 4 vs))))           ; 2^VS instructions a vector, one entry for all with VS = 0
    (declare (type (unsigned-byte 64) pc mode vs size) (type (unsigned-byte 32) code))
    (cond ((la-in-refill)
           ;; the refill, and whatever goes wrong inside it: its own registers and direct address mode
           (setf (la-csr tlbrprmd) (logior (logand (la-csr tlbrprmd) #xFFFFFFFFFFFFFFF8) mode)
                 (la-csr tlbrera) (logior (logand pc #xFFFFFFFFFFFFFFFC) (logand (la-csr tlbrera) 3))
                 (la-csr crmd) (logior (logand (la-csr crmd) #xFFFFFFFFFFFFFFE0) 8)
                 (loongarch-pc cpu) (if (= exc +exc-int+)
                                        (la-int-vector cpu size)
                                        (la-csr tlbrentry))))
          (t (set-la-csr-bits estat 16 15 code)
             (setf (la-csr prmd) (logior (logand (la-csr prmd) #xFFFFFFFFFFFFFFF8) mode)
                   (la-csr era) pc
                   (la-csr crmd) (logand (la-csr crmd) #xFFFFFFFFFFFFFFF8)
                   (loongarch-pc cpu) (if (= exc +exc-int+)
                                          (la-int-vector cpu size)
                                          (wrap 64 (+ (la-csr eentry) (* (logand code 63) size))))))))
  nil)

(defun la-int-vector (cpu size)
  "the handler of the highest pending interrupt N: vector 64 + N"
  (declare (type loongarch cpu) (type (unsigned-byte 64) size))
  (let ((n (- 31 (la-clz32 (wrap 32 (la-irq-pending cpu))))))
    (declare (type (unsigned-byte 32) n))
    (wrap 64 (+ (la-csr eentry) (* (+ 64 n) size)))))

(defun la-ertn (cpu)
  "ERTN: the level and IE from before the exception, the LLbit cleared unless KLO keeps it -> the return address"
  (declare (type loongarch cpu))
  (if (= (logand (la-csr llbctl) 4) 0)
      (setf (loongarch-ll-valid cpu) 0)
      (setf (la-csr llbctl) 0))
  (cond ((la-in-refill)
         (setf (la-csr tlbrera) (logand (la-csr tlbrera) #xFFFFFFFFFFFFFFFE)
               ;; back to mapped mode
               (la-csr crmd) (logior (logand (la-csr crmd) #xFFFFFFFFFFFFFFE0) #x10
                                     (logand (la-csr tlbrprmd) 7)))
         (la-csr tlbrera))
        (t (setf (la-csr crmd) (logior (logand (la-csr crmd) #xFFFFFFFFFFFFFFF8) (logand (la-csr prmd) 7)))
           (la-csr era))))
