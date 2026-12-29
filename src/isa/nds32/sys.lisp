;;;; sys.lisp - NDS32 system registers, traps, barriers, endianness and coprocessor ops.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nds32)

(defnds nop (:doc "No Operation") nil)
(defnds nop16 (:doc "16-bit No Operation") nil)

(defnds mfsr (:doc "Move From System Register")
  (set-reg gpr rt (nds-sr-read cpu sr)))

(defnds mtsr (:doc "Move To System Register")
  (nds-sr-write cpu sr (reg gpr rt)))

(defnds mfusr (:doc "Move From User Special Register")
  (set-reg gpr rt (nds-usr-read cpu usr)))

(defnds mtusr (:doc "Move To User Special Register")
  (nds-usr-write cpu usr (reg gpr rt)))

(defnds setend.l (:doc "Set Little-Endian Data Mode (PSW.BE = 0)")
  (setf (aref (nds32-sr cpu) +sr-psw+)
        (logand (aref (nds32-sr cpu) +sr-psw+) (lognot #x20))))

(defnds setend.b (:doc "Set Big-Endian Data Mode (PSW.BE = 1)")
  (setf (aref (nds32-sr cpu) +sr-psw+)
        (logior (aref (nds32-sr cpu) +sr-psw+) #x20)))

(defnds setgie.d (:doc "Disable Global Interrupts (PSW.GIE = 0)")
  (setf (aref (nds32-sr cpu) +sr-psw+)
        (logand (aref (nds32-sr cpu) +sr-psw+) (lognot 1))))

(defnds setgie.e (:doc "Enable Global Interrupts (PSW.GIE = 1)")
  (setf (aref (nds32-sr cpu) +sr-psw+)
        (logior (aref (nds32-sr cpu) +sr-psw+) 1)))

(defnds iret (:doc "Return from Interruption: Pop the Interruption Stack")
  (branch-to (nds-pop-interruption cpu)))

(defnds trap (:doc "Unconditional Trap") (raise :trap :unit swid))
(defnds teqz (:doc "Trap if Equal Zero") (when (= (reg gpr rt) 0) (raise :trap :unit swid)))
(defnds tnez (:doc "Trap if Not Equal Zero") (when (/= (reg gpr rt) 0) (raise :trap :unit swid)))
(defnds break (:doc "Breakpoint") (raise :break :unit swid))
(defnds break16 (:doc "16-bit Breakpoint") (raise :break :unit i5u))
(defnds syscall (:doc "System Call") (raise :syscall :unit swid))
(defnds standby (:doc "Standby / Wait for Interrupt") (raise :standby))

;;; An instruction completes before the next one starts and memory is one
;;; sequence, so what the barriers order is in order; a prefetch is a hint.

(defnds dsb (:doc "Data Serialization Barrier") nil)
(defnds isb (:doc "Instruction Serialization Barrier") nil)
(defnds msync (:doc "Memory Synchronization Barrier") nil)
(defnds isync (:doc "Instruction Synchronization") nil)
(defnds dpref (:doc "Data Prefetch") nil)
(defnds dpref.dpref_st.ra.rb.sv (:doc "Data Prefetch Indexed") nil)
(defnds dprefi.w (:doc "Data Prefetch Word Immediate") nil)
(defnds dprefi.d (:doc "Data Prefetch Doubleword Immediate") nil)

(defnds tlbop (:doc "TLB Operation: refused, no model has an MMU (MMU_CFG = 0)")
  (raise :refused))

(defnds cctl (:doc "Cache Control: with no cache (ICM_CFG = DCM_CFG = 0) an invalidation, write-back or unlock has nothing to do")
  ;; The tag and data accesses (3-6, 13h-16h) and the fill-and-lock (0Bh, 1Bh) need a cache.
  (let ((op (logand cctl_st1 15)))
    (when (or (and (<= 3 op) (<= op 6)) (= op 11))
      (raise :refused))))

;;; What is left of the coprocessor space once the FPU's encodings are taken is
;;; reserved: no model has a coprocessor but the FPU.

(defmacro define-nds-no-coprocessor (&rest rows)
  `(progn ,@(loop for (name doc) in rows
                  collect `(defnds ,name (:doc ,doc) (raise :illegal)))))

(define-nds-no-coprocessor
  (cpe1 "Coprocessor Execute 1") (cpe2 "Coprocessor Execute 2")
  (cpe3 "Coprocessor Execute 3") (cpe4 "Coprocessor Execute 4")
  (mfcpw "Move Word From Coprocessor") (mfcpd "Move Doubleword From Coprocessor")
  (mfcppw "Move Privileged Word From Coprocessor")
  (mtcpw "Move Word To Coprocessor") (mtcpd "Move Doubleword To Coprocessor")
  (mtcppw "Move Privileged Word To Coprocessor"))
