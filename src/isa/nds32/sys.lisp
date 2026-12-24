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
  (let ((idx usr)
        (val (reg gpr rt)))
    (let ((v (wrap 32 val)))
      (case idx
        (0 (setf (nds32-d0lo cpu) v))
        (1 (setf (nds32-d0hi cpu) v))
        (2 (setf (nds32-d1lo cpu) v))
        (3 (setf (nds32-d1hi cpu) v))
        (31 nil)
        (t (setf (aref (nds32-usr cpu) (logand idx 1023)) v))))))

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

(defnds iret (:doc "Return from Interruption (PSW = IPSW, PC = IPC)")
  (setf (aref (nds32-sr cpu) +sr-psw+) (aref (nds32-sr cpu) +sr-ipsw+))
  (branch-to (aref (nds32-sr cpu) +sr-ipc+)))

(defnds trap (:doc "Unconditional Trap") (raise :trap))
(defnds teqz (:doc "Trap if Equal Zero") (when (= (reg gpr rt) 0) (raise :trap)))
(defnds tnez (:doc "Trap if Not Equal Zero") (when (/= (reg gpr rt) 0) (raise :trap)))
(defnds break (:doc "Breakpoint") (raise :break))
(defnds break16 (:doc "16-bit Breakpoint") (raise :break))
(defnds syscall (:doc "System Call") (raise :syscall))
(defnds standby (:doc "Standby / Wait for Interrupt") (raise :standby))

(defnds dsb (:doc "Data Serialization Barrier") nil)
(defnds isb (:doc "Instruction Serialization Barrier") nil)
(defnds msync (:doc "Memory Synchronization Barrier") nil)
(defnds isync (:doc "Instruction Synchronization") nil)
(defnds tlbop (:doc "TLB Operation") nil)
(defnds cctl (:doc "Cache Control") nil)
(defnds dpref (:doc "Data Prefetch") nil)
(defnds dpref.dpref_st.ra.rb.sv (:doc "Data Prefetch Indexed") nil)
(defnds dprefi.w (:doc "Data Prefetch Word Immediate") nil)
(defnds dprefi.d (:doc "Data Prefetch Doubleword Immediate") nil)

(defnds cpe1 (:doc "Coprocessor Execute 1") nil)
(defnds cpe2 (:doc "Coprocessor Execute 2") nil)
(defnds cpe3 (:doc "Coprocessor Execute 3") nil)
(defnds cpe4 (:doc "Coprocessor Execute 4") nil)
(defnds mfcpw (:doc "Move Word From Coprocessor") (set-reg gpr rt 0))
(defnds mfcpd (:doc "Move Doubleword From Coprocessor") (set-reg gpr rt 0))
(defnds mfcppw (:doc "Move Power-Word From Coprocessor") (set-reg gpr rt 0))
(defnds mtcpw (:doc "Move Word To Coprocessor") nil)
(defnds mtcpd (:doc "Move Doubleword To Coprocessor") nil)
(defnds mtcppw (:doc "Move Power-Word To Coprocessor") nil)
