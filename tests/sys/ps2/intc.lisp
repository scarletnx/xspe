;;;; intc.lisp - tests of the INTC's interrupt as the EE takes it and the EE timers' flags, wraparound, COMP and HOLD.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A small EE program, run by the machine's loop with the HLE kernel: it
;;;; installs a handler for VBLANK start (INTC line 2) and enables it, then
;;;; three times clears the line's I_STAT bit and polls I_STAT until the
;;;; next VBLANK start sets it, as libgraph's sceGsSyncV does without a
;;;; callback. The core takes the interrupt after the read of I_STAT that
;;;; sees the line (src/sys/ps2/io.lisp), so the loop reads the bit the
;;;; kernel's handler then clears, and the handler runs for each VBLANK
;;;; before the loop clears the bit itself.
;;;;
;;;; Direct EE timer checks follow: 0 -> 1 edge raising of EQUF/OVFF,
;;;; wraparound compare scheduling without OVFE, COMP written below COUNT,
;;;; say-once warning when GATE is enabled, and T0/T1 HOLD latching on SBUS
;;;; interrupt (INTC line 1).

(in-package :sys.ps2)

(declaim (type (unsigned-byte 32) *fails*))
(defparameter *fails* 0)

(defmacro check (label got want)
  `(let ((g ,got) (w ,want))
     (if (= g w)
         (progn (host-write-string ,(format nil "ok ~A" label)) (host-newline))
         (progn (setq *fails* (+ *fails* 1))
                (host-write-string ,(format nil "FAIL ~A: got " label)) (host-write-hex g 8)
                (host-write-string " want ") (host-write-hex w 8) (host-newline)))))

(defmacro put (words org)
  `(progn ,@(loop for w in (symbol-value words) for a from (symbol-value org) by 4
                  collect `(ram-write32 ,a ,w))))

(defconstant +org+ #x100000)
(defconstant +handler+ #x102000)
;; data at #x200000: +#x204 the VBLANKs the loop saw, +#x300 the handler's count
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *main*
    (isa.mips:mips-assemble
     :r5900
     '(;; AddIntcHandler(2 VBLANK start, handler, 0, 0), EnableIntc(2)
       (addiu 4 0 2) (lui 5 #x10) (ori 5 5 #x2000) (addiu 6 0 0) (addiu 7 0 0)
       (addiu 3 0 #x10) (syscall 0)
       (addiu 4 0 2) (addiu 3 0 #x14) (syscall 0)
       (lui 16 #x20) (lui 9 #x1000) (ori 9 9 #xF000) (addiu 17 0 0)
       again (addiu 8 0 4) (sw 8 0 9)                    ; I_STAT: VBLANK start cleared
       poll (lw 8 0 9) (andi 8 8 4) (sll 0 0 0) (beq 8 0 poll) (sll 0 0 0)
       (addiu 17 17 1) (sltiu 8 17 3) (bne 8 0 again) (sll 0 0 0)
       (sw 17 #x204 16)
       ;; a while longer, for the third VBLANK's handler, then Exit
       (addiu 10 0 1000) wait (addiu 10 10 -1) (bne 10 0 wait) (sll 0 0 0)
       (addiu 3 0 4) (syscall 0))
     #x100000))
  (defparameter *handler*
    (isa.mips:mips-assemble
     :r5900
     '((lui 8 #x20) (lw 9 #x300 8) (addiu 9 9 1) (sw 9 #x300 8)
       (jr 31) (addiu 2 0 0))
     #x102000)))

(defun tm-at (counts)
  (declare (type (unsigned-byte 64) counts))
  (setq *ee-cycles* (* 2 counts)
        *ee-retired-mark* (mips-retired *ee*))
  nil)

(defun tm-reset-all ()
  (setq *intc-stat* 0 *tm-said* 0)
  (tm-at 0)
  (dotimes (i 4)
    (setf (aref *tm-mode* i) 0 (aref *tm-comp* i) 0 (aref *tm-hold* i) 0
          (aref *tm-base-cycle* i) 0 (aref *tm-base-count* i) 0))
  nil)

(defun check-ee-timers ()
  ;; T1: compare raises the timer's INTC line only on the 0 -> 1 edge of EQUF
  (tm-reset-all)
  (tm-reg-write #x20 100) (tm-reg-write #x10 #x180)      ; T0: COMP=100, CMPE, CUE, no ZRET
  (tm-at 150) (timers-update)
  (check "T1 compare raises INTC line 9" *intc-stat* #x200)
  (check "T1 EQUF set after compare" (logand (tm-reg-read #x10) #x400) #x400)
  (setq *intc-stat* 0)
  (tm-at 160) (timers-update)
  (check "T1 no re-raise on next slice with EQUF still 1" *intc-stat* 0)
  (tm-at 70000) (timers-update)
  (check "T1 no re-raise after wraparound with EQUF still 1" *intc-stat* 0)

  ;; T2: with CMPE and no OVFE, tm-next-event schedules wraparound 0x10000 + COMP
  (tm-reset-all)
  (tm-reg-write #x20 100) (tm-reg-write #x10 #x180)
  (tm-at 150) (timers-update)
  (setq *intc-stat* 0)
  (tm-at 160) (tm-reg-write #x10 #x580)                  ; clear EQUF
  (tm-at 170)
  (check "T2 next event low after clearing EQUF" (ldb (byte 32 0) (tm-next-event 0)) #x200C8)
  (check "T2 next event high after clearing EQUF" (ldb (byte 32 32) (tm-next-event 0)) 0)
  (tm-at 70000) (timers-update)
  (check "T2 wraparound compare raises INTC line 9" *intc-stat* #x200)
  (check "T2 next event low after wraparound compare" (ldb (byte 32 0) (tm-next-event 0)) #x400C8)

  ;; T1 (OVFF): overflow raises the timer's INTC line only on the 0 -> 1 edge of OVFF
  (tm-reset-all)
  (tm-reg-write #x820 #xFFFF) (tm-reg-write #x810 #x280) ; T1: OVFE, CUE
  (tm-at 70000) (timers-update)
  (check "T1 overflow raises INTC line 10" *intc-stat* #x400)
  (check "T1 OVFF set after overflow" (logand (tm-reg-read #x810) #x800) #x800)
  (setq *intc-stat* 0)
  (tm-at 140000) (timers-update)
  (check "T1 no re-raise on next overflow with OVFF still 1" *intc-stat* 0)
  (tm-reg-write #x810 #xA80)                             ; clear OVFF
  (tm-at 210000) (timers-update)
  (check "T1 overflow raises INTC line 10 again after clearing OVFF" *intc-stat* #x400)

  ;; T3: writing COMP below or equal to current COUNT fires only after wrapping
  (tm-reset-all)
  (tm-reg-write #x20 #xFFFF) (tm-reg-write #x10 #x180)
  (tm-at 5000) (tm-reg-write #x20 4000) (timers-update)
  (check "T3 COMP written below COUNT does not fire immediately" *intc-stat* 0)
  (check "T3 next event scheduled after wraparound" (ldb (byte 32 0) (tm-next-event 0)) #x21F40)
  (tm-at 69535) (timers-update)
  (check "T3 still silent one tick before wraparound COMP" *intc-stat* 0)
  (tm-at 69536) (timers-update)
  (check "T3 fires after wrapping around to COMP" *intc-stat* #x200)

  ;; T4: enabling GATE (bit 2) logs a say-once warning
  (tm-reset-all)
  (setq *fmt-verbose* 1)
  (tm-reg-write #x10 #x84)                               ; GATE=1, GATS=0, GATM=0, CUE=1
  (tm-reg-write #x810 #x9C)                              ; GATE=1 again on T1: must not print twice
  (setq *fmt-verbose* 0)
  (check "T4 GATE warning recorded once" *tm-said* 1)

  ;; T5: SBUS interrupt (INTC line 1) latches T0 and T1 COUNT into HOLD, leaving T2 untouched
  (tm-reset-all)
  (tm-reg-write #x000 #x1000) (tm-reg-write #x010 #x80)  ; T0 running from 0x1000
  (tm-reg-write #x800 #x5678)                            ; T1 stopped at 0x5678
  (tm-reg-write #x1000 #x9ABC) (tm-reg-write #x1030 #x42) ; T2 count 0x9ABC, hold 0x42
  (tm-at 50)
  (intc-raise 1)
  (check "T5 SBUS interrupt sets I_STAT bit 1" (logand *intc-stat* 2) 2)
  (check "T5 T0_HOLD latched live T0_COUNT" (tm-reg-read #x030) #x1032)
  (check "T5 T1_HOLD latched T1_COUNT" (tm-reg-read #x830) #x5678)
  (check "T5 T2_HOLD left untouched" (tm-reg-read #x1030) #x42)
  nil)

(define-entry main "main" ()
  (put *main* +org+)
  (put *handler* +handler+)
  (stage-reset)
  (isa.gs:gs-reset *gsm*)
  (setq *kern-log* 0 *fmt-verbose* 0)
  (kern-boot +org+ 0)
  (ps2-run 12000000 0 #xFFFFFFFFFFFFFFFF)
  (check "stopped at the exit" *run-stop* 1)
  (check "the loop saw three VBLANK starts" (ram-read32 #x200204) 3)
  (check "the handler ran for each" (ram-read32 #x200300) 3)
  (check "three VBLANKs" *vblanks* 3)
  (check "nothing todo or unknown" (+ *kern-todo* *kern-unknown*) 0)
  (check-ee-timers)
  nil)

#-ctil (main)
