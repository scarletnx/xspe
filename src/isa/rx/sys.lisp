;;;; sys.lisp - Renesas RX system, PSW, control register, and exception instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rx)

(defrx nop (:doc "No Operation")
  nil)

(defrx brk (:doc "Unconditional Break Trap")
  (setf (rx-stop cpu) 1)
  (raise :brk))

(defrx int (:doc "Software Interrupt")
  (setf (rx-trap-vec cpu) (logand imm #xFF))
  (raise :int))

(defrx wait (:doc "Wait for Interrupt (Halt Until Interrupt)")
  (setf (rx-psw cpu) (logior (rx-psw cpu) +psw-i+)
        (rx-stop cpu) 2))

(defun rx-psw-cb-mask (cb)
  (declare (type u8 cb))
  (case (logand cb 15)
    (0 +psw-c+)
    (1 +psw-z+)
    (2 +psw-s+)
    (3 +psw-o+)
    (8 +psw-i+)
    (9 +psw-u+)
    (t 0)))

(defrx setpsw (:doc "Set PSW Flag Bit")
  (let ((m (rx-psw-cb-mask cb)))
    (declare (type u32 m))
    (when (/= m 0)
      (rx-write-psw cpu (logior (rx-psw cpu) m)))))

(defrx clrpsw (:doc "Clear PSW Flag Bit")
  (let ((m (rx-psw-cb-mask cb)))
    (declare (type u32 m))
    (when (/= m 0)
      (rx-write-psw cpu (logandc2 (rx-psw cpu) m)))))

(defrx mvfc (:doc "Move from Control Register")
  (when (and (= cr 13) (feature-case (:rxv2 nil) (t t)))
    (raise :illegal))
  (setf (aref (rx-r cpu) rd) (rx-cr-read cpu cr)))

(defrx mvtc_i (:doc "Move Immediate to Control Register")
  (when (and (= cr 13) (feature-case (:rxv2 nil) (t t)))
    (raise :illegal))
  (rx-cr-write cpu cr (wrap 32 imm)))

(defrx mvtc_r (:doc "Move Register to Control Register")
  (when (and (= cr 13) (feature-case (:rxv2 nil) (t t)))
    (raise :illegal))
  (rx-cr-write cpu cr (aref (rx-r cpu) rs)))

(defrx mvtipl (:doc "Move Immediate to Interrupt Priority Level (PSW.IPL)")
  (let* ((keep (logandc2 (rx-psw cpu) +psw-ipl-mask+))
         (ipl (ash (logand imm 15) 24)))
    (declare (type u32 keep ipl))
    (setf (rx-psw cpu) (logior keep ipl))))
