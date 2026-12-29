;;;; exc.lisp - H8/300 family exceptions, TRAPA, interrupts and power-on reset.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.h8300)

(defh8fn (vector-addr (unsigned-byte 32)) ((vec (unsigned-byte 32)))
  (prop-case :level
    (1 (logand (* vec 2) #xFFFF))
    ((2 3) (logand (* vec 4) #xFFFFFF))
    (t (wrap 32 (+ (reg vbr) (* vec 4))))))

(defh8fn (read-vector (unsigned-byte 32)) ((vec (unsigned-byte 32)))
  (let ((a (mcall vector-addr vec)))
    (prop-case :addr-bits
      (16 (mcall rd16 a))
      (t (addr-mask (mcall rd32 a))))))

;; Vector 5 for a trace is of the hardware manuals (unverified: from memory); 8 to 11 are TRAPA's.
(defconstant +vec-trace+ 5)

(defh8fn take-exception ((vec (unsigned-byte 32)) (ret-pc (unsigned-byte 32)))
  ;; the frame by address space: 16 bits, 24 bits (EXR only in interrupt control modes 2 and 3), 32 bits
  (prop-case :addr-bits
    (16
     (mcall push16 (ldb (byte 16 0) ret-pc))
     (let ((c (reg ccr)))
       (mcall push16 (logior (ash c 8) c))))
    (24
     (mcall push32 (logior (ash (the (unsigned-byte 32) (reg ccr)) 24) (addr-mask ret-pc)))
     (when (= (h8-exr-valid cpu) 1)
       ;; EXR in the upper byte; the lower one is reserved, "ignored when returning"
       (mcall push16 (ash (logior (reg exr) #x78) 8))))
    (t
     (mcall push32 ret-pc)
     (mcall push16 (logior (ash (logior (reg exr) #x78) 8) (reg ccr)))))
  (set-reg-field ccr i 1)
  (when (= (h8-exr-valid cpu) 1) (set-reg-field exr tr 0))
  (setf (h8-hold cpu) 0 (h8-slot cpu) 0)
  (let ((dest (mcall read-vector vec)))
    (setf (h8-pc cpu) dest (h8-npc cpu) dest))
  0)

(defh8fn exception ((code (unsigned-byte 16)))
  (cond
    ((= code +exc-trapa0+) (mcall take-exception 8 (h8-npc cpu)))
    ((= code +exc-trapa1+) (mcall take-exception 9 (h8-npc cpu)))
    ((= code +exc-trapa2+) (mcall take-exception 10 (h8-npc cpu)))
    ((= code +exc-trapa3+) (mcall take-exception 11 (h8-npc cpu)))
    ((= code +exc-bpt+) (setf (h8-stop cpu) 2))
    (t (setf (h8-stop cpu) 2)))
  0)

;; h8-irq is the priority level of the request (1 to 7), h8-ivec its vector. The I bit masks it, or, in interrupt
;; control modes 2 and 3, the level I2 to I0, which then takes the level of the request.
(defh8fn (interrupt (unsigned-byte 8)) ()
  (if (and (> (h8-irq cpu) 0)
           (if (= (h8-exr-valid cpu) 1)
               (> (h8-irq cpu) (reg-field exr imask))
               (= (reg-field ccr i) 0)))
      (let ((vec (h8-ivec cpu)) (lev (h8-irq cpu)))
        (setf (h8-irq cpu) 0 (h8-stop cpu) 0)
        (mcall take-exception vec (h8-pc cpu))
        (when (= (h8-exr-valid cpu) 1) (set-reg-field exr imask (min lev 7)))
        1)
      0))

(defh8fn reset ()
  (dotimes (i 8) (set-reg er i 0))
  (set-reg ccr #x80)
  (set-reg exr #x07)
  (set-reg mach 0)
  (set-reg macl 0)
  (set-reg vbr 0)
  (set-reg sbr #xFFFFFF00)
  (setf (h8-exc cpu) 0 (h8-stop cpu) 0 (h8-refused cpu) 0 (h8-irq cpu) 0 (h8-ivec cpu) 0)
  (setf (h8-mulf cpu) 0 (h8-macs cpu) 0 (h8-exr-valid cpu) 0 (h8-hold cpu) 0 (h8-slot cpu) 0 (h8-target cpu) 0)
  ;; VBR is 0 here: it does not move the reset vector
  (let ((dest (mcall read-vector 0)))
    (setf (h8-pc cpu) dest (h8-npc cpu) dest))
  0)
