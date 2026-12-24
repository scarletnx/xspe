;;;; bus.lisp - N-Gage 32-bit little-endian memory map and A32 bus hooks (XSPE_A32_BUS).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ngage)

(declaim (type u64 *ng-unmapped*))
(defparameter *ng-unmapped* 0)

(defun bus-reset ()
  (setq *ng-unmapped* 0)
  nil)

(defun ram-addr-p (a)
  (declare (type u32 a))
  (or (< a +sdram-size+)
      (and (>= a +vram-base+) (< a (+ +vram-base+ +vram-size+)))
      (and (>= a +thunk-base+) (< a (+ +thunk-base+ #x10000)))
      (and (>= a +code-base+) (< a (+ +code-base+ +code-size+)))))

;;; ---- the reads, from the table: the CPU's (XSPE_A32_BUS) and NG-READ8/16/32 -----------------------------
;; a narrow read of a register is its lane of the 32 bits
(defbusmap ng (:bits 32 :sizes (8 16 32) :order :le :aligned t :access :ro
                 :default (:read (progn (setq *ng-unmapped* (+ *ng-unmapped* 1)) 0))
                 :for ((isa.a32::arm-bus :width 32 :sizes (8 16 32 64))))
  (ram    #x00000000 #x1000000 :ram 0)
  (vram   #x04000000 #x0100000 :ram +vram-base+)
  (thunks #x0F000000 #x0010000 :ram +thunk-base+)
  (code   #x10000000 #x1000000 :ram +code-base+)
  (mmio #xFF000000 #x10000
        :read (ldb (byte (* 8 bytes) (* 8 (logand a (- 4 bytes)))) (hw-read32 (logand off #xFFC)))))

;;; BY HAND (#1259): the writes. Wanted: DEFBUSMAP with a narrow write of a 32-bit register (read, merge,
;;; write; a 32-bit write does not read), which no word of a line says.
(defun ng-write8 (a v)
  (declare (type u32 a) (type u8 v))
  (cond ((ram-addr-p a) (mem-write 8 a v))
        ((and (>= a #xFF000000) (< a #xFF010000))
         (let* ((base (logand a #xFFC))
                (sh (* 8 (logand a 3)))
                (old (hw-read32 base))
                (nw (logior (logandc2 old (ash #xFF sh)) (ash v sh))))
           (declare (type u32 base old nw) (type u8 sh))
           (hw-write32 base nw)))
        (t (setq *ng-unmapped* (+ *ng-unmapped* 1))))
  nil)

(defun ng-write16 (a v)
  (declare (type u32 a) (type u16 v))
  (cond ((ram-addr-p a) (mem-write 16 a v :le))
        ((and (>= a #xFF000000) (< a #xFF010000))
         (let* ((base (logand a #xFFC))
                (old (hw-read32 base))
                (nw (if (= (logand a 2) 0)
                        (logior (logand old #xFFFF0000) v)
                        (logior (ash v 16) (logand old #xFFFF)))))
           (declare (type u32 base old nw))
           (hw-write32 base nw)))
        (t (setq *ng-unmapped* (+ *ng-unmapped* 1))))
  nil)

(defun ng-write32 (a v)
  (declare (type u32 a v))
  (cond ((ram-addr-p a) (mem-write 32 a v :le))
        ((and (>= a #xFF000000) (< a #xFF010000)) (hw-write32 (logand a #xFFC) v))
        (t (setq *ng-unmapped* (+ *ng-unmapped* 1))))
  nil)

(defun ng-peek32 (a)
  (declare (type u32 a))
  (ng-read32 a))

;;; ---- XSPE_A32_BUS write hooks (redefine ISA.A32:ARM-BUS-*) ---------------------------------------

(defun arm-bus-write8 (a v)  (declare (type u32 a) (type u8 v))  (ng-write8 a v))
(defun arm-bus-write16 (a v) (declare (type u32 a) (type u16 v)) (ng-write16 a v))
(defun arm-bus-write32 (a v) (declare (type u32 a v))            (ng-write32 a v))
(defun arm-bus-write64 (a v)
  (declare (type u32 a) (type u64 v))
  (ng-write32 a (ldb (byte 32 0) v))
  (ng-write32 (wrap 32 (+ a 4)) (ldb (byte 32 32) v))
  nil)
