;;;; bus.lisp - Zeebo 32-bit little-endian memory map and A32 bus hooks (XSPE_A32_BUS).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.zeebo)

(defun bus-reset ()
  ;; Clear the active framebuffer and BREW object/stub region via mem-zero if needed;
  ;; core's sparse page table starts zero-filled on fresh runs.
  nil)

(defun ram-addr-p (a)
  (declare (type u32 a))
  (or (< a +ram-size+)
      (and (>= a +vram-base+) (< a (+ +vram-base+ +vram-size+)))))

(defun mmio-addr-p (a)
  (declare (type u32 a))
  (and (>= a +mmio-base+) (< a (+ +mmio-base+ +mmio-size+))))

;;; ---- the reads, from the table: the CPU's (XSPE_A32_BUS) and ZB-READ8/16/32 -----------------------------
;; a narrow read of a register is its lane of the 32 bits
(defbusmap zb (:bits 32 :sizes (8 16 32) :order :le :aligned t :access :ro
                 :default (:read (progn (setq *unmapped-reads* (+ *unmapped-reads* 1)) 0))
                 :for ((isa.a32::arm-bus :width 32 :sizes (8 16 32 64))))
  (ram   #x00000000 #x2000000 :ram 0)
  (vram  #x10000000 #x0200000 :ram +vram-base+)
  (mmio #xA0000000 #x10000
        :read (ldb (byte (* 8 bytes) (* 8 (logand a (- 4 bytes)))) (hw-mmio-read32 (logand off #xFFFC)))))

;;; BY HAND (#1259): the writes. Wanted: DEFBUSMAP with a narrow write of a 32-bit register (read, merge,
;;; write; a 32-bit write does not read), which no word of a line says.
(defun zb-write8 (a v)
  (declare (type u32 a) (type u8 v))
  (cond ((ram-addr-p a) (mem-write 8 a v))
        ((mmio-addr-p a)
         (let* ((base (logand (- a +mmio-base+) #xFFFC))
                (sh (* 8 (logand a 3)))
                (old (hw-mmio-read32 base))
                (nw (logior (logandc2 old (ash #xFF sh)) (ash v sh))))
           (declare (type u32 base old nw) (type u8 sh))
           (hw-mmio-write32 base nw)))
        (t (setq *unmapped-writes* (+ *unmapped-writes* 1))))
  nil)

(defun zb-write16 (a v)
  (declare (type u32 a) (type u16 v))
  (cond ((ram-addr-p a) (mem-write 16 a v :le))
        ((mmio-addr-p a)
         (let* ((base (logand (- a +mmio-base+) #xFFFC))
                (old (hw-mmio-read32 base))
                (nw (if (= (logand a 2) 0)
                        (logior (logand old #xFFFF0000) v)
                        (logior (ash v 16) (logand old #xFFFF)))))
           (declare (type u32 base old nw))
           (hw-mmio-write32 base nw)))
        (t (setq *unmapped-writes* (+ *unmapped-writes* 1))))
  nil)

(defun zb-write32 (a v)
  (declare (type u32 a v))
  (cond ((ram-addr-p a) (mem-write 32 a v :le))
        ((mmio-addr-p a) (hw-mmio-write32 (logand (- a +mmio-base+) #xFFFC) v))
        (t (setq *unmapped-writes* (+ *unmapped-writes* 1))))
  nil)

(defun zb-peek32 (a)
  (declare (type u32 a))
  (zb-read32 a))

;;; ---- XSPE_A32_BUS write hooks (redefine ISA.A32:ARM-BUS-*) -----------------------------------

(defun arm-bus-write8 (a v)  (declare (type u32 a) (type u8 v))  (zb-write8 a v))
(defun arm-bus-write16 (a v) (declare (type u32 a) (type u16 v)) (zb-write16 a v))
(defun arm-bus-write32 (a v) (declare (type u32 a v))            (zb-write32 a v))
(defun arm-bus-write64 (a v)
  (declare (type u32 a) (type u64 v))
  (zb-write32 a (ldb (byte 32 0) v))
  (zb-write32 (wrap 32 (+ a 4)) (ldb (byte 32 32) v))
  nil)
