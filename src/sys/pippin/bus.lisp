;;;; bus.lisp - Apple Bandai Pippin 32-bit physical memory map and PowerPC OEA bus hooks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Physical memory map [MAME] (src/mame/apple/pippin.cpp) *(unverified)*:
;;;;   00000000h..004FFFFFh  5 MiB System RAM
;;;;   00500000h..005FFFFFh  1 MiB Video / Expansion RAM
;;;;   F0000000h..F000FFFFh  TAOS ASIC (video, IRQ, DMA, memory controller)
;;;;   F1000000h..F10FFFFFh  1 MiB Video Framebuffer linear alias
;;;;   F2000000h..F201FFFFh  128 KiB Flash/Battery NVRAM
;;;;   F3000000h..F303FFFFh  Peripheral I/O (SCSI/IDE CD-ROM, SCC, AWACS, P-ADB)
;;;;   FFC00000h..FFFFFFFFh  4 MiB Mac/Pippin Boot ROM

(in-package :sys.pippin)

(declaim (type u32 *pip-unmapped*))
(defparameter *pip-unmapped* 0)

(defun pippin-bus-reset ()
  (setq *pip-unmapped* 0)
  (taos-reset)
  (awacs-reset)
  (io-reset)
  nil)

(defun pippin-phys-read (pa size)
  "Read SIZE bytes (1/2/4) big-endian from 32-bit physical address PA."
  (declare (type u32 pa size))
  (cond
    ;; 6 MiB Main + Video RAM (00000000h..005FFFFFh)
    ((< pa +ram-size+)
     (case size
       (1 (mem-read 8 pa))
       (2 (mem-read 16 pa :be))
       (t (mem-read 32 pa :be))))
    ;; 4 MiB Mac/Pippin Boot ROM (FFC00000h..FFFFFFFFh)
    ((>= pa #xFFC00000)
     (let ((off (- pa #xFFC00000)))
       (declare (type u32 off))
       (case size
         (1 (mem-read 8 (+ +rom-backing+ off)))
         (2 (mem-read 16 (+ +rom-backing+ off) :be))
         (t (mem-read 32 (+ +rom-backing+ off) :be)))))
    ;; TAOS ASIC registers (F0000000h..F000FFFFh)
    ((and (>= pa #xF0000000) (< pa #xF0010000))
     (taos-read (- pa #xF0000000) size))
    ;; Linear 1 MiB Video RAM window (F1000000h..F10FFFFFh -> 00500000h)
    ((and (>= pa #xF1000000) (< pa #xF1100000))
     (let ((va (+ +sys-ram-size+ (- pa #xF1000000))))
       (declare (type u32 va))
       (case size
         (1 (mem-read 8 va))
         (2 (mem-read 16 va :be))
         (t (mem-read 32 va :be)))))
    ;; 128 KiB NVRAM (F2000000h..F201FFFFh)
    ((and (>= pa #xF2000000) (< pa #xF2020000))
     (io-nvram-read (- pa #xF2000000) size))
    ;; Peripheral I/O window (F3000000h..F303FFFFh)
    ((and (>= pa #xF3000000) (< pa #xF3040000))
     (io-read (- pa #xF3000000) size))
    (t
     (setq *pip-unmapped* (wrap 32 (+ *pip-unmapped* 1)))
     0)))

(defun pippin-phys-write (pa size val)
  "Write SIZE bytes (1/2/4) big-endian VAL to 32-bit physical address PA."
  (declare (type u32 pa size val))
  (cond
    ((< pa +ram-size+)
     (case size
       (1 (mem-write 8 pa (wrap 8 val)))
       (2 (mem-write 16 pa (wrap 16 val) :be))
       (t (mem-write 32 pa val :be))))
    ((and (>= pa #xF0000000) (< pa #xF0010000))
     (taos-write (- pa #xF0000000) size val))
    ((and (>= pa #xF1000000) (< pa #xF1100000))
     (let ((va (+ +sys-ram-size+ (- pa #xF1000000))))
       (declare (type u32 va))
       (case size
         (1 (mem-write 8 va (wrap 8 val)))
         (2 (mem-write 16 va (wrap 16 val) :be))
         (t (mem-write 32 va val :be)))))
    ((and (>= pa #xF2000000) (< pa #xF2020000))
     (io-nvram-write (- pa #xF2000000) size val))
    ((and (>= pa #xF3000000) (< pa #xF3040000))
     (io-write (- pa #xF3000000) size val))
    (t (setq *pip-unmapped* (wrap 32 (+ *pip-unmapped* 1)))))
  nil)

;;; ---- PowerPC 32-bit OEA Bus Hooks (src/isa/ppc/bus.lisp) -------------------

(defun pip-xlate (ea fetch)
  (declare (type u32 ea) (type u8 fetch))
  (let ((pa (ppc-translate *cpu* ea fetch)))
    (declare (type u64 pa))
    (if (= pa +ppc-no-bat+) ea (wrap 32 pa))))

(defun ppc-bus-read8 (a)  (declare (type u32 a)) (wrap 8  (pippin-phys-read (pip-xlate a 0) 1)))
(defun ppc-bus-read16 (a) (declare (type u32 a)) (wrap 16 (pippin-phys-read (pip-xlate a 0) 2)))
(defun ppc-bus-read32 (a) (declare (type u32 a)) (pippin-phys-read (pip-xlate a 0) 4))
(defun ppc-bus-read64 (a)
  (declare (type u32 a))
  (let ((pa (pip-xlate a 0)))
    (declare (type u32 pa))
    (logior (ash (pippin-phys-read pa 4) 32)
            (pippin-phys-read (wrap 32 (+ pa 4)) 4))))

(defun ppc-bus-write8 (a v)  (declare (type u32 a) (type u8 v))  (pippin-phys-write (pip-xlate a 0) 1 v))
(defun ppc-bus-write16 (a v) (declare (type u32 a) (type u16 v)) (pippin-phys-write (pip-xlate a 0) 2 v))
(defun ppc-bus-write32 (a v) (declare (type u32 a v))            (pippin-phys-write (pip-xlate a 0) 4 v))
(defun ppc-bus-write64 (a v)
  (declare (type u32 a) (type u64 v))
  (let ((pa (pip-xlate a 0)))
    (declare (type u32 pa))
    (pippin-phys-write pa 4 (ldb (byte 32 32) v))
    (pippin-phys-write (wrap 32 (+ pa 4)) 4 (ldb (byte 32 0) v))))

(defun ppc-bus-fetch32 (a) (declare (type u32 a)) (pippin-phys-read (pip-xlate a 1) 4))
