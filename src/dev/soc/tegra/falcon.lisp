;;;; falcon.lisp - the host interface of Tegra's Falcon microcontrollers: IRQs, mailboxes, the DMA into IMEM and DMEM.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One interface for the engines that have a Falcon: the TSEC (tsec.lisp)
;;;; and the media engines (VIC, NVJPG, NVDEC, NVENC; the device TFALCON
;;;; here). The registers by byte ([LINUXFALCON], [HEKATE] tsec_t210.h):
;;;;
;;;;   1000h IRQSSET, 1004h IRQSCLR, 1008h IRQSTAT
;;;;   1010h IRQMSET, 1014h IRQMCLR, 1018h IRQMASK, 101Ch IRQDEST: kept
;;;;   1040h MAILBOX0, 1044h MAILBOX1: words the host and the Falcon share
;;;;   1048h ITFEN: kept                     104Ch IDLESTATE: idle
;;;;   1100h CPUCTL: STARTCPU (1), HALTED (4): each device's own
;;;;   1104h BOOTVEC                         110Ch DMACTL: kept
;;;;   1110h DMATRFBASE (the external base, in 256-byte units), 1114h
;;;;   DMATRFMOFFS (the offset in IMEM or DMEM), 111Ch DMATRFFBOFFS (the
;;;;   offset from the base), 112Ch DMATRFBASE1 (the base's high bits,
;;;;   *unverified*), 1118h DMATRFCMD: IMEM (4) or DMEM, the size (10:8,
;;;;   6: 256 bytes); writing it moves the bytes; IDLE (1) reads 1
;;;;
;;;; The external address is the engine's own: CLIENT is its ASID register
;;;; in the MC, and the board translates it by the SMMU (TFALCON-IOVA).
;;;; IMEM is 32 KiB and DMEM 16 KiB in each (the sizes *unverified* for
;;;; every engine; an offset past the end wraps, *unverified* too).
;;;; A Falcon itself is not described: its ISA is not in src/isa.

(in-package :dev.soc.tegra)

(defstruct (tegra-falcon (:include dev) (:conc-name tfalcon-))
  (imem (make-array #x8000 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (32768)))
  (dmem (make-array #x4000 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (16384)))
  (irqstat 0 :type (unsigned-byte 32))     ; Falcon IRQSTAT (1008h, UNVERIFIED)
  (irqmask 0 :type (unsigned-byte 32))     ; Falcon IRQMASK (1018h, UNVERIFIED)
  (client 0 :type (unsigned-byte 32)))     ; the offset of its ASID register in the MC; 0: not translated

(defun tfalcon-update-irq (f)
  (declare (type tegra-falcon f))
  (setf (dev-irq f) (if (/= (logand (tfalcon-irqstat f) (tfalcon-irqmask f)) 0) 1 0))
  nil)

(defun tfalcon-reset (f)
  "the registers, IMEM and DMEM 0; CLIENT, the board's wiring, stays"
  (declare (type tegra-falcon f))
  (dev-reset f)
  (dotimes (i #x8000) (setf (aref (tfalcon-imem f) i) 0))
  (dotimes (i #x4000) (setf (aref (tfalcon-dmem f) i) 0))
  (setf (tfalcon-irqstat f) 0 (tfalcon-irqmask f) 0)
  nil)

(declaim (notinline tfalcon-iova))

(defun tfalcon-iova (f a dir)
  "the physical address of Falcon F's external address A, +TMC-FAULT+ when it has none: A itself here; the board
   translates it by the MC's SMMU, for a read or a write (DIR)"
  (declare (type tegra-falcon f) (type u64 a) (type u32 dir) (ignore f dir))
  a)

(defun tfalcon-dma (f)
  "DMATRFCMD's transfer: from ((DMATRFBASE1 << 40) + DMATRFBASE * 256 + DMATRFFBOFFS) to IMEM or DMEM at DMATRFMOFFS;
   what the SMMU refuses (and says) reads as 0"
  (declare (type tegra-falcon f))
  (let* ((cmd (dev-reg f #x1118)) (n (ash 4 (ldb (byte 3 8) cmd)))
         (src (wrap 64 (+ (ash (dev-reg f #x112C) 40) (* 256 (dev-reg f #x1110)) (dev-reg f #x111C))))
         (dst (dev-reg f #x1114)) (page 0))
    (declare (type u32 cmd n dst) (type u64 src page))
    (dotimes (i n)
      (let ((a (wrap 64 (+ src i))) (b 0))
        (declare (type u64 a) (type (unsigned-byte 8) b))
        ;; a translation holds for the page; the address asked for is the byte's own, so that a fault in the
        ;; transfer's first page names it (which bits the chip's MC_ERR_ADR keeps of it is *unverified*)
        (when (or (= i 0) (= (ldb (byte 12 0) a) 0))
          (setq page (tfalcon-iova f a +tmc-dir-read+))
          (unless (= page +tmc-fault+) (setq page (logand page #xFFFFFFFFFFFFF000))))
        (unless (= page +tmc-fault+)
          (setq b (dev-dma-read8 (+ page (ldb (byte 12 0) a)))))
        (if (logbitp 4 cmd)
            (setf (aref (tfalcon-imem f) (logand (+ dst i) #x7FFF)) b)
            (setf (aref (tfalcon-dmem f) (logand (+ dst i) #x3FFF)) b)))))
  nil)

(defmacro def-falcon-registers (device f)
  "the host interface's registers in DEVICE, whose state F is a TEGRA-FALCON; CPUCTL is the device's own"
  (flet ((bits (name offset slot op)
           ;; IRQSTAT and IRQMASK: read at one offset, set and cleared by ones at two others
           `(defdevreg ,device ,name ,offset :access :wo :keep 0
              :write ((setf (,slot ,f) ,(if (eq op :set)
                                            `(logior (,slot ,f) written)
                                            `(logand (,slot ,f) (wrap 32 (lognot written)))))
                      (tfalcon-update-irq ,f))))
         (kept (name offset) `(defdevreg ,device ,name ,offset :place (dev-reg ,f ,offset))))
    `(progn
       ,(bits 'irqsset #x1000 'tfalcon-irqstat :set)
       ,(bits 'irqsclr #x1004 'tfalcon-irqstat :clear)
       (defdevreg ,device irqstat #x1008 :access :ro :place (tfalcon-irqstat ,f))
       ,(bits 'irqmset #x1010 'tfalcon-irqmask :set)
       ,(bits 'irqmclr #x1014 'tfalcon-irqmask :clear)
       (defdevreg ,device irqmask #x1018 :access :ro :place (tfalcon-irqmask ,f))
       ,(kept 'irqdest #x101C)
       ,(kept 'mailbox0 #x1040)
       ,(kept 'mailbox1 #x1044)
       ,(kept 'itfen #x1048)
       ;; FALCON_IDLESTATE: idle (alula/tegra_slopemu tsec.c, UNVERIFIED)
       (defdevreg ,device idlestate #x104C :place (dev-reg ,f #x104C) :read 0)
       ,(kept 'bootvec #x1104)
       ,(kept 'dmactl #x110C)
       ,(kept 'dmatrfbase #x1110)
       ,(kept 'dmatrfmoffs #x1114)
       ;; IDLE (bit 1) reads 1: a transfer is done at its write
       (defdevreg ,device dmatrfcmd #x1118 :place (dev-reg ,f #x1118) :read (logior (dev-reg ,f #x1118) 2)
         :write ((tfalcon-dma ,f)))
       ,(kept 'dmatrffboffs #x111C)
       ,(kept 'dmatrfbase1 #x112C))))

;;; ---- a media engine's window: what is not listed reads 0 (UNVERIFIED live boot) --------------------------

(defdevice tfalcon :size #x10000 :width 32 :lanes t :aligned t :state (tegra-falcon f :declared t))
(def-falcon-registers tfalcon f)
;; HWCFG: "minimal IMEM and DMEM", not the sizes above; the engines' values are not known here (UNVERIFIED)
(defdevreg tfalcon hwcfg #x1108 :access :ro :read #x00000404)
;; STARTCPU: HALTED at once, so that boot-wait loops do not hang; no IRQSTAT, unlike the TSEC (UNVERIFIED)
(defdevreg tfalcon cpuctl #x1100 :place (dev-reg f #x1100)
  :write ((when (logbitp 1 (dev-reg f #x1100))
            (dev-refuse f 0 "tegra falcon: the Falcon of the engine with the SMMU client " (hex (tfalcon-client f) 3)
                        "h is not described (no ISA): it halts at once")
            (setf (dev-reg f #x1100) (logior (logand (dev-reg f #x1100) #xFFFFFFFD) #x10)))))
(define-device-access tfalcon)
