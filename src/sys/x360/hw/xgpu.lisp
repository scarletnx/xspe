;;;; xgpu.lisp - Xenos (ATI R500) GPU MMIO, PM4 Command Processor ring buffer, eDRAM and ANA/HANA video encoder.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mapped at PCI BAR0 0xEC800000 (64 KiB, 32-bit little-endian PCI registers; byte-swapped
;;;; at the big-endian PowerPC bus boundary) ([FREE60]; R500/Xenos register map and PM4 CP
;;;; ring buffer details *(unverified: from [XENON-EMU])*):
;;;;
;;;;   RBBM / Interrupts / Scratch:
;;;;     0x00F0  RBBM_SOFT_RESET
;;;;     0x0174  RBBM_INT_CNTL
;;;;     0x0178  RBBM_INT_STATUS
;;;;     0x017C  RBBM_INT_ACK
;;;;     0x01F0  CP_INT_CNTL
;;;;     0x01F4  CP_INT_STATUS
;;;;     0x01F8  CP_INT_ACK
;;;;     0x0578..0x0594  SCRATCH_REG0..7 (auto-written back to SCRATCH_ADDR when enabled)
;;;;     0x0770  SCRATCH_UMSK
;;;;     0x0774  SCRATCH_ADDR
;;;;     0x0E40  RBBM_STATUS (reports idle + 64 free FIFO slots)
;;;;   Command Processor (CP) Ring Buffer & PM4 Packet Processor:
;;;;     0x06D8  CP_ME_CNTL       (bit 28: ME_HALT; bit 27: PFP_HALT)
;;;;     0x06DC  CP_ME_RAM_WADDR
;;;;     0x06E0  CP_ME_RAM_RADDR
;;;;     0x06E4  CP_ME_RAM_DATA   (microcode RAM window, 256 dwords)
;;;;     0x0700  CP_RB_BASE       (physical base of ring buffer in GDDR3 RAM)
;;;;     0x0704  CP_RB_CNTL       (bits 5:0 RB_BUFSZ log2 dwords; bit 27 RB_NO_UPDATE)
;;;;     0x070C  CP_RB_RPTR_ADDR  (GDDR3 physical address for RPTR writeback)
;;;;     0x0710  CP_RB_RPTR       (read pointer, in dwords)
;;;;     0x0714  CP_RB_WPTR       (write pointer, in dwords; triggers PM4 processing)
;;;;     0x071C  CP_RB_RPTR_WR    (force-set RPTR)
;;;;     0x0738  CP_IB1_BASE / 0x073C CP_IB1_BUFSZ
;;;;     0x0740  CP_IB2_BASE / 0x0744 CP_IB2_BUFSZ
;;;;     0x0790  CP_STAT
;;;;   Memory Hub (MH) & 10 MiB eDRAM:
;;;;     0x0040  MH_MMU_CONFIG / 0x0A40 MH_ARBITER_CONFIG / 0x0A44 MH_STATUS
;;;;     0x2000  RB_SURFACE_INFO / 0x2001 RB_COLOR_INFO / 0x2002 RB_DEPTH_INFO
;;;;     0x2200  RB_EDRAM_INFO (10 MiB on-package eDRAM backed in wide space at +EDRAM-PA+)
;;;;     0x2318  RB_COPY_CONTROL / 0x231C RB_COPY_DEST_BASE
;;;;   Display Controller Pipe 1 (D1GRPH / D1MODE):
;;;;     0x6100  D1GRPH_ENABLE
;;;;     0x6104  D1GRPH_CONTROL (depth/format/tiling)
;;;;     0x610C  D1GRPH_SWAP_CNTL
;;;;     0x6110  D1GRPH_PRIMARY_SURFACE_ADDRESS
;;;;     0x6120  D1GRPH_PITCH
;;;;     0x6124  D1GRPH_SURFACE_OFFSET_X
;;;;     0x6128  D1GRPH_SURFACE_OFFSET_Y
;;;;     0x612C  D1GRPH_X_START / 0x6130 D1GRPH_Y_START
;;;;     0x6134  D1GRPH_X_END   / 0x6138 D1GRPH_Y_END
;;;;     0x6534  D1MODE_VBLANK_STATUS / 0x6540 D1MODE_INT_MASK
;;;;
;;;; Also holds the 256-register ANA / HANA video encoder I2C register file accessed via SMC
;;;; commands 0x11 (read) and 0x91 (write).

(in-package :sys.x360.hw)

;; R500 / Xenos MMIO register byte offsets
(defconstant +r-rbbm-soft-reset+   #x00F0)
(defconstant +r-rbbm-int-cntl+     #x0174)
(defconstant +r-rbbm-int-status+   #x0178)
(defconstant +r-rbbm-int-ack+      #x017C)
(defconstant +r-cp-int-cntl+       #x01F0)
(defconstant +r-cp-int-status+     #x01F4)
(defconstant +r-cp-int-ack+        #x01F8)
(defconstant +r-scratch-reg0+      #x0578)
(defconstant +r-scratch-reg7+      #x0594)
(defconstant +r-cp-me-cntl+        #x06D8)
(defconstant +r-cp-me-waddr+       #x06DC)
(defconstant +r-cp-me-raddr+       #x06E0)
(defconstant +r-cp-me-data+        #x06E4)
(defconstant +r-cp-rb-base+        #x0700)
(defconstant +r-cp-rb-cntl+        #x0704)
(defconstant +r-cp-rb-rptr-addr+   #x070C)
(defconstant +r-cp-rb-rptr+        #x0710)
(defconstant +r-cp-rb-wptr+        #x0714)
(defconstant +r-cp-rb-rptr-wr+     #x071C)
(defconstant +r-cp-ib1-base+       #x0738)
(defconstant +r-cp-ib1-bufsz+      #x073C)
(defconstant +r-cp-ib2-base+       #x0740)
(defconstant +r-cp-ib2-bufsz+      #x0744)
(defconstant +r-scratch-umsk+      #x0770)
(defconstant +r-scratch-addr+      #x0774)
(defconstant +r-cp-stat+           #x0790)
(defconstant +r-rbbm-status+       #x0E40)
(defconstant +r-d1grph-enable+     #x6100)
(defconstant +r-d1grph-control+    #x6104)
(defconstant +r-d1grph-swap+       #x610C)
(defconstant +r-d1grph-addr+       #x6110)
(defconstant +r-d1grph-pitch+      #x6120)
(defconstant +r-d1grph-x-start+    #x612C)
(defconstant +r-d1grph-y-start+    #x6130)
(defconstant +r-d1grph-x-end+      #x6134)
(defconstant +r-d1grph-y-end+      #x6138)
(defconstant +r-d1mode-vblank+     #x6534)
(defconstant +r-d1mode-int-mask+   #x6540)

;; PM4 Type-3 packet opcodes ([FREE60]; *(unverified: from [XENON-EMU])*)
(defconstant +pm4-nop+             #x10)
(defconstant +pm4-draw-indx+       #x22)
(defconstant +pm4-set-constant+    #x2D)
(defconstant +pm4-wait-reg-mem+    #x3C)
(defconstant +pm4-mem-write+       #x3D)
(defconstant +pm4-indirect-buf+    #x3F)
(defconstant +pm4-interrupt+       #x40)
(defconstant +pm4-event-write+     #x46)

(defconstant +xgpu-cp-max-words+   16384) ; safety bound per WPTR kick

(declaim (type (simple-array u32 (16384)) *xgpu-regs*)  ; 64 KiB MMIO space = 16384 dwords
         (type (simple-array u32 (256)) *xgpu-me-ram*)  ; CP microcode engine RAM
         (type (simple-array u32 (256)) *ana-regs*)     ; ANA / HANA I2C registers
         (type u32 *xgpu-fb-addr* *xgpu-fb-w* *xgpu-fb-h* *xgpu-fb-pitch*
                   *xgpu-fb-enabled* *xgpu-fb-tiled* *xgpu-vbl-count*)
         (type u64 *xgpu-cp-packets* *xgpu-draws* *xgpu-resolves*))
(defparameter *xgpu-regs*       (make-array 16384 :element-type 'u32 :initial-element 0))
(defparameter *xgpu-me-ram*     (make-array 256 :element-type 'u32 :initial-element 0))
(defparameter *ana-regs*        (make-array 256 :element-type 'u32 :initial-element 0))
(defparameter *xgpu-fb-addr*    0)
(defparameter *xgpu-fb-w*       1280)
(defparameter *xgpu-fb-h*       720)
(defparameter *xgpu-fb-pitch*   1280)
(defparameter *xgpu-fb-enabled* 0)
(defparameter *xgpu-fb-tiled*   0)
(defparameter *xgpu-vbl-count*  0)
(defparameter *xgpu-cp-packets* 0)
(defparameter *xgpu-draws*      0)
(defparameter *xgpu-resolves*   0)

(defun xgpu-r (byte-off)
  (declare (type u32 byte-off))
  (aref *xgpu-regs* (logand (ash byte-off -2) #x3FFF)))

(defun xgpu-set (byte-off val)
  (declare (type u32 byte-off val))
  (setf (aref *xgpu-regs* (logand (ash byte-off -2) #x3FFF)) val)
  nil)

;;; ---- ANA / HANA video encoder I2C register file (via SMC 0x11 / 0x91) ---------------------

(defun ana-reset ()
  (dotimes (i 256) (setf (aref *ana-regs* i) 0))
  ;; Chip ID & capabilities by board revision: ANA (Xenon), external HANA (Zephyr..Trinity),
  ;; integrated KSB/HANA (Corona) *(register values unverified: from [XENON-EMU])*
  (setf (aref *ana-regs* #x00) (if (= (hw-rev-has-hdmi) 1)
                                   (if (= (hw-rev-integrated-hana) 1) #x00000030 #x00000020)
                                   #x00000010)
        (aref *ana-regs* #x01) #x00000001 ; PLL locked / active
        (aref *ana-regs* #xC0) #x00000500 ; horizontal active = 1280
        (aref *ana-regs* #xC1) #x000002D0 ; vertical active = 720
        (aref *ana-regs* #xD0) (if (= (hw-rev-has-hdmi) 1) #x0000001F #x0000000F))
  nil)

(defun ana-read-reg (reg)
  "Read 32-bit ANA/HANA encoder register REG (0..255)."
  (declare (type u8 reg))
  (aref *ana-regs* reg))

(defun ana-write-reg (reg val)
  "Write 32-bit ANA/HANA encoder register REG (0..255)."
  (declare (type u8 reg) (type u32 val))
  (setf (aref *ana-regs* reg) val)
  nil)

;;; ---- Display controller state sync & framebuffer scan-out ---------------------------------

(defun xgpu-sync-display ()
  (let* ((en (xgpu-r +r-d1grph-enable+))
         (ctl (xgpu-r +r-d1grph-control+))
         (addr (logand (xgpu-r +r-d1grph-addr+) #x1FFFFFFF))
         (pitch (xgpu-r +r-d1grph-pitch+))
         (xs (xgpu-r +r-d1grph-x-start+))
         (ys (xgpu-r +r-d1grph-y-start+))
         (xe (xgpu-r +r-d1grph-x-end+))
         (ye (xgpu-r +r-d1grph-y-end+))
         (w (if (> xe xs) (- xe xs) 1280))
         (h (if (> ye ys) (- ye ys) 720)))
    (declare (type u32 en ctl addr pitch xs ys xe ye w h))
    (setq *xgpu-fb-enabled* (if (and (/= (logand en 1) 0) (/= addr 0)) 1 0)
          *xgpu-fb-addr* addr
          *xgpu-fb-w* (if (and (> w 0) (<= w 1920)) w 1280)
          *xgpu-fb-h* (if (and (> h 0) (<= h 1080)) h 720)
          *xgpu-fb-pitch* (if (> pitch 0) pitch *xgpu-fb-w*)
          *xgpu-fb-tiled* (if (/= (logand ctl #x00010000) 0) 1 0)))
  nil)

(defun xgpu-size ()
  (+ *xgpu-fb-w* (ash *xgpu-fb-h* 16)))

(defun xgpu-tiled-offset (x y pitch)
  "32x32 macrotile byte offset for 32 bpp Xenos surface ([FREE60])."
  (declare (type u32 x y pitch))
  (let* ((tiles-w (max 1 (ash (+ pitch 31) -5)))
         (macro (+ (* (ash y -5) tiles-w) (ash x -5)))
         (micro (ash (logior (ash (logand y 7) 3) (logand x 7)) 2))
         (off (+ (ash macro 12) (ash (logand y 24) 7) (ash (logand x 24) 5) micro)))
    (declare (type u32 tiles-w macro micro off))
    off))

(defun xgpu-pixel (x y)
  "Active D1GRPH front-buffer pixel at (X, Y) as #x00RRGGBB."
  (declare (type u32 x y))
  (if (or (= *xgpu-fb-enabled* 0) (= *xgpu-fb-addr* 0))
      0
      (let* ((byte-off (if (= *xgpu-fb-tiled* 1)
                           (xgpu-tiled-offset x y *xgpu-fb-pitch*)
                           (* (+ x (* y *xgpu-fb-pitch*)) 4)))
             (pa (wrap 32 (+ *xgpu-fb-addr* byte-off))))
        (declare (type u32 byte-off pa))
        (if (< (+ pa 4) +ram-size+)
            (logand (bswap 32 (host-wmem-read32 pa)) #xFFFFFF)
            0))))

(define-picture-hash xgpu-frame-hash (xgpu-size) (x y) (xgpu-pixel x y))

;;; ---- Interrupt & scratch writeback helpers ------------------------------------------------

(defun xgpu-update-irq ()
  (let ((rbbm (logand (xgpu-r +r-rbbm-int-status+) (xgpu-r +r-rbbm-int-cntl+)))
        (cp   (logand (xgpu-r +r-cp-int-status+) (xgpu-r +r-cp-int-cntl+)))
        (vbl  (if (and (/= (logand (xgpu-r +r-d1mode-vblank+) 1) 0)
                       (/= (logand (xgpu-r +r-d1mode-int-mask+) 1) 0))
                  1 0)))
    (declare (type u32 rbbm cp vbl))
    (if (or (/= rbbm 0) (/= cp 0) (/= vbl 0))
        (pci-raise-irq +sb-irq-gpu+)
        (pci-lower-irq +sb-irq-gpu+)))
  nil)

(defun xgpu-scratch-writeback (idx val)
  (declare (type u32 idx val))
  (let ((umsk (xgpu-r +r-scratch-umsk+))
        (saddr (logand (xgpu-r +r-scratch-addr+) #x1FFFFFFC)))
    (declare (type u32 umsk saddr))
    (when (and (logbitp idx umsk) (/= saddr 0) (<= (+ saddr (* idx 4) 4) +ram-size+))
      (xgpu-ram-wr32 (+ saddr (* idx 4)) val)))
  nil)

(defun xgpu-vsync ()
  "Signal 60 Hz display VBlank on D1MODE and assert GPU IRQ when unmasked."
  (setq *xgpu-vbl-count* (wrap 32 (+ *xgpu-vbl-count* 1)))
  (xgpu-set +r-d1mode-vblank+ (logior (xgpu-r +r-d1mode-vblank+) 1))
  (xgpu-update-irq)
  nil)

;;; ---- PM4 Command Processor (CP) ring buffer & indirect buffer execution -------------------

(defun xgpu-ram-rd32 (pa)
  "Read 32-bit big-endian command word from GDDR3 RAM at PA."
  (declare (type u32 pa))
  (let ((a (logand pa #x1FFFFFFC)))
    (declare (type u32 a))
    (if (<= (+ a 4) +ram-size+) (bswap 32 (host-wmem-read32 a)) 0)))

(defun xgpu-ram-wr32 (pa val)
  "Write 32-bit big-endian word VAL to GDDR3 RAM at PA."
  (declare (type u32 pa val))
  (let ((a (logand pa #x1FFFFFFC)))
    (declare (type u32 a))
    (when (<= (+ a 4) +ram-size+)
      (host-wmem-write32 a (bswap 32 val))))
  nil)

(defun xgpu-write-reg-internal (byte-off val)
  (declare (type u32 byte-off val))
  (let ((off (logand byte-off #xFFFC)))
    (declare (type u32 off))
    (cond
      ((= off +r-rbbm-soft-reset+)
       (xgpu-set off val))
      ((= off +r-rbbm-int-ack+)
       (xgpu-set +r-rbbm-int-status+ (logand (xgpu-r +r-rbbm-int-status+) (lognot val)))
       (xgpu-update-irq))
      ((= off +r-cp-int-ack+)
       (xgpu-set +r-cp-int-status+ (logand (xgpu-r +r-cp-int-status+) (lognot val)))
       (xgpu-update-irq))
      ((= off +r-rbbm-int-cntl+)
       (xgpu-set off val) (xgpu-update-irq))
      ((= off +r-cp-int-cntl+)
       (xgpu-set off val) (xgpu-update-irq))
      ((= off +r-d1mode-vblank+)
       ;; Bit 0 W1C acknowledges VBlank interrupt
       (when (logbitp 0 val)
         (xgpu-set off (logand (xgpu-r off) (lognot 1))))
       (xgpu-update-irq))
      ((= off +r-d1mode-int-mask+)
       (xgpu-set off val) (xgpu-update-irq))
      ((and (>= off +r-scratch-reg0+) (<= off +r-scratch-reg7+))
       (xgpu-set off val)
       (xgpu-scratch-writeback (ash (- off +r-scratch-reg0+) -2) val))
      ((= off +r-cp-me-data+)
       (let ((wa (logand (xgpu-r +r-cp-me-waddr+) #xFF)))
         (declare (type u32 wa))
         (setf (aref *xgpu-me-ram* wa) val)
         (xgpu-set +r-cp-me-waddr+ (logand (+ wa 1) #xFF))))
      ((= off +r-cp-rb-rptr-wr+)
       (xgpu-set +r-cp-rb-rptr+ val))
      ((or (= off +r-d1grph-enable+) (= off +r-d1grph-control+) (= off +r-d1grph-addr+)
           (= off +r-d1grph-pitch+) (= off +r-d1grph-x-start+) (= off +r-d1grph-y-start+)
           (= off +r-d1grph-x-end+) (= off +r-d1grph-y-end+))
       (xgpu-set off val)
       (xgpu-sync-display))
      ((= off #x2318) ; RB_COPY_CONTROL (eDRAM resolve kick)
       (xgpu-set off val)
       (setq *xgpu-resolves* (wrap 64 (+ *xgpu-resolves* 1))))
      (t (xgpu-set off val))))
  nil)

(defun xgpu-exec-pm4-stream (base size-words ring-mask start-idx end-idx depth)
  "Execute PM4 packets from GDDR3 BASE (ring buffer when RING-MASK /= 0, else linear IB)."
  (declare (type u32 base size-words ring-mask start-idx end-idx depth) (ignore size-words))
  (let ((idx start-idx)
        (budget +xgpu-cp-max-words+))
    (declare (type u32 idx budget))
    (loop
      (when (or (= idx end-idx) (= budget 0)) (return idx))
      (let* ((hdr (xgpu-ram-rd32 (wrap 32 (+ base (* idx 4)))))
             (ptype (ldb (byte 2 30) hdr))
             (cnt (+ (ldb (byte 14 16) hdr) 1)))
        (declare (type u32 hdr ptype cnt))
        (setq idx (if (/= ring-mask 0) (logand (+ idx 1) ring-mask) (+ idx 1))
              budget (if (> budget 0) (- budget 1) 0)
              *xgpu-cp-packets* (wrap 64 (+ *xgpu-cp-packets* 1)))
        (cond
          ;; Type 0: register write sequence (base register index in bits 14:0, bit 15 = one-reg)
          ((= ptype 0)
           (let ((reg (ldb (byte 15 0) hdr))
                 (one (ldb (byte 1 15) hdr)))
             (declare (type u32 reg one))
             (dotimes (k cnt)
               (when (or (= idx end-idx) (= budget 0)) (return))
               (let ((w (xgpu-ram-rd32 (wrap 32 (+ base (* idx 4))))))
                 (declare (type u32 w))
                 (xgpu-write-reg-internal (wrap 32 (ash reg 2)) w))
               (when (= one 0) (setq reg (logand (+ reg 1) #x3FFF)))
               (setq idx (if (/= ring-mask 0) (logand (+ idx 1) ring-mask) (+ idx 1))
                     budget (- budget 1)))))
          ;; Type 2: filler NOP (zero payload words)
          ((= ptype 2) nil)
          ;; Type 3: PM4 command opcode in bits 15:8
          ((= ptype 3)
           (let ((op (ldb (byte 8 8) hdr))
                 (a0 0) (a1 0) (have-a1 0))
             (declare (type u32 op a0 a1) (type u8 have-a1))
             (when (and (>= cnt 1) (/= idx end-idx))
               (setq a0 (xgpu-ram-rd32 (wrap 32 (+ base (* idx 4)))))
               (when (>= cnt 2)
                 (let ((i1 (if (/= ring-mask 0) (logand (+ idx 1) ring-mask) (+ idx 1))))
                   (declare (type u32 i1))
                   (when (/= i1 end-idx)
                     (setq a1 (xgpu-ram-rd32 (wrap 32 (+ base (* i1 4))))
                           have-a1 1)))))
             (cond
               ((= op +pm4-nop+) nil)
               ((= op +pm4-draw-indx+)
                (setq *xgpu-draws* (wrap 64 (+ *xgpu-draws* 1))))
               ((= op +pm4-mem-write+)
                (when (= have-a1 1) (xgpu-ram-wr32 (logand a0 #x1FFFFFFC) a1)))
               ((= op +pm4-interrupt+)
                (xgpu-set +r-cp-int-status+ (logior (xgpu-r +r-cp-int-status+) #x00080000))
                (xgpu-update-irq))
               ((= op +pm4-event-write+)
                (xgpu-set +r-cp-int-status+ (logior (xgpu-r +r-cp-int-status+) #x00080000))
                (xgpu-update-irq))
               ((and (= op +pm4-indirect-buf+) (< depth 2) (= have-a1 1))
                (let ((ib-base (logand a0 #x1FFFFFFC))
                      (ib-cnt  (logand a1 #x000FFFFF)))
                  (declare (type u32 ib-base ib-cnt))
                  (when (> ib-cnt 0)
                    (xgpu-exec-pm4-stream ib-base ib-cnt 0 0 ib-cnt (+ depth 1)))))
               (t nil))
             ;; Advance past payload words
             (dotimes (k cnt)
               (when (or (= idx end-idx) (= budget 0)) (return))
               (setq idx (if (/= ring-mask 0) (logand (+ idx 1) ring-mask) (+ idx 1))
                     budget (- budget 1)))))
          (t nil))))
    idx))

(defun xgpu-process-ring ()
  "Process pending PM4 packets in the CP ring buffer between CP_RB_RPTR and CP_RB_WPTR."
  (let* ((me-cntl (xgpu-r +r-cp-me-cntl+))
         (rb-base (logand (xgpu-r +r-cp-rb-base+) #x1FFFFFFC))
         (rb-cntl (xgpu-r +r-cp-rb-cntl+))
         (sz-log2 (logand rb-cntl #x3F))
         (rptr    (xgpu-r +r-cp-rb-rptr+))
         (wptr    (xgpu-r +r-cp-rb-wptr+)))
    (declare (type u32 me-cntl rb-base rb-cntl sz-log2 rptr wptr))
    ;; Execute when ME is not halted (bit 28 clear) and ring size is valid (1..20 -> 2..2^21 dwords)
    (when (and (= (logand me-cntl #x10000000) 0)
               (/= rb-base 0) (>= sz-log2 1) (<= sz-log2 20) (/= rptr wptr))
      (let* ((nwords (ash 1 (+ sz-log2 1)))
             (mask (- nwords 1))
             (nrptr (xgpu-exec-pm4-stream rb-base nwords mask
                                          (logand rptr mask) (logand wptr mask) 0)))
        (declare (type u32 nwords mask nrptr))
        (xgpu-set +r-cp-rb-rptr+ nrptr)
        ;; Write back RPTR to GDDR3 RAM when RB_NO_UPDATE (bit 27) is clear
        (let ((raddr (logand (xgpu-r +r-cp-rb-rptr-addr+) #x1FFFFFFC)))
          (declare (type u32 raddr))
          (when (and (= (logand rb-cntl #x08000000) 0) (/= raddr 0))
            (xgpu-ram-wr32 raddr nrptr))))))
  nil)

;;; ---- Reset & external MMIO entry points (0xEC800000, 64 KiB) ------------------------------

(defun xgpu-reset ()
  (dotimes (i 16384) (setf (aref *xgpu-regs* i) 0))
  (dotimes (i 256) (setf (aref *xgpu-me-ram* i) 0))
  (ana-reset)
  ;; Default idle status: 64 free FIFO slots, GPU idle; 10 MiB eDRAM info
  (xgpu-set +r-rbbm-status+ #x00000040)
  (xgpu-set #x2200 (logior #x0000000A (ash (hw-rev-xenos-rev) 24)))
  (xgpu-set +r-d1grph-x-end+ 1280)
  (xgpu-set +r-d1grph-y-end+ 720)
  (xgpu-set +r-d1grph-pitch+ 1280)
  (setq *xgpu-fb-addr* 0
        *xgpu-fb-w* 1280
        *xgpu-fb-h* 720
        *xgpu-fb-pitch* 1280
        *xgpu-fb-enabled* 0
        *xgpu-fb-tiled* 0
        *xgpu-vbl-count* 0
        *xgpu-cp-packets* 0
        *xgpu-draws* 0
        *xgpu-resolves* 0)
  nil)

(defun xgpu-read-le32 (off)
  (declare (type u32 off))
  (cond
    ((= off +r-rbbm-status+) #x00000040)
    ((= off +r-cp-stat+) 0)
    ((= off +r-cp-me-data+)
     (let* ((ra (logand (xgpu-r +r-cp-me-raddr+) #xFF))
            (v (aref *xgpu-me-ram* ra)))
       (declare (type u32 ra v))
       (xgpu-set +r-cp-me-raddr+ (logand (+ ra 1) #xFF))
       v))
    (t (xgpu-r off))))

(defun xgpu-read (off bytes)
  (declare (type u64 off) (type u32 bytes))
  (let* ((o (wrap 32 (logand off #xFFFF)))
         (be-w (bswap 32 (xgpu-read-le32 (logand o #xFFFC)))))
    (declare (type u32 o be-w))
    (case bytes
      (4 be-w)
      (2 (wrap 16 (ash be-w (- (* 8 (- 2 (logand o 2)))))))
      (t (wrap 8  (ash be-w (- (* 8 (- 3 (logand o 3))))))))))

(defun xgpu-write (off bytes v)
  (declare (type u64 off v) (type u32 bytes))
  (let* ((o (wrap 32 (logand off #xFFFF)))
         (reg (logand o #xFFFC))
         (le-v (if (or (= reg +r-rbbm-int-ack+) (= reg +r-cp-int-ack+) (= reg +r-d1mode-vblank+))
                   (mmio-le32-w1c o bytes v)
                   (mmio-le32-merge (xgpu-r reg) o bytes v))))
    (declare (type u32 o reg le-v))
    (xgpu-write-reg-internal reg le-v)
    (when (= reg +r-cp-rb-wptr+)
      (xgpu-process-ring)))
  nil)

(defun say-xgpu ()
  (say 1 "x360: xgpu: fb=" (hex *xgpu-fb-addr* 8) " " (udec *xgpu-fb-w*) "x" (udec *xgpu-fb-h*)
       " en=" (udec *xgpu-fb-enabled*) " vbl=" (udec *xgpu-vbl-count*)
       " cp-pkts=" (udec *xgpu-cp-packets*) " draws=" (udec *xgpu-draws*)
       " resolves=" (udec *xgpu-resolves*))
  nil)
