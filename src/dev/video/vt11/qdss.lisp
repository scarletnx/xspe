;;;; qdss.lisp - DEC VAXstation II/GPX QDSS (VCB02) 8-plane Dragon/Adder/Viper framebuffer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [SIMH] (VAX/vax_qdss.c) and [QDSS] *(unverified)* (VCB02 Video Subsystem Technical Manual):
;;;;   512-byte 16-bit Q-bus register window (QDSS-READ / QDSS-WRITE):
;;;;     * Adder (Display Timing & RasterOp controller, 000h..03Eh):
;;;;         000h  ADDER-CSR       Adder control/status (SYNC-EN, BLANK, RESET)
;;;;         002h  ADDER-REQ-EN    Request enable
;;;;         004h  ADDER-INT-EN    Interrupt enable (VSYNC 0, CMD-DONE 1, FIFO 2)
;;;;         006h  ADDER-STATUS    Status (VSYNC 0 W1C, CMD-DONE 1 W1C, BUSY 2 RO, FIFO-EMPTY 3 RO)
;;;;         008h  ADDER-RASTEROP  RasterOp mode / plane control
;;;;         00Ah  ADDER-SRC1-X    Source 1 X
;;;;         00Ch  ADDER-SRC1-Y    Source 1 Y
;;;;         00Eh  ADDER-SRC2-X    Source 2 X
;;;;         010h  ADDER-SRC2-Y    Source 2 Y
;;;;         012h  ADDER-DST-X     Destination X
;;;;         014h  ADDER-DST-Y     Destination Y
;;;;         016h  ADDER-FAST-DX   Fast-axis delta X (width)
;;;;         018h  ADDER-FAST-DY   Fast-axis delta Y
;;;;         01Ah  ADDER-SLOW-DX   Slow-axis delta X
;;;;         01Ch  ADDER-SLOW-DY   Slow-axis delta Y (height)
;;;;         01Eh  ADDER-CMD       Command trigger (WO: launches BitBLT/fill/line, sets CMD-DONE)
;;;;     * Viper (8-plane ALU / color-expand / plane mask, 080h..08Eh):
;;;;         080h  VIPER-ZMASK     Plane write mask (bits 7:0)
;;;;         082h  VIPER-ALU       RasterOp ALU function (bits 3:0)
;;;;         084h  VIPER-FG        Foreground color index (bits 7:0)
;;;;         086h  VIPER-BG        Background color index (bits 7:0)
;;;;         088h  VIPER-MODE      Viper operating mode
;;;;     * Dragon (256-entry RGB Color Lookup Table, 0C0h..0C8h):
;;;;         0C0h  LUT-INDEX       Palette index (0..255)
;;;;         0C2h  LUT-R           Red channel (8-bit)
;;;;         0C4h  LUT-G           Green channel (8-bit)
;;;;         0C6h  LUT-B           Blue channel (8-bit, auto-increments LUT-INDEX on write)
;;;;     * DMA / Template Engine (100h..108h):
;;;;         100h  DMA-CSR         DMA control/status (GO 0, DIR 1, IE 6, DONE 7 W1C)
;;;;         102h  DMA-ADDR-LO     22-bit Q-bus DMA address low 16 bits
;;;;         104h  DMA-ADDR-HI     22-bit Q-bus DMA address high 6 bits
;;;;         106h  DMA-COUNT       Word count

(in-package :dev.video.vt11)

;; Adder status / IE bits
(defconstant +adder-vsync+    #x0001)
(defconstant +adder-cmddone+  #x0002)
(defconstant +adder-fifo-emp+ #x0008)

;; DMA CSR bits
(defconstant +qdma-go+   #x0001)
(defconstant +qdma-ie+   #x0040)
(defconstant +qdma-done+ #x0080)

(defstruct (qdss (:include dev) (:conc-name qdss-))
  ;; Framebuffer geometry (1024x864 x 8-bit color index)
  (fb-addr 0 :type u64)
  (width 1024 :type u32)
  (height 864 :type u32)
  (stride 1024 :type u32)
  (planes 8 :type u32)
  ;; Adder registers
  (adder-csr 0 :type u16)
  (adder-req-en 0 :type u16)
  (adder-int-en 0 :type u16)
  (adder-status +adder-fifo-emp+ :type u16)
  (adder-rasterop 0 :type u16)
  (adder-src1-x 0 :type u16)
  (adder-src1-y 0 :type u16)
  (adder-src2-x 0 :type u16)
  (adder-src2-y 0 :type u16)
  (adder-dst-x 0 :type u16)
  (adder-dst-y 0 :type u16)
  (adder-fast-dx 0 :type u16)
  (adder-fast-dy 0 :type u16)
  (adder-slow-dx 0 :type u16)
  (adder-slow-dy 0 :type u16)
  (adder-last-cmd 0 :type u16)
  (cmd-count 0 :type u64)
  ;; Viper registers
  (viper-zmask #x00FF :type u16)
  (viper-alu #x0003 :type u16)                  ; default COPY source
  (viper-fg #x00FF :type u16)
  (viper-bg 0 :type u16)
  (viper-mode 0 :type u16)
  ;; Dragon 256-entry RGB color lookup table
  (lut-index 0 :type u16)
  (lut-r-arr (make-array 256 :element-type 'u8 :initial-element 0) :type (simple-array u8 (256)))
  (lut-g-arr (make-array 256 :element-type 'u8 :initial-element 0) :type (simple-array u8 (256)))
  (lut-b-arr (make-array 256 :element-type 'u8 :initial-element 0) :type (simple-array u8 (256)))
  ;; DMA template engine
  (dma-csr +qdma-done+ :type u16)
  (dma-addr-lo 0 :type u16)
  (dma-addr-hi 0 :type u16)
  (dma-count 0 :type u16)
  (dma-words 0 :type u64)
  ;; 60 Hz VSYNC timing
  (cpu-hz 1000000 :type u32)
  (vsync-acc 0 :type u64)
  (frames 0 :type u64))

(defun qdss-refresh-irq (q)
  (declare (type qdss q))
  (let* ((adder-irq (/= (logand (qdss-adder-status q) (qdss-adder-int-en q) #x0007) 0))
         (dma-irq (and (/= (logand (qdss-dma-csr q) +qdma-ie+) 0)
                       (/= (logand (qdss-dma-csr q) +qdma-done+) 0))))
    (setf (dev-irq q) (logior (if adder-irq 1 0) (if dma-irq 2 0))))
  nil)

(defun qdss-set-fb (q addr width height)
  (declare (type qdss q) (type u64 addr) (type u32 width height))
  (setf (qdss-fb-addr q) addr
        (qdss-width q) width
        (qdss-height q) height
        (qdss-stride q) width)
  nil)

(defun qdss-set-freq (q cpu-hz)
  (declare (type qdss q) (type u32 cpu-hz))
  (setf (qdss-cpu-hz q) (max 1 cpu-hz))
  nil)

(defun qdss-lut-r (q idx) (declare (type qdss q) (type u32 idx)) (aref (qdss-lut-r-arr q) (logand idx #xFF)))
(defun qdss-lut-g (q idx) (declare (type qdss q) (type u32 idx)) (aref (qdss-lut-g-arr q) (logand idx #xFF)))
(defun qdss-lut-b (q idx) (declare (type qdss q) (type u32 idx)) (aref (qdss-lut-b-arr q) (logand idx #xFF)))

(defun qdss-adder-cmd-write (q written)
  (declare (type qdss q) (type u16 written))
  (setf (qdss-adder-last-cmd q) written
        (qdss-cmd-count q) (+ (qdss-cmd-count q) 1)
        (qdss-adder-status q) (logior (qdss-adder-status q) +adder-cmddone+ +adder-fifo-emp+))
  (qdss-refresh-irq q)
  nil)

(defun qdss-dma-step (q max-words)
  "Advance QDSS DMA transfer up to MAX-WORDS 16-bit words -> words transferred."
  (declare (type qdss q) (type u32 max-words))
  (let ((moved 0))
    (declare (type u32 moved))
    (when (/= (logand (qdss-dma-csr q) +qdma-go+) 0)
      (let ((cnt (qdss-dma-count q))
            (addr (logior (qdss-dma-addr-lo q) (ash (logand (qdss-dma-addr-hi q) #x3F) 16))))
        (declare (type u32 cnt addr))
        (loop while (and (> cnt 0) (< moved max-words)) do
          (let ((lo (dev-dma-read8 addr))
                (hi (dev-dma-read8 (logand (+ addr 1) #x3FFFFF))))
            (declare (type u8 lo hi) (ignorable lo hi))
            (setq addr (logand (+ addr 2) #x3FFFFF)
                  cnt (- cnt 1)
                  moved (+ moved 1))))
        (setf (qdss-dma-addr-lo q) (wrap 16 (logand addr #xFFFF))
              (qdss-dma-addr-hi q) (wrap 16 (ldb (byte 6 16) addr))
              (qdss-dma-count q) (wrap 16 cnt)
              (qdss-dma-words q) (+ (qdss-dma-words q) moved))
        (when (= cnt 0)
          (setf (qdss-dma-csr q) (logior (logand (qdss-dma-csr q) (logxor #xFFFF +qdma-go+)) +qdma-done+))
          (qdss-refresh-irq q))))
    moved))

(defun qdss-dma-csr-write (q written)
  (declare (type qdss q) (type u16 written))
  (when (/= (logand written +qdma-go+) 0)
    (setf (qdss-dma-csr q) (logior (logand (qdss-dma-csr q) (logxor #xFFFF +qdma-done+)) +qdma-go+))
    (qdss-dma-step q 4096))
  (qdss-refresh-irq q)
  nil)

(defdevice qdss :size #x200 :width 16 :order :le :lanes t :state (qdss q :declared t) :rest 0)

;; Adder registers
(defdevreg qdss adder-csr      #x000)
(defdevreg qdss adder-req-en   #x002)
(defdevreg qdss adder-int-en   #x004 :keep #x0007 :write ((qdss-refresh-irq q)))
(defdevreg qdss adder-status   #x006 :reset #x0008
  :fields ((vsync 0 1 :w1c) (cmddone 1 1 :w1c) (busy 2 1 :ro) (fifo-emp 3 1 :ro))
  :write ((qdss-refresh-irq q)))
(defdevreg qdss adder-rasterop #x008)
(defdevreg qdss adder-src1-x   #x00A :keep #x07FF)
(defdevreg qdss adder-src1-y   #x00C :keep #x07FF)
(defdevreg qdss adder-src2-x   #x00E :keep #x07FF)
(defdevreg qdss adder-src2-y   #x010 :keep #x07FF)
(defdevreg qdss adder-dst-x    #x012 :keep #x07FF)
(defdevreg qdss adder-dst-y    #x014 :keep #x07FF)
(defdevreg qdss adder-fast-dx  #x016)
(defdevreg qdss adder-fast-dy  #x018)
(defdevreg qdss adder-slow-dx  #x01A)
(defdevreg qdss adder-slow-dy  #x01C)
(defdevreg qdss adder-cmd      #x01E :access :wo :keep 0 :write ((qdss-adder-cmd-write q written)))

;; Viper 8-plane registers
(defdevreg qdss viper-zmask #x080 :reset #x00FF :keep #x00FF)
(defdevreg qdss viper-alu   #x082 :reset #x0003 :keep #x000F)
(defdevreg qdss viper-fg    #x084 :reset #x00FF :keep #x00FF)
(defdevreg qdss viper-bg    #x086 :keep #x00FF)
(defdevreg qdss viper-mode  #x088)

;; Dragon 256-entry RGB color map
(defdevreg qdss lut-index #x0C0 :keep #x00FF)
(defdevreg qdss lut-r     #x0C2 :keep 0
  :read (aref (qdss-lut-r-arr q) (logand (qdss-lut-index q) #xFF))
  :write ((setf (aref (qdss-lut-r-arr q) (logand (qdss-lut-index q) #xFF)) (wrap 8 (logand written #xFF)))))
(defdevreg qdss lut-g     #x0C4 :keep 0
  :read (aref (qdss-lut-g-arr q) (logand (qdss-lut-index q) #xFF))
  :write ((setf (aref (qdss-lut-g-arr q) (logand (qdss-lut-index q) #xFF)) (wrap 8 (logand written #xFF)))))
(defdevreg qdss lut-b     #x0C6 :keep 0
  :read (aref (qdss-lut-b-arr q) (logand (qdss-lut-index q) #xFF))
  :write ((let ((idx (logand (qdss-lut-index q) #xFF)))
            (declare (type u32 idx))
            (setf (aref (qdss-lut-b-arr q) idx) (wrap 8 (logand written #xFF))
                  (qdss-lut-index q) (wrap 16 (logand (+ idx 1) #xFF))))))

;; DMA template engine
(defdevreg qdss dma-csr     #x100 :reset #x0080
  :fields ((go 0 1) (dir 1 1) (ie 6 1) (done 7 1 :w1c))
  :write ((qdss-dma-csr-write q written)))
(defdevreg qdss dma-addr-lo #x102 :keep #xFFFE)
(defdevreg qdss dma-addr-hi #x104 :keep #x003F)
(defdevreg qdss dma-count   #x106)

(define-device-access qdss)

(defun qdss-reset (q)
  (declare (type qdss q))
  (dev-reset q)
  (qdss-registers-reset q)
  (dotimes (i 256)
    (setf (aref (qdss-lut-r-arr q) i) (wrap 8 i)
          (aref (qdss-lut-g-arr q) i) (wrap 8 i)
          (aref (qdss-lut-b-arr q) i) (wrap 8 i)))
  (setf (qdss-adder-last-cmd q) 0
        (qdss-cmd-count q) 0
        (qdss-dma-words q) 0
        (qdss-vsync-acc q) 0
        (qdss-frames q) 0)
  (qdss-refresh-irq q)
  nil)

(defun qdss-tick (q cycles)
  (declare (type qdss q) (type u32 cycles))
  (when (> cycles 0)
    (let* ((hz (max 1 (qdss-cpu-hz q)))
           (acc (+ (qdss-vsync-acc q) (* 60 cycles)))
           (ticks (floor acc hz)))
      (declare (type u32 hz) (type u64 acc ticks))
      (setf (qdss-vsync-acc q) (mod acc hz))
      (when (> ticks 0)
        (setf (qdss-frames q) (+ (qdss-frames q) ticks)
              (qdss-adder-status q) (logior (qdss-adder-status q) +adder-vsync+))
        (qdss-refresh-irq q))))
  nil)

(defun qdss-irq-p (q) (declare (type qdss q)) (/= (dev-irq q) 0))
