;;;; qvss.lisp - DEC VAXstation I/II QVSS (VCB01) monochrome framebuffer, cursor, mouse, and LK201 keyboard.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [SIMH] (VAX/vax_qvss.c) and [QVSS] *(unverified)* (VCB01 Video Subsystem Technical Manual):
;;;;   64-byte 16-bit Q-bus register window (QVSS-READ / QVSS-WRITE):
;;;;     00h  CRT-ADDR  MC6845-style CRT controller index (0..15)
;;;;     02h  CRT-DATA  CRT controller data register
;;;;     04h  CUR-X     16x16 hardware cursor X coordinate (bits 10:0)
;;;;     06h  CUR-Y     16x16 hardware cursor Y coordinate (bits 10:0)
;;;;     08h  CSR       QVSS Control/Status (CUR-EN 0, VIDEO-EN 2, VSYNC-IE 4, VSYNC 5 W1C,
;;;;                    VIDEO-MODE 6, MEM-EN 7, KBD-IE 8, MOUSE-IE 9, MOUSE-CHG 10 W1C)
;;;;     0Ah  CUR-IDX   Hardware cursor bitmap row index (0..15)
;;;;     0Ch  CUR-PAT   Hardware cursor 16-bit row pattern (auto-increments CUR-IDX)
;;;;     10h  MOUSE-X   VSxxx-AA mouse X position
;;;;     12h  MOUSE-Y   VSxxx-AA mouse Y position
;;;;     14h  MOUSE-BTN VSxxx-AA mouse button mask (bits 2:0 = L/M/R)
;;;;     18h  KBD-CSR   LK201 keyboard UART status (RX-IE 6, RX-RDY 7 RO, TX-IE 14, TX-RDY 15 RO)
;;;;     1Ah  KBD-DATA  LK201 keyboard RX pop (RO) / TX push (WO)
;;;;
;;;; Default 1024x864 1-bpp monochrome framebuffer (128 bytes/scanline, 256 KiB VRAM).
;;;; DEV-IRQ bits: 0 = VSYNC, 1 = LK201 Keyboard, 2 = Mouse.

(in-package :dev.video.vt11)

;; QVSS CSR bits
(defconstant +qvss-vsync-ie+  #x0010)
(defconstant +qvss-vsync+     #x0020)
(defconstant +qvss-kbd-ie+    #x0100)
(defconstant +qvss-mouse-ie+  #x0200)
(defconstant +qvss-mouse-chg+ #x0400)

;; LK201 keyboard CSR bits
(defconstant +kbd-rx-ie+  #x0040)
(defconstant +kbd-rx-rdy+ #x0080)
(defconstant +kbd-tx-ie+  #x4000)
(defconstant +kbd-tx-rdy+ #x8000)

(defstruct (qvss (:include dev) (:conc-name qvss-))
  ;; 1024x864 1-bpp monochrome framebuffer geometry
  (fb-addr 0 :type u64)
  (width 1024 :type u32)
  (height 864 :type u32)
  (stride 128 :type u32)
  (vram-size #x40000 :type u32)
  ;; CRT controller (16 registers)
  (crt-addr 0 :type u16)
  (crt-regs (make-array 16 :element-type 'u16 :initial-element 0) :type (simple-array u16 (16)))
  ;; Hardware 16x16 cursor
  (cur-x 0 :type u16)
  (cur-y 0 :type u16)
  (cur-idx 0 :type u16)
  (cur-pat-arr (make-array 16 :element-type 'u16 :initial-element 0) :type (simple-array u16 (16)))
  ;; Control/Status
  (csr 0 :type u16)
  ;; VSxxx-AA 3-button mouse
  (mouse-x 0 :type u16)
  (mouse-y 0 :type u16)
  (mouse-btn 0 :type u16)
  ;; LK201 keyboard UART + 16-byte RX/TX FIFOs
  (kbd-csr +kbd-tx-rdy+ :type u16)
  (kbd-rx (make-array 16 :element-type 'u8 :initial-element 0) :type (simple-array u8 (16)))
  (kbd-rx-head 0 :type u32)
  (kbd-rx-cnt 0 :type u32)
  (kbd-tx (make-array 16 :element-type 'u8 :initial-element 0) :type (simple-array u8 (16)))
  (kbd-tx-head 0 :type u32)
  (kbd-tx-cnt 0 :type u32)
  ;; 60 Hz VSYNC timing
  (cpu-hz 1000000 :type u32)
  (vsync-acc 0 :type u64)
  (frames 0 :type u64))

(defun qvss-refresh-irq (q)
  (declare (type qvss q))
  (let* ((csr (qvss-csr q))
         (kcs (qvss-kbd-csr q))
         (vsync-irq (and (/= (logand csr +qvss-vsync-ie+) 0) (/= (logand csr +qvss-vsync+) 0)))
         (kbd-irq (or (and (/= (logand kcs +kbd-rx-ie+) 0) (/= (logand kcs +kbd-rx-rdy+) 0))
                      (and (/= (logand csr +qvss-kbd-ie+) 0) (/= (logand kcs +kbd-rx-rdy+) 0))
                      (and (/= (logand kcs +kbd-tx-ie+) 0) (/= (logand kcs +kbd-tx-rdy+) 0))))
         (mouse-irq (and (/= (logand csr +qvss-mouse-ie+) 0) (/= (logand csr +qvss-mouse-chg+) 0))))
    (declare (type u16 csr kcs))
    (setf (dev-irq q) (logior (if vsync-irq 1 0) (if kbd-irq 2 0) (if mouse-irq 4 0))))
  nil)

(defun qvss-set-fb (q addr width height)
  (declare (type qvss q) (type u64 addr) (type u32 width height))
  (setf (qvss-fb-addr q) addr
        (qvss-width q) width
        (qvss-height q) height
        (qvss-stride q) (ash (+ width 7) -3))
  nil)

(defun qvss-set-freq (q cpu-hz)
  (declare (type qvss q) (type u32 cpu-hz))
  (setf (qvss-cpu-hz q) (max 1 cpu-hz))
  nil)

(defun qvss-mouse-move (q x y buttons)
  "Update VSxxx-AA mouse position (X, Y) and 3-bit button mask; latch MOUSE-CHG IRQ."
  (declare (type qvss q) (type u32 x y buttons))
  (setf (qvss-mouse-x q) (wrap 16 (logand x #x7FF))
        (qvss-mouse-y q) (wrap 16 (logand y #x7FF))
        (qvss-mouse-btn q) (wrap 16 (logand buttons #x07))
        (qvss-csr q) (logior (qvss-csr q) +qvss-mouse-chg+))
  (qvss-refresh-irq q)
  nil)

(defun qvss-kbd-push (q byte)
  "Push received LK201 keyboard scan code BYTE into RX FIFO -> 1 accepted, 0 full."
  (declare (type qvss q) (type u32 byte))
  (if (>= (qvss-kbd-rx-cnt q) 16)
      0
      (let ((tail (logand (+ (qvss-kbd-rx-head q) (qvss-kbd-rx-cnt q)) 15)))
        (declare (type u32 tail))
        (setf (aref (qvss-kbd-rx q) tail) (wrap 8 (logand byte #xFF))
              (qvss-kbd-rx-cnt q) (+ (qvss-kbd-rx-cnt q) 1)
              (qvss-kbd-csr q) (logior (qvss-kbd-csr q) +kbd-rx-rdy+))
        (qvss-refresh-irq q)
        1)))

(defun qvss-kbd-take (q)
  "Pop oldest LK201 command byte sent by host -> byte + 256, or 0 when empty."
  (declare (type qvss q))
  (if (= (qvss-kbd-tx-cnt q) 0)
      0
      (let ((b (aref (qvss-kbd-tx q) (qvss-kbd-tx-head q))))
        (declare (type u8 b))
        (setf (qvss-kbd-tx-head q) (logand (+ (qvss-kbd-tx-head q) 1) 15)
              (qvss-kbd-tx-cnt q) (- (qvss-kbd-tx-cnt q) 1))
        (+ b 256))))

(defun qvss-kbd-data-read (q)
  (declare (type qvss q))
  (if (= (qvss-kbd-rx-cnt q) 0)
      0
      (let ((b (aref (qvss-kbd-rx q) (qvss-kbd-rx-head q))))
        (declare (type u8 b))
        (setf (qvss-kbd-rx-head q) (logand (+ (qvss-kbd-rx-head q) 1) 15)
              (qvss-kbd-rx-cnt q) (- (qvss-kbd-rx-cnt q) 1))
        (when (= (qvss-kbd-rx-cnt q) 0)
          (setf (qvss-kbd-csr q) (logand (qvss-kbd-csr q) (logxor #xFFFF +kbd-rx-rdy+))))
        (qvss-refresh-irq q)
        b)))

(defun qvss-kbd-data-write (q written)
  (declare (type qvss q) (type u16 written))
  (when (< (qvss-kbd-tx-cnt q) 16)
    (let ((tail (logand (+ (qvss-kbd-tx-head q) (qvss-kbd-tx-cnt q)) 15)))
      (declare (type u32 tail))
      (setf (aref (qvss-kbd-tx q) tail) (wrap 8 (logand written #xFF))
            (qvss-kbd-tx-cnt q) (+ (qvss-kbd-tx-cnt q) 1))))
  (setf (qvss-kbd-csr q) (logior (qvss-kbd-csr q) +kbd-tx-rdy+))
  (qvss-refresh-irq q)
  nil)

(defdevice qvss :size 64 :width 16 :order :le :lanes t :state (qvss q :declared t) :rest 0)

(defdevreg qvss crt-addr #x00 :keep #x000F)
(defdevreg qvss crt-data #x02 :keep 0
  :read (aref (qvss-crt-regs q) (logand (qvss-crt-addr q) #x0F))
  :write ((let ((idx (logand (qvss-crt-addr q) #x0F)))
            (declare (type u32 idx))
            (setf (aref (qvss-crt-regs q) idx) (wrap 16 (dev-merge (aref (qvss-crt-regs q) idx) v mask))))))
(defdevreg qvss cur-x    #x04 :keep #x07FF)
(defdevreg qvss cur-y    #x06 :keep #x07FF)
(defdevreg qvss csr      #x08
  :fields ((cur-en 0 1) (video-en 2 1) (vsync-ie 4 1) (vsync 5 1 :w1c)
           (video-mode 6 1) (mem-en 7 1) (kbd-ie 8 1) (mouse-ie 9 1) (mouse-chg 10 1 :w1c))
  :write ((qvss-refresh-irq q)))
(defdevreg qvss cur-idx  #x0A :keep #x000F)
(defdevreg qvss cur-pat  #x0C :keep 0
  :read (aref (qvss-cur-pat-arr q) (logand (qvss-cur-idx q) #x0F))
  :write ((let ((idx (logand (qvss-cur-idx q) #x0F)))
            (declare (type u32 idx))
            (setf (aref (qvss-cur-pat-arr q) idx) (wrap 16 (dev-merge (aref (qvss-cur-pat-arr q) idx) v mask))
                  (qvss-cur-idx q) (wrap 16 (logand (+ idx 1) #x0F))))))
(defdevreg qvss mouse-x   #x10 :access :ro)
(defdevreg qvss mouse-y   #x12 :access :ro)
(defdevreg qvss mouse-btn #x14 :access :ro)
(defdevreg qvss kbd-csr   #x18 :reset #x8000
  :fields ((rx-ie 6 1) (rx-rdy 7 1 :ro) (tx-ie 14 1) (tx-rdy 15 1 :ro))
  :write ((qvss-refresh-irq q)))
(defdevreg qvss kbd-data  #x1A :keep 0
  :read (qvss-kbd-data-read q) :read-acts t
  :write ((qvss-kbd-data-write q written)))

(define-device-access qvss)

(defun qvss-reset (q)
  (declare (type qvss q))
  (dev-reset q)
  (qvss-registers-reset q)
  (dotimes (i 16)
    (setf (aref (qvss-crt-regs q) i) 0
          (aref (qvss-cur-pat-arr q) i) 0))
  (setf (qvss-mouse-x q) 0 (qvss-mouse-y q) 0 (qvss-mouse-btn q) 0
        (qvss-kbd-rx-head q) 0 (qvss-kbd-rx-cnt q) 0
        (qvss-kbd-tx-head q) 0 (qvss-kbd-tx-cnt q) 0
        (qvss-vsync-acc q) 0 (qvss-frames q) 0)
  (qvss-refresh-irq q)
  nil)

(defun qvss-tick (q cycles)
  (declare (type qvss q) (type u32 cycles))
  (when (> cycles 0)
    (let* ((hz (max 1 (qvss-cpu-hz q)))
           (acc (+ (qvss-vsync-acc q) (* 60 cycles)))
           (ticks (floor acc hz)))
      (declare (type u32 hz) (type u64 acc ticks))
      (setf (qvss-vsync-acc q) (mod acc hz))
      (when (> ticks 0)
        (setf (qvss-frames q) (+ (qvss-frames q) ticks)
              (qvss-csr q) (logior (qvss-csr q) +qvss-vsync+))
        (qvss-refresh-irq q))))
  nil)

(defun qvss-irq-p (q) (declare (type qvss q)) (/= (dev-irq q) 0))
