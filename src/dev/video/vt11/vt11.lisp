;;;; vt11.lisp - DEC VT11 / VS60 vector display processor (DPC, status, display-list engine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [SIMH] (PDP11/pdp11_vt.c, display/vt11.c), [VT11] *(unverified)*, and [VS60] *(unverified)*:
;;;;   00h  DPC     Display Program Counter (RW; write starts/restarts display processor)
;;;;   02h  STATUS  Display Parameter / Status Register (intensity, mode, stop, light-pen, blink, line type)
;;;;   04h  XPOS    Beam X position (10-bit 0..1023)
;;;;   06h  YPOS    Beam Y position (10-bit 0..1023)
;;;;   08h  NAME    VS60 Name / Character register
;;;;   0Ah  REL     VS60 Relocation / extended DPC bits 17:16
;;;;   0Ch  LPX     Light-Pen X hit coordinate (RO)
;;;;   0Eh  LPY     Light-Pen Y hit coordinate (RO)
;;;;
;;;; Display-list instruction format (16-bit words fetched at DPC):
;;;;   Bit 15 = 1 (Control):
;;;;     100 xxx mmm ...  Set Graphic Mode (0=Char, 1=ShortVec, 2=LongVec, 3=Point, 4=GraphX, 5=GraphY, 6=RelPt)
;;;;     101 0 ...        Load Status Register A (intensity 2:0, LP-IE 3, blink 4, line-type 6:5, italics 7)
;;;;     101 1 ...        Load Status Register B (graphplot increment 5:0)
;;;;     110 ...          DJMP (next 16-bit word is new DPC)
;;;;     111 ...          DNOP / DSTOP (bit 10=1 -> stop + stop interrupt; bit 9=1 -> VS60 push/return)
;;;;   Bit 15 = 0 (Data): interpreted per active graphic mode, emitting primitives into 256-entry ring.

(in-package :dev.video.vt11)

;; Graphic modes
(defconstant +vt-mode-char+   0)
(defconstant +vt-mode-svec+   1)
(defconstant +vt-mode-lvec+   2)
(defconstant +vt-mode-point+  3)
(defconstant +vt-mode-gx+     4)
(defconstant +vt-mode-gy+     5)
(defconstant +vt-mode-rpoint+ 6)

;; Emitted primitive types
(defconstant +vt-prim-point+  1)
(defconstant +vt-prim-vector+ 2)
(defconstant +vt-prim-char+   3)

(defconstant +vt-max-prims+ 256)

;; Status flags
(defconstant +vt-st-stop+   #x8000)
(defconstant +vt-st-lphit+  #x4000)
(defconstant +vt-st-lpie+   #x0008)
(defconstant +vt-st-stpie+  #x0100)

(defstruct (vt11 (:include dev) (:conc-name vt11-))
  (dpc 0 :type u16)
  (status +vt-st-stop+ :type u16)
  (xpos 0 :type u16)
  (ypos 0 :type u16)
  (name 0 :type u16)
  (rel 0 :type u16)
  (lpx 0 :type u16)
  (lpy 0 :type u16)
  ;; Display processor internal state
  (running 0 :type u8)
  (mode +vt-mode-char+ :type u8)
  (intensity 4 :type u8)                        ; 0..7
  (line-type 0 :type u8)                        ; 0=solid, 1=long dash, 2=short dash, 3=dot-dash
  (blink 0 :type u8)
  (graph-inc 1 :type u16)
  ;; 2-word instruction latch (Long Vector / Point modes)
  (word-phase 0 :type u8)
  (word0 0 :type u16)
  ;; Light pen input state
  (lp-active 0 :type u8)
  (lp-in-x 0 :type u16)
  (lp-in-y 0 :type u16)
  ;; VS60 8-level subroutine return stack
  (stack (make-array 8 :element-type 'u16 :initial-element 0) :type (simple-array u16 (8)))
  (sp 0 :type u32)
  ;; 256-entry rendered primitive ring
  (prim-cnt 0 :type u32)
  (p-type (make-array 256 :element-type 'u8 :initial-element 0) :type (simple-array u8 (256)))
  (p-x0 (make-array 256 :element-type 'u16 :initial-element 0) :type (simple-array u16 (256)))
  (p-y0 (make-array 256 :element-type 'u16 :initial-element 0) :type (simple-array u16 (256)))
  (p-x1 (make-array 256 :element-type 'u16 :initial-element 0) :type (simple-array u16 (256)))
  (p-y1 (make-array 256 :element-type 'u16 :initial-element 0) :type (simple-array u16 (256)))
  (p-attr (make-array 256 :element-type 'u16 :initial-element 0) :type (simple-array u16 (256)))
  (ticks 0 :type u64))

(defun vt11-refresh-irq (v)
  (declare (type vt11 v))
  (let* ((st (vt11-status v))
         (stop-irq (and (/= (logand st +vt-st-stop+) 0) (/= (logand st +vt-st-stpie+) 0)))
         (lp-irq (and (/= (logand st +vt-st-lphit+) 0) (/= (logand st +vt-st-lpie+) 0))))
    (declare (type u16 st))
    (setf (dev-irq v) (logior (if stop-irq 1 0) (if lp-irq 2 0))))
  nil)

(defun vt11-prim-count (v) (declare (type vt11 v)) (vt11-prim-cnt v))
(defun vt11-prim-type (v idx) (declare (type vt11 v) (type u32 idx)) (if (< idx +vt-max-prims+) (aref (vt11-p-type v) idx) 0))
(defun vt11-prim-x0 (v idx) (declare (type vt11 v) (type u32 idx)) (if (< idx +vt-max-prims+) (aref (vt11-p-x0 v) idx) 0))
(defun vt11-prim-y0 (v idx) (declare (type vt11 v) (type u32 idx)) (if (< idx +vt-max-prims+) (aref (vt11-p-y0 v) idx) 0))
(defun vt11-prim-x1 (v idx) (declare (type vt11 v) (type u32 idx)) (if (< idx +vt-max-prims+) (aref (vt11-p-x1 v) idx) 0))
(defun vt11-prim-y1 (v idx) (declare (type vt11 v) (type u32 idx)) (if (< idx +vt-max-prims+) (aref (vt11-p-y1 v) idx) 0))
(defun vt11-prim-attr (v idx) (declare (type vt11 v) (type u32 idx)) (if (< idx +vt-max-prims+) (aref (vt11-p-attr v) idx) 0))

(defun vt11-clear-prims (v)
  (declare (type vt11 v))
  (setf (vt11-prim-cnt v) 0)
  nil)

(defun vt11-set-lightpen (v active x y)
  (declare (type vt11 v) (type u32 active x y))
  (setf (vt11-lp-active v) (if (/= active 0) 1 0)
        (vt11-lp-in-x v) (wrap 16 (logand x #x3FF))
        (vt11-lp-in-y v) (wrap 16 (logand y #x3FF)))
  nil)

(defun vt11-check-lp (v x y)
  (declare (type vt11 v) (type u16 x y))
  (when (/= (vt11-lp-active v) 0)
    (let ((dx (if (>= x (vt11-lp-in-x v)) (- x (vt11-lp-in-x v)) (- (vt11-lp-in-x v) x)))
          (dy (if (>= y (vt11-lp-in-y v)) (- y (vt11-lp-in-y v)) (- (vt11-lp-in-y v) y))))
      (declare (type u32 dx dy))
      (when (and (<= dx 8) (<= dy 8))
        (setf (vt11-lpx v) x
              (vt11-lpy v) y
              (vt11-status v) (logior (vt11-status v) +vt-st-lphit+))
        (vt11-refresh-irq v))))
  nil)

(defun vt11-emit (v kind x0 y0 x1 y1 attr)
  (declare (type vt11 v) (type u32 kind) (type u16 x0 y0 x1 y1 attr))
  (let ((n (vt11-prim-cnt v)))
    (declare (type u32 n))
    (when (< n +vt-max-prims+)
      (setf (aref (vt11-p-type v) n) (wrap 8 kind)
            (aref (vt11-p-x0 v) n) x0
            (aref (vt11-p-y0 v) n) y0
            (aref (vt11-p-x1 v) n) x1
            (aref (vt11-p-y1 v) n) y1
            (aref (vt11-p-attr v) n) attr
            (vt11-prim-cnt v) (+ n 1))))
  (vt11-check-lp v x1 y1)
  nil)

(defun vt11-fetch16 (v)
  (declare (type vt11 v))
  (let* ((addr (logior (logand (vt11-dpc v) #xFFFE) (ash (logand (vt11-rel v) 3) 16)))
         (lo (dev-dma-read8 addr))
         (hi (dev-dma-read8 (+ addr 1))))
    (declare (type u32 addr) (type u8 lo hi))
    (setf (vt11-dpc v) (wrap 16 (+ (vt11-dpc v) 2)))
    (wrap 16 (logior lo (ash hi 8)))))

(defun vt11-step-char (v ch)
  (declare (type vt11 v) (type u32 ch))
  (let ((c (logand ch #x7F)))
    (declare (type u32 c))
    (cond
      ((= c 0) nil)
      ((= c 13) (setf (vt11-xpos v) 0))
      ((= c 10) (setf (vt11-ypos v) (wrap 16 (logand (- (vt11-ypos v) 14) #x3FF))))
      ((= c 8)  (setf (vt11-xpos v) (wrap 16 (logand (- (vt11-xpos v) 8) #x3FF))))
      (t
       (let ((attr (wrap 16 (logior c (ash (vt11-intensity v) 8)))))
         (declare (type u16 attr))
         (vt11-emit v +vt-prim-char+ (vt11-xpos v) (vt11-ypos v) (vt11-xpos v) (vt11-ypos v) attr)
         (setf (vt11-xpos v) (wrap 16 (logand (+ (vt11-xpos v) 8) #x3FF)))))))
  nil)

(defun vt11-exec-control (v w)
  (declare (type vt11 v) (type u16 w))
  (setf (vt11-word-phase v) 0)
  (let ((op (ldb (byte 3 12) w)))
    (declare (type u32 op))
    (cond
      ;; 100b: Set Graphic Mode (bits 14:11 = 100x, bits 13:11 or 10:8 -> standard VT11 mode in bits 13:11 / 10:8)
      ((= op 4)
       (let ((m (ldb (byte 3 8) w)))
         (declare (type u32 m))
         (setf (vt11-mode v) (wrap 8 (min m +vt-mode-rpoint+))))
       ;; Optional intensity/LP bits in low byte
       (when (logbitp 3 w)
         (setf (vt11-intensity v) (wrap 8 (ldb (byte 3 0) w)))))
      ;; 101b: Load Status Register A (bit 11=0) or B (bit 11=1)
      ((= op 5)
       (if (not (logbitp 11 w))
           (progn
             (when (logbitp 10 w) (setf (vt11-intensity v) (wrap 8 (ldb (byte 3 7) w))))
             (when (logbitp 6 w) (setf (vt11-line-type v) (wrap 8 (ldb (byte 2 4) w))))
             (when (logbitp 3 w) (setf (vt11-blink v) (wrap 8 (ldb (byte 1 2) w))))
             (setf (vt11-status v)
                   (wrap 16 (logior (logand (vt11-status v) #xFF00) (logand w #x00FF)))))
           (setf (vt11-graph-inc v) (wrap 16 (max 1 (logand w #x3F))))))
      ;; 110b: DJMP (jump to 16-bit address in next word)
      ((= op 6)
       (let ((target (vt11-fetch16 v)))
         (declare (type u16 target))
         (setf (vt11-dpc v) (logand target #xFFFE))))
      ;; 111b: DNOP / DSTOP / VS60 subroutine call & return
      (t
       (cond
         ((logbitp 10 w)                                      ; DSTOP
          (setf (vt11-running v) 0
                (vt11-status v) (logior (vt11-status v) +vt-st-stop+))
          (vt11-refresh-irq v))
         ((logbitp 9 w)                                       ; VS60 subroutine push (bit 8=0) / pop (bit 8=1)
          (if (not (logbitp 8 w))
              (let ((target (vt11-fetch16 v)))
                (declare (type u16 target))
                (when (< (vt11-sp v) 8)
                  (setf (aref (vt11-stack v) (vt11-sp v)) (vt11-dpc v)
                        (vt11-sp v) (+ (vt11-sp v) 1)))
                (setf (vt11-dpc v) (logand target #xFFFE)))
              (when (> (vt11-sp v) 0)
                (setf (vt11-sp v) (- (vt11-sp v) 1)
                      (vt11-dpc v) (aref (vt11-stack v) (vt11-sp v))))))))))
  nil)

(defun vt11-exec-data (v w)
  (declare (type vt11 v) (type u16 w))
  (let ((m (vt11-mode v))
        (attr (wrap 16 (logior (vt11-intensity v) (ash (vt11-line-type v) 4) (ash (vt11-blink v) 6)))))
    (declare (type u8 m) (type u16 attr))
    (cond
      ((= m +vt-mode-char+)
       (vt11-step-char v (logand w #x7F))
       (vt11-step-char v (ldb (byte 7 8) w)))
      ((or (= m +vt-mode-svec+) (= m +vt-mode-rpoint+))
       (let* ((intens (logbitp 14 w))
              (sx (if (logbitp 13 w) -1 1))
              (dx (* sx (ldb (byte 6 7) w)))
              (sy (if (logbitp 6 w) -1 1))
              (dy (* sy (logand w #x3F)))
              (x0 (vt11-xpos v))
              (y0 (vt11-ypos v))
              (x1 (wrap 16 (logand (+ x0 dx) #x3FF)))
              (y1 (wrap 16 (logand (+ y0 dy) #x3FF))))
         (declare (type s32 sx dx sy dy) (type u16 x0 y0 x1 y1))
         (setf (vt11-xpos v) x1 (vt11-ypos v) y1)
         (when intens
           (vt11-emit v (if (= m +vt-mode-svec+) +vt-prim-vector+ +vt-prim-point+) x0 y0 x1 y1 attr))))
      ((= m +vt-mode-lvec+)
       (if (= (vt11-word-phase v) 0)
           (setf (vt11-word0 v) w (vt11-word-phase v) 1)
           (let* ((w0 (vt11-word0 v))
                  (intens (logbitp 14 w0))
                  (sx (if (logbitp 13 w0) -1 1))
                  (dx (* sx (logand w0 #x3FF)))
                  (sy (if (logbitp 13 w) -1 1))
                  (dy (* sy (logand w #x3FF)))
                  (x0 (vt11-xpos v))
                  (y0 (vt11-ypos v))
                  (x1 (wrap 16 (logand (+ x0 dx) #x3FF)))
                  (y1 (wrap 16 (logand (+ y0 dy) #x3FF))))
             (declare (type u16 w0 x0 y0 x1 y1) (type s32 sx dx sy dy))
             (setf (vt11-word-phase v) 0
                   (vt11-xpos v) x1 (vt11-ypos v) y1)
             (when intens (vt11-emit v +vt-prim-vector+ x0 y0 x1 y1 attr)))))
      ((= m +vt-mode-point+)
       (if (= (vt11-word-phase v) 0)
           (setf (vt11-word0 v) w (vt11-word-phase v) 1)
           (let ((x (logand (vt11-word0 v) #x3FF))
                 (y (logand w #x3FF))
                 (intens (logbitp 14 (vt11-word0 v))))
             (declare (type u16 x y))
             (setf (vt11-word-phase v) 0
                   (vt11-xpos v) x (vt11-ypos v) y)
             (when intens (vt11-emit v +vt-prim-point+ x y x y attr)))))
      ((= m +vt-mode-gx+)
       (let ((y (logand w #x3FF))
             (x (wrap 16 (logand (+ (vt11-xpos v) (vt11-graph-inc v)) #x3FF))))
         (declare (type u16 x y))
         (setf (vt11-xpos v) x (vt11-ypos v) y)
         (when (logbitp 14 w) (vt11-emit v +vt-prim-point+ x y x y attr))))
      ((= m +vt-mode-gy+)
       (let ((x (logand w #x3FF))
             (y (wrap 16 (logand (+ (vt11-ypos v) (vt11-graph-inc v)) #x3FF))))
         (declare (type u16 x y))
         (setf (vt11-xpos v) x (vt11-ypos v) y)
         (when (logbitp 14 w) (vt11-emit v +vt-prim-point+ x y x y attr))))))
  nil)

(defun vt11-step (v max-words)
  "Execute up to MAX-WORDS display-list words while running -> words executed."
  (declare (type vt11 v) (type u32 max-words))
  (let ((n 0))
    (declare (type u32 n))
    (loop while (and (/= (vt11-running v) 0) (< n max-words)) do
      (let ((w (vt11-fetch16 v)))
        (declare (type u16 w))
        (if (logbitp 15 w)
            (vt11-exec-control v w)
            (vt11-exec-data v w))
        (setq n (+ n 1))))
    n))

(defun vt11-dpc-write (v)
  (declare (type vt11 v))
  (setf (vt11-dpc v) (logand (vt11-dpc v) #xFFFE)
        (vt11-running v) 1
        (vt11-word-phase v) 0
        (vt11-status v) (logand (vt11-status v) (logxor #xFFFF (logior +vt-st-stop+ +vt-st-lphit+))))
  (vt11-refresh-irq v)
  nil)

(defdevice vt11 :size 16 :width 16 :order :le :lanes t :state (vt11 vt :declared t) :rest 0)

(defdevreg vt11 dpc    #x00 :keep #xFFFE :write ((vt11-dpc-write vt)))
(defdevreg vt11 status #x02 :reset #x8000
  :fields ((param 0 8) (stpie 8 1) (res 9 5 :ro) (lphit 14 1 :w0c) (stop 15 1 :w0c))
  :write ((vt11-refresh-irq vt)))
(defdevreg vt11 xpos   #x04 :keep #x03FF)
(defdevreg vt11 ypos   #x06 :keep #x03FF)
(defdevreg vt11 name   #x08)
(defdevreg vt11 rel    #x0A :keep #x0003)
(defdevreg vt11 lpx    #x0C :access :ro)
(defdevreg vt11 lpy    #x0E :access :ro)

(define-device-access vt11)

(defun vt11-reset (v)
  (declare (type vt11 v))
  (dev-reset v)
  (vt11-registers-reset v)
  (setf (vt11-running v) 0
        (vt11-mode v) +vt-mode-char+
        (vt11-intensity v) 4
        (vt11-line-type v) 0
        (vt11-blink v) 0
        (vt11-graph-inc v) 1
        (vt11-word-phase v) 0
        (vt11-word0 v) 0
        (vt11-sp v) 0
        (vt11-prim-cnt v) 0
        (vt11-ticks v) 0)
  (vt11-refresh-irq v)
  nil)

(defun vt11-tick (v cycles)
  (declare (type vt11 v) (type u32 cycles))
  (setf (vt11-ticks v) (wrap 64 (+ (vt11-ticks v) cycles)))
  (when (and (/= (vt11-running v) 0) (> cycles 0))
    (vt11-step v (min cycles 256)))
  nil)

(defun vt11-irq-p (v) (declare (type vt11 v)) (/= (dev-irq v) 0))
