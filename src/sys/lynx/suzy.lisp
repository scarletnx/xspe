;;;; suzy.lisp - Atari Lynx Suzy (FC00h-FCFFh): sprite engine, math coprocessor, input & cart strobe.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts [MAME src/mame/atari/lynx.cpp]:
;;;;   - Hardware Sprite Engine: SCB linked-list traversal, literal & packed RLE bit-streams,
;;;;     arbitrary 8.8 H/V scaling, per-line H-stretching and tilting, 4-quadrant rendering,
;;;;     all 8 sprite types (0=Background, 1=Bg No-Collide, 2=Boundary Shadow, 3=Boundary,
;;;;     4=Normal, 5=Non-Collideable, 6=XOR, 7=Shadow), and hardware collision buffer + depository.
;;;;   - Hardware Math Coprocessor (FC52h-FC6Fh): 16x16->32 multiply (signed/unsigned + accumulate)
;;;;     and 32/16->32q:32r unsigned divide.
;;;;   - Joystick (FCB0h), Switches (FCB1h), and Cart Strobe RCART0/RCART1 (FCB2h-FCB3h).

(in-package :sys.lynx)

;;; ---- Suzy State & Register File ----------------------------------------------------------------

(declaim (type (simple-array u8 (256)) *suzy-regs*)
         (type (simple-array u8 (16)) *suzy-penpal*)
         (type u8 *suzy-busen* *suzy-sprgo* *suzy-sprsys* *suzy-math-warn*
               *joy-reg* *sw-reg* *spr-bitbuf* *spr-bitcnt*)
         (type u16 *spr-data-ptr* *spr-line-end*))

(defparameter *suzy-regs* (make-array 256 :element-type 'u8 :initial-element 0))
(defparameter *suzy-penpal* (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *suzy-busen* 0)
(defparameter *suzy-sprgo* 0)
(defparameter *suzy-sprsys* 0)
(defparameter *suzy-math-warn* 0)
(defparameter *joy-reg* 0)
(defparameter *sw-reg* 0)
(defparameter *spr-bitbuf* 0)
(defparameter *spr-bitcnt* 0)
(defparameter *spr-data-ptr* 0)
(defparameter *spr-line-end* 0)

;; Cartridge byte read hooks (defined in bus.lisp)
(declaim (notinline cart-read-bank0 cart-read-bank1))
(defun cart-read-bank0 () #xFF)
(defun cart-read-bank1 () #xFF)

(defun suzy-reg16 (off)
  (declare (type u8 off))
  (logior (aref *suzy-regs* off)
          (ash (aref *suzy-regs* (wrap 8 (+ off 1))) 8)))

(defun suzy-set-reg16 (off v)
  (declare (type u8 off) (type u16 v))
  (setf (aref *suzy-regs* off) (wrap 8 v)
        (aref *suzy-regs* (wrap 8 (+ off 1))) (wrap 8 (ash v -8)))
  nil)

(defun ram-rd8 (a)
  (declare (type u16 a))
  (mem-read 8 (+ +ram+ a)))

(defun ram-wr8 (a v)
  (declare (type u16 a) (type u8 v))
  (mem-write 8 (+ +ram+ a) v)
  nil)

(defun ram-rd16 (a)
  (declare (type u16 a))
  (logior (ram-rd8 a) (ash (ram-rd8 (wrap 16 (+ a 1))) 8)))

(defun suzy-reset ()
  (dotimes (i 256) (setf (aref *suzy-regs* i) 0))
  (dotimes (i 16) (setf (aref *suzy-penpal* i) i))
  ;; Default HSIZOFF/VSIZOFF = 007Fh [MAME lynx.cpp]
  (suzy-set-reg16 #x28 #x007F)
  (suzy-set-reg16 #x2A #x007F)
  (setq *suzy-busen* 0 *suzy-sprgo* 0 *suzy-sprsys* 0 *suzy-math-warn* 0
        *joy-reg* 0 *sw-reg* 0)
  nil)

;;; ---- Hardware Math Coprocessor (16x16->32 Multiply & 32/16 Divide) [MAME lynx.cpp] -------------

(defun suzy-math-multiply ()
  "Compute AB * CD -> EFGH (FC60h..FC63h); signed if SPRSYS.7=1; accumulate into JKLM if SPRSYS.6=1."
  (let* ((cd (logior (aref *suzy-regs* #x52) (ash (aref *suzy-regs* #x53) 8)))
         (ab (logior (aref *suzy-regs* #x54) (ash (aref *suzy-regs* #x55) 8)))
         (signed-p (logbitp 7 *suzy-sprsys*))
         (a-val (if signed-p (sext 16 ab) (the s64 ab)))
         (b-val (if signed-p (sext 16 cd) (the s64 cd)))
         (prod (wrap 32 (* a-val b-val))))
    (declare (type u16 cd ab) (type s64 a-val b-val) (type u32 prod))
    (setf (aref *suzy-regs* #x60) (wrap 8 prod)
          (aref *suzy-regs* #x61) (wrap 8 (ash prod -8))
          (aref *suzy-regs* #x62) (wrap 8 (ash prod -16))
          (aref *suzy-regs* #x63) (wrap 8 (ash prod -24)))
    (setq *suzy-math-warn* 0)
    (when (logbitp 6 *suzy-sprsys*)
      (let* ((jklm (logior (aref *suzy-regs* #x6C)
                           (ash (aref *suzy-regs* #x6D) 8)
                           (ash (aref *suzy-regs* #x6E) 16)
                           (ash (aref *suzy-regs* #x6F) 24)))
             (acc (+ (the u64 jklm) (the u64 prod)))
             (acc32 (wrap 32 acc)))
        (declare (type u32 jklm acc32) (type u64 acc))
        (when (>= acc #x100000000) (setq *suzy-math-warn* 1))
        (setf (aref *suzy-regs* #x6C) (wrap 8 acc32)
              (aref *suzy-regs* #x6D) (wrap 8 (ash acc32 -8))
              (aref *suzy-regs* #x6E) (wrap 8 (ash acc32 -16))
              (aref *suzy-regs* #x6F) (wrap 8 (ash acc32 -24))))))
  nil)

(defun suzy-math-divide ()
  "Compute unsigned EFGH / NP -> quotient ABCD (FC52h..FC55h), remainder JKLM (FC6Ch..FC6Fh)."
  (let ((efgh (logior (aref *suzy-regs* #x60)
                      (ash (aref *suzy-regs* #x61) 8)
                      (ash (aref *suzy-regs* #x62) 16)
                      (ash (aref *suzy-regs* #x63) 24)))
        (np (logior (aref *suzy-regs* #x56) (ash (aref *suzy-regs* #x57) 8))))
    (declare (type u32 efgh) (type u16 np))
    (if (= np 0)
        (progn
          (setq *suzy-math-warn* 1)
          (dotimes (k 4)
            (setf (aref *suzy-regs* (+ #x52 k)) #xFF
                  (aref *suzy-regs* (+ #x6C k)) 0)))
        (let ((q (floor efgh np))
              (r (mod efgh np)))
          (declare (type u32 q r))
          (setq *suzy-math-warn* 0)
          (setf (aref *suzy-regs* #x52) (wrap 8 q)
                (aref *suzy-regs* #x53) (wrap 8 (ash q -8))
                (aref *suzy-regs* #x54) (wrap 8 (ash q -16))
                (aref *suzy-regs* #x55) (wrap 8 (ash q -24))
                (aref *suzy-regs* #x6C) (wrap 8 r)
                (aref *suzy-regs* #x6D) (wrap 8 (ash r -8))
                (aref *suzy-regs* #x6E) (wrap 8 (ash r -16))
                (aref *suzy-regs* #x6F) (wrap 8 (ash r -24))))))
  nil)

;;; ---- Hardware Sprite Engine (SCB Chain, Literal/Packed RLE, 8 Types, Collision) ----------------

(defun spr-get-bits (nbits)
  "Pull NBITS (1..8) MSB-first from current sprite scanline packet."
  (declare (type u8 nbits))
  (let ((val 0))
    (declare (type u8 val))
    (dotimes (i nbits val)
      (when (= *spr-bitcnt* 0)
        (if (< *spr-data-ptr* *spr-line-end*)
            (progn
              (setq *spr-bitbuf* (ram-rd8 *spr-data-ptr*)
                    *spr-data-ptr* (wrap 16 (+ *spr-data-ptr* 1))
                    *spr-bitcnt* 8))
            (setq *spr-bitbuf* 0 *spr-bitcnt* 8)))
      (setq val (logior (ash val 1) (bit-at *spr-bitbuf* 7))
            *spr-bitbuf* (wrap 8 (ash *spr-bitbuf* 1))
            *spr-bitcnt* (- *spr-bitcnt* 1)))))

(defun suzy-plot-pixel (x y pen spr-type coll-id no-coll)
  "Plot one sprite pixel (X, Y) into VIDBAS/COLLBAS per Atari Lynx 8 sprite types [MAME lynx.cpp].
   Returns collided ID (0..15) or 0."
  (declare (type s32 x y) (type u8 pen spr-type coll-id no-coll))
  (when (or (< x 0) (>= x +screen-w+) (< y 0) (>= y +screen-h+))
    (return-from suzy-plot-pixel 0))
  ;; Determine pixel draw & collision rules for all 8 sprite types (0..7)
  (let* ((draw-p (case spr-type
                   ((0 1) t)                        ; Background / Bg No-Collide (draws all pens)
                   ((2 3) (and (/= pen 0) (/= pen #x0F))) ; Boundary Shadow / Boundary
                   (t     (/= pen 0))))             ; Normal, Non-Collideable, XOR, Shadow
         (coll-p (and (= no-coll 0)
                      (not (logbitp 5 *suzy-sprsys*))
                      (case spr-type
                        ((1 5) nil)                 ; Bg No-Collide, Non-Collideable
                        ((2 7) (and (/= pen 0) (/= pen #x0E))) ; Shadow skips pen 0Eh collision
                        (0     t)                   ; Background collides on all
                        (t     (/= pen 0)))))
         (xor-p (= spr-type 6))
         (vid-ea (wrap 16 (+ (suzy-reg16 #x08) (* y 80) (ash x -1))))
         (col-ea (wrap 16 (+ (suzy-reg16 #x0A) (* y 80) (ash x -1))))
         (hi-nib (= (logand x 1) 0))
         (hit 0))
    (declare (type u16 vid-ea col-ea) (type u8 hit))
    (when draw-p
      (let* ((vb (ram-rd8 vid-ea))
             (cur (if hi-nib (ash vb -4) (logand vb #x0F)))
             (out (if xor-p (logxor cur pen) pen)))
        (declare (type u8 vb cur out))
        (ram-wr8 vid-ea (if hi-nib
                            (logior (ash out 4) (logand vb #x0F))
                            (logior (logand vb #xF0) out)))))
    (when coll-p
      (let* ((cb (ram-rd8 col-ea))
             (old (if hi-nib (ash cb -4) (logand cb #x0F))))
        (declare (type u8 cb old))
        ;; Background types overwrite collision without reporting collision
        (unless (or (= spr-type 0) (= spr-type 1))
          (setq hit old))
        (unless (= spr-type 7)          ; Shadow does not overwrite collision buffer
          (ram-wr8 col-ea (if hi-nib
                              (logior (ash coll-id 4) (logand cb #x0F))
                              (logior (logand cb #xF0) coll-id))))))
    hit))

(defun suzy-draw-one-sprite (scb-addr)
  "Decode and rasterize one Suzy Sprite Control Block at SCB-ADDR; return next SCB pointer."
  (declare (type u16 scb-addr))
  (let* ((ctl0 (ram-rd8 scb-addr))
         (ctl1 (ram-rd8 (wrap 16 (+ scb-addr 1))))
         (coll (ram-rd8 (wrap 16 (+ scb-addr 2))))
         (next (ram-rd16 (wrap 16 (+ scb-addr 3))))
         (data (ram-rd16 (wrap 16 (+ scb-addr 5))))
         (hpos (sext 16 (ram-rd16 (wrap 16 (+ scb-addr 7)))))
         (vpos (sext 16 (ram-rd16 (wrap 16 (+ scb-addr 9)))))
         (ptr (wrap 16 (+ scb-addr 11)))
         (reload-depth (logand (ash ctl1 -4) 3)))
    (declare (type u8 ctl0 ctl1 coll reload-depth) (type u16 next data ptr) (type s32 hpos vpos))
    ;; Skip sprite if CTL1 bit 2 = 1
    (when (logbitp 2 ctl1)
      (return-from suzy-draw-one-sprite next))
    ;; Optional reload of HSIZ, VSIZ, STRETCH, TILT
    (when (>= reload-depth 1)
      (suzy-set-reg16 #x18 (ram-rd16 ptr)) (setq ptr (wrap 16 (+ ptr 2)))
      (suzy-set-reg16 #x1A (ram-rd16 ptr)) (setq ptr (wrap 16 (+ ptr 2))))
    (when (>= reload-depth 2)
      (suzy-set-reg16 #x1C (ram-rd16 ptr)) (setq ptr (wrap 16 (+ ptr 2))))
    (when (= reload-depth 3)
      (suzy-set-reg16 #x1E (ram-rd16 ptr)) (setq ptr (wrap 16 (+ ptr 2))))
    ;; Optional reload of 16-entry pen palette (8 bytes) when CTL1 bit 3 = 0
    (unless (logbitp 3 ctl1)
      (dotimes (k 8)
        (let ((b (ram-rd8 (wrap 16 (+ ptr k)))))
          (declare (type u8 b))
          (setf (aref *suzy-penpal* (* k 2)) (ash b -4)
                (aref *suzy-penpal* (+ (* k 2) 1)) (logand b #x0F)))))
    (let* ((bpp (+ (logand (ash ctl0 -6) 3) 1))
           (hflip (if (logbitp 5 ctl0) 1 0))
           (vflip (if (logbitp 4 ctl0) 1 0))
           (spr-type (logand ctl0 7))
           (literal-p (logbitp 7 ctl1))
           (no-coll (if (logbitp 5 coll) 1 0))
           (coll-id (logand coll #x0F))
           (start-x (- hpos (sext 16 (suzy-reg16 #x04))))
           (start-y (- vpos (sext 16 (suzy-reg16 #x06))))
           (hsiz (suzy-reg16 #x18))
           (vsiz (suzy-reg16 #x1A))
           (stretch (sext 16 (suzy-reg16 #x1C)))
           (tilt (sext 16 (suzy-reg16 #x1E)))
           (quad (logand ctl1 3))
           (hdir (if (= (logxor (logand (ash quad -1) 1) hflip) 0) 1 -1))
           (vdir (if (= (logxor (logand quad 1) vflip) 0) 1 -1))
           (cur-y start-y)
           (tilt-acc 0)
           (v-acc (suzy-reg16 #x2A))
           (max-hit 0)
           (line-ptr data)
           (quads-left 4))
      (declare (type u8 bpp hflip vflip spr-type no-coll coll-id quad max-hit quads-left)
               (type s32 start-x start-y stretch tilt hdir vdir cur-y tilt-acc)
               (type u16 hsiz vsiz v-acc line-ptr))
      (loop while (> quads-left 0) do
        (let ((off (ram-rd8 line-ptr)))
          (declare (type u8 off))
          (cond
            ((= off 0) (return))        ; End of sprite data
            ((= off 1)                  ; Quadrant switch
             (setq line-ptr (wrap 16 (+ line-ptr 1))
                   quad (logand (+ quad 1) 3)
                   hdir (if (= (logxor (logand (ash quad -1) 1) hflip) 0) 1 -1)
                   vdir (if (= (logxor (logand quad 1) vflip) 0) 1 -1)
                   cur-y (+ start-y (if (< vdir 0) -1 0))
                   tilt-acc 0
                   v-acc (suzy-reg16 #x2A)
                   quads-left (- quads-left 1)))
            (t
             ;; Render one scanline packet replicated vertically by VSIZ (8.8 fixed point)
             (let* ((next-line (wrap 16 (+ line-ptr off)))
                    (vsum (+ (the u32 v-acc) (the u32 vsiz)))
                    (rows (ash vsum -8)))
               (declare (type u16 next-line) (type u32 vsum rows))
               (setq v-acc (logand vsum #xFF))
               (dotimes (r rows)
                 (let ((cur-x (+ start-x (ash tilt-acc -8)))
                       (h-acc (suzy-reg16 #x28)))
                   (declare (type s32 cur-x) (type u16 h-acc))
                   (setq *spr-data-ptr* (wrap 16 (+ line-ptr 1))
                         *spr-line-end* next-line
                         *spr-bitbuf* 0 *spr-bitcnt* 0)
                   (if literal-p
                       ;; Literal packet: raw stream of bpp-bit pen indices until end of line
                       (let ((total-bits (* (- off 1) 8)))
                         (declare (type u32 total-bits))
                         (loop while (>= total-bits bpp) do
                           (let* ((idx (spr-get-bits bpp))
                                  (pen (aref *suzy-penpal* (logand idx #x0F)))
                                  (hsum (+ (the u32 h-acc) (the u32 hsiz)))
                                  (cols (ash hsum -8)))
                             (declare (type u8 idx pen) (type u32 hsum cols))
                             (setq total-bits (- total-bits bpp)
                                   h-acc (logand hsum #xFF))
                             (dotimes (c cols)
                               (let ((hit (suzy-plot-pixel cur-x cur-y pen spr-type coll-id no-coll)))
                                 (declare (type u8 hit))
                                 (when (> hit max-hit) (setq max-hit hit)))
                               (setq cur-x (+ cur-x hdir))))))
                       ;; Packed RLE packet: 5-bit header (bit 4=literal/packed, bits 3:0=count-1)
                       (loop
                         (let ((hdr (spr-get-bits 5)))
                           (declare (type u8 hdr))
                           (when (= hdr 0) (return))
                           (let ((is-lit (logbitp 4 hdr))
                                 (cnt (+ (logand hdr #x0F) 1)))
                             (declare (type u8 cnt))
                             (if is-lit
                                 (dotimes (p cnt)
                                   (let* ((pen (aref *suzy-penpal* (logand (spr-get-bits bpp) #x0F)))
                                          (hsum (+ (the u32 h-acc) (the u32 hsiz)))
                                          (cols (ash hsum -8)))
                                     (declare (type u8 pen) (type u32 hsum cols))
                                     (setq h-acc (logand hsum #xFF))
                                     (dotimes (c cols)
                                       (let ((hit (suzy-plot-pixel cur-x cur-y pen spr-type coll-id no-coll)))
                                         (declare (type u8 hit))
                                         (when (> hit max-hit) (setq max-hit hit)))
                                       (setq cur-x (+ cur-x hdir)))))
                                 (let ((pen (aref *suzy-penpal* (logand (spr-get-bits bpp) #x0F))))
                                   (declare (type u8 pen))
                                   (dotimes (p cnt)
                                     (let* ((hsum (+ (the u32 h-acc) (the u32 hsiz)))
                                            (cols (ash hsum -8)))
                                       (declare (type u32 hsum cols))
                                       (setq h-acc (logand hsum #xFF))
                                       (dotimes (c cols)
                                         (let ((hit (suzy-plot-pixel cur-x cur-y pen spr-type coll-id no-coll)))
                                           (declare (type u8 hit))
                                           (when (> hit max-hit) (setq max-hit hit)))
                                         (setq cur-x (+ cur-x hdir)))))))))))
                 ;; Advance scanline: apply TILT and STRETCH
                 (setq cur-y (+ cur-y vdir)
                       tilt-acc (+ tilt-acc tilt)
                       hsiz (wrap 16 (max 0 (+ (the s32 hsiz) stretch))))))
               (setq line-ptr next-line))))))
      ;; Deposit highest collided sprite ID at SCB + COLLOFF
      (when (and (= no-coll 0) (not (logbitp 5 *suzy-sprsys*))
                 (not (= spr-type 0)) (not (= spr-type 1)) (not (= spr-type 5)))
        (let ((dep (wrap 16 (+ scb-addr (suzy-reg16 #x24)))))
          (declare (type u16 dep))
          (ram-wr8 dep max-hit))))
    next))

(defun suzy-run-scb-chain ()
  "Execute the Suzy SCB sprite linked list starting at SCBNEXT (FC10h) until 0000h [MAME]."
  (when (and (logbitp 0 *suzy-busen*) (logbitp 0 *suzy-sprgo*))
    (let ((scb (suzy-reg16 #x10))
          (guard 1024))
      (declare (type u16 scb) (type u32 guard))
      (loop while (and (/= scb 0) (> guard 0)) do
        (suzy-set-reg16 #x2C scb)
        (setq scb (suzy-draw-one-sprite scb)
              guard (- guard 1)))
      (suzy-set-reg16 #x10 scb)))
  (setq *suzy-sprgo* (logandc2 *suzy-sprgo* #x01))
  nil)

;;; ---- Suzy Input & Register Read/Write (FC00h-FCFFh) --------------------------------------------

(defun lynx-pad-set (mask)
  "Map abstract host pad MASK to Suzy JOYSTICK (FCB0h) & SWITCHES (FCB1h)."
  (declare (type u16 mask))
  (let ((joy 0) (sw 0))
    (declare (type u8 joy sw))
    (when (logbitp 4 mask) (setq joy (logior joy #x80))) ; Up
    (when (logbitp 5 mask) (setq joy (logior joy #x40))) ; Down
    (when (logbitp 6 mask) (setq joy (logior joy #x20))) ; Left
    (when (logbitp 7 mask) (setq joy (logior joy #x10))) ; Right
    (when (logbitp 2 mask) (setq joy (logior joy #x08))) ; Option 1
    (when (logbitp 3 mask) (setq joy (logior joy #x04))) ; Option 2
    (when (logbitp 1 mask) (setq joy (logior joy #x02))) ; Inside / B
    (when (logbitp 0 mask) (setq joy (logior joy #x01))) ; Outside / A
    (when (logbitp 8 mask) (setq sw  (logior sw  #x01))) ; Pause
    (setq *joy-reg* joy *sw-reg* sw))
  nil)

(defun suzy-read8 (off)
  (declare (type u8 off))
  (case off
    (#x88 #x01)                         ; SUZYHREV
    (#x89 #x00)                         ; SUZYSREV
    (#x90 *suzy-busen*)
    (#x91 *suzy-sprgo*)
    (#x92 (logior (ash *suzy-math-warn* 6) (logand *suzy-sprsys* #x18)))
    (#xB0 *joy-reg*)
    (#xB1 *sw-reg*)
    (#xB2 (cart-read-bank0))
    (#xB3 (cart-read-bank1))
    (otherwise (aref *suzy-regs* off))))

(defun suzy-write8 (off v)
  (declare (type u8 off v))
  (setf (aref *suzy-regs* off) v)
  (case off
    (#x55 (suzy-math-multiply))         ; Write MATHA starts 16x16->32 multiply
    (#x63 (suzy-math-divide))           ; Write MATHE starts 32/16 divide
    (#x80 (setf (aref *suzy-penpal* 0) (ash v -4) (aref *suzy-penpal* 1) (logand v #x0F)))
    (#x81 (setf (aref *suzy-penpal* 2) (ash v -4) (aref *suzy-penpal* 3) (logand v #x0F)))
    (#x82 (setf (aref *suzy-penpal* 4) (ash v -4) (aref *suzy-penpal* 5) (logand v #x0F)))
    (#x83 (setf (aref *suzy-penpal* 6) (ash v -4) (aref *suzy-penpal* 7) (logand v #x0F)))
    (#x84 (setf (aref *suzy-penpal* 8) (ash v -4) (aref *suzy-penpal* 9) (logand v #x0F)))
    (#x85 (setf (aref *suzy-penpal* 10) (ash v -4) (aref *suzy-penpal* 11) (logand v #x0F)))
    (#x86 (setf (aref *suzy-penpal* 12) (ash v -4) (aref *suzy-penpal* 13) (logand v #x0F)))
    (#x87 (setf (aref *suzy-penpal* 14) (ash v -4) (aref *suzy-penpal* 15) (logand v #x0F)))
    (#x90 (setq *suzy-busen* v))
    (#x91 (setq *suzy-sprgo* v) (when (logbitp 0 v) (suzy-run-scb-chain)))
    (#x92 (setq *suzy-sprsys* v))
    (otherwise nil))
  nil)
