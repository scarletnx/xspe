;;;; stic.lisp - Mattel Intellivision STIC (AY-3-8900) 160x192 display & collision engine.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; General Instrument AY-3-8900 STIC ([GI-STIC], [MAME] src/devices/video/stic.cpp):
;;;;   - Registers 0000h-003Fh (CPU-accessible during VBlank or when display is disabled):
;;;;       0000h-0007h: MOB 0..7 X (bits 7..0 X, 8 VISB, 9 INTR, 10 XSIZE)
;;;;       0008h-000Fh: MOB 0..7 Y (bits 6..0 Y, 7 YRES, 8 YSIZE2, 9 YSIZE4, 10 XFLIP, 11 YFLIP)
;;;;       0010h-0017h: MOB 0..7 A (bits 2..0 FG2..0, 10..3 Card, 11 GRAM, 12 FG3, 13 PRIO)
;;;;       0018h-001Fh: MOB 0..7 C (bits 7..0 MOB collision, 8 BACKTAB FG collision, 9 Border)
;;;;       0020h:       Display Enable handshake (write during VBlank enables next active frame)
;;;;       0021h:       Mode Select (read -> Color Stack mode, write -> FG/BG mode)
;;;;       0028h-002Bh: Color Stack registers 0..3 (4-bit palette index)
;;;;       002Ch:       Border Color register (4-bit palette index)
;;;;       0030h:       Horizontal Delay (bits 2..0: 0..7 px)
;;;;       0031h:       Vertical Delay (bits 2..0: 0..7 double-lines = 0..14 scanlines)
;;;;       0032h:       Border Extension (bit 0 left 8px mask, bit 1 top 16-line mask)
;;;;   - 20x12 BACKTAB at 0200h-02EFh in System RAM:
;;;;       Color Stack mode (normal 8x8 cards + Colored Squares 2x2 quadrants) and FG/BG mode.
;;;;   - 16-colour Intellivision palette (#x00RRGGBB).

(in-package :sys.intv)

(declaim (type (simple-array u16 (8)) *stic-mob-x* *stic-mob-y* *stic-mob-a* *stic-col*)
         (type (simple-array u8 (4)) *stic-cs*)
         (type (simple-array u32 (16)) *stic-palette*)
         (type (simple-array u32 (30720)) *stic-fb*)
         (type (simple-array u8 (30720)) *stic-fg-mask* *stic-mob-mask*)
         (type u8 *stic-border* *stic-delay-x* *stic-delay-y* *stic-border-ext*
               *stic-disp-en* *stic-fgbg* *stic-bus-open*))

(defparameter *stic-mob-x* (make-array 8 :element-type 'u16 :initial-element 0))
(defparameter *stic-mob-y* (make-array 8 :element-type 'u16 :initial-element 0))
(defparameter *stic-mob-a* (make-array 8 :element-type 'u16 :initial-element 0))
(defparameter *stic-col*   (make-array 8 :element-type 'u16 :initial-element 0))
(defparameter *stic-cs*    (make-array 4 :element-type 'u8 :initial-element 0))

(defparameter *stic-border* 0)
(defparameter *stic-delay-x* 0)
(defparameter *stic-delay-y* 0)
(defparameter *stic-border-ext* 0)
(defparameter *stic-disp-en* 0)         ; 1 if CPU wrote 0020h during VBlank
(defparameter *stic-fgbg* 0)            ; 0 = Color Stack mode, 1 = FG/BG mode
(defparameter *stic-bus-open* 1)        ; 1 = STIC regs & GRAM CPU-accessible (VBlank or disp off)

;; Intellivision 16-colour palette ([MAME] src/devices/video/stic.cpp)
(defparameter *stic-palette*
  (make-array 16 :element-type 'u32
              :initial-contents '(#x0C0005 #x002DFF #xFF3E00 #xC9D464
                                  #x00780F #x00A720 #xFAEA27 #xFFFCFF
                                  #xA7A8A8 #x5ACBFF #xFFA600 #x3C5800
                                  #xFF3276 #xBD95FF #x6CCD30 #xC81A7D)))

(defparameter *stic-fb* (make-array 30720 :element-type 'u32 :initial-element #x0C0005))
(defparameter *stic-fg-mask* (make-array 30720 :element-type 'u8 :initial-element 0))
(defparameter *stic-mob-mask* (make-array 30720 :element-type 'u8 :initial-element 0))

(defun stic-reset ()
  "reset STIC registers, collision latches, display mode and framebuffer"
  (dotimes (i 8)
    (setf (aref *stic-mob-x* i) 0
          (aref *stic-mob-y* i) 0
          (aref *stic-mob-a* i) 0
          (aref *stic-col* i) 0))
  (dotimes (i 4) (setf (aref *stic-cs* i) 0))
  (setq *stic-border* 0 *stic-delay-x* 0 *stic-delay-y* 0 *stic-border-ext* 0
        *stic-disp-en* 0 *stic-fgbg* 0 *stic-bus-open* 1)
  (let ((blk (aref *stic-palette* 0)))
    (declare (type u32 blk))
    (dotimes (i 30720)
      (setf (aref *stic-fb* i) blk
            (aref *stic-fg-mask* i) 0
            (aref *stic-mob-mask* i) 0)))
  nil)

(defun stic-accessible-p ()
  "1 when STIC registers & GRAM are open to CP1610 (during VBlank or when display is blanked)"
  (if (or (/= *stic-bus-open* 0) (= *stic-disp-en* 0)) 1 0))

(defun stic-read (reg)
  "read STIC register REG (00h..3Fh); gated by STIC VBlank bus window"
  (declare (type u8 reg))
  (when (= (stic-accessible-p) 0)
    (return-from stic-read #x3FFF))
  (let ((r (logand reg #x3F)))
    (declare (type u8 r))
    (cond
      ((< r #x08) (logior #x3800 (logand (aref *stic-mob-x* r) #x07FF)))
      ((< r #x10) (logior #x3000 (logand (aref *stic-mob-y* (- r #x08)) #x0FFF)))
      ((< r #x18) (logand (aref *stic-mob-a* (- r #x10)) #x3FFF))
      ((< r #x20) (logior #x3C00 (logand (aref *stic-col* (- r #x18)) #x03FF)))
      ((= r #x21) (setq *stic-fgbg* 0) #x3FFF) ; Read 0021h selects Color Stack mode
      ((and (>= r #x28) (<= r #x2B)) (logior #x3FF0 (aref *stic-cs* (- r #x28))))
      ((= r #x2C) (logior #x3FF0 *stic-border*))
      ((= r #x30) (logior #x3FF8 *stic-delay-x*))
      ((= r #x31) (logior #x3FF8 *stic-delay-y*))
      ((= r #x32) (logior #x3FFC *stic-border-ext*))
      (t #x3FFF))))

(defun stic-write (reg val)
  "write VAL to STIC register REG (00h..3Fh); gated by STIC VBlank bus window"
  (declare (type u8 reg) (type u16 val))
  (let ((r (logand reg #x3F)))
    (declare (type u8 r))
    ;; 0020h handshake (display enable) is latched during VBlank
    (when (= r #x20)
      (when (= (stic-accessible-p) 1)
        (setq *stic-disp-en* 1))
      (return-from stic-write nil))
    (when (= (stic-accessible-p) 0)
      (return-from stic-write nil))
    (cond
      ((< r #x08) (setf (aref *stic-mob-x* r) (logand val #x07FF)))
      ((< r #x10) (setf (aref *stic-mob-y* (- r #x08)) (logand val #x0FFF)))
      ((< r #x18) (setf (aref *stic-mob-a* (- r #x10)) (logand val #x3FFF)))
      ((< r #x20)
       ;; Clear self-collision bit (MOB cannot collide with itself)
       (let ((m (logand (- r #x18) 7)))
         (declare (type u8 m))
         (setf (aref *stic-col* m)
               (logand val #x03FF (logxor (ash 1 m) #xFFFF)))))
      ((= r #x21) (setq *stic-fgbg* 1)) ; Write 0021h selects FG/BG mode
      ((and (>= r #x28) (<= r #x2B)) (setf (aref *stic-cs* (- r #x28)) (logand val #x0F)))
      ((= r #x2C) (setf *stic-border* (logand val #x0F)))
      ((= r #x30) (setf *stic-delay-x* (logand val #x07)))
      ((= r #x31) (setf *stic-delay-y* (logand val #x07)))
      ((= r #x32) (setf *stic-border-ext* (logand val #x03)))))
  nil)

;;; ---- Card Row Fetch & Built-in Clean-Room GROM -------------------------------------------

(defun stic-card-row (is-gram card row)
  "fetch 8-bit bitmap row (0..7) of GROM card (0..255) or GRAM card (0..63)"
  (declare (type u8 is-gram card row))
  (let ((r (logand row 7)))
    (declare (type u8 r))
    (if (/= is-gram 0)
        (aref *gram* (logior (ash (logand card #x3F) 3) r))
        (aref *grom* (logior (ash card 3) r)))))

(defun stic-set-grom-glyph (card r0 r1 r2 r3 r4 r5 r6 r7)
  (declare (type u8 card r0 r1 r2 r3 r4 r5 r6 r7))
  (let ((base (ash (the u16 card) 3)))
    (declare (type u16 base))
    (setf (aref *grom* (+ base 0)) r0 (aref *grom* (+ base 1)) r1
          (aref *grom* (+ base 2)) r2 (aref *grom* (+ base 3)) r3
          (aref *grom* (+ base 4)) r4 (aref *grom* (+ base 5)) r5
          (aref *grom* (+ base 6)) r6 (aref *grom* (+ base 7)) r7))
  nil)

(defun stic-init-builtin-grom ()
  "populate clean-room minimal GROM glyphs (ASCII 32..95 at cards 0..63 + geometric blocks) when no --grom is loaded"
  (dotimes (i 2048) (setf (aref *grom* i) 0))
  ;; Digits 0..9 (Intellivision GROM cards 16..25 = ASCII - 32)
  (stic-set-grom-glyph 16 #x3C #x66 #x6E #x76 #x66 #x66 #x3C #x00) ; 0
  (stic-set-grom-glyph 17 #x18 #x38 #x18 #x18 #x18 #x18 #x7E #x00) ; 1
  (stic-set-grom-glyph 18 #x3C #x66 #x06 #x1C #x30 #x60 #x7E #x00) ; 2
  (stic-set-grom-glyph 19 #x3C #x66 #x06 #x1C #x06 #x66 #x3C #x00) ; 3
  (stic-set-grom-glyph 20 #x0C #x1C #x3C #x6C #x7E #x0C #x0C #x00) ; 4
  (stic-set-grom-glyph 21 #x7E #x60 #x7C #x06 #x06 #x66 #x3C #x00) ; 5
  (stic-set-grom-glyph 22 #x3C #x60 #x7C #x66 #x66 #x66 #x3C #x00) ; 6
  (stic-set-grom-glyph 23 #x7E #x06 #x0C #x18 #x30 #x30 #x30 #x00) ; 7
  (stic-set-grom-glyph 24 #x3C #x66 #x66 #x3C #x66 #x66 #x3C #x00) ; 8
  (stic-set-grom-glyph 25 #x3C #x66 #x66 #x3E #x06 #x0C #x38 #x00) ; 9
  ;; Uppercase A..Z (cards 33..58)
  (stic-set-grom-glyph 33 #x18 #x3C #x66 #x66 #x7E #x66 #x66 #x00) ; A
  (stic-set-grom-glyph 34 #x7C #x66 #x66 #x7C #x66 #x66 #x7C #x00) ; B
  (stic-set-grom-glyph 35 #x3C #x66 #x60 #x60 #x60 #x66 #x3C #x00) ; C
  (stic-set-grom-glyph 36 #x78 #x6C #x66 #x66 #x66 #x6C #x78 #x00) ; D
  (stic-set-grom-glyph 37 #x7E #x60 #x60 #x78 #x60 #x60 #x7E #x00) ; E
  (stic-set-grom-glyph 38 #x7E #x60 #x60 #x78 #x60 #x60 #x60 #x00) ; F
  (stic-set-grom-glyph 39 #x3C #x66 #x60 #x6E #x66 #x66 #x3E #x00) ; G
  (stic-set-grom-glyph 40 #x66 #x66 #x66 #x7E #x66 #x66 #x66 #x00) ; H
  (stic-set-grom-glyph 41 #x3C #x18 #x18 #x18 #x18 #x18 #x3C #x00) ; I
  (stic-set-grom-glyph 42 #x1E #x0C #x0C #x0C #x6C #x6C #x38 #x00) ; J
  (stic-set-grom-glyph 43 #x66 #x6C #x78 #x70 #x78 #x6C #x66 #x00) ; K
  (stic-set-grom-glyph 44 #x60 #x60 #x60 #x60 #x60 #x60 #x7E #x00) ; L
  (stic-set-grom-glyph 45 #x63 #x77 #x7F #x6B #x63 #x63 #x63 #x00) ; M
  (stic-set-grom-glyph 46 #x66 #x76 #x7E #x7E #x6E #x66 #x66 #x00) ; N
  (stic-set-grom-glyph 47 #x3C #x66 #x66 #x66 #x66 #x66 #x3C #x00) ; O
  (stic-set-grom-glyph 48 #x7C #x66 #x66 #x7C #x60 #x60 #x60 #x00) ; P
  (stic-set-grom-glyph 49 #x3C #x66 #x66 #x66 #x6A #x6C #x36 #x00) ; Q
  (stic-set-grom-glyph 50 #x7C #x66 #x66 #x7C #x6C #x66 #x66 #x00) ; R
  (stic-set-grom-glyph 51 #x3C #x66 #x60 #x3C #x06 #x66 #x3C #x00) ; S
  (stic-set-grom-glyph 52 #x7E #x18 #x18 #x18 #x18 #x18 #x18 #x00) ; T
  (stic-set-grom-glyph 53 #x66 #x66 #x66 #x66 #x66 #x66 #x3C #x00) ; U
  (stic-set-grom-glyph 54 #x66 #x66 #x66 #x66 #x66 #x3C #x18 #x00) ; V
  (stic-set-grom-glyph 55 #x63 #x63 #x63 #x6B #x7F #x77 #x63 #x00) ; W
  (stic-set-grom-glyph 56 #x66 #x66 #x3C #x18 #x3C #x66 #x66 #x00) ; X
  (stic-set-grom-glyph 57 #x66 #x66 #x66 #x3C #x18 #x18 #x18 #x00) ; Y
  (stic-set-grom-glyph 58 #x7E #x06 #x0C #x18 #x30 #x60 #x7E #x00) ; Z
  ;; Solid block card 95 (commonly used in Intellivision graphics)
  (stic-set-grom-glyph 95 #xFF #xFF #xFF #xFF #xFF #xFF #xFF #xFF)
  nil)

;;; ---- BACKTAB & MOB Frame Renderer + Pixel-Accurate Collision Latches ---------------------

(defun stic-put-bg-px (sx sy rgb is-fg)
  (declare (type s32 sx sy) (type u32 rgb) (type u8 is-fg))
  (when (and (>= sx 0) (< sx +screen-w+) (>= sy 0) (< sy +screen-h+))
    (let ((idx (the u32 (+ (* sy +screen-w+) sx))))
      (declare (type u32 idx))
      (setf (aref *stic-fb* idx) rgb
            (aref *stic-fg-mask* idx) is-fg)))
  nil)

(defun stic-render-backtab ()
  "render 20x12 BACKTAB (0200h-02EFh) with fine scroll delay in Color Stack or FG/BG mode"
  (let ((bcol (aref *stic-palette* *stic-border*))
        (dx *stic-delay-x*)
        (dy (* *stic-delay-y* 2))
        (csp 0))
    (declare (type u32 bcol) (type s32 dx dy) (type u8 csp))
    ;; Fill full frame with border colour and clear collision masks
    (dotimes (i 30720)
      (setf (aref *stic-fb* i) bcol
            (aref *stic-fg-mask* i) 0
            (aref *stic-mob-mask* i) 0))
    ;; Render 12 rows x 20 columns
    (dotimes (row 12)
      (dotimes (col 20)
        (let* ((w (aref *sys-ram* (+ (* row 20) col)))
               (base-x (+ (* col 8) dx))
               (base-y (+ (* row 16) dy)))
          (declare (type u16 w) (type s32 base-x base-y))
          (if (= *stic-fgbg* 1)
              ;; ---- Foreground/Background Mode ----
              ;; FG: bits 2..0 (0..7); Card: bits 8..3 (0..63); GRAM: bit 11
              ;; BG: bit 9->0, bit 10->1, bit 13->2, bit 12->3 ([GI-STIC], [MAME])
              (let* ((fg (logand w 7))
                     (bg (logior (logand (ash w -9) 3)
                                 (logand (ash w -11) 4)
                                 (logand (ash w -9) 8)))
                     (is-gram (if (logbitp 11 w) 1 0))
                     (card (logand (ash w -3) #x3F))
                     (fg-rgb (aref *stic-palette* fg))
                     (bg-rgb (aref *stic-palette* bg)))
                (declare (type u8 fg bg is-gram card) (type u32 fg-rgb bg-rgb))
                (dotimes (cy 8)
                  (let ((bits (stic-card-row is-gram card cy)))
                    (declare (type u8 bits))
                    (dotimes (cx 8)
                      (let* ((on (if (logbitp (- 7 cx) bits) 1 0))
                             (rgb (if (= on 1) fg-rgb bg-rgb))
                             (px (+ base-x cx))
                             (py (+ base-y (* cy 2))))
                        (declare (type u8 on) (type u32 rgb) (type s32 px py))
                        (stic-put-bg-px px py rgb on)
                        (stic-put-bg-px px (+ py 1) rgb on))))))
              ;; ---- Color Stack Mode (Normal Cards + Colored Squares) ----
              (progn
                (when (and (logbitp 13 w) (not (and (logbitp 12 w) (not (logbitp 11 w)))))
                  (setq csp (logand (+ csp 1) 3)))
                (let ((bg-idx (aref *stic-cs* csp)))
                  (declare (type u8 bg-idx))
                  (if (and (logbitp 12 w) (not (logbitp 11 w)))
                      ;; Colored Squares: 2x2 quadrants (4x8 screen px each); colour 7 = CS bg
                      (let ((c0 (logand w 7))
                            (c1 (logand (ash w -3) 7))
                            (c2 (logand (ash w -6) 7))
                            (c3 (logior (logand (ash w -9) 3)
                                        (if (logbitp 13 w) 4 0))))
                        (declare (type u8 c0 c1 c2 c3))
                        (dotimes (qy 2)
                          (dotimes (qx 2)
                            (let* ((qc (cond ((and (= qy 0) (= qx 0)) c0)
                                             ((and (= qy 0) (= qx 1)) c1)
                                             ((and (= qy 1) (= qx 0)) c2)
                                             (t c3)))
                                   (is-fg (if (= qc 7) 0 1))
                                   (rgb (aref *stic-palette* (if (= qc 7) bg-idx qc))))
                              (declare (type u8 qc is-fg) (type u32 rgb))
                              (dotimes (dy2 8)
                                (dotimes (dx2 4)
                                  (stic-put-bg-px (+ base-x (* qx 4) dx2)
                                                  (+ base-y (* qy 8) dy2)
                                                  rgb is-fg)))))))
                      ;; Normal Color Stack card
                      (let* ((fg (logior (logand w 7) (if (logbitp 12 w) 8 0)))
                             (is-gram (if (logbitp 11 w) 1 0))
                             (card (logand (ash w -3) (if (= is-gram 1) #x3F #xFF)))
                             (fg-rgb (aref *stic-palette* fg))
                             (bg-rgb (aref *stic-palette* bg-idx)))
                        (declare (type u8 fg is-gram card) (type u32 fg-rgb bg-rgb))
                        (dotimes (cy 8)
                          (let ((bits (stic-card-row is-gram card cy)))
                            (declare (type u8 bits))
                            (dotimes (cx 8)
                              (let* ((on (if (logbitp (- 7 cx) bits) 1 0))
                                     (rgb (if (= on 1) fg-rgb bg-rgb))
                                     (px (+ base-x cx))
                                     (py (+ base-y (* cy 2))))
                                (declare (type u8 on) (type u32 rgb) (type s32 px py))
                                (stic-put-bg-px px py rgb on)
                                (stic-put-bg-px px (+ py 1) rgb on)))))))))))))
    ;; Apply border extension masks (0032h: bit 0 left 8px, bit 1 top 16 lines)
    (when (logbitp 0 *stic-border-ext*)
      (dotimes (y +screen-h+)
        (dotimes (x 8)
          (stic-put-bg-px x y bcol 0))))
    (when (logbitp 1 *stic-border-ext*)
      (dotimes (y 16)
        (dotimes (x +screen-w+)
          (stic-put-bg-px x y bcol 0)))))
  nil)

(defun stic-render-mobs ()
  "render MOBs 7..0 (MOB 0 highest priority) and latch pixel-accurate MOB/BACKTAB/Border collisions"
  (let ((clip-x0 (if (logbitp 0 *stic-border-ext*) 8 0))
        (clip-y0 (if (logbitp 1 *stic-border-ext*) 16 0)))
    (declare (type s32 clip-x0 clip-y0))
    ;; Render back-to-front (7 down to 0) so MOB 0 wins visually
    (dotimes (step 8)
      (let* ((m (logand (- 7 step) 7))
             (xr (aref *stic-mob-x* m))
             (yr (aref *stic-mob-y* m))
             (ar (aref *stic-mob-a* m))
             (mx (logand xr #xFF))
             (visb (if (logbitp 8 xr) 1 0))
             (intr (if (logbitp 9 xr) 1 0)))
        (declare (type u8 m visb intr) (type u16 xr yr ar) (type s32 mx))
        ;; MOB X == 0 disables both display and collision ([GI-STIC], [MAME])
        (when (and (/= mx 0) (or (= visb 1) (= intr 1)))
          (let* ((my (logand yr #x7F))
                 (xsize (if (logbitp 10 xr) 2 1))
                 (yres (if (logbitp 7 yr) 1 0))
                 (ysize2 (if (logbitp 8 yr) 2 1))
                 (ysize4 (if (logbitp 9 yr) 4 1))
                 (xflip (if (logbitp 10 yr) 1 0))
                 (yflip (if (logbitp 11 yr) 1 0))
                 (fg (logior (logand ar 7) (if (logbitp 12 ar) 8 0)))
                 (is-gram (if (logbitp 11 ar) 1 0))
                 (prio (if (logbitp 13 ar) 1 0))
                 (card-base (logand (ash ar -3) (if (= is-gram 1) #x3F #xFF)))
                 (card (if (= yres 1) (logand card-base #xFE) card-base))
                 (rows (if (= yres 1) 16 8))
                 (row-h (* (if (= yres 1) 1 2) ysize2 ysize4))
                 (x0 (- mx 8))
                 (y0 (* (- my 8) 2))
                 (rgb (aref *stic-palette* fg))
                 (mbit (ash 1 m)))
            (declare (type s32 my xsize yres ysize2 ysize4 rows row-h x0 y0)
                     (type u8 xflip yflip fg is-gram prio card-base card mbit)
                     (type u32 rgb))
            (dotimes (r rows)
              (let* ((src-r (if (= yflip 1) (- rows 1 r) r))
                     (rcard (if (>= src-r 8) (logand (+ card 1) #xFF) card))
                     (bits (stic-card-row is-gram rcard (logand src-r 7))))
                (declare (type s32 src-r) (type u8 rcard bits))
                (when (/= bits 0)
                  (dotimes (c 8)
                    (let ((src-c (if (= xflip 1) (- 7 c) c)))
                      (declare (type s32 src-c))
                      (when (logbitp (- 7 src-c) bits)
                        (dotimes (sy-off row-h)
                          (let ((sy (+ y0 (* r row-h) sy-off)))
                            (declare (type s32 sy))
                            (dotimes (sx-off xsize)
                              (let ((sx (+ x0 (* c xsize) sx-off)))
                                (declare (type s32 sx))
                                (if (and (>= sx clip-x0) (< sx +screen-w+)
                                         (>= sy clip-y0) (< sy +screen-h+))
                                    (let ((idx (the u32 (+ (* sy +screen-w+) sx))))
                                      (declare (type u32 idx))
                                      (when (= intr 1)
                                        ;; Border edge contact (1-pixel perimeter)
                                        (when (or (= sx clip-x0) (= sx (- +screen-w+ 1))
                                                  (= sy clip-y0) (= sy (- +screen-h+ 1)))
                                          (setf (aref *stic-col* m)
                                                (logior (aref *stic-col* m) #x0200)))
                                        ;; BACKTAB foreground collision
                                        (when (= (aref *stic-fg-mask* idx) 1)
                                          (setf (aref *stic-col* m)
                                                (logior (aref *stic-col* m) #x0100)))
                                        ;; MOB-to-MOB pixel collision
                                        (let ((prev (aref *stic-mob-mask* idx)))
                                          (declare (type u8 prev))
                                          (when (/= prev 0)
                                            (setf (aref *stic-col* m)
                                                  (logior (aref *stic-col* m) (logand prev (logxor mbit #xFF))))
                                            (dotimes (k 8)
                                              (when (and (/= k m) (logbitp k prev))
                                                (setf (aref *stic-col* k)
                                                      (logior (aref *stic-col* k) mbit))))))
                                        (setf (aref *stic-mob-mask* idx)
                                              (logior (aref *stic-mob-mask* idx) mbit)))
                                      (when (and (= visb 1)
                                                 (or (= prio 0) (= (aref *stic-fg-mask* idx) 0)))
                                        (setf (aref *stic-fb* idx) rgb)))
                                    ;; Outside active playfield -> border collision when INTR=1
                                    (when (= intr 1)
                                      (setf (aref *stic-col* m)
                                            (logior (aref *stic-col* m) #x0200)))))))))))))))))))
  nil)

(defun stic-render-frame ()
  "render current frame into 160x192 *stic-fb* and update MOB collision latches"
  (if (= *stic-disp-en* 0)
      (let ((bcol (aref *stic-palette* *stic-border*)))
        (declare (type u32 bcol))
        (dotimes (i 30720) (setf (aref *stic-fb* i) bcol)))
      (progn
        (stic-render-backtab)
        (stic-render-mobs)))
  nil)

(defun stic-pixel (x y)
  "read rendered STIC pixel at (X, Y) as #x00RRGGBB"
  (declare (type u32 x y))
  (if (and (< x +screen-w+) (< y +screen-h+))
      (aref *stic-fb* (+ (* y +screen-w+) x))
      (aref *stic-palette* *stic-border*)))
