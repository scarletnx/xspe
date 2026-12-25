;;;; mem.lisp - Mattel Intellivision 16-bit word memory map, hand controllers, Intellivoice & ECS hooks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; CP1610 16-bit word memory map ([MAME] intv.cpp, [INTV-TECH]):
;;;;   0000h-003Fh   STIC AY-3-8900 registers (VBlank / display-off window locked)
;;;;   0040h-005Fh   Intellicart / CC3 2 KiW bankswitch registers (when .rom loaded)
;;;;   0080h-0081h   Intellivoice SP0256-012 status/load & 64-word speech FIFO (when enabled)
;;;;   00F0h-00FFh   ECS second AY-3-8914 PSG (intv-ecs)
;;;;   0100h-01EFh   Scratchpad RAM (240 x 8-bit)
;;;;   01F0h-01FFh   Master AY-3-8914 PSG + dual hand controllers (01FEh Right, 01FFh Left)
;;;;   0200h-035Fh   System RAM (352 x 16-bit; 0200h-02EFh = 20x12 BACKTAB)
;;;;   0400h-04FFh   Intellivision II EXEC2 extension ROM (256 x 10-bit; intv2)
;;;;   1000h-1FFFh   EXEC ROM (4096 x 10-bit; 1000h Reset, 1004h VBlank INTRM)
;;;;   3000h-37FFh   GROM (2048 x 8-bit)
;;;;   3800h-3FFFh   GRAM (512 x 8-bit mirrored 4x; VBlank / display-off window locked)
;;;;   4000h-4FFFh   ECS RAM (2048 x 8-bit mirrored 2x; intv-ecs)
;;;;   xFFFh (W)     Mattel ECS page-flipping: write xA5y selects bank y (0..3) on page x
;;;;   Cartridge     Intellicart .rom 256-word segments & banked 4 KiW pages (5000h+, D000h+, etc.)

(in-package :sys.intv)

;;; ---- Dual 16-Direction Disc + 12-Key Keypad + 3 Side Action Buttons ([MAME] intv.cpp) ----

(declaim (type (simple-array u8 (2)) *ctrl-disc* *ctrl-action* *ctrl-keypad*)
         (type (simple-array u8 (16)) *disc-codes*)
         (type (simple-array u8 (12)) *keypad-codes*))

;; 16-direction disc active-high codes (inverted to active-low on AY-3-8914 ports):
;; 0=N, 1=NNE, 2=NE, 3=ENE, 4=E, 5=ESE, 6=SE, 7=SSE, 8=S, 9=SSW, 10=SW, 11=WSW, 12=W, 13=WNW, 14=NW, 15=NNW
(defparameter *disc-codes*
  (make-array 16 :element-type 'u8
              :initial-contents '(#x04 #x14 #x16 #x06 #x02 #x12 #x13 #x03
                                  #x01 #x11 #x19 #x09 #x08 #x18 #x1C #x0C)))

;; 12-key keypad active-high codes: 0..8 = keys 1..9, 9 = Clear, 10 = 0, 11 = Enter
(defparameter *keypad-codes*
  (make-array 12 :element-type 'u8
              :initial-contents '(#x81 #x41 #x21 #x82 #x42 #x22
                                  #x84 #x44 #x24 #x88 #x48 #x28)))

(defparameter *ctrl-disc*   (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *ctrl-action* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *ctrl-keypad* (make-array 2 :element-type 'u8 :initial-element 0))

(defun intv-sync-controllers ()
  "drive active-low controller matrix onto Master AY-3-8914 Port A (Right=1) and Port B (Left=0)"
  (let ((left  (logxor (logior (aref *ctrl-disc* 0) (aref *ctrl-action* 0) (aref *ctrl-keypad* 0)) #xFF))
        (right (logxor (logior (aref *ctrl-disc* 1) (aref *ctrl-action* 1) (aref *ctrl-keypad* 1)) #xFF)))
    (declare (type u8 left right))
    (ay14-set-ports 0 right left))
  nil)

(defun intv-io-power-on ()
  (dotimes (i 2)
    (setf (aref *ctrl-disc* i) 0
          (aref *ctrl-action* i) 0
          (aref *ctrl-keypad* i) 0))
  (intv-sync-controllers)
  nil)

(defun intv-disc-set (player dir)
  "set 16-direction disc DIR (0..15, or >=16 for released) for PLAYER (0=Left, 1=Right)"
  (declare (type u8 player dir))
  (let ((p (logand player 1)))
    (declare (type u8 p))
    (setf (aref *ctrl-disc* p) (if (< dir 16) (aref *disc-codes* dir) 0))
    (intv-sync-controllers))
  nil)

(defun intv-action-set (player mask)
  "set 3 side action buttons (bit 0=Top A0h, bit 1=Lower-Left 60h, bit 2=Lower-Right C0h) for PLAYER (0..1)"
  (declare (type u8 player mask))
  (let ((p (logand player 1))
        (code 0))
    (declare (type u8 p code))
    (when (logbitp 0 mask) (setq code (logior code #xA0)))
    (when (logbitp 1 mask) (setq code (logior code #x60)))
    (when (logbitp 2 mask) (setq code (logior code #xC0)))
    (setf (aref *ctrl-action* p) code)
    (intv-sync-controllers))
  nil)

(defun intv-keypad-set (player key)
  "set 12-key keypad KEY (0..8='1'..'9', 9=Clear, 10='0', 11=Enter, >=12 released) for PLAYER (0..1)"
  (declare (type u8 player key))
  (let ((p (logand player 1)))
    (declare (type u8 p))
    (setf (aref *ctrl-keypad* p) (if (< key 12) (aref *keypad-codes* key) 0))
    (intv-sync-controllers))
  nil)

(defun intv-pad-set (player mask)
  "map generic host pad MASK (0=A/Top, 1=B/LowL, 2=X/LowR, 3=Start/Enter, 4=Up, 5=Down, 6=Left, 7=Right)"
  (declare (type u8 player) (type u16 mask))
  (let* ((p (logand player 1))
         (u (if (logbitp 4 mask) 1 0))
         (d (if (logbitp 5 mask) 1 0))
         (l (if (logbitp 6 mask) 1 0))
         (r (if (logbitp 7 mask) 1 0))
         (dir (cond ((and (= u 1) (= r 1)) 2)
                    ((and (= d 1) (= r 1)) 6)
                    ((and (= d 1) (= l 1)) 10)
                    ((and (= u 1) (= l 1)) 14)
                    ((= u 1) 0)
                    ((= r 1) 4)
                    ((= d 1) 8)
                    ((= l 1) 12)
                    (t 16)))
         (act (logior (if (logbitp 0 mask) 1 0)
                      (if (logbitp 1 mask) 2 0)
                      (if (logbitp 2 mask) 4 0)))
         (key (if (logbitp 3 mask) 11 12)))
    (declare (type u8 p u d l r dir act key))
    (intv-disc-set p dir)
    (intv-action-set p act)
    (intv-keypad-set p key))
  nil)

;;; ---- Intellivoice SP0256-012 + SPB640 64-word Speech FIFO (0080h-0081h) ------------------

(declaim (type (simple-array u16 (64)) *ivoice-fifo*)
         (type u8 *ivoice-head* *ivoice-tail* *ivoice-count* *ivoice-busy*)
         (type u16 *ivoice-ald*)
         (type u32 *ivoice-timer*))

(defparameter *ivoice-fifo* (make-array 64 :element-type 'u16 :initial-element 0))
(defparameter *ivoice-head* 0)
(defparameter *ivoice-tail* 0)
(defparameter *ivoice-count* 0)
(defparameter *ivoice-busy* 0)
(defparameter *ivoice-ald* 0)
(defparameter *ivoice-timer* 0)

(defun intv-voice-enable (on)
  "enable (1) or disable (0) the Intellivoice SP0256-012 peripheral at 0080h-0081h"
  (declare (type u8 on))
  (setq *ivoice-en* (if (/= on 0) 1 0))
  nil)

(defun ivoice-reset ()
  (dotimes (i 64) (setf (aref *ivoice-fifo* i) 0))
  (setq *ivoice-head* 0 *ivoice-tail* 0 *ivoice-count* 0
        *ivoice-busy* 0 *ivoice-ald* 0 *ivoice-timer* 0)
  nil)

(defun ivoice-tick (dt)
  "advance SP0256-012 busy timer by DT CP1610 cycles and drain speech FIFO"
  (declare (type u32 dt))
  (when (= *ivoice-en* 0) (return-from ivoice-tick nil))
  (when (> *ivoice-timer* 0)
    (if (> *ivoice-timer* dt)
        (setq *ivoice-timer* (- *ivoice-timer* dt))
        (progn
          (setq *ivoice-timer* 0 *ivoice-busy* 0)
          (when (> *ivoice-count* 0)
            (setq *ivoice-head* (logand (+ *ivoice-head* 1) 63)
                  *ivoice-count* (- *ivoice-count* 1)
                  *ivoice-busy* 1
                  *ivoice-timer* 2048)))))
  nil)

(defun ivoice-read (addr)
  "read Intellivoice 0080h (SP0256 status: bit 15=ALD busy, bit 14=FIFO full) or 0081h"
  (declare (type u16 addr))
  (if (= (logand addr 1) 0)
      (logior (if (/= *ivoice-busy* 0) #x8000 0)
              (if (>= *ivoice-count* 64) #x4000 0))
      (if (> *ivoice-count* 0)
          (aref *ivoice-fifo* *ivoice-head*)
          0)))

(defun ivoice-write (addr val)
  "write Intellivoice 0080h (ALD allophone/phrase address) or 0081h (push 10-bit FIFO word)"
  (declare (type u16 addr val))
  (if (= (logand addr 1) 0)
      (setq *ivoice-ald* (logand val #x03FF)
            *ivoice-busy* 1
            *ivoice-timer* 2048)
      (when (< *ivoice-count* 64)
        (setf (aref *ivoice-fifo* *ivoice-tail*) (logand val #x03FF))
        (setq *ivoice-tail* (logand (+ *ivoice-tail* 1) 63)
              *ivoice-count* (+ *ivoice-count* 1))))
  nil)

;;; ---- Cartridge / Intellicart / Mattel Page-Flipping Bus Access ---------------------------

(defun intv-cart-slot-addr (page bank off)
  "flat guest memory byte offset for 4 KiW PAGE (0..15), Mattel BANK (0..3), word OFF (0..4095)"
  (declare (type u32 page bank off))
  (+ +cart-mem+ (ash (+ (ash (+ (* page 4) bank) 12) off) 1)))

(defun intv-icart-addr (addr)
  "translate CP1610 word address ADDR through Intellicart 2 KiW bankswitch table -> byte offset"
  (declare (type u16 addr))
  (let* ((blk (ash addr -11))
         (attr (aref *icart-attr* blk))
         (word-addr (if (logbitp 3 attr)
                        (logand (+ (ash (the u32 (aref *icart-bank* blk)) 8)
                                   (logand addr #x07FF))
                                #xFFFF)
                        addr)))
    (declare (type u8 blk attr) (type u32 word-addr))
    (+ +icart-mem+ (ash word-addr 1))))

(defun intv-cart-read16 (addr)
  "read 16-bit word from Intellicart (.rom) or Mattel banked cartridge (.int/.bin/ECS)"
  (declare (type u16 addr))
  (when (= *icart-active* 1)
    (let* ((blk (ash addr -11))
           (attr (aref *icart-attr* blk))
           (seg (ash addr -8)))
      (declare (type u8 blk attr seg))
      (when (or (logbitp 0 attr) (/= (aref *icart-seg-present* seg) 0))
        (let ((v (mem-read 16 (intv-icart-addr addr) :be)))
          (declare (type u16 v))
          (return-from intv-cart-read16 (if (logbitp 2 attr) (logand v #xFF) v))))))
  (let* ((page (ash addr -12))
         (bank (aref *page-bank* page))
         (slot (+ (* page 4) bank)))
    (declare (type u8 page bank slot))
    (if (/= (aref *page-has-bank* slot) 0)
        (mem-read 16 (intv-cart-slot-addr page bank (logand addr #x0FFF)) :be)
        #xFFFF)))

(defun intv-cart-write16 (addr val)
  "handle Mattel page-flipping (xFFFh) and Intellicart writable RAM segments"
  (declare (type u16 addr val))
  ;; Mattel ECS / paged ROM bankswitching: write xA5y to xFFFh selects bank y on page x
  (when (= (logand addr #x0FFF) #x0FFF)
    (let ((page (ash addr -12)))
      (declare (type u8 page))
      (when (= (logand val #xFFF0) (logior (ash (the u16 page) 12) #x0A50))
        (setf (aref *page-bank* page) (logand val 3))
        (return-from intv-cart-write16 nil))))
  ;; Intellicart writable 2 KiW segment
  (when (= *icart-active* 1)
    (let* ((blk (ash addr -11))
           (attr (aref *icart-attr* blk)))
      (declare (type u8 blk attr))
      (when (logbitp 1 attr)
        (let ((v (if (logbitp 2 attr) (logand val #xFF) val)))
          (declare (type u16 v))
          (mem-write 16 (intv-icart-addr addr) v :be)))))
  nil)

;;; ---- CP1610 Bus Callbacks (redefining ISA.CP1610 notinline hooks) ------------------------

(defun intv-peek16 (addr)
  "side-effect-free 16-bit peek at CP1610 word address ADDR"
  (declare (type u16 addr))
  (cond
    ((<= addr #x003F) (if (< addr #x20) (stic-read (logand addr #x3F)) #x3FFF))
    ((and (>= addr #x0080) (<= addr #x0081) (= *ivoice-en* 1)) (ivoice-read addr))
    ((and (>= addr #x00F0) (<= addr #x00FF) (machine-model-has intv :ecs))
     (ay14-read 1 (logand addr #x0F)))
    ((and (>= addr #x0100) (<= addr #x01EF)) (aref *scratch-ram* (- addr #x0100)))
    ((and (>= addr #x01F0) (<= addr #x01FF)) (ay14-read 0 (logand addr #x0F)))
    ((and (>= addr #x0200) (<= addr #x035F)) (aref *sys-ram* (- addr #x0200)))
    ((and (>= addr #x0400) (<= addr #x04FF) (machine-model-has intv :intv2))
     (aref *exec2-rom* (- addr #x0400)))
    ((and (>= addr #x1000) (<= addr #x1FFF)) (aref *exec-rom* (- addr #x1000)))
    ((and (>= addr #x3000) (<= addr #x37FF)) (aref *grom* (- addr #x3000)))
    ((and (>= addr #x3800) (<= addr #x3FFF)) (aref *gram* (logand addr #x01FF)))
    ((and (>= addr #x4000) (<= addr #x4FFF) (machine-model-has intv :ecs))
     (aref *ecs-ram* (logand addr #x07FF)))
    (t (intv-cart-read16 addr))))

(defun isa.cp1610:cp1610-read16 (addr)
  (declare (type u16 addr))
  (cond
    ((<= addr #x003F) (stic-read (logand addr #x3F)))
    ((and (>= addr #x0040) (<= addr #x005F) (= *icart-active* 1))
     (aref *icart-bank* (- addr #x0040)))
    ((and (>= addr #x0080) (<= addr #x0081) (= *ivoice-en* 1)) (ivoice-read addr))
    ((and (>= addr #x00F0) (<= addr #x00FF) (machine-model-has intv :ecs))
     (ay14-read 1 (logand addr #x0F)))
    ((and (>= addr #x0100) (<= addr #x01EF)) (aref *scratch-ram* (- addr #x0100)))
    ((and (>= addr #x01F0) (<= addr #x01FF)) (ay14-read 0 (logand addr #x0F)))
    ((and (>= addr #x0200) (<= addr #x035F)) (aref *sys-ram* (- addr #x0200)))
    ((and (>= addr #x0400) (<= addr #x04FF) (machine-model-has intv :intv2))
     (aref *exec2-rom* (- addr #x0400)))
    ((and (>= addr #x1000) (<= addr #x1FFF)) (aref *exec-rom* (- addr #x1000)))
    ((and (>= addr #x3000) (<= addr #x37FF))
     (if (= (stic-accessible-p) 1) (aref *grom* (- addr #x3000)) #xFFFF))
    ((and (>= addr #x3800) (<= addr #x3FFF))
     (if (= (stic-accessible-p) 1) (aref *gram* (logand addr #x01FF)) #xFFFF))
    ((and (>= addr #x4000) (<= addr #x4FFF) (machine-model-has intv :ecs))
     (aref *ecs-ram* (logand addr #x07FF)))
    (t (intv-cart-read16 addr))))

(defun isa.cp1610:cp1610-write16 (addr val)
  (declare (type u16 addr val))
  (cond
    ((<= addr #x003F) (stic-write (logand addr #x3F) val))
    ((and (>= addr #x0040) (<= addr #x005F) (= *icart-active* 1))
     ;; Intellicart bankswitch register: low 8 bits set 256-word base page for 2 KiW block
     (setf (aref *icart-bank* (- addr #x0040)) (logand val #xFF)))
    ((and (>= addr #x0080) (<= addr #x0081) (= *ivoice-en* 1)) (ivoice-write addr val))
    ((and (>= addr #x00F0) (<= addr #x00FF) (machine-model-has intv :ecs))
     (ay14-write 1 (logand addr #x0F) val))
    ((and (>= addr #x0100) (<= addr #x01EF))
     (setf (aref *scratch-ram* (- addr #x0100)) (logand val #xFF)))
    ((and (>= addr #x01F0) (<= addr #x01FF))
     (ay14-write 0 (logand addr #x0F) val))
    ((and (>= addr #x0200) (<= addr #x035F))
     (setf (aref *sys-ram* (- addr #x0200)) val))
    ((and (>= addr #x3800) (<= addr #x3FFF))
     (when (= (stic-accessible-p) 1)
       (setf (aref *gram* (logand addr #x01FF)) (logand val #xFF))))
    ((and (>= addr #x4000) (<= addr #x4FFF) (machine-model-has intv :ecs))
     (setf (aref *ecs-ram* (logand addr #x07FF)) (logand val #xFF)))
    (t (intv-cart-write16 addr val)))
  nil)
