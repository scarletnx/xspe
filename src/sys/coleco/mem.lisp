;;;; mem.lisp - ColecoVision memory map, SGM RAM/AY-3-8910, MegaCart, controllers & spinners.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Z80 memory map ([MAME] src/mame/coleco/coleco.cpp, megacart.cpp):
;;;;   0000h-1FFFh   8 KiB BIOS ROM (or lower 8 KiB SGM RAM when port 7Fh bit 1 = 0)
;;;;   2000h-7FFFh   24 KiB SGM RAM (when port 53h bit 0 = 1)
;;;;   6000h-7FFFh   1 KiB stock Work RAM mirrored 8x (when SGM RAM disabled)
;;;;   8000h-FFFFh   Standard <=32 KiB cartridge ROM, OR MegaCart (>32 KiB):
;;;;                   8000h-BFFFh fixed last 16 KiB bank, C000h-FFFFh switchable 16 KiB bank,
;;;;                   reads from FFC0h-FFFFh select bank (addr & 3Fh) mod num_banks.
;;;;
;;;; Z80 I/O map ([MAME] coleco.cpp):
;;;;   W 50h         SGM AY-3-8910 register address latch
;;;;   W 51h         SGM AY-3-8910 register data write
;;;;   R 52h         SGM AY-3-8910 register data read
;;;;   W 53h         SGM RAM enable (bit 0 = 1 maps 24 KiB RAM at 2000h-7FFFh)
;;;;   W 7Fh         SGM BIOS swap (bit 1 = 0 maps 8 KiB SGM RAM at 0000h-1FFFh; 1 = BIOS)
;;;;   W 80h-9Fh     Select keypad mode (*ctrl-mode* = 0)
;;;;   R/W A0h-BFh   TMS9918A VDP (bit 0 = 0 Data, bit 0 = 1 Status/Control; VBlank -> Z80 NMI)
;;;;   W C0h-DFh     Select joystick mode (*ctrl-mode* = 1)
;;;;   W E0h-FFh     SN76489 PSG write
;;;;   R E0h-FFh     Controller read (bit 1 = 0 Player 1, bit 1 = 1 Player 2; bits 5..4 = spinner
;;;;                 quadrature phase/direction; spinner motion asserts Z80 IRQ)

(in-package :sys.coleco)

(declaim (type (simple-array u8 (2)) *joy-state* *key-state* *spinner-bits*)
         (type (simple-array s16 (2)) *spinner-cnt*))

;; Active-low joystick (bit 0 Up, 1 Right, 2 Down, 3 Left, 6 Fire L / SAC Yellow)
;; and keypad (bits 3..0 code: 0Fh none, 04h SAC Purple, 08h SAC Blue; bit 6 Fire R / SAC Orange)
(defparameter *joy-state* (make-array 2 :element-type 'u8 :initial-element #xFF))
(defparameter *key-state* (make-array 2 :element-type 'u8 :initial-element #xFF))
;; Quadrature spinner bits 5..4 (active-low: 30h idle, bit 5 = 0 pulse, bit 4 = direction 1=CW/0=CCW)
(defparameter *spinner-bits* (make-array 2 :element-type 'u8 :initial-element #x30))
(defparameter *spinner-cnt* (make-array 2 :element-type 's16 :initial-element 0))

(defun coleco-sgm-enable (on)
  "attach (1) or detach (0) the Opcode Super Game Module expansion"
  (declare (type u8 on))
  (setq *sgm-present* (if (/= on 0) 1 0))
  (when (= *sgm-present* 0)
    (setq *sgm-ram-en* 0 *sgm-bios-off* 0))
  nil)

(defun coleco-io-power-on ()
  (dotimes (i 2)
    (setf (aref *joy-state* i) #xFF
          (aref *key-state* i) #xFF
          (aref *spinner-bits* i) #x30
          (aref *spinner-cnt* i) 0))
  (setq *ctrl-mode* 1)
  nil)

(defun coleco-pad-set (player mask)
  "map generic host pad MASK (0=A/FireL, 1=B/FireR, 2=X/SAC Purple, 3=Y/SAC Blue, 4=Up, 5=Down, 6=Left, 7=Right)"
  (declare (type u8 player) (type u16 mask))
  (let* ((p (logand player 1))
         (j #xFF)
         (k (logior (logand (aref *key-state* p) #xBF) #x40)))
    (declare (type u8 p j k))
    (when (logbitp 4 mask) (setq j (logand j #xFE))) ; Up (bit 0)
    (when (logbitp 7 mask) (setq j (logand j #xFD))) ; Right (bit 1)
    (when (logbitp 5 mask) (setq j (logand j #xFB))) ; Down (bit 2)
    (when (logbitp 6 mask) (setq j (logand j #xF7))) ; Left (bit 3)
    (when (logbitp 0 mask) (setq j (logand j #xBF))) ; Left Fire / SAC Yellow (bit 6)
    (when (logbitp 1 mask) (setq k (logand k #xBF))) ; Right Fire / SAC Orange (bit 6 in keypad mode)
    ;; Super Action Controller extra action codes (Purple = 04h, Blue = 08h)
    (cond ((logbitp 2 mask) (setq k (logior (logand k #xF0) #x04)))
          ((logbitp 3 mask) (setq k (logior (logand k #xF0) #x08))))
    (setf (aref *joy-state* p) j
          (aref *key-state* p) k))
  nil)

(defun coleco-keypad-set (player code)
  "set ColecoVision 4-bit keypad CODE (0..15; 15 = released, 04h = SAC Purple, 08h = SAC Blue) for PLAYER (0..1)"
  (declare (type u8 player code))
  (let ((p (logand player 1)))
    (declare (type u8 p))
    (setf (aref *key-state* p) (logior (logand (aref *key-state* p) #xF0) (logand code #x0F))))
  nil)

(defun coleco-sac-set (player yellow orange purple blue)
  "set Super Action Controller 4 action buttons (1=pressed) for PLAYER (0..1) ([MAME] sac.cpp)"
  (declare (type u8 player yellow orange purple blue))
  (let* ((p (logand player 1))
         (j (logior (logand (aref *joy-state* p) #xBF) (if (/= yellow 0) 0 #x40)))
         (k (logior (logand (aref *key-state* p) #xB0) (if (/= orange 0) 0 #x40)))
         (code (cond ((/= purple 0) #x04)
                     ((/= blue 0) #x08)
                     (t #x0F))))
    (declare (type u8 p j k code))
    (setf (aref *joy-state* p) j
          (aref *key-state* p) (logior k code)))
  nil)

(defun coleco-spinner-move (player delta)
  "queue signed Roller Controller / Super Action Controller spinner quadrature steps DELTA for PLAYER (0..1)"
  (declare (type u8 player) (type s16 delta))
  (let* ((p (logand player 1))
         (sum (+ (the s32 (aref *spinner-cnt* p)) (the s32 delta))))
    (declare (type u8 p) (type s32 sum))
    (setf (aref *spinner-cnt* p) (the s16 (max -32000 (min 32000 sum)))))
  nil)

(defun coleco-spinner-tick ()
  "advance quadrature spinner encoders once per scanline and pulse Z80 IRQ when moving ([MAME] coleco.cpp)"
  (let ((irq 0))
    (declare (type u8 irq))
    (dotimes (p 2)
      (let ((c (aref *spinner-cnt* p)))
        (declare (type s16 c))
        (cond
          ((> c 0)
           (setf (aref *spinner-cnt* p) (- c 1)
                 (aref *spinner-bits* p) #x10) ; bit 5=0 pulse, bit 4=1 clockwise
           (setq irq 1))
          ((< c 0)
           (setf (aref *spinner-cnt* p) (+ c 1)
                 (aref *spinner-bits* p) #x00) ; bit 5=0 pulse, bit 4=0 counter-clockwise
           (setq irq 1))
          (t
           (setf (aref *spinner-bits* p) #x30))))) ; idle high
    (setf (z80-irq *cpu*) irq))
  nil)

(defun coleco-ctrl-read (joy-p player)
  "read controller port for PLAYER (0..1) in joystick (JOY-P=1) or keypad (JOY-P=0) mode with spinner bits 5..4"
  (declare (type u8 joy-p player))
  (let* ((p (logand player 1))
         (base (if (= joy-p 1) (aref *joy-state* p) (aref *key-state* p)))
         (spin (aref *spinner-bits* p)))
    (declare (type u8 p base spin))
    (logior (logand base #xCF) (logand spin #x30))))

;;; ---- SGM & MegaCart Bus Helpers ----------------------------------------------------------

(defun coleco-sgm-port7f (v)
  "SGM port 7Fh write: bit 1 = 0 swaps BIOS out for lower 8 KiB SGM RAM; bit 1 = 1 restores BIOS ([MAME] coleco.cpp)"
  (declare (type u8 v))
  (setq *sgm-bios-off* (if (logbitp 1 v) 0 1))
  nil)

(defun coleco-mega-select (addr)
  "MegaCart bankswitch on read of FFC0h-FFFFh: bank = (addr & 3Fh) mod *mega-banks* ([MAME] megacart.cpp)"
  (declare (type u32 addr))
  (when (> *mega-banks* 0)
    (let ((b (wrap 8 (mod (logand addr #x3F) *mega-banks*))))
      (declare (type u8 b))
      (setq *mega-bank* b
            *mega-bank-off* (ash (the u32 b) 14))))
  nil)

(defun coleco-mega-read-sw (addr)
  "read FFC0h-FFFFh on MegaCart: latch new bank and return ROM byte from selected bank"
  (declare (type u32 addr))
  (coleco-mega-select addr)
  (mem-read 8 (+ +cart+ *mega-bank-off* (logand addr #x3FFF))))

(defun coleco-mega-peek-sw (off)
  "side-effect-free peek of MegaCart FFC0h-FFFFh"
  (declare (type u32 off))
  (mem-read 8 (+ +cart+ *mega-bank-off* #x3FC0 (logand off #x3F))))

;;; ---- Z80 bus (src/isa/z80/bus.lisp): 64 KiB of memory, and the ports ------------------------------

(defbusmap coleco (:bits 16 :sizes (8) :open #xFF :peek (8 (8 isa.z80::z80-rec-peek8))
                   :rom-p isa.z80::z80-rec-code-p :for ((isa.z80::z80-bus)))
  (sgm-lo  #x0000 #x2000 :ram +sgm-ram+ :when (= *sgm-bios-off* 1))
  (bios    #x0000 #x2000 :rom +bios+)
  (sgm-hi  #x2000 #x6000 :ram +sgm-ram-hi+ :when (= *sgm-ram-en* 1))
  (ram     #x6000 #x2000 :ram +ram+ :mirror #x400)
  (mega-lo #x8000 #x4000 :rom +cart+ :from *mega-fixed-off* :when (= *mega-mode* 1))
  (mega-hi #xC000 #x3FC0 :rom +cart+ :from *mega-bank-off* :when (= *mega-mode* 1))
  (mega-sw #xFFC0 #x0040 :read (coleco-mega-read-sw a) :peek (coleco-mega-peek-sw off)
           :when (= *mega-mode* 1))
  (cart    #x8000 #x8000 :rom +cart+ :wraps *cart-size* :when (> *cart-size* 0)))

(defun coleco-update-nmi ()
  "wire TMS9918A VBlank interrupt line directly to Z80 NMI"
  (setf (z80-nmi *cpu*) (tms-irq-p))
  nil)

;; SGM ports (50h-53h, 7Fh) + standard ColecoVision ports (A7=1: 80h-FFh)
(defbusmap isa.z80::z80-io (:bits 8 :sizes (8) :open #xFF)
  (sgm-ay-addr #x50 1 :write (ay-write-addr v) :when (= *sgm-present* 1))
  (sgm-ay-data #x51 1 :write (ay-write-data v) :when (= *sgm-present* 1))
  (sgm-ay-read #x52 1 :read  (ay-read-data)    :when (= *sgm-present* 1))
  (sgm-ram-ctl #x53 1 :write (setq *sgm-ram-en* (logand v 1)) :when (= *sgm-present* 1))
  (sgm-mem-ctl #x7F 1 :write (coleco-sgm-port7f v) :when (= *sgm-present* 1))
  (keypad-mode (:decode #xE0 #x80) :write (setq *ctrl-mode* 0))
  (vdp-data (:decode #xE1 #xA0) :read (tms-read-data) :write (tms-write-data v))
  (vdp-ctrl (:decode #xE1 #xA1) :read (tms-read-status) :write (tms-write-ctrl v) :after (coleco-update-nmi))
  (joystick-mode (:decode #xE0 #xC0) :write (setq *ctrl-mode* 1))
  (joystick (:decode #xE0 #xE0) :read (coleco-ctrl-read 1 (logand (ash off -1) 1))
            :when (= *ctrl-mode* 1))
  (keypad (:decode #xE0 #xE0) :read (coleco-ctrl-read 0 (logand (ash off -1) 1)))
  (psg (:decode #xE0 #xE0) :write (sn-write v)))
