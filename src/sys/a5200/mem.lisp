;;;; mem.lisp - Atari 5200 memory map: 16 KiB RAM, Cart, GTIA (C000h), ANTIC (D400h), POKEY (E800h) + 4-port pots/keypad, 2 KiB BIOS.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.a5200)

;;; ---- 5200 analog pots, keypad scan & HID pad ----------------------------------------------------
;;; Each of the up-to-4 controller ports has:
;;;   - Analog X/Y pots -> POKEY POT0..POT7 (center ~114 / 72h, range 10..228)
;;;   - Bottom fire button -> GTIA TRIG0..TRIG3 (active low)
;;;   - Top fire button -> POKEY SKSTAT bit 3 (Shift pin, active low) for port selected by CONSOL[1:0]
;;;   - 15-button keypad (0..9, *, #, START, PAUSE, RESET) -> POKEY KBCODE (bits 4:1) + Key IRQ

(defhid-pad a5200-pad
  (fire    :button :place (30 10)   :bit 0)
  (fire2   :button :place (40 0)    :bit 1)
  (start   :button :place (10 -5)   :bit 2 :role :start)
  (pause   :button :place (-10 -5)  :bit 3 :role :select)
  (stick-x :axis   :axis :x :place (-25 0) :form :u8)
  (stick-y :axis   :axis :y :place (-25 0) :form :u8))

(declaim (type (simple-array u8 (8)) *a52-pot-target* *a52-pot-val*)
         (type (simple-array u8 (4)) *a52-top-fire* *a52-key-code* *a52-key-down*)
         (type u8 *a52-allpot*)
         (type u16 *a52-pot-timer*))

(defparameter *a52-pot-target* (make-array 8 :element-type 'u8 :initial-element #x72))
(defparameter *a52-pot-val*    (make-array 8 :element-type 'u8 :initial-element #x72))
(defparameter *a52-top-fire*   (make-array 4 :element-type 'u8 :initial-element 0))
(defparameter *a52-key-code*   (make-array 4 :element-type 'u8 :initial-element #xFF))
(defparameter *a52-key-down*   (make-array 4 :element-type 'u8 :initial-element 0))
(defparameter *a52-allpot*     0)
(defparameter *a52-pot-timer*  0)

(defun a52-io-reset ()
  (dotimes (i 8) (setf (aref *a52-pot-target* i) #x72 (aref *a52-pot-val* i) #x72))
  (dotimes (i 4) (setf (aref *a52-top-fire* i) 0 (aref *a52-key-code* i) #xFF (aref *a52-key-down* i) 0))
  (setq *a52-allpot* 0 *a52-pot-timer* 0)
  nil)

(defun a52-set-pot (idx val)
  "set analog pot IDX (0..7) target value (10..228; 114=center)"
  (declare (type u8 idx val))
  (setf (aref *a52-pot-target* (logand idx 7)) val)
  nil)

(defun a52-set-fire (port bottom top)
  "set PORT (0..3) bottom fire (GTIA TRIG, 1=pressed) and top fire (POKEY SKSTAT bit 3, 1=pressed)"
  (declare (type u8 port bottom top))
  (let ((p (logand port 3)))
    (declare (type u8 p))
    (gtia-set-trig p (if (/= bottom 0) 0 1))
    (setf (aref *a52-top-fire* p) (if (/= top 0) 1 0)))
  nil)

(defun a52-set-keypad (port key4 pressed)
  "set PORT (0..3) 4-bit keypad scan code KEY4 (e.g. Ch=START, 8h=PAUSE, 4h=RESET [A5200-HM] *(unverified)*)"
  (declare (type u8 port key4 pressed))
  (let ((p (logand port 3)))
    (declare (type u8 p))
    (setf (aref *a52-key-code* p) (logand (ash key4 1) #x1E)
          (aref *a52-key-down* p) (if (/= pressed 0) 1 0))
    (when (= p (logand *gtia-consol* 3))
      (pokey-set-key (aref *a52-key-code* p) (aref *a52-key-down* p))))
  nil)

(defun a52-poll-pads ()
  "poll host HID pads into Atari 5200 analog pots, fire buttons and keypad"
  (let ((n (a52-ports)))
    (declare (type u8 n))
    (dotimes (p n)
      (let* ((s (host-hid-sample p))
             (b (hid-pad-buttons a5200-pad s p))
             (ax (hid-pad-axis a5200-pad stick-x p s))
             (ay (hid-pad-axis a5200-pad stick-y p s))
             ;; Scale 0..255 axis into 5200 pot range 14..214 (center ~114)
             (px (+ 14 (floor (* (the u32 ax) 200) 255)))
             (py (+ 14 (floor (* (the u32 ay) 200) 255))))
        (declare (type u64 s) (type u32 b) (type u8 ax ay px py))
        (a52-set-pot (* p 2) px)
        (a52-set-pot (+ (* p 2) 1) py)
        (a52-set-fire p (if (logbitp 0 b) 1 0) (if (logbitp 1 b) 1 0))
        (cond ((logbitp 2 b) (a52-set-keypad p #x0C 1)) ; START
              ((logbitp 3 b) (a52-set-keypad p #x08 1)) ; PAUSE
              (t             (a52-set-keypad p 0 0))))))
  nil)

(defun a52-pot-tick-line ()
  "advance pot scan timer once per scanline"
  (when (> *a52-pot-timer* 0)
    (setq *a52-pot-timer* (- *a52-pot-timer* 1))
    (when (= *a52-pot-timer* 0)
      (setq *a52-allpot* 0)))
  nil)

(defun a52-update-irq ()
  (setf (m6502-irq *cpu*) (if (= (pokey-irq-p) 1) 1 0))
  nil)

(defun a52-pokey-read (off)
  "read POKEY register OFF (0..15) with Atari 5200 4-port analog pots and top-fire SKSTAT"
  (declare (type u8 off))
  (let ((r (logand off #x0F)))
    (declare (type u8 r))
    (cond
      ((< r 8)
       (let ((port (ash r -1)))
         (declare (type u8 port))
         (if (or (>= port (a52-ports)) (not (logbitp 2 *gtia-consol*)))
             #xE4
             (aref *a52-pot-val* r))))
      ((= r #x08) (if (logbitp 2 *gtia-consol*) *a52-allpot* #xFF))
      ((= r #x0F)
       (let* ((base (pokey-read #x0F))
              (sel (logand *gtia-consol* 3)))
         (declare (type u8 base sel))
         (if (and (< sel (a52-ports)) (= (aref *a52-top-fire* sel) 1))
             (logand base #xF7)
             base)))
      (t (pokey-read r)))))

(defun a52-pokey-write (off v)
  "write POKEY register OFF (0..15); POTGO latches current 4-port analog pots"
  (declare (type u8 off v))
  (let ((r (logand off #x0F)))
    (declare (type u8 r))
    (when (= r #x0B) ; POTGO
      (dotimes (i 8) (setf (aref *a52-pot-val* i) (aref *a52-pot-target* i)))
      (setq *a52-allpot* #xFF *a52-pot-timer* 228))
    (pokey-write r v)
    (a52-update-irq))
  nil)

;;; ---- HLE BIOS stub (when no 2 KiB --bios ROM is loaded in hle mode) -----------------------------

(defun a52-install-hle-bios ()
  "install a minimal Atari 5200 HLE BIOS at F800h..FFFFh: resets stack/RAM vectors,
   dispatches NMI (DLI -> $0200, VBI -> $0202) and IRQ (POKEY -> $0206..$020C), and jumps to ($BFFE)"
  (dotimes (i #x0800) (mem-write 8 (+ +bios-rom+ i) 0))
  ;; F800h..FBFFh: simple placeholder glyph bits so Mode 2 text is visible even without BIOS font
  (dotimes (c 64)
    (let ((base (+ +bios-rom+ (* c 8))))
      (declare (type u32 base))
      (mem-write 8 (+ base 1) #x3C) (mem-write 8 (+ base 2) #x66)
      (mem-write 8 (+ base 3) #x66) (mem-write 8 (+ base 4) #x7E)
      (mem-write 8 (+ base 5) #x66) (mem-write 8 (+ base 6) #x3C)))
  ;; FC00h: Default RTI (FC00h: 40h)
  (mem-write 8 (+ +bios-rom+ #x400) #x40)
  ;; FC10h: NMI dispatcher: BIT $D40F; BPL vbi; JMP ($0200); vbi: PHA;TXA;PHA;TYA;PHA; JMP ($0202)
  ;;   FC10: 2C 0F D4  BIT $D40F
  ;;   FC13: 10 03     BPL $FC18
  ;;   FC15: 6C 00 02  JMP ($0200)
  ;;   FC18: 48 8A 48 98 48  PHA; TXA; PHA; TYA; PHA
  ;;   FC1D: 6C 02 02  JMP ($0202)
  (let ((b (+ +bios-rom+ #x410)))
    (declare (type u32 b))
    (mem-write 8 (+ b 0) #x2C) (mem-write 8 (+ b 1) #x0F) (mem-write 8 (+ b 2) #xD4)
    (mem-write 8 (+ b 3) #x10) (mem-write 8 (+ b 4) #x03)
    (mem-write 8 (+ b 5) #x6C) (mem-write 8 (+ b 6) #x00) (mem-write 8 (+ b 7) #x02)
    (mem-write 8 (+ b 8) #x48) (mem-write 8 (+ b 9) #x8A) (mem-write 8 (+ b 10) #x48)
    (mem-write 8 (+ b 11) #x98) (mem-write 8 (+ b 12) #x48)
    (mem-write 8 (+ b 13) #x6C) (mem-write 8 (+ b 14) #x02) (mem-write 8 (+ b 15) #x02))
  ;; FC30h: Default VBI handler: STA $D40F; PLA; TAY; PLA; TAX; PLA; RTI
  (let ((b (+ +bios-rom+ #x430)))
    (declare (type u32 b))
    (mem-write 8 (+ b 0) #x8D) (mem-write 8 (+ b 1) #x0F) (mem-write 8 (+ b 2) #xD4)
    (mem-write 8 (+ b 3) #x68) (mem-write 8 (+ b 4) #xA8) (mem-write 8 (+ b 5) #x68)
    (mem-write 8 (+ b 6) #xAA) (mem-write 8 (+ b 7) #x68) (mem-write 8 (+ b 8) #x40))
  ;; FC40h: IRQ dispatcher: PHA; JMP ($0200+6 = $0206) or RTI -> simpler: JMP ($0206)
  (let ((b (+ +bios-rom+ #x440)))
    (declare (type u32 b))
    (mem-write 8 (+ b 0) #x6C) (mem-write 8 (+ b 1) #x06) (mem-write 8 (+ b 2) #x02))
  ;; FC50h: Reset routine: SEI; CLD; LDX #$FF; TXS; JMP ($BFFE)
  (let ((b (+ +bios-rom+ #x450)))
    (declare (type u32 b))
    (mem-write 8 (+ b 0) #x78) (mem-write 8 (+ b 1) #xD8)
    (mem-write 8 (+ b 2) #xA2) (mem-write 8 (+ b 3) #xFF) (mem-write 8 (+ b 4) #x9A)
    (mem-write 8 (+ b 5) #x6C) (mem-write 8 (+ b 6) #xFE) (mem-write 8 (+ b 7) #xBF))
  ;; Hardware vectors at FFFAh..FFFFh
  (mem-write 8 (+ +bios-rom+ #x7FA) #x10) (mem-write 8 (+ +bios-rom+ #x7FB) #xFC) ; NMI -> FC10h
  (mem-write 8 (+ +bios-rom+ #x7FC) #x50) (mem-write 8 (+ +bios-rom+ #x7FD) #xFC) ; RST -> FC50h
  (mem-write 8 (+ +bios-rom+ #x7FE) #x40) (mem-write 8 (+ +bios-rom+ #x7FF) #xFC) ; IRQ -> FC40h
  nil)

;;; ---- 6502 bus map (DEFBUSMAP) -------------------------------------------------------------------

(declaim (notinline a52-tick-cycle))
(defun a52-tick-cycle () nil)

(defbusmap a52 (:bits 16 :sizes (8) :open #xFF :peek ((8 a52-peek8) (8 isa.m6502::m6502-bus-peek8))
                :for ((isa.m6502::m6502-bus :before (a52-tick-cycle))))
  (ram   #x0000 #x4000 :ram +ram+)
  (cart  #x4000 #x8000 :read (cart-read a) :write (cart-write a v) :peek (cart-peek a))
  (gtia  #xC000 #x1000 :mirror #x20 :read (gtia-read off) :write (gtia-write off v))
  (antic #xD400 #x0400 :mirror #x10 :read (antic-read off) :write (antic-write off v))
  (pokey #xE800 #x0800 :mirror #x10 :read (a52-pokey-read off) :write (a52-pokey-write off v))
  (bios  #xF800 #x0800 :rom +bios-rom+))

(defun a52-dma-read8 (addr)
  "ANTIC DMA read across 16 KiB RAM, Cartridge ROM, or 2 KiB BIOS"
  (declare (type u16 addr))
  (a52-peek8 addr))
