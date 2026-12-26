;;;; cart.lisp - WonderSwan Bandai 2001/2003 mapper, SRAM, internal/cart EEPROM, RTC, .ws/.wsc loader.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts [MAME src/devices/bus/wswan/rom.cpp, src/mame/bandai/wswan.cpp]:
;;;;   - Bandai 2001/2003 banking:
;;;;       C0h BANK_ROM2 (linear 40000h-FFFFFh, 16-bit write supported on 2003)
;;;;       C1h BANK_RAM  (SRAM bank 10000h-1FFFFh)
;;;;       C2h BANK_ROM0 (64 KiB ROM bank 20000h-2FFFFh)
;;;;       C3h BANK_ROM1 (64 KiB ROM bank 30000h-3FFFFh)
;;;;   - Internal 93LCx6 EEPROM (BAh-BFh, 1 KiB WS / 2 KiB WSC) & Cartridge EEPROM (C4h-C8h)
;;;;   - Seiko S-3511A Cartridge RTC (CAh-CBh)
;;;;   - .ws/.wsc 16-byte ROM footer at (ROM_SIZE - 16)

(in-package :sys.wswan)

;;; ---- Mapper, EEPROM & RTC State ----------------------------------------------------------------

(declaim (type u16 *bank-rom2* *bank-ram* *bank-rom0* *bank-rom1*
               *ieep-data* *ieep-addr* *ceep-data* *ceep-addr*)
         (type u8 *ieep-cmd* *ieep-wr-en* *ceep-cmd* *ceep-wr-en*
               *rtc-cmd* *rtc-idx* *rtc-len* *rtc-status*)
         (type u32 *rtc-cyc*)
         (type (simple-array u8 (8)) *rtc-buf*))

(defparameter *bank-rom2* #xFF)
(defparameter *bank-ram* 0)
(defparameter *bank-rom0* #xFF)
(defparameter *bank-rom1* #xFF)
(defparameter *ieep-data* 0)
(defparameter *ieep-addr* 0)
(defparameter *ieep-cmd* 0)
(defparameter *ieep-wr-en* 0)
(defparameter *ceep-data* 0)
(defparameter *ceep-addr* 0)
(defparameter *ceep-cmd* 0)
(defparameter *ceep-wr-en* 0)
(defparameter *rtc-cmd* 0)
(defparameter *rtc-idx* 0)
(defparameter *rtc-len* 0)
(defparameter *rtc-status* #x40)        ; S-3511A status register (bit 6 = 24-hour mode) [MESEN]
(defparameter *rtc-cyc* 0)
(defparameter *rtc-buf* (make-array 8 :element-type 'u8 :initial-contents '(0 1 1 0 12 0 0 0)))

(defun cart-reset ()
  (setq *bank-rom2* #xFF *bank-ram* 0 *bank-rom0* #xFF *bank-rom1* #xFF
        *ieep-data* 0 *ieep-addr* 0 *ieep-cmd* 0 *ieep-wr-en* 0
        *ceep-data* 0 *ceep-addr* 0 *ceep-cmd* 0 *ceep-wr-en* 0
        *rtc-cmd* 0 *rtc-idx* 0 *rtc-len* 0 *rtc-status* #x40 *rtc-cyc* 0)
  (setf (aref *rtc-buf* 0) #x00         ; year 2000 (BCD)
        (aref *rtc-buf* 1) #x01         ; month Jan
        (aref *rtc-buf* 2) #x01         ; day 1
        (aref *rtc-buf* 3) #x06         ; day of week
        (aref *rtc-buf* 4) #x12         ; hour 12
        (aref *rtc-buf* 5) #x00         ; min 00
        (aref *rtc-buf* 6) #x00)        ; sec 00
  nil)

;;; ---- 93LCx6 EEPROM Helper (Shared by Internal & Cartridge EEPROMs) -----------------------------

(defun eeprom-exec (base mask addr-var data-var wr-en-p cmd)
  "Execute 93LCx6 EEPROM command (bit 4=read, bit 5=write, bit 6=erase, EWEN/EWDS) [MAME]."
  (declare (type u32 base mask) (type u16 addr-var data-var) (type u8 wr-en-p cmd))
  (let* ((word-off (logand (* addr-var 2) mask))
         (ea (+ base word-off)))
    (declare (type u32 word-off ea))
    (cond
      ;; Read word (bit 4)
      ((logbitp 4 cmd)
       (logior (mem-read 8 ea) (ash (mem-read 8 (+ ea 1)) 8)))
      ;; Write word (bit 5)
      ((logbitp 5 cmd)
       (when (= wr-en-p 1)
         (mem-write 8 ea (wrap 8 data-var))
         (mem-write 8 (+ ea 1) (wrap 8 (ash data-var -8))))
       data-var)
      ;; Erase word (bit 6)
      ((logbitp 6 cmd)
       (when (= wr-en-p 1)
         (mem-write 8 ea #xFF)
         (mem-write 8 (+ ea 1) #xFF))
       data-var)
      (t data-var))))

(defun ieeprom-cmd-write (v)
  (declare (type u8 v))
  (setq *ieep-cmd* v)
  ;; Address high bits encode EWEN (30h)/EWDS (00h) on 93LCx6
  (when (and (logbitp 4 v) (logbitp 5 v))
    (setq *ieep-wr-en* (if (/= (logand *ieep-addr* #x300) 0) 1 0)))
  (let ((mask (- (machine-model-value wswan :eeprom-size) 2)))
    (declare (type u32 mask))
    (setq *ieep-data* (eeprom-exec +ieeprom+ mask *ieep-addr* *ieep-data* *ieep-wr-en* v)))
  nil)

(defun ceeprom-cmd-write (v)
  (declare (type u8 v))
  (setq *ceep-cmd* v)
  (when (and (logbitp 4 v) (logbitp 5 v))
    (setq *ceep-wr-en* (if (/= (logand *ceep-addr* #x300) 0) 1 0)))
  (setq *ceep-data* (eeprom-exec +ceeprom+ #x7FE *ceep-addr* *ceep-data* *ceep-wr-en* v))
  nil)

;;; ---- Seiko S-3511A Cartridge RTC (Ports CAh/CBh) [MESEN] ---------------------------------------

(defun bcd-inc (b)
  "Increment a 2-digit BCD byte B."
  (declare (type u8 b))
  (let ((lo (+ (logand b #x0F) 1))
        (hi (ash b -4)))
    (declare (type u8 lo hi))
    (if (>= lo 10)
        (logior (ash (+ hi 1) 4) 0)
        (logior (ash hi 4) lo))))

(defun rtc-tick-second ()
  "Advance S-3511A BCD clock by one second."
  (let ((sec (bcd-inc (aref *rtc-buf* 6))))
    (declare (type u8 sec))
    (if (< sec #x60)
        (setf (aref *rtc-buf* 6) sec)
        (let ((min (bcd-inc (aref *rtc-buf* 5))))
          (declare (type u8 min))
          (setf (aref *rtc-buf* 6) 0)
          (if (< min #x60)
              (setf (aref *rtc-buf* 5) min)
              (let ((hr (bcd-inc (logand (aref *rtc-buf* 4) #x3F))))
                (declare (type u8 hr))
                (setf (aref *rtc-buf* 5) 0)
                (if (< hr #x24)
                    (setf (aref *rtc-buf* 4) (logior (if (>= hr #x12) #x80 0) hr))
                    (let ((dow (mod (+ (aref *rtc-buf* 3) 1) 7))
                          (day (bcd-inc (aref *rtc-buf* 2))))
                      (declare (type u8 dow day))
                      (setf (aref *rtc-buf* 4) 0
                            (aref *rtc-buf* 3) dow)
                      (if (<= day #x28)
                          (setf (aref *rtc-buf* 2) day)
                          (setf (aref *rtc-buf* 2) 1)))))))))
  nil)

(defun rtc-advance (cycles)
  "Accumulate CYCLES at 3.072 MHz and step the cartridge RTC once per second [MESEN]."
  (declare (type u32 cycles))
  (when (= *rom-has-rtc* 1)
    (setq *rtc-cyc* (+ *rtc-cyc* cycles))
    (loop while (>= *rtc-cyc* +cpu-hz+) do
      (setq *rtc-cyc* (- *rtc-cyc* +cpu-hz+))
      (rtc-tick-second)))
  nil)

(defun rtc-ctrl-read ()
  (if (= *rom-has-rtc* 1) (logior *rtc-cmd* #x80) #xFF))

(defun rtc-ctrl-write (v)
  (declare (type u8 v))
  (setq *rtc-cmd* v *rtc-idx* 0)
  (let ((cmd (logand v #x1F)))
    (declare (type u8 cmd))
    (when (= cmd #x10) (setq *rtc-status* #x40))
    (setq *rtc-len* (case cmd
                      (#x10 0)          ; reset
                      ((#x12 #x13) 1)   ; status write / read
                      ((#x14 #x15) 7)   ; set / get datetime
                      (#x18 2)          ; alarm
                      (t 0))))
  nil)

(defun rtc-data-read ()
  (if (= *rom-has-rtc* 0)
      #xFF
      (let ((cmd (logand *rtc-cmd* #x1F)))
        (declare (type u8 cmd))
        (cond
          ((= cmd #x13)
           (when (< *rtc-idx* *rtc-len*) (setq *rtc-idx* (+ *rtc-idx* 1)))
           *rtc-status*)
          ((< *rtc-idx* *rtc-len*)
           (let ((v (aref *rtc-buf* (logand *rtc-idx* 7))))
             (declare (type u8 v))
             (setq *rtc-idx* (+ *rtc-idx* 1))
             v))
          (t 0)))))

(defun rtc-data-write (v)
  (declare (type u8 v))
  (when (and (= *rom-has-rtc* 1) (< *rtc-idx* *rtc-len*))
    (let ((cmd (logand *rtc-cmd* #x1F)))
      (declare (type u8 cmd))
      (if (= cmd #x12)
          (setq *rtc-status* (logand v #x6A))
          (setf (aref *rtc-buf* (logand *rtc-idx* 7)) v))
      (setq *rtc-idx* (+ *rtc-idx* 1))))
  nil)

;;; ---- Cartridge ROM/SRAM Access -----------------------------------------------------------------

(defun cart-rom-read8 (bank64 off16)
  "Read byte at 16-bit offset OFF16 in 64 KiB ROM bank BANK64, wrapping modulo *ROM-SIZE*."
  (declare (type u32 bank64 off16))
  (if (= *rom-size* 0)
      #xFF
      (let* ((nbanks (max 1 (ash (+ *rom-size* #xFFFF) -16)))
             (b (mod bank64 nbanks))
             (addr (+ (ash b 16) off16)))
        (declare (type u32 nbanks b addr))
        (mem-read 8 (+ +rom+ (mod addr *rom-size*))))))

(defun cart-sram-read8 (off16)
  (declare (type u32 off16))
  (if (= *sram-size* 0)
      #xFF
      (mem-read 8 (+ +sram+ (mod (+ (ash *bank-ram* 16) off16) *sram-size*)))))

(defun cart-sram-write8 (off16 v)
  (declare (type u32 off16) (type u8 v))
  (when (> *sram-size* 0)
    (mem-write 8 (+ +sram+ (mod (+ (ash *bank-ram* 16) off16) *sram-size*)) v))
  nil)

;;; ---- .ws / .wsc Header Loader ------------------------------------------------------------------

(defun cart-load-bytes (buf len)
  "Load WonderSwan (.ws/.wsc) ROM from staging buffer BUF (LEN bytes) and parse 16-byte footer [MAME]."
  (declare (type u32 buf len))
  (when (< len 16) (return-from cart-load-bytes 1))
  (let ((sz (min len +rom-max+)))
    (declare (type u32 sz))
    (dotimes (i sz)
      (mem-write 8 (+ +rom+ i) (mem-read 8 (+ buf i))))
    (setq *rom-size* sz)
    (let* ((hdr (+ +rom+ (- sz 16)))
           (color-flag (mem-read 8 (+ hdr 7)))
           (save-type (mem-read 8 (+ hdr 11)))
           (flags (mem-read 8 (+ hdr 12)))
           (rtc-flag (mem-read 8 (+ hdr 13))))
      (declare (type u32 hdr) (type u8 color-flag save-type flags rtc-flag))
      (setq *rom-color* (if (/= color-flag 0) 1 0)
            *ws-vertical* (logand flags 1)
            *rom-has-rtc* (if (/= rtc-flag 0) 1 0)
            *sram-size* (case save-type
                          (#x01 #x2000)   ; 8 KiB SRAM
                          (#x02 #x8000)   ; 32 KiB SRAM
                          (#x03 #x20000)  ; 128 KiB SRAM
                          (#x04 #x40000)  ; 256 KiB SRAM
                          (#x05 #x80000)  ; 512 KiB SRAM
                          (t 0))))
    (say 1 "wswan: loaded ROM (" (udec *rom-size*) " bytes, color=" (udec *rom-color*)
         ", vertical=" (udec *ws-vertical*) ", sram=" (udec *sram-size*)
         ", rtc=" (udec *rom-has-rtc*) ")")
    0))

(defun cart-load (arg)
  (declare (type u32 arg))
  (let ((buf (stage-alloc +rom-max+)))
    (declare (type u32 buf))
    (arg-file-load (size arg buf 16 +rom-max+) "wswan" "WonderSwan ROM image (.ws/.wsc)"
      (cart-load-bytes buf size))))
