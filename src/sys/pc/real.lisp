;;;; real.lisp - what the boards of history have and an emulator's PC does not: the PC/XT's 8255 and keyboard port, the
;;;; second serial port, the parallel port, the floppy controller with its DMA, the display cards, the firmware's window.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [IBMPC] and [IBMXT] the system board's ports 60h-63h and its switches; [IBMAT] ports 60h-64h, 70h, 71h; which
;;;; board reads its switches how: [86BOX] src/device/kbc_xt.c.

(in-package :sys.pc)

(declaim (type u32 *opt-video* *opt-monitor-rom* *xt-latch* *xt-full* *xt-low-since* *xt-queue* *xt-queued* *boot-tries* *lpt-data* *lpt-ctl*
               *kbc-cmd* *kbc-mode* *kbc-p1* *kbc-at* *opt-fda* *fda-open* *fdc-irq* *recheck* *port92* *mech2* *mech2-bus* *board-post* *posts* *key-turn* *cmos-filled* *opt-cmos-blank*)
         (type u64 *key-usage*)
         (type u64 *xt-aa-at* *key-at* *refreshed*)
         (type uart *uart2*)
         (type blk *fda*)
         (type (simple-array u8 (256)) *kbc-ram*)
         (type dev.video.cga:cga *cga*)
         (type dev.storage.fdc:fdc *fdc*))
(defparameter *opt-video* 0)            ; 1 cga, 2 mda, 3 vga, 0 the board's class's
(defparameter *opt-monitor-rom* 0)
(defparameter *xt-latch* 0)             ; port 60h's shift register
(defparameter *xt-full* 0)              ; it holds a code: IRQ 1
(defparameter *xt-low-since* 0)         ; the keyboard's clock is held low (port 61h bit 6 clear)
(defparameter *xt-aa-at* 0)             ; when the keyboard's self test is done, 0 none running
(defparameter *xt-queue* 0)
(defparameter *xt-queued* 0)
(defparameter *boot-tries* 0)           ; sectors asked of a disk
(defparameter *lpt-data* 0)
(defparameter *lpt-ctl* 0)
(defparameter *port92* 0)               ; the PS/2 control port A: bit 1 is A20 too
(defparameter *mech2* 0)                ; PCI configuration mechanism 2: CF8h as bytes, 0 closed
(defparameter *mech2-bus* 0)
(defparameter *fdc-irq* 0)
(defparameter *kbc-cmd* 0)              ; the maker's command that waits for its byte at port 60h, 0 none
(defparameter *kbc-mode* 1)             ; CAh, CBh: bit 0 a PS/2 keyboard and mouse
(defparameter *kbc-p1* #xFF)            ; what the program drives of the input port's lines
(defparameter *kbc-at* 0)               ; AFh's address
(defparameter *kbc-ram* (make-array 256 :element-type 'u8 :initial-element 0))
(defparameter *opt-fda* #xFFFFFFFF)
(defparameter *fda-open* 0)
(defparameter *fda* (make-blk))
(defparameter *recheck* 0)              ; 1: when the next event comes may have changed
(defparameter *board-post* 0)           ; the last POST code that was not 0
(defparameter *posts* 0)                ; how many were written
;; the straps a board reads at a port of their own
(declaim (type u32 *straps*))
(defparameter *straps* 0)
;; the firmware's flash chip
(declaim (type dev.storage.romflash:romflash *flash*))
(declaim (type dev.timer.biostmr:biostmr *bios-timer*))
(defparameter *bios-timer* (dev.timer.biostmr:make-biostmr))
(defparameter *flash* (dev.storage.romflash:make-romflash))
(declaim (type dev.misc.hwmon:hwmon *hwmon*))
(defparameter *hwmon* (dev.misc.hwmon:make-hwmon))
(defparameter *key-usage* 0)            ; keys (HID usages, a byte each) pressed in turn, for a firmware that waits for one
(defparameter *key-turn* 0)             ; whose turn it is
(defparameter *cmos-filled* 0)
(defparameter *opt-cmos-blank* 0)       ; the CMOS starts as after its battery was changed
(defparameter *key-at* 0)
(defparameter *refreshed* 0)            ; terminal counts of the refresh channel seen
(defparameter *uart2* (make-uart))
(defparameter *cga* (dev.video.cga:make-cga))
(defparameter *fdc* (dev.storage.fdc:make-fdc))

(defun board-cmos-fill ()
  "the PC/AT's configuration as its setup program leaves it ([IBMAT] section 5: 10h-2Fh): a 1.44 MB drive A, no fixed
   disk, the RAM there is, the checksum of 10h-2Dh in 2Eh, 2Fh; nothing with --cmos-blank"
  (let ((ext (floor (- *ext-top* #x100000) 1024)) (low (floor *low-ram* 1024)) (sum 0))
    (declare (type u32 ext low sum))
    ;; the battery keeps what a program wrote through a reset
    (when (= *cmos-filled* 1) (return-from board-cmos-fill nil))
    (setq *cmos-filled* 1)
    (setq ext (min ext #xFFFF))
    (setf (rtc-uip-ticks *rtc*) +uip-ticks+)
    (when (/= *opt-cmos-blank* 0) (return-from board-cmos-fill nil))
    (rtc-set-cmos *rtc* #x10 #x40)
    (rtc-set-cmos *rtc* #x14 #x01)
    (rtc-set-cmos *rtc* #x15 (logand low #xFF)) (rtc-set-cmos *rtc* #x16 (ash low -8))
    (rtc-set-cmos *rtc* #x17 (logand ext #xFF)) (rtc-set-cmos *rtc* #x18 (ash ext -8))
    (rtc-set-cmos *rtc* #x30 (logand ext #xFF)) (rtc-set-cmos *rtc* #x31 (ash ext -8))
    (rtc-set-cmos *rtc* #x32 #x20)
    ;; AMI's BIOSes sum the setup's own bytes, 37h-3Dh and 40h on, into 3Eh and 3Fh; a sum of 0 is a dead battery's
    (rtc-set-cmos *rtc* #x3D 1) (rtc-set-cmos *rtc* #x3F 1)
    (loop for k of-type u32 from #x10 to #x2D do (setq sum (+ sum (rtc-cmos *rtc* k))))
    (rtc-set-cmos *rtc* #x2E (ldb (byte 8 8) sum)) (rtc-set-cmos *rtc* #x2F (logand sum #xFF)))
  nil)

(defun ms-ticks (ms) (declare (type u64 ms)) (* ms (floor +cpu-hz+ 1000)))

(defmacro video-kind ()
  "1 a CGA, 2 an MDA, 3 a VGA card"
  `(if (/= *opt-video* 0) *opt-video* (if (pc-has :xt) 1 3)))

;;; ---- the PC/XT's keyboard and 8255 ----

(defun xt-key-put (b)
  (declare (type u32 b))
  (when (< *xt-queued* 4)
    (setq *xt-queue* (logior *xt-queue* (ash b (* 8 *xt-queued*))) *xt-queued* (+ *xt-queued* 1)))
  nil)

(defun xt-key-sync ()
  "the next code into the shift register, when the port is clear and the keyboard's clock runs"
  (when (and (/= *xt-aa-at* 0) (>= *ticks* *xt-aa-at*) (logbitp 6 *portb*))
    (setq *xt-aa-at* 0 *xt-queue* 0 *xt-queued* 0)
    (xt-key-put #xAA))
  (when (and (= *xt-full* 0) (> *xt-queued* 0) (logbitp 6 *portb*) (not (logbitp 7 *portb*)))
    (setq *xt-latch* (logand *xt-queue* #xFF) *xt-queue* (ash *xt-queue* -8) *xt-queued* (- *xt-queued* 1) *xt-full* 1)
    (pc-isa-irq 1 1))
  nil)

(defun xt-portb-write (b)
  (declare (type u32 b))
  (let ((old *portb*))
    (declare (type u32 old))
    (setq *portb* b)
    (i8254-set-gate *pit* 2 (logand b 1) (pit-now))
    (when (and (logbitp 6 old) (not (logbitp 6 b))) (setq *xt-low-since* (wrap 32 (floor *ticks* 1000))))
    ;; the clock let go after more than about 10 ms low: the keyboard has started its self test
    (when (and (not (logbitp 6 old)) (logbitp 6 b)
               (> (logand (- (wrap 32 (floor *ticks* 1000)) *xt-low-since*) #xFFFFFFFF) (floor (ms-ticks 10) 1000)))
      (setq *xt-aa-at* (+ *ticks* (ms-ticks 5))))
    (when (logbitp 7 b)
      (setq *xt-full* 0 *xt-latch* 0)
      (pc-isa-irq 1 0)))
  nil)

(defun xt-switches ()
  "the system board's switches as IBM's: two floppy drives, no 8087, all four banks of RAM, the display"
  (logior #x01 #x0C (case (video-kind) (1 #x20) (2 #x30) (t #x00)) #x40))

(defun xt-expansion-ram ()
  "the 5150's second switch block: the RAM on cards in units of 32 KiB"
  (let ((kib (floor *ram-size* 1024)))
    (declare (type u64 kib))
    (if (> kib 64) (logand (floor (- kib 64) 32) #x1F) 0)))

(defun xt-portc ()
  (let ((low (if (pc-has :pc-switches)
                 (if (logbitp 2 *portb*) (logand (xt-expansion-ram) 15) (ash (xt-expansion-ram) -4))
                 (if (logbitp 3 *portb*) (ash (xt-switches) -4) (logand (xt-switches) 15)))))
    (declare (type u32 low))
    (logior low (ash (i8254-out *pit* 2 (pit-now)) 5)
            (if (pc-has :pc-switches) (ash (i8254-out *pit* 2 (pit-now)) 4) 0))))

(defun xt-porta ()
  (if (and (pc-has :pc-switches) (logbitp 7 *portb*)) (xt-switches) *xt-latch*))

(defun xt-refresh ()
  "DMA channel 0 reads a byte at each period of timer 1, 18 clocks: the terminal counts since the last look"
  (when (= (isadma-masked *isadma* 0) 0)
    (let ((n (floor (pit-now) (* 18 (+ 1 (aref (dev.bus.isa::isadma-base-count *isadma*) 0))))))
      (declare (type u64 n))
      (unless (= n *refreshed*)
        (setq *refreshed* n)
        (setf (aref (dev.bus.isa::isadma-status *isadma*) 0) (logior (aref (dev.bus.isa::isadma-status *isadma*) 0) 1)))))
  nil)

;;; ---- the floppy controller and its DMA channel 2 ----

(defun fdc-pump ()
  "the controller's bytes through DMA channel 2 while both have work"
  (let ((n 0))
    (declare (type u32 n))
    (loop while (and (= (dev.storage.fdc:fdc-dma-req-p *fdc*) 1) (< n 65536)) do
      (setq n (+ n 1))
      (if (= (isadma-masked *isadma* 2) 1) (return))
      (let* ((m (ldb (byte 2 2) (isadma-mode *isadma* 2)))
             (r (if (= m 2)
                    (let ((v (isadma-read *isadma* 2)))
                      (declare (type u32 v))
                      (when (< v +isadma-none+) (dev.storage.fdc:fdc-dma-write *fdc* (logand v #xFF)))
                      v)
                    (let ((a (isadma-addr *isadma* 2)) (v (isadma-write *isadma* 2 (dev.storage.fdc:fdc-dma-read *fdc*))))
                      (declare (type u32 a v))
                      (code-touched a)
                      v))))
        (declare (type u32 m r))
        (when (>= r +isadma-none+) (return))
        (when (/= (logand r +isadma-tc+) 0) (dev.storage.fdc:fdc-tc *fdc*))))
    (let ((l (dev-irq *fdc*)))
      (declare (type u32 l))
      (unless (= l *fdc-irq*) (setq *fdc-irq* l) (pc-isa-irq 6 l))))
  nil)

(defun fda-attach ()
  "--fda's image in drive A, its shape by its size"
  (when (and (= *fda-open* 0) (/= *opt-fda* #xFFFFFFFF))
    (setq *fda-open* 1)
    (let* ((p (stage-alloc 4096)) (n (host-arg *opt-fda* p 4000)))
      (declare (type u32 p) (type (signed-byte 32) n))
      (if (or (<= n 0) (= (blk-open *fda* p (wrap 32 n) 512) 0))
          (say 0 "pc: --fda's image " (text p (max n 0)) " cannot be opened: no disk there")
          (let* ((kib (floor (blk-bytes *fda*) 1024))
                 (heads (if (<= kib 180) 1 2)) (cyls (if (<= kib 360) 40 80))
                 (spt (floor (* 2 kib) (* heads cyls))))
            (declare (type u64 kib) (type u32 heads cyls spt))
            (dev.storage.fdc:fdc-attach *fdc* 0 *fda* cyls heads spt)
            (say 1 "pc: --fda, " (udec cyls) " x " (udec heads) " x " (udec spt))))))
  nil)

(defun board-fdc-write (r v)
  (declare (type u32 r v))
  (when (>= *fmt-verbose* 3) (say 3 "pc: fdc " (udec r) " <- " (hex v 2)))
  ;; READ DATA: the firmware asks a floppy for a sector
  (when (and (= r 5) (= (logand v #x1F) 6) (= (logand (dev.storage.fdc:fdc-read *fdc* 4) #xF0) #x80))
    (setq *boot-tries* (+ *boot-tries* 1)))
  (dev.storage.fdc:fdc-write *fdc* r v)
  (fdc-pump)
  nil)

;;; ---- the display ----

(defun board-vga-p () (= (video-kind) 3))

(defun video-window-read (a)
  (declare (type u32 a))
  (cond ((chips-smram-at a (i386-smm *cpu*)) (wmem-read 8 (chips-smram-to a)))
        ((board-vga-p) (dev.video.vga:vga-mem-read *vga* (- a #xA0000)))
        ((dev.video.cga:cga-window-p *cga* a) (dev.video.cga:cga-mem-read *cga* a))
        (t #xFF)))
(defun video-window-write (a v)
  (declare (type u32 a) (type u8 v))
  (cond ((chips-smram-at a (i386-smm *cpu*)) (code-touched (chips-smram-to a)) (wmem-write 8 (chips-smram-to a) v))
        ((board-vga-p) (dev.video.vga:vga-mem-write *vga* (- a #xA0000) v))
        ((dev.video.cga:cga-window-p *cga* a) (dev.video.cga:cga-mem-write *cga* a v)))
  nil)

(defun video-port-p (port)
  (declare (type u32 port))
  (if (board-vga-p) (and (>= port #x3B0) (<= port #x3DF)) (dev.video.cga:cga-port-p *cga* port)))
(defun video-port-read (port)
  (declare (type u32 port))
  (if (board-vga-p)
      (dev.video.vga:vga-port-read *vga* port 1)
      (progn (setf (dev.video.cga:cga-now *cga*) (floor (* *ticks* 16) (floor +cpu-hz+ 1000000)))
             (dev.video.cga:cga-port-read *cga* port))))
(defun video-port-write (port v)
  (declare (type u32 port) (type u8 v))
  (if (board-vga-p) (dev.video.vga:vga-port-write *vga* port 1 v) (dev.video.cga:cga-port-write *cga* port v))
  nil)

;;; ---- the display cards' ROMs, from the ROM set ----

(defmacro roms-file-load (name at bytes)
  "BYTES of --roms's file NAME from offset AT in staging memory: their address, 0 with no such file"
  `(if (= *opt-roms* #xFFFFFFFF)
       0
       (let* ((p (stage-alloc 4096)) (n (host-arg *opt-roms* p 3000)))
         (declare (type u32 p) (type (signed-byte 32) n))
         (if (<= n 0)
             0
             (progn (put-chars (+ p n) ,name)
                    (mem-write 8 (+ p n ,(length name)) 0)
                    (let ((h (host-file-open p (+ (wrap 32 n) ,(length name)))) (ea 0))
                      (declare (type (signed-byte 32) h) (type u32 ea))
                      (when (>= h 0)
                        (setq ea (stage-alloc ,bytes))
                        (host-file-read h ,at ea ,bytes)
                        (host-file-close h))
                      ea))))))

(defun board-video-rom ()
  "the display card's ROM: IBM's PS/2 Display Adapter's BIOS (its file starts with 8 KiB of fonts' copy), or the
   CGA and MDA's character ROM"
  (if (board-vga-p)
      (let ((ea (roms-file-load "/video/vga/ibm_vga.bin" #x2000 #x6000)))
        (declare (type u32 ea))
        (if (= ea 0)
            (say 0 "pc: no video/vga/ibm_vga.bin in --roms: the VGA has no BIOS (--vgabios)")
            (dev.video.vga:vga-set-rom *vga* ea #x6000)))
      (setf (dev.video.cga:cga-font *cga*) (roms-file-load "/video/mda/mda.rom" 0 #x2000)))
  nil)

;;; ---- the last MiB ----

(defun board-rom-read (off)
  "the firmware's byte at OFF of its last MiB"
  (declare (type u32 off))
  (if (and (pc-has :flash) (not (dev.storage.romflash:romflash-array-p *flash*)))
      (dev.storage.romflash:romflash-read *flash* off)
      (mem-read 8 (+ *rom-ea* (logand off #xFFFFF)))))

(defun board-rom-write (off v)
  (declare (type u32 off) (type u8 v))
  (when (and (pc-has :flash) (/= (chips-out +out-bios-write+) 0))
    (say 3 "pc: flash " (hex off 5) " <- " (hex v 2))
    (dev.storage.romflash:romflash-write *flash* off v)
    ;; what was decoded from the chip may read otherwise now
    (map-changed))
  nil)

(defun board-flash-attach ()
  "the flash chip holds the end of the firmware's MiB: 128, 256 or 512 KiB"
  (let ((size (cond ((>= *rom-low* #xE0000) #x20000) ((>= *rom-low* #xC0000) #x40000) (t #x80000))))
    (declare (type u32 size))
    (dev.storage.romflash:romflash-attach *flash* (pc-value :flash-part) (+ *rom-ea* (- #x100000 size)) size (pc-value :flash-inv)))
  nil)

(defun code-in-shadow ()
  "the page the processor runs in when that is shadow RAM, or 0"
  (let ((pa (logand (wrap 32 (+ (aref (i386-sbase *cpu*) 1) (i386-eip *cpu*))) *a20-mask*)))
    (declare (type u32 pa))
    (if (and (not (logbitp 31 (i386-cr0 *cpu*))) (>= pa #xC0000) (< pa #x100000) (chips-ram-p pa 0)) (ash pa -12) 0)))

(defun code-kept (page)
  "the map changed under PAGE: is it kept?"
  (declare (type u32 page))
  (when (and (/= page 0) (not (chips-ram-p (ash page 12) 0))) (setq *kept-page* page))
  nil)

(defun board-shadow-read (pa)
  "C0000h-FFFFFh: RAM where the chipset says so, the display card's ROM, the firmware"
  (declare (type u32 pa))
  (cond ((or (chips-ram-p pa 0) (< (wrap 32 (- pa *kept-pc*)) 16)) (wmem-read 8 pa))
        ((and (< pa #xC8000) (board-vga-p) (< (- pa #xC0000) (dev.video.vga::vga-romlen *vga*)))
         (dev.video.vga:vga-rom-read *vga* (- pa #xC0000)))
        ((and (< pa #xE0000) (not (pc-has :xt))) #xFF)
        (t (board-rom-read pa))))

(defun board-shadow-write (pa v)
  (declare (type u32 pa) (type u8 v))
  (cond ((chips-ram-p pa 1) (code-touched pa) (wmem-write 8 pa v))
        ((>= pa #xE0000) (board-rom-write pa v)))
  nil)

;;; ---- ports ----

(defun board-read8 (port)
  "a board's byte port, or LEGACY-READ8's"
  (declare (type u32 port))
  (cond
    ((video-port-p port) (video-port-read port))
    ((chips-port-p port) (chips-port-read port))
    ((and (/= (pc-value :strap-port) 0) (= port (pc-value :strap-port))) *straps*)
    ((and (>= port #x290) (<= port #x297) (/= (pc-value :hwmon) 0)) (dev.misc.hwmon:hwmon-port-read *hwmon* (logand port 7)))
    ((and (= port #x92) (pc-has :port-92)) *port92*)
    ((and (= port 8) (pc-has :xt)) (xt-refresh) (legacy-read8 port))
    ((and (pc-has :xt) (>= port #x60) (<= port #x63))
     (case port (#x60 (xt-porta)) (#x61 *portb*) (#x62 (xt-portc)) (t #x99)))
    ((= port #x61) (logior (logand *portb* 15) (portb-status)))
    ((and (or (= port #x60) (= port #x64)) (not (pc-has :xt))) (board-kbc-read port))
    ((and (pc-has :xt) (or (and (>= port #x70) (<= port #x73)) (and (>= port #xA0) (<= port #xAF)) (= port #x64)
                           (and (>= port #xC0) (<= port #xDF)) (= port #x92)))
     #xFF)
    ((and (>= port #x3F0) (<= port #x3F7) (/= port #x3F6))
     (let ((v (dev.storage.fdc:fdc-read *fdc* (logand port 7))))
       (declare (type u32 v))
       (when (and (>= *fmt-verbose* 3) (/= port #x3F4)) (say 3 "pc: fdc " (udec (logand port 7)) " -> " (hex v 2)))
       (fdc-pump)
       v))
    ((and (>= port #x2F8) (<= port #x2FF))
     (prog1 (uart-read *uart2* (- port #x2F8)) (pc-isa-irq 3 (uart-line *uart2*))))
    ((and (>= port #x3F8) (<= port #x3FF)) (legacy-read8 port))
    ((and (>= port #x378) (<= port #x37A))
     (case port (#x378 *lpt-data*) (#x379 #xDF) (t (logior #xE0 *lpt-ctl*))))
    ((or (= port #x402) (= port #x4D0) (= port #x4D1) (= port #xB2) (= port #xB3) (= port #xCF9)
         (= port #x72) (= port #x73) (= port #x92))
     #xFF)
    ((< port #x100) (legacy-read8 port))
    (t (note-unassigned-port port 0 0) #xFF)))

(defun board-write8 (port v)
  (declare (type u32 port) (type u8 v))
  (when (or (and (>= port #x40) (<= port #x43)) (= port #x61) (= port #x71)) (setq *recheck* 1))
  (cond
    ((video-port-p port) (video-port-write port v))
    ((chips-port-p port)
     (let ((ran (code-in-shadow))) (chips-port-write port v) (code-kept ran))
     (map-changed))
    ((and (/= (pc-value :strap-port) 0) (= port (pc-value :strap-port)))
     (setq *straps* (logior (logand v (pc-value :strap-and)) (pc-value :strap-or))))
    ((and (>= port #x290) (<= port #x297) (/= (pc-value :hwmon) 0))
     (dev.misc.hwmon:hwmon-port-write *hwmon* (logand port 7) v))
    ((and (= port #x92) (pc-has :port-92))
     (setq *port92* (logand v #xFE))
     (board-a20)
     (when (logbitp 0 v) (setq *reset-req* 1)))
    ((= port #x80)
     (setq *posts* (+ *posts* 1))
     ;; the program goes on: the kind of trace a POST card gives
     (unless (= v 0) (setq *board-post* v))
     (when (>= *fmt-verbose* 3) (say 3 "pc: POST " (hex v 2) " at " (hex (i386-eip *cpu*) 4)))
     (legacy-write8 port v))
    ((and (pc-has :xt) (>= port #x60) (<= port #x63))
     (case port (#x60 (setq *board-post* v *posts* (+ *posts* 1))) (#x61 (xt-portb-write v)) (t nil)))
    ((and (pc-has :xt) (or (and (>= port #x70) (<= port #x73)) (and (>= port #xA0) (<= port #xAF)) (= port #x64)
                           (and (>= port #xC0) (<= port #xDF)) (= port #x92)))
     nil)
    ((and (or (= port #x60) (= port #x64)) (not (pc-has :xt))) (board-kbc-write port v))
    ((and (>= port #x3F0) (<= port #x3F7) (/= port #x3F6)) (board-fdc-write (logand port 7) v))
    ((and (>= port #x2F8) (<= port #x2FF)) (uart-write *uart2* (- port #x2F8) v) (pc-isa-irq 3 (uart-line *uart2*)))
    ((and (>= port #x3F8) (<= port #x3FF)) (legacy-write8 port v))
    ((and (>= port #x378) (<= port #x37A))
     (case port (#x378 (setq *lpt-data* v)) (#x37A (setq *lpt-ctl* (logand v #x1F))) (t nil)))
    ((or (= port #x402) (= port #x4D0) (= port #x4D1) (= port #xB2) (= port #xB3) (= port #xCF9)
         (= port #x72) (= port #x73) (= port #x92))
     nil)
    ((and (>= port #x40) (<= port #x43))
     (let ((was (i8254-out *pit* 0 (pit-now))) (now 0))
       (declare (type u32 was now))
       (legacy-write8 port v)
       ;; counter 0 set up again: OUT may have fallen under a request not yet acknowledged, or risen (a control word
       ;; of modes 1 to 5 makes it high at once)
       (setq now (i8254-out *pit* 0 (pit-now)))
       (cond ((= now 0) (i8259-withdraw *pic-m* 0))
             ((= was 0) (irq-pulse 0)))))
    ((< port #x100) (legacy-write8 port v))
    (t (note-unassigned-port port 1 v)))
  nil)

;;; ---- the keyboard controller's commands by its firmware's maker ----
;;; What every 8042 of a PC/AT does is src/dev/input/ps2. AMI's, Award's and Phoenix's firmware have more, which their
;;; BIOSes use to find out which one is there and for lines of the input port ([86BOX] src/device/kbc_at.c).

(defconstant +kbc-ami+ 1)
(defconstant +kbc-award+ 2)
(defconstant +kbc-phoenix+ 3)
(defconstant +kbc-holtek+ 4)
(defconstant +kbc-via+ 5)
(defconstant +kbc-chips+ 6)
(defconstant +kbc-quadtel+ 7)
(defconstant +kbc-olivetti+ 8)
(defconstant +kbc-acer+ 9)

(defun kbc-reply (v)
  "V in the output buffer: D2h, write keyboard output buffer"
  (declare (type u32 v))
  (dev.input.ps2:kbc-write *kbc* #x64 #xD2)
  (dev.input.ps2:kbc-write *kbc* #x60 (logand v #xFF))
  nil)

(defun kbc-reply-more (v) (declare (type u32 v)) (dev.input.ps2::kq-reply *kbc* 1 (logand v #xFF) 0 0) nil)

(defun kbc-inputs ()
  "the input port: the board's straps (*PC-KEYS*, :kbc-p1: AND, OR and XOR masks), a colour display"
  (let ((s (pc-value :kbc-p1)))
    (declare (type u32 s))
    (logand (logxor (logior (logand #xB0 s) (ldb (byte 8 8) s)) (ldb (byte 8 16) s)) *kbc-p1*)))

(defun kbc-p1-lines (v)
  "B0h-B7h make the ports' lines low, B8h-BFh high: 10h-13h of the input port, two of the output port, 14h-15h; the
   byte last read is the answer"
  (declare (type u32 v))
  (let ((bit (case (logand v 7) (0 1) (1 2) (2 4) (3 8) (6 16) (7 32) (t 0))))
    (declare (type u32 bit))
    (setq *kbc-p1* (if (logbitp 3 v) (logior *kbc-p1* bit) (logand *kbc-p1* (logxor bit #xFF))))
    (kbc-reply (dev.input.ps2::kc-obdata *kbc*)))
  1)

(defun kbc-maker-command (v)
  "a byte to port 64h that the firmware's maker added: 1, or 0 when it is every 8042's"
  (declare (type u32 v))
  (let ((m (pc-value :kbc-maker)) (rev (pc-value :kbc-revision)))
    (declare (type u32 m rev))
    (cond
      ((= v #xC0) (kbc-reply (kbc-inputs)) 1)
      ;; without a mouse's port A9h reads a cache's state from AMI's firmware, and the others do nothing
      ((and (not (logbitp 0 *kbc-mode*)) (or (= v #xA7) (= v #xA8) (= v #xA9) (= v #xD3) (= v #xD4)))
       (when (and (= m +kbc-ami+) (= v #xA9)) (kbc-reply 0))
       1)
      ;; E0h, the test inputs: bit 0 the keyboard's clock, low while it is off, bit 1 its data
      ((= v #xE0) (kbc-reply (if (logbitp 4 (dev.input.ps2::kc-mode *kbc*)) 0 3)) 1)
      ((or (and (> v #x20) (<= v #x3F)) (and (< v #x20) (/= m 0)))
       (kbc-reply (if (= v 0) (dev.input.ps2::kc-mode *kbc*) (aref *kbc-ram* (logior #x20 (logand v #x1F))))) 1)
      ((or (and (> v #x60) (<= v #x7F)) (and (> v #x40) (<= v #x5F) (/= m 0))) (setq *kbc-cmd* v) 1)
      ((and (= v #xCB) (/= m 0) (/= m +kbc-phoenix+)) (setq *kbc-cmd* v) 1)
      ((and (= v #xCA) (/= m 0) (/= m +kbc-phoenix+)) (kbc-reply *kbc-mode*) 1)
      ((or (= m +kbc-ami+) (= m +kbc-holtek+))
       (case v
         (#xA1 (kbc-reply (if (= m +kbc-ami+) (ash rev -8) #x48)) 1)
         (#xAF (setq *kbc-cmd* v) 1)
         (#xC1 (setq *kbc-cmd* v) 1)
         ((#xB0 #xB1 #xB2 #xB3 #xB4 #xB5 #xB8 #xB9 #xBA #xBB #xBC #xBD) (kbc-p1-lines v))
         ((#xA2 #xA3) (kbc-reply 0) 1)
         ((#xC8 #xC9 #xEF) 1)
         ((#xCC #xCD) (setq *kbc-p1* (logior *kbc-p1* (ash #x10 (logand v 1)))) (kbc-reply 0) 1)
         (t 0)))
      ((= m +kbc-award+)
       (case v
         (#xA1 (kbc-reply (ash rev -8)) 1)
         (#xA4 (kbc-reply #xF1) 1)
         (#xAF (kbc-reply (ash rev -16)) 1)
         ((#xA5 #xC8 #xC9) 1)
         (t (cond ((= (logand v #xF0) #xB0) (kbc-p1-lines v))
                  ((or (= (logand v #xF0) #x90) (and (> v #xE0) (<= v #xEF))) 1)
                  (t 0)))))
      ((= m +kbc-via+)
       (case v
         (#xA1 (kbc-reply (ash rev -8)) 1)
         (#xA4 (kbc-reply #xF1) 1)
         (#xAF (kbc-reply (ash rev -16)) 1)
         (t (if (= (logand v #xF0) #x90) 1 0))))
      ((= m +kbc-phoenix+)
       (case v
         (#xD5 (kbc-reply (ash rev -16)) (kbc-reply-more (ash rev -8)) 1)
         (#xD6 (kbc-reply #x81) (kbc-reply-more #xAC) 1)
         (#xD7 (kbc-reply (if (pc-has :pci) #x02 #x99)) (kbc-reply-more (if (pc-has :pci) #x87 #x75))
               (kbc-reply-more (if (pc-has :pci) #x02 #x01)) 1)
         ((#xA3 #xAF #xB8 #xBB #xBD #xC7 #xC8 #xC9 #xCA) (setq *kbc-cmd* v) 1)
         (#xA2 (kbc-reply #xF1) 1)
         ((#xB9 #xBA #xBC) (kbc-reply 0) 1)
         (t 0)))
      ((and (= m +kbc-chips+) (= v #xA1)) (setq *kbc-cmd* v) 1)
      ((and (= m +kbc-chips+) (= v #xB3)) (kbc-p1-lines v))
      ((and (= m +kbc-quadtel+) (= v #xCF)) (setq *kbc-cmd* v) 1)
      ((and (= m +kbc-olivetti+) (= v #x80))
       (setq *kbc-p1* (logior (logand *kbc-p1* #xFC) (logand (+ *kbc-p1* 1) 3)))
       (kbc-reply (if (= (pc-value :address-bits) 24) #x8C #x0C)) 1)
      ((and (= m +kbc-acer+) (= v #xAF)) (kbc-reply 0) 1)
      ((= v #x80) (kbc-reply #xFF) 1)                                   ; Tulip's
      ((or (= v #x8C) (= v #xA5)) (setq *kbc-cmd* v) 1)                 ; a byte follows, nothing is done with it
      (t 0))))

(defun kbc-maker-data (v)
  "the byte a maker's command waited for"
  (declare (type u32 v))
  (let ((c *kbc-cmd*))
    (declare (type u32 c))
    (setq *kbc-cmd* 0)
    (cond ((and (>= c #x40) (<= c #x7F)) (setf (aref *kbc-ram* (logior #x20 (logand c #x1F))) (wrap 8 v)))
          ((and (= c #xA1) (= v 0)) (kbc-reply (ash (pc-value :kbc-revision) -8)))
          ((= c #xA1) (when (or (= v 2) (= v 4) (= v 5)) (setq *kbc-at* v *kbc-cmd* #x101)))
          ((= c #x101) (when (= *kbc-at* 2) (setq *kbc-p1* v)))
          ((= c #xCB) (setq *kbc-mode* v))
          ((= c #xC1) (setq *kbc-p1* v))
          ((and (= c #xAF) (= (pc-value :kbc-maker) +kbc-ami+)) (setq *kbc-at* v *kbc-cmd* #x100))
          ((= c #x100) (setf (aref *kbc-ram* (logand *kbc-at* #xFF)) (wrap 8 v)))
          ((= c #xC7) (setq *kbc-p1* (logior *kbc-p1* v)))
          ((and (= c #xC8) (= (pc-value :kbc-maker) +kbc-phoenix+)) (setq *kbc-p1* (logand *kbc-p1* (logxor v #xFF))))))
  nil)

(defun kbc-ibf () (if (< *ticks* *kbc-taken*) 2 0))

(defun board-kbc-read (port)
  (declare (type u32 port))
  (cond ((not (kbc-waits-p))
         (prog1 (logior (legacy-read8 port) (if (= port #x64) (kbc-ibf) 0))
           ;; what is behind the byte taken comes after a while too
           (when (and (= port #x60) (logbitp 0 (dev.input.ps2::kc-status *kbc*))) (kbc-later) (i8042-sync))))
        ((= port #x64) (logior (logand (dev.input.ps2:kbc-read *kbc* port) #xDE) (kbc-ibf)))
        (t (dev.input.ps2::kc-obdata *kbc*))))

(defun board-kbc-write (port v)
  (declare (type u32 port) (type u8 v))
  (let ((seen 0) (outs (dev.input.ps2::kc-outport *kbc*)))
    (declare (type u32 seen outs))
    (when (>= *fmt-verbose* 3) (say 3 "pc: kbc " (hex port 2) " <- " (hex v 2)))
    (setq seen (if (kbc-seen-p) 1 0))
    (cond ((= port #x64)
           (setq *kbc-cmd* 0)
           (when (= v #xAA) (setq *kbc-p1* #xFF))
           (when (= (kbc-maker-command v) 0) (dev.input.ps2:kbc-write *kbc* port v)))
          ((/= *kbc-cmd* 0) (kbc-maker-data v))
          (t (dev.input.ps2:kbc-write *kbc* port v)))
    (setq *kbc-taken* (+ *ticks* (floor +kbc-latency+ 2)))
    (when (= seen 0) (kbc-later))
    ;; the output port's bit 0 resets the processor when it falls; written low again it does nothing
    (when (and (= (dev.input.ps2:kbc-reset-request *kbc*) 1) (= port #x60)
               (not (logbitp 0 outs)))
      (dev.input.ps2:kbc-reset-taken *kbc*))
    (i8042-sync))
  nil)

;;; ---- PCI ----

(defun slot-target (devfn)
  "where the board's PCI device DEVFN is: kind + 256 its place among the board's devices of that kind + 65536, or 0"
  (declare (type u32 devfn))
  (let ((l0 (pc-row-field :slot)) (n (pc-row-field :slots)) (dev (ash devfn -3)))
    (declare (type u32 l0 n dev))
    (dotimes (k n)
      (let ((w (aref *pc-slot* (* 2 (+ l0 k)))))
        (declare (type u32 w))
        (when (= (logand w #xFF) dev)
          (let ((kind (ash w -8)) (nth 0))
            (declare (type u32 kind nth))
            (dotimes (j k) (when (= (ash (aref *pc-slot* (* 2 (+ l0 j))) -8) kind) (setq nth (+ nth 1))))
            (return-from slot-target (logior kind (ash nth 8) #x10000))))))
    0))

(defun board-pci-read (devfn reg)
  (declare (type u32 devfn reg))
  (let ((s (slot-target devfn)))
    (declare (type u32 s))
    (if (= s 0) #xFFFFFFFF (chips-pci-read (logand s #xFF) (ldb (byte 8 8) s) (logand devfn 7) reg))))

(defun board-pci-write (devfn reg v mask)
  (declare (type u32 devfn reg v mask))
  (when (>= *fmt-verbose* 4)
    (say 4 "pc: out pci " (hex devfn 2) "." (hex reg 2) " <- " (hex v 8) "/" (hex mask 8) " at " (hex (i386-eip *cpu*) 4)))
  (let ((s (slot-target devfn)))
    (declare (type u32 s))
    (unless (= s 0)
      (let ((ran (code-in-shadow)))
        (chips-pci-write (logand s #xFF) (ldb (byte 8 8) s) (logand devfn 7) reg v mask)
        (code-kept ran))
      (map-changed)))
  nil)

(defun mech2-target (port)
  "device and register of PORT, C000h-CFFFh, on bus 0 while mechanism 2 is open, or FFFFFFFFh ([PCI21] 3.7.4.2).  A device
of one function (header type bit 7 clear) may answer at every function number ([PCI21] 3.7.4), and here it does: AMI's
BIOSes for the 430LX leave three bits of a table's address there while they program the 82434LX"
  (declare (type u32 port))
  (if (and (/= (logand *mech2* #xF0) 0) (= *mech2-bus* 0))
      (let ((dev (ash (ldb (byte 4 8) port) 3)))
        (declare (type u32 dev))
        (logior (ash dev 8) (logand port #xFC)
                (if (logbitp 23 (board-pci-read dev #x0C)) (ash (ldb (byte 3 1) *mech2*) 8) 0)))
      #xFFFFFFFF))

(defun board-ide-p (ch)
  "does channel CH answer its ports?"
  (declare (type u32 ch))
  (if (= ch 0)
      (and (pc-has :ide-pri) (/= (chips-out +out-ide0+) 0))
      (and (pc-has :ide-sec) (/= (chips-out +out-ide1+) 0))))

(defun board-ide-reg (port)
  "channel x 16 + register of an IDE port, or 255"
  (declare (type u32 port))
  (cond ((and (>= port #x1F0) (<= port #x1F7)) (if (board-ide-p 0) (logand port 7) 255))
        ((= port #x3F6) (if (board-ide-p 0) 8 255))
        ((and (>= port #x170) (<= port #x177)) (if (board-ide-p 1) (logior 16 (logand port 7)) 255))
        ((= port #x376) (if (board-ide-p 1) 24 255))
        (t 255)))

(defun ide-empty-p (c)
  (and (= (dev.storage.ata:ata-kind c 0) dev.storage.ata:+ata-none+)
       (= (dev.storage.ata:ata-kind c 1) dev.storage.ata:+ata-none+)))

(defun bios-timer-p (port)
  "is PORT one of the two of the southbridge's (kind 3) BIOS timer (its registers 80h, 81h)?"
  (declare (type u32 port))
  (and (/= (chips-out +out-bios-timer+) 0)
       (= (logand port #xFFFE)
          (logior (logand (chips-pci-reg 3 0 #x80) #xFC) (ash (chips-pci-reg 3 0 #x81) 8)))))
(defun time-us () (floor *ticks* (floor +cpu-hz+ 1000000)))

(defun board-port-read (port size)
  (declare (type u32 port size))
  (when (pc-has :pci)
    (when (and (= port #xCF8) (= size 4)) (return-from board-port-read *cf8*))
    (when (and (= port #xCF8) (= size 1)) (return-from board-port-read *mech2*))
    (when (and (= port #xCFA) (= size 1)) (return-from board-port-read *mech2-bus*))
    ;; the reset control register reads back: a BIOS sets its bits one after the other
    (when (and (= port #xCF9) (= size 1)) (return-from board-port-read *rc*))
    (let ((tg (cond ((and (>= port #xCFC) (<= port #xCFF)) (cf8-target))
                    ((and (>= port #xC000) (<= port #xCFFF)) (mech2-target port))
                    (t #xFFFFFFFF))))
      (declare (type u32 tg))
      (unless (= tg #xFFFFFFFF)
        (return-from board-port-read
          (ldb (byte (* 8 size) (* 8 (logand port 3))) (board-pci-read (ash tg -8) (logand tg #xFC)))))))
  (when (and (bios-timer-p port) (<= size 2))
    (setq *ticks* (+ *ticks* (pc-value :ticks-per-port)))
    (return-from board-port-read
      (logior (dev.timer.biostmr:biostmr-read *bios-timer* (logand port 1) (time-us))
              (if (= size 2) (ash (dev.timer.biostmr:biostmr-read *bios-timer* 1 (time-us)) 8) 0))))
  (let ((r (board-ide-reg port)))
    (declare (type u32 r))
    (when (and (/= r 255) (or (= size 1) (= (logand r 15) 0)))
      (return-from board-port-read
        ;; no drive on the channel: the lines float but DD7, which the host pulls down ([ATA6] *(unverified)*)
        (if (ide-empty-p (ide-chan (ash r -4)))
            (if (= size 1) #x7F #xFF7F)
            (ide-port-read r size)))))
  (let ((v 0))
    (declare (type u32 v))
    (dotimes (k size)
      (setq *ticks* (+ *ticks* (pc-value :ticks-per-port)))
      (setq v (logior v (ash (board-read8 (logand (+ port k) #xFFFF)) (* 8 k)))))
    (when (>= *fmt-verbose* 4) (say 4 "pc: in  " (hex port 4) " -> " (hex v 4) " at " (hex (i386-eip *cpu*) 4)))
    v))

(defun board-port-write (port size v)
  (declare (type u32 port size v))
  (when (pc-has :pci)
    (when (and (= port #xCF8) (= size 4)) (setq *cf8* (logand v #x80FFFFFC)) (return-from board-port-write nil))
    (when (and (= port #xCF8) (= size 1)) (setq *mech2* v) (return-from board-port-write nil))
    (when (and (= port #xCFA) (= size 1)) (setq *mech2-bus* v) (return-from board-port-write nil))
    (when (and (= port #xCF9) (= size 1))
      (let ((old *rc*))
        (declare (type u32 old))
        (setq *rc* (logand v 6))
        (when (and (not (logbitp 2 old)) (logbitp 2 v)) (setq *reset-req* (if (logbitp 1 v) 2 1))))
      (return-from board-port-write nil))
    (let ((tg (cond ((and (>= port #xCFC) (<= port #xCFF)) (cf8-target))
                    ((and (>= port #xC000) (<= port #xCFFF)) (mech2-target port))
                    (t #xFFFFFFFF))))
      (declare (type u32 tg))
      (unless (= tg #xFFFFFFFF)
        (board-pci-write (ash tg -8) (logand tg #xFC) (wrap 32 (ash v (* 8 (logand port 3)))) (dev-lane-mask port size))
        (return-from board-port-write nil))))
  (let ((r (board-ide-reg port)))
    (declare (type u32 r))
    (when (and (/= r 255) (or (= size 1) (= (logand r 15) 0)))
      ;; READ SECTORS, READ MULTIPLE, READ DMA: the firmware asks a disk
      (when (and (= (logand r 15) 7) (or (= v #x20) (= v #x21) (= v #xC4) (= v #xC8)))
        (setq *boot-tries* (+ *boot-tries* 1)))
      (ide-port-write r size v)
      (return-from board-port-write nil)))
  (when (>= *fmt-verbose* 4) (say 4 "pc: out " (hex port 4) " <- " (hex v 4) " at " (hex (i386-eip *cpu*) 4)))
  (when (and (bios-timer-p port) (<= size 2))
    (dotimes (k size)
      (dev.timer.biostmr:biostmr-write *bios-timer* (logand (+ port k) 1) (ldb (byte 8 (* 8 k)) v) (time-us)))
    (return-from board-port-write nil))
  (dotimes (k size)
    (setq *ticks* (+ *ticks* (pc-value :ticks-per-port)))
    (board-write8 (logand (+ port k) #xFFFF) (ldb (byte 8 (* 8 k)) v)))
  nil)

;;; ---- reset and time ----

(defun board-a20 ()
  "A20 is open when the keyboard controller or port 92h opens it"
  (a20-set (logior (dev.input.ps2:kbc-a20 *kbc*) (ldb (byte 1 1) *port92*)))
  nil)


(defun board-keys ()
  "the host's keys as the AT controller translates them, for a PC/XT's port; the key asked for at a time"
  (when (and (/= *key-usage* 0) (/= *key-at* 0) (>= *ticks* *key-at*)
             ;; the firmware left the keyboard alone for a second: it waits for a key
             (> *ticks* (+ *kbc-taken* (ms-ticks 1000))))
    ;; pressed for a tenth of a second, again every two seconds until a disk is asked for a sector
    (let ((key (logand (wrap 32 (ash *key-usage* (- (* 8 *key-turn*)))) #xFF)))
      (declare (type u32 key))
      (when (= key 0) (setq *key-turn* 0 key (logand *key-usage* #xFF)))
      (setq *key-turn* (logand (+ *key-turn* 1) 7))
      (dev.input.ps2:kbc-hid *kbc* key 1)
      (dev.input.ps2:kbc-hid *kbc* key 0))
    (setq *key-at* (if (= *boot-tries* 0) (+ *ticks* (ms-ticks 2000)) 0)))
  (when (pc-has :xt)
    (when (logbitp 0 (dev.input.ps2:kbc-lines *kbc*)) (xt-key-put (dev.input.ps2:kbc-read *kbc* #x60)))
    (xt-key-sync))
  nil)

(defun board-reset ()
  (dotimes (k 256) (setf (aref *kbc-ram* k) 0))
  (setq *kbc-cmd* 0 *kbc-mode* (if (pc-has :ps2-kbc) 1 0) *kbc-p1* #xFF *kbc-at* 0 *port92* 0 *mech2* 0 *mech2-bus* 0
        *xt-latch* 0 *xt-full* 0 *xt-aa-at* 0 *xt-queue* 0 *xt-queued* 0 *lpt-data* 0 *lpt-ctl* 0 *fdc-irq* 0)
  (uart-reset *uart2*)
  (dev.storage.fdc:fdc-reset *fdc*)
  (fda-attach)
  (setq *bios-ea* *rom-ea* *bios-size* (if (pc-has :xt) 0 +rom-image+))
  (when (pc-has :flash) (dev.storage.romflash:romflash-reset *flash*))
  (setq *straps* (pc-value :strap-reset))
  (when (/= (pc-value :hwmon) 0) (dev.misc.hwmon:hwmon-attach *hwmon* (- (pc-value :hwmon) 1) 2800))
  (setf (dev.video.cga:cga-mono *cga*) (if (= (video-kind) 2) 1 0))
  (dev.video.cga:cga-reset *cga*)
  (when (pc-has :xt)
    ;; memory refresh asks for DMA channel 0 all the time; the controller behind the keys' translation answers with set 1
    (isadma-set-dreq *isadma* 0 1)
    ;; one 8237A: there is no second one whose cascade channel could be masked
    (isadma-port-write *isadma* #xD4 0)
    (dev.input.ps2:kbc-write *kbc* #x64 #x60)
    (dev.input.ps2:kbc-write *kbc* #x60 #x41))
  (setq *kept-page* 0 *kept-pc* #xFFFFFF00)
  (chips-clear)
  (dotimes (k (pc-row-field :chips))
    (when (= (chips-add (aref *pc-chip* (+ (pc-row-field :chip) k))) 0) (say 0 "pc: too many chips on this board")))
  (chips-power-on)
  (chips-wire-rows (floor *ram-size* #x100000) (floor (pc-value :ram-max) 1024))
  (map-changed)
  nil)

(defun cpu-only-reset ()
  "the CPU's RESET pin alone (the keyboard controller's pulse, port 92h, a shutdown): RAM and the chips stay"
  (setq *reset-req* 0)
  (i386-reset *cpu*)
  nil)

;;; ---- the text on the screen ----

(defun text-cols () (if (board-vga-p) 80 (dev.video.cga:cga-cols *cga*)))

(defun text-char (col row)
  (declare (type u32 col row))
  (if (board-vga-p)
      (let ((v *vga*) (o (+ (* row 160) (* 2 col))))
        (declare (type u32 o))
        ;; odd/even text: the character is plane 0's byte
        (mem-read 8 (+ (dev.video.vga::vga-vram v) (* 4 (logand (+ (ash o -1) (logior (ash (dev.video.vga::cr v 12) 8) (dev.video.vga::cr v 13))) #xFFFF)))))
      (logand (dev.video.cga:cga-cell *cga* col row) #xFF)))

(defun text-lines ()
  "the lines of the text screen that hold something"
  (let ((n 0))
    (declare (type u32 n))
    (dotimes (r 25)
      (dotimes (c (text-cols))
        (let ((ch (text-char c r)))
          (declare (type u32 ch))
          (when (and (> ch 32) (< ch 255)) (setq n (+ n 1)) (return)))))
    n))

(defun text-print ()
  (dotimes (r 25)
    (let ((end 0))
      (declare (type u32 end))
      (dotimes (c (text-cols)) (when (/= (logand (text-char c r) #xDF) 0) (setq end (+ c 1))))
      (when (> end 0)
        (host-write-string "| ")
        (dotimes (c end)
          (let ((ch (text-char c r)))
            (declare (type u32 ch))
            (host-write-char (if (and (>= ch 32) (< ch 127)) ch (if (= ch 0) 32 46)))))
        (host-newline))))
  nil)
