;;;; unibus.lisp - DEC UNIBUS & Q-bus adapter (UBA/QBA): map registers, NPR DMA, BR4-BR7 IRQ, power-fail, I/O page.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [SIMH] (PDP11/pdp11_io.c, PDP11/pdp11_io_lib.c, VAX/vax780_uba.c, VAX/vax_io.c),
;;;; [PDP11AH], [UNIBUS] *(unverified)*, [VAX780HB] *(unverified)*, and [QBUS] *(unverified)*:
;;;;   * Bus modes:
;;;;       0 (+UNIBUS-MODE-18+)    18-bit UNIBUS (direct 18-bit DMA, I/O page 0760000..0777777)
;;;;       1 (+UNIBUS-MODE-PDP70+) PDP-11/70 22-bit UNIBUS map (31 UMRs of 8 KiB at 17770200..17770372)
;;;;       2 (+UNIBUS-MODE-DW780+) VAX-11/780 DW780 UBA (496 512-byte UMRs at 0x800..0xFBC, BDP0..15, BRRVR4..7)
;;;;       3 (+UNIBUS-MODE-QBUS22+) 22-bit Q-bus (8192 512-byte QMRs, I/O page 017760000..017777777)
;;;;   * DW780 UBA 32-bit register window (4 KiB):
;;;;       000h  CNF    Configuration Register (ADPDN/ADPUP/UBIC/UBPDN/UBINIT/CFGFLT)
;;;;       004h  CR     Control Register (ADINIT 0, UBINIT 1, IFS 2, BRIE 3, USEFIE 4, SUEFIE 5, CNFIE 6)
;;;;       008h  SR     Status Register (UBSTO 0, UBPW 1, RDTO 2, RDS 3, CXF 4, IVMR 5, MRPF 6, LEB 7, W1C)
;;;;       00Ch  DCR    Diagnostic Control Register
;;;;       010h  FMER   Failed Map Entry Register (RO)
;;;;       014h  FUBAR  Failed UNIBUS Address Register (RO)
;;;;       030h..03Ch   BRRVR[0..3] (BR4..BR7 Interrupt Vector Registers)
;;;;       040h..07Ch   DPR[0..15]  (Buffered Data Path Control Registers)
;;;;       800h..FBCh   UMR[0..495] (Map Registers: MRV bit 31, BDP 24:21, PFN 20:0)
;;;;   * BR4-BR7 priority arbitration: 64 interrupt slots (16 per level BR4..BR7); highest BR wins,
;;;;     lowest slot breaks ties; DEV-IRQ bits 3:0 mirror active BR4..BR7 requests.
;;;;   * Power-fail signals: BPOK (Bus Power OK, 1 = normal), DCLO (DC Low, 1 = power fail), ACLO (AC Low).

(in-package :dev.bus.unibus)

(defconstant +unibus-mode-18+ 0)
(defconstant +unibus-mode-pdp70+ 1)
(defconstant +unibus-mode-dw780+ 2)
(defconstant +unibus-mode-qbus22+ 3)

;; UNIBUS / Q-bus I/O page bases (8 KiB at top of address space)
(defconstant +unibus-iopage-18+ #x3E000)       ; octal 0760000
(defconstant +unibus-iopage-22+ #x3FE000)      ; octal 017760000
(defconstant +unibus-iopage-size+ #x2000)      ; 8 KiB

(defconstant +uba-umr-count+ 496)
(defconstant +pdp70-umr-count+ 31)
(defconstant +qbus-qmr-count+ 8192)
(defconstant +unibus-max-windows+ 64)
(defconstant +unibus-irq-slots+ 64)            ; 16 slots x 4 BR levels (BR4..BR7)

;; DW780 SR error bits
(defconstant +uba-sr-ubsto+ #x0001)
(defconstant +uba-sr-ivmr+  #x0020)

;; DW780 CR control bits
(defconstant +uba-cr-adinit+ #x0001)
(defconstant +uba-cr-ubinit+ #x0002)
(defconstant +uba-cr-brie+   #x0008)

(defconstant +rf-bad-mode+ 0)
(defconstant +rf-map-miss+ 1)
(defconstant +rf-win-full+ 2)

(defstruct (unibus (:include dev) (:conc-name unibus-))
  (mode +unibus-mode-18+ :type u32)
  ;; DW780 UBA registers
  (cnf #x00000028 :type u32)                   ; ADPDN=0, UBIC=1, Nexus type=28h (UBA)
  (cr 0 :type u32)
  (sr 0 :type u32)
  (dcr 0 :type u32)
  (fmer 0 :type u32)
  (fubar 0 :type u32)
  (brrvr (make-array 4 :element-type 'u32 :initial-element 0) :type (simple-array u32 (4)))
  (dpr (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  ;; Map registers: 496 DW780 UMRs (first 31 also used by PDP-11/70 22-bit UMRs) + 8192 Q-bus QMRs
  (umr (make-array 496 :element-type 'u32 :initial-element 0) :type (simple-array u32 (496)))
  (qmr (make-array 8192 :element-type 'u32 :initial-element 0) :type (simple-array u32 (8192)))
  ;; BR4..BR7 interrupt arbitration (4 levels x 16 slots = 64 slots)
  (irq-pend (make-array 4 :element-type 'u32 :initial-element 0) :type (simple-array u32 (4)))
  (irq-vec (make-array 64 :element-type 'u16 :initial-element 0) :type (simple-array u16 (64)))
  ;; I/O page window table (offset within 8 KiB I/O page, size in bytes, device id)
  (win-base (make-array 64 :element-type 'u16 :initial-element 0) :type (simple-array u16 (64)))
  (ub-win-size (make-array 64 :element-type 'u16 :initial-element 0) :type (simple-array u16 (64)))
  (win-id (make-array 64 :element-type 'u16 :initial-element 0) :type (simple-array u16 (64)))
  (win-count 0 :type u32)
  ;; Power-fail signals: BPOK=1 normal, DCLO=0 normal, ACLO=0 normal
  (bpok 1 :type u8)
  (dclo 0 :type u8)
  (aclo 0 :type u8)
  ;; Cycle counter for bus init / timeout accounting
  (ticks 0 :type u64))

(defun unibus-refresh-irq (u)
  (declare (type unibus u))
  (let ((mask 0))
    (declare (type u32 mask))
    (dotimes (lvl 4)
      (when (/= (aref (unibus-irq-pend u) lvl) 0)
        (setq mask (logior mask (ash 1 lvl)))))
    ;; In DW780 mode, BRIE gates BR interrupts onto the SBI unless power-fail/init
    (when (and (= (unibus-mode u) +unibus-mode-dw780+)
               (not (logbitp 3 (unibus-cr u))))
      (setq mask 0))
    (setf (dev-irq u) mask))
  nil)

(defun unibus-set-mode (u mode)
  "Select bus mode: 0=18-bit UNIBUS, 1=PDP-11/70 22-bit UMR, 2=DW780 UBA, 3=22-bit Q-bus."
  (declare (type unibus u) (type u32 mode))
  (if (<= mode +unibus-mode-qbus22+)
      (progn
        (setf (unibus-mode u) mode)
        (unibus-refresh-irq u))
      (dev-refuse u +rf-bad-mode+ "unibus: unknown mode " (udec mode)))
  nil)

(defun unibus-set-power (u bpok dclo aclo)
  "Drive BPOK, DCLO, and ACLO power-fail lines (0 or 1 each)."
  (declare (type unibus u) (type u32 bpok dclo aclo))
  (setf (unibus-bpok u) (if (/= bpok 0) 1 0)
        (unibus-dclo u) (if (/= dclo 0) 1 0)
        (unibus-aclo u) (if (/= aclo 0) 1 0))
  ;; Reflect UBPDN / UBIC in DW780 CNF
  (let ((cnf (logand (unibus-cnf u) (wrap 32 (lognot #x000C0000)))))
    (declare (type u32 cnf))
    (when (= (unibus-bpok u) 0) (setq cnf (logior cnf #x00080000)))
    (when (= (unibus-dclo u) 1) (setq cnf (logior cnf #x00040000)))
    (setf (unibus-cnf u) cnf))
  nil)

(defun unibus-bpok-p (u) (declare (type unibus u)) (/= (unibus-bpok u) 0))
(defun unibus-dclo-p (u) (declare (type unibus u)) (/= (unibus-dclo u) 0))
(defun unibus-aclo-p (u) (declare (type unibus u)) (/= (unibus-aclo u) 0))

;;; ---- I/O page decoding & window table -----------------------------------------------------

(defun unibus-iopage-p (u addr)
  "True if ADDR falls in the 8 KiB UNIBUS/Q-bus I/O page for the active bus mode."
  (declare (type unibus u) (type u32 addr))
  (if (or (= (unibus-mode u) +unibus-mode-pdp70+)
          (= (unibus-mode u) +unibus-mode-qbus22+))
      (and (>= addr +unibus-iopage-22+) (< addr (+ +unibus-iopage-22+ +unibus-iopage-size+)))
      (and (>= addr +unibus-iopage-18+) (< addr (+ +unibus-iopage-18+ +unibus-iopage-size+)))))

(defun unibus-iopage-offset (u addr)
  "Offset (0..8191) within the 8 KiB I/O page for ADDR."
  (declare (type unibus u) (type u32 addr))
  (declare (ignorable u))
  (logand addr (- +unibus-iopage-size+ 1)))

(defun unibus-attach-window (u io-off size dev-id)
  "Register a device window at I/O page offset IO-OFF (0..8191) of SIZE bytes with identifier DEV-ID."
  (declare (type unibus u) (type u32 io-off size dev-id))
  (let ((n (unibus-win-count u)))
    (declare (type u32 n))
    (if (< n +unibus-max-windows+)
        (setf (aref (unibus-win-base u) n) (wrap 16 (logand io-off #x1FFF))
              (aref (unibus-ub-win-size u) n) (wrap 16 size)
              (aref (unibus-win-id u) n) (wrap 16 dev-id)
              (unibus-win-count u) (+ n 1))
        (dev-refuse u +rf-win-full+ "unibus: I/O page window table full")))
  nil)

(defun unibus-find-window (u io-off)
  "Look up device identifier for I/O page offset IO-OFF -> dev-id, or #xFFFF if unmapped."
  (declare (type unibus u) (type u32 io-off))
  (let ((off (logand io-off #x1FFF))
        (n (unibus-win-count u))
        (found #xFFFF))
    (declare (type u32 off n found))
    (dotimes (i n)
      (let ((base (aref (unibus-win-base u) i))
            (sz (aref (unibus-ub-win-size u) i)))
        (declare (type u32 base sz))
        (when (and (>= off base) (< off (+ base sz)))
          (setq found (aref (unibus-win-id u) i)))))
    found))

;;; ---- BR4-BR7 interrupt arbitration --------------------------------------------------------

(defun unibus-irq-raise (u br slot vector)
  "Assert interrupt on priority level BR (4..7), SLOT (0..15) with VECTOR."
  (declare (type unibus u) (type u32 br slot vector))
  (when (and (>= br 4) (<= br 7) (< slot 16))
    (let ((lvl (- br 4)))
      (declare (type u32 lvl))
      (setf (aref (unibus-irq-pend u) lvl) (logior (aref (unibus-irq-pend u) lvl) (ash 1 slot))
            (aref (unibus-irq-vec u) (+ (* lvl 16) slot)) (wrap 16 (logand vector #x3FC)))
      (unibus-refresh-irq u)))
  nil)

(defun unibus-irq-clear (u br slot)
  "Clear pending interrupt on BR (4..7), SLOT (0..15)."
  (declare (type unibus u) (type u32 br slot))
  (when (and (>= br 4) (<= br 7) (< slot 16))
    (let ((lvl (- br 4)))
      (declare (type u32 lvl))
      (setf (aref (unibus-irq-pend u) lvl)
            (logand (aref (unibus-irq-pend u) lvl) (wrap 32 (lognot (ash 1 slot)))))
      (unibus-refresh-irq u)))
  nil)

(defun unibus-irq-level (u)
  "Highest pending BR priority level (4..7), or 0 when none pending."
  (declare (type unibus u))
  (let ((best 0))
    (declare (type u32 best))
    (dotimes (lvl 4)
      (when (logbitp lvl (dev-irq u))
        (setq best (+ lvl 4))))
    best))

(defun unibus-irq-ack (u min-br)
  "Acknowledge highest-priority pending interrupt with BR >= MIN-BR -> vector, or 0 if none."
  (declare (type unibus u) (type u32 min-br))
  (let ((vec 0) (found 0))
    (declare (type u32 vec found))
    (dotimes (k 4)
      (let ((lvl (- 3 k)))
        (declare (type u32 lvl))
        (when (and (= found 0) (>= (+ lvl 4) min-br) (logbitp lvl (dev-irq u)))
          (let ((pend (aref (unibus-irq-pend u) lvl)))
            (declare (type u32 pend))
            (dotimes (slot 16)
              (when (and (= found 0) (logbitp slot pend))
                (setq vec (aref (unibus-irq-vec u) (+ (* lvl 16) slot))
                      found 1)
                (setf (aref (unibus-irq-pend u) lvl)
                      (logand pend (wrap 32 (lognot (ash 1 slot))))
                      (aref (unibus-brrvr u) lvl) vec)
                (unibus-refresh-irq u)))))))
    vec))

;;; ---- NPR DMA address translation & transfers ----------------------------------------------

(defun unibus-dma-translate (u bus-addr)
  "Translate UNIBUS/Q-bus DMA address BUS-ADDR -> 64-bit physical address, or #xFFFFFFFFFFFFFFFF on map fault."
  (declare (type unibus u) (type u32 bus-addr))
  (let ((m (unibus-mode u)))
    (declare (type u32 m))
    (cond
      ((= m +unibus-mode-18+)
       (logand bus-addr #x3FFFF))
      ((= m +unibus-mode-pdp70+)
       ;; 31 UMRs, each maps an 8 KiB page: UMR[bus_addr[17:13]] + bus_addr[12:0] -> 22-bit PA
       (let ((idx (ldb (byte 5 13) bus-addr))
             (off (logand bus-addr #x1FFF)))
         (declare (type u32 idx off))
         (if (< idx +pdp70-umr-count+)
             (wrap 64 (logand (+ (logand (aref (unibus-umr u) idx) #x3FFFFE) off) #x3FFFFF))
             (progn
               (dev-refuse u +rf-map-miss+ "unibus: PDP-11/70 UMR index out of range " (udec idx))
               #xFFFFFFFFFFFFFFFF))))
      ((= m +unibus-mode-dw780+)
       ;; 496 UMRs, each maps a 512-byte page: MRV=bit 31, PFN=bits 20:0 -> 30-bit PA
       (let ((idx (ldb (byte 9 9) bus-addr))
             (off (logand bus-addr #x1FF)))
         (declare (type u32 idx off))
         (if (< idx +uba-umr-count+)
             (let ((entry (aref (unibus-umr u) idx)))
               (declare (type u32 entry))
               (if (logbitp 31 entry)
                   (wrap 64 (logior (ash (logand entry #x1FFFFF) 9) off))
                   (progn
                     (setf (unibus-sr u) (logior (unibus-sr u) +uba-sr-ivmr+)
                           (unibus-fmer u) idx
                           (unibus-fubar u) (ash bus-addr -2))
                     #xFFFFFFFFFFFFFFFF)))
             (progn
               (setf (unibus-sr u) (logior (unibus-sr u) +uba-sr-ubsto+)
                     (unibus-fubar u) (ash bus-addr -2))
               #xFFFFFFFFFFFFFFFF))))
      (t
       ;; 22-bit Q-bus: 8192 QMRs, 512-byte pages: MRV=bit 31, PFN=bits 20:0 -> 30-bit PA
       (let ((idx (ldb (byte 13 9) bus-addr))
             (off (logand bus-addr #x1FF)))
         (declare (type u32 idx off))
         (let ((entry (aref (unibus-qmr u) idx)))
           (declare (type u32 entry))
           (if (logbitp 31 entry)
               (wrap 64 (logior (ash (logand entry #x1FFFFF) 9) off))
               (logand bus-addr #x3FFFFF))))))))

(defun unibus-dma-read8 (u bus-addr)
  (declare (type unibus u) (type u32 bus-addr))
  (let ((pa (unibus-dma-translate u bus-addr)))
    (declare (type u64 pa))
    (if (= pa #xFFFFFFFFFFFFFFFF) 0 (dev-dma-read8 pa))))

(defun unibus-dma-read16 (u bus-addr)
  (declare (type unibus u) (type u32 bus-addr))
  (let ((pa (unibus-dma-translate u bus-addr)))
    (declare (type u64 pa))
    (if (= pa #xFFFFFFFFFFFFFFFF)
        0
        (wrap 16 (logior (dev-dma-read8 pa) (ash (dev-dma-read8 (+ pa 1)) 8))))))

(defun unibus-dma-write8 (u bus-addr v)
  (declare (type unibus u) (type u32 bus-addr) (type u8 v))
  (let ((pa (unibus-dma-translate u bus-addr)))
    (declare (type u64 pa))
    (unless (= pa #xFFFFFFFFFFFFFFFF)
      (dev-dma-write8 pa v)))
  nil)

(defun unibus-dma-write16 (u bus-addr v)
  (declare (type unibus u) (type u32 bus-addr) (type u16 v))
  (let ((pa (unibus-dma-translate u bus-addr)))
    (declare (type u64 pa))
    (unless (= pa #xFFFFFFFFFFFFFFFF)
      (dev-dma-write8 pa (wrap 8 (logand v #xFF)))
      (dev-dma-write8 (+ pa 1) (wrap 8 (ldb (byte 8 8) v)))))
  nil)

;;; ---- Q-bus 8192-entry map accessors -------------------------------------------------------

(defun unibus-qmr-read (u idx)
  (declare (type unibus u) (type u32 idx))
  (if (< idx +qbus-qmr-count+) (aref (unibus-qmr u) idx) 0))

(defun unibus-qmr-write (u idx v)
  (declare (type unibus u) (type u32 idx v))
  (when (< idx +qbus-qmr-count+)
    (setf (aref (unibus-qmr u) idx) (logand v #x801FFFFF)))
  nil)

;;; ---- DW780 UBA 32-bit register window -----------------------------------------------------

(defun unibus-cr-write (u written)
  (declare (type unibus u) (type u32 written))
  (when (/= (logand written (logior +uba-cr-adinit+ +uba-cr-ubinit+)) 0)
    (setf (unibus-sr u) 0
          (unibus-fmer u) 0
          (unibus-fubar u) 0
          (unibus-cr u) (logand (unibus-cr u) (wrap 32 (lognot (logior +uba-cr-adinit+ +uba-cr-ubinit+)))))
    (dotimes (i 16) (setf (aref (unibus-dpr u) i) 0)))
  (unibus-refresh-irq u)
  nil)

(defdevice unibus :size #x1000 :width 32 :order :le :lanes t :state (unibus u :declared t) :rest 0)

(defdevreg unibus cnf   #x000 :reset #x00000028 :fields ((cfg-ro 0 24 :ro) (err-clr 24 8 :w1c)))
(defdevreg unibus cr    #x004 :keep #x0000007F :write ((unibus-cr-write u written)))
(defdevreg unibus sr    #x008 :fields ((err-bits 0 16 :w1c) (hi 16 16 :ro)))
(defdevreg unibus dcr   #x00C :keep #x0FFFFFFF)
(defdevreg unibus fmer  #x010 :access :ro)
(defdevreg unibus fubar #x014 :access :ro)
(defdevreg unibus brrvr (#x030 :count 4 :stride 4) :access :ro)
(defdevreg unibus dpr   (#x040 :count 16 :stride 4) :keep #x0FFFFFFF)
(defdevreg unibus umr   (#x800 :count 496 :stride 4) :keep #x81FFFFFF)

(define-device-access unibus)

;;; ---- PDP-11/70 16-bit UNIBUS Map Register window (17770200..17770372) ---------------------

(defun unibus-pdp-umr-read-half (u idx)
  (declare (type unibus u) (type u32 idx))
  (let ((reg (ash idx -1)))
    (declare (type u32 reg))
    (if (< reg +pdp70-umr-count+)
        (let ((entry (aref (unibus-umr u) reg)))
          (declare (type u32 entry))
          (if (= (logand idx 1) 0)
              (wrap 16 (logand entry #xFFFE))
              (wrap 16 (ldb (byte 6 16) entry))))
        0)))

(defun unibus-pdp-umr-write-half (u idx v mask)
  (declare (type unibus u) (type u32 idx) (type u16 v mask))
  (let ((reg (ash idx -1)))
    (declare (type u32 reg))
    (when (< reg +pdp70-umr-count+)
      (let ((entry (aref (unibus-umr u) reg)))
        (declare (type u32 entry))
        (if (= (logand idx 1) 0)
            (let ((lo (logand (dev-merge (logand entry #xFFFF) v mask) #xFFFE)))
              (declare (type u32 lo))
              (setf (aref (unibus-umr u) reg) (logior (logand entry #x3F0000) lo)))
            (let ((hi (logand (dev-merge (ldb (byte 16 16) entry) v mask) #x3F)))
              (declare (type u32 hi))
              (setf (aref (unibus-umr u) reg) (logior (logand entry #xFFFF) (ash hi 16))))))))
  nil)

(defdevice unibus-umr :size #x80 :width 16 :order :le :lanes t :state (unibus u :declared t) :rest 0)

(defdevreg unibus-umr umr-half (#x00 :count 62 :stride 2) :keep 0
  :read (unibus-pdp-umr-read-half u i)
  :write ((unibus-pdp-umr-write-half u i v mask)))

(define-device-access unibus-umr :read unibus-umr-read :write unibus-umr-write
  :reset unibus-umr-registers-reset)

;;; ---- Reset, tick, and IRQ predicate -------------------------------------------------------

(defun unibus-reset (u)
  (declare (type unibus u))
  (dev-reset u)
  (unibus-registers-reset u)
  (dotimes (i +qbus-qmr-count+) (setf (aref (unibus-qmr u) i) 0))
  (dotimes (i 4) (setf (aref (unibus-irq-pend u) i) 0))
  (dotimes (i +unibus-irq-slots+) (setf (aref (unibus-irq-vec u) i) 0))
  (setf (unibus-bpok u) 1
        (unibus-dclo u) 0
        (unibus-aclo u) 0
        (unibus-ticks u) 0)
  (unibus-refresh-irq u)
  nil)

(defun unibus-tick (u cycles)
  (declare (type unibus u) (type u32 cycles))
  (setf (unibus-ticks u) (wrap 64 (+ (unibus-ticks u) cycles)))
  nil)

(defun unibus-irq-p (u)
  (declare (type unibus u))
  (/= (dev-irq u) 0))
