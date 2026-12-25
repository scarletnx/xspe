;;;; sbi.lisp - DEC VAX system bus adapters: SBI (780), CMI (750), VAXBI (8200/8800), XMI (6000), CQBIC (MicroVAX).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [SIMH] (VAX/vax780_sbi.c, VAX/vax750_cmi.c, VAX/vax820_bi.c, VAX/vax610_mem.c, VAX/vax_io.c),
;;;; [VAXARM], [VAX780HB] *(unverified)*, [VAX750HB] *(unverified)*, [VAXBI] *(unverified)*,
;;;; [VAX6000] *(unverified)*, and [CQBIC] *(unverified)*:
;;;;   * Unified 4 KiB 32-bit system-bus register block (SBI-READ / SBI-WRITE):
;;;;       000h..03Ch  NEXUS[0..15]  Nexus / TR configuration space CSRs
;;;;       040h  SBIER      SBI Error Register (W1C)
;;;;       044h  SBIMT      SBI Maintenance Register
;;;;       048h  SBIFS      SBI Fault Status Register
;;;;       04Ch  SBISC      SBI Silo Comparator Register
;;;;       050h  SBISILO    SBI Fault Silo Readout (16-entry circular silo, RO, read-acts)
;;;;       054h..05Ch  MSCR[0..2]   Memory Controller CSR A/B/C (MS780 / CMI MS750)
;;;;       060h  MSER       CMI Memory System Error Register (W1C)
;;;;       064h  CADR       CMI Cache Disable / Error Register
;;;;       068h  TBDR       CMI Translation Buffer Disable Register
;;;;       080h..0B4h  VAXBI node registers (DTYPE, BICSR, BER, EINTRCSR, INTRDES, IPINTRMSK,
;;;;                   FIPSDES, IPINTRSRC, SADR, EADR, BCICSR, WSTAT, FIPSCMD, UINTRCSR)
;;;;       0C0h..0CCh  XMI node registers (XDEV, XBER W1C, XFADR, XFAER)
;;;;       100h..110h  Console / Interprocessor slots (RXCS, RXDB, TXCS, TXDB, IPIR)
;;;;   * Dedicated CQBIC 32-bit window (SBI-CQBIC-READ / SBI-CQBIC-WRITE):
;;;;       000h  SCR / IPC  System Config / Interprocessor Communication Register
;;;;       004h  DSER       DMA System Error Register (W1C)
;;;;       008h  QBEAR      Q-bus Error Address Register (RO)
;;;;       00Ch  DEAR       DMA Error Address Register (RO)
;;;;       010h  QBMBR      Q-bus Map Base Register (bits 29:15 = 32 KiB map base in RAM)
;;;;       014h  IPCR       Q-bus Interprocessor Communication Register (16-bit)

(in-package :dev.bus.sbi)

(defconstant +sbi-kind-sbi+   0)
(defconstant +sbi-kind-cmi+   1)
(defconstant +sbi-kind-vaxbi+ 2)
(defconstant +sbi-kind-xmi+   3)
(defconstant +sbi-kind-cqbic+ 4)

;; Standard Nexus / node device-type codes ([VAX780HB], [VAXBI], [VAX6000] *(unverified)*)
(defconstant +nexus-mem+     #x08)              ; MS780 memory controller
(defconstant +nexus-mba+     #x20)              ; RH780 MASSBUS adapter
(defconstant +nexus-uba+     #x28)              ; DW780 UNIBUS adapter
(defconstant +nexus-bi-cpu+  #x0105)            ; KA820 VAXBI CPU node
(defconstant +nexus-xmi-mem+ #x4001)            ; MS62A XMI memory node

(defconstant +sbi-nexus-count+ 16)
(defconstant +sbi-silo-depth+  16)

;; Console CSR bits
(defconstant +con-ie+   #x0040)
(defconstant +con-rdy+  #x0080)

;; CQBIC DSER error bits
(defconstant +dser-qnxm+ #x0080)
(defconstant +dser-qpe+  #x0020)
(defconstant +dser-mnxm+ #x0010)
(defconstant +dser-mpe+  #x0001)

(defconstant +rf-bad-nexus+ 0)

(defstruct (sbi (:include dev) (:conc-name sbi-))
  (kind +sbi-kind-sbi+ :type u32)
  ;; Nexus / TR configuration space (16 slots)
  (nexus (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  ;; VAX-11/780 SBI registers
  (sbier 0 :type u32)
  (sbimt 0 :type u32)
  (sbifs 0 :type u32)
  (sbisc 0 :type u32)
  (silo (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (silo-head 0 :type u32)
  (silo-count 0 :type u32)
  ;; Shared memory controller CSRs (MS780 / CMI MS750)
  (mscr (make-array 3 :element-type 'u32 :initial-element 0) :type (simple-array u32 (3)))
  ;; VAX-11/750 CMI registers
  (mser 0 :type u32)
  (cadr 0 :type u32)
  (tbdr 0 :type u32)
  ;; VAX 8200 / 8800 VAXBI node registers
  (bi-dtype +nexus-bi-cpu+ :type u32)
  (bi-csr 0 :type u32)
  (bi-ber 0 :type u32)
  (bi-eintrcsr 0 :type u32)
  (bi-intrdes 0 :type u32)
  (bi-ipintrmsk 0 :type u32)
  (bi-fipsdes 0 :type u32)
  (bi-ipintrsrc 0 :type u32)
  (bi-sadr 0 :type u32)
  (bi-eadr 0 :type u32)
  (bi-bcicsr 0 :type u32)
  (bi-wstat 0 :type u32)
  (bi-fipscmd 0 :type u32)
  (bi-uintrcsr 0 :type u32)
  ;; VAX 6000 XMI node registers
  (xmi-dev +nexus-xmi-mem+ :type u32)
  (xmi-ber 0 :type u32)
  (xmi-fadr 0 :type u32)
  (xmi-faer 0 :type u32)
  ;; MicroVAX II / 3900 CQBIC registers
  (cq-scr 0 :type u32)
  (cq-dser 0 :type u32)
  (cq-qbear 0 :type u32)
  (cq-dear 0 :type u32)
  (cq-qbmbr 0 :type u32)
  (cq-ipcr 0 :type u32)
  ;; Console & Interprocessor register slots
  (rxcs 0 :type u32)
  (rxdb 0 :type u32)
  (txcs +con-rdy+ :type u32)
  (txdb 0 :type u32)
  (ipir 0 :type u32)
  ;; Console 16-byte RX/TX FIFOs
  (rx-buf (make-array 16 :element-type 'u8 :initial-element 0) :type (simple-array u8 (16)))
  (rx-head 0 :type u32)
  (rx-count 0 :type u32)
  (tx-buf (make-array 16 :element-type 'u8 :initial-element 0) :type (simple-array u8 (16)))
  (tx-head 0 :type u32)
  (tx-count 0 :type u32)
  (ticks 0 :type u64))

(defun sbi-refresh-irq (s)
  "DEV-IRQ bits: 0=console RX, 1=console TX, 2=IPIR/CQBIC IPC, 3=bus/memory error."
  (declare (type sbi s))
  (let ((irq 0))
    (declare (type u32 irq))
    (when (and (/= (logand (sbi-rxcs s) +con-ie+) 0)
               (/= (logand (sbi-rxcs s) +con-rdy+) 0))
      (setq irq (logior irq 1)))
    (when (and (/= (logand (sbi-txcs s) +con-ie+) 0)
               (/= (logand (sbi-txcs s) +con-rdy+) 0))
      (setq irq (logior irq 2)))
    (when (or (/= (sbi-ipir s) 0)
              (and (logbitp 6 (sbi-cq-ipcr s)) (logbitp 7 (sbi-cq-ipcr s))))
      (setq irq (logior irq 4)))
    (when (or (/= (sbi-sbier s) 0) (/= (sbi-mser s) 0)
              (/= (sbi-bi-ber s) 0) (/= (sbi-xmi-ber s) 0)
              (/= (sbi-cq-dser s) 0))
      (setq irq (logior irq 8)))
    (setf (dev-irq s) irq))
  nil)

(defun sbi-set-kind (s kind)
  (declare (type sbi s) (type u32 kind))
  (when (<= kind +sbi-kind-cqbic+)
    (setf (sbi-kind s) kind))
  nil)

(defun sbi-attach-nexus (s slot csr-val)
  "Populate Nexus/TR slot SLOT (0..15) with initial CSR value CSR-VAL."
  (declare (type sbi s) (type u32 slot csr-val))
  (if (< slot +sbi-nexus-count+)
      (setf (aref (sbi-nexus s) slot) csr-val)
      (dev-refuse s +rf-bad-nexus+ "sbi: nexus slot out of range " (udec slot)))
  nil)

(defun sbi-nexus-csr (s slot)
  (declare (type sbi s) (type u32 slot))
  (if (< slot +sbi-nexus-count+) (aref (sbi-nexus s) slot) 0))

(defun sbi-record-fault (s word)
  "Push a 32-bit bus fault entry into the 16-entry SBI fault silo."
  (declare (type sbi s) (type u32 word))
  (let ((cnt (sbi-silo-count s)))
    (declare (type u32 cnt))
    (if (< cnt +sbi-silo-depth+)
        (let ((tail (logand (+ (sbi-silo-head s) cnt) 15)))
          (declare (type u32 tail))
          (setf (aref (sbi-silo s) tail) word
                (sbi-silo-count s) (+ cnt 1)))
        (progn
          (setf (aref (sbi-silo s) (sbi-silo-head s)) word
                (sbi-silo-head s) (logand (+ (sbi-silo-head s) 1) 15)))))
  nil)

(defun sbi-silo-pop (s)
  (declare (type sbi s))
  (if (= (sbi-silo-count s) 0)
      0
      (let ((w (aref (sbi-silo s) (sbi-silo-head s))))
        (declare (type u32 w))
        (setf (sbi-silo-head s) (logand (+ (sbi-silo-head s) 1) 15)
              (sbi-silo-count s) (- (sbi-silo-count s) 1))
        w)))

;;; ---- MicroVAX II / 3900 CQBIC scatter-gather Q-bus DMA translation ------------------------

(defun sbi-cqbic-translate (s qbus-addr)
  "Translate 22-bit Q-bus DMA address via CQBIC RAM map at QBMBR -> 64-bit PA, or #xFFFFFFFFFFFFFFFF."
  (declare (type sbi s) (type u32 qbus-addr))
  (let* ((map-base (logand (sbi-cq-qbmbr s) #x3FFF8000))
         (page (ldb (byte 13 9) qbus-addr))
         (off (logand qbus-addr #x1FF))
         (entry-pa (wrap 64 (+ map-base (ash page 2))))
         (entry (dev-dma-read32 entry-pa)))
    (declare (type u32 map-base page off entry) (type u64 entry-pa))
    (if (logbitp 31 entry)
        (wrap 64 (logior (ash (logand entry #x000FFFFF) 9) off))
        (progn
          (setf (sbi-cq-dser s) (logior (sbi-cq-dser s) +dser-qnxm+)
                (sbi-cq-qbear s) (ldb (byte 13 9) qbus-addr)
                (sbi-cq-dear s) (ldb (byte 20 9) entry-pa))
          (sbi-refresh-irq s)
          #xFFFFFFFFFFFFFFFF))))

;;; ---- Console / Interprocessor slot helpers ------------------------------------------------

(defun sbi-console-rx (s byte)
  "Push received console byte into RX FIFO -> 1 if accepted, 0 if full."
  (declare (type sbi s) (type u32 byte))
  (if (>= (sbi-rx-count s) 16)
      0
      (let ((tail (logand (+ (sbi-rx-head s) (sbi-rx-count s)) 15)))
        (declare (type u32 tail))
        (setf (aref (sbi-rx-buf s) tail) (wrap 8 (logand byte #xFF))
              (sbi-rx-count s) (+ (sbi-rx-count s) 1)
              (sbi-rxcs s) (logior (sbi-rxcs s) +con-rdy+))
        (sbi-refresh-irq s)
        1)))

(defun sbi-console-rxdb-read (s)
  (declare (type sbi s))
  (if (= (sbi-rx-count s) 0)
      0
      (let ((b (aref (sbi-rx-buf s) (sbi-rx-head s))))
        (declare (type u8 b))
        (setf (sbi-rx-head s) (logand (+ (sbi-rx-head s) 1) 15)
              (sbi-rx-count s) (- (sbi-rx-count s) 1)
              (sbi-rxdb s) b)
        (when (= (sbi-rx-count s) 0)
          (setf (sbi-rxcs s) (logand (sbi-rxcs s) (wrap 32 (lognot +con-rdy+)))))
        (sbi-refresh-irq s)
        b)))

(defun sbi-console-txdb-write (s v)
  (declare (type sbi s) (type u32 v))
  (when (< (sbi-tx-count s) 16)
    (let ((tail (logand (+ (sbi-tx-head s) (sbi-tx-count s)) 15)))
      (declare (type u32 tail))
      (setf (aref (sbi-tx-buf s) tail) (wrap 8 (logand v #xFF))
            (sbi-tx-count s) (+ (sbi-tx-count s) 1))))
  (setf (sbi-txcs s) (logior (sbi-txcs s) +con-rdy+))
  (sbi-refresh-irq s)
  nil)

(defun sbi-console-take-tx (s)
  "Pop oldest transmitted console byte -> byte + 256, or 0 when empty."
  (declare (type sbi s))
  (if (= (sbi-tx-count s) 0)
      0
      (let ((b (aref (sbi-tx-buf s) (sbi-tx-head s))))
        (declare (type u8 b))
        (setf (sbi-tx-head s) (logand (+ (sbi-tx-head s) 1) 15)
              (sbi-tx-count s) (- (sbi-tx-count s) 1))
        (+ b 256))))

(defun sbi-raise-ipir (s mask)
  "Assert interprocessor interrupt bits MASK."
  (declare (type sbi s) (type u32 mask))
  (setf (sbi-ipir s) (logior (sbi-ipir s) mask))
  (sbi-refresh-irq s)
  nil)

;;; ---- Main 32-bit VAX System Bus Register Block --------------------------------------------

(defdevice sbi :size #x1000 :width 32 :order :le :lanes t :state (sbi s :declared t) :rest 0)

;; Nexus / TR configuration space (16 slots)
(defdevreg sbi nexus (#x000 :count 16 :stride 4))
;; VAX-11/780 SBI
(defdevreg sbi sbier   #x040 :fields ((errs 0 32 :w1c)) :write ((sbi-refresh-irq s)))
(defdevreg sbi sbimt   #x044)
(defdevreg sbi sbifs   #x048 :fields ((faults 0 32 :w1c)))
(defdevreg sbi sbisc   #x04C)
(defdevreg sbi sbisilo #x050 :access :ro :read (sbi-silo-pop s) :read-acts t)
;; Shared MS780 / CMI MS750 memory controller CSRs
(defdevreg sbi mscr (#x054 :count 3 :stride 4))
;; VAX-11/750 CMI
(defdevreg sbi mser #x060 :fields ((errs 0 32 :w1c)) :write ((sbi-refresh-irq s)))
(defdevreg sbi cadr #x064)
(defdevreg sbi tbdr #x068)
;; VAX 8200 / 8800 VAXBI node registers
(defdevreg sbi bi-dtype     #x080 :reset #x0105 :access :ro)
(defdevreg sbi bi-csr       #x084 :keep #xFFFF7FFF)
(defdevreg sbi bi-ber       #x088 :fields ((errs 0 32 :w1c)) :write ((sbi-refresh-irq s)))
(defdevreg sbi bi-eintrcsr  #x08C)
(defdevreg sbi bi-intrdes   #x090)
(defdevreg sbi bi-ipintrmsk #x094)
(defdevreg sbi bi-fipsdes   #x098)
(defdevreg sbi bi-ipintrsrc #x09C :fields ((src 0 32 :w1c)))
(defdevreg sbi bi-sadr      #x0A0)
(defdevreg sbi bi-eadr      #x0A4)
(defdevreg sbi bi-bcicsr    #x0A8)
(defdevreg sbi bi-wstat     #x0AC)
(defdevreg sbi bi-fipscmd   #x0B0)
(defdevreg sbi bi-uintrcsr  #x0B4)
;; VAX 6000 XMI node registers
(defdevreg sbi xmi-dev  #x0C0 :reset #x4001 :access :ro)
(defdevreg sbi xmi-ber  #x0C4 :fields ((errs 0 32 :w1c)) :write ((sbi-refresh-irq s)))
(defdevreg sbi xmi-fadr #x0C8 :access :ro)
(defdevreg sbi xmi-faer #x0CC :access :ro)
;; Console & interprocessor register slots
(defdevreg sbi rxcs #x100 :fields ((ie 6 1) (rdy 7 1 :ro)) :write ((sbi-refresh-irq s)))
(defdevreg sbi rxdb #x104 :access :ro :read (sbi-console-rxdb-read s) :read-acts t)
(defdevreg sbi txcs #x108 :reset #x0080 :fields ((ie 6 1) (rdy 7 1 :ro)) :write ((sbi-refresh-irq s)))
(defdevreg sbi txdb #x10C :access :wo :keep 0 :write ((sbi-console-txdb-write s written)))
(defdevreg sbi ipir #x110 :write ((sbi-refresh-irq s)))

(define-device-access sbi)

;;; ---- Dedicated MicroVAX II / 3900 CQBIC 32-bit Register Window ----------------------------

(defdevice sbi-cqbic :size 32 :width 32 :order :le :lanes t :state (sbi s :declared t) :rest 0)

(defdevreg sbi-cqbic cq-scr   #x00 :place (sbi-cq-scr s))
(defdevreg sbi-cqbic cq-dser  #x04 :place (sbi-cq-dser s) :fields ((errs 0 16 :w1c) (hi 16 16 :ro))
  :write ((sbi-refresh-irq s)))
(defdevreg sbi-cqbic cq-qbear #x08 :place (sbi-cq-qbear s) :access :ro)
(defdevreg sbi-cqbic cq-dear  #x0C :place (sbi-cq-dear s) :access :ro)
(defdevreg sbi-cqbic cq-qbmbr #x10 :place (sbi-cq-qbmbr s) :keep #x3FFF8000)
(defdevreg sbi-cqbic cq-ipcr  #x14 :place (sbi-cq-ipcr s) :keep #x0000FFFF :write ((sbi-refresh-irq s)))

(define-device-access sbi-cqbic :read sbi-cqbic-read :write sbi-cqbic-write
  :reset sbi-cqbic-registers-reset)

;;; ---- Reset, tick, and IRQ predicate -------------------------------------------------------

(defun sbi-reset (s)
  (declare (type sbi s))
  (dev-reset s)
  (sbi-registers-reset s)
  (sbi-cqbic-registers-reset s)
  (dotimes (i +sbi-silo-depth+) (setf (aref (sbi-silo s) i) 0))
  (setf (sbi-silo-head s) 0
        (sbi-silo-count s) 0
        (sbi-rx-head s) 0
        (sbi-rx-count s) 0
        (sbi-tx-head s) 0
        (sbi-tx-count s) 0
        (sbi-ticks s) 0)
  (sbi-refresh-irq s)
  nil)

(defun sbi-tick (s cycles)
  (declare (type sbi s) (type u32 cycles))
  (setf (sbi-ticks s) (wrap 64 (+ (sbi-ticks s) cycles)))
  nil)

(defun sbi-irq-p (s)
  (declare (type sbi s))
  (/= (dev-irq s) 0))
