;;;; sh4io.lisp - SH-4 (SH7750) on-chip peripherals in P4 (BSC, DMAC 0-3 + DDT, CPG, RTC, INTC, TMU 0-2, SCI/SCIF, UBC).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Core CCN/MMU/Store-Queue/TLB registers (0xFF000000..0xFF00003C, 0xE0000000..0xE3FFFFFF,
;;;; 0xF0000000..0xF7FFFFFF) live in src/isa/sh/mmu.lisp. Everything else in P4 reaches
;;;; p4-periph-read / p4-periph-write here:
;;;;   - CCN BASRA/BASRB (0xFF00002C..30) and UBC (0xFF200000..20) [SH4SM] [SH4HW]
;;;;   - BSC (0xFF800000..48) + SDMR2/SDMR3 (0xFF900000..94FFFF), including Dreamcast
;;;;     PCTRA/PDTRA video cable detection on bits [9:8] (0=VGA, 2=RGB, 3=Composite) [KOS-PVR]
;;;;   - DMAC (0xFFA00000..40): channels 0..3 (SAR/DAR/DMATCR/CHCR) + DMAOR, auto-request
;;;;     memory-to-memory transfers (1/2/4/8/32 B, SM/DM modes), DDT mode for Ch2/Holly,
;;;;     and DMTE0..3/DMAE interrupts via IPRC[11:8] [SH4HW] *(unverified: from [WASHDC])*
;;;;   - CPG (0xFFC00000..10) & SH-4 on-chip RTC (0xFFC80000..3C) [SH4HW]
;;;;   - INTC (0xFFD00000..0C): ICR, IPRA, IPRB, IPRC, arbitrating Holly IRL6/4/2 with
;;;;     TMU0..2, DMAC0..3/DMAE, and SCIF ERI/RXI/BRI/TXI into (sh-irq *cpu*) / (sh-ivec *cpu*)
;;;;   - TMU (0xFFD80000..2C): channels 0..2 with Pphi/4..1024 prescalers, underflow UNF,
;;;;     TCOR auto-reload, event-scheduled underflow (+ev-tmu+), and UNIE interrupts via IPRA
;;;;   - SCI1 (0xFFE00000..1C) and SCIF (0xFFE80000..24) with 16-byte RX FIFO, TX counter,
;;;;     SCFSR2/SCFCR2/SCFDR2 status/control, and RXI/TXI interrupts via IPRC[7:4].

(in-package :sys.dreamcast)

;;; Forward-declared bus accessors (defined in bus.lisp) for DMAC memory-to-memory transfers
(declaim (notinline dc-read8 dc-read16 dc-read32 dc-write8 dc-write16 dc-write32))

;;; ---------------------------------------------------------------------------
;;; 1. SH-4 Peripheral state (kept outside defdevice where accessed directly)
;;; ---------------------------------------------------------------------------

(declaim (type (simple-array u64 (3)) *tmu-start*)
         (type (simple-array u32 (4)) *dmac-sar* *dmac-dar* *dmac-tcr* *dmac-chcr*)
         (type (simple-array u8 (16)) *scif-rx-fifo*)
         (type u8 *scif-rx-head* *scif-rx-tail* *scif-rx-cnt* *holly-irl-level*)
         (type u32 *dmac-sar2* *dmac-dar2* *dmac-dmatcr2* *dmac-chcr2*
                   *sh4-int-pend* *dmac-irq-pend*))

(defparameter *tmu-start* (make-array 3 :element-type 'u64 :initial-element 0))
(defparameter *dmac-sar*  (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *dmac-dar*  (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *dmac-tcr*  (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *dmac-chcr* (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *dmac-sar2* 0)
(defparameter *dmac-dar2* 0)
(defparameter *dmac-dmatcr2* 0)
(defparameter *dmac-chcr2* 0)
(defparameter *scif-rx-fifo* (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *scif-rx-head* 0)
(defparameter *scif-rx-tail* 0)
(defparameter *scif-rx-cnt*  0)
(defparameter *holly-irl-level* 0)
(defparameter *sh4-int-pend* 0)
(defparameter *dmac-irq-pend* 0)

;;; SH-4 INTEVT codes [SH4HW]
(defconstant +intevt-tuni0+ #x400)
(defconstant +intevt-tuni1+ #x420)
(defconstant +intevt-tuni2+ #x440)
(defconstant +intevt-dmte0+ #x640)
(defconstant +intevt-dmte1+ #x660)
(defconstant +intevt-dmte2+ #x680)
(defconstant +intevt-dmte3+ #x6A0)
(defconstant +intevt-dmae+  #x6C0)
(defconstant +intevt-eri+   #x700)
(defconstant +intevt-rxi+   #x720)
(defconstant +intevt-bri+   #x740)
(defconstant +intevt-txi+   #x760)

;;; ---------------------------------------------------------------------------
;;; 2. Helper macros for channel synchronization and password-protected writes
;;; ---------------------------------------------------------------------------

(defmacro dmac-sync-ch2-from-arr ()
  `(setq *dmac-sar2*    (aref *dmac-sar* 2)
         *dmac-dar2*    (aref *dmac-dar* 2)
         *dmac-dmatcr2* (aref *dmac-tcr* 2)
         *dmac-chcr2*   (aref *dmac-chcr* 2)))

(defmacro dmac-sync-ch2-to-arr ()
  `(setf (aref *dmac-sar* 2)  *dmac-sar2*
         (aref *dmac-dar* 2)  *dmac-dar2*
         (aref *dmac-tcr* 2)  *dmac-dmatcr2*
         (aref *dmac-chcr* 2) *dmac-chcr2*))

;;; ---------------------------------------------------------------------------
;;; 3. SH-4 P4 on-chip peripheral register map (0xFF000000..0xFFFFFFFF)
;;; ---------------------------------------------------------------------------

(defdevice p4 :size #x100000000)

;; CCN debug address-space IDs (passed through from src/isa/sh/mmu.lisp)
(defdevreg p4 basra #xFF00002C :var *ccn-basra* :keep #xFF)
(defdevreg p4 basrb #xFF000030 :var *ccn-basrb* :keep #xFF)

;; UBC (User Break Controller, 0xFF200000..0xFF200020)
(defdevreg p4 bara  #xFF200000 :var *ubc-bara*)
(defdevreg p4 bamra #xFF200004 :var *ubc-bamra* :keep #xFF)
(defdevreg p4 bbra  #xFF200008 :var *ubc-bbra*  :keep #xFFFF)
(defdevreg p4 barb  #xFF20000C :var *ubc-barb*)
(defdevreg p4 bamrb #xFF200010 :var *ubc-bamrb* :keep #xFF)
(defdevreg p4 bbrb  #xFF200014 :var *ubc-bbrb*  :keep #xFFFF)
(defdevreg p4 bdrb  #xFF200018 :var *ubc-bdrb*)
(defdevreg p4 bdmrb #xFF20001C :var *ubc-bdmrb*)
(defdevreg p4 brcr  #xFF200020 :var *ubc-brcr*  :keep #xFFFF)

;; BSC (Bus State Controller, 0xFF800000..0xFF800048) [SH4HW]
(defdevreg p4 bcr1   #xFF800000 :var *bsc-bcr1*  :reset #x00000000)
(defdevreg p4 bcr2   #xFF800004 :var *bsc-bcr2*  :reset #x3FFC :keep #xFFFF)
(defdevreg p4 wcr1   #xFF800008 :var *bsc-wcr1*  :reset #x77777777)
(defdevreg p4 wcr2   #xFF80000C :var *bsc-wcr2*  :reset #xFFFEEFFF)
(defdevreg p4 wcr3   #xFF800010 :var *bsc-wcr3*  :reset #x07777777)
(defdevreg p4 mcr    #xFF800014 :var *bsc-mcr*)
(defdevreg p4 pcr    #xFF800018 :var *bsc-pcr*   :keep #xFFFF)
;; Refresh timer regs require upper byte 0xA5 on 16-bit write [SH4HW]
(defdevreg p4 rtcsr  #xFF80001C :var *bsc-rtcsr* :access :ro
  :write ((when (= (ldb (byte 8 8) v) #xA5) (setq *bsc-rtcsr* (logand v #xFF)))))
(defdevreg p4 rtcnt  #xFF800020 :var *bsc-rtcnt* :access :ro
  :write ((when (= (ldb (byte 8 8) v) #xA5) (setq *bsc-rtcnt* (logand v #xFF)))))
(defdevreg p4 rtcor  #xFF800024 :var *bsc-rtcor* :access :ro
  :write ((when (= (ldb (byte 8 8) v) #xA5) (setq *bsc-rtcor* (logand v #xFF)))))
(defdevreg p4 rfcr   #xFF800028 :var *bsc-rfcr*  :access :ro :slot t
  :read (let ((r (logand (+ *bsc-rfcr* 1) #x3FF))) (declare (type u32 r)) (setq *bsc-rfcr* r) r)
  :read-acts t
  :write ((when (= (logand v #xFC00) #xA400) (setq *bsc-rfcr* (logand v #x3FF)))))
;; Dreamcast Port A GPIO: PDTRA bits [9:8] report video cable type (0=VGA, 2=RGB, 3=Composite) [KOS-PVR]
(defdevreg p4 pctra  #xFF80002C :var *bsc-pctra*)
(defdevreg p4 pdtra  #xFF800030 :var *bsc-pdtra* :keep #xFFFF
  :read (bsc-pdtra-read))
(defdevreg p4 pctrb  #xFF800040 :var *bsc-pctrb*)
(defdevreg p4 pdtrb  #xFF800044 :var *bsc-pdtrb* :keep #xFFFF)
(defdevreg p4 gpioic #xFF800048 :var *bsc-gpioic* :keep #xFFFF)

;; DMAC (Direct Memory Access Controller, channels 0..3 + DMAOR, 0xFFA00000..0xFFA00040) [SH4HW]
(defdevreg p4 sar (#xFFA00000 :count 4 :stride #x10) :place (aref *dmac-sar* i) :reset 0
  :write ((when (= i 2) (setq *dmac-sar2* v))))
(defdevreg p4 dar (#xFFA00004 :count 4 :stride #x10) :place (aref *dmac-dar* i) :reset 0
  :write ((when (= i 2) (setq *dmac-dar2* v))))
(defdevreg p4 dmatcr (#xFFA00008 :count 4 :stride #x10) :place (aref *dmac-tcr* i) :reset 0 :keep #x00FFFFFF
  :write ((when (= i 2) (setq *dmac-dmatcr2* (logand v #x00FFFFFF)))))
(defdevreg p4 chcr (#xFFA0000C :count 4 :stride #x10) :place (aref *dmac-chcr* i) :reset 0
  :write ((when (= i 2) (setq *dmac-chcr2* v))
          (dmac-chcr-written (wrap 8 i))))
(defdevreg p4 dmaor #xFFA00040 :var *dmac-dmaor* :keep #x8307
  :write ((dmac-dmaor-written)))

;; CPG (Clock Pulse Generator, 0xFFC00000..0xFFC00010) [SH4HW]
(defdevreg p4 frqcr  #xFFC00000 :var *cpg-frqcr*  :reset #x0E0A :keep #x0FFF)
(defdevreg p4 stbcr  #xFFC00004 :var *cpg-stbcr*  :keep #xFF)
(defdevreg p4 wtcnt  #xFFC00008 :var *cpg-wtcnt*  :access :ro
  :write ((when (= (ldb (byte 8 8) v) #x5A) (setq *cpg-wtcnt* (logand v #xFF)))))
(defdevreg p4 wtcsr  #xFFC0000C :var *cpg-wtcsr*  :access :ro
  :write ((when (= (ldb (byte 8 8) v) #xA5) (setq *cpg-wtcsr* (logand v #xFF)))))
(defdevreg p4 stbcr2 #xFFC00010 :var *cpg-stbcr2* :keep #xFF)

;; SH-4 On-Chip RTC (0xFFC80000..0xFFC8003C) [SH4HW]
(defdevreg p4 rtc-regs (#xFFC80000 :count 16 :stride 4) :var *sh4-rtc* :keep #xFFFF)

;; INTC (Interrupt Controller, 0xFFD00000..0xFFD0000C) [SH4HW]
(defdevreg p4 icr  #xFFD00000 :var *intc-icr*  :keep #xFFFF :write ((sh4-intc-update)))
(defdevreg p4 ipra #xFFD00004 :var *intc-ipra* :keep #xFFFF :write ((sh4-intc-update)))
(defdevreg p4 iprb #xFFD00008 :var *intc-iprb* :keep #xFFFF :write ((sh4-intc-update)))
(defdevreg p4 iprc #xFFD0000C :var *intc-iprc* :keep #xFFFF :write ((sh4-intc-update)))

;; TMU (Timer Unit channels 0..2, 0xFFD80000..0xFFD8002C) [SH4HW]
(defdevreg p4 tocr #xFFD80000 :var *tmu-tocr* :keep #xFF)
(defdevreg p4 tstr #xFFD80004 :var *tmu-tstr* :access :ro
  :write ((tmu-write-tstr old (logand v 7))))
(defdevreg p4 tcor (#xFFD80008 :count 3 :stride #xC) :var *tmu-cor* :reset #xFFFFFFFF)
(defdevreg p4 tcnt (#xFFD8000C :count 3 :stride #xC) :var *tmu-cnt* :reset #xFFFFFFFF
  :read (tmu-read-cnt (wrap 8 i)) :moves t
  :write ((setf (aref *tmu-start* i) *now*)
          (tmu-reschedule)))
(defdevreg p4 tcr (#xFFD80010 :count 3 :stride #xC) :var *tmu-cr* :access :ro :slot t
  :read (tmu-read-cr (wrap 8 i)) :moves t
  :write ((tmu-write-cr (wrap 8 i) (logand v #xFFFF))))
(defdevreg p4 tcpr2 #xFFD8002C :var *tmu-tcpr2*)

;; SCI1 (0xFFE00000..0xFFE0001C) [SH4HW]
(defdevreg p4 sci1-regs (#xFFE00000 :count 8 :stride 4) :var *sci1-regs* :keep #xFF)

;; SCIF (Serial Communication Interface with 16-byte FIFO, 0xFFE80000..0xFFE80024) [SH4HW]
(defdevreg p4 scif-smr  #xFFE80000 :var *scif-smr*  :keep #x007B)
(defdevreg p4 scif-brr  #xFFE80004 :var *scif-brr*  :reset #xFF :keep #xFF)
(defdevreg p4 scif-scr  #xFFE80008 :var *scif-scr*  :keep #x00FA :write ((sh4-intc-update)))
(defdevreg p4 scif-tx   #xFFE8000C :access :wo :keep 0 :write ((scif-tx-write (wrap 8 v))))
(defdevreg p4 scif-fsr  #xFFE80010 :var *scif-fsr*  :reset #x0060 :access :ro :slot t
  :read (scif-fsr-read)
  :write ((scif-fsr-write (logand v #xFFFF))))
(defdevreg p4 scif-rx   #xFFE80014 :access :ro :read (scif-rx-read) :read-acts t)
(defdevreg p4 scif-fcr  #xFFE80018 :var *scif-fcr*  :keep #x00FF :write ((scif-fcr-write (logand v #xFF))))
(defdevreg p4 scif-fdr  #xFFE8001C :access :ro :read (logand (the u32 *scif-rx-cnt*) #x1F))
(defdevreg p4 scif-sptr #xFFE80020 :var *scif-sptr* :reset #x0003 :keep #x00FF)
(defdevreg p4 scif-lsr  #xFFE80024 :var *scif-lsr*  :access :ro
  :write ((when (= (logand v 1) 0) (setq *scif-lsr* 0))))

(define-device-access p4 :read p4-word-read :write p4-word-write)

;;; ---------------------------------------------------------------------------
;;; 4. BSC GPIO (Dreamcast video cable strapping on PDTRA[9:8])
;;; ---------------------------------------------------------------------------

(defun bsc-pdtra-read ()
  "Return PDTRA with Dreamcast AV cable type on bits [9:8] (0=VGA, 2=RGB, 3=Composite) [KOS-PVR]."
  (let* ((cable (machine-model-value dreamcast :cable-type))
         ;; Preserve software-driven output bits; drive input cable pins on bits 9..8
         (base (logandc2 *bsc-pdtra* #x0300)))
    (declare (type u32 cable base))
    (logior base (ash (logand cable 3) 8))))

;;; ---------------------------------------------------------------------------
;;; 5. INTC Priority Arbiter (Holly IRL + TMU0..2 + DMAC0..3/DMAE + SCIF)
;;; ---------------------------------------------------------------------------

(defun sh4-intc-set-holly-irl (lvl)
  "Set Holly's asserted external IRL priority level (6, 4, 2, or 0) and re-arbitrate SH-4 INTC."
  (declare (type u8 lvl))
  (setq *holly-irl-level* lvl)
  (sh4-intc-update)
  nil)

(defun sh4-intc-update ()
  "Arbitrate all active SH-4 interrupts (Holly IRL, TMU0-2, DMAC0-3, SCIF) by priority into sh-irq/sh-ivec."
  (let ((best-lvl 0)
        (best-vec 0)
        (irl *holly-irl-level*))
    (declare (type u8 best-lvl irl) (type u32 best-vec))
    ;; 1. External IRL from Holly (ICR.IRLM=0 -> 15-level encoded IRL6/4/2; IRLM=1 -> IRL0..3)
    (when (> irl 0)
      (if (logbitp 7 *intc-icr*)
          ;; IRLM=1: independent IRL pins (map Holly 6/4/2 -> IRL1/2/3 levels 10/7/4) *(unverified: from [WASHDC])*
          (cond ((>= irl 6) (setq best-lvl 10 best-vec #x2A0))
                ((>= irl 4) (setq best-lvl 7  best-vec #x300))
                (t          (setq best-lvl 4  best-vec #x360)))
          ;; IRLM=0 (Dreamcast normal): level 6->0x320, level 4->0x360, level 2->0x3A0
          (setq best-lvl irl
                best-vec (wrap 32 (+ #x200 (* (- 15 (the u32 irl)) #x20))))))
    ;; 2. TMU0..2 underflow interrupts (TUNI0..2: UNF=bit 8, UNIE=bit 5, IPRA nibbles 15..4)
    (dotimes (ch 3)
      (let ((cr (aref *tmu-cr* ch)))
        (declare (type u32 cr))
        (when (and (logbitp 8 cr) (logbitp 5 cr))
          (let ((pri (ldb (byte 4 (- 12 (* ch 4))) *intc-ipra*)))
            (declare (type u8 pri))
            (when (> pri best-lvl)
              (setq best-lvl pri
                    best-vec (case ch (0 +intevt-tuni0+) (1 +intevt-tuni1+) (t +intevt-tuni2+))))))))
    ;; 3. DMAC transfer-end interrupts (DMTE0..3: CHCR.TE=bit 1 & CHCR.IE=bit 2, IPRC[11:8])
    (let ((dmac-pri (ldb (byte 4 8) *intc-iprc*)))
      (declare (type u8 dmac-pri))
      (when (> dmac-pri best-lvl)
        (let ((dvec 0))
          (declare (type u32 dvec))
          (dotimes (ch 4)
            (when (= dvec 0)
              (let ((c (aref *dmac-chcr* ch)))
                (declare (type u32 c))
                (when (and (logbitp 1 c) (logbitp 2 c))
                  (setq dvec (case ch
                               (0 +intevt-dmte0+) (1 +intevt-dmte1+)
                               (2 +intevt-dmte2+) (t +intevt-dmte3+)))))))
          (when (and (= dvec 0) (logbitp 2 *dmac-dmaor*))
            (setq dvec +intevt-dmae+))
          (when (/= dvec 0)
            (setq best-lvl dmac-pri best-vec dvec)))))
    ;; 4. SCIF interrupts (RXI: RIE=bit 6 & RDF/DR; TXI: TIE=bit 7 & TDFE; IPRC[7:4])
    (let ((scif-pri (ldb (byte 4 4) *intc-iprc*)))
      (declare (type u8 scif-pri))
      (when (> scif-pri best-lvl)
        (let ((fsr (scif-fsr-read)))
          (declare (type u32 fsr))
          (cond
            ((and (logbitp 6 *scif-scr*) (or (logbitp 1 fsr) (logbitp 0 fsr)))
             (setq best-lvl scif-pri best-vec +intevt-rxi+))
            ((and (logbitp 7 *scif-scr*) (logbitp 5 fsr))
             (setq best-lvl scif-pri best-vec +intevt-txi+))))))
    (setf (sh-irq *cpu*) best-lvl
          (sh-ivec *cpu*) best-vec))
  nil)

;;; ---------------------------------------------------------------------------
;;; 6. TMU (Timer Unit channels 0..2: prescaler, lazy countdown, UNF, reload, IRQ)
;;; ---------------------------------------------------------------------------

(defun tmu-prescale (ch)
  "CPU cycles per TMU tick for channel CH (Pphi = 50 MHz = CPU/4; TPSC 0..4 = Pphi/4..1024) [SH4HW]."
  (declare (type u8 ch))
  (case (logand (aref *tmu-cr* ch) 7)
    (0 16)
    (1 64)
    (2 256)
    (3 1024)
    (t 4096)))

(defun tmu-sync-ch (ch)
  "Advance running TMU channel CH to *NOW*, handling underflow, UNF flag, and TCOR auto-reload."
  (declare (type u8 ch))
  (when (logbitp ch *tmu-tstr*)
    (let* ((start (aref *tmu-start* ch))
           (pre (tmu-prescale ch))
           (delta (if (> *now* start) (- *now* start) 0))
           (ticks (floor delta pre)))
      (declare (type u64 start delta ticks) (type u32 pre))
      (when (> ticks 0)
        (let ((cnt (aref *tmu-cnt* ch))
              (cor (aref *tmu-cor* ch)))
          (declare (type u32 cnt cor))
          ;; Advance start timestamp by exact consumed ticks to keep fractional cycles
          (setf (aref *tmu-start* ch) (+ start (* ticks (the u64 pre))))
          (if (<= ticks (the u64 cnt))
              (setf (aref *tmu-cnt* ch) (wrap 32 (- cnt (wrap 32 ticks))))
              (let* ((rem (- ticks (the u64 cnt) 1))
                     (period (+ (the u64 cor) 1))
                     (after (wrap 32 (mod rem period))))
                (declare (type u64 rem period) (type u32 after))
                (setf (aref *tmu-cnt* ch) (wrap 32 (- cor after))
                      (aref *tmu-cr* ch)  (logior (aref *tmu-cr* ch) #x0100)) ; set UNF (bit 8)
                (when (logbitp 5 (aref *tmu-cr* ch))
                  (sh4-intc-update))))))))
  nil)

(defun tmu-reschedule ()
  "Schedule +EV-TMU+ for the earliest underflow among active TMU channels with UNIE enabled."
  (let ((soonest #xFFFFFFFFFFFFFFFF))
    (declare (type u64 soonest))
    (dotimes (ch 3)
      (when (and (logbitp ch *tmu-tstr*) (logbitp 5 (aref *tmu-cr* ch)))
        (let* ((pre (tmu-prescale ch))
               (cnt (aref *tmu-cnt* ch))
               (rem-ticks (+ (the u64 cnt) 1))
               (target (+ (aref *tmu-start* ch) (* rem-ticks (the u64 pre)))))
          (declare (type u32 pre cnt) (type u64 rem-ticks target))
          (when (< target soonest) (setq soonest target)))))
    (if (< soonest #xFFFFFFFFFFFFFFFF)
        (sched-at +ev-tmu+ (if (> soonest *now*) soonest (+ *now* 1)))
        (sched-cancel +ev-tmu+)))
  nil)

(defun tmu-event ()
  "Scheduled TMU underflow event handler: sync all running channels and reschedule."
  (dotimes (ch 3) (tmu-sync-ch (wrap 8 ch)))
  (tmu-reschedule)
  nil)

(defun tmu-read-cnt (ch)
  (declare (type u8 ch))
  (tmu-sync-ch ch)
  (aref *tmu-cnt* ch))

(defun tmu-read-cr (ch)
  (declare (type u8 ch))
  (tmu-sync-ch ch)
  (aref *tmu-cr* ch))

(defun tmu-write-cr (ch val)
  (declare (type u8 ch) (type u32 val))
  (tmu-sync-ch ch)
  ;; UNF (bit 8) can only be cleared by writing 0, never set by software [SH4HW]
  (let* ((old (aref *tmu-cr* ch))
         (unf (logand old val #x0100))
         (next (logior (logand val #x00FF) unf)))
    (declare (type u32 old unf next))
    (setf (aref *tmu-cr* ch) next)
    (tmu-reschedule)
    (sh4-intc-update))
  nil)

(defun tmu-write-tstr (old new)
  (declare (type u32 old new))
  (dotimes (ch 3)
    (let ((was (if (logbitp ch old) 1 0))
          (now (if (logbitp ch new) 1 0)))
      (declare (type u8 was now))
      (when (and (= was 1) (= now 0)) (tmu-sync-ch (wrap 8 ch)))
      (when (and (= was 0) (= now 1)) (setf (aref *tmu-start* ch) *now*))))
  (setq *tmu-tstr* new)
  (tmu-reschedule)
  nil)

;;; ---------------------------------------------------------------------------
;;; 7. DMAC (Channels 0..3: auto-request memory-to-memory + DDT mode)
;;; ---------------------------------------------------------------------------

(defun dmac-xfer-unit (ts)
  "Return transfer byte width for SH-4 CHCR.TS (0=8B, 1=1B, 2=2B, 3=4B, 4=32B) [SH4HW]."
  (declare (type u8 ts))
  (case ts (0 8) (1 1) (2 2) (3 4) (4 32) (t 4)))

(defun dmac-addr-delta (mode unit)
  "Signed address step for SM/DM mode (0=fixed, 1=+unit, 2=-unit)."
  (declare (type u8 mode) (type u32 unit))
  (case mode
    (1 (the s32 unit))
    (2 (- (the s32 unit)))
    (t 0)))

(defun dmac-run-channel (ch)
  "Execute an SH-4 DMAC channel CH transfer if DME=1, DE=1, TE=0, and auto-request RS."
  (declare (type u8 ch))
  (let* ((dmaor *dmac-dmaor*)
         (chcr (aref *dmac-chcr* ch))
         (rs (ldb (byte 4 8) chcr)))
    (declare (type u32 dmaor chcr) (type u8 rs))
    ;; Master enabled (DME=1), no NMIF/AE, channel enabled (DE=1), not already finished (TE=0)
    (when (and (logbitp 0 dmaor) (not (logbitp 1 dmaor)) (not (logbitp 2 dmaor))
               (logbitp 0 chcr) (not (logbitp 1 chcr)))
      ;; Auto-request memory-to-memory transfers (RS = 4..7); DDT external mode (RS = 2) waits for Holly
      (when (and (>= rs 4) (<= rs 7))
        (let* ((ts (ldb (byte 3 4) chcr))
               (unit (dmac-xfer-unit ts))
               (sm (ldb (byte 2 12) chcr))
               (dm (ldb (byte 2 14) chcr))
               (sstep (dmac-addr-delta sm unit))
               (dstep (dmac-addr-delta dm unit))
               (raw-cnt (logand (aref *dmac-tcr* ch) #x00FFFFFF))
               (cnt (if (= raw-cnt 0) #x01000000 raw-cnt))
               (sar (aref *dmac-sar* ch))
               (dar (aref *dmac-dar* ch)))
          (declare (type u8 ts sm dm) (type u32 unit raw-cnt cnt sar dar) (type s32 sstep dstep))
          (dotimes (n cnt)
            (case unit
              (1 (dc-write8 dar (dc-read8 sar)))
              (2 (dc-write16 dar (dc-read16 sar)))
              (4 (dc-write32 dar (dc-read32 sar)))
              (8 (dc-write32 dar (dc-read32 sar))
                 (dc-write32 (wrap 32 (+ dar 4)) (dc-read32 (wrap 32 (+ sar 4)))))
              (t (dotimes (w 8)
                   (let ((off (* w 4)))
                     (declare (type u32 off))
                     (dc-write32 (wrap 32 (+ dar off)) (dc-read32 (wrap 32 (+ sar off))))))))
            (setq sar (wrap 32 (+ (the s64 sar) (the s64 sstep)))
                  dar (wrap 32 (+ (the s64 dar) (the s64 dstep)))))
          (setf (aref *dmac-sar* ch) sar
                (aref *dmac-dar* ch) dar
                (aref *dmac-tcr* ch) 0
                (aref *dmac-chcr* ch) (logior chcr 2))  ; set TE (bit 1)
          (when (= ch 2) (dmac-sync-ch2-from-arr))
          (sh4-intc-update)))))
  nil)

(defun dmac-chcr-written (ch)
  (declare (type u8 ch))
  (dmac-run-channel ch)
  (sh4-intc-update)
  nil)

(defun dmac-dmaor-written ()
  (dotimes (ch 4) (dmac-run-channel (wrap 8 ch)))
  (sh4-intc-update)
  nil)

(defun dmac-complete-ch2 (len)
  "Called by Holly after a DDT Ch2 DMA burst of LEN bytes completes."
  (declare (type u32 len))
  (setq *dmac-sar2* (wrap 32 (+ *dmac-sar2* len))
        *dmac-chcr2* (logior *dmac-chcr2* 2)
        *dmac-dmatcr2* 0)
  (dmac-sync-ch2-to-arr)
  (sh4-intc-update)
  nil)

;;; ---------------------------------------------------------------------------
;;; 8. SCIF (16-byte RX FIFO, instant TX drain, status & IRQ flags)
;;; ---------------------------------------------------------------------------

(defun scif-rx-trigger ()
  "RX FIFO trigger threshold from SCFCR2.RTRG (bits 7..6): 1, 4, 8, or 14 bytes [SH4HW]."
  (case (ldb (byte 2 6) *scif-fcr*)
    (0 1) (1 4) (2 8) (t 14)))

(defun scif-rx-push (byte)
  "Inject one received byte into the SH-4 SCIF 16-byte RX FIFO."
  (declare (type u8 byte))
  (if (< *scif-rx-cnt* 16)
      (progn
        (setf (aref *scif-rx-fifo* *scif-rx-tail*) byte)
        (setq *scif-rx-tail* (logand (+ *scif-rx-tail* 1) 15)
              *scif-rx-cnt*  (+ *scif-rx-cnt* 1))
        (when (>= *scif-rx-cnt* (scif-rx-trigger))
          (setq *scif-fsr* (logior *scif-fsr* #x0002))) ; RDF (bit 1)
        (setq *scif-fsr* (logior *scif-fsr* #x0001))     ; DR (bit 0)
        (sh4-intc-update))
      (setq *scif-lsr* (logior *scif-lsr* 1)))           ; ORER overrun
  nil)

(defun scif-rx-read ()
  "Pop one byte from the SH-4 SCIF RX FIFO."
  (if (> *scif-rx-cnt* 0)
      (let ((b (aref *scif-rx-fifo* *scif-rx-head*)))
        (declare (type u8 b))
        (setq *scif-rx-head* (logand (+ *scif-rx-head* 1) 15)
              *scif-rx-cnt*  (- *scif-rx-cnt* 1))
        (when (< *scif-rx-cnt* (scif-rx-trigger))
          (setq *scif-fsr* (logandc2 *scif-fsr* #x0002)))
        (when (= *scif-rx-cnt* 0)
          (setq *scif-fsr* (logandc2 *scif-fsr* #x0001)))
        (sh4-intc-update)
        b)
      0))

(defun scif-tx-write (byte)
  "Transmit one byte through SCFTDR2 (loopback into RX FIFO when SCFCR2.LOOP=1)."
  (declare (type u8 byte))
  (setq *scif-bytes* (+ *scif-bytes* 1))
  (when (logbitp 0 *scif-fcr*)
    (scif-rx-push byte))
  (setq *scif-fsr* (logior *scif-fsr* #x0060))           ; TDFE | TEND remain asserted
  (sh4-intc-update)
  nil)

(defun scif-fsr-read ()
  (logior *scif-fsr* #x0060))

(defun scif-fsr-write (val)
  (declare (type u32 val))
  ;; Clear status bits written as 0; TX FIFO is always ready (TDFE=bit5, TEND=bit6)
  (setq *scif-fsr* (logior (logand *scif-fsr* val) #x0060))
  (when (>= *scif-rx-cnt* (scif-rx-trigger))
    (setq *scif-fsr* (logior *scif-fsr* #x0002)))
  (sh4-intc-update)
  nil)

(defun scif-fcr-write (val)
  (declare (type u32 val))
  (when (logbitp 1 val) ; RFRST: reset RX FIFO
    (setq *scif-rx-head* 0 *scif-rx-tail* 0 *scif-rx-cnt* 0
          *scif-fsr* (logandc2 *scif-fsr* #x0003)))
  (when (logbitp 2 val) ; TFRST: reset TX FIFO
    (setq *scif-fsr* (logior *scif-fsr* #x0060)))
  (sh4-intc-update)
  nil)

;;; ---------------------------------------------------------------------------
;;; 9. Reset and P4 Bus Entry Points
;;; ---------------------------------------------------------------------------

(defun sh4io-reset ()
  "Cold-reset all SH-4 on-chip P4 peripherals."
  (p4-registers-reset)
  (dotimes (ch 3) (setf (aref *tmu-start* ch) 0))
  (dotimes (ch 4)
    (setf (aref *dmac-sar* ch) 0
          (aref *dmac-dar* ch) 0
          (aref *dmac-tcr* ch) 0
          (aref *dmac-chcr* ch) 0))
  (dotimes (i 16) (setf (aref *scif-rx-fifo* i) 0))
  (setq *dmac-sar2* 0 *dmac-dar2* 0 *dmac-dmatcr2* 0 *dmac-chcr2* 0
        *scif-rx-head* 0 *scif-rx-tail* 0 *scif-rx-cnt* 0
        *holly-irl-level* 0 *sh4-int-pend* 0 *dmac-irq-pend* 0)
  (sched-cancel +ev-tmu+)
  (sh4-intc-update)
  nil)

(defun p4-periph-read (a)
  (declare (type u32 a))
  (cond
    ;; SDMR2 / SDMR3 SDRAM mode register windows (write-only; reads return 0)
    ((and (>= a #xFF900000) (< a #xFF980000)) 0)
    ((= (logand a 3) 0) (p4-word-read a))
    (t 0)))

(defun p4-periph-write (a v)
  (declare (type u32 a v))
  (cond
    ;; SDMR2 / SDMR3 SDRAM mode register writes (address encodes mode bits)
    ((and (>= a #xFF900000) (< a #xFF980000)) nil)
    ((= (logand a 3) 0) (p4-word-write a v)))
  nil)
