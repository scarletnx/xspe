;;;; massbus.lisp - DEC RH11 / RH70 / RH780 MASSBUS adapter (MBA): 22 registers, 8-unit bus, 22-bit DMA, AS IRQ.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [SIMH] (PDP11/pdp11_rp.c, PDP11/pdp11_tu.c, VAX/vax780_mba.c), [RH11] *(unverified)*,
;;;; [RH70] *(unverified)*, and [RH780] *(unverified)*:
;;;;   * PDP-11 RH11 / RH70 16-bit register window (64 bytes, 2-byte stride):
;;;;       00h CS1   02h WC    04h BA    06h DA    08h CS2   0Ah DS    0Ch ER1   0Eh AS
;;;;       10h LA    12h DB    14h MR    16h DT    18h SN    1Ah OF    1Ch DC    1Eh CC
;;;;       20h ER2   22h ER3   24h EC1   26h EC2   28h BAE   2Ah CS3
;;;;   * CS1 bits: GO(0), F1..F5(5:1), IE(6), RDY(7), A16..A17(9:8), PSEL(10), DVA(11), MCPE(13), TRE(14), SC(15).
;;;;   * CS2 bits: UNIT(2:0), BAI(3), PAT(4), CLR(5), IR(6), OR(7), MDPE(8), MXF(9), PGE(10),
;;;;               NEM(11), NED(12), PE(13), WCE(14), DLT(15).
;;;;   * DS bits (per-unit): OM(0), VV(6), DRY(7), DPR(8), PG(9), LBT(10), WRL(11), MOL(12), PIP(13), ERR(14), ATA(15).
;;;;   * RH780 VAX MBA 32-bit register window (4 KiB):
;;;;       000h CSR  004h CR   008h SR   00Ch VAR  010h BCR  014h DR   018h SMR  01Ch CMD
;;;;       800h..BFCh MAP[0..255] (bit 31 valid, bits 20:0 PFN -> 512-byte page scatter-gather DMA).

(in-package :dev.bus.massbus)

(defconstant +mba-rh11+ 0)
(defconstant +mba-rh70+ 1)
(defconstant +mba-rh780+ 2)
(defconstant +mba-units+ 8)

;; CS1 bits
(defconstant +cs1-go+   #x0001)
(defconstant +cs1-ie+   #x0040)
(defconstant +cs1-rdy+  #x0080)
(defconstant +cs1-dva+  #x0800)
(defconstant +cs1-tre+  #x4000)
(defconstant +cs1-sc+   #x8000)

;; CS2 bits
(defconstant +cs2-unit+ #x0007)
(defconstant +cs2-bai+  #x0008)
(defconstant +cs2-clr+  #x0020)
(defconstant +cs2-ir+   #x0040)
(defconstant +cs2-ned+  #x1000)
(defconstant +cs2-errs+ #xFF00)

;; DS bits
(defconstant +ds-vv+    #x0040)
(defconstant +ds-dry+   #x0080)
(defconstant +ds-dpr+   #x0100)
(defconstant +ds-mol+   #x1000)
(defconstant +ds-err+   #x4000)
(defconstant +ds-ata+   #x8000)

(defconstant +rf-bad-unit+ 0)

(defstruct (massbus (:include dev) (:conc-name massbus-))
  (variant +mba-rh70+ :type u32)
  ;; Controller registers
  (cs1 #x0880 :type u16)                        ; DVA=1, RDY=1 at reset
  (wc 0 :type u16)
  (ba 0 :type u16)
  (cs2 #x0040 :type u16)                        ; IR=1 at reset
  (db 0 :type u16)
  (bae 0 :type u16)
  (cs3 0 :type u16)
  ;; Pending command state for drive consumers
  (cmd-pending 0 :type u8)
  (cmd-unit 0 :type u8)
  (cmd-func 0 :type u8)
  ;; 8-unit drive bus register arrays
  (present (make-array 8 :element-type 'u8 :initial-element 0) :type (simple-array u8 (8)))
  (da (make-array 8 :element-type 'u16 :initial-element 0) :type (simple-array u16 (8)))
  (ds (make-array 8 :element-type 'u16 :initial-element 0) :type (simple-array u16 (8)))
  (er1 (make-array 8 :element-type 'u16 :initial-element 0) :type (simple-array u16 (8)))
  (er2 (make-array 8 :element-type 'u16 :initial-element 0) :type (simple-array u16 (8)))
  (er3 (make-array 8 :element-type 'u16 :initial-element 0) :type (simple-array u16 (8)))
  (la (make-array 8 :element-type 'u16 :initial-element 0) :type (simple-array u16 (8)))
  (mr (make-array 8 :element-type 'u16 :initial-element 0) :type (simple-array u16 (8)))
  (dt (make-array 8 :element-type 'u16 :initial-element 0) :type (simple-array u16 (8)))
  (sn (make-array 8 :element-type 'u16 :initial-element 0) :type (simple-array u16 (8)))
  (of (make-array 8 :element-type 'u16 :initial-element 0) :type (simple-array u16 (8)))
  (dc (make-array 8 :element-type 'u16 :initial-element 0) :type (simple-array u16 (8)))
  (cc (make-array 8 :element-type 'u16 :initial-element 0) :type (simple-array u16 (8)))
  (ec1 (make-array 8 :element-type 'u16 :initial-element 0) :type (simple-array u16 (8)))
  (ec2 (make-array 8 :element-type 'u16 :initial-element 0) :type (simple-array u16 (8)))
  ;; RH780 VAX MBA 32-bit registers + 256-entry scatter-gather map
  (rh-csr #x00000020 :type u32)                 ; Nexus type 20h = MBA
  (rh-cr 0 :type u32)
  (rh-sr 0 :type u32)
  (rh-var 0 :type u32)
  (rh-bcr 0 :type u32)
  (rh-dr 0 :type u32)
  (rh-smr 0 :type u32)
  (rh-cmd 0 :type u32)
  (rh-map (make-array 256 :element-type 'u32 :initial-element 0) :type (simple-array u32 (256)))
  (ticks 0 :type u64))

(defun massbus-selected-unit (m)
  (declare (type massbus m))
  (logand (massbus-cs2 m) +cs2-unit+))

(defun massbus-drive-present-p (m unit)
  (declare (type massbus m) (type u32 unit))
  (and (< unit +mba-units+) (/= (aref (massbus-present m) unit) 0)))

(defun massbus-as-mask (m)
  "Compute 8-bit Attention Summary mask from per-unit DS.ATA bits."
  (declare (type massbus m))
  (let ((mask 0))
    (declare (type u16 mask))
    (dotimes (u +mba-units+)
      (when (and (/= (aref (massbus-present m) u) 0)
                 (/= (logand (aref (massbus-ds m) u) +ds-ata+) 0))
        (setq mask (wrap 16 (logior mask (ash 1 u))))))
    mask))

(defun massbus-refresh (m)
  "Recompute CS1.TRE, CS1.SC, CS1.DVA, RH780 SR.ATTN, and DEV-IRQ."
  (declare (type massbus m))
  (let* ((u (massbus-selected-unit m))
         (as (massbus-as-mask m))
         (tre (if (or (/= (logand (massbus-cs2 m) +cs2-errs+) 0)
                      (/= (logand (massbus-cs1 m) +cs1-tre+) 0))
                  +cs1-tre+ 0))
         (sc (if (or (/= tre 0) (/= as 0)) +cs1-sc+ 0))
         (dva (if (massbus-drive-present-p m u) +cs1-dva+ 0))
         (cs1 (logand (massbus-cs1 m) (logxor #xFFFF (logior +cs1-sc+ +cs1-tre+ +cs1-dva+)))))
    (declare (type u32 u) (type u16 as tre sc dva cs1))
    (setq cs1 (wrap 16 (logior cs1 sc tre dva)))
    (setf (massbus-cs1 m) cs1)
    ;; Reflect attention in RH780 SR bit 16
    (if (/= as 0)
        (setf (massbus-rh-sr m) (logior (massbus-rh-sr m) #x00010000))
        (setf (massbus-rh-sr m) (logand (massbus-rh-sr m) (wrap 32 (lognot #x00010000)))))
    ;; IRQ asserted when IE=1 and (RDY=1 or SC=1), or RH780 CR.IE=1 and SR attention/done
    (let ((rh-irq (and (= (massbus-variant m) +mba-rh780+)
                       (logbitp 2 (massbus-rh-cr m))
                       (/= (logand (massbus-rh-sr m) #x00010001) 0)))
          (pdp-irq (and (/= (logand cs1 +cs1-ie+) 0)
                        (or (/= (logand cs1 +cs1-rdy+) 0)
                            (/= (logand cs1 +cs1-sc+) 0)))))
      (setf (dev-irq m) (if (or pdp-irq rh-irq) 1 0))))
  nil)

(defun massbus-set-variant (m variant)
  (declare (type massbus m) (type u32 variant))
  (when (<= variant +mba-rh780+)
    (setf (massbus-variant m) variant)
    (massbus-refresh m))
  nil)

(defun massbus-attach-drive (m unit dtype serial)
  "Attach a drive of type DTYPE and serial SERIAL to MASSBUS slot UNIT (0..7)."
  (declare (type massbus m) (type u32 unit) (type u16 dtype serial))
  (if (< unit +mba-units+)
      (progn
        (setf (aref (massbus-present m) unit) 1
              (aref (massbus-dt m) unit) dtype
              (aref (massbus-sn m) unit) serial
              (aref (massbus-ds m) unit) (logior +ds-dpr+ +ds-mol+ +ds-dry+ +ds-vv+)
              (aref (massbus-er1 m) unit) 0
              (aref (massbus-er2 m) unit) 0
              (aref (massbus-er3 m) unit) 0)
        (massbus-refresh m))
      (dev-refuse m +rf-bad-unit+ "massbus: invalid drive unit " (udec unit)))
  nil)

(defun massbus-detach-drive (m unit)
  (declare (type massbus m) (type u32 unit))
  (when (< unit +mba-units+)
    (setf (aref (massbus-present m) unit) 0
          (aref (massbus-ds m) unit) 0)
    (massbus-refresh m))
  nil)

(defun massbus-set-attention (m unit)
  "Raise attention (DS.ATA) on drive UNIT (0..7) and update AS/IRQ."
  (declare (type massbus m) (type u32 unit))
  (when (massbus-drive-present-p m unit)
    (setf (aref (massbus-ds m) unit) (logior (aref (massbus-ds m) unit) +ds-ata+))
    (massbus-refresh m))
  nil)

(defun massbus-clear-attention (m unit)
  (declare (type massbus m) (type u32 unit))
  (when (< unit +mba-units+)
    (setf (aref (massbus-ds m) unit) (logand (aref (massbus-ds m) unit) (logxor #xFFFF +ds-ata+)))
    (massbus-refresh m))
  nil)

(defun massbus-pending-cmd (m)
  "If a drive command is pending, return (1 + func<<1 + unit<<6), else 0."
  (declare (type massbus m))
  (if (= (massbus-cmd-pending m) 0)
      0
      (logior 1 (ash (massbus-cmd-func m) 1) (ash (massbus-cmd-unit m) 6))))

(defun massbus-complete-cmd (m unit err-bits set-ata)
  "Finish active drive command on UNIT; latch optional ER1 bits and ATA, set CS1.RDY."
  (declare (type massbus m) (type u32 unit set-ata) (type u16 err-bits))
  (when (< unit +mba-units+)
    (when (/= err-bits 0)
      (setf (aref (massbus-er1 m) unit) (logior (aref (massbus-er1 m) unit) err-bits)
            (aref (massbus-ds m) unit) (logior (aref (massbus-ds m) unit) +ds-err+)
            (massbus-cs1 m) (logior (massbus-cs1 m) +cs1-tre+)))
    (when (/= set-ata 0)
      (setf (aref (massbus-ds m) unit) (logior (aref (massbus-ds m) unit) +ds-ata+)))
    (setf (aref (massbus-ds m) unit) (logior (aref (massbus-ds m) unit) +ds-dry+)))
  (setf (massbus-cmd-pending m) 0
        (massbus-cs1 m) (logior (logand (massbus-cs1 m) (logxor #xFFFF +cs1-go+)) +cs1-rdy+))
  (massbus-refresh m)
  nil)

;;; ---- 22-bit DMA engine & RH780 scatter-gather translation ---------------------------------

(defun massbus-dma-addr (m)
  "Current 22-bit physical bus address from BAE[5:0], CS1[9:8], and BA[15:1]."
  (declare (type massbus m))
  (let ((lo (logand (massbus-ba m) #xFFFE))
        (hi (if (= (massbus-variant m) +mba-rh11+)
                (ldb (byte 2 8) (massbus-cs1 m))
                (logand (massbus-bae m) #x3F))))
    (declare (type u32 lo hi))
    (logior lo (ash hi 16))))

(defun massbus-rh780-translate (m virt-addr)
  "Translate RH780 MBA DMA virtual byte address via 256-entry map -> 64-bit PA, or #xFFFFFFFFFFFFFFFF."
  (declare (type massbus m) (type u32 virt-addr))
  (let ((idx (ldb (byte 8 9) virt-addr))
        (off (logand virt-addr #x1FF)))
    (declare (type u32 idx off))
    (let ((entry (aref (massbus-rh-map m) idx)))
      (declare (type u32 entry))
      (if (logbitp 31 entry)
          (wrap 64 (logior (ash (logand entry #x1FFFFF) 9) off))
          #xFFFFFFFFFFFFFFFF))))

(defun massbus-dma-read16 (m)
  "Read 16-bit word from current MASSBUS DMA address."
  (declare (type massbus m))
  (let ((pa (if (= (massbus-variant m) +mba-rh780+)
                (massbus-rh780-translate m (massbus-rh-var m))
                (massbus-dma-addr m))))
    (declare (type u64 pa))
    (if (= pa #xFFFFFFFFFFFFFFFF)
        0
        (wrap 16 (logior (dev-dma-read8 pa) (ash (dev-dma-read8 (+ pa 1)) 8))))))

(defun massbus-dma-write16 (m v)
  "Write 16-bit word V to current MASSBUS DMA address."
  (declare (type massbus m) (type u16 v))
  (let ((pa (if (= (massbus-variant m) +mba-rh780+)
                (massbus-rh780-translate m (massbus-rh-var m))
                (massbus-dma-addr m))))
    (declare (type u64 pa))
    (unless (= pa #xFFFFFFFFFFFFFFFF)
      (dev-dma-write8 pa (wrap 8 (logand v #xFF)))
      (dev-dma-write8 (+ pa 1) (wrap 8 (ldb (byte 8 8) v)))))
  nil)

(defun massbus-dma-step (m)
  "Advance 16-bit word transfer counters (WC, BA/BAE or RH780 VAR/BCR) -> 1 if more words remain, 0 when done."
  (declare (type massbus m))
  (if (= (massbus-variant m) +mba-rh780+)
      (let ((bcr (wrap 16 (+ (logand (massbus-rh-bcr m) #xFFFF) 2))))
        (declare (type u16 bcr))
        (setf (massbus-rh-var m) (wrap 32 (+ (massbus-rh-var m) 2))
              (massbus-rh-bcr m) (logior (logand (massbus-rh-bcr m) #xFFFF0000) bcr))
        (if (= bcr 0) 0 1))
      (let ((wc (wrap 16 (+ (massbus-wc m) 1))))
        (declare (type u16 wc))
        (setf (massbus-wc m) wc)
        (when (= (logand (massbus-cs2 m) +cs2-bai+) 0)
          (let ((next (wrap 32 (+ (massbus-dma-addr m) 2))))
            (declare (type u32 next))
            (setf (massbus-ba m) (wrap 16 (logand next #xFFFE))
                  (massbus-bae m) (wrap 16 (ldb (byte 6 16) next))
                  (massbus-cs1 m) (wrap 16 (logior (logand (massbus-cs1 m) #xFCFF)
                                                   (ash (ldb (byte 2 16) next) 8))))))
        (if (= wc 0) 0 1))))

;;; ---- PDP-11 RH11 / RH70 register actions --------------------------------------------------

(defun massbus-controller-clear (m)
  (declare (type massbus m))
  (setf (massbus-cs1 m) (logior +cs1-rdy+ +cs1-dva+)
        (massbus-wc m) 0
        (massbus-ba m) 0
        (massbus-cs2 m) +cs2-ir+
        (massbus-db m) 0
        (massbus-bae m) 0
        (massbus-cs3 m) 0
        (massbus-cmd-pending m) 0)
  (dotimes (u +mba-units+)
    (when (/= (aref (massbus-present m) u) 0)
      (setf (aref (massbus-ds m) u) (logior +ds-dpr+ +ds-mol+ +ds-dry+ +ds-vv+)
            (aref (massbus-er1 m) u) 0
            (aref (massbus-er2 m) u) 0
            (aref (massbus-er3 m) u) 0)))
  (massbus-refresh m)
  nil)

(defun massbus-cs1-write (m written)
  (declare (type massbus m) (type u16 written))
  ;; TRE bit (14) cleared when written 1
  (when (/= (logand written +cs1-tre+) 0)
    (setf (massbus-cs1 m) (logand (massbus-cs1 m) (logxor #xFFFF +cs1-tre+))
          (massbus-cs2 m) (logand (massbus-cs2 m) (logxor #xFFFF +cs2-errs+))))
  ;; Mirror CS1[9:8] into BAE[1:0]
  (setf (massbus-bae m) (wrap 16 (logior (logand (massbus-bae m) #x3C)
                                         (ldb (byte 2 8) (massbus-cs1 m)))))
  ;; GO bit launches function on selected unit
  (when (/= (logand written +cs1-go+) 0)
    (let ((u (massbus-selected-unit m))
          (fn (ldb (byte 5 1) (massbus-cs1 m))))
      (declare (type u32 u fn))
      (if (not (massbus-drive-present-p m u))
          (setf (massbus-cs2 m) (logior (massbus-cs2 m) +cs2-ned+)
                (massbus-cs1 m) (logior (massbus-cs1 m) +cs1-tre+ +cs1-rdy+))
          (progn
            ;; Function 04h (Drive Clear) completes synchronously
            (cond
              ((= fn #x04)
               (setf (aref (massbus-er1 m) u) 0
                     (aref (massbus-er2 m) u) 0
                     (aref (massbus-er3 m) u) 0
                     (aref (massbus-ds m) u) (logand (aref (massbus-ds m) u) (logxor #xFFFF (logior +ds-err+ +ds-ata+)))
                     (massbus-cs1 m) (logior (logand (massbus-cs1 m) (logxor #xFFFF +cs1-go+)) +cs1-rdy+)))
              ((= fn #x08) ; Read-in Preset / Ack
               (setf (aref (massbus-ds m) u) (logior (aref (massbus-ds m) u) +ds-vv+ +ds-dry+)
                     (aref (massbus-da m) u) 0
                     (aref (massbus-dc m) u) 0
                     (massbus-cs1 m) (logior (logand (massbus-cs1 m) (logxor #xFFFF +cs1-go+)) +cs1-rdy+)))
              (t
               ;; Queue command for attached disk/tape drive model
               (setf (massbus-cmd-pending m) 1
                     (massbus-cmd-unit m) (wrap 8 u)
                     (massbus-cmd-func m) (wrap 8 fn)
                     (aref (massbus-ds m) u) (logand (aref (massbus-ds m) u) (logxor #xFFFF +ds-dry+))
                     (massbus-cs1 m) (logand (massbus-cs1 m) (logxor #xFFFF +cs1-rdy+)))))))))
  (massbus-refresh m)
  nil)

(defun massbus-cs2-write (m written)
  (declare (type massbus m) (type u16 written))
  (if (/= (logand written +cs2-clr+) 0)
      (massbus-controller-clear m)
      (let ((u (massbus-selected-unit m)))
        (declare (type u32 u))
        (if (massbus-drive-present-p m u)
            (setf (massbus-cs2 m) (logand (massbus-cs2 m) (logxor #xFFFF +cs2-ned+)))
            (setf (massbus-cs2 m) (logior (massbus-cs2 m) +cs2-ned+)))
        (massbus-refresh m)))
  nil)

(defun massbus-as-write (m written)
  (declare (type massbus m) (type u16 written))
  (dotimes (u +mba-units+)
    (when (logbitp u written)
      (setf (aref (massbus-ds m) u) (logand (aref (massbus-ds m) u) (logxor #xFFFF +ds-ata+)))))
  (massbus-refresh m)
  nil)

(defun massbus-unit-read (m arr)
  (declare (type massbus m) (type (simple-array u16 (8)) arr))
  (let ((u (massbus-selected-unit m)))
    (declare (type u32 u))
    (if (massbus-drive-present-p m u) (aref arr u) 0)))

(defun massbus-unit-write (m arr v mask)
  (declare (type massbus m) (type (simple-array u16 (8)) arr) (type u16 v mask))
  (let ((u (massbus-selected-unit m)))
    (declare (type u32 u))
    (when (massbus-drive-present-p m u)
      (setf (aref arr u) (wrap 16 (dev-merge (aref arr u) v mask)))))
  nil)

(defdevice massbus :size 64 :width 16 :order :le :lanes t :state (massbus m :declared t) :rest 0)

(defdevreg massbus cs1 #x00 :reset #x0880
  :fields ((go 0 1) (func 1 5) (ie 6 1) (rdy 7 1 :ro) (a16 8 2) (psel 10 1)
           (dva 11 1 :ro) (mcpe 13 1 :ro) (tre 14 1 :ro) (sc 15 1 :ro))
  :write ((massbus-cs1-write m written)))
(defdevreg massbus wc  #x02)
(defdevreg massbus ba  #x04 :keep #xFFFE)
(defdevreg massbus da  #x06 :keep 0
  :read (massbus-unit-read m (massbus-da m))
  :write ((massbus-unit-write m (massbus-da m) v mask)))
(defdevreg massbus cs2 #x08 :reset #x0040
  :fields ((unit 0 3) (bai 3 1) (pat 4 1) (ir 6 1 :ro) (or-bit 7 1 :ro) (errs 8 8 :ro))
  :write ((massbus-cs2-write m written)))
(defdevreg massbus ds  #x0A :access :ro :read (massbus-unit-read m (massbus-ds m)))
(defdevreg massbus er1 #x0C :keep 0
  :read (massbus-unit-read m (massbus-er1 m))
  :write ((massbus-unit-write m (massbus-er1 m) v mask)))
(defdevreg massbus as  #x0E :keep 0
  :read (massbus-as-mask m)
  :write ((massbus-as-write m written)))
(defdevreg massbus la  #x10 :access :ro :read (massbus-unit-read m (massbus-la m)))
(defdevreg massbus db  #x12)
(defdevreg massbus mr  #x14 :keep 0
  :read (massbus-unit-read m (massbus-mr m))
  :write ((massbus-unit-write m (massbus-mr m) v mask)))
(defdevreg massbus dt  #x16 :access :ro :read (massbus-unit-read m (massbus-dt m)))
(defdevreg massbus sn  #x18 :access :ro :read (massbus-unit-read m (massbus-sn m)))
(defdevreg massbus of  #x1A :keep 0
  :read (massbus-unit-read m (massbus-of m))
  :write ((massbus-unit-write m (massbus-of m) v mask)))
(defdevreg massbus dc  #x1C :keep 0
  :read (massbus-unit-read m (massbus-dc m))
  :write ((massbus-unit-write m (massbus-dc m) v mask)))
(defdevreg massbus cc  #x1E :access :ro :read (massbus-unit-read m (massbus-cc m)))
(defdevreg massbus er2 #x20 :keep 0
  :read (massbus-unit-read m (massbus-er2 m))
  :write ((massbus-unit-write m (massbus-er2 m) v mask)))
(defdevreg massbus er3 #x22 :keep 0
  :read (massbus-unit-read m (massbus-er3 m))
  :write ((massbus-unit-write m (massbus-er3 m) v mask)))
(defdevreg massbus ec1 #x24 :access :ro :read (massbus-unit-read m (massbus-ec1 m)))
(defdevreg massbus ec2 #x26 :access :ro :read (massbus-unit-read m (massbus-ec2 m)))
(defdevreg massbus bae #x28 :keep #x003F
  :write ((setf (massbus-cs1 m) (wrap 16 (logior (logand (massbus-cs1 m) #xFCFF)
                                                 (ash (logand (massbus-bae m) 3) 8))))))
(defdevreg massbus cs3 #x2A :keep #x007F)

(define-device-access massbus)

;;; ---- RH780 VAX MBA 32-bit register window -------------------------------------------------

(defdevice massbus-rh780 :size #x1000 :width 32 :order :le :lanes t :state (massbus m :declared t) :rest 0)

(defdevreg massbus-rh780 rh-csr #x000 :place (massbus-rh-csr m) :reset #x00000020
  :fields ((cfg 0 24 :ro) (err 24 8 :w1c)))
(defdevreg massbus-rh780 rh-cr  #x004 :place (massbus-rh-cr m) :keep #x0000000F
  :write ((when (logbitp 0 written)
            (setf (massbus-rh-sr m) 0 (massbus-rh-cr m) (logand (massbus-rh-cr m) (wrap 32 (lognot 1)))))
          (massbus-refresh m)))
(defdevreg massbus-rh780 rh-sr  #x008 :place (massbus-rh-sr m) :fields ((sts 0 32 :w1c))
  :write ((massbus-refresh m)))
(defdevreg massbus-rh780 rh-var #x00C :place (massbus-rh-var m) :keep #x0001FFFF)
(defdevreg massbus-rh780 rh-bcr #x010 :place (massbus-rh-bcr m) :keep #x0000FFFF)
(defdevreg massbus-rh780 rh-dr  #x014 :place (massbus-rh-dr m))
(defdevreg massbus-rh780 rh-smr #x018 :place (massbus-rh-smr m))
(defdevreg massbus-rh780 rh-cmd #x01C :place (massbus-rh-cmd m))
(defdevreg massbus-rh780 rh-map (#x800 :count 256 :stride 4) :place (aref (massbus-rh-map m) i)
  :keep #x801FFFFF)

(define-device-access massbus-rh780 :read massbus-rh780-read :write massbus-rh780-write
  :reset massbus-rh780-registers-reset)

;;; ---- Reset, tick, and IRQ predicate -------------------------------------------------------

(defun massbus-reset (m)
  (declare (type massbus m))
  (dev-reset m)
  (massbus-registers-reset m)
  (massbus-rh780-registers-reset m)
  (setf (massbus-cmd-pending m) 0
        (massbus-cmd-unit m) 0
        (massbus-cmd-func m) 0
        (massbus-ticks m) 0)
  (dotimes (u +mba-units+)
    (setf (aref (massbus-da m) u) 0
          (aref (massbus-er1 m) u) 0
          (aref (massbus-er2 m) u) 0
          (aref (massbus-er3 m) u) 0
          (aref (massbus-la m) u) 0
          (aref (massbus-mr m) u) 0
          (aref (massbus-of m) u) 0
          (aref (massbus-dc m) u) 0
          (aref (massbus-cc m) u) 0
          (aref (massbus-ec1 m) u) 0
          (aref (massbus-ec2 m) u) 0)
    (when (/= (aref (massbus-present m) u) 0)
      (setf (aref (massbus-ds m) u) (logior +ds-dpr+ +ds-mol+ +ds-dry+ +ds-vv+))))
  (massbus-refresh m)
  nil)

(defun massbus-tick (m cycles)
  (declare (type massbus m) (type u32 cycles))
  (setf (massbus-ticks m) (wrap 64 (+ (massbus-ticks m) cycles)))
  nil)

(defun massbus-irq-p (m)
  (declare (type massbus m))
  (/= (dev-irq m) 0))
