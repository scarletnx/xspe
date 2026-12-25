;;;; mscp.lisp - DEC MSCP / UDA50 / RQDX1-3 / KDA50 / KDB50 / RUX50 disk controller.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [DEC-MSCP] (AA-L619A-TK), [DEC-UDA50] (EK-UDA50-UG), and [SIMH]
;;;; (PDP11/pdp11_rq.c):
;;;;   - UQSSP 2-register port: IP (+00) and SA (+02).
;;;;   - 4-step initialization handshake (S1-S4) establishing command/response
;;;;     descriptor rings, interrupt enable, vector, and 22-bit/32-bit DMA base.
;;;;   - MSCP opcodes: ABORT (01h), GTCMD (02h), GUS (03h), SCC (04h),
;;;;     AVA (08h), ONL (09h), SUC (0Ah), ACCESS (10h), ERASE (12h),
;;;;     FLUSH (13h), COMPARE (20h), READ (21h), WRITE (22h).
;;;;   - Drive geometries: RA60/70/80/81/82/90/92, RD51-54, RX33/50, RC25.
;;;;   - Controller models: UDA50, RQDX1-3, KDA50, KDB50, RUX50 *(unverified)*
;;;;     model ID encodings cross-checked against [SIMH].

(in-package :dev.storage.mscp)

(defconstant +mscp-units+ 4)

;; Controller types
(defconstant +mscp-ctlr-uda50+ 0)
(defconstant +mscp-ctlr-rqdx1+ 1)
(defconstant +mscp-ctlr-rqdx3+ 2)
(defconstant +mscp-ctlr-kda50+ 3)
(defconstant +mscp-ctlr-kdb50+ 4)
(defconstant +mscp-ctlr-rux50+ 5)

;; Drive types
(defconstant +mscp-ra60+ 0)
(defconstant +mscp-ra70+ 1)
(defconstant +mscp-ra80+ 2)
(defconstant +mscp-ra81+ 3)
(defconstant +mscp-ra82+ 4)
(defconstant +mscp-ra90+ 5)
(defconstant +mscp-ra92+ 6)
(defconstant +mscp-rd51+ 7)
(defconstant +mscp-rd52+ 8)
(defconstant +mscp-rd53+ 9)
(defconstant +mscp-rd54+ 10)
(defconstant +mscp-rx33+ 11)
(defconstant +mscp-rx50+ 12)
(defconstant +mscp-rc25+ 13)

;; Initialization states
(defconstant +st-s1+ 1)
(defconstant +st-s2+ 2)
(defconstant +st-s3+ 3)
(defconstant +st-s4+ 4)
(defconstant +st-up+ 5)

;; SA bits ([DEC-UDA50])
(defconstant +sa-s1+ #x0800)
(defconstant +sa-s2+ #x1000)
(defconstant +sa-s3+ #x2000)
(defconstant +sa-s4+ #x4000)
(defconstant +sa-err+ #x8000)
(defconstant +sa-s1-qb+ #x0200)          ; Q-bus 22-bit addressing
(defconstant +sa-s1-nv+ #x0001)          ; No vector
(defconstant +sa-s1-di+ #x0002)          ; Diagnostic wrap
(defconstant +sa-s1-od+ #x0004)          ; Odd host address
(defconstant +sa-s1-mp+ #x0040)          ; Mapping
(defconstant +sa-s1-ie+ #x0080)          ; Interrupt enable

;; MSCP opcodes ([DEC-MSCP])
(defconstant +op-abo+ #x01)              ; Abort
(defconstant +op-gtc+ #x02)              ; Get Command Status
(defconstant +op-gus+ #x03)              ; Get Unit Status
(defconstant +op-scc+ #x04)              ; Set Controller Characteristics
(defconstant +op-ava+ #x08)              ; Available
(defconstant +op-onl+ #x09)              ; Online
(defconstant +op-suc+ #x0A)              ; Set Unit Characteristics
(defconstant +op-acc+ #x10)              ; Access
(defconstant +op-ers+ #x12)              ; Erase
(defconstant +op-flu+ #x13)              ; Flush
(defconstant +op-cmp+ #x20)              ; Compare Host Data
(defconstant +op-rd+  #x21)              ; Read
(defconstant +op-wr+  #x22)              ; Write
(defconstant +op-end+ #x80)              ; End-packet flag

;; MSCP status codes
(defconstant +st-suc+ #x0000)            ; Success
(defconstant +st-cmd+ #x0001)            ; Invalid command
(defconstant +st-abo+ #x0002)            ; Command aborted
(defconstant +st-off+ #x0003)            ; Unit offline
(defconstant +st-avl+ #x0004)            ; Unit available
(defconstant +st-wpr+ #x0006)            ; Write protected
(defconstant +st-cmp+ #x0007)            ; Compare error
(defconstant +st-hst+ #x0009)            ; Host buffer access error

;; Refusal bits
(defconstant +rf-op+ 0)

(defstruct (mscp (:include dev))
  ;; Controller identity & init state
  (ctlr +mscp-ctlr-rqdx3+ :type u32)
  (state +st-s1+ :type u32)
  (sa #x0A00 :type u16)
  (s1-wr 0 :type u16)
  (ring-base 0 :type u32)
  (cmd-len 1 :type u32)
  (rsp-len 1 :type u32)
  (cmd-idx 0 :type u32)
  (rsp-idx 0 :type u32)
  (ie 0 :type u32)
  (vec 0 :type u32)
  (cflgs 0 :type u32)
  (htmo 60 :type u32)
  (poll-pending 0 :type u32)
  ;; 4 attached disk units backed by DEV.STORAGE.BLK
  (blk0 (make-blk) :type blk)
  (blk1 (make-blk) :type blk)
  (blk2 (make-blk) :type blk)
  (blk3 (make-blk) :type blk)
  (present (make-array 4 :element-type 'u8 :initial-element 0) :type (simple-array u8 (4)))
  (online (make-array 4 :element-type 'u8 :initial-element 0) :type (simple-array u8 (4)))
  (wp (make-array 4 :element-type 'u8 :initial-element 0) :type (simple-array u8 (4)))
  (dtype (make-array 4 :element-type 'u32 :initial-element +mscp-rd54+) :type (simple-array u32 (4)))
  (uflgs (make-array 4 :element-type 'u32 :initial-element 0) :type (simple-array u32 (4)))
  ;; Staging buffer in flat space for BLK I/O
  (stage 0 :type u32))

;;; ---- DMA Hooks ------------------------------------------------------------------------------

(declaim (notinline mscp-dma-read8 mscp-dma-write8))

(defun mscp-dma-read8 (c pa)
  (declare (type mscp c) (type u64 pa) (ignore c))
  (dev-dma-read8 pa))

(defun mscp-dma-write8 (c pa v)
  (declare (type mscp c) (type u64 pa) (type u32 v) (ignore c))
  (dev-dma-write8 pa (logand v #xFF))
  nil)

(defun mscp-rd16 (c pa)
  (declare (type mscp c) (type u64 pa))
  (logior (mscp-dma-read8 c pa) (ash (mscp-dma-read8 c (+ pa 1)) 8)))

(defun mscp-rd32 (c pa)
  (declare (type mscp c) (type u64 pa))
  (logior (mscp-rd16 c pa) (ash (mscp-rd16 c (+ pa 2)) 16)))

(defun mscp-wr16 (c pa v)
  (declare (type mscp c) (type u64 pa) (type u32 v))
  (mscp-dma-write8 c pa (logand v #xFF))
  (mscp-dma-write8 c (+ pa 1) (logand (ash v -8) #xFF))
  nil)

(defun mscp-wr32 (c pa v)
  (declare (type mscp c) (type u64 pa) (type u32 v))
  (mscp-wr16 c pa v)
  (mscp-wr16 c (+ pa 2) (ash v -16))
  nil)

;;; ---- Drive Geometries & Controller Model IDs ([SIMH] pdp11_rq.c) ----------------------------

(defun mscp-drive-lbn (dt)
  "Total 512-byte blocks for drive type DT."
  (declare (type u32 dt))
  (case dt
    (#.+mscp-ra60+ 400176)
    (#.+mscp-ra70+ 547041)
    (#.+mscp-ra80+ 237212)
    (#.+mscp-ra81+ 891072)
    (#.+mscp-ra82+ 1216665)
    (#.+mscp-ra90+ 2376153)
    (#.+mscp-ra92+ 2940951)
    (#.+mscp-rd51+ 21600)
    (#.+mscp-rd52+ 60480)
    (#.+mscp-rd53+ 138672)
    (#.+mscp-rd54+ 311200)
    (#.+mscp-rx33+ 2400)
    (#.+mscp-rx50+ 800)
    (#.+mscp-rc25+ 50902)
    (t 311200)))

(defun mscp-drive-spt (dt)
  (declare (type u32 dt))
  (case dt
    (#.+mscp-ra60+ 42) (#.+mscp-ra70+ 33) (#.+mscp-ra80+ 31)
    (#.+mscp-ra81+ 51) (#.+mscp-ra82+ 57) (#.+mscp-ra90+ 69)
    (#.+mscp-ra92+ 73) (#.+mscp-rd51+ 18) (#.+mscp-rd52+ 18)
    (#.+mscp-rd53+ 18) (#.+mscp-rd54+ 17) (#.+mscp-rx33+ 15)
    (#.+mscp-rx50+ 10) (#.+mscp-rc25+ 31) (t 17)))

(defun mscp-drive-trk (dt)
  (declare (type u32 dt))
  (case dt
    (#.+mscp-ra60+ 4)  (#.+mscp-ra70+ 11) (#.+mscp-ra80+ 14)
    (#.+mscp-ra81+ 14) (#.+mscp-ra82+ 15) (#.+mscp-ra90+ 13)
    (#.+mscp-ra92+ 13) (#.+mscp-rd51+ 4)  (#.+mscp-rd52+ 8)
    (#.+mscp-rd53+ 8)  (#.+mscp-rd54+ 15) (#.+mscp-rx33+ 2)
    (#.+mscp-rx50+ 1)  (#.+mscp-rc25+ 2)  (t 15)))

(defun mscp-drive-media-id (dt)
  "MSCP 32-bit encoded media type ID ([DEC-MSCP] / [SIMH] *(unverified)*)."
  (declare (type u32 dt))
  (case dt
    (#.+mscp-ra60+ #x22A4103C)
    (#.+mscp-ra70+ #x25641046)
    (#.+mscp-ra80+ #x25641050)
    (#.+mscp-ra81+ #x25641051)
    (#.+mscp-ra82+ #x25641052)
    (#.+mscp-ra90+ #x2564105A)
    (#.+mscp-ra92+ #x2564105C)
    (#.+mscp-rd51+ #x25644033)
    (#.+mscp-rd52+ #x25644034)
    (#.+mscp-rd53+ #x25644035)
    (#.+mscp-rd54+ #x25644036)
    (#.+mscp-rx33+ #x25658021)
    (#.+mscp-rx50+ #x25658032)
    (#.+mscp-rc25+ #x20643019)
    (t #x25644036)))

(defun mscp-drive-model (dt)
  (declare (type u32 dt))
  (case dt
    (#.+mscp-ra60+ 4)  (#.+mscp-ra70+ 14) (#.+mscp-ra80+ 1)
    (#.+mscp-ra81+ 5)  (#.+mscp-ra82+ 11) (#.+mscp-ra90+ 19)
    (#.+mscp-ra92+ 29) (#.+mscp-rd51+ 6)  (#.+mscp-rd52+ 8)
    (#.+mscp-rd53+ 9)  (#.+mscp-rd54+ 13) (#.+mscp-rx33+ 10)
    (#.+mscp-rx50+ 7)  (#.+mscp-rc25+ 2)  (t 13)))

(defun mscp-ctlr-model (ct)
  (declare (type u32 ct))
  (case ct
    (#.+mscp-ctlr-uda50+ 6)
    (#.+mscp-ctlr-rqdx1+ 7)
    (#.+mscp-ctlr-rqdx3+ 19)
    (#.+mscp-ctlr-kda50+ 13)
    (#.+mscp-ctlr-kdb50+ 18)
    (#.+mscp-ctlr-rux50+ 19)
    (t 19)))

(defun mscp-qbus-p (ct)
  (declare (type u32 ct))
  (or (= ct +mscp-ctlr-rqdx1+) (= ct +mscp-ctlr-rqdx3+) (= ct +mscp-ctlr-kda50+)))

;;; ---- Unit Helpers ---------------------------------------------------------------------------

(defun mscp-unit-blk (c u)
  (declare (type mscp c) (type u32 u))
  (case (logand u 3)
    (0 (mscp-blk0 c))
    (1 (mscp-blk1 c))
    (2 (mscp-blk2 c))
    (t (mscp-blk3 c))))

(defun mscp-ensure-stage (c)
  (declare (type mscp c))
  (when (= (mscp-stage c) 0)
    (setf (mscp-stage c) (stage-alloc 512)))
  (mscp-stage c))

(defun mscp-set-controller (c ctlr)
  (declare (type mscp c) (type u32 ctlr))
  (setf (mscp-ctlr c) ctlr)
  nil)

(defun mscp-set-drive-type (c u dt)
  (declare (type mscp c) (type u32 u dt))
  (when (< u +mscp-units+)
    (setf (aref (mscp-dtype c) u) dt))
  nil)

(defun mscp-attach (c u m dt)
  "Attach block medium M to unit U (0..3) with drive type DT."
  (declare (type mscp c) (type u32 u dt) (type blk m))
  (when (< u +mscp-units+)
    (blk-share (mscp-unit-blk c u) m)
    (setf (aref (mscp-present c) u) (if (blk-present-p m) 1 0)
          (aref (mscp-online c) u) 0
          (aref (mscp-dtype c) u) dt))
  nil)

(defun mscp-detach (c u)
  (declare (type mscp c) (type u32 u))
  (when (< u +mscp-units+)
    (setf (aref (mscp-present c) u) 0
          (aref (mscp-online c) u) 0))
  nil)

(defun mscp-set-wp (c u wp)
  (declare (type mscp c) (type u32 u wp))
  (when (< u +mscp-units+)
    (setf (aref (mscp-wp c) u) (if (/= wp 0) 1 0)))
  nil)

(defun mscp-irq-p (c)
  (declare (type mscp c))
  (if (/= (dev-irq c) 0) 1 0))

(defun mscp-irq-vec (c)
  (declare (type mscp c))
  (mscp-vec c))

(defun mscp-raise-irq (c)
  (declare (type mscp c))
  (when (/= (mscp-ie c) 0)
    (setf (dev-irq c) 1))
  nil)

;;; ---- MSCP Ring & Packet Processing ----------------------------------------------------------

(defun mscp-put-rsp (c pkt-pa len)
  "Deliver response packet (LEN bytes already written at PKT-PA) to next response ring slot."
  (declare (type mscp c) (type u64 pkt-pa) (type u32 len))
  (let* ((idx (mscp-rsp-idx c))
         (desc-pa (+ (mscp-ring-base c) (* idx 4)))
         (desc (mscp-rd32 c desc-pa)))
    (declare (type u32 idx desc) (type u64 desc-pa))
    (when (logbitp 31 desc)
      ;; Write 4-byte UQSSP header before packet body
      (let ((rpa (logand desc #x3FFFFE)))
        (declare (type u64 rpa))
        (when (/= rpa pkt-pa)
          (dotimes (i (min len 60))
            (mscp-dma-write8 c (+ rpa i) (mscp-dma-read8 c (+ pkt-pa i)))))
        (when (>= rpa 4)
          (mscp-wr16 c (- rpa 4) len)
          (mscp-wr16 c (- rpa 2) 0))
        ;; Clear OWN (bit 31), set F (bit 30)
        (mscp-wr32 c desc-pa (logior (logand desc #x3FFFFFFF) #x40000000))
        (setf (mscp-rsp-idx c) (if (< (+ idx 1) (mscp-rsp-len c)) (+ idx 1) 0))
        ;; Interrupt on empty-to-nonempty or F flag
        (mscp-raise-irq c))))
  nil)

(defun mscp-clear-pkt (c pa len)
  (declare (type mscp c) (type u64 pa) (type u32 len))
  (dotimes (i len) (mscp-dma-write8 c (+ pa i) 0))
  nil)

(defun mscp-exec-rw (c op u bcnt buf-pa lbn)
  "Execute READ, WRITE, ACCESS, COMPARE, or ERASE -> (values status bytes-done)."
  (declare (type mscp c) (type u32 op u bcnt lbn) (type u64 buf-pa))
  (when (or (>= u +mscp-units+) (= (aref (mscp-present c) u) 0))
    (return-from mscp-exec-rw +st-off+))
  (when (= (aref (mscp-online c) u) 0)
    (return-from mscp-exec-rw +st-avl+))
  (let* ((dt (aref (mscp-dtype c) u))
         (max-lbn (mscp-drive-lbn dt))
         (m (mscp-unit-blk c u))
         (ea (mscp-ensure-stage c))
         (rem bcnt)
         (cur-lbn lbn)
         (cur-pa buf-pa))
    (declare (type u32 dt max-lbn ea rem cur-lbn) (type u64 cur-pa))
    (when (and (or (= op +op-wr+) (= op +op-ers+))
               (or (/= (aref (mscp-wp c) u) 0) (not (blk-writable-p m))))
      (return-from mscp-exec-rw +st-wpr+))
    (loop while (> rem 0) do
      (when (>= cur-lbn max-lbn)
        (return-from mscp-exec-rw +st-cmd+))
      (let ((n (min rem 512)))
        (declare (type u32 n))
        (cond
          ((= op +op-rd+)
           (blk-read m cur-lbn ea)
           (dotimes (i n)
             (mscp-dma-write8 c (+ cur-pa i) (mem-read 8 (+ ea i)))))
          ((= op +op-wr+)
           (when (< n 512) (blk-read m cur-lbn ea))
           (dotimes (i n)
             (mem-write 8 (+ ea i) (mscp-dma-read8 c (+ cur-pa i))))
           (blk-write m cur-lbn ea))
          ((= op +op-ers+)
           (dotimes (i 512) (mem-write 8 (+ ea i) 0))
           (blk-write m cur-lbn ea))
          ((= op +op-cmp+)
           (blk-read m cur-lbn ea)
           (dotimes (i n)
             (when (/= (mem-read 8 (+ ea i)) (mscp-dma-read8 c (+ cur-pa i)))
               (return-from mscp-exec-rw +st-cmp+))))
          (t ; +op-acc+ verify readability
           (blk-read m cur-lbn ea)))
        (setq rem (- rem n)
              cur-lbn (+ cur-lbn 1)
              cur-pa (+ cur-pa n))))
    +st-suc+))

(defun mscp-exec-cmd (c pkt-pa)
  "Execute one MSCP command packet at PKT-PA and emit its end packet."
  (declare (type mscp c) (type u64 pkt-pa))
  (let* ((cmdref (mscp-rd32 c pkt-pa))
         (unit (mscp-rd16 c (+ pkt-pa 4)))
         (op (mscp-dma-read8 c (+ pkt-pa 8)))
         (bcnt (mscp-rd32 c (+ pkt-pa 12)))
         (buf-pa (logand (mscp-rd32 c (+ pkt-pa 16)) #x3FFFFF))
         (lbn (mscp-rd32 c (+ pkt-pa 28)))
         (sts +st-suc+)
         (rsp-len 32))
    (declare (type u32 cmdref unit op bcnt lbn sts rsp-len) (type u64 buf-pa))
    ;; Prepare end packet in place (or response ring buffer copy)
    (mscp-clear-pkt c pkt-pa 60)
    (mscp-wr32 c pkt-pa cmdref)
    (mscp-wr16 c (+ pkt-pa 4) unit)
    (mscp-dma-write8 c (+ pkt-pa 8) (logior op +op-end+))
    (cond
      ((= op +op-scc+)
       (setf (mscp-cflgs c) (mscp-rd16 c (+ pkt-pa 14))
             (mscp-htmo c) (mscp-rd16 c (+ pkt-pa 16)))
       (mscp-wr16 c (+ pkt-pa 12) #x0001)                  ; MSCP version 1
       (mscp-wr16 c (+ pkt-pa 14) (mscp-cflgs c))
       (mscp-wr16 c (+ pkt-pa 16) 60)                      ; controller timeout
       (mscp-wr32 c (+ pkt-pa 20) (ash (mscp-ctlr-model (mscp-ctlr c)) 8))
       (setq rsp-len 32))
      ((= op +op-gus+)
       (if (or (>= unit +mscp-units+) (= (aref (mscp-present c) unit) 0))
           (setq sts +st-off+)
           (let ((dt (aref (mscp-dtype c) unit)))
             (declare (type u32 dt))
             (setq sts (if (/= (aref (mscp-online c) unit) 0) +st-suc+ +st-avl+))
             (mscp-wr16 c (+ pkt-pa 12) 0)                 ; multi-unit code
             (mscp-wr16 c (+ pkt-pa 14) (aref (mscp-uflgs c) unit))
             (mscp-wr32 c (+ pkt-pa 20) (logior (ash (mscp-drive-model dt) 8) unit))
             (mscp-wr32 c (+ pkt-pa 28) (mscp-drive-media-id dt))
             (mscp-wr16 c (+ pkt-pa 36) (mscp-drive-spt dt))
             (mscp-wr16 c (+ pkt-pa 38) (mscp-drive-trk dt))
             (mscp-wr16 c (+ pkt-pa 40) 1)                 ; group size
             (mscp-wr16 c (+ pkt-pa 42) 1)                 ; cylinder size
             (setq rsp-len 48))))
      ((= op +op-onl+)
       (if (or (>= unit +mscp-units+) (= (aref (mscp-present c) unit) 0))
           (setq sts +st-off+)
           (let ((dt (aref (mscp-dtype c) unit)))
             (declare (type u32 dt))
             (setf (aref (mscp-online c) unit) 1)
             (mscp-wr16 c (+ pkt-pa 14) (aref (mscp-uflgs c) unit))
             (mscp-wr32 c (+ pkt-pa 20) (logior (ash (mscp-drive-model dt) 8) unit))
             (mscp-wr32 c (+ pkt-pa 28) (mscp-drive-media-id dt))
             (mscp-wr32 c (+ pkt-pa 36) (mscp-drive-lbn dt))
             (mscp-wr32 c (+ pkt-pa 40) (+ unit 1))        ; volume serial number
             (setq rsp-len 44))))
      ((= op +op-ava+)
       (when (< unit +mscp-units+) (setf (aref (mscp-online c) unit) 0))
       (setq sts +st-suc+ rsp-len 12))
      ((= op +op-suc+)
       (if (or (>= unit +mscp-units+) (= (aref (mscp-present c) unit) 0))
           (setq sts +st-off+)
           (let ((dt (aref (mscp-dtype c) unit)))
             (declare (type u32 dt))
             (mscp-wr32 c (+ pkt-pa 28) (mscp-drive-media-id dt))
             (mscp-wr32 c (+ pkt-pa 36) (mscp-drive-lbn dt))
             (setq rsp-len 44))))
      ((or (= op +op-abo+) (= op +op-gtc+) (= op +op-flu+))
       (setq sts +st-suc+ rsp-len 20))
      ((or (= op +op-rd+) (= op +op-wr+) (= op +op-acc+) (= op +op-cmp+) (= op +op-ers+))
       (setq sts (mscp-exec-rw c op unit bcnt buf-pa lbn))
       (mscp-wr32 c (+ pkt-pa 12) (if (= sts +st-suc+) bcnt 0))
       (mscp-wr32 c (+ pkt-pa 28) lbn)
       (setq rsp-len 32))
      (t
       (dev-refuse c +rf-op+ "mscp: unsupported opcode " (hex op 2))
       (setq sts +st-cmd+ rsp-len 12)))
    (mscp-wr16 c (+ pkt-pa 10) sts)
    (mscp-put-rsp c pkt-pa rsp-len))
  nil)

(defun mscp-poll (c)
  "Drain all controller-owned command descriptors in the command ring."
  (declare (type mscp c))
  (when (= (mscp-state c) +st-up+)
    (let ((cmd-base (+ (mscp-ring-base c) (* (mscp-rsp-len c) 4)))
          (budget (mscp-cmd-len c)))
      (declare (type u64 cmd-base) (type u32 budget))
      (dotimes (step budget)
        (let* ((idx (mscp-cmd-idx c))
               (desc-pa (+ cmd-base (* idx 4)))
               (desc (mscp-rd32 c desc-pa)))
          (declare (type u32 idx desc) (type u64 desc-pa))
          (unless (logbitp 31 desc) (return))
          (let ((pkt-pa (logand desc #x3FFFFE)))
            (declare (type u64 pkt-pa))
            ;; Release command descriptor back to host
            (mscp-wr32 c desc-pa (logior (logand desc #x3FFFFFFF) #x40000000))
            (setf (mscp-cmd-idx c) (if (< (+ idx 1) (mscp-cmd-len c)) (+ idx 1) 0))
            (mscp-exec-cmd c pkt-pa))))))
  nil)

;;; ---- 4-Step Initialization Handshake ([DEC-UDA50]) ------------------------------------------

(defun mscp-init-start (c)
  "Enter Step 1 of the UQSSP 4-step initialization handshake."
  (declare (type mscp c))
  (setf (mscp-state c) +st-s1+
        (mscp-ie c) 0
        (mscp-vec c) 0
        (mscp-cmd-idx c) 0
        (mscp-rsp-idx c) 0
        (mscp-poll-pending c) 0
        (dev-irq c) 0
        (mscp-sa c) (logior +sa-s1+
                            (if (mscp-qbus-p (mscp-ctlr c)) +sa-s1-qb+ 0)
                            +sa-s1-nv+ +sa-s1-di+ +sa-s1-od+ +sa-s1-mp+))
  nil)

(defun mscp-sa-write (c v)
  (declare (type mscp c) (type u32 v))
  (let ((w (logand v #xFFFF))
        (st (mscp-state c)))
    (declare (type u32 w st))
    (cond
      ((= st +st-s1+)
       (if (logbitp 15 w)
           (let ((cl (ash 1 (ldb (byte 3 11) w)))
                 (rl (ash 1 (ldb (byte 3 8) w))))
             (declare (type u32 cl rl))
             (setf (mscp-s1-wr c) w
                   (mscp-cmd-len c) cl
                   (mscp-rsp-len c) rl
                   (mscp-ie c) (if (logbitp 7 w) 1 0)
                   (mscp-vec c) (ash (logand w #x7F) 2)
                   (mscp-state c) +st-s2+
                   (mscp-sa c) (logior +sa-s2+ (logand w #x00FF)))
             (mscp-raise-irq c))
           (setf (mscp-sa c) (logior +sa-err+ 1))))
      ((= st +st-s2+)
       (setf (mscp-ring-base c) (logand w #xFFFC)
             (mscp-state c) +st-s3+
             (mscp-sa c) (logior +sa-s3+ (ldb (byte 8 8) (mscp-s1-wr c))))
       (mscp-raise-irq c))
      ((= st +st-s3+)
       (setf (mscp-ring-base c) (logior (mscp-ring-base c) (ash (logand w #x003F) 16))
             (mscp-state c) +st-s4+
             (mscp-sa c) (logior +sa-s4+ (ash (mscp-ctlr-model (mscp-ctlr c)) 4) 1))
       (mscp-raise-irq c))
      ((= st +st-s4+)
       (when (logbitp 0 w)
         (setf (mscp-state c) +st-up+
               (mscp-sa c) 0
               (dev-irq c) 0)))))
  nil)

;;; ---- Declarative 16-bit Register Map --------------------------------------------------------

(defdevice mscp :size 4 :width 16 :order :le :lanes t :state (mscp c :declared t)
  :rest 0)

(defdevreg mscp ip #x00 :access :ro :read-acts t
  :read (progn (mscp-poll c) 0)
  :write ((mscp-init-start c)))

(defdevreg mscp sa #x02 :place (mscp-sa c) :access :ro
  :write ((mscp-sa-write c v)))

(define-device-access mscp :read mscp-read :write mscp-write
  :parts (mscp-read-part mscp-write-part))

(defun mscp-tick (c)
  (declare (type mscp c))
  (when (/= (mscp-poll-pending c) 0)
    (setf (mscp-poll-pending c) 0)
    (mscp-poll c))
  nil)

(defun mscp-reset (c)
  (declare (type mscp c))
  (dev-reset c)
  (dotimes (u +mscp-units+)
    (setf (aref (mscp-online c) u) 0
          (aref (mscp-uflgs c) u) 0))
  (mscp-init-start c)
  nil)
