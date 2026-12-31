;;;; dmac.lisp - the EE's DMA controller: channels, source and destination chains, tags, interrupts; the GIF's paths.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [EEUM] ch. 6 "DMA Controller", ps2tek "EE DMAC" [PS2TEK]. Ten
;;;; channels: 0 VIF0, 1 VIF1, 2 GIF, 3 fromIPU, 4 toIPU, 5 SIF0, 6 SIF1,
;;;; 7 SIF2, 8 fromSPR, 9 toSPR, each with CHCR (DIR 0, MOD 2-3: 0 normal,
;;;; 1 chain, 2 interleave; ASP 4-5, TTE 6, TIE 7, STR 8, TAG 16-31), MADR,
;;;; QWC, TADR, ASR0/1 and SADR (the scratchpad address of 8 and 9). A
;;;; write that sets STR starts the channel when D_CTRL.DMAE is set (it is
;;;; at boot, as the console's kernel leaves it: sys.lisp's KERN-BOOT) and
;;;; D_ENABLER.CPND (bit 16) clear; a channel started while they are not
;;;; waits for them.
;;;;
;;;; Transfers run to their end at once (the EE sees them done when it
;;;; next looks: TODO, bus timing), then STR clears and D_STAT's CIS bit of
;;;; the channel is set; the EE's INT1 (Cause.IP3) is CIS & CIM /= 0
;;;; (D_STAT bits 0-9 and 16-25; writing 1 to a CIS bit clears it, to a CIM
;;;; bit toggles it). Source chain tags (128 bits; QWC 0-15, PCE 26-27, ID
;;;; 28-30, IRQ 31, ADDR 32-62, SPR 63) [EEUM] "Source Chain Tag":
;;;;
;;;;   0 refe  ADDR, QWC; then end        4 refs  as ref (stall control)
;;;;   1 cnt   after the tag; next follows 5 call  after the tag; push, next at ADDR
;;;;   2 next  after the tag; next at ADDR 6 ret   after the tag; pop, or end
;;;;   3 ref   ADDR; next follows the tag  7 end   after the tag; then end
;;;;
;;;; With TTE a VIF channel sends the tag's upper 64 bits to the VIF
;;;; first (the GIF never takes tags). IRQ with TIE stops the chain.
;;;;
;;;; fromSPR's chain is a destination chain ([PS2TEK] "Dest Chain Tag ID"):
;;;; its tags lie in the scratchpad at SADR, each before its data, and ADDR
;;;; is where the data go: 0 cnts (stall control), 1 cnt, 7 end. In
;;;; interleave mode fromSPR and toSPR move TQWC quadwords (D_SQWC bits
;;;; 16-23) and go over SQWC (0-7) in memory, in turn; MADR has gone over the
;;;; last ones too at the end. A TQWC of 0 is taken as 256: a console ends 1024
;;;; quadwords with it and hangs on 1, as it does on 2 with a TQWC of 4
;;;; ([PS2AUTOTESTS] dma/spr/interleave; that it is 256 is an inference). A mode
;;;; that a channel has not here is said (DMA-MODES).
;;;;
;;;; A VIF channel stops where its VIF stalls (a code with the interrupt
;;;; bit, vu.lisp), STR still set, MADR and QWC at the data left, and goes on
;;;; at FBRST's STC. The GIF channel stops in the same way between two
;;;; packets of PATH3 (below). A chain started with QWC over 0 sends those
;;;; quadwords first, as the data of the tag in CHCR's TAG, and ends there when
;;;; that tag ends a chain ([PS2TEK] "DMA Resuming").
;;;;
;;;; An address with bit 31 (SPR) is the scratchpad; in MADR of the channels 8
;;;; and 9, which have the scratchpad at SADR, that bit reads 0 and the address
;;;; is RAM's ([PS2AUTOTESTS] dma/spr/normal). 11000000h-1100FFFFh are the VUs'
;;;; memories, as on the EE's bus ([PCSX2] SPR.cpp: programs move data there from
;;;; the scratchpad); any other address past RAM is said, once. Stall control and
;;;; the MFIFO (D_CTRL STS, STD, MFD) are not modelled yet, and said when set. The toIPU channel alone does not run to
;;;; its end at once: the IPU's input FIFO takes its quadwords as it has room
;;;; (ipu.lisp).

(in-package :sys.ps2)

(defun dma-ch-base (ch)
  "the physical address of channel CH's registers"
  (declare (type (unsigned-byte 8) ch))
  (case ch (0 #x10008000) (1 #x10009000) (2 #x1000A000) (3 #x1000B000) (4 #x1000B400)
        (5 #x1000C000) (6 #x1000C400) (7 #x1000C800) (8 #x1000D000) (t #x1000D400)))

(defmacro dreg (ch off) `(io-reg (+ (dma-ch-base ,ch) ,off)))
(defmacro d-chcr (ch) `(dreg ,ch #x00))
(defmacro d-madr (ch) `(dreg ,ch #x10))
(defmacro d-qwc (ch) `(dreg ,ch #x20))
(defmacro d-tadr (ch) `(dreg ,ch #x30))
(defmacro d-sadr (ch) `(dreg ,ch #x80))
(defmacro d-ctrl () `(io-reg #x1000E000))
(defmacro d-stat () `(io-reg #x1000E010))

(declaim (type (unsigned-byte 64) *dma-qwords*) (type (unsigned-byte 32) *dma-busy*))
(defparameter *dma-qwords* 0)          ; quadwords moved, for the summary
(defparameter *dma-busy* 0)            ; channels running (bits): a write of STR then does not start again
(declaim (type (unsigned-byte 32) *dma-mode-said*))
(defparameter *dma-mode-said* 0)       ; channels (bits) started in a mode they have not here, said
(declaim (type (unsigned-byte 8) *gif-said*))
(defparameter *gif-said* 0)            ; what was said already (bits)
(defmacro gif-say-once (bit &rest items)
  `(when (= (logand *gif-said* ,bit) 0)
     (setq *gif-said* (logior *gif-said* ,bit))
     (say 1 ,@items)))
(declaim (type (unsigned-byte 32) *dma-chain-last*))
(defparameter *dma-chain-last* 0)      ; channels (bits) stopped (DMA-STOPPED-P) in the data of their chain's last tag

(defun dma-flat (addr)
  "the flat address of DMA address ADDR: the scratchpad (bit 31), the VUs' memories, or RAM"
  (declare (type (unsigned-byte 32) addr))
  (cond ((logbitp 31 addr) (+ +spr-flat+ (logand addr #x3FF0)))
        ((not (logbitp 28 addr)) (logand addr (- +ram-size+ 16)))
        ((= (ldb (byte 15 16) addr) #x1100) (+ +vu0-micro+ (logand addr #xFFF0)))
        (t (gif-say-once 32 "dmac: address " (hex addr 8) " is neither RAM, the scratchpad nor a VU's memory: RAM's "
                         (hex (logand addr (- +ram-size+ 16)) 8) " is taken (said once)")
           (logand addr (- +ram-size+ 16)))))

(defun dma-room (addr)
  "the quadwords from DMA address ADDR to the end of the memory it is in, where the next address is its start again"
  (declare (type (unsigned-byte 32) addr))
  (let ((size (cond ((logbitp 31 addr) #x4000)
                    ((= (ldb (byte 15 16) addr) #x1100) #x10000)
                    (t +ram-size+))))
    (declare (type (unsigned-byte 32) size))
    (ash (- size (logand addr (- size 16))) -4)))

(defmacro qword-lo (a) `(bswap 64 (mem-read 64 ,a)))
(defmacro qword-hi (a) `(bswap 64 (mem-read 64 (+ ,a 8))))

(defun dma-sink (ch lo hi)
  "a quadword to channel CH's peripheral"
  (declare (type (unsigned-byte 8) ch) (type (unsigned-byte 64) lo hi))
  (case ch
    (0 (vif-fifo-qword 0 lo hi))
    (1 (vif-fifo-qword 1 lo hi))
    (2 (gif-path-qword 3 lo hi))
    (9 (let ((a (+ +spr-flat+ (logand (d-sadr 9) #x3FF0))))
         (mem-write 64 a (bswap 64 lo)) (mem-write 64 (+ a 8) (bswap 64 hi))
         (setf (d-sadr 9) (logand (+ (d-sadr 9) 16) #x3FF0))))
    (t nil))
  nil)

(defun dma-stopped-p (ch)
  "what channel CH feeds takes no quadword now: a stalled VIF (vu.lisp), or the GIF where PATH3 may start no packet"
  (declare (type (unsigned-byte 8) ch))
  (cond ((<= ch 1) (vif-stalled-p ch))
        ((= ch 2) (path3-held-p))
        (t nil)))

(defun dma-send (ch)
  "channel CH's QWC quadwords from MADR to its peripheral, MADR and QWC following them, until they are sent or
   what it feeds takes no more (DMA-STOPPED-P) -> 1 when sent"
  (declare (type (unsigned-byte 8) ch))
  (let* ((base (dma-ch-base ch))
         (madr-reg (+ base #x10))
         (qwc-reg (+ base #x20)))
    (declare (type (unsigned-byte 32) base madr-reg qwc-reg))
    (loop
      (let ((qwc (io-reg qwc-reg)))
        (declare (type (unsigned-byte 32) qwc))
        (when (= qwc 0) (return 1))
        (when (dma-stopped-p ch) (return 0))
        (let* ((madr (io-reg madr-reg)) (f (dma-flat madr))
               (chunk (min qwc (dma-room madr)))
               (done 0))
          (declare (type (unsigned-byte 32) madr chunk done) (type (unsigned-byte 64) f))
          (cond
            ;; GIF (ch 2): bulk PACKED / REGLIST / IMAGE transfer when not tracing
            ((and (= ch 2) (> chunk 0) (not (gs-any-tracing-p)))
             (let ((stop (if (or (path3-masked-p) (= *path3-beside* 1)) 1 0)))
               (declare (type (unsigned-byte 1) stop))
               (setq done (if (ps2-gs-threaded-p)
                              (ps2-gif-stage-bulk 3 f chunk stop)
                              (gif-qwords-bulk *gif3* *gsm* f chunk stop))))
             (when (> done 0)
               (setf (io-reg madr-reg) (wrap 32 (+ madr (ash done 4)))
                     (io-reg qwc-reg) (- qwc done))
               (path3-sent done)
               (setq *dma-qwords* (+ *dma-qwords* done))))
            ;; VIF0 (ch 0) or VIF1 (ch 1) when not interleaved with PATH3 lead
            ((and (> chunk 0)
                  (or (= ch 0) (and (= ch 1) (or (= *path3-beside* 0) (= *path3-lead* 0)))))
             (setq done (if (= ch 0)
                            (isa.vu::vif-qwords-bulk *vif0* *vu0* f chunk)
                            (isa.vu::vif-qwords-bulk *vif1* *vu1* f chunk)))
             (when (> done 0)
               (setf (io-reg madr-reg) (wrap 32 (+ madr (ash done 4)))
                     (io-reg qwc-reg) (- qwc done))
               (when (and (= ch 1) (= *path3-beside* 1)) (path3-vif1-took))
               (setq *dma-qwords* (+ *dma-qwords* done))))
            ;; toSPR (ch 9): bulk guest-move from EE RAM/SPR to SPR
            ((and (= ch 9) (> chunk 0))
             (let* ((sadr-reg (+ base #x80))
                    (sadr (io-reg sadr-reg))
                    (srem (ash (- #x4000 (logand sadr #x3FF0)) -4))
                    (k (min chunk srem)))
               (declare (type (unsigned-byte 32) sadr-reg sadr srem k))
               (guest-move (+ +spr-flat+ (logand sadr #x3FF0)) f (ash k 4))
               (setf (io-reg sadr-reg) (logand (+ sadr (ash k 4)) #x3FF0)
                     (io-reg madr-reg) (wrap 32 (+ madr (ash k 4)))
                     (io-reg qwc-reg) (- qwc k))
               (setq *dma-qwords* (+ *dma-qwords* k) done k)))
            (t nil))
          (when (= done 0)
            (let ((lo (qword-lo f)) (hi (qword-hi f)))
              (dma-sink ch lo hi)
              (setf (io-reg madr-reg) (wrap 32 (+ madr 16))
                    (io-reg qwc-reg) (- qwc 1))
              (case ch
                (1 (unless (and (= lo 0) (= hi 0)) (path3-vif1-took)))        ; four NOPs are no work
                (2 (path3-sent 1)))
              (setq *dma-qwords* (+ *dma-qwords* 1)))))))))

(defun dma-modes (ch)
  "the modes of CHCR's MOD that channel CH has here, a bit each (0 normal, 1 chain, 2 interleave); the SIF's channels
   have none, its data go without the DMAC (src/os/ps2/iop)"
  (declare (type (unsigned-byte 8) ch))
  (case ch ((0 1 2 4) #b0011) (3 #b0001) ((8 9) #b0111) (t #b0000)))

(defun dma-mode-check (ch)
  "say, once a channel, that a program starts channel CH in a mode it has not here"
  (declare (type (unsigned-byte 8) ch))
  (let ((chcr (d-chcr ch)))
    (declare (type (unsigned-byte 32) chcr))
    (when (and (not (logbitp (ldb (byte 2 2) chcr) (dma-modes ch))) (not (logbitp ch *dma-mode-said*)))
      (setq *dma-mode-said* (logior *dma-mode-said* (ash 1 ch)))
      (say-on 1 "dmac: channel " (udec ch) " started with CHCR " (hex chcr 8) ": MOD " (udec (ldb (byte 2 2) chcr)))
      (if (= (dma-modes ch) 0)
          (say 1 ", the SIF's data do not go by the DMAC here, nothing is moved (said once a channel)")
          (say 1 " is not modelled there, it runs in normal mode (said once a channel)"))))
  nil)

(defun dma-from-spr ()
  "channel 8's QWC quadwords from SADR in the scratchpad to MADR, in bulk; the registers follow them"
  (let ((a (d-madr 8)) (sadr (d-sadr 8)) (qwc (d-qwc 8)))
    (declare (type (unsigned-byte 32) a sadr qwc))
    (loop while (> qwc 0) do
      (let ((f (dma-flat a)) (k (min qwc (min (dma-room a) (ash (- #x4000 (logand sadr #x3FF0)) -4)))))
        (declare (type (unsigned-byte 32) f k))
        (guest-move f (+ +spr-flat+ (logand sadr #x3FF0)) (ash k 4))
        (when (> (+ f (ash k 4)) +vu1-micro+) (setq isa.vu::*vu-micro-written* 1))   ; VU1's programs may be new ones
        (setq sadr (logand (+ sadr (ash k 4)) #x3FF0)
              a (wrap 32 (+ a (ash k 4)))
              qwc (- qwc k))))
    (setf (d-sadr 8) sadr (d-madr 8) a (d-qwc 8) 0))
  nil)

(defun dma-destination-chain ()
  "run channel 8's destination chain: the tag at SADR sets MADR to its ADDR and QWC, the quadwords after it go
   there, and the next tag follows them -> 1 at the chain's end or an IRQ tag with TIE, 0 when the tags went round
   the scratchpad without one: the channel runs on for ever on the console, here it stands with STR set"
  (let ((tie (logbitp 7 (d-chcr 8))) (n 0))
    (declare (type (unsigned-byte 32) n))
    (loop
      (when (= n #x400)
        (gif-say-once 8 "dmac: channel 8's destination chain has no end in the scratchpad's 1024 quadwords, SADR "
                      (hex (d-sadr 8) 8) ": the channel stands, STR set (said once)")
        (return 0))
      (setq n (+ n 1))
      (let* ((sadr (d-sadr 8)) (lo (qword-lo (+ +spr-flat+ (logand sadr #x3FF0)))))
        (declare (type (unsigned-byte 32) sadr))
        (setf (d-chcr 8) (dpb (ldb (byte 16 16) lo) (byte 16 16) (d-chcr 8))
              (d-madr 8) (ldb (byte 31 32) lo)
              (d-qwc 8) (ldb (byte 16 0) lo)
              (d-sadr 8) (logand (+ sadr 16) #x3FF0))
        (dma-from-spr)
        (when (or (= (ldb (byte 3 28) lo) 7) (and tie (logbitp 31 lo))) (return 1))))))

(defun dma-interleave (ch)
  "run channel CH, 8 or 9, in interleave mode: TQWC quadwords, then MADR goes over SQWC more, after the last ones
   too, until QWC are moved; SADR has no gaps; a TQWC of 0 is 256 (the header) -> 1"
  (declare (type (unsigned-byte 8) ch))
  (let* ((sqwc (io-reg #x1000E030)) (skip (ldb (byte 8 0) sqwc)) (n (ldb (byte 8 16) sqwc)) (tqwc (if (= n 0) 256 n)))
    (declare (type (unsigned-byte 32) sqwc skip n tqwc))
    (loop
      (let* ((left (d-qwc ch)) (k (min left tqwc)))
        (declare (type (unsigned-byte 32) left k))
        (when (= left 0) (return 1))
        (setf (d-qwc ch) k)
        (if (= ch 8) (dma-from-spr) (dma-send 9))
        (setf (d-madr ch) (wrap 32 (+ (d-madr ch) (ash skip 4)))
              (d-qwc ch) (- left k))))))

(defun dma-resumed-end-p (ch)
  "are the quadwords channel CH starts with the last of its chain: QWC over 0, and CHCR's TAG, taken as the tag they
   are of, ends it: an end tag, a source chain's refe, or IRQ with TIE ([PS2TEK] \"DMA Resuming\")"
  (declare (type (unsigned-byte 8) ch))
  (let* ((chcr (d-chcr ch)) (id (ldb (byte 3 28) chcr)))
    (declare (type (unsigned-byte 32) chcr id))
    (and (> (d-qwc ch) 0)
         (or (= id 7) (and (= id 0) (/= ch 8)) (and (logbitp 31 chcr) (logbitp 7 chcr))))))

(defun dma-source-chain (ch)
  "run channel CH's source chain from TADR: each tag sets MADR and QWC to its data and TADR to the next tag (or
   leaves it at an end), then the data go -> 0 at the chain's end, 1 at an IRQ tag with TIE, 2 when what the
   channel feeds takes no more (the tag's data left in MADR and QWC; *DMA-CHAIN-LAST* says the chain ends after them)"
  (declare (type (unsigned-byte 8) ch))
  (let* ((base (dma-ch-base ch))
         (chcr-reg base) (madr-reg (+ base #x10)) (qwc-reg (+ base #x20)) (tadr-reg (+ base #x30))
         (chcr0 (io-reg chcr-reg))
         (tte (logbitp 6 chcr0)) (tie (logbitp 7 chcr0)) (n 0))
    (declare (type (unsigned-byte 32) base chcr-reg madr-reg qwc-reg tadr-reg chcr0 n))
    (loop
      (when (> n 1000000)
        (gif-say-once 64 "dmac: channel " (udec ch) "'s source chain has more than 1000000 tags, TADR "
                      (hex (io-reg tadr-reg) 8) ": it ends here (said once)")
        (return 0))
      (setq n (+ n 1))
      (let* ((tadr (io-reg tadr-reg)) (f (dma-flat tadr)) (lo (qword-lo f)) (hi (qword-hi f))
             (qwc (ldb (byte 16 0) lo)) (id (ldb (byte 3 28) lo)) (irq (logbitp 31 lo))
             (addr (ldb (byte 32 32) lo)) (after (wrap 32 (+ tadr 16))) (data after) (next tadr) (end nil)
             (chcr (dpb (ldb (byte 16 16) lo) (byte 16 16) (io-reg chcr-reg))))
        (declare (type (unsigned-byte 32) tadr qwc id addr after data next chcr))
        (case id
          (0 (setq data addr next after end t))                                   ; refe
          (1 (setq next (wrap 32 (+ after (ash qwc 4)))))                         ; cnt
          (2 (setq next addr))                                                    ; next
          ((3 4) (setq data addr next after))                                     ; ref, refs
          (5 (let ((asp (ldb (byte 2 4) chcr)))                                   ; call
               (if (>= asp 2)
                   (setq end t)
                   (progn
                     (setf (io-reg (+ base #x40 (ash asp 4))) (wrap 32 (+ after (ash qwc 4))))
                     (setq chcr (dpb (+ asp 1) (byte 2 4) chcr)
                           next addr)))))
          (6 (let ((asp (ldb (byte 2 4) chcr)))                                   ; ret
               (if (= asp 0)
                   (setq end t)
                   (let ((asp1 (- asp 1)))
                     (declare (type (unsigned-byte 32) asp1))
                     (setq chcr (dpb asp1 (byte 2 4) chcr)
                           next (io-reg (+ base #x40 (ash asp1 4))))))))
          (t (setq end t)))                                                       ; end
        (setf (io-reg chcr-reg) chcr (io-reg madr-reg) (if (= ch 9) (ldb (byte 31 0) data) data) (io-reg qwc-reg) qwc (io-reg tadr-reg) next)
        (when (and tte (<= ch 1))
          (vif-fifo-word ch (ldb (byte 32 0) hi))
          (vif-fifo-word ch (ldb (byte 32 32) hi)))
        (when (and tte (= ch 9))
          (dma-sink 9 lo hi))
        (let ((last (or end (and irq tie))))
          (when (or (= (dma-send ch) 0) (and (not last) (dma-stopped-p ch)))
            (setq *dma-chain-last* (if last (logior *dma-chain-last* (ash 1 ch))
                                       (logand *dma-chain-last* (lognot (ash 1 ch)))))
            (return 2)))
        (when (and irq tie) (return 1))
        (when end (return 0))))))

(defun dma-run (ch)
  "run channel CH to its end -> 1, or 0 when what it feeds takes no more (it goes on at the stall's cancel, or when
   PATH3 may)"
  (declare (type (unsigned-byte 8) ch))
  (with-time-bucket-id ((case ch ((0 1 2) +tb-draw+) (t +tb-none+)))
    (let* ((chcr (d-chcr ch)) (mode (ldb (byte 2 2) chcr)) (from-memory (logbitp 0 chcr)) (done 1)
           (last (dma-resumed-end-p ch)))
      (declare (type (unsigned-byte 32) done))
      (case ch
        ((0 1 2 9)
         (if (and (= ch 1) (not from-memory))
             ;; VIF1 to memory: the GS's local -> host transfer through the VIF1 FIFO
             (let ((a (d-madr 1)))
               (ps2-gs-sync-all)
               (dotimes (i (d-qwc 1))
                 (let ((f (dma-flat a)))
                   (mem-write 64 f (bswap 64 (gs-xfer-read *gsm*)))
                   (mem-write 64 (+ f 8) (bswap 64 (gs-xfer-read *gsm*))))
                 (setq a (wrap 32 (+ a 16))))
               (setf (d-madr 1) a (d-qwc 1) 0))
             ;; the quadwords left at MADR (normal mode, a chain's current tag, or what a stall left), then the
             ;; chain's next tags unless the tag they came from was its last
             (progn
               (cond ((and (= ch 9) (= mode 2)) (setq done (dma-interleave 9)))
                     ((= (dma-send ch) 0) (setq done 0))
                     ((/= mode 1))
                     ((logbitp ch *dma-chain-last*)
                      (setq *dma-chain-last* (logand *dma-chain-last* (lognot (ash 1 ch)))))
                     (last)
                     ((= (dma-source-chain ch) 2) (setq done 0)))
               (when (or (= ch 1) (= ch 2))
                 (ps2-gs-flush)))))
        (8 (case mode
             (1 (dma-from-spr)
                (unless last (setq done (dma-destination-chain))))
             (2 (setq done (dma-interleave 8)))
             (t (dma-from-spr))))
        (t (setf (d-qwc ch) 0)))
      done)))

(defun dma-enabled-p ()
  (and (logbitp 0 (d-ctrl)) (not (logbitp 16 (io-reg #x1000F590)))))

(defun dma-start (ch)
  "start channel CH if the DMAC lets it, and the GIF's channel if PATH3 is not held: run it, then STR clears
   and its CIS is set; the toIPU channel goes on as the IPU takes its quadwords"
  (declare (type (unsigned-byte 8) ch))
  (when (and (dma-enabled-p) (not (logbitp ch *dma-busy*)) (not (and (= ch 2) (path3-held-p))))
    (dma-mode-check ch)
    (cond
      ;; toIPU moves a quadword at a time, as the IPU's input FIFO takes them, and fromIPU as the IPU has output;
      ;; each ends there (ipu.lisp)
      ((= ch 4) (ipu-dma-start))
      ((= ch 3) (ipu-dma-out-start))
      ;; a VIF channel stopped by its VIF's stall keeps STR until the stall's cancel (DMA-VIF-RESUME), the GIF's
      ;; stopped between two packets until PATH3 may go on
      (t (setq *dma-busy* (logior *dma-busy* (ash 1 ch)))
         (let ((done (dma-run ch)))
           (setq *dma-busy* (logand *dma-busy* (lognot (ash 1 ch))))
           (when (= done 1)
             (setf (d-chcr ch) (logand (d-chcr ch) (lognot #x100)))
             (setf (d-stat) (logior (d-stat) (ash 1 ch)))
             (dmac-cpcond0)))
         (when (= ch 1) (path3-flush)))))
  nil)

(defun dma-vif-resume (n)
  "VIF N's stall cancelled: its channel (0 or 1), stopped there with STR set, goes on"
  (declare (type (unsigned-byte 8) n))
  (when (logbitp 8 (d-chcr n))
    (dma-start n))
  nil)

(defun dmac-kick-all ()
  "start the channels whose STR is set and that waited for the DMAC"
  (dotimes (ch 10)
    (when (logbitp 8 (d-chcr ch))
      (dma-start ch)))
  nil)

(defun dmac-reg-read (p)
  (declare (type (unsigned-byte 32) p))
  (io-reg p))

;;; ---- the registers a write does something at -----------------------------------------------
;; the rest of the DMAC's words are kept in *IO* as written. CHCR's STR (bit 8) starts the channel

(defdevice dmac :size #x10000 :rest (io-reg off) :rest-write ((setf (io-reg off) v)))
(defdevreg dmac chcr-vif0    #x8000 :place (io-reg #x10008000) :write ((when (logbitp 8 v) (dma-start 0))))
(defdevreg dmac chcr-vif1    #x9000 :place (io-reg #x10009000) :write ((when (logbitp 8 v) (dma-start 1))))
(defdevreg dmac chcr-gif     #xA000 :place (io-reg #x1000A000) :write ((when (logbitp 8 v) (dma-start 2))))
(defdevreg dmac chcr-fromipu #xB000 :place (io-reg #x1000B000) :write ((when (logbitp 8 v) (dma-start 3))))
(defdevreg dmac chcr-toipu   #xB400 :place (io-reg #x1000B400) :write ((ipu-dma-chcr-write) (when (logbitp 8 v) (dma-start 4))))
(defdevreg dmac chcr-sif0    #xC000 :place (io-reg #x1000C000) :write ((when (logbitp 8 v) (dma-start 5))))
(defdevreg dmac chcr-sif1    #xC400 :place (io-reg #x1000C400) :write ((when (logbitp 8 v) (dma-start 6))))
(defdevreg dmac chcr-sif2    #xC800 :place (io-reg #x1000C800) :write ((when (logbitp 8 v) (dma-start 7))))
(defdevreg dmac chcr-fromspr #xD000 :place (io-reg #x1000D000) :write ((when (logbitp 8 v) (dma-start 8))))
(defdevreg dmac chcr-tospr   #xD400 :place (io-reg #x1000D400) :write ((when (logbitp 8 v) (dma-start 9))))
;; the scratchpad's channels keep 14 bits of SADR, a quadword's address, and no SPR bit in MADR (the header)
(defdevreg dmac madr-fromspr #xD010 :place (io-reg #x1000D010) :keep #x7FFFFFFF)
(defdevreg dmac sadr-fromspr #xD080 :place (io-reg #x1000D080) :keep #x00003FF0)
(defdevreg dmac madr-tospr   #xD410 :place (io-reg #x1000D410) :keep #x7FFFFFFF)
(defdevreg dmac sadr-tospr   #xD480 :place (io-reg #x1000D480) :keep #x00003FF0)
(defdevreg dmac d-ctrl #xE000 :place (d-ctrl)
  :write ((when (>= (ldb (byte 2 2) v) 2)
            (gif-say-once 1 "dmac: D_CTRL's MFD " (udec (ldb (byte 2 2) v))
                          " (2 VIF1, 3 GIF): the MFIFO is not modelled, the channel runs as a plain chain (said once)"))
          (unless (or (= (ldb (byte 2 4) v) 0) (= (ldb (byte 2 6) v) 0))
            (gif-say-once 16 "dmac: D_CTRL's STS " (udec (ldb (byte 2 4) v)) " and STD " (udec (ldb (byte 2 6) v))
                          ": stall control is not modelled, the drain channel does not wait for D_STADR (said once)"))
          (dmac-kick-all)))
;; CIS: a 1 written clears; CIM: a 1 written turns the bit over
(defdevreg dmac d-stat #xE010 :place (d-stat) :fields ((cis 0 16 :w1c) (cim 16 16 :w1t)))
(define-device-access dmac :read dmac-word-read :write dmac-word-write)

;; a register is a word: a write to any other address is plain memory
(defun dmac-reg-write (p v)
  (declare (type (unsigned-byte 32) p v))
  (if (= (logand p 3) 0)
      (dmac-word-write (logand p #xFFFF) v)
      (setf (io-reg p) v))
  (dmac-cpcond0)
  nil)

(defun dmac-cpcond0 ()
  "the EE's CPCOND0, which BC0T and BC0F test, from the DMAC: 1 when every channel D_PCR's CPC selects (bits
   0-9) has its D_STAT CIS set ([EEUM] \"D_PCR\"; PCSX2's COP0.cpp)"
  (setf (mips-cpcond0 *ee*)
        (if (= (logand (logior (d-stat) (lognot (io-reg #x1000E020))) #x3FF) #x3FF) 1 0))
  nil)

(defun dmac-interrupt-p ()
  "the DMAC's INT1: a channel's CIS with its CIM (or the bus error, BEIS bit 15)"
  (/= (logand (d-stat) (ash (d-stat) -16) #x63FF) 0))

;;; ---- the GIF: three paths into the GS ------------------------------------------------------
;;; PATH1 (VU1's XGKICK), PATH2 (VIF1's DIRECT/DIRECTHL) and PATH3 (DMA
;;; channel 2, or the GIF FIFO) each have their packet state; as transfers
;;; run to their end, one path's packets are never cut by another's.
;;; PATH3 is masked by GIF_MODE's M3R (bit 0) or by VIF1's MSKPATH3 (GIF_STAT's
;;; M3P, bit 1) [EEUM] "GIF_STAT", "MSKPATH3": the GIF takes no PATH3 data
;;; while masked, so a GIF channel started then waits, and starts when the mask
;;; goes: at GIF_MODE's write, or at VIF1's MSKPATH3 code that takes it away,
;;; inside the VIF1 transfer that carries it and before the codes after it
;;; ([PCSX2] Vif_Codes.cpp vifCode_MSKPATH3 calls gifInterrupt there). A game
;;; unmasks, waits with FLUSHA and draws with the textures PATH3 uploaded: run
;;; at the transfer's end, the uploads came after the draws that used them.
;;; A mask holds PATH3 between packets only: the one in progress goes to its
;;; end, the tag with EOP ([PCSX2] Gif_Unit.h Path3Masked; [PS2TEK]
;;; "MSKPATH3": the mask is applied to the next data block). A game's
;;; textures for a frame may be more than local memory has room for: it cuts
;;; them into packets for two buffers in turn, and VIF1's stream takes the mask
;;; away and sets it again at once, so that one packet fills one buffer beside
;;; the draws with the other's textures, and waits with FLUSHA before the next.
;;; The GIF channel stops there, STR set and no CIS (PATH3-HELD-P).
;;;
;;; Each MSKPATH3 0 lets one packet go at once. How many more go while VIF1
;;; leaves PATH3 unmasked is a matter of bus time, which is not modelled. OUR
;;; MODEL, from no source: the DMAC serves both channels in turn, so the next
;;; packet goes when VIF1 has taken as many quadwords as PATH3 sent, NOPs not
;;; counted (*PATH3-LEAD*). A mask that only NOPs part from its MSKPATH3 0 so
;;; lets one packet go, however many they are. What would refute it: a console
;;; that sends two short packets in a window of NOPs, or a program that draws
;;; in a window, without FLUSHA, with textures of a packet this holds back.
;;; VIF1's FLUSHA waits for all an unmasked PATH3 has to send ([PS2TEK]
;;; "FLUSHA"), and goes on when PATH3 is masked; what is left at the end of
;;; VIF1's transfer goes then (PATH3-FLUSH).
;;;
;;; Not modelled, each said once when a program meets it: GIF_MODE's M3R
;;; cleared by the EE with the channel waiting lets it run to its end before
;;; the EE's next instruction, so a mask the EE sets again holds nothing back
;;; ([PS2TEK] "GIF_MODE" has M3R apply when the GIF's DMA ends, [PCSX2] at the
;;; packet's end, as MSKPATH3); and intermittent mode (GIF_MODE's IMT), where
;;; PATH1 and PATH2 may cut PATH3's IMAGE data every 8 quadwords. A PATH3
;;; packet goes whole here: the same picture, unless what cuts it writes the
;;; transfer's registers or draws with what it is filling.
;;;
;;; While PATH3 is masked the DMAC fills the GIF's FIFO (16 quadwords) and
;;; stalls: GIF_STAT says the waiting request (P3Q, bit 6) and the FIFO's
;;; count (FQC, bits 24-28), the quadwords the channel has to send up to 16
;;; (games wait for it before they start VIF1's side). The EE's own writes to
;;; the GIF FIFO still go through while masked (TODO: they wait on the
;;; console).

(declaim (type (unsigned-byte 1) *m3p*))
(defparameter *m3p* 0)                  ; VIF1's MSKPATH3

(defun path3-masked-p ()
  (or (logbitp 0 (io-reg #x10003010)) (= *m3p* 1)))

(declaim (type (unsigned-byte 1) *path3-beside*) (type (unsigned-byte 32) *path3-lead*))
(defparameter *path3-beside* 0)         ; 1: PATH3 goes on beside the VIF1 transfer that unmasked it
(defparameter *path3-lead* 0)           ; then the quadwords it sent that VIF1 has not matched yet

(defun path3-held-p ()
  "PATH3 starts no packet now: it is between two, and masked or ahead of VIF1"
  (and (ps2-gif-idle-p 3)
       (or (path3-masked-p) (and (= *path3-beside* 1) (> *path3-lead* 0)))))

(defun path3-unmasked ()
  "the mask went: the GIF channel that waited for it goes on"
  (when (and (not (path3-masked-p)) (logbitp 8 (d-chcr 2)))
    (dma-start 2))
  nil)

(defun path3-beside-vif1 ()
  "VIF1's MSKPATH3 took its mask away: PATH3 sends a packet, the next ones as VIF1 takes its quadwords"
  (setq *path3-beside* 1 *path3-lead* 0)
  (path3-unmasked)
  nil)

(defun path3-flush ()
  "VIF1 waits for PATH3, or has no more to take: what an unmasked PATH3 still has to send goes"
  (setq *path3-beside* 0 *path3-lead* 0)
  (path3-unmasked)
  nil)

(defun path3-sent (n)
  "the GIF channel sent N quadwords"
  (declare (type (unsigned-byte 32) n))
  (when (= *path3-beside* 1)
    (setq *path3-lead* (wrap 32 (+ *path3-lead* n))))
  nil)

(defun path3-vif1-took ()
  "VIF1's channel sent a quadword: PATH3's lead is one less, and when it is gone its next packet goes"
  (when (> *path3-lead* 0)
    (setq *path3-lead* (- *path3-lead* 1))
    (when (= *path3-lead* 0)
      (path3-unmasked)))
  nil)

(declaim (type (simple-array (unsigned-byte 8) (1)) *gif-dummy*))
(defparameter *gif-dummy* (make-array 1 :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *gif1* (make-gif))
(defvar *gif2* (make-gif))
(defvar *gif3* (make-gif))

(defun ps2-gs-step (path lo hi)
  "PS2-GS :STREAM unit item body: process one GIF quadword (LO, HI) on PATH (1..3)"
  (declare (type (unsigned-byte 64) path lo hi))
  (case (wrap 8 path)
    (1 (gif-qword *gif1* *gsm* lo hi))
    (2 (gif-qword *gif2* *gsm* lo hi))
    (t (gif-qword *gif3* *gsm* lo hi)))
  nil)

(defun ps2-gs-step-batch (n path-arr lo-arr hi-arr)
  "PS2-GS :STREAM unit bulk batch body: process N queued GIF quadwords directly on the worker"
  (declare (type (unsigned-byte 32) n)
           (type (simple-array (unsigned-byte 64) (1024)) path-arr lo-arr hi-arr))
  (let ((g *gsm*) (g1 *gif1*) (g2 *gif2*) (g3 *gif3*))
    (dotimes (i n)
      (let ((p (wrap 8 (aref path-arr i)))
            (lo (aref lo-arr i))
            (hi (aref hi-arr i)))
        (declare (type (unsigned-byte 8) p) (type (unsigned-byte 64) lo hi))
        (case p
          (1 (gif-qword g1 g lo hi))
          (2 (gif-qword g2 g lo hi))
          (t (gif-qword g3 g lo hi))))))
  nil)

(defun gs-shadow-copy-one (idx f)
  (declare (type (unsigned-byte 8) idx) (type isa.gs:gif f))
  (setf (aref *gs-sh-active* idx) (isa.gs::gif-active f)
        (aref *gs-sh-eop* idx) (isa.gs::gif-eop f)
        (aref *gs-sh-flg* idx) (isa.gs::gif-flg f)
        (aref *gs-sh-nreg* idx) (isa.gs::gif-nreg f)
        (aref *gs-sh-ri* idx) (isa.gs::gif-ri f)
        (aref *gs-sh-nloop* idx) (isa.gs::gif-nloop f)
        (aref *gs-sh-regs* idx) (isa.gs::gif-regs f))
  nil)

(defun gs-shadow-ensure ()
  "initialize main-thread GIF shadow framing from *GIF1*/*GIF2*/*GIF3* when clean (after sync or reset)"
  (when (= *gs-sh-dirty* 0)
    (gs-shadow-copy-one 0 *gif1*)
    (gs-shadow-copy-one 1 *gif2*)
    (gs-shadow-copy-one 2 *gif3*)
    (setq *gs-sh-dirty* 1))
  nil)

(defun gs-shadow-idle-p (idx)
  (declare (type (unsigned-byte 8) idx))
  (and (= (aref *gs-sh-active* idx) 0) (= (aref *gs-sh-eop* idx) 1)))

(defun ps2-gif-idle-p (path)
  "between packets on PATH (1..3): shadow-tracked when PS2-GS is threaded, else *GIF1*/*GIF2*/*GIF3* directly"
  (declare (type (unsigned-byte 8) path))
  (if (and (ps2-gs-threaded-p) (= *gs-sh-dirty* 1))
      (gs-shadow-idle-p (- path 1))
      (case path
        (1 (gif-idle-p *gif1*))
        (2 (gif-idle-p *gif2*))
        (t (gif-idle-p *gif3*)))))

(defun gs-shadow-take-tag (idx lo hi)
  (declare (type (unsigned-byte 8) idx) (type (unsigned-byte 64) lo hi))
  (let* ((nloop (ldb (byte 15 0) lo))
         (eop (ldb (byte 1 15) lo))
         (flg (ldb (byte 2 58) lo))
         (cnt (ldb (byte 4 60) lo))
         (nreg (if (= cnt 0) 16 cnt)))
    (declare (type (unsigned-byte 32) nloop) (type (unsigned-byte 8) eop flg cnt nreg))
    (setf (aref *gs-sh-eop* idx) eop
          (aref *gs-sh-flg* idx) flg
          (aref *gs-sh-nreg* idx) nreg
          (aref *gs-sh-regs* idx) hi
          (aref *gs-sh-ri* idx) 0
          (aref *gs-sh-nloop* idx) nloop
          (aref *gs-sh-active* idx) (if (= nloop 0) 0 1)))
  nil)

(defun gs-shadow-advance (idx)
  (declare (type (unsigned-byte 8) idx))
  (let ((ri (+ (aref *gs-sh-ri* idx) 1)))
    (declare (type (unsigned-byte 8) ri))
    (if (>= ri (aref *gs-sh-nreg* idx))
        (let ((nl (- (aref *gs-sh-nloop* idx) 1)))
          (declare (type (unsigned-byte 32) nl))
          (setf (aref *gs-sh-ri* idx) 0 (aref *gs-sh-nloop* idx) nl)
          (when (= nl 0) (setf (aref *gs-sh-active* idx) 0)))
        (setf (aref *gs-sh-ri* idx) ri)))
  nil)

(defun gs-shadow-step (idx lo hi)
  "mirror one GIF-QWORD on main-thread shadow path IDX (0..2) and note SIGNAL/FINISH/LABEL A+D writes"
  (declare (type (unsigned-byte 8) idx) (type (unsigned-byte 64) lo hi))
  (if (= (aref *gs-sh-active* idx) 0)
      (gs-shadow-take-tag idx lo hi)
      (case (aref *gs-sh-flg* idx)
        (0 (let ((d (ldb (byte 4 (ash (aref *gs-sh-ri* idx) 2)) (aref *gs-sh-regs* idx))))
             (declare (type (unsigned-byte 8) d))
             (when (= d 14)
               (let ((addr (ldb (byte 8 0) hi)))
                 (declare (type (unsigned-byte 8) addr))
                 (when (or (= addr #x60) (= addr #x61) (= addr #x62))
                   (setq *ps2-gs-event-pending* 1)))))
           (gs-shadow-advance idx))
        (1 (gs-shadow-advance idx)
           (when (= (aref *gs-sh-active* idx) 1)
             (gs-shadow-advance idx)))
        (t (let ((nl (- (aref *gs-sh-nloop* idx) 1)))
             (declare (type (unsigned-byte 32) nl))
             (setf (aref *gs-sh-nloop* idx) nl)
             (when (= nl 0) (setf (aref *gs-sh-active* idx) 0))))))
  nil)

(defun ps2-gif-stage-bulk (path ea qwc stop-on-idle)
  "Stage up to QWC contiguous little-endian quadwords from flat address EA onto PS2-GS for PATH (1..3),
   mirroring GIF-QWORDS-BULK's framing on the main-thread shadow state and flagging SIGNAL/FINISH/LABEL.
   When STOP-ON-IDLE is 1, stop at the first packet boundary after consuming >= 1 quadword -> qwords staged."
  (declare (type (unsigned-byte 8) path) (type (unsigned-byte 64) ea)
           (type (unsigned-byte 32) qwc) (type (unsigned-byte 1) stop-on-idle))
  (gs-shadow-ensure)
  (let ((idx (- path 1)) (cur ea) (done 0) (p64 path))
    (declare (type (unsigned-byte 8) idx) (type (unsigned-byte 64) cur p64)
             (type (unsigned-byte 32) done))
    (loop while (< done qwc) do
      (if (= (aref *gs-sh-active* idx) 0)
          (progn
            (when (and (= stop-on-idle 1) (= (aref *gs-sh-eop* idx) 1) (> done 0))
              (return done))
            (let ((lo (qword-lo cur)) (hi (qword-hi cur)))
              (declare (type (unsigned-byte 64) lo hi))
              (setq cur (+ cur 16) done (+ done 1))
              (gs-shadow-take-tag idx lo hi)
              (ps2-gs-stage p64 lo hi)))
          (let ((rem (- qwc done)) (flg (aref *gs-sh-flg* idx)))
            (declare (type (unsigned-byte 32) rem) (type (unsigned-byte 8) flg))
            (case flg
              (0 (let ((nreg (aref *gs-sh-nreg* idx)) (regs (aref *gs-sh-regs* idx))
                       (ri (aref *gs-sh-ri* idx)) (nloop (aref *gs-sh-nloop* idx)))
                   (declare (type (unsigned-byte 8) nreg ri) (type (unsigned-byte 64) regs)
                            (type (unsigned-byte 32) nloop))
                   (let* ((avail (+ (* (- nloop 1) nreg) (- nreg ri)))
                          (k (min rem avail)))
                     (declare (type (unsigned-byte 32) avail k))
                     (dotimes (i k)
                       (let ((d (ldb (byte 4 (ash ri 2)) regs))
                             (lo (qword-lo cur)) (hi (qword-hi cur)))
                         (declare (type (unsigned-byte 8) d) (type (unsigned-byte 64) lo hi))
                         (setq cur (+ cur 16))
                         (when (= d 14)
                           (let ((addr (ldb (byte 8 0) hi)))
                             (declare (type (unsigned-byte 8) addr))
                             (when (or (= addr #x60) (= addr #x61) (= addr #x62))
                               (setq *ps2-gs-event-pending* 1))))
                         (ps2-gs-stage p64 lo hi))
                       (setq ri (+ ri 1))
                       (when (= ri nreg)
                         (setq ri 0 nloop (- nloop 1))))
                     (setq done (+ done k))
                     (setf (aref *gs-sh-ri* idx) ri (aref *gs-sh-nloop* idx) nloop)
                     (when (= nloop 0) (setf (aref *gs-sh-active* idx) 0)))))
              (1 (let* ((nreg (aref *gs-sh-nreg* idx)) (ri (aref *gs-sh-ri* idx)) (nloop (aref *gs-sh-nloop* idx))
                        (rem-writes (+ (* (- nloop 1) nreg) (- nreg ri)))
                        (k (min rem (ash (+ rem-writes 1) -1))))
                   (declare (type (unsigned-byte 8) nreg ri)
                            (type (unsigned-byte 32) nloop rem-writes k))
                   (dotimes (i k)
                     (let ((lo (qword-lo cur)) (hi (qword-hi cur)))
                       (declare (type (unsigned-byte 64) lo hi))
                       (setq cur (+ cur 16))
                       (ps2-gs-stage p64 lo hi))
                     (setq ri (+ ri 1))
                     (when (= ri nreg) (setq ri 0 nloop (- nloop 1)))
                     (when (> nloop 0)
                       (setq ri (+ ri 1))
                       (when (= ri nreg) (setq ri 0 nloop (- nloop 1)))))
                   (setq done (+ done k))
                   (setf (aref *gs-sh-ri* idx) ri (aref *gs-sh-nloop* idx) nloop)
                   (when (= nloop 0) (setf (aref *gs-sh-active* idx) 0))))
              (t (let ((k (min rem (aref *gs-sh-nloop* idx))))
                   (declare (type (unsigned-byte 32) k))
                   (dotimes (i k)
                     (let ((lo (qword-lo cur)) (hi (qword-hi cur)))
                       (declare (type (unsigned-byte 64) lo hi))
                       (setq cur (+ cur 16))
                       (ps2-gs-stage p64 lo hi)))
                   (setq done (+ done k))
                   (let ((nl (- (aref *gs-sh-nloop* idx) k)))
                     (declare (type (unsigned-byte 32) nl))
                     (setf (aref *gs-sh-nloop* idx) nl)
                     (when (= nl 0) (setf (aref *gs-sh-active* idx) 0)))))))))
    done))

(defun gif-path-qword (path lo hi)
  "a quadword on PATH (1, 2, 3) into the GS"
  (declare (type (unsigned-byte 8) path) (type (unsigned-byte 64) lo hi))
  (if (and (ps2-gs-threaded-p) (not (gs-any-tracing-p)))
      (progn
        (gs-shadow-ensure)
        (gs-shadow-step (- path 1) lo hi)
        (ps2-gs-stage path lo hi))
      (progn
        (ps2-gs-sync-all)
        (when (gif-tracing-p) (gif-traced path lo hi))
        (case path
          (1 (gif-qword *gif1* *gsm* lo hi))
          (2 (gif-qword *gif2* *gsm* lo hi))
          (t (gif-qword *gif3* *gsm* lo hi)))))
  nil)

(defun gif-channel-qwords (limit)
  "the quadwords the GIF channel has still to send, up to LIMIT: those left at MADR, then in chain mode its
   tags' from TADR on (cnt, next, ref, refs, call and ret followed, a channel stopped inside a call from CHCR's
   ASP and its return addresses; refe and end the last, an IRQ tag with TIE too), read without running it"
  (declare (type (unsigned-byte 32) limit))
  (let ((n (d-qwc 2)) (tadr (d-tadr 2)) (ret0 (dreg 2 #x40)) (ret1 (dreg 2 #x50))
        (depth (min 2 (ldb (byte 2 4) (d-chcr 2)))) (tags 0))
    (declare (type (unsigned-byte 32) n tadr ret0 ret1 depth tags))
    (when (and (= (ldb (byte 2 2) (d-chcr 2)) 1) (not (logbitp 2 *dma-chain-last*)))
      (loop while (and (< n limit) (< tags 64)) do
        (let* ((lo (qword-lo (dma-flat tadr))) (qwc (ldb (byte 16 0) lo)) (id (ldb (byte 3 28) lo))
               (addr (ldb (byte 31 32) lo)) (after (wrap 32 (+ tadr 16 (* 16 qwc)))))
          (setq n (+ n qwc) tags (+ tags 1))
          (when (and (logbitp 31 lo) (logbitp 7 (d-chcr 2))) (return))
          (case id
            (1 (setq tadr after))
            (2 (setq tadr addr))
            ((3 4) (setq tadr (wrap 32 (+ tadr 16))))
            (5 (if (= depth 0) (setq ret0 after) (setq ret1 after))
               (setq depth (min 2 (+ depth 1)) tadr addr))
            (6 (if (= depth 0)
                   (return)
                   (progn (setq tadr (if (= depth 2) ret1 ret0) depth (- depth 1)))))
            (t (return))))))
    (min n limit)))

(defun gif-stat ()
  "GIF_STAT: M3R and IMT from GIF_MODE, M3P from VIF1's MSKPATH3; with the GIF channel waiting for the mask, P3Q and
   the FIFO's count (FQC); else idle (transfers run to their end)"
  (logior (logand (io-reg #x10003010) 5) (ash *m3p* 1)
          (if (and (path3-masked-p) (logbitp 8 (d-chcr 2)))
              (logior #x40 (ash (gif-channel-qwords 16) 24))
              0)))

(defun gif-mode-written (old v)
  "GIF_MODE written V over OLD"
  (declare (type (unsigned-byte 32) old v))
  (when (and (logbitp 0 old) (not (logbitp 0 v)) (= *m3p* 0) (logbitp 8 (d-chcr 2)))
    (gif-say-once 4 "gif: GIF_MODE's M3R cleared with the GIF channel waiting: the channel runs to its end at once, "
                  "so a mask set again holds none of its packets back (said once)"))
  (when (logbitp 2 v)
    (gif-say-once 2 "gif: GIF_MODE's IMT: intermittent mode is not modelled, a PATH3 packet goes whole (said once)"))
  (path3-unmasked)
  nil)

;; the GIF's words from 10003000h are kept in *IO*; GIF_CTRL's RST and GIF_MODE do something
(defdevice gif :size #x800 :rest (io-reg (+ #x3000 off)) :rest-write ((setf (io-reg (+ #x3000 off)) v)))
(defdevreg gif ctrl #x00 :place (io-reg #x10003000)
  :write ((when (logbitp 0 v)
            (ps2-gs-sync-all)
            (gif-reset *gif1*) (gif-reset *gif2*) (gif-reset *gif3*))
          (when (logbitp 3 v)
            (gif-say-once 128 "gif: GIF_CTRL's PSE: the GIF's stop is not modelled, transfers go on (said once)"))))
(defdevreg gif mode #x10 :place (io-reg #x10003010) :write ((gif-mode-written old v)))
(define-device-access gif :read gif-word-read :write gif-word-write)

(defun gif-reg-write (p v)
  (declare (type (unsigned-byte 32) p v))
  (if (= (logand p 3) 0)
      (gif-word-write (logand p #x7FF) v)
      (setf (io-reg p) v))
  nil)
