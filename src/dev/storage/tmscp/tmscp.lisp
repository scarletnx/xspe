;;;; tmscp.lisp - DEC TMSCP / TQK50 / TQK70 / TU81 / TK50 / TK70 magnetic tape controller.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [DEC-TMSCP] (AA-EY64A-TK) and [SIMH] (PDP11/pdp11_tq.c):
;;;;   - UQSSP 2-register port: IP (+00) and SA (+02), 4-step init S1-S4,
;;;;     command and response descriptor rings.
;;;;   - TMSCP opcodes: ABORT (01h), GTCMD (02h), GUS (03h), SCC (04h),
;;;;     AVA (08h), ONL (09h), SUC (0Ah), ERASE (12h), FLU (13h),
;;;;     READ (21h), WRITE (22h), WTM (24h), POS/REW (25h).
;;;;   - SIMH .tap 4-byte record framing over DEV.STORAGE.BLK.

(in-package :dev.storage.tmscp)

(defconstant +tmscp-units+ 4)
(defconstant +tmscp-tk50+ 0)
(defconstant +tmscp-tk70+ 1)
(defconstant +tmscp-tu81+ 2)

(defconstant +tap-tm+  #x00000000)
(defconstant +tap-eom+ #xFFFFFFFF)
(defconstant +tap-max-rec+ 65536)

;; Init states & SA bits
(defconstant +st-s1+ 1)
(defconstant +st-s2+ 2)
(defconstant +st-s3+ 3)
(defconstant +st-s4+ 4)
(defconstant +st-up+ 5)
(defconstant +sa-s1+ #x0800)
(defconstant +sa-s2+ #x1000)
(defconstant +sa-s3+ #x2000)
(defconstant +sa-s4+ #x4000)
(defconstant +sa-err+ #x8000)

;; TMSCP opcodes ([DEC-TMSCP])
(defconstant +op-abo+ #x01)
(defconstant +op-gtc+ #x02)
(defconstant +op-gus+ #x03)
(defconstant +op-scc+ #x04)
(defconstant +op-ava+ #x08)
(defconstant +op-onl+ #x09)
(defconstant +op-suc+ #x0A)
(defconstant +op-ers+ #x12)
(defconstant +op-flu+ #x13)
(defconstant +op-rd+  #x21)
(defconstant +op-wr+  #x22)
(defconstant +op-wtm+ #x24)
(defconstant +op-pos+ #x25)
(defconstant +op-end+ #x80)

;; TMSCP modifiers for POS
(defconstant +md-rew+ #x0002)            ; Rewind
(defconstant +md-rev+ #x0008)            ; Reverse direction
(defconstant +md-obj+ #x0004)            ; Count objects vs tape marks

;; TMSCP status codes
(defconstant +st-suc+ #x0000)
(defconstant +st-cmd+ #x0001)
(defconstant +st-off+ #x0003)
(defconstant +st-avl+ #x0004)
(defconstant +st-wpr+ #x0006)
(defconstant +st-tmk+ #x000E)            ; Tape mark encountered
(defconstant +st-bot+ #x0010)            ; Beginning of tape
(defconstant +st-eom+ #x000F)            ; End of medium

(defconstant +rf-op+ 0)

(defstruct (tmscp (:include dev))
  (ctlr +tmscp-tk50+ :type u32)
  (state +st-s1+ :type u32)
  (sa #x0A47 :type u16)
  (s1-wr 0 :type u16)
  (ring-base 0 :type u32)
  (cmd-len 1 :type u32)
  (rsp-len 1 :type u32)
  (cmd-idx 0 :type u32)
  (rsp-idx 0 :type u32)
  (ie 0 :type u32)
  (vec 0 :type u32)
  (cflgs 0 :type u32)
  (blk0 (make-blk) :type blk)
  (blk1 (make-blk) :type blk)
  (blk2 (make-blk) :type blk)
  (blk3 (make-blk) :type blk)
  (present (make-array 4 :element-type 'u8 :initial-element 0) :type (simple-array u8 (4)))
  (online (make-array 4 :element-type 'u8 :initial-element 0) :type (simple-array u8 (4)))
  (wp (make-array 4 :element-type 'u8 :initial-element 0) :type (simple-array u8 (4)))
  (pos (make-array 4 :element-type 'u64 :initial-element 0) :type (simple-array u64 (4)))
  (obj (make-array 4 :element-type 'u32 :initial-element 0) :type (simple-array u32 (4)))
  (stage 0 :type u32))

;;; ---- DMA Hooks ------------------------------------------------------------------------------

(declaim (notinline tmscp-dma-read8 tmscp-dma-write8))

(defun tmscp-dma-read8 (c pa)
  (declare (type tmscp c) (type u64 pa) (ignore c))
  (dev-dma-read8 pa))

(defun tmscp-dma-write8 (c pa v)
  (declare (type tmscp c) (type u64 pa) (type u32 v) (ignore c))
  (dev-dma-write8 pa (logand v #xFF))
  nil)

(defun tq-rd16 (c pa)
  (declare (type tmscp c) (type u64 pa))
  (logior (tmscp-dma-read8 c pa) (ash (tmscp-dma-read8 c (+ pa 1)) 8)))

(defun tq-rd32 (c pa)
  (declare (type tmscp c) (type u64 pa))
  (logior (tq-rd16 c pa) (ash (tq-rd16 c (+ pa 2)) 16)))

(defun tq-wr16 (c pa v)
  (declare (type tmscp c) (type u64 pa) (type u32 v))
  (tmscp-dma-write8 c pa (logand v #xFF))
  (tmscp-dma-write8 c (+ pa 1) (ldb (byte 8 8) v))
  nil)

(defun tq-wr32 (c pa v)
  (declare (type tmscp c) (type u64 pa) (type u32 v))
  (tq-wr16 c pa v)
  (tq-wr16 c (+ pa 2) (ash v -16))
  nil)

;;; ---- .tap Helpers ---------------------------------------------------------------------------

(defun tq-tap-rd8 (m ea pos)
  (declare (type blk m) (type u32 ea) (type u64 pos))
  (blk-read m (ash pos -9) ea)
  (mem-read 8 (+ ea (logand pos 511))))

(defun tq-tap-wr8 (m ea pos v)
  (declare (type blk m) (type u32 ea v) (type u64 pos))
  (let ((bno (ash pos -9)))
    (declare (type u64 bno))
    (blk-read m bno ea)
    (mem-write 8 (+ ea (logand pos 511)) (logand v #xFF))
    (blk-write m bno ea))
  nil)

(defun tq-tap-rd32 (m ea pos)
  (declare (type blk m) (type u32 ea) (type u64 pos))
  (logior (tq-tap-rd8 m ea pos)
          (ash (tq-tap-rd8 m ea (+ pos 1)) 8)
          (ash (tq-tap-rd8 m ea (+ pos 2)) 16)
          (ash (tq-tap-rd8 m ea (+ pos 3)) 24)))

(defun tq-tap-wr32 (m ea pos v)
  (declare (type blk m) (type u32 ea v) (type u64 pos))
  (tq-tap-wr8 m ea pos (logand v #xFF))
  (tq-tap-wr8 m ea (+ pos 1) (ldb (byte 8 8) v))
  (tq-tap-wr8 m ea (+ pos 2) (ldb (byte 8 16) v))
  (tq-tap-wr8 m ea (+ pos 3) (ldb (byte 8 24) v))
  nil)

(defun tq-even (n)
  (declare (type u32 n))
  (logand (+ n 1) #xFFFFFFFE))

;;; ---- Unit Helpers ---------------------------------------------------------------------------

(defun tq-unit-blk (c u)
  (declare (type tmscp c) (type u32 u))
  (case (logand u 3)
    (0 (tmscp-blk0 c)) (1 (tmscp-blk1 c)) (2 (tmscp-blk2 c)) (t (tmscp-blk3 c))))

(defun tq-ensure-stage (c)
  (declare (type tmscp c))
  (when (= (tmscp-stage c) 0) (setf (tmscp-stage c) (stage-alloc 512)))
  (tmscp-stage c))

(defun tq-model (ct)
  (declare (type u32 ct))
  (case ct (#.+tmscp-tk50+ 3) (#.+tmscp-tk70+ 14) (#.+tmscp-tu81+ 5) (t 3)))

(defun tq-media-id (ct)
  "TMSCP 32-bit media ID ([SIMH] pdp11_tq.c *(unverified)*)."
  (declare (type u32 ct))
  (case ct
    (#.+tmscp-tk50+ #x6D68B032)
    (#.+tmscp-tk70+ #x6D68B046)
    (#.+tmscp-tu81+ #x6D695051)
    (t #x6D68B032)))

(defun tmscp-set-type (c ct)
  (declare (type tmscp c) (type u32 ct))
  (setf (tmscp-ctlr c) ct)
  nil)

(defun tmscp-attach (c u m)
  (declare (type tmscp c) (type u32 u) (type blk m))
  (when (< u +tmscp-units+)
    (blk-share (tq-unit-blk c u) m)
    (setf (aref (tmscp-present c) u) (if (blk-present-p m) 1 0)
          (aref (tmscp-online c) u) 0
          (aref (tmscp-pos c) u) 0
          (aref (tmscp-obj c) u) 0))
  nil)

(defun tmscp-detach (c u)
  (declare (type tmscp c) (type u32 u))
  (when (< u +tmscp-units+)
    (setf (aref (tmscp-present c) u) 0 (aref (tmscp-online c) u) 0 (aref (tmscp-pos c) u) 0))
  nil)

(defun tmscp-set-wp (c u wp)
  (declare (type tmscp c) (type u32 u wp))
  (when (< u +tmscp-units+) (setf (aref (tmscp-wp c) u) (if (/= wp 0) 1 0)))
  nil)

(defun tmscp-rewind (c u)
  (declare (type tmscp c) (type u32 u))
  (when (< u +tmscp-units+)
    (setf (aref (tmscp-pos c) u) 0 (aref (tmscp-obj c) u) 0))
  nil)

(defun tmscp-irq-p (c)
  (declare (type tmscp c))
  (if (/= (dev-irq c) 0) 1 0))

(defun tmscp-irq-vec (c)
  (declare (type tmscp c))
  (tmscp-vec c))

(defun tq-raise-irq (c)
  (declare (type tmscp c))
  (when (/= (tmscp-ie c) 0) (setf (dev-irq c) 1))
  nil)

;;; ---- Ring & Command Execution ---------------------------------------------------------------

(defun tq-put-rsp (c pkt-pa len)
  (declare (type tmscp c) (type u64 pkt-pa) (type u32 len))
  (let* ((idx (tmscp-rsp-idx c))
         (desc-pa (+ (tmscp-ring-base c) (* idx 4)))
         (desc (tq-rd32 c desc-pa)))
    (declare (type u32 idx desc) (type u64 desc-pa))
    (when (logbitp 31 desc)
      (let ((rpa (logand desc #x3FFFFE)))
        (declare (type u64 rpa))
        (when (/= rpa pkt-pa)
          (dotimes (i (min len 60))
            (tmscp-dma-write8 c (+ rpa i) (tmscp-dma-read8 c (+ pkt-pa i)))))
        (when (>= rpa 4)
          (tq-wr16 c (- rpa 4) len)
          (tq-wr16 c (- rpa 2) 0))
        (tq-wr32 c desc-pa (logior (logand desc #x3FFFFFFF) #x40000000))
        (setf (tmscp-rsp-idx c) (if (< (+ idx 1) (tmscp-rsp-len c)) (+ idx 1) 0))
        (tq-raise-irq c))))
  nil)

(defun tq-exec-cmd (c pkt-pa)
  (declare (type tmscp c) (type u64 pkt-pa))
  (let* ((cmdref (tq-rd32 c pkt-pa))
         (unit (tq-rd16 c (+ pkt-pa 4)))
         (op (tmscp-dma-read8 c (+ pkt-pa 8)))
         (mods (tq-rd16 c (+ pkt-pa 10)))
         (bcnt (tq-rd32 c (+ pkt-pa 12)))
         (buf-pa (logand (tq-rd32 c (+ pkt-pa 16)) #x3FFFFF))
         (tm-cnt (tq-rd32 c (+ pkt-pa 20)))
         (sts +st-suc+)
         (done-bcnt 0)
         (rsp-len 36)
         (ea (tq-ensure-stage c)))
    (declare (type u32 cmdref unit op mods bcnt tm-cnt sts done-bcnt rsp-len ea)
             (type u64 buf-pa))
    (dotimes (i 60) (tmscp-dma-write8 c (+ pkt-pa i) 0))
    (tq-wr32 c pkt-pa cmdref)
    (tq-wr16 c (+ pkt-pa 4) unit)
    (tmscp-dma-write8 c (+ pkt-pa 8) (logior op +op-end+))
    (cond
      ((= op +op-scc+)
       (setf (tmscp-cflgs c) (logand mods #xFFFF))
       (tq-wr16 c (+ pkt-pa 12) #x0001)
       (tq-wr16 c (+ pkt-pa 14) (tmscp-cflgs c))
       (tq-wr16 c (+ pkt-pa 16) 60)
       (tq-wr32 c (+ pkt-pa 20) (ash (tq-model (tmscp-ctlr c)) 8))
       (tq-wr32 c (+ pkt-pa 28) #x00010000) ; max byte count 64 KiB
       (setq rsp-len 36))
      ((= op +op-gus+)
       (if (or (>= unit +tmscp-units+) (= (aref (tmscp-present c) unit) 0))
           (setq sts +st-off+)
           (progn
             (setq sts (if (/= (aref (tmscp-online c) unit) 0) +st-suc+ +st-avl+))
             (tq-wr32 c (+ pkt-pa 20) (logior (ash (tq-model (tmscp-ctlr c)) 8) unit))
             (tq-wr32 c (+ pkt-pa 28) (tq-media-id (tmscp-ctlr c)))
             (tq-wr16 c (+ pkt-pa 36) #x0001)
             (setq rsp-len 44))))
      ((= op +op-onl+)
       (if (or (>= unit +tmscp-units+) (= (aref (tmscp-present c) unit) 0))
           (setq sts +st-off+)
           (progn
             (setf (aref (tmscp-online c) unit) 1)
             (tq-wr32 c (+ pkt-pa 20) (logior (ash (tq-model (tmscp-ctlr c)) 8) unit))
             (tq-wr32 c (+ pkt-pa 28) (tq-media-id (tmscp-ctlr c)))
             (tq-wr32 c (+ pkt-pa 36) #x00010000)
             (setq rsp-len 44))))
      ((= op +op-ava+)
       (when (< unit +tmscp-units+)
         (setf (aref (tmscp-online c) unit) 0 (aref (tmscp-pos c) unit) 0 (aref (tmscp-obj c) unit) 0))
       (setq sts +st-suc+ rsp-len 12))
      ((or (= op +op-suc+) (= op +op-abo+) (= op +op-gtc+) (= op +op-flu+))
       (setq sts +st-suc+ rsp-len 20))
      ((or (>= unit +tmscp-units+) (= (aref (tmscp-present c) unit) 0))
       (setq sts +st-off+))
      ((= (aref (tmscp-online c) unit) 0)
       (setq sts +st-avl+))
      ((= op +op-rd+)
       (let* ((m (tq-unit-blk c unit))
              (p (aref (tmscp-pos c) unit))
              (hdr (if (< (+ p 4) (blk-bytes m)) (tq-tap-rd32 m ea p) +tap-eom+)))
         (declare (type u64 p) (type u32 hdr))
         (cond
           ((= hdr +tap-tm+)
            (setf (aref (tmscp-pos c) unit) (+ p 4)
                  (aref (tmscp-obj c) unit) (+ (aref (tmscp-obj c) unit) 1))
            (setq sts +st-tmk+))
           ((= hdr +tap-eom+) (setq sts +st-eom+))
           (t
            (let* ((rlen (min (logand hdr #x00FFFFFF) +tap-max-rec+))
                   (copy (min rlen bcnt)))
              (declare (type u32 rlen copy))
              (dotimes (i copy) (tmscp-dma-write8 c (+ buf-pa i) (tq-tap-rd8 m ea (+ p 4 i))))
              (setf (aref (tmscp-pos c) unit) (+ p 4 (tq-even rlen) 4)
                    (aref (tmscp-obj c) unit) (+ (aref (tmscp-obj c) unit) 1))
              (setq done-bcnt copy sts +st-suc+))))))
      ((= op +op-wr+)
       (let ((m (tq-unit-blk c unit)))
         (if (or (/= (aref (tmscp-wp c) unit) 0) (not (blk-writable-p m)))
             (setq sts +st-wpr+)
             (let* ((p (aref (tmscp-pos c) unit))
                    (n (min bcnt +tap-max-rec+))
                    (en (tq-even n)))
               (declare (type u64 p) (type u32 n en))
               (tq-tap-wr32 m ea p n)
               (dotimes (i n) (tq-tap-wr8 m ea (+ p 4 i) (tmscp-dma-read8 c (+ buf-pa i))))
               (when (> en n) (tq-tap-wr8 m ea (+ p 4 n) 0))
               (tq-tap-wr32 m ea (+ p 4 en) n)
               (tq-tap-wr32 m ea (+ p 4 en 4) +tap-eom+)
               (setf (aref (tmscp-pos c) unit) (+ p 4 en 4)
                     (aref (tmscp-obj c) unit) (+ (aref (tmscp-obj c) unit) 1))
               (setq done-bcnt n sts +st-suc+)))))
      ((or (= op +op-wtm+) (= op +op-ers+))
       (let ((m (tq-unit-blk c unit)))
         (if (or (/= (aref (tmscp-wp c) unit) 0) (not (blk-writable-p m)))
             (setq sts +st-wpr+)
             (let ((p (aref (tmscp-pos c) unit)))
               (declare (type u64 p))
               (if (= op +op-wtm+)
                   (progn
                     (tq-tap-wr32 m ea p +tap-tm+)
                     (tq-tap-wr32 m ea (+ p 4) +tap-eom+)
                     (setf (aref (tmscp-pos c) unit) (+ p 4)
                           (aref (tmscp-obj c) unit) (+ (aref (tmscp-obj c) unit) 1)))
                   (tq-tap-wr32 m ea p +tap-eom+))
               (setq sts +st-suc+)))))
      ((= op +op-pos+)
       (let ((m (tq-unit-blk c unit)))
         (cond
           ((/= (logand mods +md-rew+) 0)
            (setf (aref (tmscp-pos c) unit) 0 (aref (tmscp-obj c) unit) 0)
            (setq sts +st-suc+))
           ((/= (logand mods +md-rev+) 0)
            (let ((rem (if (/= (logand mods +md-obj+) 0) bcnt tm-cnt)))
              (declare (type u32 rem))
              (loop while (> rem 0) do
                (let ((p (aref (tmscp-pos c) unit)))
                  (declare (type u64 p))
                  (when (< p 4) (setq sts +st-bot+) (return))
                  (let ((trl (tq-tap-rd32 m ea (- p 4))))
                    (declare (type u32 trl))
                    (if (= trl +tap-tm+)
                        (progn (setf (aref (tmscp-pos c) unit) (- p 4))
                               (setq rem (- rem 1))
                               (when (/= (logand mods +md-obj+) 0) (setq sts +st-tmk+) (return)))
                        (let ((step (+ 4 (tq-even (min (logand trl #x00FFFFFF) +tap-max-rec+)) 4)))
                          (declare (type u32 step))
                          (setf (aref (tmscp-pos c) unit) (if (>= p step) (- p step) 0))
                          (when (/= (logand mods +md-obj+) 0) (setq rem (- rem 1))))))))))
           (t
            (let ((rem (if (/= (logand mods +md-obj+) 0) bcnt tm-cnt)))
              (declare (type u32 rem))
              (loop while (> rem 0) do
                (let* ((p (aref (tmscp-pos c) unit))
                       (hdr (if (< (+ p 4) (blk-bytes m)) (tq-tap-rd32 m ea p) +tap-eom+)))
                  (declare (type u64 p) (type u32 hdr))
                  (cond
                    ((= hdr +tap-tm+)
                     (setf (aref (tmscp-pos c) unit) (+ p 4))
                     (setq rem (- rem 1))
                     (when (/= (logand mods +md-obj+) 0) (setq sts +st-tmk+) (return)))
                    ((= hdr +tap-eom+) (setq sts +st-eom+) (return))
                    (t
                     (let ((rlen (min (logand hdr #x00FFFFFF) +tap-max-rec+)))
                       (declare (type u32 rlen))
                       (setf (aref (tmscp-pos c) unit) (+ p 4 (tq-even rlen) 4))
                       (when (/= (logand mods +md-obj+) 0) (setq rem (- rem 1)))))))))))))
      (t
       (dev-refuse c +rf-op+ "tmscp: unsupported opcode " (hex op 2))
       (setq sts +st-cmd+ rsp-len 12)))
    (tq-wr16 c (+ pkt-pa 10) sts)
    (tq-wr32 c (+ pkt-pa 12) done-bcnt)
    (when (< unit +tmscp-units+)
      (tq-wr32 c (+ pkt-pa 24) (aref (tmscp-obj c) unit)))
    (tq-put-rsp c pkt-pa rsp-len))
  nil)

(defun tq-poll (c)
  (declare (type tmscp c))
  (when (= (tmscp-state c) +st-up+)
    (let ((cmd-base (+ (tmscp-ring-base c) (* (tmscp-rsp-len c) 4)))
          (budget (tmscp-cmd-len c)))
      (declare (type u64 cmd-base) (type u32 budget))
      (dotimes (step budget)
        (let* ((idx (tmscp-cmd-idx c))
               (desc-pa (+ cmd-base (* idx 4)))
               (desc (tq-rd32 c desc-pa)))
          (declare (type u32 idx desc) (type u64 desc-pa))
          (unless (logbitp 31 desc) (return))
          (let ((pkt-pa (logand desc #x3FFFFE)))
            (declare (type u64 pkt-pa))
            (tq-wr32 c desc-pa (logior (logand desc #x3FFFFFFF) #x40000000))
            (setf (tmscp-cmd-idx c) (if (< (+ idx 1) (tmscp-cmd-len c)) (+ idx 1) 0))
            (tq-exec-cmd c pkt-pa))))))
  nil)

;;; ---- 4-Step Initialization Handshake --------------------------------------------------------

(defun tq-init-start (c)
  (declare (type tmscp c))
  (setf (tmscp-state c) +st-s1+
        (tmscp-ie c) 0 (tmscp-vec c) 0
        (tmscp-cmd-idx c) 0 (tmscp-rsp-idx c) 0
        (dev-irq c) 0
        (tmscp-sa c) #x0A47)             ; S1 | QB | MP | OD | DI | NV
  nil)

(defun tq-sa-write (c v)
  (declare (type tmscp c) (type u32 v))
  (let ((w (logand v #xFFFF))
        (st (tmscp-state c)))
    (declare (type u32 w st))
    (cond
      ((= st +st-s1+)
       (if (logbitp 15 w)
           (progn
             (setf (tmscp-s1-wr c) w
                   (tmscp-cmd-len c) (ash 1 (ldb (byte 3 11) w))
                   (tmscp-rsp-len c) (ash 1 (ldb (byte 3 8) w))
                   (tmscp-ie c) (if (logbitp 7 w) 1 0)
                   (tmscp-vec c) (ash (logand w #x7F) 2)
                   (tmscp-state c) +st-s2+
                   (tmscp-sa c) (logior +sa-s2+ (logand w #x00FF)))
             (tq-raise-irq c))
           (setf (tmscp-sa c) (logior +sa-err+ 1))))
      ((= st +st-s2+)
       (setf (tmscp-ring-base c) (logand w #xFFFC)
             (tmscp-state c) +st-s3+
             (tmscp-sa c) (logior +sa-s3+ (ldb (byte 8 8) (tmscp-s1-wr c))))
       (tq-raise-irq c))
      ((= st +st-s3+)
       (setf (tmscp-ring-base c) (logior (tmscp-ring-base c) (ash (logand w #x003F) 16))
             (tmscp-state c) +st-s4+
             (tmscp-sa c) (logior +sa-s4+ (ash (tq-model (tmscp-ctlr c)) 4) 1))
       (tq-raise-irq c))
      ((= st +st-s4+)
       (when (logbitp 0 w)
         (setf (tmscp-state c) +st-up+ (tmscp-sa c) 0 (dev-irq c) 0)))))
  nil)

(defdevice tmscp :size 4 :width 16 :order :le :lanes t :state (tmscp c :declared t)
  :rest 0)

(defdevreg tmscp ip #x00 :access :ro :read-acts t
  :read (progn (tq-poll c) 0)
  :write ((tq-init-start c)))
(defdevreg tmscp sa #x02 :place (tmscp-sa c) :access :ro
  :write ((tq-sa-write c v)))

(define-device-access tmscp :read tmscp-read :write tmscp-write
  :parts (tmscp-read-part tmscp-write-part))

(defun tmscp-tick (c)
  (declare (type tmscp c) (ignore c))
  nil)

(defun tmscp-reset (c)
  (declare (type tmscp c))
  (dev-reset c)
  (dotimes (u +tmscp-units+)
    (setf (aref (tmscp-online c) u) 0))
  (tq-init-start c)
  nil)
