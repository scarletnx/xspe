;;;; imp.lisp - BBN 1822 ARPANET IMP host interface (IMP11-A/B & KA10/KS10/H316).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [BBN-1822] (BBN Report No. 1822) and [SIMH] (PDP11/pdp11_imp.c,
;;;; PDP10/ka10_imp.c):
;;;;   - Full-duplex host-to-IMP and IMP-to-host message framing up to 1008
;;;;     bytes (1822 max 8063 bits + 96-bit extended leader / 32-bit old leader).
;;;;   - IMP11-A/B UNIBUS DMA registers: WCSR (+00), WWC (+02), WBA (+04),
;;;;     WDB (+06), RCSR (+08), RWC (+0A), RBA (+0C), RDB (+0E).
;;;;   - PIO word helpers (IMP-PIO-SEND-WORD / IMP-PIO-RECV-WORD / IMP-PIO-EOM)
;;;;     for KA10, KS10, and Honeywell H316 host interfaces.
;;;;   - Host Ready / IMP Ready lines, NOP handshake, and automatic RFNM
;;;;     (Ready For Next Message, type 5) synthesis on regular messages (type 0).

(in-package :dev.net.imp)

(defconstant +imp-max-msg+ 2048)
(defconstant +imp-qslots+ 8)

;; BBN 1822 message types ([BBN-1822] Section 3)
(defconstant +imp-msg-regular+      0)   ; Regular message
(defconstant +imp-msg-err-ldr+      1)   ; Error in leader
(defconstant +imp-msg-going-down+   2)   ; IMP going down
(defconstant +imp-msg-nop+          4)   ; No-op / padding handshake
(defconstant +imp-msg-rfnm+         5)   ; Ready For Next Message
(defconstant +imp-msg-dead-host+    6)   ; Dead host status
(defconstant +imp-msg-dest-unreach+ 7)   ; Destination host/IMP dead
(defconstant +imp-msg-err-data+     8)   ; Error in data
(defconstant +imp-msg-incomplete+   9)   ; Incomplete transmission
(defconstant +imp-msg-reset+       10)   ; Interface reset

;; WCSR / RCSR bits ([SIMH] pdp11_imp.c)
(defconstant +csr-go+    #x0001)
(defconstant +csr-eom+   #x0002)         ; WCSR: send EOM at end of DMA
(defconstant +csr-hrdy+  #x0004)         ; Host Ready
(defconstant +csr-mclr+  #x0008)         ; Master Clear
(defconstant +csr-ie+    #x0040)         ; Interrupt Enable
(defconstant +csr-rdy+   #x0080)         ; Transfer Ready / Done
(defconstant +csr-reom+  #x0100)         ; RCSR: End of Message received
(defconstant +csr-irdy+  #x0400)         ; IMP Ready
(defconstant +csr-iwr+   #x0800)         ; IMP Was Ready (latch)
(defconstant +csr-err+   #x8000)         ; Composite Error

(defstruct (imp (:include dev))
  ;; IMP11-A/B registers
  (wcsr #x0480 :type u16)                ; IRDY | RDY
  (wwc 0 :type u16)
  (wba 0 :type u16)
  (wdb 0 :type u16)
  (rcsr #x0480 :type u16)                ; IRDY | RDY
  (rwc 0 :type u16)
  (rba 0 :type u16)
  (rdb 0 :type u16)
  ;; Control lines & options
  (host-ready 0 :type u32)
  (imp-ready 1 :type u32)
  (imp-was-ready 0 :type u32)
  (loopback 0 :type u32)
  (auto-rfnm 1 :type u32)
  ;; Outgoing (Host -> IMP) assembly buffer
  (tx-buf (make-array 2048 :element-type 'u8 :initial-element 0) :type (simple-array u8 (2048)))
  (tx-len 0 :type u32)
  ;; Incoming (IMP -> Host) message FIFO (8 slots x 2048 bytes flattened = 16384 bytes)
  (rx-pool (make-array 16384 :element-type 'u8 :initial-element 0) :type (simple-array u8 (16384)))
  (rx-lens (make-array 8 :element-type 'u32 :initial-element 0) :type (simple-array u32 (8)))
  (rx-head 0 :type u32)
  (rx-cnt 0 :type u32)
  (rx-pos 0 :type u32)                   ; Read cursor inside head message
  (tx-msgs 0 :type u64)
  (rx-msgs 0 :type u64))

;;; ---- DMA & TX Hooks -------------------------------------------------------------------------

(declaim (notinline imp-dma-read8 imp-dma-write8 imp-tx-hook))

(defun imp-dma-read8 (im pa)
  (declare (type imp im) (type u64 pa) (ignore im))
  (dev-dma-read8 pa))

(defun imp-dma-write8 (im pa v)
  (declare (type imp im) (type u64 pa) (type u32 v) (ignore im))
  (dev-dma-write8 pa (logand v #xFF))
  nil)

(defun imp-tx-hook (im len)
  "Called when a complete 1822 Host->IMP message of LEN bytes is ready in (imp-tx-buf im)."
  (declare (type imp im) (type u32 len) (ignore im len))
  nil)

;;; ---- Status, Ready Lines & Interrupts -------------------------------------------------------

(defun imp-update-irq (im)
  (declare (type imp im))
  (let ((w-irq (and (logbitp 6 (imp-wcsr im)) (logbitp 7 (imp-wcsr im))))
        (r-irq (and (logbitp 6 (imp-rcsr im)) (logbitp 7 (imp-rcsr im)))))
    (setf (dev-irq im) (if (or w-irq r-irq) 1 0)))
  nil)

(defun imp-irq-p (im)
  (declare (type imp im))
  (if (/= (dev-irq im) 0) 1 0))

(defun imp-host-ready-p (im)
  (declare (type imp im))
  (imp-host-ready im))

(defun imp-imp-ready-p (im)
  (declare (type imp im))
  (imp-imp-ready im))

(defun imp-rx-ready-p (im)
  (declare (type imp im))
  (if (> (imp-rx-cnt im) 0) 1 0))

(defun imp-set-imp-ready (im ready)
  (declare (type imp im) (type u32 ready))
  (let ((nr (if (/= ready 0) 1 0)))
    (declare (type u32 nr))
    (when (and (= (imp-imp-ready im) 1) (= nr 0))
      (setf (imp-imp-was-ready im) 1))
    (setf (imp-imp-ready im) nr))
  nil)

(defun imp-set-loopback (im en)
  (declare (type imp im) (type u32 en))
  (setf (imp-loopback im) (if (/= en 0) 1 0))
  nil)

(defun imp-set-auto-rfnm (im en)
  (declare (type imp im) (type u32 en))
  (setf (imp-auto-rfnm im) (if (/= en 0) 1 0))
  nil)

;;; ---- Incoming Message Queue & RFNM Synthesis ([BBN-1822]) -----------------------------------

(defun imp-receive (im buf len)
  "Enqueue an incoming 1822 IMP->Host message BUF[0..LEN) -> 1 accepted, 0 full/dropped."
  (declare (type imp im) (type (simple-array u8 (2048)) buf) (type u32 len))
  (when (or (>= (imp-rx-cnt im) +imp-qslots+) (= len 0) (> len +imp-max-msg+))
    (return-from imp-receive 0))
  (let* ((slot (logand (+ (imp-rx-head im) (imp-rx-cnt im)) (- +imp-qslots+ 1)))
         (base (* slot +imp-max-msg+))
         (pool (imp-rx-pool im)))
    (declare (type u32 slot base) (type (simple-array u8 (16384)) pool))
    (dotimes (i len) (setf (aref pool (+ base i)) (aref buf i)))
    (setf (aref (imp-rx-lens im) slot) len
          (imp-rx-cnt im) (+ (imp-rx-cnt im) 1)
          (imp-rx-msgs im) (+ (imp-rx-msgs im) 1))
    1))

(defun imp-synth-rfnm (im tbuf tlen)
  "Synthesize a BBN 1822 Ready-For-Next-Message (type 5) matching the transmitted leader."
  (declare (type imp im) (type (simple-array u8 (2048)) tbuf) (type u32 tlen))
  (let ((rfnm (make-array 2048 :element-type 'u8 :initial-element 0)))
    (if (and (>= tlen 12) (= (logand (aref tbuf 0) #x0F) #x0F))
        ;; 96-bit extended 1822 leader (format = 0Fh, msg type at byte 3)
        (progn
          (dotimes (i 12) (setf (aref rfnm i) (aref tbuf i)))
          (setf (aref rfnm 3) +imp-msg-rfnm+)
          (imp-receive im rfnm 12))
        ;; 32-bit old 1822 leader (msg type in byte 0 bits 3:0)
        (when (>= tlen 4)
          (dotimes (i 4) (setf (aref rfnm i) (aref tbuf i)))
          (setf (aref rfnm 0) (logior (logand (aref tbuf 0) #xF0) +imp-msg-rfnm+))
          (imp-receive im rfnm 4))))
  nil)

(defun imp-complete-tx (im)
  "Finalize current Host->IMP message on EOM."
  (declare (type imp im))
  (let ((len (imp-tx-len im))
        (tbuf (imp-tx-buf im)))
    (declare (type u32 len) (type (simple-array u8 (2048)) tbuf))
    (when (> len 0)
      (setf (imp-tx-msgs im) (+ (imp-tx-msgs im) 1))
      (imp-tx-hook im len)
      (when (/= (imp-loopback im) 0)
        (imp-receive im tbuf len))
      ;; Auto-RFNM for regular messages (type 0) when IMP ready
      (when (and (/= (imp-auto-rfnm im) 0) (/= (imp-imp-ready im) 0))
        (let ((mtype (if (and (>= len 12) (= (logand (aref tbuf 0) #x0F) #x0F))
                         (aref tbuf 3)
                         (logand (aref tbuf 0) #x0F))))
          (declare (type u32 mtype))
          (when (= mtype +imp-msg-regular+)
            (imp-synth-rfnm im tbuf len)))))
    (setf (imp-tx-len im) 0))
  nil)

;;; ---- PIO Word Interface (KA10 / KS10 / H316) ------------------------------------------------

(defun imp-pio-send-word (im word)
  "Append one 16-bit big-endian 1822 word to outgoing message."
  (declare (type imp im) (type u32 word))
  (let ((p (imp-tx-len im))
        (tbuf (imp-tx-buf im)))
    (declare (type u32 p) (type (simple-array u8 (2048)) tbuf))
    (when (<= (+ p 2) +imp-max-msg+)
      (setf (aref tbuf p) (ldb (byte 8 8) word)
            (aref tbuf (+ p 1)) (logand word #xFF)
            (imp-tx-len im) (+ p 2))))
  nil)

(defun imp-pio-eom (im)
  "Signal End-Of-Message on PIO transmit stream."
  (declare (type imp im))
  (imp-complete-tx im)
  nil)

(defun imp-pio-recv-word (im)
  "Read next 16-bit big-endian word from head incoming message; sets RCSR.REOM at end."
  (declare (type imp im))
  (when (= (imp-rx-cnt im) 0) (return-from imp-pio-recv-word 0))
  (let* ((h (imp-rx-head im))
         (mlen (aref (imp-rx-lens im) h))
         (pos (imp-rx-pos im))
         (base (* h +imp-max-msg+))
         (pool (imp-rx-pool im))
         (hi (if (< pos mlen) (aref pool (+ base pos)) 0))
         (lo (if (< (+ pos 1) mlen) (aref pool (+ base pos 1)) 0))
         (w (logior (ash hi 8) lo))
         (npos (+ pos 2)))
    (declare (type u32 h mlen pos base hi lo w npos) (type (simple-array u8 (16384)) pool))
    (if (>= npos mlen)
        (setf (imp-rx-head im) (logand (+ h 1) (- +imp-qslots+ 1))
              (imp-rx-cnt im) (- (imp-rx-cnt im) 1)
              (imp-rx-pos im) 0
              (imp-rcsr im) (logior (imp-rcsr im) +csr-reom+))
        (setf (imp-rx-pos im) npos
              (imp-rcsr im) (logand (imp-rcsr im) (lognot +csr-reom+))))
    (setf (imp-rdb im) (logand w #xFFFF))
    w))

;;; ---- IMP11-A/B DMA Operations ---------------------------------------------------------------

(defun imp-exec-tx-dma (im)
  (declare (type imp im))
  (let* ((wcsr (imp-wcsr im))
         (wc (logand (- #x10000 (imp-wwc im)) #xFFFF))
         (words (if (= wc 0) #x10000 wc))
         (pa (logior (ash (ldb (byte 2 4) wcsr) 16) (logand (imp-wba im) #xFFFE)))
         (tbuf (imp-tx-buf im))
         (pos (imp-tx-len im)))
    (declare (type u32 wcsr wc words pos) (type u64 pa) (type (simple-array u8 (2048)) tbuf))
    (dotimes (w words)
      (let ((b0 (imp-dma-read8 im (+ pa (* w 2))))
            (b1 (imp-dma-read8 im (+ pa (* w 2) 1))))
        (declare (type u32 b0 b1))
        (when (<= (+ pos 2) +imp-max-msg+)
          (setf (aref tbuf pos) b1 (aref tbuf (+ pos 1)) b0 pos (+ pos 2)))))
    (setf (imp-tx-len im) pos
          (imp-wba im) (logand (+ pa (* words 2)) #xFFFE)
          (imp-wwc im) 0
          (imp-wcsr im) (logior (logand wcsr #xFFFE) +csr-rdy+))
    (when (logbitp 1 wcsr) (imp-complete-tx im))
    (imp-update-irq im))
  nil)

(defun imp-exec-rx-dma (im)
  (declare (type imp im))
  (when (= (imp-rx-cnt im) 0)
    (setf (imp-rcsr im) (logand (imp-rcsr im) #xFF7E))
    (imp-update-irq im)
    (return-from imp-exec-rx-dma nil))
  (let* ((rcsr (imp-rcsr im))
         (wc (logand (- #x10000 (imp-rwc im)) #xFFFF))
         (words (if (= wc 0) #x10000 wc))
         (pa (logior (ash (ldb (byte 2 4) rcsr) 16) (logand (imp-rba im) #xFFFE)))
         (h (imp-rx-head im))
         (mlen (aref (imp-rx-lens im) h))
         (pos (imp-rx-pos im))
         (base (* h +imp-max-msg+))
         (pool (imp-rx-pool im))
         (done-w 0)
         (eom 0))
    (declare (type u32 rcsr wc words h mlen pos base done-w eom)
             (type u64 pa) (type (simple-array u8 (16384)) pool))
    (loop while (< done-w words) do
      (when (>= pos mlen) (setq eom 1) (return))
      (let ((hi (aref pool (+ base pos)))
            (lo (if (< (+ pos 1) mlen) (aref pool (+ base pos 1)) 0)))
        (declare (type u32 hi lo))
        (imp-dma-write8 im (+ pa (* done-w 2)) lo)
        (imp-dma-write8 im (+ pa (* done-w 2) 1) hi)
        (setq pos (+ pos 2) done-w (+ done-w 1))
        (when (>= pos mlen) (setq eom 1) (return))))
    (if (/= eom 0)
        (setf (imp-rx-head im) (logand (+ h 1) (- +imp-qslots+ 1))
              (imp-rx-cnt im) (- (imp-rx-cnt im) 1)
              (imp-rx-pos im) 0)
        (setf (imp-rx-pos im) pos))
    (let ((rem (if (>= words done-w) (- words done-w) 0)))
      (declare (type u32 rem))
      (setf (imp-rba im) (logand (+ pa (* done-w 2)) #xFFFE)
            (imp-rwc im) (logand (- #x10000 rem) #xFFFF)
            (imp-rcsr im) (logior (logand rcsr #xFEFE) +csr-rdy+ (if (/= eom 0) +csr-reom+ 0))))
    (imp-update-irq im))
  nil)

;;; ---- Declarative 16-bit Register Map --------------------------------------------------------

(defdevice imp :size 16 :width 16 :order :le :lanes t :state (imp im :declared t)
  :rest 0)

(defdevreg imp wcsr #x00 :place (imp-wcsr im) :reset #x0480 :keep #x007F
  :read (logand (logior (logand (imp-wcsr im) #xF3FF)
                        (if (/= (imp-imp-ready im) 0) +csr-irdy+ 0)
                        (if (/= (imp-imp-was-ready im) 0) +csr-iwr+ 0))
                #xFFFF)
  :write ((setf (imp-host-ready im) (if (logbitp 2 (imp-wcsr im)) 1 0))
          (when (logbitp 3 written) (imp-reset im))
          (when (logbitp 0 written) (imp-exec-tx-dma im))
          (imp-update-irq im)))
(defdevreg imp wwc  #x02 :place (imp-wwc im))
(defdevreg imp wba  #x04 :place (imp-wba im) :keep #xFFFE)
(defdevreg imp wdb  #x06 :place (imp-wdb im)
  :write ((imp-pio-send-word im (imp-wdb im))
          (when (logbitp 1 (imp-wcsr im)) (imp-complete-tx im))))

(defdevreg imp rcsr #x08 :place (imp-rcsr im) :reset #x0480 :keep #x007F
  :read (logand (logior (logand (imp-rcsr im) #xF3FF)
                        (if (/= (imp-imp-ready im) 0) +csr-irdy+ 0)
                        (if (/= (imp-imp-was-ready im) 0) +csr-iwr+ 0))
                #xFFFF)
  :write ((setf (imp-host-ready im) (if (logbitp 2 (imp-rcsr im)) 1 0))
          (when (logbitp 3 written) (imp-reset im))
          (when (logbitp 0 written) (imp-exec-rx-dma im))
          (imp-update-irq im)))
(defdevreg imp rwc  #x0A :place (imp-rwc im))
(defdevreg imp rba  #x0C :place (imp-rba im) :keep #xFFFE)
(defdevreg imp rdb  #x0E :access :ro :read-acts t
  :read (imp-pio-recv-word im))

(define-device-access imp :read imp-read :write imp-write
  :parts (imp-read-part imp-write-part))

(defun imp-tick (im)
  (declare (type imp im))
  ;; Complete pending RX DMA if a message arrived while waiting
  (when (and (not (logbitp 7 (imp-rcsr im))) (> (imp-rx-cnt im) 0))
    (imp-exec-rx-dma im))
  nil)

(defun imp-reset (im)
  (declare (type imp im))
  (dev-reset im)
  (imp-registers-reset im)
  (setf (imp-host-ready im) 0 (imp-imp-was-ready im) 0
        (imp-tx-len im) 0 (imp-rx-head im) 0 (imp-rx-cnt im) 0 (imp-rx-pos im) 0)
  (imp-update-irq im)
  nil)
