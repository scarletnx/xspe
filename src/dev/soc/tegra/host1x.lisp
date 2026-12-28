;;;; host1x.lisp - Tegra's host1x: its sync points and the channels, whose command DMA feeds the media engines.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The sync points of host1x ([HEKATE] bdk/soc/t210.h:
;;;; host1x at 5000_0000h, channel 0's sync block at 2100h, its sync point
;;;; registers from F80h in it; the T210 TRM "Host1x", not read here:
;;;; *unverified* beyond that use):
;;;;
;;;;   3080h + 4n SYNCPT_n (n < 192): the sync point's value, 32 bits;
;;;;   a write sets it
;;;;   3480h + 4n SYNCPT_INT_THRESH_n: the value whose reaching raises the
;;;;   interrupt that INT_ENABLE_CPU0 (3020h) lets through, its status at
;;;;   2F80h ([LINUXHOST1X] hw_host1x05_sync.h, dev.c's sync block at 2100h)
;;;;
;;;; A client increments a sync point (TH1X-INCR): the DC at each frame's
;;;; end while DC_CMD_CONT_SYNCPT_VSYNC enables it, and on a write of
;;;; DC_CMD_GENERAL_INCR_SYNCPT (the machine says which). The 192 sync
;;;; points are T210's count ([LINUXHOST1X] dev.c). The other registers of the sync
;;;; block hold what is written.
;;;;
;;;; The 14 channels lie 4000h apart, the sync block in the first one's window
;;;; ([LINUXHOST1X] dev.c, hw_host1x05_channel.h, cdma_hw.c):
;;;;
;;;;   14h DMASTART the push buffer's device address; 18h DMAPUT, 1Ch DMAGET
;;;;   and 20h DMAEND offsets in it; 24h DMACTRL: DMASTOP (1), DMAGETRST (2:
;;;;   GET becomes 0), with DMAINITGET (4) GET becomes PUT; 0h FIFOSTAT:
;;;;   CFEMPTY (bit 11) while the channel waits for nothing
;;;;
;;;; A channel that is not stopped takes the words from GET to PUT when either
;;;; register is written, and the opcodes in them (opcodes.h, HOST1X-CDMA
;;;; below) act at once: their time is not described. A GATHER's words are
;;;; read from the memory that it names. Every address is a device address
;;;; (TH1X-IOVA: the machine's SMMU). A method goes to the class that SETCLASS
;;;; chose: host1x's own (1: WAIT_SYNCPT and the wait bases,
;;;; hw_host1x05_uclass.h), or an engine's (TH1X-ENGINE-METHOD, the
;;;; machine's). A channel that waits for a sync point goes on when it is
;;;; reached. INCR_SYNCPT (0) is the same in all; its condition (15:8: at
;;;; once, or when the engine is done) makes no difference, since an engine
;;;; here is done when its method returns.
;;;; Not described: MLOCKs in the stream (the opcodes 14 are taken, and
;;;; nobody else holds one), the indirect registers (INDOFF).

(in-package :dev.soc.tegra)

(defconstant +host1x-syncpts+ 192)
(defconstant +host1x-bases+ 64)
(defconstant +host1x-mlocks+ 16)
(defconstant +host1x-intstatus+ #x2100)     ; HOST1X_SYNC_INTSTATUS (bit 30 = CPU0 syncpt IRQ, UNVERIFIED)
(defconstant +host1x-mlock0+ #x23C0)        ; HOST1X_SYNC_MLOCK_0..15 (0x2100 + 0x2C0, UNVERIFIED)
(defconstant +host1x-mlock-owner0+ #x2440)  ; HOST1X_SYNC_MLOCK_OWNER_0..15 (0x2100 + 0x340, UNVERIFIED)
(defconstant +host1x-base0+ #x2700)         ; HOST1X_SYNC_SYNCPT_BASE_0..63 (0x2100 + 0x600, UNVERIFIED)
(defconstant +host1x-cpu0-stat0+ #x2F80)    ; T210 SYNCPT_THRESH_CPU0_INT_STATUS_0..5 (0x2100 + 0xE80, UNVERIFIED)
(defconstant +host1x-int-dis0+ #x3000)      ; T210 SYNCPT_THRESH_INT_DISABLE_0..5 (0x2100 + 0xF00, UNVERIFIED)
(defconstant +host1x-int-en0+ #x3020)       ; T210 SYNCPT_THRESH_INT_ENABLE_CPU0_0..5 (0x2100 + 0xF20, UNVERIFIED)
(defconstant +host1x-int-stat0+ #x3040)     ; legacy SYNCPT_THRESH_CPU0_INT_STATUS_0..5 alias (kept for tests)
(defconstant +host1x-int-mask0+ #x3058)     ; legacy SYNCPT_THRESH_INT_MASK_0..5 alias (kept for tests)
(defconstant +host1x-cpu-incr0+ #x3060)     ; T210 SYNCPT_CPU_INCR_0..5 (0x2100 + 0xF60, UNVERIFIED)
(defconstant +host1x-syncpt0+ #x3080)
(defconstant +host1x-thresh0+ #x3480)       ; SYNCPT_INT_THRESH_0..191 (0x2100 + 0x1380, [LINUXHOST1X])
(defconstant +host1x-syncpt-intmask+ #x38DC) ; T210 SYNCPT_INTMASK (0x2100 + 0x17DC, bit 0 = CPU0 enable, UNVERIFIED)
(defconstant +host1x-uclass-incr-syncpt+ #x00) ; HOST1X_UCLASS_INCR_SYNCPT (UNVERIFIED live)
(defconstant +host1x-int-words+ 6)

(defstruct (tegra-host1x (:include dev) (:conc-name th1x-))
  (syncpt (make-array 192 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (192)))
  (thresh (make-array 192 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (192)))
  (thresh-en (make-array 192 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (192)))
  (thresh-hit (make-array 192 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (192)))
  (bases (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (64)))
  (mlock (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16)))
  (syncpt-intmask 1 :type (unsigned-byte 32))
  (chans (make-array 224 :element-type '(unsigned-byte 32) :initial-element 0)   ; TH1X-CH: +TH1X-CH-WORDS+ for each channel
   :type (simple-array (unsigned-byte 32) (224)))
  (running 0 :type (unsigned-byte 32)))    ; 1 while TH1X-RUN takes words: an increment in one does not start it again

;; what a channel keeps: its registers, the class and the 32-bit wait's payload, the command whose values are coming, how
;; many are still to come and the next one's number, the gather's next word, how many are left and the
;; opcode in front of them (0: none), the wait
(defconstant +host1x-channels+ 14)
(defconstant +th1x-ch-words+ 16)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *th1x-ch-names* '(:start :put :get :end :ctrl :class :payload :word :left :at :gather :gather-left :gather-op
                            :waits :wait-id :wait-for)))
(defmacro th1x-ch (h c what)
  "the word WHAT of channel C (a place)"
  `(aref (th1x-chans ,h) (+ (* +th1x-ch-words+ ,c) ,(or (position what *th1x-ch-names*) (error "no channel word ~S" what)))))

(defun th1x-reached-p (val thr)
  "modular Host1x syncpoint comparison: VAL has reached or passed THR (signed wraparound)"
  (declare (type u32 val thr))
  (< (wrap 32 (- val thr)) #x80000000))

(defun th1x-update-irq (h)
  "assert DEV-IRQ when any enabled syncpoint threshold has hit and SYNCPT_INTMASK bit 0 allows CPU0 IRQ"
  (declare (type tegra-host1x h))
  (let ((up 0))
    (declare (type u32 up))
    (when (logbitp 0 (th1x-syncpt-intmask h))
      (dotimes (i +host1x-syncpts+)
        (when (and (= (aref (th1x-thresh-en h) i) 1) (= (aref (th1x-thresh-hit h) i) 1))
          (setq up 1)
          (return))))
    (setf (dev-irq h) up))
  nil)

(defun th1x-check-thresh (h n)
  "latch TH1X-THRESH-HIT for syncpoint N when enabled and reached; update IRQ"
  (declare (type tegra-host1x h) (type u32 n))
  (when (< n +host1x-syncpts+)
    (when (and (= (aref (th1x-thresh-en h) n) 1)
               (th1x-reached-p (aref (th1x-syncpt h) n) (aref (th1x-thresh h) n)))
      (setf (aref (th1x-thresh-hit h) n) 1))
    (th1x-update-irq h))
  nil)

(defun th1x-thresh-enable (h n en)
  "enable or disable threshold monitoring for syncpoint N"
  (declare (type tegra-host1x h) (type u32 n en))
  (when (< n +host1x-syncpts+)
    (setf (aref (th1x-thresh-en h) n) (if (/= en 0) 1 0))
    (if (= en 0)
        (progn (setf (aref (th1x-thresh-hit h) n) 0) (th1x-update-irq h))
        (th1x-check-thresh h n)))
  nil)

(defun th1x-thresh-ack (h n)
  "clear latched threshold hit for syncpoint N and update IRQ"
  (declare (type tegra-host1x h) (type u32 n))
  (when (< n +host1x-syncpts+)
    (setf (aref (th1x-thresh-hit h) n) 0)
    (th1x-update-irq h))
  nil)

(defun th1x-reset (h)
  (declare (type tegra-host1x h))
  (dev-reset h)
  (dotimes (i +host1x-syncpts+)
    (setf (aref (th1x-syncpt h) i) 0
          (aref (th1x-thresh h) i) 0
          (aref (th1x-thresh-en h) i) 0
          (aref (th1x-thresh-hit h) i) 0))
  (dotimes (i +host1x-bases+) (setf (aref (th1x-bases h) i) 0))
  (dotimes (i +host1x-mlocks+) (setf (aref (th1x-mlock h) i) 0))
  (dotimes (i (* +host1x-channels+ +th1x-ch-words+)) (setf (aref (th1x-chans h) i) 0))
  (dotimes (c +host1x-channels+) (setf (th1x-ch h c :ctrl) 1))    ; stopped (*unverified*)
  (setf (th1x-syncpt-intmask h) 1 (th1x-running h) 0 (dev-irq h) 0)
  nil)

(defun th1x-incr (h n)
  "sync point N incremented by a client (an N of 192 or more: refused once)"
  (declare (type tegra-host1x h) (type u32 n))
  (if (< n +host1x-syncpts+)
      (progn
        (setf (aref (th1x-syncpt h) n) (wrap 32 (+ (aref (th1x-syncpt h) n) 1)))
        (th1x-check-thresh h n)
        (th1x-run h))
      (dev-refuse h 0 "tegra host1x: an increment of sync point " (udec n) ", past the 192"))
  nil)

(defun th1x-pack-bits (arr w)
  "pack 32 flags from byte array ARR starting at word W into a 32-bit mask"
  (declare (type (simple-array (unsigned-byte 8) (192)) arr) (type u32 w))
  (let ((v 0) (base (* w 32)))
    (declare (type u32 v base))
    (dotimes (b 32 v)
      (when (= (aref arr (+ base b)) 1)
        (setq v (logior v (ash 1 b)))))))

;;; ---- the registers -----------------------------------------------------------------------

(defun th1x-mlock-acquire (h i)
  "a CPU read acquires MLOCK I: 0 taken, 1 busy (owned by a channel; UNVERIFIED)"
  (declare (type tegra-host1x h) (type u32 i))
  (let ((cur (aref (th1x-mlock h) i)))
    (if (logbitp 0 cur)
        1
        (progn (setf (aref (th1x-mlock h) i) (logior cur 2)) 0))))

(defmacro th1x-do-bits ((n w base) &body body)
  "BODY for every sync point N whose bit is set in W, word 0 being sync points BASE and on"
  (let ((b (gensym "B")))
    `(dotimes (,b 32)
       (when (logbitp ,b ,w) (let ((,n (+ ,base ,b))) ,@body)))))

(defun th1x-mask-written (h w v)
  "the legacy INT_MASK word W: every one of its thresholds enabled or disabled"
  (declare (type tegra-host1x h) (type u32 w v))
  (dotimes (b 32)
    (th1x-thresh-enable h (+ (* w 32) b) (if (logbitp b v) 1 0)))
  nil)

(defdevice th1x :size #x40000 :width 32 :lanes t :state (tegra-host1x h :declared t)
  :rest (if (< off #x4000) (dev-read h off) 0)
  :rest-write ((when (< off #x4000) (dev-store h off v mask))))

(defdevreg th1x ch-fifostat    (#x00 :count 14 :stride #x4000) :access :ro :read (if (= (th1x-ch h i :waits) 0) #x800 0))
(defdevreg th1x ch-dmastart    (#x14 :count 14 :stride #x4000) :place (th1x-ch h i :start))
(defdevreg th1x ch-dmaput      (#x18 :count 14 :stride #x4000) :place (th1x-ch h i :put) :write ((th1x-run h)))
(defdevreg th1x ch-dmaget      (#x1C :count 14 :stride #x4000) :access :ro :read (th1x-ch h i :get))
(defdevreg th1x ch-dmaend      (#x20 :count 14 :stride #x4000) :place (th1x-ch h i :end))
(defdevreg th1x ch-dmactrl     (#x24 :count 14 :stride #x4000) :place (th1x-ch h i :ctrl)
  :write ((when (logbitp 1 (th1x-ch h i :ctrl))
            (setf (th1x-ch h i :get) (if (logbitp 2 (th1x-ch h i :ctrl)) (th1x-ch h i :put) 0)
                  (th1x-ch h i :left) 0 (th1x-ch h i :gather-left) 0 (th1x-ch h i :gather-op) 0
                  (th1x-ch h i :waits) 0))
          (th1x-run h)))

(defdevreg th1x intstatus      #x2100 :keep 0 :read (if (= (dev-irq h) 1) (ash 1 30) 0)
  :write ((dev-store h #x2100 written mask)))
(defdevreg th1x mlock          (#x23C0 :count 16) :place (aref (th1x-mlock h) i) :keep 0
  :read (th1x-mlock-acquire h i) :read-acts t)                          ; a write releases it (UNVERIFIED)
(defdevreg th1x mlock-owner    (#x2440 :count 16) :keep 0 :read (aref (th1x-mlock h) i)
  :write ((dev-store h off written mask)))
(defdevreg th1x syncpt-base    (#x2700 :count 64) :place (aref (th1x-bases h) i) :keep #xFFFF)
(defdevreg th1x cpu0-int-stat  (#x2F80 :count 6) :keep 0 :read (th1x-pack-bits (th1x-thresh-hit h) i)
  :write ((th1x-do-bits (n written (* i 32)) (th1x-thresh-ack h n))))
(defdevreg th1x int-disable    (#x3000 :count 6) :keep 0 :read (dev-read h off)
  :write ((th1x-do-bits (n written (* i 32)) (th1x-thresh-enable h n 0))))
(defdevreg th1x int-enable     (#x3020 :count 6) :keep 0 :read (dev-read h off)
  :write ((th1x-do-bits (n written (* i 32)) (th1x-thresh-enable h n 1))))
(defdevreg th1x int-stat       (#x3040 :count 6) :keep 0 :read (th1x-pack-bits (th1x-thresh-hit h) i)
  :write ((th1x-do-bits (n written (* i 32)) (th1x-thresh-ack h n))))
;; the legacy INT_MASK's words 2 to 5 lie under CPU_INCR: a read there gives the mask's, a write increments
(defdevreg th1x int-mask       (#x3058 :count 2) :keep 0 :read (th1x-pack-bits (th1x-thresh-en h) i)
  :write ((th1x-mask-written h i (dev-merge (th1x-pack-bits (th1x-thresh-en h) i) written mask))))
(defdevreg th1x cpu-incr       (#x3060 :count 6) :keep 0
  :read (if (< i 4) (th1x-pack-bits (th1x-thresh-en h) (+ i 2)) 0)
  :write ((th1x-do-bits (n written (* i 32)) (th1x-incr h n))))
(defdevreg th1x syncpt         (#x3080 :count 192) :place (aref (th1x-syncpt h) i)
  :write ((th1x-check-thresh h i) (th1x-run h)))
(defdevreg th1x syncpt-thresh  (#x3480 :count 192) :place (aref (th1x-thresh h) i)
  :write ((unless (th1x-reached-p (aref (th1x-syncpt h) i) (aref (th1x-thresh h) i))
            (setf (aref (th1x-thresh-hit h) i) 0))
          (th1x-check-thresh h i)))
(defdevreg th1x syncpt-intmask #x38DC :place (th1x-syncpt-intmask h) :write ((th1x-update-irq h)))

(define-device-access th1x :read th1x-read :write th1x-write)

;;; ---- the channels ------------------------------------------------------------------------

(declaim (notinline th1x-iova th1x-engine-method))

(defun th1x-iova (h a)
  "the physical address of the command DMA's device address A, +TMC-FAULT+ when it has none: A itself here; the board
   translates it by the MC's SMMU"
  (declare (type tegra-host1x h) (type u64 a) (ignore h))
  a)

(defun th1x-engine-method (h class offset value)
  "VALUE written to the register OFFSET (in words) of the engine of CLASS: the board has the engines"
  (declare (type tegra-host1x h) (type u32 class offset value) (ignore offset value))
  (dev-refuse h 2 "tegra host1x: a method for class " (hex class 2) "h, which no engine here has")
  nil)

(defun th1x-wait (h c id for)
  "channel C waits until sync point ID reaches FOR, if it has not"
  (declare (type tegra-host1x h) (type u32 c id for))
  (if (>= id +host1x-syncpts+)
      (dev-refuse h 3 "tegra host1x: a wait for sync point " (udec id) ", past the 192")
      (unless (th1x-reached-p (aref (th1x-syncpt h) id) for)
        (setf (th1x-ch h c :waits) 1 (th1x-ch h c :wait-id) id (th1x-ch h c :wait-for) for)))
  nil)

(defun th1x-widen (now low bits)
  "the 32-bit value nearest to NOW whose low BITS are LOW"
  (declare (type u32 now low bits))
  (let* ((half (ash 1 (- bits 1))) (d (ldb (byte bits 0) (wrap 32 (- low now)))))
    (declare (type u32 half d))
    (wrap 32 (if (< d half) (+ now d) (- (+ now d) (ash 1 bits))))))

(defun th1x-method (h c offset value)
  "VALUE written to the register OFFSET (in words) of channel C's class"
  (declare (type tegra-host1x h) (type u32 c offset value))
  (cond ((= offset +host1x-uclass-incr-syncpt+) (th1x-incr h (ldb (byte 8 0) value)))
        ((/= (th1x-ch h c :class) 1) (th1x-engine-method h (th1x-ch h c :class) offset value))
        (t (case offset
             (#x08 (let ((id (ldb (byte 8 24) value)))      ; WAIT_SYNCPT: 24 bits of the value
                     (th1x-wait h c id (if (< id +host1x-syncpts+)
                                           (th1x-widen (aref (th1x-syncpt h) id) (ldb (byte 24 0) value) 24)
                                           0))))
             (#x09 (th1x-wait h c (ldb (byte 8 24) value)   ; WAIT_SYNCPT_BASE
                              (wrap 32 (+ (aref (th1x-bases h) (ldb (byte 6 16) value)) (ldb (byte 16 0) value)))))
             (#x0B (setf (aref (th1x-bases h) (ldb (byte 6 24) value)) (ldb (byte 24 0) value)))
             (#x0C (let ((b (ldb (byte 6 24) value)))       ; INCR_SYNCPT_BASE
                     (setf (aref (th1x-bases h) b) (wrap 32 (+ (aref (th1x-bases h) b) (ldb (byte 24 0) value))))))
             (#x4E (setf (th1x-ch h c :payload) value))     ; LOAD_SYNCPT_PAYLOAD_32
             (#x50 (th1x-wait h c (ldb (byte 8 0) value) (th1x-ch h c :payload)))   ; WAIT_SYNCPT_32
             (t (dev-refuse h 4 "tegra host1x: the host class's method " (hex offset 3) "h is not described")))))
  nil)

(defun th1x-nth-bit (mask n)
  "the place of MASK's Nth set bit, N from 0"
  (declare (type u32 mask n))
  (let ((left n))
    (declare (type u32 left))
    (dotimes (b 32 0)
      (when (logbitp b mask)
        (when (= left 0) (return b))
        (setq left (- left 1))))))

(defcommands host1x-cdma :width 32 :state (tegra-host1x h) :with ((c u32))
  :word (th1x-ch h c :word) :left (th1x-ch h c :left) :at (th1x-ch h c :at)
  :unknown ((dev-refuse h 5 "tegra host1x: a channel's opcode " (hex insn 8) " is not described")))
(definsn host1x-cdma set-class "0000 offset:12 class:10 mask:6" (:doc "the class of what follows, and a value for each method of MASK")
  (:then (:times (logcount mask) (th1x-method h c (+ offset (th1x-nth-bit mask i)) v)))
  (setf (th1x-ch h c :class) class))
(definsn host1x-cdma incr "0001 offset:12 count:16" (:doc "COUNT values, each to the next method")
  (:then (:times count (th1x-method h c (+ offset i) v))))
(definsn host1x-cdma nonincr "0010 offset:12 count:16" (:doc "COUNT values to one method")
  (:then (:times count (th1x-method h c offset v))))
(definsn host1x-cdma masked "0011 offset:12 mask:16" (:doc "a value for each method of MASK")
  (:then (:times (logcount mask) (th1x-method h c (+ offset (th1x-nth-bit mask i)) v))))
(definsn host1x-cdma imm "0100 offset:12 data:16" (:doc "a value to a method")
  (th1x-method h c offset data))
(definsn host1x-cdma restart "0101 to:28" (:doc "the push buffer goes on at TO, in 16 bytes")
  (setf (th1x-ch h c :get) (wrap 32 (ash to 4))))
(definsn host1x-cdma gather "0110 offset:12 insert:1 next:1 count:14"
  (:doc "COUNT words from the address that follows; with INSERT they are values for OFFSET, NEXT to each next method")
  (:then ((setf (th1x-ch h c :gather) v (th1x-ch h c :gather-left) count
                ;; as if the gather began with that INCR or NONINCR
                (th1x-ch h c :gather-op) (if (= insert 0) 0 (logior (ash (if (= next 1) 1 2) 28) (ash offset 16) count))))))
(definsn host1x-cdma mlock "1110 000- ------------------------" (:doc "an MLOCK taken or given back"))
(define-commands host1x-cdma :take th1x-cdma-take)

(defun th1x-fetch (h c a)
  "the word at the command DMA's device address A; at a fault +TMC-FAULT+, and channel C stops"
  (declare (type tegra-host1x h) (type u32 c a))
  (let ((pa (th1x-iova h a)))
    (declare (type u64 pa))
    (if (= pa +tmc-fault+)
        (progn (dev-refuse h 6 "tegra host1x: channel " (udec c) "'s commands at " (hex a 8) " have no memory: it stops")
               (setf (th1x-ch h c :ctrl) (logior (th1x-ch h c :ctrl) 1))
               +tmc-fault+)
        (dev-dma-read32 pa))))

(defun th1x-channel-step (h c)
  "channel C takes its next word -> 1, or 0 when it is stopped, waits or has none"
  (declare (type tegra-host1x h) (type u32 c))
  (when (/= (th1x-ch h c :waits) 0)
    (if (th1x-reached-p (aref (th1x-syncpt h) (th1x-ch h c :wait-id)) (th1x-ch h c :wait-for))
        (setf (th1x-ch h c :waits) 0)
        (return-from th1x-channel-step 0)))
  (cond ((logbitp 0 (th1x-ch h c :ctrl)) 0)
        ((/= (th1x-ch h c :gather-op) 0)
         (let ((op (th1x-ch h c :gather-op)))
           (declare (type u32 op))
           (setf (th1x-ch h c :gather-op) 0)
           (th1x-cdma-take h c op))
         1)
        ((/= (th1x-ch h c :gather-left) 0)
         (let* ((a (th1x-ch h c :gather)) (w (th1x-fetch h c a)))
           (declare (type u32 a) (type u64 w))
           (when (= w +tmc-fault+) (return-from th1x-channel-step 0))
           (setf (th1x-ch h c :gather) (wrap 32 (+ a 4))
                 (th1x-ch h c :gather-left) (- (th1x-ch h c :gather-left) 1))
           (th1x-cdma-take h c (ldb (byte 32 0) w)))
         1)
        ((/= (th1x-ch h c :get) (th1x-ch h c :put))
         (let* ((get (th1x-ch h c :get)) (w (th1x-fetch h c (wrap 32 (+ (th1x-ch h c :start) get)))))
           (declare (type u32 get) (type u64 w))
           (when (= w +tmc-fault+) (return-from th1x-channel-step 0))
           (setf (th1x-ch h c :get) (wrap 32 (+ get 4)))
           (th1x-cdma-take h c (ldb (byte 32 0) w)))
         1)
        (t 0)))

(defconstant +th1x-run-words+ #x1000000)     ; more in one go is a push buffer that never ends: the channel is stopped

(defun th1x-run (h)
  "every channel takes its words until none can"
  (declare (type tegra-host1x h))
  (when (= (th1x-running h) 0)
    (setf (th1x-running h) 1)
    (let ((went 1))
      (declare (type u32 went))
      (loop while (= went 1) do
        (setq went 0)
        (dotimes (c +host1x-channels+)
          (let ((n 0))
            (declare (type u32 n))
            (loop while (= (th1x-channel-step h c) 1) do
              (setq went 1 n (+ n 1))
              (when (>= n +th1x-run-words+)
                (dev-refuse h 7 "tegra host1x: channel " (udec c) " never reaches the end of its commands: it stops")
                (setf (th1x-ch h c :ctrl) (logior (th1x-ch h c :ctrl) 1))))))))
    (setf (th1x-running h) 0))
  nil)

(defun th1x-exec-pushbuf (h words count)
  "COUNT words of WORDS taken by channel 0 as if they came from its push buffer; a command cut at their end is dropped"
  (declare (type tegra-host1x h) (type (simple-array (unsigned-byte 32) (*)) words) (type u32 count))
  (setf (th1x-ch h 0 :left) 0)
  (dotimes (i count) (th1x-cdma-take h 0 (aref words i)))
  (setf (th1x-ch h 0 :left) 0)
  nil)
