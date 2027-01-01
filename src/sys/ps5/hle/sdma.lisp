;;;; sdma.lisp - libSceSdma: the system DMA engines' copies and fills, their ring, queue mode and fences.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Facts from AnyPS5's core/libs/prx/libSceSdma/Export.cpp and include/Api.hpp [ANYPS5]. A game opens
;;;; one of the engines 12..19 (sceSdmaOpen) over a working buffer: its ring is the buffer's dwords less
;;;; 4096 fence slots. Each copy or fill takes packets in the ring (a linear copy 7 dwords, a fill 5, a
;;;; window copy 13, a fence 4; linear work in chunks of 4 MiB, a packet each); the work is done when
;;;; the ring is kicked: at once outside queue mode, at sceSdmaKickQueue or a flush in it, and a
;;;; blocking call fences and kicks. The kick writes the write offset (bytes) to the write-back address
;;;; when the open parameters' flags have bit 4. The work is kept here as a list of operations per
;;;; engine (64 at most; past that the oldest run early: *approximate*, a cancelled queue keeps them).
;;;;
;;;; struct SdmaOpenParam {u32 engine; u32 reserved; u64 fence address (8); u64 write-back address
;;;; (#x10); u64 extra (#x18); u32 flags (#x20)}. The handle is opaque: #x5D3A0000 + engine here.

(in-package :sys.ps5)

(defconstant +sdma-error-not-queue-mode+ #x80990002)
(defconstant +sdma-error-invalid-argument+ #x80990005)
(defconstant +sdma-error-busy+ #x80990006)
(defconstant +sdma-error-ring-full+ #x80990064)
(defconstant +sdma-error-fence-pending+ #x80990065)
(defconstant +sdma-error-no-event+ #x809900C9)
(defconstant +sdma-handle-base+ #x5D3A0000)
(defconstant +sdma-chunk+ #x400000)
(defconstant +sdma-ops+ 64)                   ; operations kept per engine
(defconstant +sdma-op-words+ 12)

(declaim (type (simple-array u8 (8)) *sdma-open* *sdma-queue*)
         (type (simple-array u32 (8)) *sdma-ring* *sdma-widx* *sdma-pend* *sdma-fidx* *sdma-nops*)
         (type (simple-array u64 (8)) *sdma-wb* *sdma-emitted* *sdma-executed* *sdma-watched*)
         (type (simple-array u64 (6144)) *sdma-op*))
(defparameter *sdma-open* (make-array 8 :element-type 'u8 :initial-element 0))
(defparameter *sdma-queue* (make-array 8 :element-type 'u8 :initial-element 0))
(defparameter *sdma-ring* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *sdma-widx* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *sdma-pend* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *sdma-fidx* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *sdma-nops* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *sdma-wb* (make-array 8 :element-type 'u64 :initial-element 0))
(defparameter *sdma-emitted* (make-array 8 :element-type 'u64 :initial-element 0))
(defparameter *sdma-executed* (make-array 8 :element-type 'u64 :initial-element 0))
(defparameter *sdma-watched* (make-array 8 :element-type 'u64 :initial-element 0))
(defparameter *sdma-op* (make-array 6144 :element-type 'u64 :initial-element 0))

(defun sdma-slot (h)
  "the engine slot (0..7) of handle H, or 8: not a handle"
  (declare (type u64 h))
  (if (and (>= h (+ +sdma-handle-base+ 12)) (<= h (+ +sdma-handle-base+ 19))) (- h +sdma-handle-base+ 12) 8))

(defun sdma-reset (s)
  (declare (type u64 s))
  (setf (aref *sdma-open* s) 0 (aref *sdma-queue* s) 0 (aref *sdma-ring* s) 0 (aref *sdma-widx* s) 0
        (aref *sdma-pend* s) 0 (aref *sdma-fidx* s) 0 (aref *sdma-nops* s) 0 (aref *sdma-wb* s) 0
        (aref *sdma-emitted* s) 0 (aref *sdma-executed* s) 0 (aref *sdma-watched* s) 0)
  nil)

(defun sdma-move (dst src n)
  "copy N guest bytes from SRC to DST, the ranges possibly overlapping (memmove)"
  (declare (type u64 dst src n))
  (if (or (<= dst src) (>= dst (+ src n)))
      (let ((i 0))
        (loop while (<= (+ i 8) n) do (mem-write 64 (+ dst i) (mem-read 64 (+ src i) :le) :le) (setq i (+ i 8)))
        (loop while (< i n) do (mem-write 8 (+ dst i) (mem-read 8 (+ src i) :le) :le) (setq i (1+ i))))
      (let ((i n))
        (loop while (> i 0) do (setq i (1- i)) (mem-write 8 (+ dst i) (mem-read 8 (+ src i) :le) :le))))
  nil)

;; an operation: word 0 its kind (1 a copy: dst src bytes; 2 a byte fill: dst bytes value; 3 a 32-bit
;; fill: dst bytes value; 4 a window: src dst element width height src-pitch src-x src-y dst-pitch dst-x
;; dst-y; 5 a fence: its number)
(defun sdma-op-at (s k) (declare (type u64 s k)) (* +sdma-op-words+ (+ (* s +sdma-ops+) k)))
(defun sdma-run (s k)
  (declare (type u64 s k))
  (let* ((o (sdma-op-at s k)) (a (aref *sdma-op* (1+ o))) (b (aref *sdma-op* (+ o 2))) (c (aref *sdma-op* (+ o 3))))
    (case (aref *sdma-op* o)
      (1 (sdma-move a b c))
      (2 (dotimes (i b) (mem-write 8 (+ a i) c :le)))
      (3 (dotimes (i (ash b -2)) (mem-write 32 (+ a (* 4 i)) c :le)))
      (4 (let ((e c) (w (aref *sdma-op* (+ o 4))) (h (aref *sdma-op* (+ o 5))) (sp (aref *sdma-op* (+ o 6)))
               (sx (aref *sdma-op* (+ o 7))) (sy (aref *sdma-op* (+ o 8))) (dp (aref *sdma-op* (+ o 9)))
               (dx (aref *sdma-op* (+ o 10))) (dy (aref *sdma-op* (+ o 11))))
           (dotimes (row h)
             (sdma-move (+ b (* (+ (* (+ dy row) dp) dx) e)) (+ a (* (+ (* (+ sy row) sp) sx) e)) (* w e)))))
      (5 (setf (aref *sdma-executed* s) a))
      (otherwise nil)))
  nil)
(defun sdma-run-all (s)
  (declare (type u64 s))
  (dotimes (k (aref *sdma-nops* s)) (sdma-run s k))
  (setf (aref *sdma-nops* s) 0)
  nil)

(defun sdma-emit (s dwords kind a b c)
  "DWORDS of the ring taken by an operation (KIND 0: none); its fields past C set by the caller -> its index"
  (declare (type u64 s dwords kind a b c))
  (setf (aref *sdma-widx* s) (mod (+ (aref *sdma-widx* s) dwords) (max 1 (aref *sdma-ring* s)))
        (aref *sdma-pend* s) (logand (+ (aref *sdma-pend* s) dwords) #xFFFFFFFF))
  (when (>= (aref *sdma-nops* s) +sdma-ops+) (sdma-run-all s))
  (let* ((k (aref *sdma-nops* s)) (o (sdma-op-at s k)))
    (setf (aref *sdma-op* o) kind (aref *sdma-op* (1+ o)) a (aref *sdma-op* (+ o 2)) b (aref *sdma-op* (+ o 3)) c
          (aref *sdma-nops* s) (1+ k))
    k))
(defun sdma-fence (s)
  (declare (type u64 s))
  (let ((f (+ (aref *sdma-emitted* s) 1)))
    (setf (aref *sdma-emitted* s) f)
    (sdma-emit s 4 5 f 0 0)
    f))
(defun sdma-kick (s)
  (declare (type u64 s))
  (sdma-run-all s)
  (setf (aref *sdma-pend* s) 0)
  (unless (= (aref *sdma-wb* s) 0) (mem-write 64 (aref *sdma-wb* s) (* 4 (aref *sdma-widx* s)) :le))
  nil)
(defun sdma-flush (s)
  (declare (type u64 s))
  (unless (and (= (aref *sdma-widx* s) 0) (= (aref *sdma-pend* s) 0))
    (sdma-fence s) (sdma-kick s)
    (setf (aref *sdma-watched* s) 0 (aref *sdma-fidx* s) 0))
  nil)
(defun sdma-fits (s dwords)
  (declare (type u64 s dwords))
  (<= (+ (logand (aref *sdma-pend* s) #xFFFF) dwords 16) (aref *sdma-ring* s)))

;; room for DWORDS (blocking: after a flush), then the caller emits; -> 0 or the error, with the slot
(defun sdma-begin (h dwords blocking)
  "8 or more: the error + 8; else the slot, room made"
  (declare (type u64 h dwords blocking))
  (let ((s (sdma-slot h)))
    (cond ((or (= s 8) (= (aref *sdma-open* s) 0)) (+ 8 +sdma-error-invalid-argument+))
          ((sdma-fits s dwords) s)
          ((= blocking 0) (+ 8 +sdma-error-ring-full+))
          (t (sdma-flush s) s))))
(defun sdma-end (s blocking)
  (declare (type u64 s blocking))
  (cond ((= blocking 1) (sdma-fence s) (sdma-kick s))
        ((= (aref *sdma-queue* s) 0) (sdma-kick s)))
  0)

;; linear work: a packet per 4 MiB chunk and one for the rest
(defun sdma-linear (h kind dst src-or-value bytes packet blocking)
  (declare (type u64 h kind dst src-or-value bytes packet blocking))
  (let ((s (sdma-begin h (+ (* (floor bytes +sdma-chunk+) packet) packet) blocking)))
    (if (>= s 8)
        (- s 8)
        (let ((off 0))
          (dotimes (i (floor bytes +sdma-chunk+))
            (if (= kind 1)
                (sdma-emit s packet 1 (+ dst off) (+ src-or-value off) +sdma-chunk+)
                (sdma-emit s packet kind (+ dst off) +sdma-chunk+ src-or-value))
            (setq off (+ off +sdma-chunk+)))
          (let ((rest (mod bytes +sdma-chunk+)))
            (unless (= rest 0)
              (if (= kind 1)
                  (sdma-emit s packet 1 (+ dst off) (+ src-or-value off) rest)
                  (sdma-emit s packet kind (+ dst off) rest src-or-value))))
          (sdma-end s blocking)))))

;; (handle, u64 source, destination, u32 bytes)
(defhle "libSceSdma" "sceSdmaCopyLinear" :ret :i32 :args ((h :addr) (src :u64) (dst :u64) (bytes :u32)) (sdma-linear h 1 dst src (logand bytes #xFFFFFFFF) 7 1))
(defhle "libSceSdma" "sceSdmaCopyLinearNonBlocking" :ret :i32 :args ((h :addr) (src :u64) (dst :u64) (bytes :u32)) (sdma-linear h 1 dst src (logand bytes #xFFFFFFFF) 7 0))

;; (handle, u32 value, destination, u32 bytes, mode): a value of four equal bytes fills bytewise, another
;; as a 32-bit pattern; that pattern with mode 0 or on a range not 4-aligned: SDMA_ERROR_INVALID_ARGUMENT
;; (AnyPS5 does not model it: *unverified*)
(defun sdma-fill (h value dst bytes mode blocking)
  (declare (type u64 h value dst bytes mode blocking))
  (let* ((lo (logand value #xFF)) (uniform (= value (* lo #x01010101))) (s (sdma-slot h)))
    (cond ((or (= s 8) (= (aref *sdma-open* s) 0)) +sdma-error-invalid-argument+)
          ((and (not uniform) (or (= mode 0) (/= (logand (logior dst bytes) 3) 0))) +sdma-error-invalid-argument+)
          (t (sdma-linear h (if uniform 2 3) dst (if uniform lo value) bytes 5 blocking)))))
(defhle "libSceSdma" "sceSdmaConstantFill" :ret :i32 :args ((h :addr) (value :u32) (dst :u64) (bytes :u32) (mode :u32))
  (sdma-fill h (logand value #xFFFFFFFF) dst (logand bytes #xFFFFFFFF) (logand mode #xFFFFFFFF) 1))
(defhle "libSceSdma" "sceSdmaConstantFillNonBlocking" :ret :i32 :args ((h :addr) (value :u32) (dst :u64) (bytes :u32) (mode :u32))
  (sdma-fill h (logand value #xFFFFFFFF) dst (logand bytes #xFFFFFFFF) (logand mode #xFFFFFFFF) 0))

;; (handle, source, destination, bits per element (16, 32, 64, 128; else a byte), width, height,
;; source pitch, source height, x, y, destination pitch, destination height, x, y; pitches in
;; elements): a window of rows, one 13-dword packet. Sizes and positions past the packet's fields
;; (14 bits, pitches 19): SDMA_ERROR_INVALID_ARGUMENT (*unverified*: AnyPS5 does not model it)
(defun sdma-window (h src dst bpe w ht sp sx sy dp dx dy blocking)
  (declare (type u64 h src dst bpe w ht sp sx sy dp dx dy blocking))
  (let ((e (case bpe (16 2) (32 4) (64 8) (128 16) (otherwise 1))) (s (sdma-slot h)))
    (cond ((or (= s 8) (= (aref *sdma-open* s) 0)) +sdma-error-invalid-argument+)
          ((not (and (< (wrap 32 (1- w)) #x4000) (< (wrap 32 (1- ht)) #x4000) (< sx #x4000) (< sy #x4000)
                     (< dx #x4000) (< dy #x4000) (< (wrap 32 (1- sp)) #x80000) (< (wrap 32 (1- dp)) #x80000)))
           +sdma-error-invalid-argument+)
          (t (let ((sl (sdma-begin h 13 blocking)))
               (if (>= sl 8)
                   (- sl 8)
                   (let* ((k (sdma-emit sl 13 4 src dst e)) (o (sdma-op-at sl k)))
                     (setf (aref *sdma-op* (+ o 4)) w (aref *sdma-op* (+ o 5)) ht (aref *sdma-op* (+ o 6)) sp
                           (aref *sdma-op* (+ o 7)) sx (aref *sdma-op* (+ o 8)) sy (aref *sdma-op* (+ o 9)) dp
                           (aref *sdma-op* (+ o 10)) dx (aref *sdma-op* (+ o 11)) dy)
                     (sdma-end sl blocking))))))))
(defmacro define-sdma-window (name blocking)
  `(defhle "libSceSdma" ,name (h src dst bpe w ht)
     (sdma-window h src dst (logand bpe #xFFFFFFFF) (logand w #xFFFFFFFF) (logand ht #xFFFFFFFF)
                  (logand (stack-arg 0) #xFFFFFFFF) (logand (stack-arg 2) #xFFFFFFFF) (logand (stack-arg 3) #xFFFFFFFF)
                  (logand (stack-arg 4) #xFFFFFFFF) (logand (stack-arg 6) #xFFFFFFFF) (logand (stack-arg 7) #xFFFFFFFF)
                  ,blocking)))
(define-sdma-window "sceSdmaCopyWindowL2L" 1)
(define-sdma-window "sceSdmaCopyWindowL2LNonBlocking" 0)

;; (void **handle, buffer, u32 size, const SdmaOpenParam *) -> 0. Refused: no parameters, a buffer
;; under 32K, none, no handle, an engine outside 12..19; an engine open: SDMA_ERROR_BUSY
(defhle "libSceSdma" "sceSdmaOpen" :ret :i32 :args ((out :addr) (buf :addr) (size :u32) (param :addr))
  (let ((n (logand size #xFFFFFFFF)) (eng (if (= param 0) 0 (mem-read 32 param :le))))
    (cond ((or (= param 0) (< n #x8000) (= buf 0) (= out 0) (>= (wrap 32 (- eng 12)) 8)) +sdma-error-invalid-argument+)
          ((= (aref *sdma-open* (- eng 12)) 1) +sdma-error-busy+)
          (t (let ((s (- eng 12)))
               (mem-write 64 out (+ +sdma-handle-base+ eng) :le)
               (sdma-reset s)
               (setf (aref *sdma-open* s) 1 (aref *sdma-ring* s) (- (ash n -2) 4096))
               (when (logbitp 4 (mem-read 32 (+ param #x20) :le))
                 (setf (aref *sdma-wb* s) (mem-read 64 (+ param #x10) :le)))
               0)))))
(defmacro with-sdma-slot ((s h) &body body)
  `(let ((,s (sdma-slot ,h))) (if (= ,s 8) +sdma-error-invalid-argument+ (progn ,@body))))
;; closing drops the work not kicked
(defhle "libSceSdma" "sceSdmaClose" :ret :i32 :args ((h :addr)) (with-sdma-slot (s h) (sdma-reset s) 0))
(defhle "libSceSdma" "sceSdmaBeginQueueMode" :ret :i32 :args ((h :addr)) (with-sdma-slot (s h) (sdma-flush s) (setf (aref *sdma-queue* s) 1) 0))
(defhle "libSceSdma" "sceSdmaEndQueueMode" :ret :i32 :args ((h :addr)) (with-sdma-slot (s h) (sdma-flush s) (setf (aref *sdma-queue* s) 0) 0))
(defhle "libSceSdma" "sceSdmaKickQueue" :ret :i32 :args ((h :addr)) (with-sdma-slot (s h) (sdma-kick s) 0))
(defhle "libSceSdma" "sceSdmaFlushAll" :ret :i32 :args ((h :addr)) (with-sdma-slot (s h) (sdma-flush s) 0))
;; the queue's work dropped, the write offset back where it was
(defhle "libSceSdma" "sceSdmaCancelQueue" :ret :i32 :args ((h :addr))
  (with-sdma-slot (s h)
    (if (= (aref *sdma-queue* s) 0)
        +sdma-error-not-queue-mode+
        (let ((r (max 1 (aref *sdma-ring* s))))
          (setf (aref *sdma-widx* s) (mod (+ (aref *sdma-widx* s) r (- (mod (aref *sdma-pend* s) r))) r)
                (aref *sdma-pend* s) 0 (aref *sdma-nops* s) 0 (aref *sdma-watched* s) 0 (aref *sdma-fidx* s) 0)
          0))))
;; a fence to watch (sceSdmaTryFlush); at most 4095 outstanding, room for it and 8 more dwords
(defhle "libSceSdma" "sceSdmaFenceNonBlocking" :ret :i32 :args ((h :addr))
  (with-sdma-slot (s h)
    (cond ((> (+ (logand (aref *sdma-pend* s) #xFFFF) 4 8) (aref *sdma-ring* s)) +sdma-error-ring-full+)
          ((>= (aref *sdma-fidx* s) 4095) +sdma-error-ring-full+)
          (t (setf (aref *sdma-watched* s) (sdma-fence s) (aref *sdma-fidx* s) (+ (aref *sdma-fidx* s) 1))
             (when (= (aref *sdma-queue* s) 0) (sdma-kick s))
             0))))
;; 0 when the watched fence has run (or none is watched), else SDMA_ERROR_FENCE_PENDING
(defhle "libSceSdma" "sceSdmaTryFlush" :ret :i32 :args ((h :addr))
  (with-sdma-slot (s h)
    (cond ((= (aref *sdma-watched* s) 0) 0)
          ((< (aref *sdma-executed* s) (aref *sdma-watched* s)) +sdma-error-fence-pending+)
          (t (setf (aref *sdma-watched* s) 0 (aref *sdma-fidx* s) 0) 0))))
(defhle "libSceSdma" "sceSdmaQueryWorkingBufferSize" :ret :i32 :args () #x8000)
(defhle "libSceSdma" "sceSdmaInitialize" :ret :i32 :args () 0)
(defhle "libSceSdma" "sceSdmaFinalize" :ret :i32 :args () 0)
;; no event to wait for
(defhle "libSceSdma" "sceSdmaFlushAllWithEvent" :ret :i32 :args () +sdma-error-no-event+)
(defhle "libSceSdma" "sceSdmaWaitForEvent" :ret :i32 :args () +sdma-error-no-event+)

;; These have no known behaviour (AnyPS5 only says NotImplemented, or the name is unknown)
(defhle-todo "libSceSdma"
  "sceSdmaCopyTiled" :ret :i32 :args ()
  "sceSdmaCopyTiledNonBlocking" :ret :i32 :args ()
  "sceSdmaCopyWindowT2T" :ret :i32 :args ()
  "sceSdmaCopyWindowT2TNonBlocking" :ret :i32 :args ()
  "sceSdmaCopyWindowTiled" :ret :i32 :args ()
  "sceSdmaCopyWindowTiledNonBlocking" :ret :i32 :args ()
  "#vPP6vKHY8Tg")
