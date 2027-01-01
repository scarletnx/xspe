;;;; acm.lisp - libSceAcm: the audio compute module's contexts and batches, run as nothing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The ACM runs batches of audio jobs (FFTs, panners, convolution
;;;; reverbs) the game writes into its own buffers. No job is computed: a
;;;; job's call checks its arguments, moves its batch on by its bytes and
;;;; moves the state it keeps (a reverb's history ring) on as the job would;
;;;; a batch started is complete at once, so a wait returns. The outputs a
;;;; job would write are left as they are (silence where the game cleared
;;;; them), as Ajm and Audiodec give silence. Facts from KytyPS5's
;;;; src/libs/acm.cpp [KYTYPS5] and AnyPS5's core/libs/prx/libSceAcm and
;;;; core/libs/SceTypes.hpp [ANYPS5]:
;;;;
;;;;   BatchInfo   {void *buffer, u64 offset #x8, u64 size #x10}
;;;;   BatchError  {u32 reserved[8]}                                  (32 bytes)
;;;;   ReverbInput {u32 block size, block count #x4, channels #x8, sample format #xC (0 wide),
;;;;                current block #x10, available blocks #x14, ReverbBuffer **history #x18,
;;;;                void **input channels #x20, u32 pending #x28}
;;;;   ReverbBuffer {void *samples, void *block metadata}
;;;;
;;;; Errors: BAD_CONTEXT #x81940002, BAD_POINTER #x81940006, BATCH_FULL
;;;; #x81940009. Context and batch ids count from 1. A convolution reverb on
;;;; a shared input (mode 1, block sizes 128..1024) takes a #x280-byte
;;;; descriptor from the batch's end and its words from its offset; the
;;;; words are 40 bytes of the reverb's own and an FFT of the input
;;;; channels before them, counted here as 8 bytes (16 for the FFT's
;;;; header and 24 a channel are [ANYPS5]'s; the reverb's per-channel
;;;; words are not counted: approximate). A batch error given is cleared
;;;; ([KYTYPS5]; [ANYPS5] refuses one).

(in-package :sys.ps5)

(defconstant +acm-error-bad-context+ #x81940002)
(defconstant +acm-error-bad-pointer+ #x81940006)
(defconstant +acm-error-batch-full+ #x81940009)
(defconstant +acm-contexts+ 16)
(declaim (type (simple-array u32 (16)) *acm-ctx*) (type u32 *acm-next-ctx* *acm-next-batch*))
(defparameter *acm-ctx* (make-array 16 :element-type 'u32 :initial-element 0))
(defparameter *acm-next-ctx* 1)
(defparameter *acm-next-batch* 1)

(defun acm-ctx-p (c)
  (declare (type u64 c))
  (let ((f nil)) (dotimes (i +acm-contexts+) (when (and (/= c 0) (= (aref *acm-ctx* i) c)) (setq f t))) f))

;; (*context)
(defhle "libSceAcm" "sceAcmContextCreate" :ret :i32 :args ((ctx :addr))
  (if (= ctx 0)
      +acm-error-bad-pointer+
      (let ((s +acm-contexts+))
        (dotimes (i +acm-contexts+) (when (and (= s +acm-contexts+) (= (aref *acm-ctx* i) 0)) (setq s i)))
        (if (= s +acm-contexts+)
            +acm-error-bad-context+                       ; full: *unverified*, no code known
            (let ((id *acm-next-ctx*))
              (setq *acm-next-ctx* (if (= id #xFFFFFFFF) 1 (1+ id)))
              (setf (aref *acm-ctx* s) id)
              (mem-write 32 ctx id :le)
              0)))))

(defhle "libSceAcm" "sceAcmContextDestroy" :ret :i32 :args ((ctx :u32))
  (let ((c (wrap 32 ctx)))
    (if (not (acm-ctx-p c))
        +acm-error-bad-context+
        (progn (dotimes (i +acm-contexts+) (when (= (aref *acm-ctx* i) c) (setf (aref *acm-ctx* i) 0))) 0))))

;; (context count BatchInfo *infos[] error *batch): every batch is done when started
(defhle "libSceAcm" "sceAcmBatchStartBuffers" :ret :i32 :args ((ctx :u32) (n :u32) (infos :addr) (err :addr) (batch :addr))
  (cond ((or (and (= infos 0) (/= (wrap 32 n) 0)) (= batch 0)) +acm-error-bad-pointer+)
        ((not (acm-ctx-p (wrap 32 ctx))) +acm-error-bad-context+)
        (t (let ((bad nil))
             (dotimes (i (wrap 32 n))
               (let ((b (mem-read 64 (+ infos (* 8 i)) :le)))
                 (when (or (= b 0) (> (mem-read 64 (+ b 8) :le) (mem-read 64 (+ b 16) :le))) (setq bad t))))
             (if bad
                 +acm-error-bad-pointer+
                 (let ((id *acm-next-batch*))
                   (when (/= err 0) (dotimes (k 4) (mem-write 64 (+ err (* 8 k)) 0 :le)))
                   (setq *acm-next-batch* (if (= id #xFFFFFFFF) 1 (1+ id)))
                   (mem-write 32 batch id :le)
                   0))))))

;; (context batch timeout)
(defhle "libSceAcm" "sceAcmBatchWait" :ret :i32 :args ((ctx :u32) (batch :u32) (timeout :u32))
  (if (acm-ctx-p (wrap 32 ctx)) 0 +acm-error-bad-context+))

;; (BatchInfo *batch, mode, ReverbInput *input, outputs count, filters[], gains, outputs[])
(defhle "libSceAcm" "sceAcm_ConvReverb_SharedInput" :ret :i32 :args ((batch :addr) (mode :u32) (in :addr) (nout :u32) (filters :addr) (gains :addr) (outputs :addr))
  (let ((outs (stack-arg 0)))
    (if (or (= batch 0) (/= (wrap 32 mode) 1) (= in 0) (= filters 0))
        +acm-error-bad-pointer+
        (let ((bs (mem-read 32 in :le)) (bc (mem-read 32 (+ in 4) :le)) (ch (mem-read 32 (+ in 8) :le))
              (fmt (mem-read 32 (+ in 12) :le)) (cur (mem-read 32 (+ in 16) :le)) (avail (mem-read 32 (+ in 20) :le))
              (off (mem-read 64 (+ batch 8) :le)) (size (mem-read 64 (+ batch 16) :le)))
          (cond ((and (/= bs 128) (/= bs 256) (/= bs 512) (/= bs 1024)) +acm-error-bad-pointer+)
                ((or (= bc 0) (= (mem-read 64 (+ in 24) :le) 0) (= (mem-read 64 (+ in 32) :le) 0)) +acm-error-bad-pointer+)
                ((and (/= avail 0) (/= cur 0) (> cur bc)) +acm-error-bad-pointer+)
                ((or (= ch 0) (> ch 256) (> fmt 1)) +acm-error-bad-pointer+)
                ((or (= (wrap 32 nout) 0) (= outs 0)) +acm-error-bad-pointer+)
                ((or (> off size) (< (- size off) (+ #x280 16 (* 24 ch) 8 40))) +acm-error-batch-full+)
                (t (mem-write 32 (+ in 16) (- (if (or (= avail 0) (= cur 0)) bc cur) 1) :le)
                   (mem-write 32 (+ in 20) (min (1+ avail) bc) :le)
                   (mem-write 64 (+ batch 8) (+ off 16 (* 24 ch) 8 40) :le)
                   (mem-write 64 (+ batch 16) (- size #x280) :le)
                   0))))))

;;; ---- jobs written as their command words -------------------------------------------------------------
;;; [ANYPS5] Export.cpp writes each job as the words of the ACM's command stream at the batch's offset
;;; (and some jobs a descriptor taken from the batch's end); the words are written here too, as the
;;; guest's own buffer would hold them, though nothing reads them. A job with no room answers
;;; BATCH_FULL, a pointer not 128-byte aligned ALIGNMENT (#x8194000A).

(defconstant +acm-error-alignment+ #x8194000A)

(defun acm-room-p (b n)
  "the batch (BatchInfo at B) has N bytes free from its offset"
  (declare (type u64 b n))
  (let ((off (mem-read 64 (+ b 8) :le)) (cap (mem-read 64 (+ b 16) :le)))
    (and (<= off cap) (>= (- cap off) n))))
(defun acm-put (b i w)
  "the Ith command word W at the batch's offset"
  (declare (type u64 b i w))
  (mem-write 64 (+ (mem-read 64 b :le) (mem-read 64 (+ b 8) :le) (* 8 i)) w :le)
  nil)
(defun acm-advance (b n)
  "the batch's offset moved on by N words: 0"
  (declare (type u64 b n))
  (mem-write 64 (+ b 8) (+ (mem-read 64 (+ b 8) :le) (* 8 n)) :le)
  0)
(defun acm-take-desc (b n)
  "N bytes taken from the batch's end for a job's descriptor: their address"
  (declare (type u64 b n))
  (let ((d (- (mem-read 64 (+ b 16) :le) n)))
    (mem-write 64 (+ b 16) d :le)
    (dotimes (i (floor n 8)) (mem-write 64 (+ (mem-read 64 b :le) d (* 8 i)) 0 :le))
    (+ (mem-read 64 b :le) d)))

;; (context, commands, size, BatchError *error, *batch): one buffer of commands the game wrote
(defhle "libSceAcm" "sceAcmBatchStartBuffer" :ret :i32 :args ((ctx :u32) (cmds :addr) (size :usize) (err :addr) (batch :addr))
  (cond ((= batch 0) +acm-error-bad-pointer+)
        ((not (acm-ctx-p (wrap 32 ctx))) +acm-error-bad-context+)
        ((and (= cmds 0) (/= size 0)) +acm-error-bad-pointer+)
        (t (let ((id *acm-next-batch*))
             (when (/= err 0) (dotimes (k 4) (mem-write 64 (+ err (* 8 k)) 0 :le)))
             (setq *acm-next-batch* (if (= id #xFFFFFFFF) 1 (1+ id)))
             (mem-write 32 batch id :le)
             0))))

;; (batch, priority 0..3)
(defhle "libSceAcm" "sceAcmBatchJobPriority" :ret :i32 :args ((b :addr) (prio :u32))
  (cond ((or (= b 0) (>= (wrap 32 prio) 4)) +acm-error-bad-pointer+)
        ((not (acm-room-p b 8)) +acm-error-batch-full+)
        (t (acm-put b 0 (logior #x10 (ash (wrap 32 prio) 8))) (acm-advance b 1))))

;; (batch, value, notification (128 bytes, cleared)). [KYTYPS5] takes the batch only and moves it 32
;; bytes on; [ANYPS5]'s three arguments and 16 bytes are taken (its checks are complete)
(defhle "libSceAcm" "sceAcmBatchJobNotification" :ret :i32 :args ((b :addr) (value :u32) (note :addr))
  (cond ((or (= (wrap 32 value) 0) (= b 0) (= note 0)) +acm-error-bad-pointer+)
        ((/= (logand note 127) 0) +acm-error-alignment+)
        ((not (acm-room-p b 16)) +acm-error-batch-full+)
        (t (dotimes (i 16) (mem-write 64 (+ note (* 8 i)) 0 :le))
           (acm-put b 0 (logior #xE (ash (wrap 8 value) 24)))
           (acm-put b 1 note)
           (acm-advance b 2))))

;; (batch, block count, ir, count, in[], gain, out[]): [ANYPS5] has no body; [KYTYPS5] moves the
;; batch 1024 bytes on, at most to its end, and checks nothing (its size *unverified*)
(defhle "libSceAcm" "sceAcm_ConvReverb_SharedIr" :ret :i32 :args ((b :addr) (blocks :u32) (ir :addr) (n :u32) (in :addr) (gain :addr) (out :addr))
  (when (and (/= b 0) (/= (mem-read 64 b :le) 0) (/= (mem-read 64 (+ b 16) :le) 0))
    (mem-write 64 (+ b 8) (min (mem-read 64 (+ b 16) :le) (+ (mem-read 64 (+ b 8) :le) 1024)) :le))
  0)

;; FFT and IFFT (batch, size 256..2048, count, input format 0 f32 / 1 s16, inputs[], output format,
;; outputs[], flags: 1 real, 2 paired inputs, 4 paired outputs, 8 no header)
(defun acm-transforms (b inverse size count ifmt ins ofmt outs flags)
  (declare (type u64 b inverse size count ifmt ins ofmt outs flags))
  (let* ((conflict (if (= inverse 1) 5 3)) (real (logbitp 0 flags)) (wide (= size 2048))
         (si (case size (256 0) (512 1) (1024 2) (otherwise 3)))
         (ibytes (* size (if (= ifmt 1) 2 4))) (obytes (* size (if (= ofmt 1) 2 4)))
         (iblocks (ash (ash ibytes -8) (if (and (= inverse 0) real) -1 0))) (oblocks (ash obytes -8))
         (icmd (cond (wide (+ (* 2 ifmt) inverse)) ((= inverse 1) (logior 4 ifmt)) (t (logior (if real 0 2) ifmt))))
         (tcmd (cond (wide (if (= inverse 1) 7 6)) ((= inverse 1) #xC) (real #xA) (t #xB)))
         (ocmd (cond (wide (logior 4 ofmt)) ((= inverse 1) (logior 6 ofmt)) (t (logior 8 ofmt))))
         (pin (logbitp 1 flags)) (pout (logbitp 2 flags)) (rout (and (= inverse 1) real))
         (header (ash (+ 7 si) 8)) (r 0) (n 0))
    (declare (type u64 header r n))
    (cond ((or (= b 0) (= count 0) (> count #x7FFFFFFF) (= ins 0) (= outs 0) (= (logand flags conflict) conflict)
               (> ifmt 1) (> ofmt 1))
           +acm-error-bad-pointer+)
          ((not (or (= size 256) (= size 512) (= size 1024) (= size 2048))) +acm-error-bad-pointer+)
          ((and wide (= inverse 0) (not real)) +acm-error-bad-pointer+)
          ((not (acm-room-p b 16)) +acm-error-batch-full+)
          (t (unless (logbitp 3 flags)
               (setq header (logior header (if (= inverse 1) 0 (ash 1 16)) (ash (logand flags 6) 20)
                                    (if real (ash 1 (if (= inverse 1) 23 24)) 0)
                                    (ash 1 (if (= ifmt 1) 25 27)) (ash 1 (if (= ofmt 1) 26 28))
                                    (ash 1 (+ 17 si)) (ash (min count 64000) 29))))
             (acm-put b 0 header)
             (acm-put b 1 (logior 10 (ash (if wide 8 #xD) 8)))
             (setq n 2)
             (dotimes (k count)
               (when (= r 0)
                 (let* ((ii (* k (if pin 2 1))) (i0 (mem-read 64 (+ ins (* 8 ii)) :le))
                        (i1 (if pin (mem-read 64 (+ ins (* 8 (1+ ii))) :le) 0))
                        (oi (* k (if pout 2 1))) (o0 (mem-read 64 (+ outs (* 8 oi)) :le))
                        (o1 (if pout (mem-read 64 (+ outs (* 8 (1+ oi))) :le) 0))
                        (long (or pout rout)))
                   (cond ((and (not pin) (= i0 0)) (setq r +acm-error-bad-pointer+))
                         ((/= (logand (logior i0 i1) 127) 0) (setq r +acm-error-alignment+))
                         ((not (acm-room-p b (+ (* 8 n) (if pin 24 16) 24))) (setq r +acm-error-batch-full+))
                         (t (acm-put b n (logior (if pin 7 6) (ash iblocks 32) (if pin (ash (floor ibytes 2) 48) 0)))
                            (acm-put b (1+ n) i0)
                            (setq n (+ n 2))
                            (when pin (acm-put b n i1) (setq n (1+ n)))
                            (acm-put b n (logior 10 (ash icmd 8)))
                            (acm-put b (1+ n) (logior 10 (ash tcmd 8)))
                            (acm-put b (+ n 2) (logior 10 (ash ocmd 8)))
                            (setq n (+ n 3))
                            (cond ((/= (logand (logior o0 o1) 127) 0) (setq r +acm-error-alignment+))
                                  ((not (acm-room-p b (+ (* 8 n) (if long 24 16)))) (setq r +acm-error-batch-full+))
                                  (t (acm-put b n (logior (if long 9 8) (ash oblocks 32) (if long (ash (floor obytes 2) 48) 0)))
                                     (setq n (1+ n))
                                     (when rout (acm-put b n 0) (setq n (1+ n)))
                                     (acm-put b n o0) (setq n (1+ n))
                                     (when pout (acm-put b n o1) (setq n (1+ n))))))))))
             (if (= r 0) (acm-advance b n) r)))))

(defhle "libSceAcm" "sceAcm_FFT" :ret :i32
    :args ((b :addr) (size :i32) (count :u32) (ifmt :i32) (ins :addr) (ofmt :i32) (outs :addr) (flags :i32))
  (acm-transforms b 0 (wrap 32 size) (wrap 32 count) (wrap 32 ifmt) ins (wrap 32 ofmt) outs (wrap 32 flags)))
(defhle "libSceAcm" "sceAcm_IFFT" :ret :i32
    :args ((b :addr) (size :i32) (count :u32) (ifmt :i32) (ins :addr) (ofmt :i32) (outs :addr) (flags :i32))
  (acm-transforms b 1 (wrap 32 size) (wrap 32 count) (wrap 32 ifmt) ins (wrap 32 ofmt) outs (wrap 32 flags)))

;; (batch, source count 1..65535, sources[], source mode 0..2, output mode 0..1, channels 1..36,
;; parameters[], matrices[], input channels[] (or null), output channels[]): 4 words and a
;; 128-byte descriptor from the batch's end
(defhle "libSceAcm" "sceAcm_Panner" :ret :i32
    :args ((b :addr) (nsrc :u32) (srcs :addr) (smode :u32) (omode :u32) (nch :u32) (pars :addr) (mats :addr)
           (inch :addr) (outch :addr))
  (let ((nsrc (wrap 32 nsrc)) (smode (wrap 32 smode)) (omode (wrap 32 omode)) (nch (wrap 32 nch)) (r 0))
    (declare (type u64 r))
    (if (or (= b 0) (= nsrc 0) (> nsrc 65535) (> smode 2) (> omode 1) (= nch 0) (> nch 36)
            (= srcs 0) (= pars 0) (= mats 0) (= outch 0))
        +acm-error-bad-pointer+
        (let ((al (logior srcs pars mats inch outch)))
          (dotimes (i nsrc)
            (let ((s (mem-read 64 (+ srcs (* 8 i)) :le)) (p (mem-read 64 (+ pars (* 8 i)) :le))
                  (m (mem-read 64 (+ mats (* 8 i)) :le)))
              (cond ((/= r 0))
                    ((or (= s 0) (= p 0) (= m 0) (> (mem-read 32 p :le) 1)) (setq r +acm-error-bad-pointer+))
                    (t (setq al (logior al s p m))))))
          (dotimes (i nch)
            (let ((o (mem-read 64 (+ outch (* 8 i)) :le)))
              (when (= o 0) (setq r (if (= r 0) +acm-error-bad-pointer+ r)))
              (setq al (logior al o (if (/= inch 0) (mem-read 64 (+ inch (* 8 i)) :le) 0)))))
          (cond ((/= r 0) r)
                ((/= (logand al 127) 0) +acm-error-alignment+)
                ((not (acm-room-p b 160)) +acm-error-batch-full+)
                (t (let ((d (acm-take-desc b 128)))
                     (mem-write 64 d nsrc :le) (mem-write 64 (+ d 8) inch :le) (mem-write 64 (+ d 16) outch :le)
                     (mem-write 64 (+ d 24) srcs :le) (mem-write 64 (+ d 32) (logior smode (ash omode 32)) :le)
                     (mem-write 64 (+ d 40) nch :le) (mem-write 64 (+ d 48) pars :le) (mem-write 64 (+ d 56) mats :le)
                     (acm-put b 0 (logior (ash nch 24) (ash (min nsrc 255) 16) (ash 1 (+ smode 32)) (ash 1 (+ omode 35)) #x300))
                     (acm-put b 1 #x8000000000000D)
                     (acm-put b 2 d)
                     (acm-put b 3 10)
                     (acm-advance b 4))))))))

;;; ---- the Audio3d chains (PO1, PO2): a chain's bytes read at [ANYPS5]'s offsets ------------------------

;; Clear (PO1) and Activate (PO2): (batch, mode 0..1, chain), 2 words
(defun acm-chain2 (b mode chain at clear)
  (declare (type u64 b mode chain at clear))
  (cond ((or (> mode 1) (= b 0) (= chain 0)) +acm-error-bad-pointer+)
        ((not (acm-room-p b 16)) +acm-error-batch-full+)
        ((= (mem-read 64 b :le) 0) +acm-error-bad-pointer+)
        (t (let ((ch (ash (mem-read 8 (+ chain at mode)) 8)))
             (if (= clear 1)
                 (progn (acm-put b 0 (logior #xA ch)) (acm-put b 1 (logior #x0100000A ch)))
                 (progn (acm-put b 0 #x300) (acm-put b 1 (logior #xF ch))))
             (acm-advance b 2)))))
(defhle "libSceAcm" "sceAcmChain_Audio3dPO1_Clear" :ret :i32 :args ((b :addr) (mode :u32) (chain :addr)) (acm-chain2 b (wrap 32 mode) chain #x41 1))
(defhle "libSceAcm" "sceAcmChain_Audio3dPO2_Activate" :ret :i32 :args ((b :addr) (mode :u32) (chain :addr)) (acm-chain2 b (wrap 32 mode) chain #x46 0))

;; (batch, mode, chain): 3 words, or 7 with the chain's buffer (at #x20, its size u16 at #x50)
(defhle "libSceAcm" "sceAcmChain_Audio3dPO1_Activate" :ret :i32 :args ((b :addr) (mode :u32) (chain :addr))
  (let ((mode (wrap 32 mode)))
    (if (or (> mode 1) (= b 0) (= chain 0))
        +acm-error-bad-pointer+
        (let ((size (if (= mode 1) 0 (mem-read 16 (+ chain #x50) :le))) (f4c (mem-read 8 (+ chain #x4C)))
              (w1 (logior #xF (ash (mem-read 8 (+ chain #x48 mode)) 8))) (p (mem-read 64 (+ chain #x20) :le)))
          (cond ((= size 0)
                 (if (not (acm-room-p b 24))
                     +acm-error-batch-full+
                     (progn (acm-put b 0 #x200) (acm-put b 1 w1) (acm-put b 2 #x80A) (acm-advance b 3))))
                ((= p 0) +acm-error-bad-pointer+)
                ((or (/= (logand p #x7F) 0) (/= (logand size #x7F) 0)) +acm-error-alignment+)
                ((not (acm-room-p b 56)) +acm-error-batch-full+)
                (t (acm-put b 0 #x200) (acm-put b 1 w1)
                   (acm-put b 2 (logior #x10002 (ash f4c 32))) (acm-put b 3 p)
                   (acm-put b 4 (logior #x1010002 (ash f4c 32))) (acm-put b 5 (+ p size))
                   (acm-put b 6 #x80A)
                   (acm-advance b 7)))))))

;; (batch, output buffer (128-aligned, 4096 bytes a half), mode, chain): 4 words
(defhle "libSceAcm" "sceAcmChain_Audio3dPO1_Output" :ret :i32 :args ((b :addr) (out :addr) (mode :u32) (chain :addr))
  (let ((mode (wrap 32 mode)))
    (cond ((or (> mode 1) (= b 0) (= out 0) (= chain 0)) +acm-error-bad-pointer+)
          ((/= (logand out #x7F) 0) +acm-error-alignment+)
          ((not (acm-room-p b 16)) +acm-error-batch-full+)
          (t (let ((ch (ash (mem-read 8 (+ chain #x4A mode)) 32)))
               (if (not (acm-room-p b 32))
                   +acm-error-batch-full+
                   (progn (acm-put b 0 (logior 4 ch)) (acm-put b 1 out)
                          (acm-put b 2 (logior #x1000004 ch)) (acm-put b 3 (+ out #x1000))
                          (acm-advance b 4))))))))

;; a PO1 object's state (#x6C bytes) and its 3 words. [ANYPS5] checks room for 24 bytes, then
;; commits 24 (its CommitBatchWords of 3 words)
(defun acm-po1-object (b input state gain flags first put30 chain30 w68 tail)
  (declare (type u64 b input state gain flags first put30 chain30 w68 tail))
  (cond ((not (acm-room-p b 24)) +acm-error-batch-full+)
        ((= (mem-read 64 b :le) 0) +acm-error-bad-pointer+)
        (t (let ((dg (if (logbitp 0 flags)
                         0
                         (f32-bits (* (- (bits-f32 (wrap 32 gain)) (bits-f32 (mem-read 32 (+ state #x28) :le))) 0.00390625)))))
             (mem-write 32 state first :le)
             (mem-write 32 (+ state #x24) dg :le)
             (mem-write 32 (+ state #x28) (wrap 32 gain) :le)
             (mem-write 64 (+ state #x50) input :le)
             (when (= put30 1) (mem-write 64 (+ state #x60) chain30 :le))
             (mem-write 32 (+ state #x68) w68 :le)
             (acm-put b 0 #x0000000100000006)
             (acm-put b 1 state)
             (acm-put b 2 (logior #xA (ash tail 8)))
             (acm-advance b 3)))))

;; (batch, source mode, output mode, channel, input, state; gain f32; flags, chain)
(defhle "libSceAcm" "sceAcmChain_Audio3dPO1_RenderAmbisonicsChannel" :ret :i32
    :args ((b :addr) (smode :u32) (omode :u32) (ch :i32) (input :addr) (state :addr) (gain :f32) (flags :u32)
           (chain :addr))
  (let ((flags (wrap 32 flags)) (smode (wrap 32 smode)) (omode (wrap 32 omode))
        (ch (wrap 32 ch)))
    (cond ((or (logbitp 31 ch) (= b 0) (= input 0) (= state 0) (= chain 0)) +acm-error-bad-pointer+)
          ((>= ch (mem-read 32 (+ chain 8) :le)) +acm-error-bad-pointer+)
          ((/= (logand (logior input state) #x7F) 0) +acm-error-alignment+)
          ((or (>= smode 2) (>= omode 3) (and (= smode 1) (= omode 0)) (>= flags #x40)) +acm-error-bad-pointer+)
          (t (acm-po1-object b input state gain flags (wrap 32 (* ch (mem-read 16 (+ chain #x58) :le) 2))
                             1 (mem-read 64 (+ chain #x30) :le)
                             (logior (ash flags 16) (mem-read 32 (+ chain #xC) :le)) (mem-read 8 (+ chain #x45)))))))

;; (batch, source mode, output mode, passthrough 0..1, input, state; gain f32; flags, chain)
(defhle "libSceAcm" "sceAcmChain_Audio3dPO1_RenderPassthroughObject" :ret :i32
    :args ((b :addr) (smode :u32) (omode :u32) (pt :u32) (input :addr) (state :addr) (gain :f32) (flags :u32)
           (chain :addr))
  (let ((flags (wrap 32 flags)) (smode (wrap 32 smode)) (omode (wrap 32 omode))
        (pt (wrap 32 pt)))
    (cond ((or (> pt 1) (= b 0) (= input 0) (= state 0) (= chain 0)) +acm-error-bad-pointer+)
          ((/= (logand (logior input state) #x7F) 0) +acm-error-alignment+)
          ((or (>= smode 2) (>= omode 3) (and (= smode 1) (= omode 0)) (> flags #x3F)) +acm-error-bad-pointer+)
          ((= (mem-read 8 (+ chain #x40)) 0) +acm-error-bad-pointer+)
          (t (acm-po1-object b input state gain flags pt 0 0
                             (logior (if (= smode 1) #x80000000 0) (ash flags 16)
                                     (logxor (mem-read 32 (+ chain #x5C) :le) (mem-read 32 (+ chain #xC) :le)))
                             (mem-read 8 (+ chain #x44)))))))

;; (batch, source mode, output mode, input, output, delay buffers[2]; delay mode, flags, chain): 3
;; words and a 128-byte descriptor from the batch's end
(defhle "libSceAcm" "sceAcmChain_Audio3dPO2_RenderDelay" :ret :i32
    :args ((b :addr) (smode :u32) (omode :u32) (input :addr) (output :addr) (delays :addr) (dmode :u32) (flags :u32)
           (chain :addr))
  (let ((dmode (wrap 32 dmode)) (flags (wrap 32 flags))
        (smode (wrap 32 smode)) (omode (wrap 32 omode)))
    (if (or (= b 0) (= input 0) (= output 0) (= delays 0) (= chain 0))
        +acm-error-bad-pointer+
        (let ((d0 (mem-read 64 delays :le)) (d1 (mem-read 64 (+ delays 8) :le)))
          (cond ((or (= d0 0) (= d1 0)) +acm-error-bad-pointer+)
                ((/= (logand (logior input output d0 d1) #x7F) 0) +acm-error-alignment+)
                ((or (>= smode 2) (>= omode 3) (and (= smode 1) (= omode 0)) (>= dmode 2) (> flags #x7F))
                 +acm-error-bad-pointer+)
                ((or (< (mem-read 64 (+ b 16) :le) #x80) (not (acm-room-p b (+ #x80 #x18)))) +acm-error-batch-full+)
                ((= (mem-read 64 b :le) 0) +acm-error-bad-pointer+)
                (t (let ((d (acm-take-desc b #x80)))
                     (mem-write 64 d output :le) (mem-write 64 (+ d 8) input :le)
                     (mem-write 64 (+ d #x10) d0 :le) (mem-write 64 (+ d #x18) d1 :le)
                     (mem-write 64 (+ d #x20) (+ input #x1800) :le)
                     (mem-write 32 (+ d #x28) (if (= dmode 0) (if (= smode 1) #x60 0) (if (= omode 0) #x80 0)) :le)
                     (mem-write 32 (+ d #x2C) (logior (ash flags 16)
                                                      (logxor (mem-read 32 (+ chain #x5C (* 4 dmode)) :le)
                                                              (mem-read 32 (+ chain #xC) :le)))
                                :le)
                     (acm-put b 0 #x008000000000000D) (acm-put b 1 d) (acm-put b 2 #xA)
                     (acm-advance b 3))))))))
