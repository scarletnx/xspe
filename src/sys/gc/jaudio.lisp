;;;; jaudio.lisp - GameCube and Wii DSP microcode catalog and declarative JAudio protocol.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [DOLPHIN] Source/Core/Core/HW/DSPHLE/UCodes/UCodes.cpp, UCodes.h,
;;;; Zelda.cpp, Zelda.h, and DSPHLE.cpp:
;;;;   - One declarative table (DEF-DSP-UCODES) maps all 30 known HashEctor
;;;;     CRCs to their microcode kind (AX/AXWii, JAudio, CARD, GBA) and
;;;;     JAudio capability flags.
;;;;   - Three DEFCOMMANDS sets (core/commands.lisp) declare the JAudio
;;;;     command ISA (JAUDIO-CMD) and CPU->DSP mailbox wire protocols
;;;;     (JAUDIO-MAIL-DEFAULT, JAUDIO-MAIL-LIGHT), deriving both execution
;;;;     and follow-up word counts from the encodings alone.
;;;;   - Silent frame output writes 0x50 big-endian s16 samples per L/R
;;;;     MRAM buffer and advances each pointer by 0xA0 bytes; JAudio voice
;;;;     decoding and mixing are not described yet (noted once).

(in-package :sys.gc)

;;; ---- JAudio capability flags ([DOLPHIN] UCodes/Zelda.cpp) ------------------------------------

(defconstant +jaudio-no-aram+         #x0001)
(defconstant +jaudio-dolby-louder+    #x0002)
(defconstant +jaudio-light-protocol+  #x0004)
(defconstant +jaudio-four-dests+      #x0008)
(defconstant +jaudio-tiny-vpb+        #x0010)
(defconstant +jaudio-explicit-step+   #x0020)
(defconstant +jaudio-sync-per-frame+  #x0040)
(defconstant +jaudio-no-cmd-0d+       #x0080)
(defconstant +jaudio-gba-crypto+      #x0100)
(defconstant +jaudio-weird-cmd-0c+    #x0200)
(defconstant +jaudio-combined-cmd-0d+ #x0400)

;;; ---- DSP task-management mails ([DOLPHIN] UCodes/UCodes.h) -----------------------------------

(defconstant +dsp-mail-init+      #xDCD10000)
(defconstant +dsp-mail-resume+    #xDCD10001)
(defconstant +dsp-mail-yield+     #xDCD10002)
(defconstant +dsp-mail-done+      #xDCD10003)
(defconstant +dsp-mail-sync+      #xDCD10004)
(defconstant +dsp-mail-frame-end+ #xDCD10005)

(defconstant +jaudio-frame-samples+ #x50)
(defconstant +jaudio-frame-bytes+   #xA0)

;;; ---- Declarative JAudio VPB layout (u16 word offsets from [DOLPHIN] UCodes/Zelda.cpp) --------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun jaudio-vpb-layout-forms (fields)
    "Expand FIELDS = ((NAME WORDS) ...) into +JVPB-NAME+ u16-word offset constants and +JVPB-WORDS+."
    (let ((off 0) (forms nil))
      (dolist (f fields)
        (let ((sym (intern (format nil "+JVPB-~A+" (first f)) :sys.gc)))
          (push `(defconstant ,sym ,off) forms)
          (incf off (second f))))
      (push `(defconstant +jvpb-words+ ,off) forms)
      (nreverse forms))))

(defmacro def-jaudio-vpb-layout (&rest fields)
  `(progn ,@(jaudio-vpb-layout-forms fields)))

(def-jaudio-vpb-layout
  (enabled 1) (done 1) (resampling-ratio 1) (unk-03 1)
  (reset-vpb 1) (end-reached 1) (use-constant-sample 1) (samples-to-keep 1)
  (channels 24)                         ; 6 channels x 4 u16 words (id, target-vol, cur-vol, unk)
  (unk-20-28 8)
  (dolby-pos 1) (dolby-reverb 1) (dolby-vol-cur 1) (dolby-vol-target 1)
  (use-dolby-vol 1) (unk-2d 1) (unk-2e 1) (unk-2f 1)
  (cur-pos-frac 1) (unk-31 1) (afc-rem-decoded 1) (constant-sample 1)
  (cur-pos-h 1) (cur-pos-l 1) (samples-before-loop 1) (unk-37 1)
  (cur-aram-h 1) (cur-aram-l 1) (rem-len-h 1) (rem-len-l 1)
  (resample-buf 4) (fir-hist 20) (biquad-hist 4) (afc-rem-samples 16)
  (lpf-hist 2) (unk-6a-80 22)
  (src-type 1) (is-looping 1) (loop-yn1 1) (loop-yn2 1)
  (filter-flags 1) (end-requested 1) (unk-86 1) (unk-87 1)
  (loop-addr-h 1) (loop-addr-l 1) (loop-start-h 1) (loop-start-l 1)
  (base-addr-h 1) (base-addr-l 1)
  (tail 50))

;;; ---- Declarative DSP microcode catalog ([DOLPHIN] UCodes.cpp, Zelda.cpp) ---------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun dsp-ucode-kind-code (kind)
    (ecase kind
      (:ax 1)
      (:jaudio 2)
      (:card 3)
      (:gba 4)))

  (defun jaudio-flag-sym (kw)
    (ecase kw
      (:no-aram         '+jaudio-no-aram+)
      (:dolby-louder    '+jaudio-dolby-louder+)
      (:light           '+jaudio-light-protocol+)
      (:four-dests      '+jaudio-four-dests+)
      (:tiny-vpb        '+jaudio-tiny-vpb+)
      (:explicit-step   '+jaudio-explicit-step+)
      (:sync-per-frame  '+jaudio-sync-per-frame+)
      (:no-cmd-0d       '+jaudio-no-cmd-0d+)
      (:gba-crypto      '+jaudio-gba-crypto+)
      (:weird-cmd-0c    '+jaudio-weird-cmd-0c+)
      (:combined-cmd-0d '+jaudio-combined-cmd-0d+)))

  (defun jaudio-flags-form (flags)
    (cond ((null flags) 0)
          ((null (cdr flags)) (jaudio-flag-sym (car flags)))
          (t `(logior ,@(mapcar #'jaudio-flag-sym flags))))))

(defmacro def-dsp-ucodes (&rest entries)
  "Declare the DSP microcode CRC table once, generating DSP-IDENTIFY-UCODE-LEN and JAUDIO-UCODE-FLAGS."
  `(progn
     (defun dsp-identify-ucode-len (crc len)
       "classify a DSP microcode by its HashEctor CRC and non-zero IRAM length (0 = unknown)"
       (declare (type u32 crc len))
       (if (= len 0)
           0
           (case crc
             ,@(mapcar (lambda (e) `(,(first e) ,(dsp-ucode-kind-code (second e)))) entries)
             (otherwise 0))))
     (defun jaudio-ucode-flags (crc)
       "return the [DOLPHIN] JAudio capability flag bitmask for HashEctor CRC"
       (declare (type u32 crc))
       (case crc
         ,@(loop for e in entries
                 when (and (eq (second e) :jaudio) (cddr e))
                 collect `(,(first e) ,(jaudio-flags-form (cddr e))))
         (otherwise 0)))))

(def-dsp-ucodes
  ;; CARD (1) and GBA (1)
  (#x65D6CC6F :card)
  (#xDD7E72D5 :gba)
  ;; JAudio (14)
  (#x24B22038 :jaudio :light :four-dests :tiny-vpb :explicit-step :no-cmd-0d :weird-cmd-0c)
  (#x6BA3B3EA :jaudio :light :four-dests :no-cmd-0d)
  (#xDF059F68 :jaudio :light :no-cmd-0d :gba-crypto)
  (#x4BE6A5CB :jaudio :light :no-cmd-0d :gba-crypto)
  (#x42F64AC4 :jaudio :light :no-cmd-0d :weird-cmd-0c)
  (#x267FD05A :jaudio :sync-per-frame :no-cmd-0d)
  (#x56D36052 :jaudio :sync-per-frame :no-cmd-0d)
  (#x86840740 :jaudio)
  (#x2FCDF1EC :jaudio :dolby-louder)
  (#x6CA33A6D :jaudio :dolby-louder :combined-cmd-0d)
  (#x6C3F6F94 :jaudio :no-aram :dolby-louder :combined-cmd-0d)
  (#xD643001F :jaudio :no-aram :dolby-louder :combined-cmd-0d)
  (#xB7EB9A9C :jaudio :no-aram :dolby-louder :combined-cmd-0d)
  (#xEAEB38CC :jaudio :no-aram :dolby-louder :combined-cmd-0d)
  ;; AX (6)
  (#x3AD3B7AC :ax) (#x3DAF59B9 :ax) (#x4E8A8B21 :ax)
  (#x07F88145 :ax) (#xE2136399 :ax) (#x3389A79E :ax)
  ;; AXWii (8)
  (#x2EA36CE6 :ax) (#x5EF56DA3 :ax) (#x347112BA :ax) (#xFA450138 :ax)
  (#xADBC06BD :ax) (#x4CC52064 :ax) (#xD9C4BF34 :ax) (#x7699AF32 :ax))

;;; ---- Persistent JAudio HLE state (included in sys.gc save states) ----------------------------

(declaim (type (simple-array u16 (256)) *jaudio-sync-skip*)
         (type (simple-array u32 (64)) *jaudio-cmd-buf*)
         (type u32 *jaudio-flags* *jaudio-crc*
               *jaudio-mail-word* *jaudio-mail-left* *jaudio-mail-at*
               *jaudio-sync-max-voice* *jaudio-cmd-rd* *jaudio-cmd-wr*
               *jaudio-cmd-pending* *jaudio-req-frames* *jaudio-curr-frame*
               *jaudio-curr-voice* *jaudio-vpb-base* *jaudio-reverb-pb-base*
               *jaudio-aram-base* *jaudio-out-lbuf* *jaudio-out-rbuf*
               *jaudio-upload-iram-mm* *jaudio-upload-iram-len* *jaudio-said*)
         (type u16 *jaudio-voices-per-frame* *jaudio-out-vol*)
         (type u8 *jaudio-halted* *jaudio-light-rendering* *jaudio-cmd-can-exec*
               *jaudio-needs-resume*))

(defparameter *jaudio-flags* 0)
(defparameter *jaudio-crc* 0)
(defparameter *jaudio-mail-word* 0)
(defparameter *jaudio-mail-left* 0)
(defparameter *jaudio-mail-at* 0)
(defparameter *jaudio-halted* 0)
(defparameter *jaudio-light-rendering* 0)
(defparameter *jaudio-sync-max-voice* 0)
(defparameter *jaudio-sync-skip* (make-array 256 :element-type 'u16 :initial-element 0))
(defparameter *jaudio-cmd-buf* (make-array 64 :element-type 'u32 :initial-element 0))
(defparameter *jaudio-cmd-rd* 0)
(defparameter *jaudio-cmd-wr* 0)
(defparameter *jaudio-cmd-pending* 0)
(defparameter *jaudio-cmd-can-exec* 1)
(defparameter *jaudio-req-frames* 0)
(defparameter *jaudio-voices-per-frame* 0)
(defparameter *jaudio-curr-frame* 0)
(defparameter *jaudio-curr-voice* 0)
(defparameter *jaudio-vpb-base* 0)
(defparameter *jaudio-reverb-pb-base* 0)
(defparameter *jaudio-aram-base* 0)
(defparameter *jaudio-out-vol* 0)
(defparameter *jaudio-out-lbuf* 0)
(defparameter *jaudio-out-rbuf* 0)
(defparameter *jaudio-upload-iram-mm* 0)
(defparameter *jaudio-upload-iram-len* 0)
(defparameter *jaudio-needs-resume* 0)
(defparameter *jaudio-said* 0)

(defun jaudio-light-p (crc)
  "return 1 if JAudio CRC uses the light protocol (#x88881111), else 0"
  (declare (type u32 crc))
  (if (/= (logand (jaudio-ucode-flags crc) +jaudio-light-protocol+) 0) 1 0))

(defun jaudio-accepts-rom-boot-p ()
  "return 1 when JAudio is idle between mail packets (not inside a multi-word mail or light render)"
  (if (and (= *jaudio-mail-left* 0) (= *jaudio-light-rendering* 0)) 1 0))

(defun jaudio-reset ()
  "clear all JAudio DSP HLE state"
  (dotimes (i 256) (setf (aref *jaudio-sync-skip* i) 0))
  (dotimes (i 64) (setf (aref *jaudio-cmd-buf* i) 0))
  (setq *jaudio-flags* 0 *jaudio-crc* 0
        *jaudio-mail-word* 0 *jaudio-mail-left* 0 *jaudio-mail-at* 0
        *jaudio-halted* 0 *jaudio-light-rendering* 0
        *jaudio-sync-max-voice* 0
        *jaudio-cmd-rd* 0 *jaudio-cmd-wr* 0 *jaudio-cmd-pending* 0 *jaudio-cmd-can-exec* 1
        *jaudio-req-frames* 0 *jaudio-voices-per-frame* 0 *jaudio-curr-frame* 0 *jaudio-curr-voice* 0
        *jaudio-vpb-base* 0 *jaudio-reverb-pb-base* 0 *jaudio-aram-base* 0
        *jaudio-out-vol* 0 *jaudio-out-lbuf* 0 *jaudio-out-rbuf* 0
        *jaudio-upload-iram-mm* 0 *jaudio-upload-iram-len* 0
        *jaudio-needs-resume* 0 *jaudio-said* 0)
  nil)

(defun jaudio-init (crc)
  "initialize or resume JAudio HLE for CRC; returns 1 if resumed (DSP_RESUME sent), 0 if fresh"
  (declare (type u32 crc))
  (if (and (= *jaudio-needs-resume* 1) (= *jaudio-crc* crc))
      (progn
        (setq *jaudio-needs-resume* 0
              *jaudio-mail-left* 0
              *jaudio-mail-at* 0)
        (dsp-send-mail +dsp-mail-resume+)
        1)
      (progn
        (jaudio-reset)
        (setq *jaudio-crc* crc
              *jaudio-flags* (jaudio-ucode-flags crc))
        0)))

(defun jaudio-note-once (bit msg-kind)
  "log an unimplemented JAudio HLE detail once per reset"
  (declare (type u32 bit msg-kind))
  (when (= (logand *jaudio-said* bit) 0)
    (setq *jaudio-said* (logior *jaudio-said* bit))
    (case msg-kind
      (0 (say 1 "dsp: jaudio voice synthesis is not described yet; output frames are silent"))
      (1 (say 1 "dsp: jaudio command 0C GBA crypto is not described yet"))))
  nil)

(defun jaudio-cmd-write (val)
  (declare (type u32 val))
  (setf (aref *jaudio-cmd-buf* *jaudio-cmd-wr*) val)
  (setq *jaudio-cmd-wr* (logand (+ *jaudio-cmd-wr* 1) 63))
  nil)

(defun jaudio-cmd-advance (n)
  (declare (type u32 n))
  (setq *jaudio-cmd-rd* (logand (+ *jaudio-cmd-rd* n) 63))
  nil)

(defun jaudio-send-ack (done-p sync-val)
  "send JAudio command ACK (DONE-P=0: STANDARD, DONE-P=1: DONE_RENDERING)"
  (declare (type u8 done-p) (type u16 sync-val))
  (if (/= (logand *jaudio-flags* +jaudio-light-protocol+) 0)
      (let ((v (wrap 16 (+ (* 2 (logand (ash sync-val -8) #x7F)) #x62))))
        (declare (type u16 v))
        (dsp-send-mail (logior #x80000000 (the u32 v))))
      (if (/= done-p 0)
          (dsp-send-mail +dsp-mail-frame-end+)
          (progn
            (dsp-send-mail +dsp-mail-sync+)
            (dsp-mail-push (logior #xF3550000 (the u32 sync-val))))))
  nil)

(defun jaudio-zero-out-buf (addr)
  "write +jaudio-frame-samples+ (80) silent 16-bit samples to physical MRAM ADDR"
  (declare (type u32 addr))
  (let* ((pa (logand addr (if (= +gc-wii+ 1) #x1FFFFFFF #x03FFFFFF)))
         (ram (gc-ram-span-p pa +jaudio-frame-bytes+)))
    (declare (type u32 pa) (type u8 ram))
    (if (/= ram 0)
        (progn
          (gc-gx-touch-range pa +jaudio-frame-bytes+)
          (dotimes (i 40)
            (mem-write 32 (+ pa (ash i 2)) 0))
          (when (= ram 1) (gc-code-range pa +jaudio-frame-bytes+)))
        (dotimes (i +jaudio-frame-samples+)
          (gc-write16 (+ pa (ash i 1)) 0))))
  nil)

(defun jaudio-finalize-frame ()
  "write silent L/R frame buffers to MRAM and advance output pointers by 0xA0 bytes"
  (jaudio-note-once 1 0)
  (when (/= *jaudio-out-lbuf* 0)
    (jaudio-zero-out-buf *jaudio-out-lbuf*)
    (setq *jaudio-out-lbuf* (wrap 32 (+ *jaudio-out-lbuf* +jaudio-frame-bytes+))))
  (when (/= *jaudio-out-rbuf* 0)
    (jaudio-zero-out-buf *jaudio-out-rbuf*)
    (setq *jaudio-out-rbuf* (wrap 32 (+ *jaudio-out-rbuf* +jaudio-frame-bytes+))))
  nil)

(defun jaudio-vpb-phys-word (idx tiny)
  "map canonical VPB u16 word IDX to physical word offset in MRAM (or #xFFFFFFFF if unmapped in TINY_VPB)"
  (declare (type u32 idx) (type u8 tiny))
  (if (= tiny 0)
      idx
      (cond ((< idx #x18) idx)
            ((and (>= idx #x30) (< idx #x48)) (- idx #x18))
            ((and (>= idx #x58) (< idx #x68)) (- idx #x28))
            ((>= idx #x80) (- idx #x40))
            (t #xFFFFFFFF))))

(defun jaudio-vpb-rd16 (pa ram tiny idx)
  "read canonical VPB u16 word IDX directly from MRAM at PA"
  (declare (type u32 pa idx) (type u8 ram tiny))
  (let ((pw (jaudio-vpb-phys-word idx tiny)))
    (declare (type u32 pw))
    (if (= pw #xFFFFFFFF)
        0
        (let ((addr (+ pa (ash pw 1))))
          (declare (type u32 addr))
          (if (/= ram 0) (mem-read 16 addr) (gc-read16 addr))))))

(defun jaudio-vpb-wr16 (pa ram tiny idx val)
  "write canonical VPB u16 word IDX directly to MRAM at PA (mutable prefix only)"
  (declare (type u32 pa idx) (type u8 ram tiny) (type u16 val))
  (let ((pw (jaudio-vpb-phys-word idx tiny))
        (limit (if (/= tiny 0) #x40 #x80)))
    (declare (type u32 pw limit))
    (when (< pw limit)
      (let ((addr (+ pa (ash pw 1))))
        (declare (type u32 addr))
        (if (/= ram 0) (mem-write 16 addr val) (gc-write16 addr val)))))
  nil)

(defun jaudio-vpb-rd32 (pa ram tiny hi-idx)
  (declare (type u32 pa hi-idx) (type u8 ram tiny))
  (logior (ash (the u32 (jaudio-vpb-rd16 pa ram tiny hi-idx)) 16)
          (the u32 (jaudio-vpb-rd16 pa ram tiny (+ hi-idx 1)))))

(defun jaudio-vpb-wr32 (pa ram tiny hi-idx val)
  (declare (type u32 pa hi-idx val) (type u8 ram tiny))
  (jaudio-vpb-wr16 pa ram tiny hi-idx (wrap 16 (ash val -16)))
  (jaudio-vpb-wr16 pa ram tiny (+ hi-idx 1) (wrap 16 val))
  nil)

(defun jaudio-step-pcm-aram (pa ram tiny req elem-bytes)
  "advance VPB sample cursors for PCM8/PCM16 from ARAM ([DOLPHIN] DownloadPCMSamplesFromARAM)"
  (declare (type u32 pa req elem-bytes) (type u8 ram tiny))
  (when (/= (jaudio-vpb-rd16 pa ram tiny +jvpb-reset-vpb+) 0)
    (let ((cur (jaudio-vpb-rd32 pa ram tiny +jvpb-cur-pos-h+))
          (end (jaudio-vpb-rd32 pa ram tiny +jvpb-loop-start-h+))
          (base (jaudio-vpb-rd32 pa ram tiny +jvpb-base-addr-h+)))
      (declare (type u32 cur end base))
      (jaudio-vpb-wr32 pa ram tiny +jvpb-rem-len-h+ (wrap 32 (- end cur)))
      (jaudio-vpb-wr32 pa ram tiny +jvpb-cur-aram-h+ (wrap 32 (+ base (* cur elem-bytes))))))
  (jaudio-vpb-wr16 pa ram tiny +jvpb-end-reached+ 0)
  (let ((left req) (guard 0))
    (declare (type u32 left guard))
    (loop while (and (> left 0) (< guard 64)) do
      (setq guard (+ guard 1))
      (when (/= (jaudio-vpb-rd16 pa ram tiny +jvpb-end-reached+) 0)
        (jaudio-vpb-wr16 pa ram tiny +jvpb-end-reached+ 0)
        (when (= (jaudio-vpb-rd16 pa ram tiny +jvpb-is-looping+) 0)
          (jaudio-vpb-wr16 pa ram tiny +jvpb-done+ 1)
          (return-from jaudio-step-pcm-aram nil))
        (let ((lp (jaudio-vpb-rd32 pa ram tiny +jvpb-loop-addr-h+))
              (end (jaudio-vpb-rd32 pa ram tiny +jvpb-loop-start-h+))
              (base (jaudio-vpb-rd32 pa ram tiny +jvpb-base-addr-h+)))
          (declare (type u32 lp end base))
          (jaudio-vpb-wr32 pa ram tiny +jvpb-cur-pos-h+ lp)
          (jaudio-vpb-wr32 pa ram tiny +jvpb-rem-len-h+ (wrap 32 (- end lp)))
          (jaudio-vpb-wr32 pa ram tiny +jvpb-cur-aram-h+ (wrap 32 (+ base (* lp elem-bytes))))))
      (let* ((rem (jaudio-vpb-rd32 pa ram tiny +jvpb-rem-len-h+))
             (take (min rem left))
             (new-rem (- rem take)))
        (declare (type u32 rem take new-rem))
        (jaudio-vpb-wr32 pa ram tiny +jvpb-rem-len-h+ new-rem)
        (jaudio-vpb-wr32 pa ram tiny +jvpb-cur-aram-h+
                         (wrap 32 (+ (jaudio-vpb-rd32 pa ram tiny +jvpb-cur-aram-h+) (* take elem-bytes))))
        (setq left (- left take))
        (when (= new-rem 0)
          (jaudio-vpb-wr16 pa ram tiny +jvpb-end-reached+ 1)))))
  nil)

(defun jaudio-step-afc-aram (pa ram tiny req src-type)
  "advance VPB sample cursors for AFC HQ/LQ from ARAM ([DOLPHIN] DownloadAFCSamplesFromARAM)"
  (declare (type u32 pa req src-type) (type u8 ram tiny))
  (when (/= (jaudio-vpb-rd16 pa ram tiny +jvpb-reset-vpb+) 0)
    (jaudio-vpb-wr16 pa ram tiny +jvpb-afc-rem-decoded+ 0)
    (jaudio-vpb-wr32 pa ram tiny +jvpb-rem-len-h+ (jaudio-vpb-rd32 pa ram tiny +jvpb-loop-start-h+))
    (jaudio-vpb-wr32 pa ram tiny +jvpb-cur-aram-h+ (jaudio-vpb-rd32 pa ram tiny +jvpb-base-addr-h+)))
  (let ((left req) (guard 0))
    (declare (type u32 left guard))
    (loop while (< guard 64) do
      (setq guard (+ guard 1))
      (let* ((cached (min (the u32 (jaudio-vpb-rd16 pa ram tiny +jvpb-afc-rem-decoded+)) 16))
             (take (min cached left)))
        (declare (type u32 cached take))
        (jaudio-vpb-wr16 pa ram tiny +jvpb-afc-rem-decoded+ (wrap 16 (- cached take)))
        (setq left (- left take))
        (when (= left 0)
          (return-from jaudio-step-afc-aram nil))
        (let ((rem (jaudio-vpb-rd32 pa ram tiny +jvpb-rem-len-h+)))
          (declare (type u32 rem))
          (if (<= left rem)
              (let* ((blocks (ash (+ left #xF) -4))
                     (decoded (ash blocks 4)))
                (declare (type u32 blocks decoded))
                (if (< decoded rem)
                    (progn
                      (jaudio-vpb-wr16 pa ram tiny +jvpb-afc-rem-decoded+ (wrap 16 (- decoded left)))
                      (jaudio-vpb-wr32 pa ram tiny +jvpb-rem-len-h+ (- rem decoded)))
                    (progn
                      (jaudio-vpb-wr16 pa ram tiny +jvpb-afc-rem-decoded+ (wrap 16 (- rem left)))
                      (jaudio-vpb-wr32 pa ram tiny +jvpb-rem-len-h+ 0)))
                (jaudio-vpb-wr32 pa ram tiny +jvpb-cur-aram-h+
                                 (wrap 32 (+ (jaudio-vpb-rd32 pa ram tiny +jvpb-cur-aram-h+) (* blocks src-type))))
                (return-from jaudio-step-afc-aram nil))
              (progn
                (when (> rem 0)
                  (let ((blocks (ash (+ rem #xF) -4)))
                    (declare (type u32 blocks))
                    (setq left (- left rem))
                    (jaudio-vpb-wr32 pa ram tiny +jvpb-cur-aram-h+
                                     (wrap 32 (+ (jaudio-vpb-rd32 pa ram tiny +jvpb-cur-aram-h+) (* blocks src-type))))))
                (when (= (jaudio-vpb-rd16 pa ram tiny +jvpb-is-looping+) 0)
                  (jaudio-vpb-wr16 pa ram tiny +jvpb-done+ 1)
                  (jaudio-vpb-wr32 pa ram tiny +jvpb-rem-len-h+ 0)
                  (return-from jaudio-step-afc-aram nil))
                (let* ((lp (jaudio-vpb-rd32 pa ram tiny +jvpb-loop-addr-h+))
                       (lp-off (* (ash lp -4) src-type))
                       (rem-dec (- 16 (logand lp #xF)))
                       (new-rem (wrap 32 (- (jaudio-vpb-rd32 pa ram tiny +jvpb-loop-start-h+) rem-dec lp))))
                  (declare (type u32 lp lp-off rem-dec new-rem))
                  (jaudio-vpb-wr32 pa ram tiny +jvpb-cur-aram-h+
                                   (wrap 32 (+ (jaudio-vpb-rd32 pa ram tiny +jvpb-base-addr-h+) lp-off src-type)))
                  (jaudio-vpb-wr16 pa ram tiny +jvpb-afc-rem-decoded+ (wrap 16 rem-dec))
                  (jaudio-vpb-wr32 pa ram tiny +jvpb-rem-len-h+ new-rem))))))))
  nil)

(defun jaudio-step-pcm-mram (pa ram tiny req)
  "advance VPB sample cursors for streaming PCM16 from MRAM ([DOLPHIN] DownloadRawSamplesFromMRAM)"
  (declare (type u32 pa req) (type u8 ram tiny))
  (let ((rem (jaudio-vpb-rd32 pa ram tiny +jvpb-rem-len-h+))
        (cur-h (the u32 (jaudio-vpb-rd16 pa ram tiny +jvpb-cur-pos-h+)))
        (lp-h (the u32 (jaudio-vpb-rd16 pa ram tiny +jvpb-loop-start-h+))))
    (declare (type u32 rem cur-h lp-h))
    (if (> req rem)
        (progn
          (jaudio-vpb-wr16 pa ram tiny +jvpb-cur-pos-h+ (wrap 16 (+ cur-h rem)))
          (jaudio-vpb-wr16 pa ram tiny +jvpb-done+ 1)
          (jaudio-vpb-wr32 pa ram tiny +jvpb-rem-len-h+ 0))
        (let ((before (wrap 16 (- lp-h cur-h))))
          (declare (type u16 before))
          (jaudio-vpb-wr32 pa ram tiny +jvpb-rem-len-h+ (- rem req))
          (jaudio-vpb-wr16 pa ram tiny +jvpb-samples-before-loop+ before)
          (if (<= req (the u32 before))
              (jaudio-vpb-wr16 pa ram tiny +jvpb-cur-pos-h+ (wrap 16 (+ cur-h req)))
              (jaudio-vpb-wr16 pa ram tiny +jvpb-cur-pos-h+ (wrap 16 (- req (the u32 before))))))))
  nil)

(defun jaudio-step-voice (voice-id)
  "advance one active JAudio VPB's cursors, volume ramps, and done flag ([DOLPHIN] AddVoice)"
  (declare (type u32 voice-id))
  (when (= *jaudio-vpb-base* 0)
    (return-from jaudio-step-voice nil))
  (let* ((tiny (if (/= (logand *jaudio-flags* +jaudio-tiny-vpb+) 0) 1 0))
         (total-bytes (if (/= tiny 0) #x100 #x180))
         (wr-bytes (if (/= tiny 0) #x80 #x100))
         (pa (logand (wrap 32 (+ *jaudio-vpb-base* (* voice-id total-bytes)))
                     (if (= +gc-wii+ 1) #x1FFFFFFF #x03FFFFFF)))
         (ram (gc-ram-span-p pa total-bytes)))
    (declare (type u8 tiny ram) (type u32 total-bytes wr-bytes pa))
    (when (/= ram 0) (gc-gx-touch-range pa total-bytes))
    (when (or (= (jaudio-vpb-rd16 pa ram tiny +jvpb-enabled+) 0)
              (/= (jaudio-vpb-rd16 pa ram tiny +jvpb-done+) 0))
      (return-from jaudio-step-voice nil))
    (let* ((ratio (the u32 (jaudio-vpb-rd16 pa ram tiny +jvpb-resampling-ratio+)))
           (frac (the u32 (jaudio-vpb-rd16 pa ram tiny +jvpb-cur-pos-frac+)))
           (src (the u32 (jaudio-vpb-rd16 pa ram tiny +jvpb-src-type+)))
           (end-pos (+ frac (* +jaudio-frame-samples+ ratio)))
           (needed (ash end-pos -12)))
      (declare (type u32 ratio frac src end-pos needed))
      (when (= (jaudio-vpb-rd16 pa ram tiny +jvpb-use-constant-sample+) 0)
        (case src
          (8 (jaudio-step-pcm-aram pa ram tiny needed 1)
             (jaudio-vpb-wr16 pa ram tiny +jvpb-cur-pos-frac+ (wrap 16 (logand end-pos #xFFF))))
          (16 (jaudio-step-pcm-aram pa ram tiny needed 2)
              (jaudio-vpb-wr16 pa ram tiny +jvpb-cur-pos-frac+ (wrap 16 (logand end-pos #xFFF))))
          ((5 9) (jaudio-step-afc-aram pa ram tiny needed src)
                 (jaudio-vpb-wr16 pa ram tiny +jvpb-cur-pos-frac+ (wrap 16 (logand end-pos #xFFF))))
          (33 (jaudio-step-pcm-mram pa ram tiny needed)
              (jaudio-vpb-wr16 pa ram tiny +jvpb-cur-pos-frac+ (wrap 16 (logand end-pos #xFFF))))
          ((0 3)
           (let ((sh (if (= src 0) 1 2)))
             (declare (type u32 sh))
             (jaudio-vpb-wr16 pa ram tiny +jvpb-cur-pos-frac+
                              (wrap 16 (ash (wrap 32 (+ (ash frac sh) (* +jaudio-frame-samples+ (ash ratio (- sh 1))))) (- sh))))))
          (1 (jaudio-vpb-wr16 pa ram tiny +jvpb-cur-pos-frac+
                              (wrap 16 (+ frac (* +jaudio-frame-samples+ (ash ratio -1))))))
          ((4 7 10 11 12)
           (jaudio-vpb-wr16 pa ram tiny +jvpb-cur-pos-frac+
                            (wrap 16 (ash (logand (+ (ash frac 6) (* +jaudio-frame-samples+ (ash ratio 5))) #x3FFFFF) -6)))))))
    (if (/= (jaudio-vpb-rd16 pa ram tiny +jvpb-use-dolby-vol+) 0)
        (progn
          (when (/= (jaudio-vpb-rd16 pa ram tiny +jvpb-end-requested+) 0)
            (let* ((cur (sext 16 (jaudio-vpb-rd16 pa ram tiny +jvpb-dolby-vol-cur+)))
                   (half (truncate cur 2)))
              (declare (type s32 cur half))
              (jaudio-vpb-wr16 pa ram tiny +jvpb-dolby-vol-target+ (wrap 16 half))
              (when (= half 0)
                (jaudio-vpb-wr16 pa ram tiny +jvpb-done+ 1))))
          (jaudio-vpb-wr16 pa ram tiny +jvpb-dolby-vol-cur+
                           (jaudio-vpb-rd16 pa ram tiny +jvpb-dolby-vol-target+)))
        (let ((num-ch (if (/= (logand *jaudio-flags* +jaudio-four-dests+) 0) 4 6)))
          (declare (type u32 num-ch))
          (when (/= (jaudio-vpb-rd16 pa ram tiny +jvpb-end-requested+) 0)
            (let ((all-mute 1))
              (declare (type u8 all-mute))
              (dotimes (i num-ch)
                (let* ((off (+ +jvpb-channels+ (* i 4)))
                       (cur (sext 16 (jaudio-vpb-rd16 pa ram tiny (+ off 2))))
                       (half (truncate cur 2)))
                  (declare (type u32 off) (type s32 cur half))
                  (jaudio-vpb-wr16 pa ram tiny (+ off 1) (wrap 16 half))
                  (when (/= half 0) (setq all-mute 0))))
              (when (/= all-mute 0)
                (jaudio-vpb-wr16 pa ram tiny +jvpb-done+ 1))))
          (dotimes (i num-ch)
            (let* ((off (+ +jvpb-channels+ (* i 4)))
                   (cid (jaudio-vpb-rd16 pa ram tiny off)))
              (declare (type u32 off) (type u16 cid))
              (when (/= cid 0)
                (let* ((cur (sext 16 (jaudio-vpb-rd16 pa ram tiny (+ off 2))))
                       (tgt (sext 16 (jaudio-vpb-rd16 pa ram tiny (+ off 1))))
                       (delta (if (/= (logand *jaudio-flags* +jaudio-explicit-step+) 0) tgt (- tgt cur)))
                       (step (truncate (ash delta 16) +jaudio-frame-samples+)))
                  (declare (type s32 cur tgt delta step))
                  (when (or (/= cur 0) (/= step 0))
                    (let ((nv (wrap 32 (+ (ash cur 16) (* step +jaudio-frame-samples+)))))
                      (declare (type u32 nv))
                      (jaudio-vpb-wr16 pa ram tiny (+ off 2) (wrap 16 (ash (sext 32 nv) -16)))))))))))
    (when (= (jaudio-vpb-rd16 pa ram tiny +jvpb-use-constant-sample+) 0)
      (jaudio-vpb-wr16 pa ram tiny +jvpb-reset-vpb+ 0))
    (when (= ram 1) (gc-code-range pa wr-bytes)))
  nil)

(defun jaudio-render-audio ()
  "advance JAudio frame rendering up to *jaudio-sync-max-voice* ([DOLPHIN] Zelda.cpp)"
  (when (= *jaudio-curr-frame* *jaudio-req-frames*)
    (return-from jaudio-render-audio nil))
  (loop while (< *jaudio-curr-frame* *jaudio-req-frames*) do
    (let ((num-voices (min (the u32 *jaudio-voices-per-frame*) 4096)))
      (declare (type u32 num-voices))
      (loop while (< *jaudio-curr-voice* num-voices) do
        (when (>= *jaudio-curr-voice* *jaudio-sync-max-voice*)
          (return-from jaudio-render-audio nil))
        (let ((flags (aref *jaudio-sync-skip* (ash *jaudio-curr-voice* -4)))
              (bit (- 15 (logand *jaudio-curr-voice* 15))))
          (declare (type u16 flags) (type u32 bit))
          (when (logbitp bit flags)
            (jaudio-step-voice *jaudio-curr-voice*)))
        (setq *jaudio-curr-voice* (+ *jaudio-curr-voice* 1))))
    (when (= (logand *jaudio-flags* +jaudio-light-protocol+) 0)
      (jaudio-send-ack 0 (wrap 16 (logior #xFF00 (logand *jaudio-curr-frame* #xFF)))))
    (jaudio-finalize-frame)
    (setq *jaudio-curr-voice* 0
          *jaudio-sync-max-voice* 0
          *jaudio-curr-frame* (+ *jaudio-curr-frame* 1)))
  (if (= (logand *jaudio-flags* +jaudio-light-protocol+) 0)
      (progn
        (jaudio-send-ack 1 0)
        (setq *jaudio-cmd-can-exec* 0))
      (setq *jaudio-light-rendering* 0))
  nil)

(defun jaudio-start-render (frames vol lbuf rbuf)
  (declare (type u32 frames lbuf rbuf) (type u16 vol))
  (setq *jaudio-req-frames* frames
        *jaudio-out-vol* vol
        *jaudio-out-lbuf* lbuf
        *jaudio-out-rbuf* rbuf
        *jaudio-curr-frame* 0
        *jaudio-curr-voice* 0)
  (if (/= (logand *jaudio-flags* +jaudio-light-protocol+) 0)
      (progn
        (jaudio-send-ack 0 (wrap 16 frames))
        (setq *jaudio-light-rendering* 1))
      (jaudio-render-audio))
  nil)

;;; ---- Declarative JAudio command ISA (core/commands.lisp) -------------------------------------

(defcommands jaudio-cmd
  :width 32
  :items ((k) (aref *jaudio-cmd-buf* (logand (+ *jaudio-cmd-rd* k) 63)))
  :answers u8
  :unknown ((jaudio-cmd-advance 1) (setq *jaudio-halted* 1) 1)
  :doc "JAudio DSP microcode commands in the circular command buffer ([DOLPHIN] UCodes/Zelda.cpp);
answers 1 to stop draining pending commands (RENDER or HALT), 0 to continue")

(definsn jaudio-cmd nop-00 "10000000 ------------------------"
  (:doc "00h: NOP")
  (jaudio-cmd-advance 1) (jaudio-send-ack 0 (wrap 16 (ash insn -16))) 0)

(definsn jaudio-cmd setup "10000001 -------- voices:16 vpb:32 coeffs:32 afc:32 reverb:32"
  (:doc "01h: SETUP voices per frame, VPB base, coefficient tables, and reverb PB base")
  (setq *jaudio-voices-per-frame* (wrap 16 voices)
        *jaudio-vpb-base* vpb
        *jaudio-reverb-pb-base* reverb)
  (jaudio-cmd-advance 5)
  (jaudio-send-ack 0 (wrap 16 (ash insn -16)))
  0)

(definsn jaudio-cmd render-0d "10000010 frames:8 vol:16 lbuf:32 rbuf:32 arg0:32 arg1:32"
  (:when (/= (logand *jaudio-flags* +jaudio-combined-cmd-0d+) 0))
  (:doc "02h: RENDER audio frames with combined 0D arguments")
  (jaudio-cmd-advance 5)
  (jaudio-start-render frames (wrap 16 vol) lbuf rbuf)
  1)

(definsn jaudio-cmd render "10000010 frames:8 vol:16 lbuf:32 rbuf:32"
  (:doc "02h: RENDER audio frames into L/R MRAM buffers")
  (jaudio-cmd-advance 3)
  (jaudio-start-render frames (wrap 16 vol) lbuf rbuf)
  1)

(definsn jaudio-cmd nop-03 "10000011 ------------------------"
  (:when (= (logand *jaudio-flags* +jaudio-light-protocol+) 0))
  (:doc "03h: NOP on default protocol")
  (jaudio-cmd-advance 1) (jaudio-send-ack 0 (wrap 16 (ash insn -16))) 0)

(definsn jaudio-cmd nop-0a "10001010 ------------------------"
  (:doc "0Ah: NOP")
  (jaudio-cmd-advance 1) (jaudio-send-ack 0 (wrap 16 (ash insn -16))) 0)

(definsn jaudio-cmd nop-0b "10001011 ------------------------"
  (:doc "0Bh: NOP")
  (jaudio-cmd-advance 1) (jaudio-send-ack 0 (wrap 16 (ash insn -16))) 0)

(definsn jaudio-cmd cmd-0c-gba "10001100 ------------------------ param:32"
  (:when (/= (logand *jaudio-flags* +jaudio-gba-crypto+) 0))
  (:doc "0Ch: GBA crypto (1 parameter word)")
  (jaudio-note-once 2 1)
  (jaudio-cmd-advance 2) (jaudio-send-ack 0 (wrap 16 (ash insn -16))) 0)

(definsn jaudio-cmd cmd-0c-weird "10001100 ------------------------ param0:32 param1:32"
  (:when (/= (logand *jaudio-flags* +jaudio-weird-cmd-0c+) 0))
  (:doc "0Ch: early JAudio command (2 parameter words)")
  (jaudio-cmd-advance 3) (jaudio-send-ack 0 (wrap 16 (ash insn -16))) 0)

(definsn jaudio-cmd cmd-0c-nop "10001100 ------------------------"
  (:doc "0Ch: NOP")
  (jaudio-cmd-advance 1) (jaudio-send-ack 0 (wrap 16 (ash insn -16))) 0)

(definsn jaudio-cmd cmd-0d-nop "10001101 ------------------------"
  (:when (/= (logand *jaudio-flags* +jaudio-no-cmd-0d+) 0))
  (:doc "0Dh: NOP on microcodes without command 0D")
  (jaudio-cmd-advance 1) (jaudio-send-ack 0 (wrap 16 (ash insn -16))) 0)

(definsn jaudio-cmd cmd-0d "10001101 ------------------------ param:32"
  (:doc "0Dh: 1-parameter command")
  (jaudio-cmd-advance 2) (jaudio-send-ack 0 (wrap 16 (ash insn -16))) 0)

(definsn jaudio-cmd set-aram-base "10001110 ------------------------ base:32"
  (:doc "0Eh: set MRAM base address replacing ARAM on Wii")
  (setq *jaudio-aram-base* base)
  (jaudio-cmd-advance 2) (jaudio-send-ack 0 (wrap 16 (ash insn -16))) 0)

(definsn jaudio-cmd nop-0f "10001111 ------------------------"
  (:doc "0Fh: NOP")
  (jaudio-cmd-advance 1) (jaudio-send-ack 0 (wrap 16 (ash insn -16))) 0)

(define-commands jaudio-cmd :run jaudio-cmd-run :takes jaudio-cmd-takes)

(defun jaudio-run-pending ()
  "drain queued JAudio commands until empty, rendering, or waiting for MAIL_CONTINUE"
  (when (or (/= *jaudio-curr-frame* *jaudio-req-frames*)
            (= *jaudio-cmd-can-exec* 0)
            (/= *jaudio-halted* 0))
    (return-from jaudio-run-pending nil))
  (loop while (> *jaudio-cmd-pending* 0) do
    (when (= *jaudio-cmd-rd* *jaudio-cmd-wr*)
      (setq *jaudio-cmd-pending* 0)
      (return-from jaudio-run-pending nil))
    (let ((w (aref *jaudio-cmd-buf* *jaudio-cmd-rd*)))
      (declare (type u32 w))
      (if (not (logbitp 31 w))
          (jaudio-cmd-advance 1)
          (progn
            (setq *jaudio-cmd-pending* (- *jaudio-cmd-pending* 1))
            (when (/= (jaudio-cmd-run) 0)
              (return-from jaudio-run-pending nil))))))
  nil)

;;; ---- Declarative JAudio CPU->DSP mailbox protocols (core/commands.lisp) ----------------------

(defcommands jaudio-mail-default
  :width 32 :item m
  :word *jaudio-mail-word* :left *jaudio-mail-left* :at *jaudio-mail-at*
  :unknown ((setq *jaudio-halted* 1))
  :doc "JAudio default CPU->DSP mail stream: task controls, 10-word ucode swap, voice/frame syncs, and command packets")

(definsn jaudio-mail-default new-ucode "1--------------- 0000000000000001"
  (:doc "CDD10001h (MAIL_NEW_UCODE): flush pending commands, capture 10-word PrepareBootUCode descriptor, swap ucode")
  (:then (nil)
         (nil)
         (nil)
         ((setq *jaudio-upload-iram-mm* m))
         ((setq *jaudio-upload-iram-len* (logand m #xFFFF)))
         (nil)
         (nil)
         (nil)
         (nil)
         (nil)
         (:end (setq *jaudio-needs-resume* 1)
               (dsp-swap-ucode *jaudio-upload-iram-mm* *jaudio-upload-iram-len*)))
  (setq *jaudio-cmd-can-exec* 1)
  (jaudio-run-pending))

(definsn jaudio-mail-default reset "1--------------- 0000000000000010"
  (:doc "CDD10002h (MAIL_RESET): halt and return to ROM microcode")
  (setq *jaudio-halted* 1)
  (dsp-reset-to-rom))

(definsn jaudio-mail-default continue "1--------------- 0000000000000011"
  (:doc "CDD10003h (MAIL_CONTINUE): allow command execution after DSP_FRAME_END")
  (setq *jaudio-cmd-can-exec* 1)
  (jaudio-run-pending))

(definsn jaudio-mail-default halt "1--------------- ----------------"
  (:doc "CDD10000h (MAIL_RESUME) or unknown task mail: halt")
  (setq *jaudio-halted* 1))

(definsn jaudio-mail-default sync-frame "0--------------- 0000000000000000"
  (:when (and (/= *jaudio-curr-frame* *jaudio-req-frames*)
              (/= (logand *jaudio-flags* +jaudio-sync-per-frame+) 0)))
  (:doc "Per-frame voice skip sync (2 follow-up words)")
  (:then ((setf (aref *jaudio-sync-skip* 0) (wrap 16 (ash m -16))
                (aref *jaudio-sync-skip* 1) (wrap 16 m))
          (jaudio-render-audio))
         ((setf (aref *jaudio-sync-skip* 2) (wrap 16 (ash m -16))
                (aref *jaudio-sync-skip* 3) (wrap 16 m)
                *jaudio-sync-max-voice* #xFFFF)
          (jaudio-render-audio))))

(definsn jaudio-mail-default sync-voices "0--------------- 0000000000000000"
  (:when (/= *jaudio-curr-frame* *jaudio-req-frames*))
  (:doc "Per-16-voice sync (1 follow-up word)")
  (:then ((setq *jaudio-sync-max-voice* (ash (+ (logand (ash m -16) #xF) 1) 4))
          (setf (aref *jaudio-sync-skip* (logand (ash m -16) #xFF)) (wrap 16 m))
          (jaudio-render-audio))))

(definsn jaudio-mail-default sync-idle "0--------------- 0000000000000000"
  (:doc "Sync mail received while no render is active: halt")
  (setq *jaudio-halted* 1))

(definsn jaudio-mail-default cmd-packet "0--------------- count:16"
  (:doc "Counted command packet: COUNT words pushed to the command buffer, then drained")
  (:then (:times count (jaudio-cmd-write m))
         (:end (setq *jaudio-cmd-pending* (+ *jaudio-cmd-pending* 1))
               (jaudio-run-pending))))

(define-commands jaudio-mail-default :take jaudio-take-default)

(defcommands jaudio-mail-light
  :width 32 :item m
  :word *jaudio-mail-word* :left *jaudio-mail-left* :at *jaudio-mail-at*
  :unknown (nil)
  :doc "JAudio light CPU->DSP mail stream: command word plus JAUDIO-CMD-TAKES parameters, or render sync")

(definsn jaudio-mail-light render-sync "--------------------------------"
  (:when (/= *jaudio-light-rendering* 0))
  (:doc "Render sync mail (0): render all voices and raise DSPINT")
  (setq *jaudio-sync-max-voice* #xFFFFFFFF)
  (dotimes (i 256) (setf (aref *jaudio-sync-skip* i) #xFFFF))
  (jaudio-render-audio)
  (setq *dspcr* (logior *dspcr* #x80))
  (dsp-update-interrupts))

(definsn jaudio-mail-light nop-03 "10000011 ------------------------"
  (:doc "03h: rejump to dispatcher with no ACK")
  nil)

(definsn jaudio-mail-light command "1-------------------------------"
  (:doc "Light-protocol command: parameter count derived from JAUDIO-CMD encodings")
  (:then (:times (jaudio-cmd-takes insn) (jaudio-cmd-write m))
         (:end (setq *jaudio-cmd-pending* (+ *jaudio-cmd-pending* 1))
               (jaudio-run-pending)))
  (jaudio-cmd-write insn))

(define-commands jaudio-mail-light :take jaudio-take-light)

(defun jaudio-handle-mail (m)
  "dispatch one CPU->DSP mail to the active JAudio microcode"
  (declare (type u32 m))
  (when (= *jaudio-halted* 0)
    (if (/= (logand *jaudio-flags* +jaudio-light-protocol+) 0)
        (jaudio-take-light m)
        (jaudio-take-default m)))
  nil)
