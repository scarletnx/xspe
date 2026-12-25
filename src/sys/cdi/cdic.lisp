;;;; cdic.lisp - Philips CDIC (CD-i Controller): Mode 2 Form 1/2 & ADPCM Level A/B/C.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Described from [MAME] (src/mame/philips/cdicdic.cpp) *(unverified)*:
;;;;   00300000h..00303BFFh  16 KiB internal sector/audio buffer RAM
;;;;   00303C00h..00303FFFh  CDIC control registers:
;;;;     3C00h CMD, 3C02h TIME (hi), 3C04h TIME (lo), 3C06h FILE, 3C08h CHAN,
;;;;     3C0Ah AUDCHAN, 3FF4h AUBUF, 3FF6h XBUF, 3FFAh DMACTRL, 3FFCh ZBUF, 3FFEh RESET
;;;;   - Reads CD-ROM Mode 2 Form 1 (2048 B data) & Form 2 (2324 B audio/video)
;;;;   - Decodes CD-i / CD-ROM XA ADPCM Level A (8-bit 37.8 kHz), Level B
;;;;     (4-bit 37.8 kHz) and Level C (4-bit 18.9 kHz) stereo/mono -> 48 kHz f32

(in-package :sys.cdi)

;; CD-ROM XA / CD-i ADPCM filter coefficients (scaled by 64) [MAME] *(unverified)*
(declaim (type (simple-array s32 (4)) *xa-k0* *xa-k1*)
         (type (simple-array s32 (2)) *adpcm-prev1* *adpcm-prev2*)
         (type (simple-array u8 (16384)) *cdic-ram*))

(defparameter *xa-k0* (make-array 4 :element-type 's32 :initial-contents '(0 60 115 98)))
(defparameter *xa-k1* (make-array 4 :element-type 's32 :initial-contents '(0 0 -52 -55)))
(defparameter *adpcm-prev1* (make-array 2 :element-type 's32 :initial-element 0))
(defparameter *adpcm-prev2* (make-array 2 :element-type 's32 :initial-element 0))
(defparameter *cdic-ram* (make-array 16384 :element-type 'u8 :initial-element 0))

;; Dynamic-rate 48 kHz stereo f32 audio output for CD-i ADPCM (37800 or 18900 Hz)
(declaim (type u32 *cdic-audio-rate*))
(defparameter *cdic-audio-rate* 37800)
(define-sound-out cdic-sound-out (:rate *cdic-audio-rate*) (:full 32768))

(declaim (type u16 *cdic-cmd* *cdic-time-hi* *cdic-time-lo* *cdic-file*
               *cdic-chan* *cdic-audchan* *cdic-aubuf* *cdic-xbuf*
               *cdic-dmactrl* *cdic-zbuf*)
         (type u32 *cdic-lba* *cdic-sector-ticks* *cdic-sectors-read* *cdic-adpcm-groups*)
         (type s32 *cdic-disc-fd*)
         (type u64 *cdic-disc-size*)
         (type u8 *cdic-disc-open* *cdic-raw-mode*))

(defparameter *cdic-cmd* 0)
(defparameter *cdic-time-hi* 0)
(defparameter *cdic-time-lo* 0)
(defparameter *cdic-file* 0)
(defparameter *cdic-chan* 0)
(defparameter *cdic-audchan* 0)
(defparameter *cdic-aubuf* 0)
(defparameter *cdic-xbuf* 0)
(defparameter *cdic-dmactrl* 0)
(defparameter *cdic-zbuf* 0)
(defparameter *cdic-lba* 0)
(defparameter *cdic-sector-ticks* 0)
(defparameter *cdic-sectors-read* 0)
(defparameter *cdic-adpcm-groups* 0)
(defparameter *cdic-disc-fd* -1)
(defparameter *cdic-disc-size* 0)
(defparameter *cdic-disc-open* 0)
(defparameter *cdic-raw-mode* 1)        ; 1: 2352-byte raw sectors, 0: 2048-byte ISO

(defun cdic-reset ()
  (setq *cdic-cmd* 0 *cdic-time-hi* 0 *cdic-time-lo* 0 *cdic-file* 0
        *cdic-chan* 0 *cdic-audchan* 0 *cdic-aubuf* 0 *cdic-xbuf* 0
        *cdic-dmactrl* 0 *cdic-zbuf* 0 *cdic-lba* 0 *cdic-sector-ticks* 0
        *cdic-sectors-read* 0 *cdic-adpcm-groups* 0 *cdic-audio-rate* 37800)
  (dotimes (i 2) (setf (aref *adpcm-prev1* i) 0 (aref *adpcm-prev2* i) 0))
  (dotimes (i 16384) (setf (aref *cdic-ram* i) 0))
  (cdic-sound-out-reset)
  (scc-irq-clear +scc-irq-ext2+)
  nil)

(defun cdic-close-disc ()
  (when (and (= *cdic-disc-open* 1) (>= *cdic-disc-fd* 0))
    (host-file-close *cdic-disc-fd*))
  (setq *cdic-disc-fd* -1 *cdic-disc-size* 0 *cdic-disc-open* 0)
  nil)

(defun cdic-attach-disc (fd size)
  "Attach open host disc image FD of SIZE bytes (auto-detects 2352 raw vs 2048 ISO)."
  (declare (type s32 fd) (type u64 size))
  (cdic-close-disc)
  (setq *cdic-disc-fd* fd
        *cdic-disc-size* size
        *cdic-disc-open* 1
        *cdic-raw-mode* (if (= (mod size 2352) 0) 1 0))
  nil)

;;; ---- BCD MSF -> LBA conversion ---------------------------------------------

(defun bcd-to-bin (b)
  (declare (type u8 b))
  (+ (* (ldb (byte 4 4) b) 10) (ldb (byte 4 0) b)))

(defun cdic-time-to-lba ()
  "Decode CDIC TIME register (MM:SS:FF BCD) to sector LBA (subtracting 2s pregap)."
  (let* ((m (bcd-to-bin (ldb (byte 8 8) *cdic-time-hi*)))
         (s (bcd-to-bin (ldb (byte 8 0) *cdic-time-hi*)))
         (f (bcd-to-bin (ldb (byte 8 8) *cdic-time-lo*)))
         (abs-f (+ (* (+ (* m 60) s) 75) f)))
    (declare (type u32 m s f abs-f))
    (if (>= abs-f 150) (- abs-f 150) 0)))

;;; ---- CD-i / CD-ROM XA ADPCM Level A / B / C Decoder ------------------------

(defun adpcm-step (ch sample-raw shift filt)
  "Decode one ADPCM sample for channel CH (0=L, 1=R) and clamp to s16."
  (declare (type u8 ch shift filt) (type s32 sample-raw))
  (let* ((k0 (aref *xa-k0* (logand filt 3)))
         (k1 (aref *xa-k1* (logand filt 3)))
         (p1 (aref *adpcm-prev1* ch))
         (p2 (aref *adpcm-prev2* ch))
         (scaled (ash sample-raw (- 12 (min shift 12))))
         (pred (ash (+ (* p1 k0) (* p2 k1) 32) -6))
         (val (max -32768 (min 32767 (+ scaled pred)))))
    (declare (type s32 k0 k1 p1 p2 scaled pred val))
    (setf (aref *adpcm-prev2* ch) p1
          (aref *adpcm-prev1* ch) val)
    val))

(defun cdic-decode-adpcm-sector (buf-off coding)
  "Decode 18 CD-i ADPCM sound groups (128 bytes each) from *cdic-ram* at BUF-OFF.
   CODING byte [MAME] *(unverified)*: bit 0 stereo, bit 2 18.9kHz (Level C),
   bit 4 8-bit samples (Level A; else 4-bit Level B/C)."
  (declare (type u32 buf-off) (type u8 coding))
  (let ((stereo (logbitp 0 coding))
        (level-a (logbitp 4 coding)))
    (setq *cdic-audio-rate* (if (logbitp 2 coding) 18900 37800))
    (dotimes (sg 18)
      (let ((gbase (+ buf-off (* sg 128))))
        (declare (type u32 gbase))
        (setq *cdic-adpcm-groups* (wrap 32 (+ *cdic-adpcm-groups* 1)))
        (if level-a
            ;; Level A: 4 sound units x 28 8-bit samples (bytes 16..127)
            (dotimes (su 4)
              (let* ((hdr (aref *cdic-ram* (+ gbase 4 su)))
                     (shift (ldb (byte 4 0) hdr))
                     (filt (ldb (byte 2 4) hdr))
                     (ch (if stereo (logand su 1) 0)))
                (declare (type u8 hdr shift filt ch))
                (dotimes (s 28)
                  (let* ((raw-u (aref *cdic-ram* (+ gbase 16 (* s 4) su)))
                         (raw-s (if (>= raw-u 128) (- (the s32 raw-u) 256) (the s32 raw-u)))
                         (pcm (adpcm-step ch (ash raw-s 8) shift filt)))
                    (declare (type u8 raw-u) (type s32 raw-s pcm))
                    (if stereo
                        (when (= ch 1)
                          (cdic-sound-out (aref *adpcm-prev1* 0) pcm))
                        (cdic-sound-out pcm pcm))))))
            ;; Level B / C: 8 sound units x 28 4-bit samples (bytes 16..127)
            (dotimes (su 8)
              (let* ((hdr (aref *cdic-ram* (+ gbase 4 su)))
                     (shift (ldb (byte 4 0) hdr))
                     (filt (ldb (byte 2 4) hdr))
                     (ch (if stereo (logand su 1) 0))
                     (byte-col (ash su -1))
                     (hi-nib (= (logand su 1) 1)))
                (declare (type u8 hdr shift filt ch byte-col))
                (dotimes (s 28)
                  (let* ((b (aref *cdic-ram* (+ gbase 16 (* s 4) byte-col)))
                         (nib (if hi-nib (ldb (byte 4 4) b) (ldb (byte 4 0) b)))
                         (raw-s (if (>= nib 8) (- (the s32 nib) 16) (the s32 nib)))
                         (pcm (adpcm-step ch (ash raw-s 12) shift filt)))
                    (declare (type u8 b nib) (type s32 raw-s pcm))
                    (if stereo
                        (when (= ch 1)
                          (cdic-sound-out (aref *adpcm-prev1* 0) pcm))
                        (cdic-sound-out pcm pcm))))))))))
  nil)

;;; ---- Sector Fetch & DMA Trigger --------------------------------------------

(defun cdic-read-sector ()
  "Read one Mode 2 Form 1/2 sector at *cdic-lba* into active CDIC buffer."
  (when (= *cdic-disc-open* 0) (return-from cdic-read-sector nil))
  (let* ((stride (if (= *cdic-raw-mode* 1) 2352 2048))
         (file-off (* (the u64 *cdic-lba*) stride))
         (buf-off (if (logbitp 0 *cdic-xbuf*) #x0A00 #x0000)))
    (declare (type u32 stride buf-off) (type u64 file-off))
    (when (< (+ file-off stride) *cdic-disc-size*)
      (let ((got (host-file-read *cdic-disc-fd* file-off +cd-buf-base+ stride)))
        (declare (type s64 got))
        (when (= got stride)
          (setq *cdic-sectors-read* (wrap 32 (+ *cdic-sectors-read* 1))
                *cdic-lba* (+ *cdic-lba* 1))
          (if (= *cdic-raw-mode* 1)
              ;; Raw 2352-byte Mode 2 sector: 12 sync, 4 hdr, 8 subhdr, 2324 data
              (let ((submode (mem-read 8 (+ +cd-buf-base+ 18)))
                    (coding  (mem-read 8 (+ +cd-buf-base+ 19))))
                (declare (type u8 submode coding))
                (dotimes (i 2340)
                  (setf (aref *cdic-ram* (+ buf-off i)) (mem-read 8 (+ +cd-buf-base+ 12 i))))
                ;; Submode bit 2 = audio sector (Form 2 ADPCM)
                (when (and (logbitp 2 submode) (logbitp 5 submode))
                  (cdic-decode-adpcm-sector (+ buf-off 12) coding)))
              ;; Plain 2048-byte ISO Mode 2 Form 1 data
              (progn
                (dotimes (i 12) (setf (aref *cdic-ram* (+ buf-off i)) 0))
                (dotimes (i 2048)
                  (setf (aref *cdic-ram* (+ buf-off 12 i)) (mem-read 8 (+ +cd-buf-base+ i))))))
          ;; Mark XBUF ready and raise CDIC IRQ + trigger DMA Ch1 if armed
          (setq *cdic-xbuf* (logior (logxor *cdic-xbuf* 1) #x8000))
          (scc-irq-raise +scc-irq-ext2+)
          (when (logbitp 15 *cdic-dmactrl*)
            (scc-dma-trigger 0))))))
  nil)

(defun cdic-tick-line ()
  "At 1x CD speed (75 sectors/sec), one sector arrives every ~208 scanlines."
  (when (/= *cdic-cmd* 0)
    (setq *cdic-sector-ticks* (+ *cdic-sector-ticks* 1))
    (when (>= *cdic-sector-ticks* 208)
      (setq *cdic-sector-ticks* 0)
      (cdic-read-sector)))
  nil)

;;; ---- CDIC MMIO (00300000h..00303FFFh) --------------------------------------

(defun cdic-read (off bytes)
  (declare (type u32 off bytes))
  (cond
    ((< off #x3C00)
     (case bytes
       (1 (aref *cdic-ram* off))
       (2 (logior (ash (aref *cdic-ram* off) 8) (aref *cdic-ram* (logand (+ off 1) #x3FFF))))
       (t (logior (ash (aref *cdic-ram* off) 24)
                  (ash (aref *cdic-ram* (logand (+ off 1) #x3FFF)) 16)
                  (ash (aref *cdic-ram* (logand (+ off 2) #x3FFF)) 8)
                  (aref *cdic-ram* (logand (+ off 3) #x3FFF))))))
    (t
     (let* ((reg (logand off #x3FFE))
            (w (case reg
                 (#x3C00 *cdic-cmd*)
                 (#x3C02 *cdic-time-hi*)
                 (#x3C04 *cdic-time-lo*)
                 (#x3C06 *cdic-file*)
                 (#x3C08 *cdic-chan*)
                 (#x3C0A *cdic-audchan*)
                 (#x3FF4 (prog1 *cdic-aubuf* (setq *cdic-aubuf* (logandc2 *cdic-aubuf* #x8000))))
                 (#x3FF6 (prog1 *cdic-xbuf*
                           (setq *cdic-xbuf* (logandc2 *cdic-xbuf* #x8000))
                           (scc-irq-clear +scc-irq-ext2+)))
                 (#x3FFA *cdic-dmactrl*)
                 (#x3FFC *cdic-zbuf*)
                 (t 0))))
       (declare (type u32 reg) (type u16 w))
       (if (= bytes 1)
           (if (= (logand off 1) 0) (ldb (byte 8 8) w) (ldb (byte 8 0) w))
           w)))))

(defun cdic-write (off bytes v)
  (declare (type u32 off bytes v))
  (cond
    ((< off #x3C00)
     (case bytes
       (1 (setf (aref *cdic-ram* off) (wrap 8 v)))
       (2 (setf (aref *cdic-ram* off) (ldb (byte 8 8) v)
                (aref *cdic-ram* (logand (+ off 1) #x3FFF)) (ldb (byte 8 0) v)))
       (t (setf (aref *cdic-ram* off) (ldb (byte 8 24) v)
                (aref *cdic-ram* (logand (+ off 1) #x3FFF)) (ldb (byte 8 16) v)
                (aref *cdic-ram* (logand (+ off 2) #x3FFF)) (ldb (byte 8 8) v)
                (aref *cdic-ram* (logand (+ off 3) #x3FFF)) (ldb (byte 8 0) v)))))
    (t
     (let ((reg (logand off #x3FFE))
           (w (logand v #xFFFF)))
       (declare (type u32 reg) (type u16 w))
       (case reg
         (#x3C00 (setq *cdic-cmd* w
                       *cdic-lba* (cdic-time-to-lba)
                       *cdic-sector-ticks* 0)
                 (when (or (= w #x0023) (= w #x0024) (= w #x0028) (= w #x0029))
                   ;; Reset/Read Mode 1/2 commands
                   (cdic-read-sector)))
         (#x3C02 (setq *cdic-time-hi* w))
         (#x3C04 (setq *cdic-time-lo* w))
         (#x3C06 (setq *cdic-file* w))
         (#x3C08 (setq *cdic-chan* w))
         (#x3C0A (setq *cdic-audchan* w))
         (#x3FF4 (setq *cdic-aubuf* w))
         (#x3FF6 (setq *cdic-xbuf* w))
         (#x3FFA (setq *cdic-dmactrl* w)
                 (when (logbitp 15 w) (scc-dma-trigger 0)))
         (#x3FFC (setq *cdic-zbuf* w))
         (#x3FFE (cdic-reset))
         (t nil)))))
  nil)
