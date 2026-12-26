;;;; apu.lisp - the Game Boy's sound: its registers over the four channels, the DIV-APU sequencer, the mixer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [PANDOCS "Audio Overview", "Audio Registers", "Audio Details"]. The four channels
;;;; are src/dev/audio/psg's, the ones the GBA's sound makes too: this file maps the
;;;; registers NR10-NR52 at $FF10-$FF26 onto them (register N at $FF10 + N),
;;;; the wave RAM at $FF30-$FF3F (the channels' one bank), and gives them their
;;;; time in the GBA's clock, four to a dot. A register reads back with its
;;;; write-only and unused bits at 1 (each register's ONES below: the "Power-Up
;;;; Sequence" table's values are each register's through them).
;;;;
;;;; The frame sequencer steps at each DIV-APU event (timer.lisp, 512 Hz).
;;;; NR52's bit 7 off turns every channel off and clears NR10-NR51; while it is
;;;; off the registers take no write but the wave RAM's and, on the monochrome
;;;; console, the NRx1 lengths ["Audio Registers", NR52]. Turned on, the
;;;; sequencer's next step is 0.
;;;;
;;;; The mixer: each channel's sample (src/dev/audio/psg: -128 to 128, 0 with its DAC
;;;; off) on the sides NR51 gives it, each side scaled by NR50's 1-8: at most
;;;; 4 x 128 x 8 = 4096 a side, times 8 to s16 (saturated: 4096 gives 32767).
;;;; The channels are a held level in the audio state (src/core/audio/audio.lisp,
;;;; format LEVEL): the output samples it at the host's rate by the HOLD rule
;;;; over the dot clock (a frame each time the host's rate in dots passes
;;;; 4194304, the channels' value then; no high-pass filter: a choice), written
;;;; in place into the host's ring (src/lib/audout.lisp).

(in-package :sys.gb)

(declaim (type u8 *apu-on* *audio-on* *vin* *apu-out*))
(defparameter *apu-on* 0)               ; NR52 bit 7
(defvar *apu-rs* (make-aud-rs) "the dot clock to the host's rate: HOLD")
(defparameter *apu-out* 0)              ; 1: the output is open, 2: none
(defparameter *audio-on* 1)             ; 0: no samples made (the binary's audio off)
(defparameter *vin* 0)                  ; NR50's VIN bits (3, 7): kept for reads, no cartridge sound is mixed

(defun psg-now () (* *dots* 4))

(defun apu-write-env (ch nr v)
  "NR12/NR22/NR42 write with zombie volume mode when channel CH is active and DAC stays on [MESEN; PANDOCS]"
  (declare (type u8 ch nr v))
  (let ((now (psg-now)))
    (declare (type u64 now))
    (psg-catch-up now)
    (let ((was-on (aref *ps-on* ch))
          (old-div (aref dev.audio.psg::*env-div* ch))
          (old-dir (aref dev.audio.psg::*env-dir* ch))
          (old-active (aref dev.audio.psg::*env-active* ch))
          (new-dir (bit-at v 3)))
      (declare (type u8 was-on old-div old-dir old-active new-dir))
      (psg-write-nr nr v now)
      (when (and (= was-on 1) (= (aref *ps-on* ch) 1))
        (let ((vol (aref *env-vol* ch)))
          (declare (type u8 vol))
          (cond ((and (= old-div 0) (= old-active 1)) (setq vol (logand (+ vol 1) 15)))
                ((= old-dir 0) (setq vol (logand (+ vol 2) 15))))
          (when (/= old-dir new-dir) (setq vol (logand (- 16 vol) 15)))
          (setf (aref *env-vol* ch) vol)))))
  nil)

(defun apu-wave-corrupt-dmg (now)
  "DMG wave RAM corruption when CH3 is retriggered within 2 dots of a sample fetch (Blargg dmg_sound 10) [MESEN]"
  (declare (type u64 now))
  (let ((next (aref dev.audio.psg::*ps-next* 2)))
    (declare (type u64 next))
    (when (and (= +gb-color+ 0) (= (aref *ps-on* 2) 1)
               (< next #xFFFFFFFFFFFFFFFF) (>= next now) (<= (- next now) 8))
      (let ((pos (ash (logand (+ (aref dev.audio.psg::*ps-phase* 2) 1) 31) -1)))
        (declare (type u8 pos))
        (if (< pos 4)
            (setf (aref *wv-ram* 0) (aref *wv-ram* pos))
            (let ((base (logand pos #xFC)))
              (declare (type u8 base))
              (dotimes (k 4)
                (setf (aref *wv-ram* k) (aref *wv-ram* (+ base k)))))))))
  nil)

(defun apu-write-nr34 (v)
  "NR34 write: apply DMG wave RAM retrigger corruption before passing trigger to PSG [MESEN]"
  (declare (type u8 v))
  (let ((now (psg-now)))
    (declare (type u64 now))
    (psg-catch-up now)
    (when (logbitp 7 v) (apu-wave-corrupt-dmg now))
    (psg-write-nr #x0E v now))
  nil)

(defun apu-wave-dmg-hit-p (now)
  "true on DMG when CH3 fetched a wave sample during the current M-cycle [MESEN]"
  (declare (type u64 now))
  (let ((next (aref dev.audio.psg::*ps-next* 2))
        (interval (* 8 (- 2048 (the u64 (aref dev.audio.psg::*ps-freq* 2))))))
    (declare (type u64 next interval))
    (and (< next #xFFFFFFFFFFFFFFFF) (>= next interval)
         (let ((last (- next interval)))
           (declare (type u64 last))
           (and (>= now last) (< (- now last) 16))))))

(defun apu-wave-read (i)
  "read Wave RAM byte I: while CH3 plays, CGB returns current sample byte; DMG returns it only on fetch cycle else $FF [MESEN]"
  (declare (type u32 i))
  (let ((now (psg-now)))
    (declare (type u64 now))
    (psg-catch-up now)
    (if (= (aref *ps-on* 2) 0)
        (aref *wv-ram* (logand i #x0F))
        (let ((cur (ash (aref dev.audio.psg::*ps-phase* 2) -1)))
          (declare (type u8 cur))
          (if (or (= +gb-color+ 1) (apu-wave-dmg-hit-p now))
              (aref *wv-ram* cur)
              #xFF)))))

(defun apu-wave-write (i v)
  "write Wave RAM byte I: while CH3 plays, CGB writes current sample byte; DMG writes only on fetch cycle [MESEN]"
  (declare (type u32 i) (type u8 v))
  (let ((now (psg-now)))
    (declare (type u64 now))
    (psg-catch-up now)
    (if (= (aref *ps-on* 2) 0)
        (setf (aref *wv-ram* (logand i #x0F)) v)
        (let ((cur (ash (aref dev.audio.psg::*ps-phase* 2) -1)))
          (declare (type u8 cur))
          (when (or (= +gb-color+ 1) (apu-wave-dmg-hit-p now))
            (setf (aref *wv-ram* cur) v)))))
  nil)

;; $FF10-$FF3F. The channels' registers are the PSG's by the same numbers; ONES are the bits that read 1. With the sound off
;; none takes a write, but on a monochrome console the lengths
(defdevice gb-sound :size #x40 :width 8 :rest #xFF)
(defmacro def-nr (name nr ones &optional off)
  `(defdevreg gb-sound ,name ,nr :access :ro :read (logior (psg-read-nr ,nr) ,ones)
     :write ((if (= *apu-on* 1) (psg-write-nr ,nr v (psg-now)) ,off))))
(defmacro def-nr-env (name ch nr ones)
  `(defdevreg gb-sound ,name ,nr :access :ro :read (logior (psg-read-nr ,nr) ,ones)
     :write ((when (= *apu-on* 1) (apu-write-env ,ch ,nr v)))))
(defmacro def-nr-length (name nr ones)
  `(def-nr ,name ,nr ,ones (when (= *psg-dmg* 1) (psg-write-len ,nr v))))
(def-nr        nr10 #x00 #x80)
(def-nr-length nr11 #x01 #x3F)
(def-nr-env    nr12 0 #x02 #x00)
(def-nr        nr13 #x03 #xFF)
(def-nr        nr14 #x04 #xBF)
(def-nr-length nr21 #x06 #x3F)
(def-nr-env    nr22 1 #x07 #x00)
(def-nr        nr23 #x08 #xFF)
(def-nr        nr24 #x09 #xBF)
(def-nr        nr30 #x0A #x7F)
(def-nr-length nr31 #x0B #xFF)
(def-nr        nr32 #x0C #x9F)
(def-nr        nr33 #x0D #xFF)
(defdevreg gb-sound nr34 #x0E :access :ro :read (logior (psg-read-nr #x0E) #xBF)
  :write ((when (= *apu-on* 1) (apu-write-nr34 v))))
(def-nr-length nr41 #x10 #xFF)
(def-nr-env    nr42 3 #x11 #x00)
(def-nr        nr43 #x12 #x00)
(def-nr        nr44 #x13 #xBF)
(defdevreg gb-sound nr50 #x14 :access :ro :read (logior (psg-read-nr #x14) *vin*)
  :write ((when (= *apu-on* 1) (setq *vin* (logand v #x88)) (psg-write-nr #x14 v (psg-now)))))
(def-nr        nr51 #x15 #x00)
(defdevreg gb-sound nr52 #x16 :access :ro :read (logior (ash *apu-on* 7) #x70 (psg-read-nr #x16))
  :write ((let ((was *apu-on*))
            (setq *apu-on* (ash v -7))
            (psg-catch-up (psg-now))
            (when (and (= was 0) (= *apu-on* 1)) (psg-power-on))
            (when (and (= was 1) (= *apu-on* 0))
              (setq *vin* 0)
              (psg-power-off)))))
(defdevreg gb-sound wave-ram (#x20 :count 16 :stride 1) :access :ro :read (apu-wave-read i)
  :write ((apu-wave-write i v)))
(define-device-access gb-sound)

(defun apu-read (a)
  "a read of $FF10-$FF3F"
  (declare (type u16 a))
  (gb-sound-read (- a #xFF10)))

(defun apu-write (a v)
  "a write to $FF10-$FF3F"
  (declare (type u16 a) (type u8 v))
  (gb-sound-write (- a #xFF10) v)
  nil)

(defun apu-div-event ()
  "a DIV-APU event: the frame sequencer's next step"
  (when (= *apu-on* 1) (psg-seq-step (psg-now)))
  nil)

(defun apu-sample ()
  "one frame at the host's rate: the channels on each side, scaled by NR50, into the ring"
  (psg-catch-up (psg-now))
  (let ((l 0) (r 0) (en *psg-enables*))
    (declare (type s32 l r))
    (when (= *apu-on* 1)
      (dotimes (c 4)
        (let ((s (aref *ps-sample* c)))
          (when (logbitp (+ c 4) en) (setq l (+ l s)))
          (when (logbitp c en) (setq r (+ r s)))))
      (setq l (* l (+ *psg-left* 1)) r (* r (+ *psg-right* 1))))
    (when (= *apu-out* 1)
      (aout-frame (aud-sat16 (* 8 l)) (aud-sat16 (* 8 r)))))
  nil)

(defun apu-tick (dots)
  "DOTS dots: the frames they bring"
  (declare (type u8 dots))
  (when (= *apu-out* 0)
    ;; the output opens with the first dots: the ring's rate, else 48 kHz's pace with no output
    (setq *apu-out* (if (and (= *audio-on* 1) (= (aout-start 0) 1)) 1 2))
    (aud-rs-set *apu-rs* 4194304 (if (= *apu-out* 1) (aout-rate) 48000) (aud-code aud-interp hold)))
  (aud-rs-hold-ticks (*apu-rs* dots)
    (apu-sample))
  nil)

(defun apu-power-on ()
  "the sound off, its channels cleared, the wave RAM $00 (a choice)"
  (setq *psg-banks* 0 *psg-dmg* (if (= *cgb* 1) 0 1) *apu-on* 0 *vin* 0)
  (aud-rs-set *apu-rs* 4194304 (aud-rs-out *apu-rs*) (aud-code aud-interp hold))
  (psg-reset)
  (dotimes (k 16) (setf (aref *wv-ram* k) 0))
  nil)
