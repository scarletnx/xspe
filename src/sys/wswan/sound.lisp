;;;; sound.lisp - Bandai WonderSwan 4-ch wavetable/voice/sweep/noise + WSC HyperVoice -> 48 kHz f32.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts [MAME src/mame/bandai/wswan_s.cpp]:
;;;;   - 4 wavetable channels reading 32x4-bit samples from internal RAM at (SND_WAVE_BASE << 6)
;;;;   - Ch2 (index 1): 8-bit direct PCM Voice mode (SND_CTRL bit 5, sample in port 89h, vol shift 94h)
;;;;   - Ch3 (index 2): hardware frequency sweep (SND_SWEEP_VALUE 8Ch, SND_SWEEP_TIME 8Dh, SND_CTRL bit 6)
;;;;   - Ch4 (index 3): 15-bit LFSR noise (8 tap presets, SND_NOISE_CTRL 8Eh, SND_CTRL bit 7)
;;;;   - WSC/SwanCrystal HyperVoice (64h-6Bh): 16-bit stereo PCM output channel
;;;;   - Mixed to 48 kHz stereo f32 via lib:define-sound-out.

(in-package :sys.wswan)

(declaim (type u8 *audio-on* *snd-wave-base* *snd-ctrl* *snd-output*
               *snd-sweep-val* *snd-sweep-time* *snd-noise-ctrl* *snd-voice-vol*
               *hv-ctrl* *hv-phase*)
         (type u64 *audio-samples* *audio-nonzero* *snd-phase-acc*)
         (type (simple-array u16 (4)) *snd-freq* *snd-cnt*)
         (type (simple-array u8 (4)) *snd-vol* *snd-pos*)
         (type (simple-array u8 (8)) *ws-noise-taps*)
         (type u16 *snd-lfsr* *snd-sweep-cnt* *hv-left* *hv-right*))

(defparameter *audio-on* 1)
(defparameter *audio-samples* 0)
(defparameter *audio-nonzero* 0)
(defparameter *snd-phase-acc* 0)
(defparameter *snd-wave-base* 0)
(defparameter *snd-ctrl* 0)
(defparameter *snd-output* 0)
(defparameter *snd-sweep-val* 0)
(defparameter *snd-sweep-time* 0)
(defparameter *snd-noise-ctrl* 0)
(defparameter *snd-voice-vol* 0)
(defparameter *snd-freq* (make-array 4 :element-type 'u16 :initial-element 0))
(defparameter *snd-cnt* (make-array 4 :element-type 'u16 :initial-element 0))
(defparameter *snd-vol* (make-array 4 :element-type 'u8 :initial-element 0))
(defparameter *snd-pos* (make-array 4 :element-type 'u8 :initial-element 0))
(defparameter *ws-noise-taps* (make-array 8 :element-type 'u8 :initial-contents '(14 10 13 4 8 6 9 11)))
(defparameter *snd-lfsr* 0)
(defparameter *snd-sweep-cnt* 0)
(defparameter *hv-left* 0)
(defparameter *hv-right* 0)
(defparameter *hv-ctrl* 0)
(defparameter *hv-phase* 0)

(define-sound-out wswan-sound-out (:rate 48000) (:full 16384))

(defun sound-reset ()
  (wswan-sound-out-reset)
  (setq *audio-samples* 0 *audio-nonzero* 0 *snd-phase-acc* 0
        *snd-wave-base* 0 *snd-ctrl* 0 *snd-output* 0
        *snd-sweep-val* 0 *snd-sweep-time* 0 *snd-noise-ctrl* 0 *snd-voice-vol* 0
        *snd-lfsr* 0 *snd-sweep-cnt* 0 *hv-left* 0 *hv-right* 0 *hv-ctrl* 0 *hv-phase* 0)
  (dotimes (i 4)
    (setf (aref *snd-freq* i) 0 (aref *snd-cnt* i) 0
          (aref *snd-vol* i) 0 (aref *snd-pos* i) 0))
  nil)

(defun sound-hypervoice-push (v)
  "Push an 8-bit sample (port 69h or SDMA target=HyperVoice) using 6Ah format bits 5:4 and stereo/mono bit 0 [MESEN]."
  (declare (type u8 v))
  (when (machine-model-has wswan :hypervoice)
    (let ((mode (logand (ash *hv-ctrl* -4) 3)))
      (declare (type u8 mode))
      (when (< mode 3)
        (let ((s (case mode
                   (0 (wrap 16 (ash (the u16 v) 8)))
                   (1 (wrap 16 (- #x10000 (ash (the u16 v) 8))))
                   (t (wrap 16 (ash (sext 8 v) 8))))))
          (declare (type u16 s))
          (if (logbitp 0 *hv-ctrl*)
              (setq *hv-left* s *hv-right* s)
              (if (= *hv-phase* 0)
                  (setq *hv-left* s *hv-phase* 1)
                  (setq *hv-right* s *hv-phase* 0)))))))
  nil)

(defun sound-wave-sample (ch pos)
  "Read 4-bit sample POS (0..31) for channel CH (0..3) from internal RAM wavetable [MAME]."
  (declare (type u8 ch pos))
  (let* ((base (ash *snd-wave-base* 6))
         (ea (+ +iram+ (logand (+ base (* ch 16) (ash pos -1)) #xFFFF)))
         (b (mem-read 8 ea)))
    (declare (type u32 base ea) (type u8 b))
    (if (= (logand pos 1) 0) (logand b #x0F) (ash b -4))))

(defun sound-step-sample ()
  "Advance 4 wavetable/voice/sweep/noise channels + HyperVoice by 64 CPU clocks (48 kHz) [MAME]."
  (let ((left 0) (right 0))
    (declare (type s32 left right))
    ;; Channel 3 frequency sweep update (~128 Hz nominal)
    (when (logbitp 6 *snd-ctrl*)
      (if (= *snd-sweep-cnt* 0)
          (let* ((f (aref *snd-freq* 2))
                 (nf (logand (+ f (sext 8 *snd-sweep-val*)) #x7FF)))
            (declare (type u16 f nf))
            (setf (aref *snd-freq* 2) nf)
            (setq *snd-sweep-cnt* (* (+ *snd-sweep-time* 1) 384)))
          (setq *snd-sweep-cnt* (- *snd-sweep-cnt* 1))))
    ;; 4 primary WonderSwan channels
    (dotimes (ch 4)
      (when (logbitp ch *snd-ctrl*)
        (let ((vol (aref *snd-vol* ch)))
          (declare (type u8 vol))
          (cond
            ;; Ch2 direct 8-bit PCM Voice mode
            ((and (= ch 1) (logbitp 5 *snd-ctrl*))
             (let* ((samp (- (the s32 vol) 128))
                    (vl (logand (ash *snd-voice-vol* -2) 3))
                    (vr (logand *snd-voice-vol* 3))
                    (sl (case vl (1 samp) (2 (ash samp -1)) (3 (ash samp -2)) (t 0)))
                    (sr (case vr (1 samp) (2 (ash samp -1)) (3 (ash samp -2)) (t 0))))
               (declare (type s32 samp sl sr) (type u8 vl vr))
               (setq left (+ left (* sl 24))
                     right (+ right (* sr 24)))))
            ;; Wavetable or Ch4 LFSR noise
            (t
             (let* ((period (max 1 (- 2048 (logand (aref *snd-freq* ch) #x7FF))))
                    (cnt (+ (aref *snd-cnt* ch) 64)))
               (declare (type u32 period cnt))
               (loop while (>= cnt period) do
                 (setq cnt (- cnt period))
                 (setf (aref *snd-pos* ch) (logand (+ (aref *snd-pos* ch) 1) 31))
                 (when (and (= ch 3) (logbitp 7 *snd-ctrl*) (logbitp 4 *snd-noise-ctrl*))
                   (let* ((tap (aref *ws-noise-taps* (logand *snd-noise-ctrl* 7)))
                          (fb (logand (logxor (ash *snd-lfsr* -7) (ash *snd-lfsr* (- tap)) 1) 1)))
                     (declare (type u8 tap fb))
                     (setq *snd-lfsr* (logand (logior (ash *snd-lfsr* 1) fb) #x7FFF)))))
               (setf (aref *snd-cnt* ch) (wrap 16 cnt)))
             (let* ((raw (if (and (= ch 3) (logbitp 7 *snd-ctrl*))
                             (if (logbitp 0 *snd-lfsr*) 15 0)
                             (sound-wave-sample ch (aref *snd-pos* ch))))
                    (signed (- (the s32 raw) 8))
                    (lv (ash vol -4))
                    (rv (logand vol #x0F)))
               (declare (type u8 raw lv rv) (type s32 signed))
               (setq left (+ left (* signed (the s32 lv) 16))
                     right (+ right (* signed (the s32 rv) 16)))))))))
    ;; WSC / SwanCrystal HyperVoice stereo 16-bit PCM
    (when (and (machine-model-has wswan :hypervoice) (logbitp 7 *hv-ctrl*))
      (let* ((sh (logand *hv-ctrl* 3))
             (hl (ash (sext 16 *hv-left*) (- (+ sh 2))))
             (hr (ash (sext 16 *hv-right*) (- (+ sh 2)))))
        (declare (type u8 sh) (type s32 hl hr))
        (setq left (+ left hl)
              right (+ right hr))))
    (setq *audio-samples* (+ *audio-samples* 1))
    (when (or (/= left 0) (/= right 0))
      (setq *audio-nonzero* (+ *audio-nonzero* 1)))
    (when (= *audio-on* 1)
      (wswan-sound-out left right)))
  nil)

(defun sound-advance (clocks)
  (declare (type u32 clocks))
  (setq *snd-phase-acc* (+ *snd-phase-acc* (* (the u64 clocks) 48000)))
  (loop while (>= *snd-phase-acc* +cpu-hz+) do
    (setq *snd-phase-acc* (- *snd-phase-acc* +cpu-hz+))
    (sound-step-sample))
  nil)
