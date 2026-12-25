;;;; audio.lisp - SPG290 SPU 16-channel PCM/ADPCM + DAC FIFO -> 48 kHz stereo f32 output.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.hyperscan)

(defun hs-spu-sample-ch (spu ch)
  "Fetch and advance one sample for SPU channel CH (PCM8, PCM16, or 4-bit IMA-ADPCM) -> s32."
  (declare (type spg-spu spu) (type u32 ch))
  (let* ((mode  (aref (sspu-ch-mode spu) ch))
         (fmt   (ldb (byte 2 2) mode))       ; 0=PCM8s, 1=PCM16s LE, 2=IMA-ADPCM
         (loopp (if (logbitp 1 mode) 1 0))
         (base  (aref (sspu-ch-addr spu) ch))
         (laddr (aref (sspu-ch-loop spu) ch))
         (eaddr (aref (sspu-ch-end spu) ch))
         (phase (aref (sspu-ch-phase spu) ch))
         (step  (aref (sspu-ch-step spu) ch))
         (idx   (ash phase -16))
         (sample 0))
    (declare (type u32 mode fmt loopp base laddr eaddr phase step idx) (type s32 sample))
    (when (= base 0)
      (return-from hs-spu-sample-ch 0))
    (let ((ea (case fmt
                (0 (wrap 32 (+ base idx)))
                (1 (wrap 32 (+ base (* idx 2))))
                (t (wrap 32 (+ base (ash idx -1)))))))
      (declare (type u32 ea))
      (when (and (/= eaddr 0) (>= ea eaddr))
        (if (= loopp 1)
            (progn
              (setf (aref (sspu-ch-addr spu) ch) (if (/= laddr 0) laddr base)
                    (aref (sspu-ch-phase spu) ch) 0
                    (aref (sspu-ch-adpcm-pred spu) ch) 0
                    (aref (sspu-ch-adpcm-idx spu) ch) 0)
              (setq ea (aref (sspu-ch-addr spu) ch)
                    phase 0
                    idx 0))
            (progn
              ;; One-shot finished: stop channel
              (setf (sspu-ch-en spu) (logand (sspu-ch-en spu) (wrap 32 (lognot (ash 1 ch)))))
              (return-from hs-spu-sample-ch 0))))
      (case fmt
        ;; 0: signed 8-bit PCM
        (0
         (let ((b (hs-bus-read8 ea)))
           (declare (type u8 b))
           (setq sample (ash (if (logbitp 7 b) (- (the s32 b) 256) (the s32 b)) 8))))
        ;; 1: signed 16-bit LE PCM
        (1
         (let ((w (hs-bus-read16 ea)))
           (declare (type u16 w))
           (setq sample (if (logbitp 15 w) (- (the s32 w) 65536) (the s32 w)))))
        ;; 2: 4-bit IMA-ADPCM
        (t
         (let* ((b (hs-bus-read8 ea))
                (nib (if (= (logand idx 1) 0) (logand b #xF) (ash b -4))))
           (declare (type u8 b nib))
           (setq sample (sspu-adpcm-step spu ch nib)))))
      (setf (aref (sspu-ch-phase spu) ch) (wrap 32 (+ phase step)))
      sample)))

(defun hs-audio-step-sample ()
  "Mix one 48 kHz stereo frame across all 16 SPU channels + DAC FIFO and emit via lib:audio-put."
  (let* ((spu (spg-spu-dev *soc*))
         (en (sspu-ch-enable-mask spu))
         (acc-l 0)
         (acc-r 0))
    (declare (type spg-spu spu) (type u32 en) (type s32 acc-l acc-r))
    (when (/= en 0)
      (dotimes (ch +spg-spu-channels+)
        (when (logbitp ch en)
          (let* ((s (hs-spu-sample-ch spu ch))
                 (vl (aref (sspu-ch-vol-l spu) ch))
                 (vr (aref (sspu-ch-vol-r spu) ch)))
            (declare (type s32 s) (type u8 vl vr))
            (setq acc-l (+ acc-l (ash (* s (the s32 vl)) -7))
                  acc-r (+ acc-r (ash (* s (the s32 vr)) -7)))))))
    (let* ((sl (sspu-mix-sample-l spu acc-l))
           (sr (sspu-mix-sample-r spu acc-r))
           (fl (/ (float (max -32767 (min 32767 sl)) 1.0) 32768.0))
           (fr (/ (float (max -32767 (min 32767 sr)) 1.0) 32768.0)))
      (declare (type s32 sl sr))
      (audio-put fl fr)))
  nil)

(defun hs-audio-step-frame ()
  "Generate one full video frame of 48 kHz stereo audio (800 NTSC / 960 PAL samples)."
  (let ((n (with-machine-model (hyperscanhw) (model-value :audio-per-frame))))
    (declare (type u32 n))
    (dotimes (i n)
      (hs-audio-step-sample)))
  (spg290-sync-irqs *soc*)
  nil)
