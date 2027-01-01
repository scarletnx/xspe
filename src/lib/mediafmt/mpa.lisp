;;;; mpa.lisp - MPEG audio's frame header and layer III side information, as data ([MPA1] 2.4, [MPA2] 2.4).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; MP3 transcribed (syntax.lisp's vocabulary): the frame header (ISO/IEC 11172-3 2.4.1.3, 2.4.2.3), its tables
;;;; (bitrate_index, sampling_frequency: Table 2.4.2.3 and ISO/IEC 13818-3's lower sampling frequencies, 2.4.2.3),
;;;; the frame's length that follows from them (2.4.3.1: a slot is 4 bytes in layer I, 1 in II and III; 1152
;;;; samples a layer III frame at MPEG-1's rates, 576 at MPEG-2's), the CRC word (2.4.1.4) and layer III's
;;;; side information (2.4.1.7, 13818-3's 2.4.1.7 for one granule). MPEG 2.5 (the 8 kHz family, the sync's
;;;; twelfth bit 0) is not ISO's: Fraunhofer's extension, as FFmpeg reads it ([FFMPEG] mpegaudiodecheader.c).
;;;; The main data (scale factors, Huffman-coded spectral values: 2.4.1.7's main_data, 2.4.3.4) is the derived
;;;; decoder's.

(in-package :lib)

(defmediaframing mpa-frames
  :spec "[MPA1] 2.4.1.3, 2.4.3.1"
  :kind :sync :sync-bits 11 :sync #x7FF     ; 12 bits of 1 in ISO's; 11 with MPEG 2.5
  :unit mpa-header :length frame-bytes)

;; kbit/s by [mpeg-1 2 2.5 as 0..1][layer I II III as 0..2][bitrate_index]; MPEG-2 and 2.5 share a row
(defmediatable mpa-bitrate
  :spec "[MPA1] 2.4.2.3 (bitrate_index), [MPA2] 2.4.2.3"
  :dims (2 3 16)
  :values (0 32 64 96 128 160 192 224 256 288 320 352 384 416 448 0
           0 32 48 56 64 80 96 112 128 160 192 224 256 320 384 0
           0 32 40 48 56 64 80 96 112 128 160 192 224 256 320 0
           0 32 48 56 64 80 96 112 128 144 160 176 192 224 256 0
           0 8 16 24 32 40 48 56 64 80 96 112 128 144 160 0
           0 8 16 24 32 40 48 56 64 80 96 112 128 144 160 0))

;; Hz by [version as the header codes it: 0 MPEG 2.5, 1 reserved, 2 MPEG-2, 3 MPEG-1][sampling_frequency]
(defmediatable mpa-rate
  :spec "[MPA1] 2.4.2.3 (sampling_frequency), [MPA2] 2.4.2.3"
  :dims (4 4)
  :values (11025 12000 8000 0  0 0 0 0  22050 24000 16000 0  44100 48000 32000 0))

(defmediasyntax mpa-header (:spec "[MPA1] 2.4.1.3, 2.4.2.3, 2.4.3.1" :root t :layer :bytes)
  (syncword (u 11) :equal #x7FF)
  (version (u 2) :doc "3 MPEG-1, 2 MPEG-2 (LSF), 0 MPEG 2.5; ISO's ID is its low bit")
  (:check (/= version 1))
  (layer (u 2) :doc "3 I, 2 II, 1 III")
  (:check (/= layer 0))
  (protection-bit (u 1) :doc "0: a CRC word follows")
  (bitrate-index (u 4))
  (:check (/= bitrate-index 15))
  (sampling-frequency (u 2))
  (:check (/= sampling-frequency 3))
  (padding-bit (u 1))
  (private-bit (u 1))
  (mode (u 2) :doc "0 stereo, 1 joint stereo, 2 dual channel, 3 single channel")
  (mode-extension (u 2))
  (copyright (u 1))
  (original (u 1))
  (emphasis (u 2))
  (:check (/= emphasis 2))
  (:when (= protection-bit 0)
    (crc-check (u 16)))
  ;; derived: the frame's length in bytes and its samples (2.4.3.1)
  (:let lsf (if (= version 3) 0 1))
  (:let layer-number (- 4 layer) :keep t)
  (:let rate (:table mpa-rate version sampling-frequency) :keep t)
  (:let channels (if (= mode 3) 1 2) :keep t)
  (:let kbps (:table mpa-bitrate lsf (1- layer-number) bitrate-index) :keep t)
  (:let samples (if (= layer-number 1) 384 (if (and (= layer-number 3) lsf) 576 1152)) :keep t)
  (:check (/= kbps 0))                                  ; free format: its length is not in the header
  (:let frame-bytes (if (= layer-number 1)
                        (* (+ (floor (* 12000 kbps) rate) padding-bit) 4)
                        (+ (floor (* (floor samples 8) 1000 kbps) rate) padding-bit)) :keep t))

;; layer III's side information after the header (and its CRC): MPEG-1 two granules, MPEG-2/2.5 one
(defmediasyntax mpa-l3-side (:spec "[MPA1] 2.4.1.7, [MPA2] 2.4.1.7" :root t :layer :bytes :params (lsf channels))
  (main-data-begin (u (if lsf 8 9)))
  (private-bits (u (if lsf (if (= channels 1) 1 2) (if (= channels 1) 5 3))) :local t)
  (:when (not lsf)
    (:repeat (ch channels :max 2)
      (:repeat (band 4 :max 4)
        (scfsi (u 1) :local t))))
  (:repeat (gr (if lsf 1 2) :max 2)
    (:repeat (ch channels :max 2)
      (part2-3-length (u 12) :local t)
      (big-values (u 9) :max 288 :local t)
      (global-gain (u 8) :local t)
      (scalefac-compress (u (if lsf 9 4)) :local t)
      (window-switching-flag (u 1) :local t)
      (:when window-switching-flag
        (block-type (u 2) :min 1 :local t)
        (mixed-block-flag (u 1) :local t)
        (:repeat (region 2 :max 2) (table-select (u 5) :local t))
        (:repeat (window 3 :max 3) (subblock-gain (u 3) :local t)))
      (:when (not window-switching-flag)
        (:repeat (region 3 :max 3) (table-select (u 5) :local t))
        (region0-count (u 4) :local t)
        (region1-count (u 3) :local t))
      (:when (not lsf) (preflag (u 1) :local t))
      (scalefac-scale (u 1) :local t)
      (count1table-select (u 1) :local t)))
  (:let side-bytes (floor (:bit-pos) 8) :keep t))
