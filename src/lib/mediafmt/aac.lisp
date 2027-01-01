;;;; aac.lisp - AAC's ADTS frames and AudioSpecificConfig, as data ([AAC2] 6.2, [AAC4] 1.6.2.1, 1.A.2).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Transcribed (syntax.lisp's vocabulary): the ADTS frame's fixed and variable headers (ISO/IEC 13818-7
;;;; 6.2, Table 5, adts_fixed_header() and adts_variable_header(), the same in ISO/IEC 14496-3 1.A.2.2), its
;;;; CRC, the sampling frequency table (Table 35 of 13818-7, 1.6.3.4 Table 1.18 of 14496-3) and the
;;;; AudioSpecificConfig an SDK hands over for raw frames (14496-3 1.6.2.1, GASpecificConfig 4.4.1 for AAC
;;;; LC with no extension). The raw_data_block (4.4.2.1: its elements, section data, scale factors, spectral
;;;; Huffman codes) is the derived decoder's.

(in-package :lib)

(defmediaframing aac-adts
  :spec "[AAC2] 6.2, [AAC4] 1.A.2.2"
  :kind :sync :sync-bits 12 :sync #xFFF
  :unit aac-adts :length aac-frame-length)

(defmediatable aac-rate
  :spec "[AAC4] 1.6.3.4, Table 1.18 (samplingFrequencyIndex)"
  :dims (16)
  :values (96000 88200 64000 48000 44100 32000 24000 22050 16000 12000 11025 8000 7350 0 0 0))

(defmediasyntax aac-adts (:spec "[AAC2] 6.2, [AAC4] 1.A.2.2" :root t :layer :bytes)
  ;; adts_fixed_header()
  (syncword (u 12) :equal #xFFF)
  (id (u 1) :doc "0 MPEG-4, 1 MPEG-2")
  (layer (u 2) :equal 0)
  (protection-absent (u 1))
  (profile-object-type (u 2) :doc "the audio object type less 1: 1 AAC LC")
  (sampling-frequency-index (u 4) :max 12)
  (private-bit (u 1))
  (channel-configuration (u 3) :doc "0: a program_config_element in the frame gives them")
  (original-copy (u 1))
  (home (u 1))
  ;; adts_variable_header()
  (copyright-identification-bit (u 1))
  (copyright-identification-start (u 1))
  (aac-frame-length (u 13) :min 7 :doc "the frame's bytes, the headers counted")
  (adts-buffer-fullness (u 11))
  (number-of-raw-data-blocks-in-frame (u 2))
  (:when (= protection-absent 0)
    (crc-check (u 16)))
  (:let rate (:table aac-rate sampling-frequency-index) :keep t)
  (:let samples (* 1024 (1+ number-of-raw-data-blocks-in-frame)) :keep t))

(defmediasyntax aac-asc (:spec "[AAC4] 1.6.2.1, 4.4.1" :root t :layer :bytes)
  (audio-object-type (u 5))
  (:when (= audio-object-type 31)
    (audio-object-type-ext (u 6)))
  (sampling-frequency-index (u 4))
  (:when (= sampling-frequency-index 15)
    (sampling-frequency (u 24)))
  (channel-configuration (u 4))
  (:let rate (if (= sampling-frequency-index 15) sampling-frequency (:table aac-rate sampling-frequency-index))
        :keep t)
  ;; GASpecificConfig() for the general audio types (AAC Main, LC, SSR, LTP, scalable)
  (:when (member audio-object-type 1 2 3 4 6 7)
    (frame-length-flag (u 1) :doc "1: 960 samples a frame")
    (depends-on-core-coder (u 1))
    (:when depends-on-core-coder
      (core-coder-delay (u 14)))
    (extension-flag (u 1))))
