;;;; snd.lisp - Cafe OS sndcore2 (AX) audio state, 96-voice mixer, callbacks and DRCVS settings [WUT].
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative sndcore2 HLE state from [WUT] (include/sndcore2/core.h, device.h, drcvs.h, voice.h):
;;;;   - AXInit / AXInitWithParams / AXQuit / AXIsInit, renderer sample rate (32 kHz / 48 kHz)
;;;;   - Per-device (TV=0, DRC=1) mode, final-mix callback and per-bus aux callbacks
;;;;   - App frame / exceed callbacks and DRCVS surround configuration
;;;;   - 96-voice AX voice pool with GC/Wii/Wii U 4-bit DSP-ADPCM, PCM16be and PCM8 decoding,
;;;;     16.16 src-ratio resampling, loop/one-shot control, Q15 volume/TV stereo mix -> lib:audio-put

(in-package :os.cafe)

(defconstant +ax-result-success+ 0)
(defconstant +ax-result-invalid-dev+ #xFFFFFFFF) ; AX_RESULT_INVALID_DEVICE_TYPE (-1) [WUT]
(defconstant +ax-voice-ratio-less-than-zero+ #xFFFFFFFF)
(defconstant +ax-max-voices+ 96)
(defconstant +ax-voice-stride+ 128)
(defconstant +cafe-ax-voices-base+ (+ +hle-data-base+ #x4000)) ; 96 * 128 B = 0x3000 (0x4000..0x6FFF)
(defconstant +ax-fmt-adpcm+ 0)
(defconstant +ax-fmt-pcm16+ 10)
(defconstant +ax-fmt-pcm8+ 25)
(defconstant +ax-src-linear+ 1)
(defconstant +ax-vsync-samples+ 800) ; 48000 Hz / 60 Hz = 800 stereo frames per VSync

(declaim (type u32 *ax-inited* *ax-renderer* *ax-mixer-sel* *ax-app-frame-cb* *ax-exceed-cb*
               *ax-drcvs-mode*)
         (type (simple-array (unsigned-byte 32) (4)) *ax-dev-mode* *ax-final-cb* *ax-dev-vol* *ax-upsample-post*)
         (type (simple-array (unsigned-byte 32) (16)) *ax-aux-cb* *ax-aux-ud*)
         (type (simple-array (unsigned-byte 8) (96))
               *ax-v-used* *ax-v-state* *ax-v-fmt* *ax-v-loop* *ax-v-src-type* *ax-v-primed*
               *ax-v-eof* *ax-v-adpcm-ps* *ax-v-adpcm-loop-ps*)
         (type (simple-array (unsigned-byte 32) (96))
               *ax-v-prio* *ax-v-cb* *ax-v-ud* *ax-v-data* *ax-v-loop-off* *ax-v-end-off*
               *ax-v-cur-off* *ax-v-loop-count* *ax-v-frac* *ax-v-src-ratio* *ax-v-type*
               *ax-v-vol* *ax-v-ve-delta* *ax-v-mix-l* *ax-v-mix-r*)
         (type (simple-array (signed-byte 16) (96))
               *ax-v-sample* *ax-v-next* *ax-v-adpcm-yn1* *ax-v-adpcm-yn2*
               *ax-v-adpcm-loop-yn1* *ax-v-adpcm-loop-yn2*)
         (type (simple-array (signed-byte 16) (1536)) *ax-v-adpcm-coefs*))

(defparameter *ax-inited* 0)
(defparameter *ax-renderer* 1) ; 0=32kHz, 1=48kHz [WUT]
(defparameter *ax-mixer-sel* 0)
(defparameter *ax-app-frame-cb* 0)
(defparameter *ax-exceed-cb* 0)
(defparameter *ax-drcvs-mode* 1)
(defparameter *ax-dev-mode* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 1))
(defparameter *ax-final-cb* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ax-dev-vol* (make-array 4 :element-type '(unsigned-byte 32) :initial-element #x8000))
(defparameter *ax-upsample-post* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ax-aux-cb* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ax-aux-ud* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))

;; 96-voice AX voice pool state
(defparameter *ax-v-used* (make-array 96 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ax-v-state* (make-array 96 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ax-v-fmt* (make-array 96 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ax-v-loop* (make-array 96 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ax-v-src-type* (make-array 96 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ax-v-primed* (make-array 96 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ax-v-eof* (make-array 96 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ax-v-adpcm-ps* (make-array 96 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ax-v-adpcm-loop-ps* (make-array 96 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ax-v-prio* (make-array 96 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ax-v-cb* (make-array 96 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ax-v-ud* (make-array 96 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ax-v-data* (make-array 96 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ax-v-loop-off* (make-array 96 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ax-v-end-off* (make-array 96 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ax-v-cur-off* (make-array 96 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ax-v-loop-count* (make-array 96 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ax-v-frac* (make-array 96 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ax-v-src-ratio* (make-array 96 :element-type '(unsigned-byte 32) :initial-element #x10000))
(defparameter *ax-v-type* (make-array 96 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ax-v-vol* (make-array 96 :element-type '(unsigned-byte 32) :initial-element #x8000))
(defparameter *ax-v-ve-delta* (make-array 96 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ax-v-mix-l* (make-array 96 :element-type '(unsigned-byte 32) :initial-element #x8000))
(defparameter *ax-v-mix-r* (make-array 96 :element-type '(unsigned-byte 32) :initial-element #x8000))
(defparameter *ax-v-sample* (make-array 96 :element-type '(signed-byte 16) :initial-element 0))
(defparameter *ax-v-next* (make-array 96 :element-type '(signed-byte 16) :initial-element 0))
(defparameter *ax-v-adpcm-yn1* (make-array 96 :element-type '(signed-byte 16) :initial-element 0))
(defparameter *ax-v-adpcm-yn2* (make-array 96 :element-type '(signed-byte 16) :initial-element 0))
(defparameter *ax-v-adpcm-loop-yn1* (make-array 96 :element-type '(signed-byte 16) :initial-element 0))
(defparameter *ax-v-adpcm-loop-yn2* (make-array 96 :element-type '(signed-byte 16) :initial-element 0))
(defparameter *ax-v-adpcm-coefs* (make-array 1536 :element-type '(signed-byte 16) :initial-element 0))

;;; ---- Big-endian 16-bit guest memory helpers -----------------------------------------------

(defun cafe-ax-read16 (ea)
  "Read unsigned big-endian 16-bit integer from guest address EA."
  (declare (type u32 ea))
  (logior (ash (cafe-hw-read8 ea) 8)
          (cafe-hw-read8 (wrap 32 (+ ea 1)))))

(defun cafe-ax-reads16 (ea)
  "Read signed big-endian 16-bit integer from guest address EA."
  (declare (type u32 ea))
  (let ((u (cafe-ax-read16 ea)))
    (declare (type u32 u))
    (if (>= u #x8000) (- (the (signed-byte 32) u) #x10000) (the (signed-byte 32) u))))

(defun cafe-ax-write16 (ea val)
  "Write big-endian 16-bit integer VAL to guest address EA."
  (declare (type u32 ea val))
  (cafe-hw-write8 ea (logand (ash val -8) #xFF))
  (cafe-hw-write8 (wrap 32 (+ ea 1)) (logand val #xFF))
  nil)

(defun cafe-ax-voice-addr (slot)
  "Guest-visible AXVoice struct pointer for voice SLOT (0..95)."
  (declare (type u32 slot))
  (wrap 32 (+ +cafe-ax-voices-base+ (* slot +ax-voice-stride+))))

(defun cafe-ax-voice-slot (voice)
  "Map guest AXVoice pointer VOICE to slot index 0..95, or +AX-MAX-VOICES+ if invalid."
  (declare (type u32 voice))
  (if (and (>= voice +cafe-ax-voices-base+)
           (< voice (wrap 32 (+ +cafe-ax-voices-base+ (* +ax-max-voices+ +ax-voice-stride+))))
           (= (logand (- voice +cafe-ax-voices-base+) (- +ax-voice-stride+ 1)) 0))
      (ash (- voice +cafe-ax-voices-base+) -7)
      +ax-max-voices+))

;;; ---- Reset and device/callback APIs -------------------------------------------------------

(defun cafe-ax-reset ()
  "Reset Cafe OS sndcore2 (AX) audio state and all 96 voice slots."
  (setq *ax-inited* 0 *ax-renderer* 1 *ax-mixer-sel* 0
        *ax-app-frame-cb* 0 *ax-exceed-cb* 0 *ax-drcvs-mode* 1)
  (dotimes (i 4)
    (setf (aref *ax-dev-mode* i) 1 (aref *ax-final-cb* i) 0
          (aref *ax-dev-vol* i) #x8000 (aref *ax-upsample-post* i) 0))
  (dotimes (i 16)
    (setf (aref *ax-aux-cb* i) 0 (aref *ax-aux-ud* i) 0))
  (dotimes (i +ax-max-voices+)
    (setf (aref *ax-v-used* i) 0 (aref *ax-v-state* i) 0
          (aref *ax-v-fmt* i) +ax-fmt-adpcm+ (aref *ax-v-loop* i) 0
          (aref *ax-v-src-type* i) 0 (aref *ax-v-primed* i) 0 (aref *ax-v-eof* i) 0
          (aref *ax-v-adpcm-ps* i) 0 (aref *ax-v-adpcm-loop-ps* i) 0
          (aref *ax-v-prio* i) 0 (aref *ax-v-cb* i) 0 (aref *ax-v-ud* i) 0
          (aref *ax-v-data* i) 0 (aref *ax-v-loop-off* i) 0
          (aref *ax-v-end-off* i) 0 (aref *ax-v-cur-off* i) 0 (aref *ax-v-loop-count* i) 0
          (aref *ax-v-frac* i) 0 (aref *ax-v-src-ratio* i) #x10000
          (aref *ax-v-type* i) 0 (aref *ax-v-vol* i) #x8000
          (aref *ax-v-ve-delta* i) 0 (aref *ax-v-mix-l* i) #x8000
          (aref *ax-v-mix-r* i) #x8000 (aref *ax-v-sample* i) 0 (aref *ax-v-next* i) 0
          (aref *ax-v-adpcm-yn1* i) 0 (aref *ax-v-adpcm-yn2* i) 0
          (aref *ax-v-adpcm-loop-yn1* i) 0 (aref *ax-v-adpcm-loop-yn2* i) 0))
  (dotimes (i 1536)
    (setf (aref *ax-v-adpcm-coefs* i) 0))
  nil)

(defun cafe-ax-aux-slot (dev bus)
  "Flat slot index for (DEV 0..3, BUS 0..3)."
  (declare (type u32 dev bus))
  (logior (ash (logand dev 3) 2) (logand bus 3)))

(defun cafe-ax-init (params)
  "AXInit / AXInitWithParams: initialise AX renderer (default 48 kHz) [WUT]."
  (declare (type u32 params))
  (setq *ax-inited* 1
        *ax-renderer* (if (/= params 0) (cafe-hw-read32 params) 1))
  nil)

(defun cafe-ax-get-aux-cb (dev id bus out-cb out-ud)
  "AXGetAuxCallback: return registered aux callback and user pointer for (DEV, ID, BUS) [WUT device.h]."
  (declare (type u32 dev id bus out-cb out-ud) (ignore id))
  (when (>= dev 3) (return-from cafe-ax-get-aux-cb +ax-result-invalid-dev+))
  (let ((s (cafe-ax-aux-slot dev bus)))
    (declare (type u32 s))
    (when (/= out-cb 0) (cafe-hw-write32 out-cb (aref *ax-aux-cb* s)))
    (when (/= out-ud 0) (cafe-hw-write32 out-ud (aref *ax-aux-ud* s))))
  +ax-result-success+)

(defun cafe-ax-reg-aux-cb (dev id bus cb ud)
  "AXRegisterAuxCallback: store aux callback and user pointer for (DEV, ID, BUS) [WUT device.h]."
  (declare (type u32 dev id bus cb ud) (ignore id))
  (when (>= dev 3) (return-from cafe-ax-reg-aux-cb +ax-result-invalid-dev+))
  (let ((s (cafe-ax-aux-slot dev bus)))
    (declare (type u32 s))
    (setf (aref *ax-aux-cb* s) cb
          (aref *ax-aux-ud* s) ud))
  +ax-result-success+)

(defun cafe-ax-dereg-app-frame-cb (cb)
  "AXDeregisterAppFrameCallback: clear registered app frame callback when matching CB [WUT core.h]."
  (declare (type u32 cb))
  (when (= *ax-app-frame-cb* cb) (setq *ax-app-frame-cb* 0))
  +ax-result-success+)

(defun cafe-ax-set-dev-vol (dev id vol)
  "AXSetDeviceVolume: store Q15 master volume for audio device DEV [WUT device.h]."
  (declare (type u32 dev id vol) (ignore id))
  (when (>= dev 3) (return-from cafe-ax-set-dev-vol +ax-result-invalid-dev+))
  (setf (aref *ax-dev-vol* dev) (logand vol #xFFFF))
  +ax-result-success+)

(defun cafe-ax-get-dev-vol (dev id out-vol)
  "AXGetDeviceVolume: write Q15 master volume for audio device DEV to OUT-VOL (u16be) [WUT device.h]."
  (declare (type u32 dev id out-vol) (ignore id))
  (when (>= dev 3) (return-from cafe-ax-get-dev-vol +ax-result-invalid-dev+))
  (when (/= out-vol 0) (cafe-ax-write16 out-vol (aref *ax-dev-vol* dev)))
  +ax-result-success+)

(defun cafe-ax-set-upsample-stage (dev post)
  "AXSetDeviceUpsampleStage: store post-final-mix upsample flag for DEV [WUT device.h]."
  (declare (type u32 dev post))
  (when (>= dev 3) (return-from cafe-ax-set-upsample-stage +ax-result-invalid-dev+))
  (setf (aref *ax-upsample-post* dev) (if (/= post 0) 1 0))
  +ax-result-success+)

(defun cafe-ax-get-final-cb (dev out-cb)
  "AXGetDeviceFinalMixCallback: return registered final-mix callback for DEV [WUT]."
  (declare (type u32 dev out-cb))
  (when (/= out-cb 0)
    (cafe-hw-write32 out-cb (aref *ax-final-cb* (logand dev 3))))
  +ax-result-success+)

(defun cafe-ax-reg-final-cb (dev cb)
  "AXRegisterDeviceFinalMixCallback: store final-mix callback for DEV [WUT]."
  (declare (type u32 dev cb))
  (setf (aref *ax-final-cb* (logand dev 3)) cb)
  +ax-result-success+)

(defun cafe-ax-get-dev-mode (dev out-mode)
  "AXGetDeviceMode: write current speaker mode (1 = stereo) for DEV [WUT]."
  (declare (type u32 dev out-mode))
  (when (/= out-mode 0)
    (cafe-hw-write32 out-mode (aref *ax-dev-mode* (logand dev 3))))
  +ax-result-success+)

;;; ---- Voice pool lifecycle and configuration [WUT sndcore2/voice.h] ------------------------

(defun cafe-ax-acquire-voice (prio cb ud)
  "AXAcquireVoice / AXAcquireVoiceEx: allocate a voice slot and return guest AXVoice pointer (or 0)."
  (declare (type u32 prio cb ud))
  (dotimes (i +ax-max-voices+ 0)
    (when (= (aref *ax-v-used* i) 0)
      (setf (aref *ax-v-used* i) 1
            (aref *ax-v-state* i) 0
            (aref *ax-v-prio* i) prio
            (aref *ax-v-cb* i) cb
            (aref *ax-v-ud* i) ud
            (aref *ax-v-fmt* i) +ax-fmt-adpcm+
            (aref *ax-v-loop* i) 0
            (aref *ax-v-data* i) 0
            (aref *ax-v-loop-off* i) 0
            (aref *ax-v-end-off* i) 0
            (aref *ax-v-cur-off* i) 0
            (aref *ax-v-loop-count* i) 0
            (aref *ax-v-frac* i) 0
            (aref *ax-v-src-ratio* i) #x10000
            (aref *ax-v-src-type* i) 0
            (aref *ax-v-type* i) 0
            (aref *ax-v-vol* i) #x8000
            (aref *ax-v-ve-delta* i) 0
            (aref *ax-v-mix-l* i) #x8000
            (aref *ax-v-mix-r* i) #x8000
            (aref *ax-v-primed* i) 0
            (aref *ax-v-eof* i) 0
            (aref *ax-v-sample* i) 0
            (aref *ax-v-next* i) 0
            (aref *ax-v-adpcm-ps* i) 0
            (aref *ax-v-adpcm-yn1* i) 0
            (aref *ax-v-adpcm-yn2* i) 0
            (aref *ax-v-adpcm-loop-ps* i) 0
            (aref *ax-v-adpcm-loop-yn1* i) 0
            (aref *ax-v-adpcm-loop-yn2* i) 0)
      (let ((base (* i 16))
            (ptr (cafe-ax-voice-addr i)))
        (declare (type u32 base ptr))
        (dotimes (k 16) (setf (aref *ax-v-adpcm-coefs* (+ base k)) 0))
        ;; Populate guest-visible AXVoice header (big-endian index, state, volume, renderer)
        (cafe-hw-write32 ptr i)
        (cafe-hw-write32 (wrap 32 (+ ptr 4)) 0)
        (cafe-hw-write32 (wrap 32 (+ ptr 8)) #x8000)
        (cafe-hw-write32 (wrap 32 (+ ptr 12)) *ax-renderer*)
        (return ptr)))))

(defun cafe-ax-free-voice (voice)
  "AXFreeVoice: release voice slot and mark stopped."
  (declare (type u32 voice))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (< i +ax-max-voices+)
      (setf (aref *ax-v-used* i) 0
            (aref *ax-v-state* i) 0
            (aref *ax-v-primed* i) 0)
      (cafe-hw-write32 (wrap 32 (+ voice 4)) 0)))
  nil)

(defun cafe-ax-set-voice-state (voice state)
  "AXSetVoiceState: start (1) or stop (0) voice and mirror state to guest AXVoice."
  (declare (type u32 voice state))
  (let ((i (cafe-ax-voice-slot voice))
        (st (if (/= state 0) 1 0)))
    (declare (type u32 i) (type u8 st))
    (when (and (< i +ax-max-voices+) (= (aref *ax-v-used* i) 1))
      (setf (aref *ax-v-state* i) st)
      (when (= st 1) (setf (aref *ax-v-primed* i) 0 (aref *ax-v-eof* i) 0))
      (cafe-hw-write32 (wrap 32 (+ voice 4)) st)))
  nil)

(defun cafe-ax-is-voice-running (voice)
  "AXIsVoiceRunning: return 1 when VOICE is allocated and playing, else 0."
  (declare (type u32 voice))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (if (and (< i +ax-max-voices+) (= (aref *ax-v-used* i) 1) (= (aref *ax-v-state* i) 1)) 1 0)))

(defun cafe-ax-set-voice-offsets (voice offs samples override-p)
  "AXSetVoiceOffsets / AXSetVoiceOffsetsEx: load AXVoiceOffsets struct from guest RAM [WUT]."
  (declare (type u32 voice offs samples override-p))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (and (< i +ax-max-voices+) (/= offs 0))
      (let* ((fmt (logand (cafe-ax-read16 offs) #xFF))
             (lp (if (/= (cafe-ax-read16 (wrap 32 (+ offs 2))) 0) 1 0))
             (loop-off (cafe-hw-read32 (wrap 32 (+ offs 4))))
             (end-off (cafe-hw-read32 (wrap 32 (+ offs 8))))
             (cur-off (cafe-hw-read32 (wrap 32 (+ offs 12))))
             (raw-data (cafe-hw-read32 (wrap 32 (+ offs 16))))
             (data (if (/= override-p 0) samples raw-data)))
        (declare (type u32 fmt loop-off end-off cur-off raw-data data) (type u8 lp))
        (setf (aref *ax-v-fmt* i) (ldb (byte 8 0) fmt)
              (aref *ax-v-loop* i) lp
              (aref *ax-v-loop-off* i) loop-off
              (aref *ax-v-end-off* i) end-off
              (aref *ax-v-cur-off* i) cur-off
              (aref *ax-v-loop-count* i) 0
              (aref *ax-v-data* i) data
              (aref *ax-v-frac* i) 0
              (aref *ax-v-primed* i) 0
              (aref *ax-v-eof* i) 0))))
  nil)

(defun cafe-ax-get-voice-offsets (voice offs)
  "AXGetVoiceOffsets: write current AXVoiceOffsets struct to guest RAM [WUT]."
  (declare (type u32 voice offs))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (and (< i +ax-max-voices+) (/= offs 0))
      (cafe-ax-write16 offs (aref *ax-v-fmt* i))
      (cafe-ax-write16 (wrap 32 (+ offs 2)) (aref *ax-v-loop* i))
      (cafe-hw-write32 (wrap 32 (+ offs 4)) (aref *ax-v-loop-off* i))
      (cafe-hw-write32 (wrap 32 (+ offs 8)) (aref *ax-v-end-off* i))
      (cafe-hw-write32 (wrap 32 (+ offs 12)) (aref *ax-v-cur-off* i))
      (cafe-hw-write32 (wrap 32 (+ offs 16)) (aref *ax-v-data* i))))
  nil)

(defun cafe-ax-set-voice-cur-off (voice off)
  "AXSetVoiceCurrentOffset: update voice playback cursor."
  (declare (type u32 voice off))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (< i +ax-max-voices+)
      (setf (aref *ax-v-cur-off* i) off
            (aref *ax-v-primed* i) 0
            (aref *ax-v-eof* i) 0)))
  nil)

(defun cafe-ax-set-voice-loop-off (voice off)
  "AXSetVoiceLoopOffset: update voice loop start offset."
  (declare (type u32 voice off))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (< i +ax-max-voices+) (setf (aref *ax-v-loop-off* i) off)))
  nil)

(defun cafe-ax-set-voice-end-off (voice off)
  "AXSetVoiceEndOffset: update voice end offset."
  (declare (type u32 voice off))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (< i +ax-max-voices+) (setf (aref *ax-v-end-off* i) off)))
  nil)

(defun cafe-ax-set-voice-loop (voice lp)
  "AXSetVoiceLoop: enable (1) or disable (0) voice looping."
  (declare (type u32 voice lp))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (< i +ax-max-voices+) (setf (aref *ax-v-loop* i) (if (/= lp 0) 1 0))))
  nil)

(defun cafe-ax-set-voice-type (voice vtype)
  "AXSetVoiceType: store voice type."
  (declare (type u32 voice vtype))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (< i +ax-max-voices+) (setf (aref *ax-v-type* i) vtype)))
  nil)

(defun cafe-ax-set-voice-ve (voice ve)
  "AXSetVoiceVe: load Q15 volume and delta from AXVoiceVeData [WUT]."
  (declare (type u32 voice ve))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (and (< i +ax-max-voices+) (/= ve 0))
      (let ((vol (cafe-ax-read16 ve))
            (delta (cafe-ax-read16 (wrap 32 (+ ve 2)))))
        (declare (type u32 vol delta))
        (setf (aref *ax-v-vol* i) vol
              (aref *ax-v-ve-delta* i) delta)
        (cafe-hw-write32 (wrap 32 (+ voice 8)) vol))))
  nil)

(defun cafe-ax-set-voice-ve-delta (voice delta)
  "AXSetVoiceVeDelta: set volume ramp delta."
  (declare (type u32 voice delta))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (< i +ax-max-voices+) (setf (aref *ax-v-ve-delta* i) (logand delta #xFFFF))))
  nil)

(defun cafe-ax-set-voice-dev-mix (voice dev bus mix)
  "AXSetVoiceDeviceMix / AXSetVoiceDeviceMixOld: load TV stereo L/R Q15 gains for (DEV=0, BUS=0) [WUT]."
  (declare (type u32 voice dev bus mix))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (and (< i +ax-max-voices+) (/= mix 0) (= dev 0) (= bus 0))
      (setf (aref *ax-v-mix-l* i) (cafe-ax-read16 mix)
            (aref *ax-v-mix-r* i) (cafe-ax-read16 (wrap 32 (+ mix #x10))))))
  +ax-result-success+)

(defun cafe-ax-set-voice-src (voice src)
  "AXSetVoiceSrc: load 16.16 src-ratio (clamped to 64.0x) and initial 16-bit frac from AXVoiceSrc [WUT]."
  (declare (type u32 voice src))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (and (< i +ax-max-voices+) (/= src 0))
      (let* ((ratio (cafe-hw-read32 src))
             (clamped (if (> ratio #x400000) #x400000 ratio))
             (frac (cafe-ax-read16 (wrap 32 (+ src 4)))))
        (declare (type u32 ratio clamped frac))
        (setf (aref *ax-v-src-ratio* i) clamped
              (aref *ax-v-frac* i) frac))))
  nil)

(defun cafe-ax-set-voice-src-ratio-f32 (voice ratio-bits)
  "AXSetVoiceSrcRatio: convert IEEE-754 :f32 RATIO-BITS to 16.16 fixed-point ratio [WUT]."
  (declare (type u32 voice ratio-bits))
  (let ((mag (logand ratio-bits #x7FFFFFFF)))
    (declare (type u32 mag))
    (when (and (logbitp 31 ratio-bits) (/= mag 0) (<= mag #x7F800000))
      (return-from cafe-ax-set-voice-src-ratio-f32 +ax-voice-ratio-less-than-zero+)))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (< i +ax-max-voices+)
      (let ((fp (fcvt-to-int :f32 :rne (fmul :f32 :rne ratio-bits (int-to-f :f32 :rne 65536)) 0 #x400000)))
        (declare (type (signed-byte 32) fp))
        (setf (aref *ax-v-src-ratio* i) (the u32 (if (< fp 0) 0 fp))))))
  +ax-result-success+)

(defun cafe-ax-set-voice-src-type (voice stype)
  "AXSetVoiceSrcType: store SRC interpolation type."
  (declare (type u32 voice stype))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (< i +ax-max-voices+) (setf (aref *ax-v-src-type* i) (ldb (byte 8 0) stype))))
  nil)

(defun cafe-ax-set-voice-adpcm (voice adpcm)
  "AXSetVoiceAdpcm: load 16 s16be DSP-ADPCM coefficients and (ps, yn1, yn2) [WUT]."
  (declare (type u32 voice adpcm))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (and (< i +ax-max-voices+) (/= adpcm 0))
      (let ((base (* i 16)))
        (declare (type u32 base))
        (dotimes (k 16)
          (setf (aref *ax-v-adpcm-coefs* (+ base k))
                (the (signed-byte 16) (cafe-ax-reads16 (wrap 32 (+ adpcm (* k 2)))))))
        (setf (aref *ax-v-adpcm-ps* i) (ldb (byte 8 0) (cafe-ax-read16 (wrap 32 (+ adpcm #x22))))
              (aref *ax-v-adpcm-yn1* i) (the (signed-byte 16) (cafe-ax-reads16 (wrap 32 (+ adpcm #x24))))
              (aref *ax-v-adpcm-yn2* i) (the (signed-byte 16) (cafe-ax-reads16 (wrap 32 (+ adpcm #x26))))))))
  nil)

(defun cafe-ax-set-voice-adpcm-loop (voice loop-data)
  "AXSetVoiceAdpcmLoop: load loop (ps, yn1, yn2) for DSP-ADPCM wrap [WUT]."
  (declare (type u32 voice loop-data))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (and (< i +ax-max-voices+) (/= loop-data 0))
      (setf (aref *ax-v-adpcm-loop-ps* i) (ldb (byte 8 0) (cafe-ax-read16 loop-data))
            (aref *ax-v-adpcm-loop-yn1* i) (the (signed-byte 16) (cafe-ax-reads16 (wrap 32 (+ loop-data 2))))
            (aref *ax-v-adpcm-loop-yn2* i) (the (signed-byte 16) (cafe-ax-reads16 (wrap 32 (+ loop-data 4)))))))
  nil)

(defun cafe-ax-set-voice-priority (voice prio)
  "AXSetVoicePriority: update voice scheduling priority."
  (declare (type u32 voice prio))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (< i +ax-max-voices+) (setf (aref *ax-v-prio* i) prio)))
  nil)

(defun cafe-ax-check-voice-offs (offs)
  "AXCheckVoiceOffsets: 1 when AXVoiceOffsets has a valid format, non-null data and in-range offsets [WUT]."
  (declare (type u32 offs))
  (when (= offs 0) (return-from cafe-ax-check-voice-offs 0))
  (let* ((fmt (cafe-ax-read16 offs))
         (lp (cafe-ax-read16 (wrap 32 (+ offs 2))))
         (loop-off (cafe-hw-read32 (wrap 32 (+ offs 4))))
         (end-off (cafe-hw-read32 (wrap 32 (+ offs 8))))
         (cur-off (cafe-hw-read32 (wrap 32 (+ offs 12))))
         (data (cafe-hw-read32 (wrap 32 (+ offs 16)))))
    (declare (type u32 fmt lp loop-off end-off cur-off data))
    (if (and (or (= fmt +ax-fmt-adpcm+) (= fmt +ax-fmt-pcm16+) (= fmt +ax-fmt-pcm8+))
             (/= data 0)
             (<= cur-off end-off)
             (or (= lp 0) (<= loop-off end-off)))
        1 0)))

(defun cafe-ax-shift-offset (fmt off from-base to-base)
  "Convert sample offset OFF relative to FROM-BASE into an offset relative to TO-BASE for FMT."
  (declare (type u8 fmt) (type u32 off from-base to-base))
  (if (or (= from-base 0) (= to-base 0) (= from-base to-base))
      off
      (let* ((diff (- (the (signed-byte 64) from-base) (the (signed-byte 64) to-base)))
             (delta (cond ((= fmt +ax-fmt-pcm16+) (ash diff -1))
                          ((= fmt +ax-fmt-pcm8+) diff)
                          (t (ash diff 1)))))
        (declare (type (signed-byte 64) diff delta))
        (wrap 32 (+ (the (signed-byte 64) off) delta)))))

(defun cafe-ax-get-voice-cur-off-ex (voice samples)
  "AXGetVoiceCurrentOffsetEx: return voice cursor offset relative to SAMPLES [WUT]."
  (declare (type u32 voice samples))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (if (< i +ax-max-voices+)
        (cafe-ax-shift-offset (aref *ax-v-fmt* i) (aref *ax-v-cur-off* i) (aref *ax-v-data* i) samples)
        0)))

(defun cafe-ax-get-voice-loop-count (voice)
  "AXGetVoiceLoopCount: return number of completed loop wraps for VOICE [WUT]."
  (declare (type u32 voice))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (if (< i +ax-max-voices+) (aref *ax-v-loop-count* i) 0)))

(defun cafe-ax-set-voice-cur-off-ex (voice off samples)
  "AXSetVoiceCurrentOffsetEx: set playback cursor from OFF relative to SAMPLES [WUT]."
  (declare (type u32 voice off samples))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (< i +ax-max-voices+)
      (setf (aref *ax-v-cur-off* i) (cafe-ax-shift-offset (aref *ax-v-fmt* i) off samples (aref *ax-v-data* i))
            (aref *ax-v-primed* i) 0
            (aref *ax-v-eof* i) 0)))
  nil)

(defun cafe-ax-set-voice-loop-off-ex (voice off samples)
  "AXSetVoiceLoopOffsetEx: set loop start from OFF relative to SAMPLES [WUT]."
  (declare (type u32 voice off samples))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (< i +ax-max-voices+)
      (setf (aref *ax-v-loop-off* i) (cafe-ax-shift-offset (aref *ax-v-fmt* i) off samples (aref *ax-v-data* i)))))
  nil)

(defun cafe-ax-set-voice-end-off-ex (voice off samples)
  "AXSetVoiceEndOffsetEx: set end offset from OFF relative to SAMPLES [WUT]."
  (declare (type u32 voice off samples))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (< i +ax-max-voices+)
      (setf (aref *ax-v-end-off* i) (cafe-ax-shift-offset (aref *ax-v-fmt* i) off samples (aref *ax-v-data* i)))))
  nil)

;;; ---- DSP-ADPCM / PCM16be / PCM8 voice decoder and stereo mixer ----------------------------

(defun cafe-ax-stop-voice-slot (i)
  "Stop voice slot I and mirror state=0 to guest AXVoice."
  (declare (type u32 i))
  (setf (aref *ax-v-state* i) 0
        (aref *ax-v-primed* i) 0
        (aref *ax-v-eof* i) 0)
  (cafe-hw-write32 (wrap 32 (+ (cafe-ax-voice-addr i) 4)) 0)
  nil)

(defun cafe-ax-decode-sample (i)
  "Decode one source sample for voice slot I and advance cursor -> (values sample ok) with ok=0 on EOF."
  (declare (type u32 i))
  (let ((fmt (aref *ax-v-fmt* i))
        (data (aref *ax-v-data* i))
        (cur (aref *ax-v-cur-off* i))
        (end (aref *ax-v-end-off* i))
        (lp (aref *ax-v-loop* i)))
    (declare (type u8 fmt lp) (type u32 data cur end))
    (when (= data 0)
      (return-from cafe-ax-decode-sample (values 0 0)))
    (when (> cur end)
      (if (/= lp 0)
          (progn
            (setq cur (aref *ax-v-loop-off* i))
            (setf (aref *ax-v-loop-count* i) (wrap 32 (+ (aref *ax-v-loop-count* i) 1)))
            (when (= fmt +ax-fmt-adpcm+)
              (setf (aref *ax-v-adpcm-ps* i) (aref *ax-v-adpcm-loop-ps* i)
                    (aref *ax-v-adpcm-yn1* i) (aref *ax-v-adpcm-loop-yn1* i)
                    (aref *ax-v-adpcm-yn2* i) (aref *ax-v-adpcm-loop-yn2* i))))
          (return-from cafe-ax-decode-sample (values 0 0))))
    (cond
      ((= fmt +ax-fmt-pcm16+)
       (let ((s (cafe-ax-reads16 (wrap 32 (+ data (ash cur 1))))))
         (declare (type (signed-byte 32) s))
         (setf (aref *ax-v-cur-off* i) (wrap 32 (+ cur 1)))
         (values (the (signed-byte 16) s) 1)))
      ((= fmt +ax-fmt-pcm8+)
       (let* ((u (cafe-hw-read8 (wrap 32 (+ data cur))))
              (s (ash (if (>= u 128) (- (the (signed-byte 32) u) 256) (the (signed-byte 32) u)) 8)))
         (declare (type u32 u) (type (signed-byte 32) s))
         (setf (aref *ax-v-cur-off* i) (wrap 32 (+ cur 1)))
         (values (the (signed-byte 16) s) 1)))
      (t
       ;; 4-bit DSP-ADPCM through core:with-adpcm (dsp): 8-byte frames (header + 14 nibbles)
       (when (< (logand cur 15) 2)
         (let ((hdr-byte (ash (logand cur #xFFFFFFF0) -1)))
           (declare (type u32 hdr-byte))
           (setf (aref *ax-v-adpcm-ps* i) (ldb (byte 8 0) (cafe-hw-read8 (wrap 32 (+ data hdr-byte)))))
           (setq cur (logior (logand cur #xFFFFFFF0) 2)))
         (when (> cur end)
           (return-from cafe-ax-decode-sample (values 0 0))))
       (let* ((b (cafe-hw-read8 (wrap 32 (+ data (ash cur -1)))))
              (u (if (= (logand cur 1) 0) (ash b -4) (logand b 15)))
              (ps (aref *ax-v-adpcm-ps* i))
              (pred (logand (ash ps -4) 7))
              (cbase (+ (* i 16) (* pred 2)))
              (next-cur (wrap 32 (+ cur 1)))
              (out 0))
         (declare (type u32 b u cbase next-cur) (type u8 ps pred) (type (signed-byte 16) out))
         (with-adpcm (dsp ps ((aref *ax-v-adpcm-coefs* cbase)
                              (aref *ax-v-adpcm-coefs* (+ cbase 1))))
                     ((aref *ax-v-adpcm-yn1* i) (aref *ax-v-adpcm-yn2* i))
           (setq out (the (signed-byte 16) (adpcm-next u))))
         (if (> next-cur end)
             (if (/= lp 0)
                 (setf (aref *ax-v-cur-off* i) (aref *ax-v-loop-off* i)
                       (aref *ax-v-loop-count* i) (wrap 32 (+ (aref *ax-v-loop-count* i) 1))
                       (aref *ax-v-adpcm-ps* i) (aref *ax-v-adpcm-loop-ps* i)
                       (aref *ax-v-adpcm-yn1* i) (aref *ax-v-adpcm-loop-yn1* i)
                       (aref *ax-v-adpcm-yn2* i) (aref *ax-v-adpcm-loop-yn2* i))
                 (setf (aref *ax-v-cur-off* i) next-cur))
             (progn
               (when (= (logand next-cur 15) 0)
                 (setf (aref *ax-v-adpcm-ps* i)
                       (ldb (byte 8 0) (cafe-hw-read8 (wrap 32 (+ data (ash next-cur -1))))))
                 (setq next-cur (wrap 32 (+ next-cur 2))))
               (setf (aref *ax-v-cur-off* i) next-cur)))
         (values out 1))))))

(defun cafe-ax-voice-step (i step)
  "Read current sample for playing voice I (priming on first tick, linear SRC when src-type=1) and advance -> s16."
  (declare (type u32 i step))
  (let ((lin (= (aref *ax-v-src-type* i) +ax-src-linear+)))
    (when (= (aref *ax-v-primed* i) 0)
      (setf (aref *ax-v-primed* i) 1 (aref *ax-v-eof* i) 0)
      (multiple-value-bind (s0 ok0) (cafe-ax-decode-sample i)
        (declare (type (signed-byte 16) s0) (type u32 ok0))
        (when (= ok0 0)
          (cafe-ax-stop-voice-slot i)
          (setf (aref *ax-v-sample* i) 0 (aref *ax-v-next* i) 0)
          (return-from cafe-ax-voice-step 0))
        (setf (aref *ax-v-sample* i) s0 (aref *ax-v-next* i) s0))
      (when lin
        (multiple-value-bind (s1 ok1) (cafe-ax-decode-sample i)
          (declare (type (signed-byte 16) s1) (type u32 ok1))
          (if (= ok1 1)
              (setf (aref *ax-v-next* i) s1)
              (setf (aref *ax-v-next* i) 0 (aref *ax-v-eof* i) 1)))))
    (let* ((s0 (the (signed-byte 32) (aref *ax-v-sample* i)))
           (s1 (the (signed-byte 32) (aref *ax-v-next* i)))
           (frac (aref *ax-v-frac* i))
           (out (if lin
                    (+ s0 (the (signed-byte 32)
                               (ash (* (the (signed-byte 64) (- s1 s0))
                                       (the (signed-byte 64) frac)) -16)))
                    s0))
           (f (+ (the u64 frac) (the u64 step)))
           (whole (wrap 32 (ash f -16))))
      (declare (type (signed-byte 32) s0 s1 out) (type u32 frac whole) (type u64 f))
      (setf (aref *ax-v-frac* i) (logand (wrap 32 f) #xFFFF))
      (dotimes (k whole)
        (when (= (aref *ax-v-state* i) 0) (return))
        (if lin
            (if (/= (aref *ax-v-eof* i) 0)
                (progn (cafe-ax-stop-voice-slot i) (return))
                (progn
                  (setf (aref *ax-v-sample* i) (aref *ax-v-next* i))
                  (multiple-value-bind (sn okn) (cafe-ax-decode-sample i)
                    (declare (type (signed-byte 16) sn) (type u32 okn))
                    (if (= okn 1)
                        (setf (aref *ax-v-next* i) sn)
                        (setf (aref *ax-v-next* i) 0 (aref *ax-v-eof* i) 1)))))
            (multiple-value-bind (sn okn) (cafe-ax-decode-sample i)
              (declare (type (signed-byte 16) sn) (type u32 okn))
              (if (= okn 1)
                  (setf (aref *ax-v-sample* i) sn)
                  (progn (cafe-ax-stop-voice-slot i) (return))))))
      out)))

(defun cafe-ax-mix-samples (n)
  "Mix N stereo 48 kHz frames across all playing AX voices (with Ve delta and TV device volume) -> lib:audio-put."
  (declare (type u32 n))
  (let ((any 0)
        (is-32k (if (= *ax-renderer* 0) 1 0))
        (dev-vol (/ (float (aref *ax-dev-vol* 0) 1.0) 32768.0)))
    (declare (type u8 any is-32k) (type single-float dev-vol))
    (dotimes (i +ax-max-voices+)
      (when (and (= (aref *ax-v-used* i) 1) (= (aref *ax-v-state* i) 1))
        (setq any 1)
        (return)))
    (if (= any 0)
        (dotimes (f n)
          (audio-put 0.0 0.0))
        (dotimes (f n)
          (let ((acc-l 0.0)
                (acc-r 0.0))
            (declare (type single-float acc-l acc-r))
            (dotimes (i +ax-max-voices+)
              (when (and (= (aref *ax-v-used* i) 1) (= (aref *ax-v-state* i) 1))
                (let* ((ratio (aref *ax-v-src-ratio* i))
                       (step (if (= is-32k 1)
                                 (wrap 32 (floor (* (the u64 ratio) 2) 3))
                                 ratio))
                       (s (cafe-ax-voice-step i step))
                       (vol (aref *ax-v-vol* i))
                       (vd (aref *ax-v-ve-delta* i))
                       (sf (/ (float s 1.0) 32768.0))
                       (vgain (* dev-vol (/ (float vol 1.0) 32768.0)))
                       (gl (* vgain (/ (float (aref *ax-v-mix-l* i) 1.0) 32768.0)))
                       (gr (* vgain (/ (float (aref *ax-v-mix-r* i) 1.0) 32768.0))))
                  (declare (type u32 ratio step vol vd) (type (signed-byte 32) s)
                           (type single-float sf vgain gl gr))
                  (setq acc-l (+ acc-l (* sf gl))
                        acc-r (+ acc-r (* sf gr)))
                  (when (/= vd 0)
                    (let* ((sv (sext 16 vd))
                           (nv (+ (the (signed-byte 32) vol) sv))
                           (cv (the u32 (if (< nv 0) 0 (if (> nv #xFFFF) #xFFFF nv)))))
                      (declare (type (signed-byte 32) sv nv) (type u32 cv))
                      (setf (aref *ax-v-vol* i) cv))))))
            (audio-put (max -1.0 (min 1.0 acc-l))
                       (max -1.0 (min 1.0 acc-r)))))))
  nil)

(defun cafe-ax-vsync-mix ()
  "Periodic 60 Hz VSync hook: mix one 1/60 s (800-frame) stereo 48 kHz block when AX is initialised."
  (when (/= *ax-inited* 0)
    (cafe-ax-mix-samples +ax-vsync-samples+))
  nil)
