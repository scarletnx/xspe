;;;; synchip.lisp - the synth hosts' chips as data: voices, frequency and level laws, patches, register writes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A synth host is a real sound chip that plays voices, not samples (docs/audio.md, "Synth hosts"): an OPL2,
;;;; an OPL3, the PC speaker. The build chooses one (XSPE_AUDIO_HOST, cmake/switch.cmake: the switches
;;;; audio-synth and audio-<chip>); only its description expands, into the tables and the two writers the
;;;; solver (synth.lisp) calls. A chip is described once (DEFSYNTH), as data:
;;;;
;;;;   :voices        its voices
;;;;   :pitch-hz      the frequency of a pitch code (a lambda, build time only): the register fields packed
;;;;                  into one code; :segments the code ranges inside which it is monotonic
;;;;   :key :key-hz   the same law for the proofs: KEY an integer expression of CODE, monotonic in the frequency
;;;;                  over all the segments, KEY-HZ (a lambda) the frequency of a key
;;;;   :level-q       a level code's attenuation in quarter dB, an integer expression of CODE (the proofs')
;;;;   :levels        its level codes and their attenuation in dB ((code dB) ...)
;;;;   :floor-q       the quietest partial it plays, in quarter dB below full scale
;;;;   :patches       a build-time form giving its patch bytes for each instrument class (or nil)
;;;;   :cost-us       one register write's cost: the solver's budget a frame is counted in writes
;;;;   :bins          the PCM analysis's semitones from A3 (32 at most, the default): its cost is in proportion
;;;;   :init :voice :patch   the register writes (SYN-W reg value): the chip's start, a voice's pitch code,
;;;;                  key and level (C CODE KEY LVL), a voice's patch for a class (C CLS)
;;;;
;;;; Build time pays: each pitch (1/16 semitone over MIDI 0-127, 2048) gets the code whose frequency is nearest
;;;; in cents, found by bisection inside each monotonic segment (#xFFFF where none is within 50 cents); each
;;;; attenuation (quarter dB, 0-255) the nearest level code; each instrument class the patch the chip's own
;;;; model scores best (SYN-OPL-PATCHES: the 2-op FM spectrum by Bessel functions against the class's
;;;; harmonic profile, an exhaustive argmin over the candidate patches, and the envelope rates nearest the
;;;; class's times). tests/lib/synth.lisp checks the tables against the laws.

(in-package :lib)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun syn-pitch-hz (p) (* 440d0 (expt 2d0 (/ (- (/ p 16d0) 69) 12d0))))
  (defun syn-cents (a b) (abs (* 1200d0 (/ (log (/ a b)) (log 2d0)))))

  (defun syn-pitch-table (hz segments)
    "for each pitch 0-2047 the code of SEGMENTS ((first last) ...) whose frequency HZ is nearest in cents, or
     #xFFFF beyond 50 cents: in a segment HZ is monotonic, so a bisection finds the two codes around the pitch"
    (loop for p below 2048 collect
      (let ((want (syn-pitch-hz p)) (best #xFFFF) (err 50d0))
        (dolist (s segments)
          (let* ((a (first s)) (b (second s)) (up (< (funcall hz a) (funcall hz b))))
            (loop while (> (- b a) 1) do
              (let ((m (floor (+ a b) 2)))
                (if (eq up (<= (funcall hz m) want)) (setq a m) (setq b m))))
            (dolist (c (list a b))
              (let ((e (syn-cents (funcall hz c) want)))
                (when (< e err) (setq err e best c))))))
        best)))

  (defun syn-level-table (codes)
    "for each attenuation in quarter dB (0-255) the level code of CODES ((code dB) ...) nearest it"
    (loop for q below 256 collect
      (let ((best 0) (err 1d9))
        (dolist (c codes)
          (let ((e (abs (- (second c) (/ q 4d0))))) (when (< e err) (setq err e best (first c)))))
        best)))

  ;; the instrument classes, chip-independent: the first 8 harmonics' amplitudes, attack ms, decay ms (to the
  ;; sustain), sustain dB below the peak, release ms, 1 when the note holds at its sustain while keyed
  (defun syn-classes ()
    '((1 0 0 0 0 0 0 0           1    0  0  30 1)    ; 0 sine (the PCM analysis's partials)
      (1 .5 .3 .2 .1 .08 .05 .03 2  800 20 200 0)    ; 1 piano
      (1 .7 .5 .3 .2 .1 .1 .05   5    0  0  50 1)    ; 2 organ
      (1 .5 .33 .25 .2 .17 .14 .12 120 0 0 300 1)    ; 3 strings
      (1 .6 .25 .1 0 0 0 0       2  400 12 100 1)    ; 4 bass
      (1 .8 .6 .45 .3 .2 .1 .05 40  200  3 100 1)    ; 5 brass
      (1 .2 .05 0 0 0 0 0       50    0  0  80 1)    ; 6 flute
      (1 .6 .4 .3 .2 .1 .05 0    1  300 30 150 0)))  ; 7 pluck

  (defun syn-fact (n) (if (< n 2) 1d0 (* n (syn-fact (1- n)))))
  (defun syn-bessel (n x)
    "J_n(X) by its series (X up to about 7 here)"
    (let ((s 0d0))
      (dotimes (k 30) (setq s (+ s (/ (* (if (evenp k) 1d0 -1d0) (expt (/ x 2d0) (+ (* 2 k) n)))
                                      (* (syn-fact k) (syn-fact (+ k n)))))))
      s))

  (defun syn-opl-spectrum (mult con tl)
    "the first 8 harmonics' amplitudes of a 2-op OPL voice, carrier at multiple 1 and full level, modulator at
     multiple MULT and total level TL: CON 0 frequency modulation, the modulator's output (+-4084 of a 1024-step
     phase, [NUKED-OPL3]: a deviation of 25.06 rad at TL 0, 0.75 dB a step) the index; CON 1 the two summed"
    (let ((h (make-array 8 :initial-element 0d0)) (g (expt 10d0 (/ (* -0.75d0 tl) 20d0))))
      (if (= con 1)
          (progn (setf (aref h 0) 1d0)
                 (when (<= mult 8) (setf (aref h (1- mult)) (+ (aref h (1- mult)) g))))
          (let ((beta (* 25.06d0 g)))
            (loop for n from -12 to 12 do
              (let ((f (+ 1 (* n mult))) (a (syn-bessel (abs n) beta)))
                (when (and (< n 0) (oddp n)) (setq a (- a)))   ; J_-n = (-1)^n J_n
                (when (< f 0) (setq f (- f) a (- a)))           ; sin(-x) = -sin(x)
                (when (and (>= f 1) (<= f 8)) (setf (aref h (1- f)) (+ (aref h (1- f)) a)))))))
      (loop for i below 8 collect (abs (aref h i)))))

  (defun syn-norm (l) (let ((s (sqrt (reduce #'+ (mapcar (lambda (x) (* x x)) l))))) (mapcar (lambda (x) (/ x s)) l)))
  (defun syn-dist (a b) (reduce #'+ (mapcar (lambda (x y) (expt (- x y) 2)) (syn-norm a) (syn-norm b))))

  (defun syn-opl-rate (ms full)
    "the OPL envelope rate 1-15 whose time is nearest MS (in ratio), FULL the time at rate 1 (each rate halves it;
     the YM3812's tables: attack 2826.24 ms, decay and release 39280.64 ms to 96 dB, *unverified*); 15 for 0"
    (if (<= ms 0) 15
        (let ((best 15) (err 1d9))
          (loop for r from 1 to 14 do
            (let ((e (abs (log (/ (/ full (expt 2d0 (1- r))) ms))))) (when (< e err) (setq err e best r))))
          best)))

  (defun syn-opl-patches ()
    "each class's patch: 11 bytes (20h 40h 60h 80h E0h of the modulator, the carrier's 20h 40h 60h 80h E0h, C0h);
     the spectrum the argmin of SYN-DIST over multiples 1-8, both connections and the modulator's levels below,
     the carrier's level the solver's"
    (loop for cl in (syn-classes) append
      (let ((best nil) (err 1d9) (prof (subseq cl 0 8)))
        (dolist (m '(1 2 3 4 5 6 7 8))
          (dolist (con '(0 1))
            (dolist (tl '(63 48 40 32 28 24 20 16))
              (let ((e (syn-dist prof (syn-opl-spectrum m con tl))))
                (when (< e err) (setq err e best (list m con tl)))))))
        (destructuring-bind (atk dec sus rel hold) (subseq cl 8)
          (let* ((ar (syn-opl-rate atk 2826.24d0))
                 (dr (if (= dec 0) 0 (syn-opl-rate (* dec (/ 96d0 (max sus 3))) 39280.64d0)))
                 (sl (min 15 (round sus 3))) (rr (syn-opl-rate rel 39280.64d0))
                 (egt (if (= hold 1) #x20 0)) (e60 (logior (ash ar 4) dr)) (e80 (logior (ash sl 4) rr)))
            (list (logior egt (first best)) (third best) e60 e80 0
                  (logior egt 1) 0 e60 e80 0 (second best)))))))

  ;; ---- the pick rule: which partials get the voices when there are more than voices ----
  ;; SYN-SOLVE ranks a partial by its attenuation plus an offset: 0 for a new key-on, WPLAY for one a voice plays,
  ;; WREST for the rest (quarter dB). The offsets are the chip's: the argmin, over a grid, of a cost measured on
  ;; a build-time scene (an LCG's notes: a new one each 3 solves on average, each held 6 on average, at random
  ;; levels) solved as SYN-SOLVE solves: each solve, the amplitude of each partial not played; 3 times a new
  ;; note's amplitude when it misses its onset (its attack lost); and each voice that changes source, its writes'
  ;; time (3 writes x the chip's write cost, 1 per 0.1 ms, as an amplitude of 0.1 a solve). Few voices make the
  ;; choice matter: on 1 voice (the speaker) it is the melody's rule, on 9 or 18 the cost is near 0 for any.
  (defun syn-amp (q) (expt 10d0 (/ (- q) 80d0)))
  (defun syn-scene ()
    "the build-time scene: a list of solves, each a list of (id q new)"
    (let ((seed 12345) (live nil) (id 0) (out nil))
      (flet ((rnd (n) (setq seed (mod (+ (* seed 1103515245) 12345) 2147483648)) (mod (ash seed -8) n)))
        (dotimes (step 400)
          (setq live (remove-if (lambda (n) (declare (ignore n)) (= (rnd 6) 0)) live))
          (dolist (n live) (setf (third n) 0))
          (when (= (rnd 3) 0) (push (list (incf id) (* 4 (rnd 16)) 1) live))
          (push (mapcar #'copy-list live) out)))
      (reverse out)))
  (defun syn-pick-cost (voices cost-us wplay wrest scene)
    (let ((held (make-array voices :initial-element nil)) (cost 0d0))
      (dolist (parts scene cost)
        (flet ((rank (n) (+ (second n) (cond ((= (third n) 1) 0) ((find (first n) held) wplay) (t wrest)))))
          (let* ((sorted (sort (copy-list parts) #'< :key #'rank))
                 (play (subseq sorted 0 (min voices (length sorted))))
                 (ids (mapcar #'first play)) (new-held (make-array voices :initial-element nil)))
            (dolist (n parts)
              (unless (member (first n) ids)
                (setq cost (+ cost (* (syn-amp (second n)) (if (= (third n) 1) 4d0 1d0))))))
            ;; the voices that keep their source, then the others into the free ones
            (dotimes (v voices) (when (member (aref held v) ids) (setf (aref new-held v) (aref held v))))
            (dolist (i ids)
              (unless (find i new-held)
                (let ((v (position nil new-held)))
                  (setf (aref new-held v) i)
                  (setq cost (+ cost (* 0.1d0 (/ (* 3 cost-us) 100d0)))))))
            (setq held new-held))))))
  (defun syn-pick-weights (voices cost-us)
    "(WPLAY WREST): the grid's argmin of SYN-PICK-COST (the first of equal costs)"
    (let ((scene (syn-scene)) (best nil) (err 1d30))
      (dolist (wp '(-96 -48 0 24 48 96 192))
        (dolist (wr '(0 24 48 96 192 384))
          (when (<= wp wr)
            (let ((c (syn-pick-cost voices cost-us wp wr scene)))
              (when (< c err) (setq err c best (list wp wr)))))))
      best))

  (defun syn-chosen-p (feature) (and (member feature (core::build-features)) t)))

(defmacro defsynth (name &key feature chip voices cost-us floor-q (bins 32) pitch-hz key key-hz level-q segments levels patches
                             init voice patch)
  "the chip NAME's description; it expands when the build's switch FEATURE is on (see the header)"
  (declare (ignore name))
  (when (syn-chosen-p feature)
    (let ((pt (syn-pitch-table (eval `(function ,pitch-hz)) (eval segments)))
          (lt (syn-level-table (eval levels)))
          (pb (or (eval patches) (loop for i below 88 collect 0)))
          (voice (if (and (consp voice) (symbolp (car voice)) (macro-function (car voice))) (macroexpand-1 voice) voice))
          (patch (if (and (consp patch) (symbolp (car patch)) (macro-function (car patch))) (macroexpand-1 patch) patch)))
      `(progn
         (defconstant +syn-chip+ ,chip)
         (defconstant +syn-voices+ ,voices)
         (defconstant +syn-budget+ ,(max 8 (floor 2000 cost-us)))   ; writes a solve: 2 ms of the chip's time
         (defconstant +syn-floor-q+ ,floor-q)
         (defconstant +syn-bins+ ,(min 32 bins))
         ;; the pick rule's offsets, chosen at build time (SYN-PICK-WEIGHTS), 400 added: never below 0
         (defconstant +syn-w-play+ ,(+ 400 (first (syn-pick-weights voices cost-us))))
         (defconstant +syn-w-rest+ ,(+ 400 (second (syn-pick-weights voices cost-us))))
         (declaim (type (simple-array (unsigned-byte 16) (2048)) *syn-pitch*)
                  (type (simple-array (unsigned-byte 8) (256)) *syn-level*)
                  (type (simple-array (unsigned-byte 8) (88)) *syn-patch*))
         (defparameter *syn-pitch* (make-array 2048 :element-type '(unsigned-byte 16) :initial-contents ',pt))
         (defparameter *syn-level* (make-array 256 :element-type '(unsigned-byte 8) :initial-contents ',lt))
         (defparameter *syn-patch* (make-array 88 :element-type '(unsigned-byte 8) :initial-contents ',pb))
         ;; the law as the proofs read it (tests/lib/synprove.lisp): a macro, so nothing of it is in the kit
         (defmacro syn-desc () '',(list :key key :key-hz key-hz :level-q level-q :segments (eval segments)
                                         :levels (mapcar #'first (eval levels))))
         (defun syn-chip-init () ,@init nil)
         (defun syn-chip-voice (c code key lvl)
           (declare (type u32 c code key lvl) (ignorable c code key lvl))
           ,@voice nil)
         (defun syn-chip-patch (c cls)
           (declare (type u32 c cls) (ignorable c cls))
           ,@patch nil)))))

;;; ---- the OPL family ([YM3812], [YMF262], [NUKED-OPL3]) --------------------------------------------------

;; a channel's operators: the modulator's register offset (the carrier's is 3 more)
(declaim (type (simple-array (unsigned-byte 8) (9)) *syn-opl-op*))
(defparameter *syn-opl-op* (make-array 9 :element-type '(unsigned-byte 8) :initial-contents '(0 1 2 8 9 10 16 17 18)))

(defmacro syn-opl-voice ()
  "an OPL voice's level (the carrier's 40h), its F-number (A0h) and key and block (B0h): the code is block << 10
   | F-number; voices 9-17 the second bank's channels"
  `((let* ((b (if (>= c 9) #x100 0)) (h (mod c 9)) (o (aref *syn-opl-op* h)))
      (declare (type u32 b h o))
      (syn-w (+ b #x43 o) lvl)
      (syn-w (+ b #xA0 h) (logand code #xFF))
      (syn-w (+ b #xB0 h) (logior (ash key 5) (ash (logand (ash code -10) 7) 2) (logand (ash code -8) 3))))))

(defmacro syn-opl-patch (outs)
  "an OPL voice's patch for class CLS: its two operators' registers and C0h (OUTS: the OPL3's output bits)"
  `((let* ((b (if (>= c 9) #x100 0)) (h (mod c 9)) (o (aref *syn-opl-op* h)) (p (* cls 11)))
      (declare (type u32 b h o p))
      (syn-w (+ b #x20 o) (aref *syn-patch* p)) (syn-w (+ b #x40 o) (aref *syn-patch* (1+ p)))
      (syn-w (+ b #x60 o) (aref *syn-patch* (+ p 2))) (syn-w (+ b #x80 o) (aref *syn-patch* (+ p 3)))
      (syn-w (+ b #xE0 o) (aref *syn-patch* (+ p 4)))
      (syn-w (+ b #x23 o) (aref *syn-patch* (+ p 5)))
      (syn-w (+ b #x63 o) (aref *syn-patch* (+ p 7))) (syn-w (+ b #x83 o) (aref *syn-patch* (+ p 8)))
      (syn-w (+ b #xE3 o) (aref *syn-patch* (+ p 9)))
      (syn-w (+ b #xC0 h) (logior ,outs (aref *syn-patch* (+ p 10)))))))

;; the F-number's frequency: fnum x 49716 / 2^(20 - block) ([YMF262]); each block a monotonic segment
(defmacro syn-opl-segments () `',(loop for blk below 8 collect (list (+ (ash blk 10) 1) (+ (ash blk 10) 1023))))
(defmacro syn-opl-levels () `',(loop for tl below 64 collect (list tl (* 0.75d0 tl))))

(defsynth opl2 :feature :audio-opl2 :chip 2 :voices 9
  :cost-us 27                                   ; 3.3 us after the address, 23 after the value ([ADLIBPG])
  :floor-q 189                                  ; TL 63: 47.25 dB
  :pitch-hz (lambda (code) (/ (* (logand code 1023) 49716d0) (expt 2d0 (- 20 (ash code -10)))))
  :key (ash (logand code 1023) (ash code -10)) :key-hz (lambda (k) (/ (* k 49716d0) 1048576d0)) :level-q (* 3 code)
  :segments (syn-opl-segments) :levels (syn-opl-levels) :patches (syn-opl-patches)
  :init ((syn-w 1 #x20))                        ; WSE: the waveforms the patches name
  :voice (syn-opl-voice) :patch (syn-opl-patch 0))

(defsynth opl3 :feature :audio-opl3 :chip 3 :voices 18
  :cost-us 2
  :floor-q 189
  :pitch-hz (lambda (code) (/ (* (logand code 1023) 49716d0) (expt 2d0 (- 20 (ash code -10)))))
  :key (ash (logand code 1023) (ash code -10)) :key-hz (lambda (k) (/ (* k 49716d0) 1048576d0)) :level-q (* 3 code)
  :segments (syn-opl-segments) :levels (syn-opl-levels) :patches (syn-opl-patches)
  :init ((syn-w #x105 1) (syn-w #x104 0))       ; NEW (the second bank), no 4-op pairs
  :voice (syn-opl-voice) :patch (syn-opl-patch #x30))

;;; ---- the PC speaker: the 8254's channel 2 as a square wave, gated by port 61h bits 0-1 -------------------

;; register 0 the divisor (1193182 / divisor Hz, 43h B6h then 42h low, high), 1 the gate (on or off): the host
;; writes them (tools/ctil/resolute/dos/synhost.c). One level: on. The divisors stop at 65534: 65535 is the
;; pitch table's "none" (lib_synprove_spkr found the table giving it as a pitch's code).
(defsynth speaker :feature :audio-speaker :chip 1 :voices 1
  :cost-us 3
  :floor-q 160                                  ; 40 dB: quieter is silence
  :pitch-hz (lambda (d) (/ 1193182d0 d))
  :key code :key-hz (lambda (d) (/ 1193182d0 d)) :level-q 0
  :segments '((18 65534)) :levels '((1 0d0)) :patches nil
  :init nil
  :voice ((when (= key 1) (syn-w 0 code))
          (syn-w 1 (if (and (= key 1) (/= lvl 0)) 1 0)))
  :patch nil)
