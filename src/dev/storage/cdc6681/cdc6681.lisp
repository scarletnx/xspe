;;;; cdc6681.lisp - CDC 6681 / 6638 / 6603 / 7154 / 844 / 885 disk & 607 / 669 / 679 tape controller.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Modelled from [SIMH] and Control Data 6681 Data Channel Converter /
;;;; 7154 Mass Storage Controller / 669 Magnetic Tape Reference Manuals
;;;; *(unverified: function codes and status bit positions from memory)*.
;;;;
;;;; A CDC Physical Record Unit (PRU) is 64 x 60-bit central-memory words =
;;;; 320 x 12-bit PPU words. The controller exposes both a 12-bit PPU channel
;;;; interface (CDC6681-FUNC / CDC6681-IN12 / CDC6681-OUT12) and a declared
;;;; 32-bit register window.

(in-package :dev.storage.cdc6681)

(defconstant +cdc6681-pru-words12+ 320) ; 64 x 60-bit words = 320 x 12-bit words
(defconstant +cdc6681-pru-slots+ 32)    ; 32 PRUs cached in controller staging (10240 x u16)
(defconstant +cdc6681-tape-cap+ 8192)   ; 8192 x 12-bit tape image words

(defconstant +cdc6681-mode-disk+ 0)
(defconstant +cdc6681-mode-tape+ 1)

;; Disk 12-bit function codes (octal conventions)
(defconstant +cdc6681-fn-status+ #o0000)
(defconstant +cdc6681-fn-seek+ #o0100)
(defconstant +cdc6681-fn-read+ #o0200)
(defconstant +cdc6681-fn-write+ #o0300)
(defconstant +cdc6681-fn-detail+ #o0600)
(defconstant +cdc6681-fn-release+ #o0500)

;; Tape 12-bit function codes (607 / 669 / 679)
(defconstant +cdc6681-tfn-status+ #o1000)
(defconstant +cdc6681-tfn-read+ #o1100)
(defconstant +cdc6681-tfn-write+ #o1200)
(defconstant +cdc6681-tfn-wtm+ #o1300)
(defconstant +cdc6681-tfn-bsr+ #o1400)
(defconstant +cdc6681-tfn-rewind+ #o1500)
(defconstant +cdc6681-tfn-unload+ #o1600)

;; Phase states
(defconstant +ph-idle+ 0)
(defconstant +ph-seek-param+ 1)
(defconstant +ph-disk-read+ 2)
(defconstant +ph-disk-write+ 3)
(defconstant +ph-status+ 4)
(defconstant +ph-tape-read+ 5)
(defconstant +ph-tape-write+ 6)

;; Tape framing marker in 12-bit image: #x0FFF = tape mark, #x0FFE = record header followed by 12-bit len
(defconstant +tape-mark-word+ #x0FFF)
(defconstant +tape-rec-hdr+ #x0FFE)

(defmacro c6681-arr (type n init)
  `(make-array ,n :element-type ',type :initial-element ,init))

(defstruct (cdc6681 (:include dev))
  ;; Declared register backing slots
  (mode 0 :type u32)                    ; 0=disk, 1=tape
  (unit 0 :type u32)                    ; selected unit 0..7
  (func-reg 0 :type u32)                ; last 12-bit function word
  (cyl 0 :type u32)
  (track 0 :type u32)
  (sector 0 :type u32)
  (ctrl 1 :type u32)                    ; bit 0: IRQ enable, bit 1: 9-track tape, bits 5:4 density
  (buf-idx 0 :type u32)
  ;; Disk geometry (default 844-21 style: 411 cyls, 19 tracks, 24 sectors/track)
  (max-cyl 411 :type u32)
  (max-track 19 :type u32)
  (max-sector 24 :type u32)
  (disk-wp 0 :type u8)                  ; bitmask of write-protected disk units
  (disk-err 0 :type u16)                ; bit 0: seek err, bit 1: wp, bit 2: sector ovf
  ;; Tape state
  (tape-online #xFF :type u8)           ; bitmask of online tape units
  (tape-wp 0 :type u8)                  ; bitmask of write-protected tape units
  (tape-pos 0 :type u32)
  (tape-len 0 :type u32)
  (tape-eof 0 :type u8)
  (tape-err 0 :type u8)
  (tape-rec-rem 0 :type u32)
  (tape-wr-start 0 :type u32)
  (tape-wr-cnt 0 :type u32)
  ;; Transfer phase state
  (phase 0 :type u32)
  (param-idx 0 :type u32)
  (xfer-idx 0 :type u32)
  ;; Current PRU working buffer (320 x 12-bit words)
  (pru (c6681-arr u16 320 0) :type (simple-array u16 (320)))
  ;; Staging disk storage (32 PRUs x 320 words = 10240 words)
  (disk-mem (c6681-arr u16 10240 0) :type (simple-array u16 (10240)))
  ;; Tape staging image (8192 x 12-bit words)
  (tape-mem (c6681-arr u16 8192 0) :type (simple-array u16 (8192))))

(defun c6681-disk-slot (d)
  "Map current (cyl, track, sector) to staging PRU slot 0..31."
  (declare (type cdc6681 d))
  (let ((lba (+ (* (+ (* (cdc6681-cyl d) (cdc6681-max-track d)) (cdc6681-track d))
                   (cdc6681-max-sector d))
                (cdc6681-sector d))))
    (declare (type u32 lba))
    (logand lba (- +cdc6681-pru-slots+ 1))))

(defun c6681-load-pru (d)
  (declare (type cdc6681 d))
  (let ((base (* (c6681-disk-slot d) +cdc6681-pru-words12+)))
    (declare (type u32 base))
    (dotimes (i +cdc6681-pru-words12+)
      (setf (aref (cdc6681-pru d) i) (aref (cdc6681-disk-mem d) (+ base i)))))
  nil)

(defun c6681-store-pru (d)
  (declare (type cdc6681 d))
  (let ((base (* (c6681-disk-slot d) +cdc6681-pru-words12+)))
    (declare (type u32 base))
    (dotimes (i +cdc6681-pru-words12+)
      (setf (aref (cdc6681-disk-mem d) (+ base i)) (logand (aref (cdc6681-pru d) i) #xFFF))))
  nil)

(defun cdc6681-disk-status (d)
  "12-bit general disk status word: bit 11 ready, bit 10 on-cyl, bit 9 wp, bit 8 seek-err, bits 2:0 unit."
  (declare (type cdc6681 d))
  (let ((u (logand (cdc6681-unit d) 7)))
    (declare (type u32 u))
    (logior #x0C00                        ; ready + on-cylinder
            (if (logbitp u (cdc6681-disk-wp d)) #x0200 0)
            (if (/= (cdc6681-disk-err d) 0) #x0100 0)
            u)))

(defun cdc6681-tape-status (d)
  "12-bit magnetic tape status word: bit 11 ready, bit 10 BOT, bit 9 EOF, bit 8 EOT, bit 7 write-en, bit 6 err."
  (declare (type cdc6681 d))
  (let ((u (logand (cdc6681-unit d) 7)))
    (declare (type u32 u))
    (logior (if (logbitp u (cdc6681-tape-online d)) #x0800 0)
            (if (= (cdc6681-tape-pos d) 0) #x0400 0)
            (if (/= (cdc6681-tape-eof d) 0) #x0200 0)
            (if (>= (cdc6681-tape-pos d) (- +cdc6681-tape-cap+ 4)) #x0100 0)
            (if (not (logbitp u (cdc6681-tape-wp d))) #x0080 0)
            (if (/= (cdc6681-tape-err d) 0) #x0040 0)
            u)))

(defun c6681-tape-finish-write (d)
  "Finalize an in-progress tape write record with trailing length word."
  (declare (type cdc6681 d))
  (when (= (cdc6681-phase d) +ph-tape-write+)
    (let ((start (cdc6681-tape-wr-start d))
          (cnt (cdc6681-tape-wr-cnt d))
          (pos (cdc6681-tape-pos d)))
      (declare (type u32 start cnt pos))
      (when (< (+ start 1) +cdc6681-tape-cap+)
        (setf (aref (cdc6681-tape-mem d) (+ start 1)) (wrap 16 (logand cnt #xFFF))))
      (when (< pos +cdc6681-tape-cap+)
        (setf (aref (cdc6681-tape-mem d) pos) (wrap 16 (logand cnt #xFFF))
              pos (+ pos 1)))
      (setf (cdc6681-tape-pos d) pos
            (cdc6681-tape-len d) pos
            (cdc6681-phase d) +ph-idle+)))
  nil)

(defun cdc6681-func (d fword)
  "Dispatch 12-bit CDC channel function word FWORD to disk or tape subsystem."
  (declare (type cdc6681 d) (type u32 fword))
  (c6681-tape-finish-write d)
  (let* ((fw (logand fword #xFFF))
         (op (logand fw #o7700))
         (u (logand fw #o0007)))
    (declare (type u32 fw op u))
    (setf (cdc6681-func-reg d) fw
          (cdc6681-xfer-idx d) 0
          (cdc6681-param-idx d) 0)
    (cond
      ;; Disk functions (00xx .. 06xx octal)
      ((= op +cdc6681-fn-status+)
       (setf (cdc6681-mode d) +cdc6681-mode-disk+
             (cdc6681-unit d) u
             (cdc6681-phase d) +ph-status+))
      ((= op +cdc6681-fn-seek+)
       (setf (cdc6681-mode d) +cdc6681-mode-disk+
             (cdc6681-unit d) u
             (cdc6681-disk-err d) 0
             (cdc6681-phase d) +ph-seek-param+))
      ((= op +cdc6681-fn-read+)
       (setf (cdc6681-mode d) +cdc6681-mode-disk+
             (cdc6681-unit d) u
             (cdc6681-disk-err d) 0)
       (c6681-load-pru d)
       (setf (cdc6681-phase d) +ph-disk-read+))
      ((= op +cdc6681-fn-write+)
       (setf (cdc6681-mode d) +cdc6681-mode-disk+
             (cdc6681-unit d) u)
       (if (logbitp u (cdc6681-disk-wp d))
           (setf (cdc6681-disk-err d) 2 (cdc6681-phase d) +ph-idle+)
           (setf (cdc6681-disk-err d) 0 (cdc6681-phase d) +ph-disk-write+)))
      ((= op +cdc6681-fn-detail+)
       (setf (cdc6681-mode d) +cdc6681-mode-disk+
             (cdc6681-unit d) u
             (cdc6681-phase d) +ph-status+))
      ((= op +cdc6681-fn-release+)
       (setf (cdc6681-disk-err d) 0 (cdc6681-phase d) +ph-idle+))
      ;; Tape functions (10xx .. 16xx octal)
      ((= op +cdc6681-tfn-status+)
       (setf (cdc6681-mode d) +cdc6681-mode-tape+
             (cdc6681-unit d) u
             (cdc6681-phase d) +ph-status+))
      ((= op +cdc6681-tfn-read+)
       (setf (cdc6681-mode d) +cdc6681-mode-tape+
             (cdc6681-unit d) u
             (cdc6681-tape-eof d) 0
             (cdc6681-tape-err d) 0)
       (let ((pos (cdc6681-tape-pos d))
             (tlen (cdc6681-tape-len d)))
         (declare (type u32 pos tlen))
         (cond
           ((>= pos tlen)
            (setf (cdc6681-tape-eof d) 1 (cdc6681-phase d) +ph-idle+))
           ((= (aref (cdc6681-tape-mem d) pos) +tape-mark-word+)
            (setf (cdc6681-tape-pos d) (+ pos 1)
                  (cdc6681-tape-eof d) 1
                  (cdc6681-phase d) +ph-idle+))
           ((and (= (aref (cdc6681-tape-mem d) pos) +tape-rec-hdr+) (< (+ pos 1) tlen))
            (let ((rlen (aref (cdc6681-tape-mem d) (+ pos 1))))
              (declare (type u32 rlen))
              (setf (cdc6681-tape-pos d) (+ pos 2)
                    (cdc6681-tape-rec-rem d) rlen
                    (cdc6681-phase d) +ph-tape-read+)))
           (t
            (setf (cdc6681-tape-err d) 1 (cdc6681-phase d) +ph-idle+)))))
      ((= op +cdc6681-tfn-write+)
       (setf (cdc6681-mode d) +cdc6681-mode-tape+
             (cdc6681-unit d) u
             (cdc6681-tape-eof d) 0)
       (if (logbitp u (cdc6681-tape-wp d))
           (setf (cdc6681-tape-err d) 1 (cdc6681-phase d) +ph-idle+)
           (let ((pos (cdc6681-tape-pos d)))
             (declare (type u32 pos))
             (if (< (+ pos 3) +cdc6681-tape-cap+)
                 (progn
                   (setf (aref (cdc6681-tape-mem d) pos) +tape-rec-hdr+
                         (aref (cdc6681-tape-mem d) (+ pos 1)) 0
                         (cdc6681-tape-wr-start d) pos
                         (cdc6681-tape-wr-cnt d) 0
                         (cdc6681-tape-pos d) (+ pos 2)
                         (cdc6681-tape-err d) 0
                         (cdc6681-phase d) +ph-tape-write+))
                 (setf (cdc6681-tape-err d) 1 (cdc6681-phase d) +ph-idle+)))))
      ((= op +cdc6681-tfn-wtm+)
       (setf (cdc6681-mode d) +cdc6681-mode-tape+ (cdc6681-unit d) u)
       (when (and (not (logbitp u (cdc6681-tape-wp d))) (< (cdc6681-tape-pos d) +cdc6681-tape-cap+))
         (let ((pos (cdc6681-tape-pos d)))
           (declare (type u32 pos))
           (setf (aref (cdc6681-tape-mem d) pos) +tape-mark-word+
                 (cdc6681-tape-pos d) (+ pos 1)
                 (cdc6681-tape-len d) (+ pos 1)
                 (cdc6681-tape-eof d) 1)))
       (setf (cdc6681-phase d) +ph-idle+))
      ((= op +cdc6681-tfn-bsr+)
       (setf (cdc6681-mode d) +cdc6681-mode-tape+ (cdc6681-unit d) u (cdc6681-tape-eof d) 0)
       (let ((pos (cdc6681-tape-pos d)))
         (declare (type u32 pos))
         (when (> pos 0)
           (let ((prev (aref (cdc6681-tape-mem d) (- pos 1))))
             (declare (type u32 prev))
             (if (= prev +tape-mark-word+)
                 (setf (cdc6681-tape-pos d) (- pos 1) (cdc6681-tape-eof d) 1)
                 (let ((need (+ prev 3)))
                   (declare (type u32 need))
                   (setf (cdc6681-tape-pos d) (if (>= pos need) (- pos need) 0)))))))
       (setf (cdc6681-phase d) +ph-idle+))
      ((= op +cdc6681-tfn-rewind+)
       (setf (cdc6681-mode d) +cdc6681-mode-tape+
             (cdc6681-unit d) u
             (cdc6681-tape-pos d) 0
             (cdc6681-tape-eof d) 0
             (cdc6681-tape-err d) 0
             (cdc6681-phase d) +ph-idle+))
      ((= op +cdc6681-tfn-unload+)
       (setf (cdc6681-mode d) +cdc6681-mode-tape+
             (cdc6681-unit d) u
             (cdc6681-tape-pos d) 0
             (cdc6681-tape-online d) (logand (cdc6681-tape-online d) (wrap 8 (lognot (ash 1 u))))
             (cdc6681-phase d) +ph-idle+))
      (t
       (setf (cdc6681-phase d) +ph-idle+)))
    (when (logbitp 0 (cdc6681-ctrl d))
      (setf (dev-irq d) 1)))
  nil)

(defun cdc6681-in12 (d)
  "Read one 12-bit word from the controller channel (status, disk PRU word, or tape record word)."
  (declare (type cdc6681 d))
  (let ((ph (cdc6681-phase d)))
    (declare (type u32 ph))
    (cond
      ((= ph +ph-status+)
       (setf (cdc6681-phase d) +ph-idle+)
       (if (= (cdc6681-mode d) +cdc6681-mode-tape+)
           (cdc6681-tape-status d)
           (cdc6681-disk-status d)))
      ((= ph +ph-disk-read+)
       (let* ((idx (cdc6681-xfer-idx d))
              (w (if (< idx +cdc6681-pru-words12+) (aref (cdc6681-pru d) idx) 0)))
         (declare (type u32 idx w))
         (if (< (+ idx 1) +cdc6681-pru-words12+)
             (setf (cdc6681-xfer-idx d) (+ idx 1))
             (progn
               (setf (cdc6681-xfer-idx d) 0
                     (cdc6681-sector d) (mod (+ (cdc6681-sector d) 1) (max 1 (cdc6681-max-sector d)))
                     (cdc6681-phase d) +ph-idle+)))
         (logand w #xFFF)))
      ((= ph +ph-tape-read+)
       (let ((rem (cdc6681-tape-rec-rem d))
             (pos (cdc6681-tape-pos d)))
         (declare (type u32 rem pos))
         (if (and (> rem 0) (< pos +cdc6681-tape-cap+))
             (let ((w (aref (cdc6681-tape-mem d) pos)))
               (declare (type u32 w))
               (setf (cdc6681-tape-pos d) (+ pos 1)
                     (cdc6681-tape-rec-rem d) (- rem 1))
               (when (= (- rem 1) 0)
                 ;; Skip trailing length word
                 (when (< (+ pos 1) +cdc6681-tape-cap+)
                   (setf (cdc6681-tape-pos d) (+ pos 2)))
                 (setf (cdc6681-phase d) +ph-idle+))
               (logand w #xFFF))
             (progn (setf (cdc6681-phase d) +ph-idle+) 0))))
      (t 0))))

(defun cdc6681-out12 (d word12)
  "Write one 12-bit word to the controller channel (seek params, disk PRU write, or tape record write)."
  (declare (type cdc6681 d) (type u32 word12))
  (let ((ph (cdc6681-phase d))
        (w (logand word12 #xFFF)))
    (declare (type u32 ph w))
    (cond
      ((= ph +ph-seek-param+)
       (let ((pidx (cdc6681-param-idx d)))
         (declare (type u32 pidx))
         (cond ((= pidx 0)
                (setf (cdc6681-cyl d) w (cdc6681-param-idx d) 1)
                (when (>= w (cdc6681-max-cyl d)) (setf (cdc6681-disk-err d) 1)))
               ((= pidx 1)
                (setf (cdc6681-track d) w (cdc6681-param-idx d) 2)
                (when (>= w (cdc6681-max-track d)) (setf (cdc6681-disk-err d) 1)))
               (t
                (setf (cdc6681-sector d) w (cdc6681-param-idx d) 0 (cdc6681-phase d) +ph-idle+)
                (when (>= w (cdc6681-max-sector d)) (setf (cdc6681-disk-err d) 4))))))
      ((= ph +ph-disk-write+)
       (let ((idx (cdc6681-xfer-idx d)))
         (declare (type u32 idx))
         (when (< idx +cdc6681-pru-words12+)
           (setf (aref (cdc6681-pru d) idx) (wrap 16 w)))
         (if (< (+ idx 1) +cdc6681-pru-words12+)
             (setf (cdc6681-xfer-idx d) (+ idx 1))
             (progn
               (c6681-store-pru d)
               (setf (cdc6681-xfer-idx d) 0
                     (cdc6681-sector d) (mod (+ (cdc6681-sector d) 1) (max 1 (cdc6681-max-sector d)))
                     (cdc6681-phase d) +ph-idle+)))))
      ((= ph +ph-tape-write+)
       (let ((pos (cdc6681-tape-pos d)))
         (declare (type u32 pos))
         (if (< (+ pos 1) +cdc6681-tape-cap+)
             (setf (aref (cdc6681-tape-mem d) pos) (wrap 16 w)
                   (cdc6681-tape-pos d) (+ pos 1)
                   (cdc6681-tape-wr-cnt d) (+ (cdc6681-tape-wr-cnt d) 1))
             (setf (cdc6681-tape-err d) 1 (cdc6681-phase d) +ph-idle+))))))
  nil)

(defun cdc6681-set-geom (d cyls tracks sectors)
  (declare (type cdc6681 d) (type u32 cyls tracks sectors))
  (setf (cdc6681-max-cyl d) (max 1 cyls)
        (cdc6681-max-track d) (max 1 tracks)
        (cdc6681-max-sector d) (max 1 sectors))
  nil)

(defun cdc6681-set-wp (d disk-mask tape-mask)
  (declare (type cdc6681 d) (type u32 disk-mask tape-mask))
  (setf (cdc6681-disk-wp d) (wrap 8 disk-mask)
        (cdc6681-tape-wp d) (wrap 8 tape-mask))
  nil)

(defun cdc6681-pru-get (d idx)
  (declare (type cdc6681 d) (type u32 idx))
  (if (< idx +cdc6681-pru-words12+) (aref (cdc6681-pru d) idx) 0))

(defun cdc6681-pru-set (d idx w)
  (declare (type cdc6681 d) (type u32 idx w))
  (when (< idx +cdc6681-pru-words12+)
    (setf (aref (cdc6681-pru d) idx) (wrap 16 (logand w #xFFF))))
  nil)

(defun cdc6681-tape-get (d idx)
  (declare (type cdc6681 d) (type u32 idx))
  (if (< idx +cdc6681-tape-cap+) (aref (cdc6681-tape-mem d) idx) 0))

(defun cdc6681-tape-set (d idx w)
  (declare (type cdc6681 d) (type u32 idx w))
  (when (< idx +cdc6681-tape-cap+)
    (setf (aref (cdc6681-tape-mem d) idx) (wrap 16 (logand w #xFFF))))
  nil)

;;; ---- Declared register interface ------------------------------------------

(defdevice cdc6681 :size 64 :width 32 :state (cdc6681 d :declared t))

(defdevreg cdc6681 mode     #x00 :keep #x01)
(defdevreg cdc6681 unit     #x04 :keep #x07)
(defdevreg cdc6681 func-reg #x08 :keep #xFFF :write ((cdc6681-func d v)))
(defdevreg cdc6681 data-in  #x0C :access :ro :read (cdc6681-in12 d) :read-acts t)
(defdevreg cdc6681 data-out #x0C :access :wo :keep 0 :write ((cdc6681-out12 d v)))
(defdevreg cdc6681 cyl      #x10 :keep #xFFF)
(defdevreg cdc6681 track    #x14 :keep #xFFF)
(defdevreg cdc6681 sector   #x18 :keep #xFFF)
(defdevreg cdc6681 status   #x1C :access :ro
  :read (if (= (cdc6681-mode d) +cdc6681-mode-tape+) (cdc6681-tape-status d) (cdc6681-disk-status d)))
(defdevreg cdc6681 phase-r  #x20 :access :ro :read (cdc6681-phase d))
(defdevreg cdc6681 tape-p   #x24 :access :ro :read (cdc6681-tape-pos d))
(defdevreg cdc6681 ctrl     #x28 :reset 1 :keep #x3F
  :write ((when (not (logbitp 0 v)) (setf (dev-irq d) 0))))
(defdevreg cdc6681 buf-idx  #x2C :keep #x1FF)
(defdevreg cdc6681 pru-in   #x30 :access :ro :read (cdc6681-pru-get d (cdc6681-buf-idx d)))
(defdevreg cdc6681 pru-out  #x30 :access :wo :keep 0 :write ((cdc6681-pru-set d (cdc6681-buf-idx d) v)))

(define-device-access cdc6681)

(defun cdc6681-reset (d)
  (declare (type cdc6681 d))
  (dev-reset d)
  (cdc6681-registers-reset d)
  (setf (cdc6681-disk-err d) 0 (cdc6681-tape-pos d) 0 (cdc6681-tape-eof d) 0
        (cdc6681-tape-err d) 0 (cdc6681-tape-rec-rem d) 0 (cdc6681-phase d) +ph-idle+
        (cdc6681-param-idx d) 0 (cdc6681-xfer-idx d) 0
        (cdc6681-tape-online d) #xFF)
  nil)

(defun cdc6681-tick (d cycles)
  (declare (type cdc6681 d) (type u32 cycles))
  (declare (ignore d cycles))
  nil)

(defun cdc6681-irq-p (d)
  (declare (type cdc6681 d))
  (if (/= (dev-irq d) 0) 1 0))
