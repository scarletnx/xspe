;;;; cdisc.lisp - multi-track CD-ROM and GD-ROM disc images: CUE/BIN, GDI, CHD, raw BIN and ISO.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Shared optical disc image reader ([ECMA130] Red/Yellow Book CD-ROM, 75 sectors/s,
;;;; 2352-byte raw sectors, 2048-byte user data, 150-sector 00:02:00 lead-in pregap;
;;;; plus Dreamcast GD-ROM single/high-density track areas starting at FAD 45150).
;;;;
;;;; Supports:
;;;;   - MAME CHD v3/v4/v5 (src/lib/chd.lisp), multi-track CHT2/CHTR/CHCD and single-track;
;;;;   - CUE sheets (.cue) with single-BIN or multi-BIN (Redump) tracks, MODE1/2352,
;;;;     MODE1/2048, MODE2/2352, MODE2/2336, MODE2/2048, AUDIO, INDEX 00/01, PREGAP and
;;;;     GD-ROM REM HIGH-DENSITY AREA;
;;;;   - Dreamcast .gdi track sheets;
;;;;   - Single-track raw 2352-byte .bin (Mode 1 or Mode 2 auto-detected) and 2048-byte .iso.
;;;;
;;;; Addresses are Frame Addresses (FAD = LBA + 150, where FAD 150 is 00:02:00, the first
;;;; user sector of track 1). Machines bind their CD/GD-ROM controller and ISO 9660 reader
;;;; (src/lib/iso.lisp) onto CDISC-READ-RAW, CDISC-READ-USER and CDISC-READ-AUDIO.

(in-package :lib)

(defconstant +cdisc-max-tracks+ 99)
(defconstant +cdisc-raw-sector+ 2352)
(defconstant +cdisc-user-sector+ 2048)
(defconstant +cdisc-pregap+ 150)
(defconstant +cdisc-hd-lba+ 45000)
(defconstant +cdisc-hd-fad+ 45150)

;; Track types
(defconstant +cdisc-tr-mode2+ 0)        ; CD-ROM XA Mode 2 (user data at +24)
(defconstant +cdisc-tr-mode1+ 1)        ; CD-ROM Mode 1 (user data at +16)
(defconstant +cdisc-tr-audio+ 2)        ; CD-DA 16-bit stereo 44.1 kHz PCM

(declaim (type u8 *cdisc-open* *cdisc-chd* *cdisc-default-type*)
         (type u32 *cdisc-tracks* *cdisc-hd-start* *cdisc-end* *cdisc-sd-end* *cdisc-sec-buf*)
         (type (simple-array s32 (100)) *cdisc-tr-file*)
         (type (simple-array u32 (100)) *cdisc-tr-start* *cdisc-tr-index0* *cdisc-tr-file-fad*
               *cdisc-tr-data-fad* *cdisc-tr-sec-size* *cdisc-tr-sec-skip* *cdisc-tr-sectors*
               *cdisc-tr-chd-frame*)
         (type (simple-array u8 (100)) *cdisc-tr-type* *cdisc-tr-cooked*))

(defparameter *cdisc-open* 0)
(defparameter *cdisc-chd* 0)
(defparameter *cdisc-default-type* +cdisc-tr-mode1+)
(defparameter *cdisc-tracks* 0)
(defparameter *cdisc-hd-start* 1)
(defparameter *cdisc-end* 150)
(defparameter *cdisc-sd-end* 150)
(defparameter *cdisc-sec-buf* 0)
(defparameter *cdisc-tr-file* (make-array 100 :element-type 's32 :initial-element -1))
(defparameter *cdisc-tr-start* (make-array 100 :element-type 'u32 :initial-element 0))
(defparameter *cdisc-tr-index0* (make-array 100 :element-type 'u32 :initial-element 0))
(defparameter *cdisc-tr-file-fad* (make-array 100 :element-type 'u32 :initial-element 0))
(defparameter *cdisc-tr-data-fad* (make-array 100 :element-type 'u32 :initial-element 0))
(defparameter *cdisc-tr-sec-size* (make-array 100 :element-type 'u32 :initial-element 2352))
(defparameter *cdisc-tr-sec-skip* (make-array 100 :element-type 'u32 :initial-element 16))
(defparameter *cdisc-tr-sectors* (make-array 100 :element-type 'u32 :initial-element 0))
(defparameter *cdisc-tr-chd-frame* (make-array 100 :element-type 'u32 :initial-element 0))
(defparameter *cdisc-tr-type* (make-array 100 :element-type 'u8 :initial-element 1))
(defparameter *cdisc-tr-cooked* (make-array 100 :element-type 'u8 :initial-element 0))

;;; ---- Track queries and MSF/FAD conversions -----------------------------------------------

(defun cdisc-bcd (v)
  (declare (type u32 v))
  (wrap 8 (+ (* 16 (floor (mod v 100) 10)) (mod v 10))))

(defun cdisc-fad-min (fad)
  (declare (type u32 fad))
  (floor fad 4500))

(defun cdisc-fad-sec (fad)
  (declare (type u32 fad))
  (mod (floor fad 75) 60))

(defun cdisc-fad-frame (fad)
  (declare (type u32 fad))
  (mod fad 75))

(defun cdisc-msf-to-fad (m s f)
  (declare (type u32 m s f))
  (+ (* (+ (* m 60) s) 75) f))

(defun cdisc-track-start (tr)
  (declare (type u32 tr))
  (aref *cdisc-tr-start* (min tr +cdisc-max-tracks+)))

(defun cdisc-track-index0 (tr)
  (declare (type u32 tr))
  (aref *cdisc-tr-index0* (min tr +cdisc-max-tracks+)))

(defun cdisc-track-sectors (tr)
  (declare (type u32 tr))
  (aref *cdisc-tr-sectors* (min tr +cdisc-max-tracks+)))

(defun cdisc-track-type (tr)
  (declare (type u32 tr))
  (aref *cdisc-tr-type* (min tr +cdisc-max-tracks+)))

(defun cdisc-track-ctrl (tr)
  "Q-subchannel control nibble for track TR: 4 for data, 0 for CD-DA audio."
  (declare (type u32 tr))
  (if (= (aref *cdisc-tr-type* (min tr +cdisc-max-tracks+)) +cdisc-tr-audio+) 0 4))

(defun cdisc-track-present-p (tr)
  "Return 1 when track TR (1..99) has an open backing file or CHD entry, else 0."
  (declare (type u32 tr))
  (if (and (>= tr 1) (<= tr +cdisc-max-tracks+) (>= (aref *cdisc-tr-file* tr) 0)) 1 0))

(defun cdisc-track-end (tr)
  "Return the first FAD past track TR (1..99)."
  (declare (type u32 tr))
  (let ((k (min tr +cdisc-max-tracks+)))
    (declare (type u32 k))
    (if (= k 0)
        +cdisc-pregap+
        (+ (if (= *cdisc-chd* 1)
               (aref *cdisc-tr-file-fad* k)
               (aref *cdisc-tr-index0* k))
           (aref *cdisc-tr-sectors* k)))))

(defun cdisc-close ()
  "Close all open track file handles and clear the optical disc track table."
  (loop for i from 1 to +cdisc-max-tracks+ do
    (let ((h (aref *cdisc-tr-file* i)))
      (declare (type s32 h))
      (when (>= h 0)
        (host-file-close h)
        ;; Clear duplicate references to the same handle (CHD or single-BIN CUE)
        (loop for j from i to +cdisc-max-tracks+ do
          (when (= (aref *cdisc-tr-file* j) h)
            (setf (aref *cdisc-tr-file* j) -1))))))
  (when (= *cdisc-chd* 1)
    (setq *chd-open* 0
          *chd-handle* -1
          *chd-is-gdrom* 0))
  (setq *cdisc-open* 0
        *cdisc-chd* 0
        *cdisc-tracks* 0
        *cdisc-hd-start* 0
        *cdisc-end* +cdisc-pregap+
        *cdisc-sd-end* +cdisc-pregap+)
  (dotimes (i 100)
    (setf (aref *cdisc-tr-file* i) -1
          (aref *cdisc-tr-start* i) 0
          (aref *cdisc-tr-index0* i) 0
          (aref *cdisc-tr-file-fad* i) 0
          (aref *cdisc-tr-data-fad* i) 0
          (aref *cdisc-tr-sec-size* i) +cdisc-raw-sector+
          (aref *cdisc-tr-sec-skip* i) 16
          (aref *cdisc-tr-sectors* i) 0
          (aref *cdisc-tr-chd-frame* i) 0
          (aref *cdisc-tr-type* i) +cdisc-tr-mode1+
          (aref *cdisc-tr-cooked* i) 0))
  nil)

;;; ---- Text sheet helpers (CUE and GDI) ----------------------------------------------------

(defun cdisc-skip-space (p end)
  (declare (type u32 p end))
  (loop while (and (< p end) (or (= (mem-read 8 p) 32) (= (mem-read 8 p) 9))) do
    (setq p (+ p 1)))
  p)

(defun cdisc-word-end (p end)
  (declare (type u32 p end))
  (loop while (and (< p end) (> (mem-read 8 p) 32)) do
    (setq p (+ p 1)))
  p)

(defun cdisc-line-end (p end)
  (declare (type u32 p end))
  (loop while (and (< p end) (/= (mem-read 8 p) 10) (/= (mem-read 8 p) 13)) do
    (setq p (+ p 1)))
  p)

(defun cdisc-number (p end)
  (declare (type u32 p end))
  (let ((v 0))
    (declare (type u32 v))
    (loop while (and (< p end) (>= (mem-read 8 p) 48) (<= (mem-read 8 p) 57)) do
      (setq v (+ (* v 10) (- (mem-read 8 p) 48))
            p (+ p 1)))
    v))

(defun cdisc-msf (p end)
  (declare (type u32 p end))
  (let ((m (cdisc-number p end)) (s 0) (f 0))
    (declare (type u32 m s f))
    (loop while (and (< p end) (/= (mem-read 8 p) 58)) do (setq p (+ p 1)))
    (when (< p end)
      (setq p (+ p 1) s (cdisc-number p end))
      (loop while (and (< p end) (/= (mem-read 8 p) 58)) do (setq p (+ p 1)))
      (when (< p end)
        (setq f (cdisc-number (+ p 1) end))))
    (cdisc-msf-to-fad m s f)))

(defun cdisc-open-rel (dir dlen name nlen scratch)
  (declare (type u32 dir dlen name nlen scratch))
  (when (> (+ dlen nlen) 4096) (return-from cdisc-open-rel -1))
  (guest-move scratch dir dlen)
  (guest-move (+ scratch dlen) name nlen)
  (host-file-open scratch (+ dlen nlen)))

(defun cdisc-finish-tracks ()
  "Fill missing INDEX 00 entries and compute per-track sector counts."
  (loop for i from 1 to *cdisc-tracks* do
    (when (= (aref *cdisc-tr-index0* i) 0)
      (setf (aref *cdisc-tr-index0* i) (aref *cdisc-tr-start* i)))
    (when (= (aref *cdisc-tr-data-fad* i) 0)
      (setf (aref *cdisc-tr-data-fad* i) (aref *cdisc-tr-file-fad* i))))
  (loop for i from 1 to *cdisc-tracks* do
    (when (= (aref *cdisc-tr-sectors* i) 0)
      (let* ((tr-start (aref *cdisc-tr-index0* i))
             (next-start (if (< i *cdisc-tracks*)
                             (let ((nx (aref *cdisc-tr-index0* (+ i 1))))
                               (declare (type u32 nx))
                               (if (and (> *cdisc-hd-start* 1) (= (+ i 1) *cdisc-hd-start*))
                                   *cdisc-sd-end*
                                   nx))
                             *cdisc-end*)))
        (declare (type u32 tr-start next-start))
        (setf (aref *cdisc-tr-sectors* i)
              (if (> next-start tr-start) (- next-start tr-start) 0)))))
  (when (= *cdisc-hd-start* 0)
    (setq *cdisc-hd-start* 1))
  nil)

(defun cdisc-parse-cue (cue len dir dlen)
  "Parse a CUE sheet of LEN bytes at CUE, opening track files relative to DIR -> 0 or error."
  (declare (type u32 cue len dir dlen))
  (let* ((saved-top *stage-top*)
         (path (stage-alloc 4096))
         (p cue) (end (+ cue len)) (file -1) (base 0) (file-base 0) (track 0) (pending-pg 0)
         (in-hd 0) (just-hd 0) (cur-sec-sz +cdisc-raw-sector+))
    (declare (type u32 saved-top path p end base file-base track pending-pg cur-sec-sz)
             (type s32 file) (type u8 in-hd just-hd))
    (when (= path 0)
      (setq *stage-top* saved-top)
      (return-from cdisc-parse-cue fmt-e-io))
    (loop while (< p end) do
      (let* ((s (cdisc-skip-space p end))
             (e (cdisc-line-end s end))
             (llen (- e s)))
        (declare (type u32 s e llen))
        (cond
          ((and (>= llen 16) (bytes-ci= s "REM HIGH-DENSITY"))
           (when (>= file 0)
             (let ((secs (wrap 32 (floor (max 0 (host-file-size file)) cur-sec-sz))))
               (declare (type u32 secs))
               (setq *cdisc-sd-end* (+ +cdisc-pregap+ file-base secs))))
           (setq in-hd 1 just-hd 1 base +cdisc-hd-lba+ file-base +cdisc-hd-lba+))
          ((and (>= llen 5) (bytes-ci= s "FILE "))
           (when (and (>= file 0) (= just-hd 0))
             (let ((secs (wrap 32 (floor (max 0 (host-file-size file)) cur-sec-sz))))
               (declare (type u32 secs))
               (setq base (+ file-base secs))))
           (setq just-hd 0 file-base base)
           (let* ((q (cdisc-skip-space (+ s 5) e))
                  (quoted (if (and (< q e) (= (mem-read 8 q) 34)) 1 0))
                  (nstart (if (= quoted 1) (+ q 1) q))
                  (nend nstart))
             (declare (type u32 q nstart nend) (type u8 quoted))
             (if (= quoted 1)
                 (loop while (and (< nend e) (/= (mem-read 8 nend) 34)) do
                   (setq nend (+ nend 1)))
                 (setq nend (cdisc-word-end nstart e)))
             (setq file (cdisc-open-rel dir dlen nstart (- nend nstart) path))
             (when (< file 0)
               (say 0 "cdisc: cannot open " (text nstart (- nend nstart)))
               (cdisc-close)
               (setq *stage-top* saved-top)
               (return-from cdisc-parse-cue fmt-e-io))))
          ((and (>= llen 6) (bytes-ci= s "TRACK "))
           (let* ((q (cdisc-skip-space (+ s 6) e))
                  (tr (min +cdisc-max-tracks+ (cdisc-number q e)))
                  (ty (cdisc-skip-space (cdisc-word-end q e) e))
                  (tlen (if (< ty e) (- e ty) 0))
                  (is-audio (if (and (>= tlen 5) (bytes-ci= ty "AUDIO")) 1 0))
                  (is-m1 (if (and (>= tlen 5) (bytes-ci= ty "MODE1")) 1 0))
                  (is-2048 (if (and (>= tlen 10)
                                    (or (bytes-ci= ty "MODE1/2048") (bytes-ci= ty "MODE2/2048"))) 1 0))
                  (is-2336 (if (and (>= tlen 10) (bytes-ci= ty "MODE2/2336")) 1 0)))
             (declare (type u32 q tr ty tlen) (type u8 is-audio is-m1 is-2048 is-2336))
             (setq track tr pending-pg 0)
             (when (>= tr 1)
               (setq cur-sec-sz (cond ((= is-2048 1) +cdisc-user-sector+)
                                      ((= is-2336 1) 2336)
                                      (t +cdisc-raw-sector+)))
               (when (and (= in-hd 1) (= *cdisc-hd-start* 0))
                 (setq *cdisc-hd-start* tr))
               (setf (aref *cdisc-tr-file* tr) file
                     (aref *cdisc-tr-file-fad* tr) (+ +cdisc-pregap+ file-base)
                     (aref *cdisc-tr-start* tr) (+ +cdisc-pregap+ file-base)
                     (aref *cdisc-tr-sec-size* tr) cur-sec-sz
                     (aref *cdisc-tr-sec-skip* tr) (cond ((= is-audio 1) 0)
                                                         ((= is-2048 1) 0)
                                                         ((= is-2336 1) 8)
                                                         ((= is-m1 1) 16)
                                                         (t 24))
                     (aref *cdisc-tr-type* tr) (cond ((= is-audio 1) +cdisc-tr-audio+)
                                                     ((= is-m1 1) +cdisc-tr-mode1+)
                                                     (t +cdisc-tr-mode2+))
                     (aref *cdisc-tr-cooked* tr) is-2048)
               (setq *cdisc-tracks* (max *cdisc-tracks* tr)))))
          ((and (>= llen 7) (bytes-ci= s "PREGAP "))
           (when (> track 0)
             (let* ((q (cdisc-skip-space (+ s 7) e))
                    (raw-pg (cdisc-msf q e))
                    ;; Track 1's standard 00:02:00 lead-in pregap is already implicit in +cdisc-pregap+;
                    ;; only any excess above 150 sectors shifts data and subsequent tracks.
                    (pg (if (= track 1)
                            (if (> raw-pg +cdisc-pregap+) (- raw-pg +cdisc-pregap+) 0)
                            raw-pg)))
               (declare (type u32 q raw-pg pg))
               (setq pending-pg (+ pending-pg pg)
                     file-base (+ file-base pg)
                     base file-base)
               (setf (aref *cdisc-tr-file-fad* track) (+ +cdisc-pregap+ file-base)))))
          ((and (>= llen 6) (bytes-ci= s "INDEX "))
           (let* ((q (cdisc-skip-space (+ s 6) e))
                  (n (cdisc-number q e))
                  (msf (cdisc-msf (cdisc-skip-space (cdisc-word-end q e) e) e))
                  (at (+ +cdisc-pregap+ file-base msf)))
             (declare (type u32 q n msf at))
             (when (> track 0)
               (when (> pending-pg 0)
                 (setf (aref *cdisc-tr-data-fad* track) at
                       (aref *cdisc-tr-index0* track) (- at pending-pg))
                 (setq pending-pg 0))
               (when (= n 1) (setf (aref *cdisc-tr-start* track) at))
               (when (and (= n 0) (= (aref *cdisc-tr-index0* track) 0))
                 (setf (aref *cdisc-tr-index0* track) at))))))
        (setq p (+ e 1))))
    (when (>= file 0)
      (let ((secs (wrap 32 (floor (max 0 (host-file-size file)) cur-sec-sz))))
        (declare (type u32 secs))
        (setq *cdisc-end* (+ +cdisc-pregap+ file-base secs))))
    (cdisc-finish-tracks)
    (setq *stage-top* saved-top)
    (if (= *cdisc-tracks* 0) fmt-e-format 0)))

(defun cdisc-parse-gdi (gdi len dir dlen)
  "Parse a Dreamcast .gdi track sheet of LEN bytes at GDI relative to DIR -> 0 or error."
  (declare (type u32 gdi len dir dlen))
  (let* ((saved-top *stage-top*)
         (path (stage-alloc 4096))
         (p gdi) (end (+ gdi len)) (first-line 1))
    (declare (type u32 saved-top path p end) (type u8 first-line))
    (when (= path 0)
      (setq *stage-top* saved-top)
      (return-from cdisc-parse-gdi fmt-e-io))
    (loop while (< p end) do
      (let* ((s (cdisc-skip-space p end))
             (e (cdisc-line-end s end)))
        (declare (type u32 s e))
        (when (< s e)
          (if (= first-line 1)
              (setq first-line 0)
              (let* ((tr (min +cdisc-max-tracks+ (cdisc-number s e)))
                     (q1 (cdisc-skip-space (cdisc-word-end s e) e))
                     (lba (cdisc-number q1 e))
                     (q2 (cdisc-skip-space (cdisc-word-end q1 e) e))
                     (ctrl (logand (cdisc-number q2 e) #xF))
                     (q3 (cdisc-skip-space (cdisc-word-end q2 e) e))
                     (secsz (cdisc-number q3 e))
                     (q4 (cdisc-skip-space (cdisc-word-end q3 e) e))
                     (quoted (if (and (< q4 e) (= (mem-read 8 q4) 34)) 1 0))
                     (nstart (if (= quoted 1) (+ q4 1) q4))
                     (nend nstart))
                (declare (type u32 tr q1 lba q2 ctrl q3 secsz q4 nstart nend) (type u8 quoted))
                (when (>= tr 1)
                  (if (= quoted 1)
                      (loop while (and (< nend e) (/= (mem-read 8 nend) 34)) do
                        (setq nend (+ nend 1)))
                      (setq nend (cdisc-word-end nstart e)))
                  (let ((h (cdisc-open-rel dir dlen nstart (- nend nstart) path)))
                    (declare (type s32 h))
                    (when (< h 0)
                      (say 0 "cdisc: cannot open " (text nstart (- nend nstart)))
                      (cdisc-close)
                      (setq *stage-top* saved-top)
                      (return-from cdisc-parse-gdi fmt-e-io))
                    (let* ((sz (if (= secsz 0) +cdisc-raw-sector+ secsz))
                           (secs (wrap 32 (floor (max 0 (host-file-size h)) sz)))
                           (fad (+ lba +cdisc-pregap+))
                           (cooked (if (= sz +cdisc-user-sector+) 1 0)))
                      (declare (type u32 sz secs fad) (type u8 cooked))
                      (when (and (>= lba +cdisc-hd-lba+) (= *cdisc-hd-start* 0))
                        (setq *cdisc-hd-start* tr))
                      (setf (aref *cdisc-tr-file* tr) h
                            (aref *cdisc-tr-start* tr) fad
                            (aref *cdisc-tr-index0* tr) fad
                            (aref *cdisc-tr-file-fad* tr) fad
                            (aref *cdisc-tr-data-fad* tr) fad
                            (aref *cdisc-tr-sec-size* tr) sz
                            (aref *cdisc-tr-sec-skip* tr) (if (and (= sz +cdisc-raw-sector+) (/= ctrl 0)) 16 0)
                            (aref *cdisc-tr-sectors* tr) secs
                            (aref *cdisc-tr-type* tr) (if (= ctrl 0) +cdisc-tr-audio+ +cdisc-tr-mode1+)
                            (aref *cdisc-tr-cooked* tr) cooked)
                      (setq *cdisc-tracks* (max *cdisc-tracks* tr))
                      (if (>= lba +cdisc-hd-lba+)
                          (setq *cdisc-end* (max *cdisc-end* (+ fad secs)))
                          (setq *cdisc-sd-end* (max *cdisc-sd-end* (+ fad secs))))))))))
        (setq p (+ e 1))))
    (setq *cdisc-end* (max *cdisc-end* *cdisc-sd-end*))
    (when (= *cdisc-hd-start* 0) (setq *cdisc-hd-start* 1))
    (setq *stage-top* saved-top)
    (if (= *cdisc-tracks* 0) fmt-e-format 0)))

(defun cdisc-open-chd (h)
  "Populate optical disc track table from MAME CHD open as host file H -> 0 or error."
  (declare (type s32 h))
  (let ((r (chd-open-handle h)))
    (declare (type s32 r))
    (unless (= r 0) (return-from cdisc-open-chd r)))
  (let ((ntr (chd-track-count)))
    (declare (type u32 ntr))
    (if (> ntr 0)
        (progn
          (setq *cdisc-tracks* ntr *cdisc-end* *chd-total-frames*)
          (loop for tr from 1 to ntr do
            (let* ((ct (chd-track-type tr))
                   (frames (chd-track-frames tr))
                   (in-file (chd-track-pg-in-file tr))
                   (idx0 (chd-track-lba-index0 tr))
                   (idx1 (chd-track-lba-start tr))
                   (file-fad (if (= in-file 1) idx0 idx1))
                   (is-audio (if (= ct +chd-tr-audio+) 1 0))
                   (is-m1 (if (or (= ct +chd-tr-mode1-raw+) (= ct +chd-tr-mode1+)) 1 0))
                   (cooked (if (or (= ct +chd-tr-mode1+) (= ct +chd-tr-mode2-form1+)) 1 0))
                   (skip (cond ((= is-audio 1) 0)
                               ((= cooked 1) 0)
                               ((= is-m1 1) 16)
                               (t 24))))
              (declare (type u8 ct in-file is-audio is-m1 cooked)
                       (type u32 frames idx0 idx1 file-fad skip))
              (when (and (= *chd-is-gdrom* 1) (>= idx1 +cdisc-hd-fad+) (= *cdisc-hd-start* 0))
                (setq *cdisc-hd-start* tr))
              (when (and (= *chd-is-gdrom* 1) (>= idx1 +cdisc-hd-fad+) (< idx0 +cdisc-hd-fad+))
                (setq idx0 idx1))
              (setf (aref *cdisc-tr-file* tr) h
                    (aref *cdisc-tr-index0* tr) idx0
                    (aref *cdisc-tr-start* tr) idx1
                    (aref *cdisc-tr-file-fad* tr) file-fad
                    (aref *cdisc-tr-data-fad* tr) file-fad
                    (aref *cdisc-tr-sec-size* tr) (if (= cooked 1) +cdisc-user-sector+ +cdisc-raw-sector+)
                    (aref *cdisc-tr-sec-skip* tr) skip
                    (aref *cdisc-tr-sectors* tr) frames
                    (aref *cdisc-tr-chd-frame* tr) (chd-track-chd-frame tr)
                    (aref *cdisc-tr-type* tr) (cond ((= is-audio 1) +cdisc-tr-audio+)
                                                    ((= is-m1 1) +cdisc-tr-mode1+)
                                                    (t +cdisc-tr-mode2+))
                    (aref *cdisc-tr-cooked* tr) cooked)
              (if (and (= *chd-is-gdrom* 1) (>= idx1 +cdisc-hd-fad+))
                  (setq *cdisc-end* (max *cdisc-end* (+ file-fad frames)))
                  (setq *cdisc-sd-end* (max *cdisc-sd-end* (+ file-fad frames)))))))
        ;; Single-track raw/ISO CHD without CD track metadata
        (let* ((cooked (if (= *chd-unitbytes* +cdisc-user-sector+) 1 0))
               (secs (wrap 32 (floor *chd-logicalbytes* (max 1 *chd-unitbytes*))))
               (def-type *cdisc-default-type*))
          (declare (type u8 cooked def-type) (type u32 secs))
          (setq *cdisc-tracks* 1
                *cdisc-end* (+ +cdisc-pregap+ secs)
                *cdisc-sd-end* (+ +cdisc-pregap+ secs))
          (setf (aref *cdisc-tr-file* 1) h
                (aref *cdisc-tr-index0* 1) +cdisc-pregap+
                (aref *cdisc-tr-start* 1) +cdisc-pregap+
                (aref *cdisc-tr-file-fad* 1) +cdisc-pregap+
                (aref *cdisc-tr-data-fad* 1) +cdisc-pregap+
                (aref *cdisc-tr-sec-size* 1) (if (= cooked 1) +cdisc-user-sector+ +cdisc-raw-sector+)
                (aref *cdisc-tr-sec-skip* 1) (if (= cooked 1) 0 (if (= def-type +cdisc-tr-mode2+) 24 16))
                (aref *cdisc-tr-sectors* 1) secs
                (aref *cdisc-tr-chd-frame* 1) 0
                (aref *cdisc-tr-type* 1) def-type
                (aref *cdisc-tr-cooked* 1) cooked))))
  (when (= *cdisc-hd-start* 0) (setq *cdisc-hd-start* 1))
  (setq *cdisc-chd* 1)
  0)

(defun cdisc-open-single (h)
  "Open a single-track .iso (2048 B/sector) or raw .bin (2352 B/sector, Mode 1 or Mode 2)."
  (declare (type s32 h))
  (let ((size (max 0 (host-file-size h)))
        (buf *cdisc-sec-buf*)
        (cooked 0)
        (tr-type +cdisc-tr-mode1+)
        (skip 16))
    (declare (type s64 size) (type u32 buf skip) (type u8 cooked tr-type))
    ;; Probe sector 16 for ISO 9660 PVD signature "\1CD001"
    (guest-zero buf 32)
    (host-file-read h (* 16 +cdisc-user-sector+) buf 8)
    (if (and (= (mem-read 8 buf) 1) (bytes= (+ buf 1) "CD001"))
        (setq cooked 1 tr-type *cdisc-default-type* skip 0)
        (progn
          ;; Raw 2352-byte sector: inspect sector 0 mode byte (offset 15) and sector 16 PVD
          (guest-zero buf 32)
          (host-file-read h (* 16 +cdisc-raw-sector+) buf 32)
          (cond ((and (= (mem-read 8 (+ buf 16)) 1) (bytes= (+ buf 17) "CD001"))
                 (setq tr-type +cdisc-tr-mode1+ skip 16))
                ((and (= (mem-read 8 (+ buf 24)) 1) (bytes= (+ buf 25) "CD001"))
                 (setq tr-type +cdisc-tr-mode2+ skip 24))
                (t
                 (guest-zero buf 16)
                 (host-file-read h 0 buf 16)
                 (let ((m (mem-read 8 (+ buf 15))))
                   (declare (type u8 m))
                   (cond ((= m 2) (setq tr-type +cdisc-tr-mode2+ skip 24))
                         ((= m 1) (setq tr-type +cdisc-tr-mode1+ skip 16))
                         (t (setq tr-type *cdisc-default-type*
                                  skip (if (= *cdisc-default-type* +cdisc-tr-mode2+) 24 16)))))))))
    (let* ((secsz (if (= cooked 1) +cdisc-user-sector+ +cdisc-raw-sector+))
           (secs (wrap 32 (floor size secsz))))
      (declare (type u32 secsz secs))
      (setq *cdisc-tracks* 1
            *cdisc-hd-start* 1
            *cdisc-end* (+ +cdisc-pregap+ secs)
            *cdisc-sd-end* (+ +cdisc-pregap+ secs))
      (setf (aref *cdisc-tr-file* 1) h
            (aref *cdisc-tr-index0* 1) +cdisc-pregap+
            (aref *cdisc-tr-start* 1) +cdisc-pregap+
            (aref *cdisc-tr-file-fad* 1) +cdisc-pregap+
            (aref *cdisc-tr-data-fad* 1) +cdisc-pregap+
            (aref *cdisc-tr-sec-size* 1) secsz
            (aref *cdisc-tr-sec-skip* 1) skip
            (aref *cdisc-tr-sectors* 1) secs
            (aref *cdisc-tr-type* 1) tr-type
            (aref *cdisc-tr-cooked* 1) cooked)))
  0)

(defun cdisc-open-path (name len)
  "Open a .chd, .cue, .gdi, raw .bin or .iso disc image named by LEN guest bytes at NAME -> 0 or error."
  (declare (type u32 name len))
  (cdisc-close)
  (when (or (= *cdisc-sec-buf* 0) (> (+ *cdisc-sec-buf* +cdisc-raw-sector+) *stage-top*))
    (setq *cdisc-sec-buf* (stage-alloc +cdisc-raw-sector+))
    (when (= *cdisc-sec-buf* 0) (return-from cdisc-open-path fmt-e-io)))
  (let ((h (host-file-open name len)))
    (declare (type s32 h))
    (when (< h 0)
      (say 0 "cdisc: cannot open " (text name len))
      (return-from cdisc-open-path fmt-e-io))
    (let ((r 0))
      (declare (type s32 r))
      (cond
        ((chd-probe-handle h)
         (setq r (cdisc-open-chd h))
         (when (/= r 0) (host-file-close h)))
        ((and (> len 4) (or (path-has-suffix name len ".cue")
                            (path-has-suffix name len ".gdi")))
         (let* ((saved-top *stage-top*)
                (fsize (min 65536 (max 0 (host-file-size h))))
                (txt (stage-alloc (+ (wrap 32 fsize) 1)))
                (dlen (- (path-name-start name len) name)))
           (declare (type s64 fsize) (type u32 saved-top txt dlen))
           (if (= txt 0)
               (progn (host-file-close h) (setq r fmt-e-io))
               (let ((got (host-file-read h 0 txt (wrap 32 fsize))))
                 (declare (type s32 got))
                 (host-file-close h)
                 (if (< got 0)
                     (setq r fmt-e-io)
                     (progn
                       (mem-write 8 (+ txt (wrap 32 got)) 0)
                       (setq r (if (path-has-suffix name len ".cue")
                                   (cdisc-parse-cue txt (wrap 32 got) name dlen)
                                   (cdisc-parse-gdi txt (wrap 32 got) name dlen)))))))
           (setq *stage-top* saved-top)))
        (t
         (setq r (cdisc-open-single h))))
      (when (= r 0)
        (setq *cdisc-open* 1))
      r)))

(defun cdisc-open-arg (path-arg)
  "Open a disc image from CLI argument PATH-ARG -> 0 or error."
  (declare (type u32 path-arg))
  (let* ((saved-top *stage-top*)
         (name (stage-alloc 4096)))
    (declare (type u32 saved-top name))
    (when (= name 0)
      (setq *stage-top* saved-top)
      (return-from cdisc-open-arg fmt-e-io))
    (let ((len (host-arg path-arg name 4000)))
      (declare (type s32 len))
      (when (<= len 0)
        (setq *stage-top* saved-top)
        (return-from cdisc-open-arg fmt-e-io))
      ;; Do not rewind *stage-top* across CDISC-OPEN-PATH: CHD/sector buffers are
      ;; persistently allocated on the staging arena during open.
      (let ((r (cdisc-open-path name (wrap 32 len))))
        (declare (type s32 r))
        (when (/= r 0)
          (when (>= *cdisc-sec-buf* saved-top) (setq *cdisc-sec-buf* 0))
          (setq *stage-top* saved-top))
        r))))

(defun cdisc-arg-p (path-arg)
  "Return 1 if CLI argument PATH-ARG ends with .chd, .cue, .gdi or .iso, else 0."
  (declare (type u32 path-arg))
  (let* ((saved-top *stage-top*)
         (name (stage-alloc 4096)))
    (declare (type u32 saved-top name))
    (when (= name 0)
      (setq *stage-top* saved-top)
      (return-from cdisc-arg-p 0))
    (let* ((len (host-arg path-arg name 4000))
           (ok (if (and (> len 4)
                        (let ((u (wrap 32 len)))
                          (declare (type u32 u))
                          (or (path-has-suffix name u ".chd")
                              (path-has-suffix name u ".cue")
                              (path-has-suffix name u ".gdi")
                              (path-has-suffix name u ".iso"))))
                   1 0)))
      (declare (type s32 len) (type u8 ok))
      (setq *stage-top* saved-top)
      ok)))

;;; ---- Sector reads (raw 2352, user 2048, CD-DA audio 2352) --------------------------------

(defun cdisc-track-of (fad)
  "Return the track number (1..99) covering FAD (including pregap), or 0."
  (declare (type u32 fad))
  (when (or (= *cdisc-open* 0) (>= fad *cdisc-end*))
    (return-from cdisc-track-of 0))
  (let ((n 0))
    (declare (type u32 n))
    (loop for i from 1 to *cdisc-tracks* do
      (when (and (>= (aref *cdisc-tr-file* i) 0)
                 (>= fad (aref *cdisc-tr-index0* i)))
        (setq n i)))
    (when (and (> n 0) (> *cdisc-hd-start* 1)
               (< n *cdisc-hd-start*) (>= fad *cdisc-sd-end*))
      (return-from cdisc-track-of 0))
    (when (and (> n 0) (>= fad (cdisc-track-end n)))
      (return-from cdisc-track-of 0))
    n))

(defun cdisc-make-raw-header (fad dst-ea mode)
  "Write 12-byte ECMA-130 sync, 4-byte BCD MSF+MODE header and Mode 2 Form 1 subheader at DST-EA."
  (declare (type u32 fad dst-ea) (type u8 mode))
  (guest-zero dst-ea 24)
  (dotimes (k 10) (mem-write 8 (+ dst-ea 1 k) #xFF))
  (mem-write 8 (+ dst-ea 12) (cdisc-bcd (cdisc-fad-min fad)))
  (mem-write 8 (+ dst-ea 13) (cdisc-bcd (cdisc-fad-sec fad)))
  (mem-write 8 (+ dst-ea 14) (cdisc-bcd (cdisc-fad-frame fad)))
  (mem-write 8 (+ dst-ea 15) mode)
  (when (= mode 2)
    (mem-write 8 (+ dst-ea 18) 8)
    (mem-write 8 (+ dst-ea 22) 8))
  nil)

(defun cdisc-swap-cdda (ea)
  "Swap 1176 big-endian 16-bit PCM samples in a 2352-byte CD-DA sector at EA to little-endian."
  (declare (type u32 ea))
  (dotimes (k 1176)
    (let* ((p (+ ea (* k 2)))
           (hi (mem-read 8 p))
           (lo (mem-read 8 (+ p 1))))
      (declare (type u32 p) (type u8 hi lo))
      (mem-write 8 p lo)
      (mem-write 8 (+ p 1) hi)))
  nil)

(defun cdisc-read-raw (fad dst-ea)
  "Read 2352 raw bytes at FAD into DST-EA -> track number (1..99), or 0 when absent."
  (declare (type u32 fad dst-ea))
  (let ((tr (cdisc-track-of fad)))
    (declare (type u32 tr))
    (when (= tr 0)
      (guest-zero dst-ea +cdisc-raw-sector+)
      (return-from cdisc-read-raw 0))
    (let ((file-fad (aref *cdisc-tr-file-fad* tr))
          (data-fad (aref *cdisc-tr-data-fad* tr))
          (tr-type (aref *cdisc-tr-type* tr))
          (cooked (aref *cdisc-tr-cooked* tr)))
      (declare (type u32 file-fad data-fad) (type u8 tr-type cooked))
      (when (< fad data-fad)
        ;; Unbacked silent pregap (e.g. PREGAP directive or CHD pregap not in file)
        (guest-zero dst-ea +cdisc-raw-sector+)
        (when (/= tr-type +cdisc-tr-audio+)
          (cdisc-make-raw-header fad dst-ea (if (= tr-type +cdisc-tr-mode1+) 1 2)))
        (return-from cdisc-read-raw tr))
      (let ((rel (- fad file-fad)))
        (declare (type u32 rel))
        (cond
          ((= *cdisc-chd* 1)
           (let ((frame (+ (aref *cdisc-tr-chd-frame* tr) rel)))
             (declare (type u32 frame))
             (if (= cooked 1)
                 (let ((mode (if (= tr-type +cdisc-tr-mode1+) 1 2))
                       (skip (if (= tr-type +cdisc-tr-mode1+) 16 24)))
                   (declare (type u8 mode) (type u32 skip))
                   (guest-zero dst-ea +cdisc-raw-sector+)
                   (cdisc-make-raw-header fad dst-ea mode)
                   (when (< (chd-read-bytes (* (the u64 frame) *chd-unitbytes*) (+ dst-ea skip) +cdisc-user-sector+) 0)
                     (guest-zero (+ dst-ea skip) +cdisc-user-sector+)))
                 (progn
                   (when (< (chd-read-cd-frame frame dst-ea) 0)
                     (guest-zero dst-ea +cdisc-raw-sector+))
                   (when (= tr-type +cdisc-tr-audio+)
                     (cdisc-swap-cdda dst-ea))))))
          ((= cooked 1)
           (let ((h (aref *cdisc-tr-file* tr))
                 (mode (if (= tr-type +cdisc-tr-mode1+) 1 2))
                 (skip (if (= tr-type +cdisc-tr-mode1+) 16 24)))
             (declare (type s32 h) (type u8 mode) (type u32 skip))
             (guest-zero dst-ea +cdisc-raw-sector+)
             (cdisc-make-raw-header fad dst-ea mode)
             (let ((got (host-file-read h (* (the u64 rel) +cdisc-user-sector+) (+ dst-ea skip) +cdisc-user-sector+)))
               (declare (type s32 got))
               (when (< got +cdisc-user-sector+)
                 (let ((n (if (< got 0) 0 (wrap 32 got))))
                   (declare (type u32 n))
                   (guest-zero (+ dst-ea skip n) (- +cdisc-user-sector+ n)))))))
          (t
           (let* ((h (aref *cdisc-tr-file* tr))
                  (secsz (aref *cdisc-tr-sec-size* tr))
                  (dst (if (= secsz 2336) (+ dst-ea 16) dst-ea))
                  (want (if (= secsz 2336) 2336 +cdisc-raw-sector+)))
             (declare (type s32 h) (type u32 secsz dst want))
             (when (= secsz 2336)
               (cdisc-make-raw-header fad dst-ea 2))
             (let ((got (host-file-read h (* (the u64 rel) secsz) dst want)))
               (declare (type s32 got))
               (when (< got want)
                 (let ((n (if (< got 0) 0 (wrap 32 got))))
                   (declare (type u32 n))
                   (guest-zero (+ dst n) (- want n)))))))))
      tr)))

(defun cdisc-read-user (fad dst-ea)
  "Read 2048 user data bytes at FAD into DST-EA -> track number (1..99), or 0 when absent."
  (declare (type u32 fad dst-ea))
  (let ((tr (cdisc-track-of fad)))
    (declare (type u32 tr))
    (when (= tr 0)
      (guest-zero dst-ea +cdisc-user-sector+)
      (return-from cdisc-read-user 0))
    (let ((file-fad (aref *cdisc-tr-file-fad* tr))
          (data-fad (aref *cdisc-tr-data-fad* tr))
          (cooked (aref *cdisc-tr-cooked* tr))
          (skip (aref *cdisc-tr-sec-skip* tr)))
      (declare (type u32 file-fad data-fad skip) (type u8 cooked))
      (when (< fad data-fad)
        (guest-zero dst-ea +cdisc-user-sector+)
        (return-from cdisc-read-user tr))
      (let ((rel (- fad file-fad)))
        (declare (type u32 rel))
        (cond
          ((= *cdisc-chd* 1)
           (let ((frame (+ (aref *cdisc-tr-chd-frame* tr) rel)))
             (declare (type u32 frame))
             (if (= cooked 1)
                 (when (< (chd-read-bytes (* (the u64 frame) *chd-unitbytes*) dst-ea +cdisc-user-sector+) 0)
                   (guest-zero dst-ea +cdisc-user-sector+))
                 (if (< (chd-read-cd-frame frame *cdisc-sec-buf*) 0)
                     (guest-zero dst-ea +cdisc-user-sector+)
                     (guest-move dst-ea (+ *cdisc-sec-buf* skip) +cdisc-user-sector+)))))
          (t
           (let* ((h (aref *cdisc-tr-file* tr))
                  (off (+ (* (the u64 rel) (aref *cdisc-tr-sec-size* tr)) skip))
                  (got (host-file-read h off dst-ea +cdisc-user-sector+)))
             (declare (type s32 h got) (type u64 off))
             (when (< got +cdisc-user-sector+)
               (let ((n (if (< got 0) 0 (wrap 32 got))))
                 (declare (type u32 n))
                 (guest-zero (+ dst-ea n) (- +cdisc-user-sector+ n))))))))
      tr)))

(defun cdisc-read-audio (fad dst-ea)
  "Read 2352 bytes of little-endian 44.1 kHz stereo PCM CD-DA at FAD into DST-EA -> track or 0."
  (declare (type u32 fad dst-ea))
  (let ((tr (cdisc-track-of fad)))
    (declare (type u32 tr))
    (when (or (= tr 0) (/= (aref *cdisc-tr-type* tr) +cdisc-tr-audio+))
      (guest-zero dst-ea +cdisc-raw-sector+)
      (return-from cdisc-read-audio 0))
    (cdisc-read-raw fad dst-ea)))
