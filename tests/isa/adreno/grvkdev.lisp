;;;; grvkdev.lisp - tests/grv/kernels.lisp's kernels through grvadreno.lisp on a device: KGSL alone, each word checked against Lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Not a ctest (no device here): built as computerun is (src/isa/adreno/README.md, "grv on the Adreno") and run on
;;;; the phone. grvk.lisp's run on the guest Adreno, with the dispatch of src/isa/adreno/compute.lisp in its place:
;;;; the data buffer (bo 3, 64 KiB) every binding's (four descriptors in bo 2), the parameter block's offset and
;;;; words the constants c[0] to c[7], the program in bo 1. "grvkdev: PASS" when every kernel's every word is
;;;; Lisp's; kernel 3 (images) is refused by the back end, said, and counts for nothing. Then the float kernels,
;;;; each a line of fkref.lisp's (grvfk.lisp prints the same on the guest) and every lane the flushed meaning.

(in-package :present)


(defvar *gkd* (isa.adreno::make-kmd))
(declaim (type isa.adreno::kmd *gkd*))
(declaim (type (simple-array (unsigned-byte 32) (64)) *gkd-consts*))
(defvar *gkd-consts* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))

(defun gkd-kernel (kernel)
  (declare (type u32 kernel))
  (cond ((= kernel 1) (grvk-build1)) ((= kernel 2) (grvk-build2)) ((= kernel 3) (grvk-build3))
        ((= kernel 4) (grvk-build4)) (t (grvk-build5)))
  (isel::grvadreno-compile))

(defun gkd-launch (k ninstr groups)
  "the program in *AD-CODE* (NINSTR words, then the nops the prefetch reads) over GROUPS work groups of 64, the
   constants *GKD-CONSTS*' first 8 -> 1 when it ran to its end"
  (declare (type isa.adreno::kmd k) (type u32 ninstr groups))
  (let ((pm (aref (isa.adreno::kmd-map k) 1)))
    (declare (type u32 pm))
    (dotimes (i ninstr)
      (isa.adreno::host-adreno-map-write32 pm (* 8 i) (ldb (byte 32 0) (aref isel::*ad-code* i)))
      (isa.adreno::host-adreno-map-write32 pm (+ (* 8 i) 4) (ldb (byte 32 32) (aref isel::*ad-code* i))))
    ;; the prefetch reads past the end: nops
    (dotimes (i 64)
      (isa.adreno::host-adreno-map-write32 pm (* 8 (+ ninstr i)) 0)
      (isa.adreno::host-adreno-map-write32 pm (+ (* 8 (+ ninstr i)) 4) 0))
    (let* ((scratch (+ (aref (isa.adreno::kmd-iova k) 0) 16380)) (at (adreno-present-init k scratch))
           (end (if (= at 0) 0
                    (adreno-compute-dispatch k at scratch (aref (isa.adreno::kmd-iova k) 1) (+ ninstr 64)
                                             (aref (isa.adreno::kmd-iova k) 2) groups isel::*ad-footprint*
                                             (max 2 (+ isel::*ad-stack* 1)) *gkd-consts* 8))))
      (declare (type u32 at end))
      (if (and (/= end 0) (= (isa.adreno::kmd-submit k 0 end) 1) (= (isa.adreno::kmd-wait k 2000) 1)) 1 0))))

(defun gkd-step (k kernel n d-div in out out2)
  "KERNEL over N lanes on the device -> 1 when every word is Lisp's and the words after them untouched, 2 when the
   back end refused it (images)"
  (declare (type isa.adreno::kmd k) (type u32 kernel n d-div in out out2))
  (let* ((m (aref (isa.adreno::kmd-map k) 3)) (last 1000) (key #x00C0FFEE) (bad 0) (ninstr (gkd-kernel kernel)))
    (declare (type u32 m last key bad ninstr))
    (when (= ninstr 0)
      (host-write-string "grvkdev: kernel ") (host-write-udec kernel) (host-write-string " was not lowered, why ")
      (host-write-udec isel::*grvadreno-why*) (host-newline)
      (return-from gkd-step (if (= isel::*grvadreno-why* 5) 2 0)))
    (dotimes (i #x4000) (isa.adreno::host-adreno-map-write32 m (* 4 i) 0))
    (dotimes (i (if (>= kernel 4) (max n (+ last 1)) (+ last 1))) (isa.adreno::host-adreno-map-write32 m (+ in (* 4 i)) (grvk-src i)))
    (flet ((blk (j v) (declare (type u32 j v)) (isa.adreno::host-adreno-map-write32 m (+ +grvk-block+ (* 4 j)) v)))
      (blk 0 n) (blk 1 in) (blk 2 out) (blk 3 d-div) (blk 4 last) (blk 5 out2) (blk 6 0) (blk 7 key))
    (dotimes (j 64) (setf (aref *gkd-consts* j) 0))
    (setf (aref *gkd-consts* 0) +grvk-block+ (aref *gkd-consts* 1) n (aref *gkd-consts* 2) in (aref *gkd-consts* 3) out
          (aref *gkd-consts* 4) d-div (aref *gkd-consts* 5) last (aref *gkd-consts* 6) out2)
    (when (= (gkd-launch k ninstr (floor (+ n 63) 64)) 0)
      (host-write-string "grvkdev: kernel ") (host-write-udec kernel) (host-write-string " did not run") (host-newline)
      (return-from gkd-step 0))
    (dotimes (w (+ n 16))
      (let ((got (isa.adreno::host-adreno-map-read32 m (+ out (* 4 w))))
            (want (if (< w n) (grvk-want kernel w d-div last key) 0))
            (got2 (isa.adreno::host-adreno-map-read32 m (+ out2 (* 4 w))))
            (want2 (if (< w n) (cond ((= kernel 2) (grvk-want 3 w d-div last key))
                                     ((= kernel 5) (grvk-want 6 w d-div last key))
                                     (t 0))
                       0)))
        (declare (type u32 got want got2 want2))
        (unless (and (= got want) (= got2 want2))
          (when (< bad 8)
            (host-write-string "grvkdev: lane ") (host-write-udec w) (host-write-string " ")
            (host-write-hex got 8) (host-write-string " ") (host-write-hex got2 8)
            (host-write-string ", Lisp's ") (host-write-hex want 8) (host-write-string " ") (host-write-hex want2 8)
            (host-newline))
          (setq bad (+ bad 1)))))
    (when (= kernel 5)
      (let ((c (isa.adreno::host-adreno-map-read32 m d-div)) (want (wrap 32 (floor (* n (+ n 1)) 2))))
        (declare (type u32 c want))
        (unless (= c want)
          (host-write-string "grvkdev: the shared word ") (host-write-hex c 8) (host-write-string ", Lisp's ")
          (host-write-hex want 8) (host-newline)
          (setq bad (+ bad 1)))))
    (host-write-string "grvkdev: kernel ") (host-write-udec kernel) (host-write-string " over ") (host-write-udec n)
    (host-write-string " lanes, ") (host-write-udec ninstr) (host-write-string " instructions: ")
    (host-write-udec bad) (host-write-string " words unlike Lisp's") (host-newline)
    (if (= bad 0) 1 0)))

(defun gkd-float (k fk)
  "float kernel FK over fkref.lisp's lanes on the device: A at 1000h, B 2000h, C 3000h, the words at 4000h -> 1 when
   every lane is the flushed meaning and the 16 words after them untouched"
  (declare (type isa.adreno::kmd k) (type u32 fk))
  (let ((m (aref (isa.adreno::kmd-map k) 3)) (ninstr (progn (grvk-build-float fk) (isel::grvadreno-compile))) (bad 0))
    (declare (type u32 m ninstr bad))
    (when (= ninstr 0)
      (grvk-fsay fk) (host-write-string ": refused, why ") (host-write-udec isel::*grvadreno-why*) (host-newline)
      (return-from gkd-float 0))
    (dotimes (i #x4000) (isa.adreno::host-adreno-map-write32 m (* 4 i) 0))
    (dotimes (w +grvk-flanes+)
      (isa.adreno::host-adreno-map-write32 m (+ #x1000 (* 4 w)) (aref *grvk-fops* (* 3 w)))
      (isa.adreno::host-adreno-map-write32 m (+ #x2000 (* 4 w)) (aref *grvk-fops* (+ (* 3 w) 1)))
      (isa.adreno::host-adreno-map-write32 m (+ #x3000 (* 4 w)) (aref *grvk-fops* (+ (* 3 w) 2))))
    (flet ((blk (j v) (declare (type u32 j v)) (isa.adreno::host-adreno-map-write32 m (+ +grvk-block+ (* 4 j)) v)))
      (blk 0 +grvk-flanes+) (blk 1 #x1000) (blk 2 #x2000) (blk 3 #x3000) (blk 4 #x4000))
    (dotimes (j 64) (setf (aref *gkd-consts* j) 0))
    (setf (aref *gkd-consts* 0) +grvk-block+ (aref *gkd-consts* 1) +grvk-flanes+ (aref *gkd-consts* 2) #x1000
          (aref *gkd-consts* 3) #x2000 (aref *gkd-consts* 4) #x3000 (aref *gkd-consts* 5) #x4000)
    (when (= (gkd-launch k ninstr (floor (+ +grvk-flanes+ 63) 64)) 0)
      (grvk-fsay fk) (host-write-string ": did not run") (host-newline)
      (return-from gkd-float 0))
    (dotimes (w +grvk-flanes+) (setf (aref *afk-got* w) (isa.adreno::host-adreno-map-read32 m (+ #x4000 (* 4 w)))))
    (dotimes (w 16)
      (unless (= (isa.adreno::host-adreno-map-read32 m (+ #x4000 (* 4 (+ +grvk-flanes+ w)))) 0) (setq bad (+ bad 1))))
    (when (/= bad 0)
      (grvk-fsay fk) (host-write-string ": ") (host-write-udec bad) (host-write-string " words written past the lanes")
      (host-newline))
    (if (and (= (afk-line fk) 1) (= bad 0)) 1 0)))

(define-entry main "main" ()
  (let ((k *gkd*) (fails 0))
    (declare (type u32 fails))
    (when (and (= (isa.adreno::kmd-open-kgsl k) 1) (= (isa.adreno::kmd-check-chip k) 1) (= (isa.adreno::kmd-context k) 1)
               (= (isa.adreno::kmd-alloc k 16384) 0) (= (isa.adreno::kmd-alloc k 65536) 1) (= (isa.adreno::kmd-alloc k 4096) 2)
               (= (isa.adreno::kmd-alloc k 65536) 3))
      ;; four bindings, all the data buffer
      (dotimes (b 4) (adreno-buffer-descriptor (aref (isa.adreno::kmd-map k) 2) (* 64 b) (aref (isa.adreno::kmd-iova k) 3) 65536))
      ;; each run 1 (Lisp's words), 2 (refused: images) or 0
      (flet ((run (kernel n d)
               (declare (type u32 kernel n d))
               (if (= (gkd-step k kernel n d #x1000 #x4000 #x8000) 0) 1 0)))
        (setq fails (+ (run 1 37 5) (run 1 200 7) (run 2 37 3) (run 2 150 4) (run 3 207 23) (run 4 37 1)
                       (run 5 37 #xC000) (run 5 130 #xC000)))
        (grvk-fops)
        (dotimes (fk +grvk-fkinds+) (when (= (gkd-float k fk) 0) (setq fails (+ fails 1)))))
      (host-write-string (if (= fails 0) "grvkdev: PASS" "grvkdev: FAIL"))
      (host-newline))))

#-ctil (main)
