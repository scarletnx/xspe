;;;; gsmirror.lisp - host to local transfers the device takes are stored there alone, and come back when read
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; Under --gs gpu (src/sys/ps2/show.lisp) a host to local transfer the device takes (GSVK-XFER-BEGIN 0) is not
;; stored by the reference (src/isa/gs/xfer.lisp: the hook sets the machine's XFER-THERE, GS-HWREG then only
;; counts the pixels), and its pages (GSVK-XFER-PAGES) are marked newer on the device; a read of them by the
;; reference (GS-READING) brings them back first. The hooks here do as show.lisp's do for the machine *G*; a
;; second machine *R* gets the same register writes and stores every transfer itself (the reference). Local
;; memory starts random on both, uploaded to the device; then:
;;   A. 60 transfers of random rectangles in the 13 formats, one page each, their words cut into chunks every
;;      5 words: *G*'s memory is left as it was (no word written), each one ends where *R*'s does;
;;   B. a local to host transfer of A's last rectangle: one read back, its words those *R* reads;
;;   C. a transfer of a whole page, half its words sent, all pages read back, then the rest: the pages it writes
;;      are newer on the device again, and come back at the end;
;;   D. all pages read back (as a save state does): *G*'s memory, the device's and *R*'s the same, word for word.
;; Lowered with the unix and vulkan resolutes and run on the real device (gpu.cmake); prints SKIP without one or
;; without shaderInt64 and shaderFloat64.

(defpackage :present-gsmirror-test
  (:use :cl :core :isa.gs :present :gsvk))

(in-package :present-gsmirror-test)

(declaim (type gsm *g* *r*) (type u32 *seed* *pulls* *ref*) (type (simple-array (unsigned-byte 32) (1048576)) *before*)
         (type (simple-array (unsigned-byte 8) (512)) *newer* *older* *want*))
(defvar *g* (make-gsm))
(defvar *r* (make-gsm))
(defparameter *seed* #x3C6EF372)
(defparameter *pulls* 0)
(defparameter *ref* 0)  ; 1 while *R* is written: the hooks then do nothing
(defvar *before* (make-array 1048576 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *newer* (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *older* (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *want* (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0))

(defun rnd (n)
  (declare (type u32 n))
  (setq *seed* (wrap 32 (+ (* *seed* 1664525) 1013904223)))
  (if (= n 0) 0 (mod (ash *seed* -8) n)))

(defun rnd32 () (logior (ash (rnd 65536) 16) (rnd 65536)))

;;; ---- the hooks: show.lisp's --gs gpu for *G*; *R* stores everything itself ------------------------------

(defun sync ()
  (let ((p 0))
    (declare (type u32 p))
    (loop while (< p 512) do
      (if (= (aref *newer* p) 0)
          (setq p (+ p 1))
          (let ((q p))
            (declare (type u32 q))
            (loop while (and (< q 512) (= (aref *newer* q) 1)) do (setf (aref *newer* q) 0) (setq q (+ q 1)))
            (gsvk-upload-pages *g* p (- q p))
            (setq p q)))))
  nil)

(defun pull ()
  "the pages *WANT* marks that are newer on the device into *G*'s memory (show.lisp's GS-PULL)"
  (let ((lo 512) (hi 0))
    (declare (type u32 lo hi))
    (dotimes (p 512)
      (when (and (= (aref *want* p) 1) (= (aref *older* p) 1))
        (setq lo (min lo p) hi (max hi p))))
    (when (<= lo hi)
      (setq *pulls* (+ *pulls* 1))
      (gsvk-read lo (+ 1 (- hi lo)))
      (let ((m (gsm-mem *g*)))
        (loop for p from lo to hi do
          (when (and (= (aref *want* p) 1) (= (aref *older* p) 1))
            (dotimes (i 2048) (setf (aref m (+ (* p 2048) i)) (gsvk-word (+ (* (- p lo) 2048) i))))
            (setf (aref *older* p) 0))))
      (when (and (= (gsm-xfer-there *g*) 1) (= (gsm-xfer-dir *g*) 0))
        (gsvk-xfer-pages *older* 1))))
  nil)

(defun pull-all ()
  (dotimes (p 512) (setf (aref *want* p) 1))
  (pull))

(defun gs-written (g bp bw psm x0 y0 x1 y1)
  (declare (type gsm g) (type u32 bp bw x0 y0 x1 y1) (type u8 psm))
  (when (= *ref* 0)
    (gsvk-pages-of *newer* bp bw psm x0 y0 x1 y1 1))
  nil)

(defun gs-reading (g bp bw psm x0 y0 x1 y1)
  (declare (type gsm g) (type u32 bp bw x0 y0 x1 y1) (type u8 psm))
  (when (= *ref* 0)
    (dotimes (p 512) (setf (aref *want* p) 0))
    (gsvk-pages-of *want* bp bw psm x0 y0 x1 y1 1)
    (pull))
  nil)

(defun gs-transfer-begun (g)
  (declare (type gsm g))
  (when (= *ref* 0)
    (sync)
    (let ((bb (aref (gsm-reg g) #x50)) (pos (aref (gsm-reg g) #x51)) (reg (aref (gsm-reg g) #x52)))
      (if (= (gsvk-xfer-begin bb pos reg) 0)
          (when (gsvk-xfer-active-p)
            (setf (gsm-xfer-there g) 1)
            (gsvk-xfer-pages *older* 1))
          (progn
            (pull-all)
            (gs-written g (gsf bb 32 14) (gsf bb 48 6) (gsf bb 56 6) 0 0 2047 2047)))))
  nil)

(defun gs-transfer-word (g value)
  (declare (type gsm g) (type u64 value))
  (when (= *ref* 0)
    (gsvk-xfer-word value))
  nil)

;;; ---- the transfers ------------------------------------------------------------------------------------

(defun both (reg value)
  "a register write to both machines"
  (declare (type u8 reg) (type u64 value))
  (gs-write *g* reg value)
  (setq *ref* 1)
  (gs-write *r* reg value)
  (setq *ref* 0))

(defun any-psm ()
  (case (rnd 13) (0 #x00) (1 #x01) (2 #x02) (3 #x0A) (4 #x13) (5 #x14) (6 #x1B) (7 #x24) (8 #x2C) (9 #x30)
    (10 #x31) (11 #x32) (t #x3A)))

(defun page-w (psm) (declare (type u32 psm)) (if (or (= psm #x13) (= psm #x14)) 128 64))
(defun page-h (psm)
  (declare (type u32 psm))
  (case psm ((#x02 #x0A #x32 #x3A #x13) 64) (#x14 128) (t 32)))

(defun setup (psm page dx dy w h)
  (declare (type u32 psm page dx dy w h))
  (let ((bw (if (= (page-w psm) 128) 2 1)))
    (both #x50 (logior (* 32 page) (ash bw 16) (ash psm 24) (ash (* 32 page) 32) (ash bw 48) (ash psm 56)))
    (both #x51 (logior (ash dx 32) (ash dy 48)))
    (both #x52 (logior w (ash h 32)))))

(defun send (n)
  "N random words of the host to local transfer to both, the device's held pixels queued every 5 words"
  (declare (type u32 n))
  (dotimes (i n)
    (let ((w (logior (ash (rnd32) 32) (rnd32))))
      (gs-hwreg *g* w)
      (setq *ref* 1)
      (gs-hwreg *r* w)
      (setq *ref* 0)
      (when (= (mod i 5) 4) (gsvk-xfer-flush)))))

(defun words-of (psm w h) (declare (type u32 psm w h)) (floor (+ (* w h (gs-psm-bits psm)) 63) 64))

(defun apart (a b)
  "the words of local memory A and B differ at"
  (let ((n 0))
    (declare (type u32 n))
    (dotimes (i 1048576) (unless (= (aref a i) (aref b i)) (setq n (+ n 1))))
    n))

(defun tell (text n)
  (host-write-string text) (host-write-udec n) (host-newline))

(define-entry main "main" ()
  (cond
    ((/= (present-open 64 32 2) 0)
     (host-write-string "SKIP: no Vulkan device") (host-newline))
    ((or (= (host-vkp-shader-int64) 0) (= (host-vkp-shader-float64) 0))
     (host-write-string "SKIP: the device has no shaderInt64 or no shaderFloat64") (host-newline)
     (present-close))
    ((/= (gsvk-open) 0)
     (host-write-string "the GS's memory on the device was not opened") (host-newline)
     (present-close))
    (t
     (gs-reset *g*) (gs-reset *r*)
     ;; random local memory on both, all of it uploaded
     (let ((m (gsm-mem *g*)) (r (gsm-mem *r*)))
       (dotimes (i 1048576) (let ((w (rnd32))) (setf (aref m i) w (aref r i) w))))
     (dotimes (p 512) (setf (aref *newer* p) 1))
     (sync)
     (let ((before *before*) (ends 0) (psm 0) (dx 0) (dy 0) (w 0) (h 0))
       (declare (type u32 ends psm dx dy w h))
       (dotimes (i 1048576) (setf (aref before i) (aref (gsm-mem *g*) i)))
       ;; A
       (dotimes (k 60)
         (setq psm (any-psm))
         (setq w (+ 1 (rnd (page-w psm))) h (+ 1 (rnd (page-h psm))))
         (setq dx (rnd (+ 1 (- (page-w psm) w))) dy (rnd (+ 1 (- (page-h psm) h))))
         (setup psm (+ 100 k) dx dy w h)
         (both #x53 0)
         (send (words-of psm w h))
         (when (and (= (gsm-xfer-dir *g*) 3) (= (gsm-xfer-dir *r*) 3)) (setq ends (+ ends 1))))
       (tell "A: transfers ended where the reference's did: " ends)
       (tell "A: words of the machine's memory the transfers wrote: " (apart (gsm-mem *g*) before))
       (tell "A: reads back: " *pulls*)
       ;; B: the last rectangle back to the host
       (both #x50 (logior (* 32 (+ 100 59)) (ash (if (= (page-w psm) 128) 2 1) 16) (ash psm 24)))
       (both #x51 (logior dx (ash dy 16)))
       (both #x53 1)
       (let ((same 0) (n (words-of psm w h)))
         (declare (type u32 same n))
         (dotimes (i n) (when (= (gs-xfer-read *g*) (gs-xfer-read *r*)) (setq same (+ same 1))))
         (tell "B: words read the same as the reference's: " same)
         (tell "B: of words read: " n))
       (tell "B: reads back: " *pulls*)
       ;; C: a whole page, a read back of all in the middle
       (setup #x00 300 0 0 64 32)
       (both #x53 0)
       (send 512)
       (pull-all)
       (send 512)
       (tell "C: transfer ended: " (if (= (gsm-xfer-dir *g*) 3) 1 0))
       (tell "C: page 300 newer on the device again: " (aref *older* 300))
       ;; D
       (pull-all)
       (tell "D: reads back: " *pulls*)
       (tell "D: words apart from the reference's: " (apart (gsm-mem *g*) (gsm-mem *r*)))
       (gsvk-read 0 512)
       (let ((n 0) (r (gsm-mem *r*)))
         (declare (type u32 n))
         (dotimes (i 1048576) (unless (= (gsvk-word i) (aref r i)) (setq n (+ n 1))))
         (tell "D: words of the device apart from the reference's: " n)))
     (present-close))))
