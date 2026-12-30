;;;; gx_wgp_burst.lisp - the write-gather pipe: every width at every fill, and where a partial burst goes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.gc)

(defconstant +wg-ring+ #x00100000)

(defun byte-of (i) (declare (type u32 i)) (logand (+ (* i 7) 3) #xFF))

(defun setup (cr)
  "a FIFO of 4 KiB in RAM, the pipe at its first byte, the CP's control register CR"
  (declare (type u16 cr))
  (gc-reset)
  (gc-write16 #x0C000002 cr)
  (gc-write32 #x0C00300C +wg-ring+)
  (gc-write32 #x0C003010 (+ +wg-ring+ #xFE0))
  (gc-write32 #x0C003014 +wg-ring+)
  (dotimes (i 64) (gc-write8 (+ +wg-ring+ i) 0)))

(defun wg-write (bytes at)
  "one write of BYTES bytes, the stream's from AT on, high byte first"
  (declare (type u32 bytes at))
  (let ((v 0))
    (declare (type u64 v))
    (dotimes (i bytes) (setq v (logior (ash v 8) (byte-of (+ at i)))))
    (case bytes
      (1 (gc-write8 #x0C008000 v))
      (2 (gc-write16 #x0C008000 v))
      (4 (gc-write32 #x0C008000 v))
      (t (gc-write64 #x0C008000 v)))))

(defun case-diffs (width fill)
  "FILL single bytes, then one write of WIDTH: the burst in memory, the fill, the buffer and the write pointer"
  (declare (type u32 width fill))
  (setup 0)
  (dotimes (i fill) (wg-write 1 i))
  (wg-write width fill)
  (let* ((n (+ fill width))
         (burst (if (>= n 32) 32 0))
         (left (- n burst))
         (diffs 0))
    (declare (type u32 n burst left diffs))
    (dotimes (i 32)
      (when (/= (gc-read8 (+ +wg-ring+ i)) (if (= burst 32) (byte-of i) 0))
        (setq diffs (+ diffs 1))))
    (dotimes (i left)
      (when (/= (aref *wgp-buf* i) (byte-of (+ burst i)))
        (setq diffs (+ diffs 1))))
    (when (/= (aref *wgp-count* 0) left) (setq diffs (+ diffs 1)))
    (when (/= (gc-read32 #x0C003014) (+ +wg-ring+ burst)) (setq diffs (+ diffs 1)))
    diffs))

(dolist (width '(1 2 4 8))
  (let ((diffs 0))
    (declare (type u32 diffs))
    (dotimes (fill 32) (setq diffs (+ diffs (case-diffs width fill))))
    (format t "width ~D, fill 0..31: diffs ~D~%" width diffs)))

;; a token (BP 47h) as the last bytes the program writes: has GX met it?
(defun token () (gc-read16 #x0C00100E))
(defun put-token (v)
  (declare (type u32 v))
  (gc-write8 #x0C008000 #x61)
  (gc-write32 #x0C008000 (logior #x47000000 v)))

;; linked and reading: the unpadded tail stays in the pipe, the 27th byte of padding sends the burst
(setup #x11)
(put-token #x1111)
(let ((tail (token)))
  (dotimes (i 26) (gc-write8 #x0C008000 0))
  (let ((short (token)))
    (gc-write8 #x0C008000 0)
    (format t "linked: tail=~4,'0X short=~4,'0X full=~4,'0X wp=~8,'0X~%" tail short (token) (gc-read32 #x0C003014))))
;; as GX_Flush does: 32 bytes of zeros behind it
(put-token #x2222)
(dotimes (i 8) (gc-write32 #x0C008000 0))
(format t "flushed: tok=~4,'0X fill=~D~%" (token) (aref *wgp-count* 0))

;; the CP's link off, and the PI's write pointer written, with a command in the pipe: it reaches GX first
(setup #x11)
(put-token #x3333)
(gc-write16 #x0C000002 #x0001)
(format t "unlink: tok=~4,'0X fill=~D~%" (token) (aref *wgp-count* 0))
(setup #x11)
(put-token #x4444)
(gc-write32 #x0C003014 +wg-ring+)
(format t "wptr: tok=~4,'0X fill=~D~%" (token) (aref *wgp-count* 0))

;; PI_FIFO_RESET drops what is in the pipe
(setup #x11)
(put-token #x5555)
(gc-write32 #x0C003018 1)
(dotimes (i 8) (gc-write32 #x0C008000 0))
(format t "fifo-reset: tok=~4,'0X fill=~D~%" (token) (aref *wgp-count* 0))

;; no FIFO set up: each write goes to GX at once
(gc-reset)
(put-token #x6666)
(format t "unset: tok=~4,'0X fill=~D~%" (token) (aref *wgp-count* 0))

(format t "err: unmapped=~D unknown=~D~%" *gc-unmapped* *io-unknown-count*)
