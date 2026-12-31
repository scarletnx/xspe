;;;; biostmr.lisp - the BIOS timer of the 82378IB, 82378ZB and 82379AB: 16 bits that count down to 0 and stay there.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [86BOX] src/chipset/intel_sio.c (commit 3434f88) for its ports, two at the base that the bridge's registers 80h and
;;;; 81h give, and its rate, a count a microsecond. The machine says what time it is, in microseconds.

(in-package :dev.timer.biostmr)

(defstruct biostmr
  (start 0 :type u32)                   ; the count written, and when
  (at 0 :type u64))

(defun biostmr-count (d us)
  (declare (type biostmr d) (type u64 us))
  (let ((gone (- us (biostmr-at d))))
    (declare (type u64 gone))
    (if (>= gone (biostmr-start d)) 0 (- (biostmr-start d) (wrap 32 gone)))))

(defun biostmr-read (d a us)
  "byte A, 0 or 1, of the count at US"
  (declare (type biostmr d) (type u32 a) (type u64 us))
  (logand (ash (biostmr-count d us) (if (= a 0) 0 -8)) #xFF))

(defun biostmr-write (d a v us)
  "a byte of the count: it starts again from the whole of it"
  (declare (type biostmr d) (type u32 a) (type u8 v) (type u64 us))
  (setf (biostmr-start d) (if (= a 0)
                              (logior (logand (biostmr-start d) #xFF00) v)
                              (logior (logand (biostmr-start d) #xFF) (ash v 8)))
        (biostmr-at d) us)
  nil)
