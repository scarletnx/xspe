;;;; rail.lisp - tests of the console's two rails (src/sys/nx/soc/rail.lisp): the Joy-Cons' pins, UARTs, buttons, on and off.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; No CPU: the T210's registers at their physical addresses, as a console's
;;;; software uses them. The pins from [SWITCHBREW] "Bus services" (PH6 and
;;;; PE6 low while a Joy-Con is there), the right rail UART-B (7000_6040h),
;;;; the left UART-C (7000_6200h); the packets [JOYCONRE]'s.

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +ub+ #x70006040)
(defconstant +uc+ #x70006200)

(defun wr (a v) (soc-write32 a v #xFFFFFFFF))
(defun pins () "PH6, PE6, PG3, PD4"
  (list (ldb (byte 1 6) (soc-read32 #x6000D13C)) (ldb (byte 1 6) (soc-read32 #x6000D130))
        (ldb (byte 1 3) (soc-read32 #x6000D138)) (ldb (byte 1 4) (soc-read32 #x6000D03C))))

(defun open-uart (u)
  (wr (+ u #x0C) 3) (wr (+ u #x10) #x60) (wr (+ u #x08) #x4F) (wr (+ u #x20) #x0A))

(defun send (u us bytes)
  "BYTES to the UART at U, US microseconds -> what came back"
  (dolist (b bytes) (wr u b))
  (dotimes (k (floor us 100)) (soc-advance 100))
  (let ((r '()))
    (loop while (logbitp 0 (soc-read32 (+ u #x14))) do (push (soc-read32 u) r))
    (nreverse r)))

(defun connect (u)
  (open-uart u)
  (send u 1100 '(#xA1 #xA2 #xA3 #xA4 #x19 1 3 7 0 #xA5 2 1 #x7E 0 0 0))
  (send u 1100 '(#x19 1 3 7 0 #x91 #x10 0 0 0 0 #x3D)))
(defun kind (u) (nth 12 (send u 1100 '(#x19 1 3 7 0 #x91 1 0 0 0 0 #x24))))
(defun state (u) "the buttons and the sticks" (subseq (send u 1100 '(#x19 1 3 8 0 #x92 0 1 0 0 #x69 #x2D #x1F)) 15 24))

(defun test-on ()
  (setq *rail-want* 1)
  (soc-reset)
  (check "power on: both there, the pins low" (pins) '(0 0 0 0))
  (connect +ub+) (connect +uc+)
  (check "the right one on UART-B, the left on UART-C" (list (kind +ub+) (kind +uc+)) '(2 1))
  (lib::ref-hid-reset)
  (check "nothing pressed, the sticks at 2048" (list (state +ub+) (state +uc+)) '((0 0 0 0 0 0 0 8 #x80) (0 0 0 0 8 #x80 0 0 0)))
  ;; the host's pad: L1 (10), R1 (11), the right face button (13), start (3); the left stick full left, the right full up
  (lib::ref-hid-set 0 #x2C08 -32768 0 0 -32768)
  (check "R, A and Plus on the right one, its stick up; L on the left one, its stick left"
         (list (state +ub+) (state +uc+)) '((#x48 2 0 0 0 0 0 8 #xE0) (0 0 #x40 0 2 #x80 0 0 0)))
  (lib::ref-hid-reset))

(defun test-off ()
  (setq *rail-want* 0)
  (soc-advance 1)
  (check "a hand takes them off in a second: not yet" (list (pins) *rail-left*) '((0 0 0 0) 1000000))
  (soc-advance 999999)
  (check "1 us before" (list (pins) (soc-rail-next-us 1000)) '((0 0 0 0) 0))
  (soc-advance 1)
  (check "off: the pins high, no answer" (list (pins) (send +ub+ 1100 '(#x19 1 3 7 0 #x91 1 0 0 0 0 #x24))) '((1 1 1 1) ()))
  ;; PE6 an input whose fall interrupts: CNF, INT_ENB, INT_LVL edge, low
  (wr #x6000D100 #x40) (wr #x6000D160 #x4000) (wr #x6000D170 #x40) (wr #x6000D150 #x40)
  (setq *rail-want* 1)
  (soc-advance 1) (soc-advance 1000000)
  (check "on again: the pins low, the fall latched" (list (pins) (logand (soc-read32 #x6000D140) #x40)) '((0 0 0 0) #x40))
  (connect +uc+)
  (check "and it answers" (kind +uc+) 1))

(defun test-state ()
  "a load: *RAIL-KNOWN* stays 0 when the state has no rails, for the load writes only what the state has"
  (soc-reset)
  (soc-state-note) (soc-state-resume)
  (check "a save leaves them on" (pins) '(0 0 0 0))
  (soc-state-forget) (setq *rail-known* 1) (soc-state-resume)
  (check "a state with them on" (pins) '(0 0 0 0))
  (soc-state-forget) (soc-state-check 1) (soc-state-resume)
  (check "a run with no state to load: still on" (pins) '(0 0 0 0))
  (soc-state-forget) (soc-state-check -4) (soc-state-resume)
  (check "a state that is refused changes nothing" (pins) '(0 0 0 0))
  (soc-state-forget) (soc-state-resume)
  (check "a state from before the rails: nothing on them" (pins) '(1 1 1 1))
  (soc-advance 1) (soc-advance 1000000)
  (check "a second later the system sees them come" (pins) '(0 0 0 0))
  ;; PE6 an input whose fall interrupts; the pins high when the state from before the rails was saved
  (setq *rail-want* 0) (soc-reset) (setq *rail-want* 1)
  (wr #x6000D100 #x40) (wr #x6000D160 #x4000) (wr #x6000D170 #x40) (wr #x6000D150 #x40)
  (soc-state-forget) (soc-state-resume)
  (check "a state from before the rails: no edge of its own" (list (pins) (logand (soc-read32 #x6000D140) #x40)) '((1 1 1 1) 0))
  ;; saved while a hand was at them, loaded by a run that wants them where they are
  (setq *rail-want* 0 *rail-left* 1)
  (check "a hand's time from a state holds nothing up" (soc-rail-next-us 1000) 1000)
  (soc-advance 1)
  (check "and is dropped" (list (pins) *rail-left*) '((1 1 1 1) 0))
  (setq *rail-want* 1))

(defun test-none ()
  (setq *rail-want* 0)
  (soc-reset)
  (check "none: the pins high from the start" (pins) '(1 1 1 1))
  (check "and nothing to wait for" (soc-rail-next-us 1000) 1000)
  (setq *rail-want* 1))

(test-on)
(test-off)
(test-state)
(test-none)
