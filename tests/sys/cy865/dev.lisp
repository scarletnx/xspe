;;;; dev.lisp - Cyber 170-865 unit tests: 865 SCR model/memory bits, maintenance channel 17, cyber865 CP exchange.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.cyber)

(defun test-cy865-dev ()
  (set-active-model cyberhw cy865)
  (cyber-power-on)
  (setq *panel-count* 0)
  (deadstart)

  ;; 1. 865 Status & Control Register (channel 16): word 16 (memory bits), word 17 (model bit 264), word 20 (CP stopped)
  (let ((w16 (scr-execute 0 #o0016))
        (w17 (scr-execute 0 #o0017))
        (w20 (scr-execute 0 #o0020)))
    (declare (type u32 w16 w17 w20))
    (say 0 "scr w16 " (hex w16 3) " w17 " (hex w17 3) " w20 " (hex w20 3)
         " ch16 " (udec (aref *ch-active* #o16)) " ch17eq " (udec (aref *ch-eq* #o17))))

  ;; 2. Maintenance channel 17 probe
  (isa.cdc12::cdc12-chan-function (pp-by-number 0) #o17 #o0123)
  (isa.cdc12::cdc12-chan-activate (pp-by-number 0) #o17)
  (let ((act (isa.cdc12::cdc12-chan-active (pp-by-number 0) #o17))
        (inw (isa.cdc12::cdc12-chan-in (pp-by-number 0) #o17)))
    (declare (type u32 act inw))
    (isa.cdc12::cdc12-chan-disconnect (pp-by-number 0) #o17)
    (say 0 "mch fc " (hex *mch-last-fc* 3) " act " (udec act) " in " (udec inw)))

  ;; 3. cyber865 CP exchange jump: IX6 X1+X2 (100+23=123), SA6 B0+5, PS
  ;; Exchange package at CM #o100: P=#o20, RA=#o200, FL=#o100, X1=100, X2=23
  (dotimes (i #o20) (mem-write 64 (* 8 (+ #o100 i)) 0 :be))
  (mem-write 64 (* 8 (+ #o100 0)) (ash #o20 36) :be)
  (mem-write 64 (* 8 (+ #o100 1)) (ash #o200 36) :be)
  (mem-write 64 (* 8 (+ #o100 2)) (ash #o100 36) :be)
  (mem-write 64 (* 8 (+ #o100 9)) 100 :be)
  (mem-write 64 (* 8 (+ #o100 10)) 23 :be)
  ;; Code at CM[#o220]: IX6 X1+X2 (36612), SA6 B0+5 (5160000005), PS (00000)
  (mem-write 64 (* 8 #o220) #o36612516000000500000 :be)
  (mem-write 64 (* 8 #o205) 0 :be)
  (isa.cdc12::cdc12-exchange (pp-by-number 0) #o100 0)
  (cyber-run 20)
  (say 0 "cp stop " (udec (isa.cdc60:cdc60-stop *cp*))
       " x6 " (udec (aref (isa.cdc60:cdc60-x *cp*) 6))
       " cm205 " (udec (cm-word #o205))))

#+ctil (test-cy865-dev)
