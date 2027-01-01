;;;; low.lisp - Cyber 170-865 evaluated and lowered to C: PP 0 reads 865 SCR, probes ch 17, draws "CY865" and EXNs cyber865 CP.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.cyber)

(declaim (type (simple-array u32 (41)) *cy865-prog*))

;; PP 0 program placed at PP locations 2..46 octal (panel empty -> deadstart runs from 1 -> 2):
;;   - Reads SCR words 16, 17, 20 octal on ch 16 into PP cells 60..62
;;   - Probes maintenance channel 17 (FNC 0042 17, ACN 17, IAN 17, DCN 17)
;;   - Draws "CY865" on 6612 console left screen (ch 10)
;;   - Issues EXN 0100 (LDC 0100, EXN = #o2600) to launch the cyber865 CP!
;;   - Loops on UJN 0
(defparameter *cy865-prog*
  (make-array 41 :element-type 'u32 :initial-contents
    '(;; Read SCR words 16, 17, 20 octal into cells 60, 61, 62
      #o1416 #o7216 #o7016 #o3460       ; LDN 16 ; OAN 16 ; IAN 16 ; STD 60
      #o1417 #o7216 #o7016 #o3461       ; LDN 17 ; OAN 16 ; IAN 16 ; STD 61
      #o1420 #o7216 #o7016 #o3462       ; LDN 20 ; OAN 16 ; IAN 16 ; STD 62
      ;; Probe maintenance channel 17
      #o7717 #o0042 #o7417 #o7017 #o7517 ; FNC 0042 17 ; ACN 17 ; IAN 17 ; DCN 17
      ;; Draw "CY865" on 6612 left screen
      #o7510 #o7710 #o7000 #o7410       ; DCN 10 ; FNC 7000 10 ; ACN 10
      #o2000 #o6100 #o7210              ; LDC 6100 (X=100) ; OAN 10
      #o2000 #o7200 #o7210              ; LDC 7200 (Y=200) ; OAN 10
      #o2000 #o0331 #o7210              ; LDC 0331 ("CY") ; OAN 10
      #o2000 #o4341 #o7210              ; LDC 4341 ("86") ; OAN 10
      #o2000 #o4055 #o7210              ; LDC 4055 ("5 ") ; OAN 10
      #o7510                            ; DCN 10
      ;; Exchange-jump cyber865 CP at CM #o100 (LDC 0100 ; EXN = #o2600)
      #o2000 #o0100 #o2600              ; LDC 0100 ; EXN
      #o0300)))                         ; UJN 0

(define-entry main "main" ()
  (set-active-model cyberhw cy865)
  (cyber-power-on)
  (setf (aref *ch-eq* +chan-console+) +eq-console+
        (aref *ch-eq* +chan-clock+) +eq-clock+)
  (setq *panel-count* 0)
  (deadstart)
  ;; Load PP 0 program at locations 2..
  (let ((m (isa.cdc12:cdc12-m (pp-by-number 0))))
    (dotimes (i 41)
      (setf (aref m (* 2 (+ i 2))) (ash (aref *cy865-prog* i) -8)
            (aref m (+ 1 (* 2 (+ i 2)))) (logand (aref *cy865-prog* i) #o377))))
  ;; Prepare cyber865 CP exchange package at CM #o100 and code at CM #o220
  (dotimes (i #o20) (mem-write 64 (* 8 (+ #o100 i)) 0 :be))
  (mem-write 64 (* 8 (+ #o100 0)) (ash #o20 36) :be)
  (mem-write 64 (* 8 (+ #o100 1)) (ash #o200 36) :be)
  (mem-write 64 (* 8 (+ #o100 2)) (ash #o100 36) :be)
  (mem-write 64 (* 8 (+ #o100 9)) 800 :be)
  (mem-write 64 (* 8 (+ #o100 10)) 65 :be)
  (mem-write 64 (* 8 #o220) #o36612516000000500000 :be)
  (mem-write 64 (* 8 #o205) 0 :be)
  (cyber-run 200)
  (dsp-text-dump)
  (say 0 "scr " (hex (pp-word 0 #o60) 3) " " (hex (pp-word 0 #o61) 3) " " (hex (pp-word 0 #o62) 3)
       " mch " (hex *mch-last-fc* 3))
  (say 0 "cp stop " (udec (isa.cdc60:cdc60-stop *cp*))
       " x6 " (udec (aref (isa.cdc60:cdc60-x *cp*) 6))
       " cm205 " (udec (cm-word #o205))))
