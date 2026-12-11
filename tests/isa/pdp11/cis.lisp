;;;; cis.lisp - unit tests for PDP-11 CIS (52 opcodes), microcode (LDUB/MED/XFC),
;;;;            cost table completeness, and zero undescribed opcodes across all models.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.pdp11)

(defvar *cis-checks* 0)
(defvar *cis-wrong* 0)

(defun cis-check (label got want)
  (incf *cis-checks*)
  (unless (equal got want)
    (incf *cis-wrong*)
    (format t "FAIL ~A: got ~S want ~S~%" label got want)))

(defun cis-poke-bytes (addr bytes)
  (loop for b in bytes for a from addr do (mem-write 8 a b :le)))

(defun cis-peek-bytes (addr n)
  (loop for i below n collect (mem-read 8 (+ addr i) :le)))

(defun cis-poke-str (addr str)
  (loop for i below (length str) do (mem-write 8 (+ addr i) (char-code (char str i)) :le)))

(defun cis-peek-str (addr n)
  (let ((s (make-string n)))
    (dotimes (i n s) (setf (char s i) (code-char (mem-read 8 (+ addr i) :le))))))

(defun cis-setup-vectors ()
  (loop for v from 4 to #o374 by 4
        do (mem-write 16 v (+ #o5000 v) :le)
           (mem-write 16 (+ v 2) #o340 :le)))

(defun cis-run (model prog &key (steps 200) (setup nil))
  (let* ((words (pdp11-assemble model prog #o1000))
         (cpu (make-pdp11))
         (start-fn (symbol-function (pdp11-sym model 'start)))
         (run-fn (symbol-function (pdp11-sym model 'run))))
    (loop for i from 0 for w in words do (mem-write 16 (+ #o1000 (* 2 i)) w :le))
    (funcall start-fn cpu #o1000 #o4000)
    (when setup (funcall setup cpu))
    (funcall run-fn cpu steps)
    cpu))

(defun cis-step-n (model prog n &key (setup nil))
  (let* ((words (pdp11-assemble model prog #o1000))
         (cpu (make-pdp11))
         (start-fn (symbol-function (pdp11-sym model 'start)))
         (step-fn (symbol-function (pdp11-sym model 'step))))
    (loop for i from 0 for w in words do (mem-write 16 (+ #o1000 (* 2 i)) w :le))
    (funcall start-fn cpu #o1000 #o4000)
    (when setup (funcall setup cpu))
    (dotimes (i n) (funcall step-fn cpu))
    cpu))

;; ---- 1. Zero undescribed opcodes across ALL models & 200 total encodings -------------

(cis-check "total distinct encodings" (length (pdp11-encodings)) 200)

(let ((undescribed 0))
  (dolist (m (pdp11-models))
    (let ((isa (pdp11-model-isa m)))
      (dolist (e (pdp11-encodings m))
        (let ((ins (find (first e) (isa-insn-list isa) :key #'insn-name)))
          (when (or (null ins) (string= (or (insn-doc ins) "") "not described yet: refused"))
            (incf undescribed)
            (format t "UNDESCRIBED: ~A ~A~%" m (first e)))))))
  (cis-check "undescribed opcodes across all models" undescribed 0))

;; ---- 2. L2Dr / L3Dr -----------------------------------------------------------------

(let ((c (cis-run :pdp1144c
                  '((l2dr pc)
                    (.word #o2000 #o2004)
                    (halt))
                  :setup (lambda (cpu)
                           (declare (ignore cpu))
                           (mem-write 16 #o2000 #x1111 :le) (mem-write 16 #o2002 #x2222 :le)
                           (mem-write 16 #o2004 #x3333 :le) (mem-write 16 #o2006 #x4444 :le)))))
  (cis-check "l2dr pc R0" (aref (pdp11-r c) 0) #x1111)
  (cis-check "l2dr pc R1" (aref (pdp11-r c) 1) #x2222)
  (cis-check "l2dr pc R2" (aref (pdp11-r c) 2) #x3333)
  (cis-check "l2dr pc R3" (aref (pdp11-r c) 3) #x4444)
  (cis-check "l2dr pc halted past words" (pdp11-stop c) 2))

(let ((c (cis-run :pdp1144c
                  '((l3dr r6) (halt))
                  :setup (lambda (cpu)
                           (setf (aref (pdp11-r cpu) 6) #o2100)
                           (mem-write 16 #o2100 #o2000 :le)
                           (mem-write 16 #o2102 #o2004 :le)
                           (mem-write 16 #o2104 #o2010 :le)
                           (mem-write 16 #o2000 10 :le) (mem-write 16 #o2002 #o3000 :le)
                           (mem-write 16 #o2004 20 :le) (mem-write 16 #o2006 #o3020 :le)
                           (mem-write 16 #o2010 30 :le) (mem-write 16 #o2012 #o3040 :le)))))
  (cis-check "l3dr R0" (aref (pdp11-r c) 0) 10)
  (cis-check "l3dr R3" (aref (pdp11-r c) 3) #o3020)
  (cis-check "l3dr R4" (aref (pdp11-r c) 4) 30)
  (cis-check "l3dr R5" (aref (pdp11-r c) 5) #o3040)
  (cis-check "l3dr R6 stepped +6" (aref (pdp11-r c) 6) #o2106))

;; ---- 3. Character string ops: MOVC, MOVRC, MOVTC, LOCC, SKPC, SCANC, SPANC, CMPC, MATC

;; MOVC with fill (src 3 < dst 5 -> C=1, N=1)
(let ((c (cis-run :pdp1144c '((movc) (halt))
                  :setup (lambda (cpu)
                           (cis-poke-str #o2200 "ABC")
                           (setf (aref (pdp11-r cpu) 0) 3
                                 (aref (pdp11-r cpu) 1) #o2200
                                 (aref (pdp11-r cpu) 2) 5
                                 (aref (pdp11-r cpu) 3) #o2220
                                 (aref (pdp11-r cpu) 4) (char-code #\*))))))
  (cis-check "movc dst" (cis-peek-str #o2220 5) "ABC**")
  (cis-check "movc R0" (aref (pdp11-r c) 0) 0)
  (cis-check "movc R1" (aref (pdp11-r c) 1) (+ #o2200 3))
  (cis-check "movc R2" (aref (pdp11-r c) 2) 0)
  (cis-check "movc R3" (aref (pdp11-r c) 3) (+ #o2220 5))
  (cis-check "movc cc N C" (logand (pdp11-psw c) #o17) #o11))

;; MOVCI (inline) with truncation (src 5 > dst 3 -> R0..R5 preserved)
(let ((c (cis-run :pdp1144c '((movci) (.word #o2000 #o2004 #x20) (halt))
                  :setup (lambda (cpu)
                           (setf (aref (pdp11-r cpu) 0) #x5555)
                           (cis-poke-str #o2200 "HELLO")
                           (mem-write 16 #o2000 5 :le) (mem-write 16 #o2002 #o2200 :le)
                           (mem-write 16 #o2004 3 :le) (mem-write 16 #o2006 #o2240 :le)))))
  (cis-check "movci dst" (cis-peek-str #o2240 3) "HEL")
  (cis-check "movci keeps R0" (aref (pdp11-r c) 0) #x5555)
  (cis-check "movci cc 0" (logand (pdp11-psw c) #o17) 0))

;; MOVRC overlapping right-shift ("ABCD" at 2200 -> 2202, len 4 -> "ABABCD")
(let ((c (cis-run :pdp1144c '((movrc) (halt))
                  :setup (lambda (cpu)
                           (cis-poke-str #o2200 "ABCD  ")
                           (setf (aref (pdp11-r cpu) 0) 4
                                 (aref (pdp11-r cpu) 1) #o2200
                                 (aref (pdp11-r cpu) 2) 4
                                 (aref (pdp11-r cpu) 3) #o2202
                                 (aref (pdp11-r cpu) 4) #x20)))))
  (cis-check "movrc overlap" (cis-peek-str #o2200 6) "ABABCD")
  (cis-check "movrc R1 start" (aref (pdp11-r c) 1) #o2200)
  (cis-check "movrc R3 start" (aref (pdp11-r c) 3) #o2202)
  (cis-check "movrc cc Z" (logand (pdp11-psw c) #o17) #o4))

;; MOVRCI (inline)
(let ((c (cis-run :pdp1144c '((movrci) (.word #o2000 #o2004 #x2E) (halt))
                  :setup (lambda (cpu)
                           (declare (ignore cpu))
                           (cis-poke-str #o2200 "XY")
                           (mem-write 16 #o2000 2 :le) (mem-write 16 #o2002 #o2200 :le)
                           (mem-write 16 #o2004 4 :le) (mem-write 16 #o2006 #o2250 :le)))))
  (cis-check "movrci dst" (cis-peek-str #o2250 4) "XY..")
  (cis-check "movrci cc N C" (logand (pdp11-psw c) #o17) #o11))

;; MOVTC & MOVTCI (lowercase -> uppercase translation; fill byte not translated)
(flet ((setup-upper-tbl (tbl)
         (dotimes (i 256)
           (mem-write 8 (+ tbl i) (if (and (>= i (char-code #\a)) (<= i (char-code #\z))) (- i 32) i) :le))))
  (let ((c (cis-run :pdp1144c '((movtc) (halt))
                    :setup (lambda (cpu)
                             (setup-upper-tbl #o3000)
                             (cis-poke-str #o2200 "ab")
                             (setf (aref (pdp11-r cpu) 0) 2
                                   (aref (pdp11-r cpu) 1) #o2200
                                   (aref (pdp11-r cpu) 2) 4
                                   (aref (pdp11-r cpu) 3) #o2260
                                   (aref (pdp11-r cpu) 4) (char-code #\z)
                                   (aref (pdp11-r cpu) 5) #o3000)))))
    (cis-check "movtc dst (fill untranslated)" (cis-peek-str #o2260 4) "ABzz")
    (cis-check "movtc R3" (aref (pdp11-r c) 3) (+ #o2260 4)))
  (let ((c (cis-run :pdp1144c '((movtci) (.word #o2000 #o2004 #x7A #o3000) (halt))
                    :setup (lambda (cpu)
                             (declare (ignore cpu))
                             (setup-upper-tbl #o3000)
                             (cis-poke-str #o2200 "hi")
                             (mem-write 16 #o2000 2 :le) (mem-write 16 #o2002 #o2200 :le)
                             (mem-write 16 #o2004 3 :le) (mem-write 16 #o2006 #o2270 :le)))))
    (cis-check "movtci dst" (cis-peek-str #o2270 3) "HIz")
    (cis-check "movtci stopped" (pdp11-stop c) 2)))

;; LOCC, LOCCI, SKPC, SKPCI
(let ((c (cis-run :pdp1144c '((locc) (halt))
                  :setup (lambda (cpu)
                           (cis-poke-str #o2200 "ABCDEF")
                           (setf (aref (pdp11-r cpu) 0) 6 (aref (pdp11-r cpu) 1) #o2200
                                 (aref (pdp11-r cpu) 4) (char-code #\D))))))
  (cis-check "locc found R0" (aref (pdp11-r c) 0) 3)
  (cis-check "locc found R1" (aref (pdp11-r c) 1) (+ #o2200 3))
  (cis-check "locc found Z=0" (logand (pdp11-psw c) #o17) 0))

(let ((c (cis-run :pdp1144c '((locci) (.word #o2000 #x5A) (halt))
                  :setup (lambda (cpu)
                           (declare (ignore cpu))
                           (cis-poke-str #o2200 "ABC")
                           (mem-write 16 #o2000 3 :le) (mem-write 16 #o2002 #o2200 :le)))))
  (cis-check "locci miss R0" (aref (pdp11-r c) 0) 0)
  (cis-check "locci miss R1" (aref (pdp11-r c) 1) (+ #o2200 3))
  (cis-check "locci miss Z=1" (logand (pdp11-psw c) #o17) #o4))

(let ((c (cis-run :pdp1144c '((skpc) (halt))
                  :setup (lambda (cpu)
                           (cis-poke-str #o2200 "   XY")
                           (setf (aref (pdp11-r cpu) 0) 5 (aref (pdp11-r cpu) 1) #o2200
                                 (aref (pdp11-r cpu) 4) (char-code #\Space))))))
  (cis-check "skpc R0" (aref (pdp11-r c) 0) 2)
  (cis-check "skpc R1" (aref (pdp11-r c) 1) (+ #o2200 3)))

(let ((c (cis-run :pdp1144c '((skpci) (.word #o2000 #x20) (halt))
                  :setup (lambda (cpu)
                           (declare (ignore cpu))
                           (cis-poke-str #o2200 "  Z")
                           (mem-write 16 #o2000 3 :le) (mem-write 16 #o2002 #o2200 :le)))))
  (cis-check "skpci R0" (aref (pdp11-r c) 0) 1)
  (cis-check "skpci R1" (aref (pdp11-r c) 1) (+ #o2200 2)))

;; SCANC, SCANCI, SPANC, SPANCI
(flet ((setup-digit-tbl (tbl)
         (dotimes (i 256)
           (mem-write 8 (+ tbl i) (if (and (>= i (char-code #\0)) (<= i (char-code #\9))) 1 0) :le))))
  (let ((c (cis-run :pdp1144c '((scanc) (halt))
                    :setup (lambda (cpu)
                             (setup-digit-tbl #o3000)
                             (cis-poke-str #o2200 "ab7x")
                             (setf (aref (pdp11-r cpu) 0) 4 (aref (pdp11-r cpu) 1) #o2200
                                   (aref (pdp11-r cpu) 4) 1 (aref (pdp11-r cpu) 5) #o3000)))))
    (cis-check "scanc R0" (aref (pdp11-r c) 0) 2)
    (cis-check "scanc R1" (aref (pdp11-r c) 1) (+ #o2200 2)))
  (let ((c (cis-run :pdp1144c '((scanci) (.word #o2000 #o2004) (halt))
                    :setup (lambda (cpu)
                             (declare (ignore cpu))
                             (setup-digit-tbl #o3000)
                             (cis-poke-str #o2200 "xy9")
                             (mem-write 16 #o2000 3 :le) (mem-write 16 #o2002 #o2200 :le)
                             (mem-write 16 #o2004 1 :le) (mem-write 16 #o2006 #o3000 :le)))))
    (cis-check "scanci R0" (aref (pdp11-r c) 0) 1))
  (let ((c (cis-run :pdp1144c '((spanc) (halt))
                    :setup (lambda (cpu)
                             (setup-digit-tbl #o3000)
                             (cis-poke-str #o2200 "123a")
                             (setf (aref (pdp11-r cpu) 0) 4 (aref (pdp11-r cpu) 1) #o2200
                                   (aref (pdp11-r cpu) 4) 1 (aref (pdp11-r cpu) 5) #o3000)))))
    (cis-check "spanc R0" (aref (pdp11-r c) 0) 1)
    (cis-check "spanc R1" (aref (pdp11-r c) 1) (+ #o2200 3)))
  (let ((c (cis-run :pdp1144c '((spanci) (.word #o2000 #o2004) (halt))
                    :setup (lambda (cpu)
                             (declare (ignore cpu))
                             (setup-digit-tbl #o3000)
                             (cis-poke-str #o2200 "456")
                             (mem-write 16 #o2000 3 :le) (mem-write 16 #o2002 #o2200 :le)
                             (mem-write 16 #o2004 1 :le) (mem-write 16 #o2006 #o3000 :le)))))
    (cis-check "spanci all digits R0=0" (aref (pdp11-r c) 0) 0)
    (cis-check "spanci Z=1" (logand (pdp11-psw c) #o17) #o4)))

;; CMPC, CMPCI (equal with fill, and less-than)
(let ((c (cis-run :pdp1144c '((cmpc) (halt))
                  :setup (lambda (cpu)
                           (cis-poke-str #o2200 "AB  ")
                           (cis-poke-str #o2210 "AB")
                           (setf (aref (pdp11-r cpu) 0) 4 (aref (pdp11-r cpu) 1) #o2200
                                 (aref (pdp11-r cpu) 2) 2 (aref (pdp11-r cpu) 3) #o2210
                                 (aref (pdp11-r cpu) 4) #x20)))))
  (cis-check "cmpc equal with fill Z=1" (logand (pdp11-psw c) #o17) #o4)
  (cis-check "cmpc R0=0" (aref (pdp11-r c) 0) 0))

(let ((c (cis-run :pdp1144c '((cmpci) (.word #o2000 #o2004 #x20) (halt))
                  :setup (lambda (cpu)
                           (declare (ignore cpu))
                           (cis-poke-str #o2200 "ABD")
                           (cis-poke-str #o2210 "ABF")
                           (mem-write 16 #o2000 3 :le) (mem-write 16 #o2002 #o2200 :le)
                           (mem-write 16 #o2004 3 :le) (mem-write 16 #o2006 #o2210 :le)))))
  (cis-check "cmpci D < F -> N C" (logand (pdp11-psw c) #o17) #o11))

;; MATC, MATCI
(let ((c (cis-run :pdp1144c '((matc) (halt))
                  :setup (lambda (cpu)
                           (cis-poke-str #o2200 "HELLO WORLD")
                           (cis-poke-str #o2220 "WOR")
                           (setf (aref (pdp11-r cpu) 0) 11 (aref (pdp11-r cpu) 1) #o2200
                                 (aref (pdp11-r cpu) 2) 3  (aref (pdp11-r cpu) 3) #o2220)))))
  (cis-check "matc found R0" (aref (pdp11-r c) 0) 5)
  (cis-check "matc found R1" (aref (pdp11-r c) 1) (+ #o2200 6))
  (cis-check "matc found Z=0" (logand (pdp11-psw c) #o17) 0))

(let ((c (cis-run :pdp1144c '((matci) (.word #o2000 #o2004) (halt))
                  :setup (lambda (cpu)
                           (declare (ignore cpu))
                           (cis-poke-str #o2200 "ABCDEF")
                           (cis-poke-str #o2220 "XYZ")
                           (mem-write 16 #o2000 6 :le) (mem-write 16 #o2002 #o2200 :le)
                           (mem-write 16 #o2004 3 :le) (mem-write 16 #o2006 #o2220 :le)))))
  (cis-check "matci miss R0=0" (aref (pdp11-r c) 0) 0)
  (cis-check "matci miss Z=1" (logand (pdp11-psw c) #o17) #o4))

;; ---- 4. Numeric decimal ops (types 0..5) ---------------------------------------------

;; ADDN / SUBN on type 5 (leading separate) and type 0 (signed zoned)
(let ((c (cis-run :pdp1144c '((addn) (halt))
                  :setup (lambda (cpu)
                           (cis-poke-str #o2300 "-025")        ; type 5, len 3 = -25
                           (cis-poke-str #o2310 "+100")        ; type 5, len 3 = +100
                           (setf (aref (pdp11-r cpu) 0) (logior (ash 5 12) 3)
                                 (aref (pdp11-r cpu) 1) #o2300
                                 (aref (pdp11-r cpu) 2) (logior (ash 5 12) 3)
                                 (aref (pdp11-r cpu) 3) #o2310)))))
  (cis-check "addn +100 + (-25) = +075" (cis-peek-str #o2310 4) "+075")
  (cis-check "addn cc 0" (logand (pdp11-psw c) #o17) 0))

;; SUBN producing negative result in type 2 (trailing overpunched: -12 -> "1K")
(let ((c (cis-run :pdp1144c '((subn) (halt))
                  :setup (lambda (cpu)
                           (cis-poke-str #o2300 "02E")         ; +25 (trailing overpunch)
                           (cis-poke-str #o2310 "01C")         ; +13 (trailing overpunch)
                           (setf (aref (pdp11-r cpu) 0) (logior (ash 2 12) 3)
                                 (aref (pdp11-r cpu) 1) #o2300
                                 (aref (pdp11-r cpu) 2) (logior (ash 2 12) 3)
                                 (aref (pdp11-r cpu) 3) #o2310)))))
  (cis-check "subn +13 - +25 = -012 ('01K')" (cis-peek-str #o2310 3) "01K")
  (cis-check "subn cc N" (logand (pdp11-psw c) #o17) #o10))

;; ADDNI / SUBNI (inline 3-operand) with type 4 (trailing separate) and type 3 (leading overpunch)
(let ((c (cis-run :pdp1144c '((addni) (.word #o2000 #o2004 #o2010) (halt))
                  :setup (lambda (cpu)
                           (declare (ignore cpu))
                           (cis-poke-str #o2300 "0045+")       ; type 4 len 4 = +45
                           (cis-poke-str #o2310 "J20")         ; type 3 len 3 = -120
                           (mem-write 16 #o2000 (logior (ash 4 12) 4) :le) (mem-write 16 #o2002 #o2300 :le)
                           (mem-write 16 #o2004 (logior (ash 3 12) 3) :le) (mem-write 16 #o2006 #o2310 :le)
                           (mem-write 16 #o2010 (logior (ash 4 12) 3) :le) (mem-write 16 #o2012 #o2320 :le)))))
  (cis-check "addni -120 + 45 = -075" (cis-peek-str #o2320 4) "075-")
  (cis-check "addni cc N" (logand (pdp11-psw c) #o17) #o10))

(let ((c (cis-run :pdp1144c '((subni) (.word #o2000 #o2004 #o2010) (halt))
                  :setup (lambda (cpu)
                           (declare (ignore cpu))
                           (cis-poke-bytes #o2300 '(#x31 #x72)) ; type 0 signed zoned len 2 = -12
                           (cis-poke-str #o2310 "030")          ; type 1 unsigned zoned len 3 = +30
                           (mem-write 16 #o2000 (logior (ash 0 12) 2) :le) (mem-write 16 #o2002 #o2300 :le)
                           (mem-write 16 #o2004 (logior (ash 1 12) 3) :le) (mem-write 16 #o2006 #o2310 :le)
                           (mem-write 16 #o2010 (logior (ash 0 12) 3) :le) (mem-write 16 #o2012 #o2320 :le)))))
  (cis-check "subni 30 - (-12) = +042" (cis-peek-bytes #o2320 3) '(#x30 #x34 #x32))
  (cis-check "subni cc 0" (logand (pdp11-psw c) #o17) 0))

;; CMPN / CMPNI
(let ((c (cis-run :pdp1144c '((cmpn) (halt))
                  :setup (lambda (cpu)
                           (cis-poke-str #o2300 "-050")
                           (cis-poke-str #o2310 "+010")
                           (setf (aref (pdp11-r cpu) 0) (logior (ash 5 12) 3) (aref (pdp11-r cpu) 1) #o2300
                                 (aref (pdp11-r cpu) 2) (logior (ash 5 12) 3) (aref (pdp11-r cpu) 3) #o2310)))))
  (cis-check "cmpn -50 < +10 -> N" (logand (pdp11-psw c) #o17) #o10))

(let ((c (cis-run :pdp1144c '((cmpni) (.word #o2000 #o2004) (halt))
                  :setup (lambda (cpu)
                           (declare (ignore cpu))
                           (cis-poke-str #o2300 "-000")
                           (cis-poke-str #o2310 "+000")
                           (mem-write 16 #o2000 (logior (ash 5 12) 3) :le) (mem-write 16 #o2002 #o2300 :le)
                           (mem-write 16 #o2004 (logior (ash 5 12) 3) :le) (mem-write 16 #o2006 #o2310 :le)))))
  (cis-check "cmpni -0 == +0 -> Z" (logand (pdp11-psw c) #o17) #o4))

;; CVTLN, CVTNL, CVTLNI, CVTNLI
(let ((c (cis-run :pdp1144c '((cvtln) (cvtnl) (halt))
                  :setup (lambda (cpu)
                           ;; -123456 = #xFFFE1DC0
                           (setf (aref (pdp11-r cpu) 0) (logior (ash 5 12) 6)
                                 (aref (pdp11-r cpu) 1) #o2300
                                 (aref (pdp11-r cpu) 2) #xFFFE
                                 (aref (pdp11-r cpu) 3) #x1DC0)))))
  (cis-check "cvtln -123456" (cis-peek-str #o2300 7) "-123456")
  (cis-check "cvtnl hi" (aref (pdp11-r c) 2) #xFFFE)
  (cis-check "cvtnl lo" (aref (pdp11-r c) 3) #x1DC0)
  (cis-check "cvtnl cc N" (logand (pdp11-psw c) #o17) #o10))

(let ((c (cis-run :pdp1144c '((cvtlni) (.word #o2000 #o2340) (cvtnli) (.word #o2000 #o2344) (halt))
                  :setup (lambda (cpu)
                           (declare (ignore cpu))
                           ;; +70000 = #x00011170
                           (mem-write 16 #o2000 (logior (ash 5 12) 6) :le) (mem-write 16 #o2002 #o2300 :le)
                           (mem-write 16 #o2340 #x0001 :le) (mem-write 16 #o2342 #x1170 :le)))))
  (cis-check "cvtlni +070000" (cis-peek-str #o2300 7) "+070000")
  (cis-check "cvtnli hi" (mem-read 16 #o2344 :le) #x0001)
  (cis-check "cvtnli lo" (mem-read 16 #o2346 :le) #x1170)
  (cis-check "cvtnli cc 0" (logand (pdp11-psw c) #o17) 0))

;; ASHN / ASHNI (right shift with rounding & left shift with overflow)
(let ((c (cis-run :pdp1144c '((ashn) (halt))
                  :setup (lambda (cpu)
                           (cis-poke-str #o2300 "+1256")
                           ;; right shift by 2 (-2 = #xFE), round digit 5 (bits 11:8 = 5 -> #x05FE): 1256 -> 13
                           (setf (aref (pdp11-r cpu) 0) (logior (ash 5 12) 4) (aref (pdp11-r cpu) 1) #o2300
                                 (aref (pdp11-r cpu) 2) (logior (ash 5 12) 3) (aref (pdp11-r cpu) 3) #o2310
                                 (aref (pdp11-r cpu) 4) #x05FE)))))
  (cis-check "ashn 1256 >> 2 round 5 = +013" (cis-peek-str #o2310 4) "+013")
  (cis-check "ashn cc 0" (logand (pdp11-psw c) #o17) 0))

(let ((c (cis-run :pdp1144c '((ashni) (.word #o2000 #o2004 #x0002) (halt))
                  :setup (lambda (cpu)
                           (declare (ignore cpu))
                           (cis-poke-str #o2300 "+123")
                           ;; left shift by 2 into 4 digits: 12300 -> truncated to 2300, V=1
                           (mem-write 16 #o2000 (logior (ash 5 12) 3) :le) (mem-write 16 #o2002 #o2300 :le)
                           (mem-write 16 #o2004 (logior (ash 5 12) 4) :le) (mem-write 16 #o2006 #o2310 :le)))))
  (cis-check "ashni overflow +2300" (cis-peek-str #o2310 5) "+2300")
  (cis-check "ashni cc V=1" (logand (pdp11-psw c) #o17) #o2))

;; CVTNP, CVTPN, CVTNPI, CVTPNI
(let ((c (cis-run :pdp1144c '((cvtnp) (halt))
                  :setup (lambda (cpu)
                           (cis-poke-str #o2300 "-0425")
                           (setf (aref (pdp11-r cpu) 0) (logior (ash 5 12) 4) (aref (pdp11-r cpu) 1) #o2300
                                 (aref (pdp11-r cpu) 2) (logior (ash 6 12) 5) (aref (pdp11-r cpu) 3) #o2310)))))
  ;; 5-digit packed -00425 -> bytes 00 42 5D
  (cis-check "cvtnp -425 packed" (cis-peek-bytes #o2310 3) '(#x00 #x42 #x5D))
  (cis-check "cvtnp cc N" (logand (pdp11-psw c) #o17) #o10))

(let ((c (cis-run :pdp1144c '((cvtpn) (halt))
                  :setup (lambda (cpu)
                           (cis-poke-bytes #o2310 '(#x00 #x42 #x5D))
                           (setf (aref (pdp11-r cpu) 0) (logior (ash 6 12) 5) (aref (pdp11-r cpu) 1) #o2310
                                 (aref (pdp11-r cpu) 2) (logior (ash 5 12) 4) (aref (pdp11-r cpu) 3) #o2320)))))
  (cis-check "cvtpn -0425" (cis-peek-str #o2320 5) "-0425")
  (cis-check "cvtpn cc N" (logand (pdp11-psw c) #o17) #o10))

(let ((c (cis-run :pdp1144c '((cvtnpi) (.word #o2000 #o2004) (cvtpni) (.word #o2004 #o2010) (halt))
                  :setup (lambda (cpu)
                           (declare (ignore cpu))
                           (cis-poke-str #o2300 "+987")
                           (mem-write 16 #o2000 (logior (ash 5 12) 3) :le) (mem-write 16 #o2002 #o2300 :le)
                           (mem-write 16 #o2004 (logior (ash 7 12) 3) :le) (mem-write 16 #o2006 #o2310 :le)
                           (mem-write 16 #o2010 (logior (ash 1 12) 3) :le) (mem-write 16 #o2012 #o2320 :le)))))
  (cis-check "cvtnpi unsigned packed 987" (cis-peek-bytes #o2310 2) '(#x98 #x7F))
  (cis-check "cvtpni unsigned zoned 987" (cis-peek-str #o2320 3) "987")
  (cis-check "cvtpni cc 0" (logand (pdp11-psw c) #o17) 0))

;; ---- 5. Packed decimal ops (ADDP, SUBP, CMPP, MULP, DIVP, ASHP, CVTPL, CVTLP + inline)

;; ADDP / SUBP / CMPP
(let ((c (cis-run :pdp1144c '((addp) (halt))
                  :setup (lambda (cpu)
                           (cis-poke-bytes #o2400 '(#x12 #x3C))     ; +123
                           (cis-poke-bytes #o2410 '(#x45 #x6C))     ; +456
                           (setf (aref (pdp11-r cpu) 0) (logior (ash 6 12) 3) (aref (pdp11-r cpu) 1) #o2400
                                 (aref (pdp11-r cpu) 2) (logior (ash 6 12) 3) (aref (pdp11-r cpu) 3) #o2410)))))
  (cis-check "addp 456+123=579" (cis-peek-bytes #o2410 2) '(#x57 #x9C))
  (cis-check "addp cc 0" (logand (pdp11-psw c) #o17) 0))

(let ((c (cis-run :pdp1144c '((subp) (halt))
                  :setup (lambda (cpu)
                           (cis-poke-bytes #o2400 '(#x50 #x0C))     ; +500
                           (cis-poke-bytes #o2410 '(#x12 #x5C))     ; +125
                           (setf (aref (pdp11-r cpu) 0) (logior (ash 6 12) 3) (aref (pdp11-r cpu) 1) #o2400
                                 (aref (pdp11-r cpu) 2) (logior (ash 6 12) 3) (aref (pdp11-r cpu) 3) #o2410)))))
  (cis-check "subp 125-500=-375" (cis-peek-bytes #o2410 2) '(#x37 #x5D))
  (cis-check "subp cc N" (logand (pdp11-psw c) #o17) #o10))

(let ((c (cis-run :pdp1144c '((addpi) (.word #o2000 #o2004 #o2010)
                              (subpi) (.word #o2000 #o2010 #o2014) (halt))
                  :setup (lambda (cpu)
                           (declare (ignore cpu))
                           (cis-poke-bytes #o2400 '(#x09 #x9C))     ; +99
                           (cis-poke-bytes #o2410 '(#x00 #x1C))     ; +1
                           (mem-write 16 #o2000 (logior (ash 6 12) 3) :le) (mem-write 16 #o2002 #o2400 :le)
                           (mem-write 16 #o2004 (logior (ash 6 12) 3) :le) (mem-write 16 #o2006 #o2410 :le)
                           (mem-write 16 #o2010 (logior (ash 6 12) 3) :le) (mem-write 16 #o2012 #o2420 :le)
                           (mem-write 16 #o2014 (logior (ash 6 12) 3) :le) (mem-write 16 #o2016 #o2430 :le)))))
  (cis-check "addpi 1+99=100" (cis-peek-bytes #o2420 2) '(#x10 #x0C))
  (cis-check "subpi 100-99=001" (cis-peek-bytes #o2430 2) '(#x00 #x1C))
  (cis-check "subpi cc 0" (logand (pdp11-psw c) #o17) 0))

(let ((c (cis-run :pdp1144c '((cmpp) (halt))
                  :setup (lambda (cpu)
                           (cis-poke-bytes #o2400 '(#x20 #x0C))
                           (cis-poke-bytes #o2410 '(#x10 #x0C))
                           (setf (aref (pdp11-r cpu) 0) (logior (ash 6 12) 3) (aref (pdp11-r cpu) 1) #o2400
                                 (aref (pdp11-r cpu) 2) (logior (ash 6 12) 3) (aref (pdp11-r cpu) 3) #o2410)))))
  (cis-check "cmpp 200 > 100 -> 0" (logand (pdp11-psw c) #o17) 0))

(let ((c (cis-run :pdp1144c '((cmppi) (.word #o2000 #o2004) (halt))
                  :setup (lambda (cpu)
                           (declare (ignore cpu))
                           (cis-poke-bytes #o2400 '(#x10 #x0D))
                           (cis-poke-bytes #o2410 '(#x05 #x0D))
                           (mem-write 16 #o2000 (logior (ash 6 12) 3) :le) (mem-write 16 #o2002 #o2400 :le)
                           (mem-write 16 #o2004 (logior (ash 6 12) 3) :le) (mem-write 16 #o2006 #o2410 :le)))))
  (cis-check "cmppi -100 < -50 -> N" (logand (pdp11-psw c) #o17) #o10))

;; MULP (including >64-bit 21-digit product!), MULPI
(let ((c (cis-run :pdp1144c '((mulp) (halt))
                  :setup (lambda (cpu)
                           ;; 10^10 * 10^10 = 10^20 (21 digits -> 11 bytes, > 64 bits!)
                           (cis-poke-bytes #o2400 '(#x10 #x00 #x00 #x00 #x00 #x0C)) ; 11 digits = 10^10
                           (cis-poke-bytes #o2420 '(#x10 #x00 #x00 #x00 #x00 #x0D)) ; 11 digits = -10^10
                           (setf (aref (pdp11-r cpu) 0) (logior (ash 6 12) 11) (aref (pdp11-r cpu) 1) #o2400
                                 (aref (pdp11-r cpu) 2) (logior (ash 6 12) 11) (aref (pdp11-r cpu) 3) #o2420
                                 (aref (pdp11-r cpu) 4) (logior (ash 6 12) 21) (aref (pdp11-r cpu) 5) #o2440)))))
  (cis-check "mulp 10^10 * -10^10 = -10^20" (cis-peek-bytes #o2440 11)
             '(#x10 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x0D))
  (cis-check "mulp 21-digit cc N" (logand (pdp11-psw c) #o17) #o10))

(let ((c (cis-run :pdp1144c '((mulpi) (.word #o2000 #o2004 #o2010) (halt))
                  :setup (lambda (cpu)
                           (declare (ignore cpu))
                           (cis-poke-bytes #o2400 '(#x01 #x2C))     ; +12
                           (cis-poke-bytes #o2410 '(#x03 #x4C))     ; +34
                           (mem-write 16 #o2000 (logior (ash 6 12) 3) :le) (mem-write 16 #o2002 #o2400 :le)
                           (mem-write 16 #o2004 (logior (ash 6 12) 3) :le) (mem-write 16 #o2006 #o2410 :le)
                           (mem-write 16 #o2010 (logior (ash 6 12) 3) :le) (mem-write 16 #o2012 #o2420 :le)))))
  (cis-check "mulpi 34*12=408" (cis-peek-bytes #o2420 2) '(#x40 #x8C))
  (cis-check "mulpi cc 0" (logand (pdp11-psw c) #o17) 0))

;; DIVP, DIVPI (normal + divide by zero -> V=1, C=1, dst untouched)
(let ((c (cis-run :pdp1144c '((divp) (halt))
                  :setup (lambda (cpu)
                           (cis-poke-bytes #o2400 '(#x00 #x7D))     ; -7
                           (cis-poke-bytes #o2410 '(#x10 #x0C))     ; +100
                           (setf (aref (pdp11-r cpu) 0) (logior (ash 6 12) 3) (aref (pdp11-r cpu) 1) #o2400
                                 (aref (pdp11-r cpu) 2) (logior (ash 6 12) 3) (aref (pdp11-r cpu) 3) #o2410
                                 (aref (pdp11-r cpu) 4) (logior (ash 6 12) 3) (aref (pdp11-r cpu) 5) #o2420)))))
  (cis-check "divp 100 / -7 = -14" (cis-peek-bytes #o2420 2) '(#x01 #x4D))
  (cis-check "divp cc N" (logand (pdp11-psw c) #o17) #o10))

(let ((c (cis-run :pdp1144c '((divpi) (.word #o2000 #o2004 #o2010) (halt))
                  :setup (lambda (cpu)
                           (declare (ignore cpu))
                           (cis-poke-bytes #o2400 '(#x00 #x0C))     ; 0
                           (cis-poke-bytes #o2410 '(#x10 #x0C))     ; 100
                           (cis-poke-bytes #o2420 '(#x99 #x9C))     ; sentinel
                           (mem-write 16 #o2000 (logior (ash 6 12) 3) :le) (mem-write 16 #o2002 #o2400 :le)
                           (mem-write 16 #o2004 (logior (ash 6 12) 3) :le) (mem-write 16 #o2006 #o2410 :le)
                           (mem-write 16 #o2010 (logior (ash 6 12) 3) :le) (mem-write 16 #o2012 #o2420 :le)))))
  (cis-check "divpi /0 keeps dst" (cis-peek-bytes #o2420 2) '(#x99 #x9C))
  (cis-check "divpi /0 cc V C" (logand (pdp11-psw c) #o17) #o3))

;; ASHP, ASHPI, CVTLP, CVTPL, CVTLPI, CVTPLI
(let ((c (cis-run :pdp1144c '((ashp) (halt))
                  :setup (lambda (cpu)
                           (cis-poke-bytes #o2400 '(#x03 #x45 #x6C)) ; 5 digits = 03456
                           ;; right shift 1 (-1 = #xFF) round 5 -> 346
                           (setf (aref (pdp11-r cpu) 0) (logior (ash 6 12) 5) (aref (pdp11-r cpu) 1) #o2400
                                 (aref (pdp11-r cpu) 2) (logior (ash 6 12) 3) (aref (pdp11-r cpu) 3) #o2410
                                 (aref (pdp11-r cpu) 4) #x05FF)))))
  (cis-check "ashp 3456 >> 1 round 5 = 346" (cis-peek-bytes #o2410 2) '(#x34 #x6C))
  (cis-check "ashp cc 0" (logand (pdp11-psw c) #o17) 0))

(let ((c (cis-run :pdp1144c '((ashpi) (.word #o2000 #o2004 #x0001) (halt))
                  :setup (lambda (cpu)
                           (declare (ignore cpu))
                           (cis-poke-bytes #o2400 '(#x04 #x5C))     ; +45
                           (mem-write 16 #o2000 (logior (ash 6 12) 3) :le) (mem-write 16 #o2002 #o2400 :le)
                           (mem-write 16 #o2004 (logior (ash 6 12) 3) :le) (mem-write 16 #o2006 #o2410 :le)))))
  (cis-check "ashpi 45 << 1 = 450" (cis-peek-bytes #o2410 2) '(#x45 #x0C))
  (cis-check "ashpi cc 0" (logand (pdp11-psw c) #o17) 0))

(let ((c (cis-run :pdp1144c '((cvtlp) (cvtpl) (halt))
                  :setup (lambda (cpu)
                           ;; -2147483648 (#x80000000) into 10-digit packed, then back to long!
                           (setf (aref (pdp11-r cpu) 0) (logior (ash 6 12) 10)
                                 (aref (pdp11-r cpu) 1) #o2400
                                 (aref (pdp11-r cpu) 2) #x8000
                                 (aref (pdp11-r cpu) 3) #x0000)))))
  (cis-check "cvtlp INT32_MIN" (cis-peek-bytes #o2400 6) '(#x02 #x14 #x74 #x83 #x64 #x8D))
  (cis-check "cvtpl INT32_MIN hi" (aref (pdp11-r c) 2) #x8000)
  (cis-check "cvtpl INT32_MIN lo" (aref (pdp11-r c) 3) #x0000)
  (cis-check "cvtpl INT32_MIN cc N (no V)" (logand (pdp11-psw c) #o17) #o10))

(let ((c (cis-run :pdp1144c '((cvtlpi) (.word #o2000 #o2440) (cvtpli) (.word #o2000 #o2444) (halt))
                  :setup (lambda (cpu)
                           (declare (ignore cpu))
                           ;; +123456789 = #x075BCD15
                           (mem-write 16 #o2000 (logior (ash 6 12) 9) :le) (mem-write 16 #o2002 #o2400 :le)
                           (mem-write 16 #o2440 #x075B :le) (mem-write 16 #o2442 #xCD15 :le)))))
  (cis-check "cvtlpi 123456789" (cis-peek-bytes #o2400 5) '(#x12 #x34 #x56 #x78 #x9C))
  (cis-check "cvtpli hi" (mem-read 16 #o2444 :le) #x075B)
  (cis-check "cvtpli lo" (mem-read 16 #o2446 :le) #xCD15)
  (cis-check "cvtpli cc 0" (logand (pdp11-psw c) #o17) 0))

;; ---- 6. Trap behavior on models without CIS & PDP-11/60 microcode --------------------

(cis-setup-vectors)

;; CIS opcodes trap to vector 10 on non-CIS models (:j11, :lsi11, :pdp1170)
(dolist (m '(:j11 :lsi11 :pdp1170))
  (let ((c (cis-step-n m '((.word #o076030)) 2))) ; MOVC
    (cis-check (format nil "~A MOVC traps to 10" m) (pdp11-pc c) #o5010))
  (let ((c (cis-step-n m '((.word #o076070)) 2))) ; ADDP
    (cis-check (format nil "~A ADDP traps to 10" m) (pdp11-pc c) #o5010)))

;; PDP-11/60 microcode: LDUB loads UBR in kernel mode, traps to 10 in user mode; MED & XFC trap to 10
(let ((c (cis-run :pdp1160 '((mov (imm #o1234) r0) (ldub) (halt)))))
  (cis-check "pdp1160 ldub kernel sets ubr" (pdp11-ubr c) #o1234))

(let ((c (cis-step-n :pdp1160 '((ldub)) 2
                     :setup (lambda (cpu) (pdp1160-set-psw cpu #o140000))))) ; user mode
  (cis-check "pdp1160 ldub user traps to 10" (pdp11-pc c) #o5010))

(let ((c (cis-step-n :pdp1160 '((med)) 2)))
  (cis-check "pdp1160 med traps to 10" (pdp11-pc c) #o5010))

(let ((c (cis-step-n :pdp1160 '((xfc 7)) 2)))
  (cis-check "pdp1160 xfc traps to 10" (pdp11-pc c) #o5010))

;; 170003 (LDUB word) on non-11/60 models: FP11 illegal (vector 244, FEC=2) on :j11, vector 10 on :pdp1134
(let ((c (cis-step-n :j11 '((.word #o170003)) 2)))
  (cis-check "j11 170003 traps to 244" (pdp11-pc c) #o5244)
  (cis-check "j11 170003 FEC=2" (pdp11-fec c) 2))

(let ((c (cis-step-n :pdp1134 '((.word #o170003)) 2)))
  (cis-check "pdp1134 170003 traps to 10" (pdp11-pc c) #o5010))

;; ---- 7. FP11 and FIS cost table coverage ---------------------------------------------

(let ((missing-costs 0))
  (dolist (op '(fadd fsub fmul fdiv))
    (unless (pdp11-insn-cost-units :lsi11kev op) (incf missing-costs)))
  (dolist (m '(:pdp1134f :pdp1145f :pdp1170f :j11))
    (dolist (op '(cfcc setf setd seti setl ldfps stfps stst clrf tstf absf negf
                  ldf stf addf subf mulf divf cmpf modf stexp ldexp ldcif stcfi ldcff stcff))
      (unless (pdp11-insn-cost-units m op) (incf missing-costs))))
  (cis-check "missing FP11/FIS cost rows" missing-costs 0))

(format t "pdp11_cis: ~D checks, ~D wrong~%" *cis-checks* *cis-wrong*)
(unless (= *cis-wrong* 0) (error "pdp11_cis: ~D wrong" *cis-wrong*))
