;; The SPU's single-precision multiply-adds in a loop, recompiled, timed (`ninja rec_spubench`, bench.cmake): a
;; measure of the code the build's selection gives them, not a test. A short run interpreted and recompiled from
;; the same state must end the same ("DIFFER" fails it); then two long runs, recompiled alone, are timed in host
;; timebase ticks (79.8 MHz): one whose values soon are the greatest single, and one of ordinary values.
(in-package :rec)

(defun lv2-syscall (cpu) (declare (type ppu cpu) (ignore cpu)) nil)
(defun hle-trap (cpu index) (declare (type ppu cpu) (ignore cpu index)) nil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun sublis-spu (x)
    (cond ((and x (symbolp x) (not (keywordp x))) (intern (symbol-name x) :isa.spu))
          ((consp x) (cons (sublis-spu (car x)) (sublis-spu (cdr x))))
          (t x))))

(defmacro defprogram (name origin &rest program)
  (let ((w (isa.spu:spu-assemble (sublis-spu program) :origin origin)))
    `(progn (eval-when (:compile-toplevel :load-toplevel :execute) (setf (get ',name 'words) ,(length w)))
            (declaim (type (simple-array u32 (,(length w))) ,name))
            (defparameter ,name (make-array ,(length w) :element-type '(unsigned-byte 32) :initial-contents ',w)))))

(defmacro defloop (name hi lo &optional (last 2))
  "NAME: a loop of HI:LO laps (ILHU, IOHL) over fma, fms, fnms, fa and fm on 1, 1.5 and 0.25. Register LAST takes the lap's
   last value: 2, where the next lap starts from it and all but the first few are at the greatest single, which no plan
   but the exact one takes; another, and every lap is one of ordinary values"
  `(defprogram ,name 0
     (ilhu 1 ,hi) (iohl 1 ,lo) (ilhu 2 #x3F80) (ilhu 3 #x3FC0) (ilhu 4 #x3E80)
     top (fma 5 2 3 4) (fms 6 5 3 4) (fnms 7 6 3 4) (fma 8 7 2 3) (fms 9 8 2 4) (fnms 10 9 3 2)
     (fa 11 10 2) (fm 12 11 3) (fma ,last 12 4 3)
     (ai 1 1 -1) (brnz 1 top) (stop 1)))

(defloop *short* 0 100)
(defloop *long* #x0003 #x0D40)            ; 200000 laps
(defloop *ordinary* #x0003 #x0D40 13)

(declaim (type isa.spu:spu *ref* *rec* *zero*))
(defparameter *ref* (isa.spu:make-spu))
(defparameter *rec* (isa.spu:make-spu))
(defparameter *zero* (isa.spu:make-spu))

(defmacro load-program (cpu words)
  (let ((n (get words 'words)))
    `(progn (dotimes (i ,n) (isa.spu:spu-ls-store ,cpu (* 4 i) 4 (aref ,words i)))
            (lcode-wrote 0 0 ,(* 4 n)))))

(defmacro timed (what words)
  "run WORDS (DEFPROGRAM) recompiled and say WHAT, the instructions and the time"
  `(progn
     (spu-mirror-copy *rec* *zero*)
     (load-program *rec* ,words)
     (isa.spu:spu-start *rec* 0)
     (let* ((t0 (isa.ppc::host-timebase)) (n (spu-rec-run *rec* 0 10000000)) (t1 (isa.ppc::host-timebase)))
       (host-write-string ,what) (host-write-udec n)
       (host-write-string " instructions, ") (host-write-udec (floor (* (- t1 t0) 1000) 79800000))
       (host-write-string " ms, stop ") (host-write-hex (isa.spu:spu-stop-code *rec*) 4) (host-newline))))

(define-entry main "main" ()
  (spu-rec-set-lockstep 0)
  (spu-mirror-copy *ref* *zero*) (spu-mirror-copy *rec* *zero*)
  (load-program *ref* *short*) (load-program *rec* *short*)
  (isa.spu:spu-start *ref* 0) (isa.spu:spu-start *rec* 0)
  (let ((a (isa.spu:spu-run *ref* 100000)) (b (spu-rec-run *rec* 0 100000)))
    (host-write-string "100 laps, interpreted and recompiled: ") (host-write-udec a)
    (host-write-string (if (and (= a b) (spu-mirror-same *rec* *ref*)) " instructions, same" " DIFFER"))
    (host-newline))
  (timed "200000 laps recompiled: " *long*)
  (timed "200000 laps of ordinary values recompiled: " *ordinary*))
