;;;; indbr.lisp - indirect branches that miss their exit's cells go on through block.lisp's table, A64 on x86-64.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A loop of 200 rounds: four BL to one routine, whose RET goes back to
;;;; four call sites, and a BR through a jump table (a post-indexed load
;;;; from a table of the four cases, in an order that is not a cycle of
;;;; two). Each RET and BR has more targets than its exit's two cells, so
;;;; without the table probe (define-rec-guest :probe, emit.lisp's
;;;; rec-emit-link) each miss returns to the run loop. The test runs the
;;;; loop interpreted (a64-run) and recompiled (rec-run), whole and in
;;;; small budgets, and compares the registers, the pc and the count; it
;;;; prints the runs the loop entered from C, those that went on through
;;;; a link, and the exits that went on through the probe. Then the
;;;; routine's code is written over and said gone (Horizon's
;;;; OS-CODE-GONE): the next run's RET must reach the new routine, not a
;;;; block of the old one that a probe or a cell could still name.
;;;; A block goes on past a B or a BL in its page, so it holds addresses
;;;; outside its straight range: a run with one of those to stop at stops
;;;; there, at the routine and at the loop's join. Such a block ends with
;;;; its page: a jump to a page's last word, and the next page's first is
;;;; an address to stop at, and code that is written over.
;;;; A branch over a few words and the two ways' join are one block, longer
;;;; than either way: a run with an address to stop at in the block after it
;;;; stops there, whichever way it went.

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +org+ #x8000000 "the code's address")
  (defconstant +rounds+ 200 "the loop's rounds"))
(defconstant +data+ #x9000000 "the jump table's address (X27)")
(defconstant +none+ #xFFFFFFFFFFFFFFFF "no stop address")

(defmacro define-loop-words ()
  "the program's words, made when the test is built: word I at +org+ + 4 I"
  (flet ((w (name &rest fields) (apply #'isa-encode 'isa.a64::a64 name fields))
         (rel (from to bits) (ldb (byte bits 0) (- to from))))
    (let ((words
            (list (w 'isa.a64::movz-64 :rd 19 :imm16 +rounds+ :hw 0)                     ; 0  rounds
                  (w 'isa.a64::movz-64 :rd 27 :imm16 (ldb (byte 16 0) +data+) :hw 0)     ; 1  the table
                  (w 'isa.a64::movk-64 :rd 27 :imm16 (ldb (byte 16 16) +data+) :hw 1)    ; 2
                  (w 'isa.a64::bl :imm26 (rel 3 20 26))                                  ; 3  loop: call g (site 1)
                  (w 'isa.a64::bl :imm26 (rel 4 20 26))                                  ; 4  site 2
                  (w 'isa.a64::bl :imm26 (rel 5 20 26))                                  ; 5  site 3
                  (w 'isa.a64::bl :imm26 (rel 6 20 26))                                  ; 6  site 4
                  (w 'isa.a64::ldr-64-post :rt 1 :rn 27 :imm9 8)                         ; 7  x1 = the next case
                  (w 'isa.a64::br :rn 1)                                                 ; 8  the jump table
                  (w 'isa.a64::add-addsub-imm-64 :rd 5 :rn 5 :imm12 1 :sh 0)             ; 9  case 0
                  (w 'isa.a64::b-uncond :imm26 (rel 10 17 26))                           ; 10
                  (w 'isa.a64::add-addsub-imm-64 :rd 6 :rn 6 :imm12 1 :sh 0)             ; 11 case 1
                  (w 'isa.a64::b-uncond :imm26 (rel 12 17 26))                           ; 12
                  (w 'isa.a64::add-addsub-imm-64 :rd 7 :rn 7 :imm12 1 :sh 0)             ; 13 case 2
                  (w 'isa.a64::b-uncond :imm26 (rel 14 17 26))                           ; 14
                  (w 'isa.a64::add-addsub-imm-64 :rd 8 :rn 8 :imm12 1 :sh 0)             ; 15 case 3
                  (w 'isa.a64::b-uncond :imm26 (rel 16 17 26))                           ; 16
                  (w 'isa.a64::sub-addsub-imm-64 :rd 19 :rn 19 :imm12 1 :sh 0)           ; 17 join
                  (w 'isa.a64::cbnz-64 :rt 19 :imm19 (rel 18 3 19))                      ; 18
                  (w 'isa.a64::brk :imm16 0)                                             ; 19 the end
                  (w 'isa.a64::add-addsub-imm-64 :rd 4 :rn 4 :imm12 1 :sh 0)             ; 20 g
                  (w 'isa.a64::ret :rn 30))))                                            ; 21
      `(progn
         (defconstant +nwords+ ,(length words))
         (defconstant +g-other+ ,(w 'isa.a64::add-addsub-imm-64 :rd 4 :rn 4 :imm12 2 :sh 0)
           "g's first word written over: x4 += 2")
         (declaim (type (simple-array u32 (,(length words))) *loop-words*))
         (defparameter *loop-words*
           (make-array ,(length words) :element-type '(unsigned-byte 32) :initial-contents ',words))))))

(define-loop-words)

;; two jumps to a page's last word, from two words before it and from far before it, an ADD there, and an ADD and a RET
;; in the next page
(defconstant +page+ (+ +org+ #x2000) "the next page")
(defconstant +near+ (- +page+ 12) "the first jump")
(defconstant +far+ (- +page+ #xF00) "the second jump")
(defconstant +fork+ (+ +org+ #x3000) "a branch on X0 over four words, and the two ways' join")
(defconstant +after+ (+ +org+ #x4000) "the block after it, two words long: fewer than either way leaves out")
(defmacro edge-word (name &rest fields)
  "the word of the instruction NAME of FIELDS, made when the test is built"
  (apply #'isa-encode 'isa.a64::a64 name fields))

(declaim (type isa.a64::a64 *a* *b*))
(defvar *a* (isa.a64::make-a64))
(defvar *b* (isa.a64::make-a64))

(defun load-code (g)
  "the program, with G as g's first word"
  (declare (type u32 g))
  (dotimes (i +nwords+) (host-wmem-write32 (+ +org+ (* 4 i)) (aref *loop-words* i)))
  (host-wmem-write32 (+ +org+ (* 4 20)) g))

(defun init (cpu)
  "the state the loop starts from, and the jump table: round R's case (3R + R/4) mod 4"
  (declare (type isa.a64::a64 cpu))
  (dotimes (i 32) (setf (aref (isa.a64::a64-x cpu) i) 0))
  (setf (isa.a64::a64-nzcv cpu) 0 (isa.a64::a64-fpcr cpu) 0 (isa.a64::a64-fpsr cpu) 0
        (isa.a64::a64-pc cpu) +org+ (isa.a64::a64-npc cpu) +org+ (isa.a64::a64-exc cpu) 0
        (isa.a64::a64-excl-on cpu) 0)
  (dotimes (r +rounds+)
    (let ((case-at (+ +org+ (* 4 (+ 9 (* 2 (mod (+ (* 3 r) (floor r 4)) 4)))))))
      (declare (type u64 case-at))
      (host-wmem-write32 (+ +data+ (* 8 r)) (ldb (byte 32 0) case-at))
      (host-wmem-write32 (+ +data+ (* 8 r) 4) (ldb (byte 32 32) case-at)))))

(defun same-p (a b)
  (declare (type isa.a64::a64 a b))
  (let ((ok t))
    (dotimes (i 32)
      (unless (= (aref (isa.a64::a64-x a) i) (aref (isa.a64::a64-x b) i))
        (setq ok nil)
        (host-write-string " x") (host-write-dec i) (host-write-string " ")
        (host-write-udec (aref (isa.a64::a64-x a) i)) (host-write-string "/")
        (host-write-udec (aref (isa.a64::a64-x b) i))))
    (and ok (= (isa.a64::a64-pc a) (isa.a64::a64-pc b)) (= (isa.a64::a64-exc a) (isa.a64::a64-exc b)))))

(declaim (type u64 *entered* *linked* *probed*))
(defparameter *entered* 0)
(defparameter *linked* 0)
(defparameter *probed* 0)

(defun counts-mark ()
  (setq *entered* (rec-entered) *linked* (rec-linked) *probed* (rec-probed))
  nil)

(defun counts-say ()
  (host-write-string ", entered from the run loop ") (host-write-udec (- (rec-entered) *entered*))
  (host-write-string ", went on through a link ") (host-write-udec (- (rec-linked) *linked*))
  (host-write-string ", through the table ") (host-write-udec (- (rec-probed) *probed*))
  nil)

(defun loop-one (budget)
  "the loop interpreted, then recompiled in runs of at most BUDGET instructions -> 0 when alike"
  (declare (type u32 budget))
  (let ((na 0) (nb 0))
    (declare (type u32 na nb))
    (init *a*)
    (setq na (a64-run *a* +none+ 100000))
    (init *b*)
    (counts-mark)
    (loop
      (when (or (/= (isa.a64::a64-exc *b*) 0) (>= nb 100000)) (return))
      (setq nb (+ nb (rec-run *b* +none+ budget))))
    (host-write-string "loop, budget ") (host-write-dec budget) (host-write-string ": ")
    (host-write-dec na) (host-write-string " run, x4 ") (host-write-udec (aref (isa.a64::a64-x *a*) 4))
    (host-write-string " cases ") (host-write-udec (aref (isa.a64::a64-x *a*) 5)) (host-write-string " ")
    (host-write-udec (aref (isa.a64::a64-x *a*) 6)) (host-write-string " ")
    (host-write-udec (aref (isa.a64::a64-x *a*) 7)) (host-write-string " ")
    (host-write-udec (aref (isa.a64::a64-x *a*) 8))
    (counts-say)
    (let ((ok (and (= na nb) (same-p *a* *b*))))
      (host-write-string (if ok " same" " DIFFER"))
      (host-newline)
      (if ok 0 1))))

(defun start-at (cpu pc way)
  "INIT, with PC the first instruction, WAY in X0 and the loop's end where a RET goes"
  (declare (type isa.a64::a64 cpu) (type u64 pc way))
  (init cpu)
  (setf (aref (isa.a64::a64-x cpu) 0) way
        (isa.a64::a64-pc cpu) pc (isa.a64::a64-npc cpu) pc (aref (isa.a64::a64-x cpu) 30) (+ +org+ (* 4 19)))
  nil)

(defun stop-one (label start way stop)
  "the first run from START, with WAY in X0, to STOP, interpreted and recompiled -> 0 when both stand there alike"
  (declare (type u64 start way stop))
  (let ((na 0) (nb 0))
    (declare (type u32 na nb))
    (start-at *a* start way)
    (setq na (a64-run *a* stop 100000))
    (start-at *b* start way)
    (loop
      (when (or (= (isa.a64::a64-pc *b*) stop) (/= (isa.a64::a64-exc *b*) 0) (>= nb 100000)) (return))
      (setq nb (+ nb (rec-run *b* stop (- 100000 nb)))))
    (host-write-string label) (host-write-string ": ") (host-write-dec na) (host-write-string " run, ")
    (host-write-dec nb) (host-write-string " recompiled")
    (let ((ok (and (= na nb) (= (isa.a64::a64-pc *b*) stop) (same-p *a* *b*))))
      (host-write-string (if ok " same" " DIFFER"))
      (host-newline)
      (if ok 0 1))))

(defun edge-run (start)
  "the code from the jump at START to its end -> what its ADD in the next page made of X5"
  (declare (type u64 start))
  (start-at *b* start 0)
  (os.horizon.kernel::os-run *b* 100)
  (aref (isa.a64::a64-x *b*) 5))

(defun edge-one (label start)
  "a trace that reaches its page's end from the jump at START: a stop at the next page's first word, and that word
   written over and said gone -> how many of the two are wrong"
  (declare (type u64 start))
  (let ((bad 0) (first 0) (then 0))
    (declare (type u32 bad) (type u64 first then))
    (host-wmem-write32 +page+ (edge-word isa.a64::add-addsub-imm-64 :rd 5 :rn 5 :imm12 1 :sh 0))
    (os.horizon.kernel::os-code-gone +page+ 4)
    (setq bad (stop-one label start 0 +page+) first (edge-run start))
    (host-wmem-write32 +page+ (edge-word isa.a64::add-addsub-imm-64 :rd 5 :rn 5 :imm12 2 :sh 0))
    (os.horizon.kernel::os-code-gone +page+ 4)
    (setq then (edge-run start))
    (host-write-string "  the next page written over and gone: x5 ") (host-write-udec first)
    (host-write-string " then ") (host-write-udec then) (host-newline)
    (if (and (= first 1) (= then 2)) bad (+ bad 1))))

(defun fork-one (label way)
  "the fork taken by WAY and on into the next block, once with nowhere to stop, so that its exits name that block, then
   with a stop at that block's second word -> 0 when the run stops there"
  (declare (type u64 way))
  (start-at *b* +fork+ way)
  (loop
    (when (/= (isa.a64::a64-exc *b*) 0) (return))
    (rec-run *b* +none+ 1000))
  (stop-one label +fork+ way (+ +after+ 4)))

(defun gone-one ()
  "g written over and said gone between two runs of OS-RUN: the second's RET reaches the new g -> 0 when it does"
  (load-code (aref *loop-words* 20))
  (init *b*)
  (os.horizon.kernel::os-run *b* 100000)
  (let ((first (aref (isa.a64::a64-x *b*) 4)))
    (declare (type u64 first))
    (load-code +g-other+)
    (os.horizon.kernel::os-code-gone (+ +org+ (* 4 20)) 8)
    (init *b*)
    (counts-mark)
    (os.horizon.kernel::os-run *b* 100000)
    (host-write-string "g written over and gone: x4 ") (host-write-udec first) (host-write-string " then ")
    (host-write-udec (aref (isa.a64::a64-x *b*) 4))
    (counts-say)
    (host-newline)
    (if (and (= first (* 4 +rounds+)) (= (aref (isa.a64::a64-x *b*) 4) (* 8 +rounds+))) 0 1)))

(define-entry main "main" ()
  (host-wmem-reserve 39)
  (rec-reset)
  (load-code (aref *loop-words* 20))
  (host-wmem-write32 +far+ (edge-word isa.a64::b-uncond :imm26 959))
  (host-wmem-write32 +near+ (edge-word isa.a64::b-uncond :imm26 2))
  (host-wmem-write32 (- +page+ 4) (edge-word isa.a64::add-addsub-imm-64 :rd 4 :rn 4 :imm12 1 :sh 0))
  (host-wmem-write32 (+ +page+ 4) (edge-word isa.a64::ret :rn 30))
  (host-wmem-write32 +fork+ (edge-word isa.a64::cbz-64 :rt 0 :imm19 5))
  (dotimes (k 3)
    (host-wmem-write32 (+ +fork+ 4 (* 4 k)) (edge-word isa.a64::add-addsub-imm-64 :rd 4 :rn 4 :imm12 1 :sh 0))
    (host-wmem-write32 (+ +fork+ 20 (* 4 k)) (edge-word isa.a64::add-addsub-imm-64 :rd 5 :rn 5 :imm12 1 :sh 0)))
  (host-wmem-write32 (+ +fork+ 16) (edge-word isa.a64::b-uncond :imm26 4))
  (host-wmem-write32 (+ +fork+ 32) (edge-word isa.a64::add-addsub-imm-64 :rd 6 :rn 6 :imm12 1 :sh 0))
  (host-wmem-write32 (+ +fork+ 36) (edge-word isa.a64::b-uncond :imm26 1015))
  (host-wmem-write32 +after+ (edge-word isa.a64::add-addsub-imm-64 :rd 7 :rn 7 :imm12 1 :sh 0))
  (host-wmem-write32 (+ +after+ 4) (edge-word isa.a64::ret :rn 30))
  (let ((bad 0) (p0 (rec-probed)) (e0 (rec-entered)))
    (declare (type u32 bad) (type u64 p0 e0))
    ;; the first run translates every block and fills the cells; the second runs through them, its indirect
    ;; exits' third and fourth targets through the table
    (setq bad (+ bad (loop-one 100000)))
    (setq e0 (rec-entered) p0 (rec-probed))
    (setq bad (+ bad (loop-one 100000)))
    (let ((entered (- (rec-entered) e0)) (probed (- (rec-probed) p0)))
      (declare (type u64 entered probed))
      ;; the whole loop is one run when every miss goes on through the table
      (unless (and (= entered 1) (> probed 0))
        (host-write-string "FAIL: the warm loop entered from the run loop ") (host-write-udec entered)
        (host-write-string " time(s), through the table ") (host-write-udec probed) (host-newline)
        (setq bad (+ bad 1))))
    (dotimes (k 3) (setq bad (+ bad (loop-one (+ 3 (* 4 k))))))
    (setq bad (+ bad (stop-one "to the routine" +org+ 0 (+ +org+ (* 4 20)))))
    (setq bad (+ bad (stop-one "to the join" +org+ 0 (+ +org+ (* 4 17)))))
    (setq bad (+ bad (edge-one "to the next page, from near its start" +near+)))
    (setq bad (+ bad (edge-one "to the next page, from far before it" +far+)))
    (setq bad (+ bad (fork-one "past a fork, by the jump" 0)))
    (setq bad (+ bad (fork-one "past a fork, straight on" 1)))
    (setq bad (+ bad (gone-one)))
    (if (= bad 0) 0 1)))

#-ctil (main)
