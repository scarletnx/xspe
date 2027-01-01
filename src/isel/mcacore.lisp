;;;; mcacore.lisp - MCA's analytic DAG price (mca.lisp), in the static subset: an engine.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The parts of mca.lisp that price a block from its instructions alone, with no cycle loop: the
;;;; load of each port (MCAG-PRESSURE), the critical path (MCAG-LATENCY), the registers of each class
;;;; live at once (MCAG-LIVE) and the DAG's price with the spills past the registers (MCAG-DAG). The
;;;; steps and the float types are those of the Lisp they replace (after ucas's src/x86mca.c
;;;; [UCAS]): an instruction's latency and reciprocal throughput are single floats, the sums and the
;;;; bounds double floats, in the same order, so the prices are the same to the bit.
;;;;
;;;; This file is an engine (docs/ctil.md, "Engines"). ctil lowers the entries (MCAG-...) to C and runs
;;;; that C in their place; ECL runs this Lisp. Entries take and give integers only: a float goes in
;;;; and out as its IEEE bits. mca.lisp's MCA-DAG-COST, MCA-PRESSURE, MCA-LATENCY-BOUND and MCA-LIVE-OF
;;;; give the entries the instructions and read the answers back.
;;;;
;;;; Why an engine: the x86-64 cover prices each candidate with MCA-DAG-COST, and the SPU's float
;;;; instructions give DAGs of up to 5416 x86 instructions. As evaluated Lisp the price was 21.6 s of
;;;; the 59 s of FMA's search, and FMA, FNMS and FMS set the floor of the SPU's plan search (ctil
;;;; --profile). An instruction is a row of fixed-size typed arrays here, its operands indices.
;;;;
;;;; An instruction: LAT and RTP (single floats), UOPS, PORTS (a mask), D0..D2 (the instructions whose
;;;; results it reads, -1 for none), C0..C2 (1: that operand is carried from the previous iteration),
;;;; NOP (1: no uops), CLASS (the register class of its result, 1 to 3; 0: not counted).

(in-package :isel)

;;; ---- capacities ---------------------------------------------------------------------------

;; Measured: the largest block MCA-DAG-COST prices in the SPU -> x86-64 search has 5416 instructions
;; (FMA's). A block past the capacity is an error of MCA-DAG-COST that names it.
(defconstant +mcak-insns+ 16384 "instructions of one block: 3 times 5416")
(defconstant +mcak-ports+ 12 "the execution ports a mask can name (mca.lisp's +MCA-MAXPORT+)")
(defconstant +mcak-cells+ 65536 "the critical path's cells: one per instruction of each iteration")
(defconstant +mcak-liters+ 160 "the iterations of a loop's critical path (mca.lisp's +MCA-LITERS+)")
(defconstant +mcak-lfrom+ 40 "the iteration a loop's steady state is measured from (+MCA-LFROM+)")
(defconstant +mcak-deps+ (* 3 +mcak-insns+))
(defconstant +mcak-needs+ (* 4 +mcak-insns+))
(defconstant +mcak-asks+ (* 2 +mcak-insns+))

(defconstant +mcak-classes+ 4 "LIVE's slots: the register classes 1 to 3 (0 unused)")
(defconstant +mcak-kids+ 3 "the operands of an instruction")
(defconstant +mcak-outs+ 5 "MCAG-DAG's prices: cost, latency, port, front end, uops")

(defconstant +mcak-full-insns+ 1 "more instructions than +MCAK-INSNS+")
(defconstant +mcak-full-cells+ 2 "a loop's iterations past +MCAK-CELLS+")

;;; ---- the store ----------------------------------------------------------------------------

(defstore mcakg *mcakg*
  (failed) (n)
  ;; the instructions
  (lat +mcak-insns+ single-float) (rtp +mcak-insns+ single-float)
  (uops +mcak-insns+ (signed-byte 32)) (ports +mcak-insns+ (unsigned-byte 64))
  (dep +mcak-deps+ (signed-byte 32))            ; instruction I's operand K at 3 * I + K
  (carried +mcak-deps+ (unsigned-byte 8))
  (nop +mcak-insns+ (unsigned-byte 8)) (cls +mcak-insns+ (unsigned-byte 8))
  ;; the load of the ports: the demands, each a mask of ports and its cycles
  (nk) (alive) (mk +mcak-asks+) (dm +mcak-asks+ double-float) (dn +mcak-asks+ (unsigned-byte 8))
  (pr +mcak-ports+ double-float)
  ;; the critical path: when each instruction of each iteration is done
  (tm +mcak-cells+ double-float)
  ;; the registers live at once: what each instruction's value needs (class C at 4 * I + C)
  (need +mcak-needs+ (signed-byte 32)) (seen +mcak-insns+ (unsigned-byte 8))
  (live +mcak-classes+ (signed-byte 32))
  (kn +mcak-kids+ (signed-byte 32)) (kh +mcak-kids+ (signed-byte 32))
  ;; the DAG's price: cost, latency, port, front end, uops
  (out +mcak-outs+ double-float) (busiest) (spills))

(defmacro mcakg (slot &optional (index nil index-p))
  "the store's counter SLOT, or element INDEX of its array SLOT"
  (let ((reader (intern (format nil "MCAKG-~A" slot) :isel)))
    (if index-p `(aref (,reader *mcakg*) ,index) `(,reader *mcakg*))))

;; the IEEE bits of a float, and the float of bits: an entry gives and takes integers only
(defun mcak-single (u)
  (declare (type u32 u))
  #+ctil (%bits-float u nil)
  #-ctil (si:bits-single-float u))

(defun mcak-double-bits (x)
  (declare (type double-float x))
  #+ctil (ldb (byte 64 0) (%float-bits x))
  #-ctil (ldb (byte 64 0) (si:double-float-bits x)))

;;; ---- the load of the ports ----------------------------------------------------------------

(defun mcak-unit-bound-p (i)
  "instruction I holds its first port for its reciprocal throughput (a divider, a unit that does
   not pipeline): mca.lisp's test, in single floats"
  (declare (type u32 i))
  (let ((rtp (mcakg rtp i)) (uops (mcakg uops i)) (np (logcount (mcakg ports i))))
    (and (>= rtp 2.0)
         (> (* rtp (float np 1.0)) (* 1.5 (float uops 1.0))))))

(defun mcak-ask (mask d)
  "the demand D (cycles) of the ports of MASK, added to an earlier one of the same mask"
  (declare (type u32 mask) (type double-float d))
  (when (and (> mask 0) (> d 0d0))
    (let ((j -1) (k (mcakg nk)))
      (dotimes (x k)
        (when (and (< j 0) (= (mcakg mk x) mask)) (setq j x)))
      (if (>= j 0)
          (setf (mcakg dm j) (+ (mcakg dm j) d))
          (setf (mcakg mk k) mask (mcakg dm k) d (mcakg dn k) 0 (mcakg nk) (1+ k))))
    (setf (mcakg alive) (logior (mcakg alive) mask)))
  0)

(defun mcak-set-demand (s)
  "the demand of the asks held in the set of ports S, of those not placed yet"
  (declare (type u32 s))
  (let ((d 0d0) (alive (mcakg alive)))
    (dotimes (j (mcakg nk))
      (when (and (= (mcakg dn j) 0) (= 0 (logandc2 (logand (mcakg mk j) alive) s)))
        (setq d (+ d (mcakg dm j)))))
    d))

(defun mcak-pressure ()
  "PR: the least load of each port a fractional spread of the uops can give (mca.lisp's
   MCA-PRESSURE): the densest set of ports sets the load of each of its ports, and the rest is spread
   again without it"
  (let ((n (mcakg n)) (all (- (ash 1 +mcak-ports+) 1)))
    (setf (mcakg nk) 0 (mcakg alive) 0)
    (dotimes (p +mcak-ports+) (setf (mcakg pr p) 0d0))
    (dotimes (i n)
      (let* ((ports (logand (mcakg ports i) all)) (np (logcount ports)))
        (when (and (= (mcakg nop i) 0) (> np 0))
          (if (mcak-unit-bound-p i)
              (progn (mcak-ask (logand ports (- ports)) (float (mcakg rtp i) 1d0))
                     (mcak-ask ports (float (- (mcakg uops i) 1) 1d0)))
              (let ((rn (* (mcakg rtp i) (float np 1.0))) (uo (float (mcakg uops i) 1.0)))
                (mcak-ask ports (float (if (> rn uo) rn uo) 1d0)))))))
    (loop while (> (mcakg alive) 0)
          do (let* ((alive (mcakg alive)) (best -1d0) (bs 0) (s alive))
               (loop while (> s 0)
                     do (let ((r (/ (mcak-set-demand s) (float (logcount s) 1d0))))
                          (when (or (> r (+ best 1d-9))
                                    (and (>= r (- best 1d-9)) (> (logcount s) (logcount bs))))
                            (setq best r bs s)))
                        (setq s (logand (1- s) alive)))
               (when (<= best 1d-9) (return))
               (dotimes (p +mcak-ports+)
                 (when (logbitp p bs) (setf (mcakg pr p) best)))
               (dotimes (j (mcakg nk))
                 (when (and (= (mcakg dn j) 0) (= 0 (logandc2 (logand (mcakg mk j) alive) bs)))
                   (setf (mcakg dn j) 1)))
               (setf (mcakg alive) (logandc2 alive bs))))
    0))

;;; ---- the critical path --------------------------------------------------------------------

(defun mcak-latency (loop-p)
  "the critical path in cycles (mca.lisp's MCA-LATENCY-BOUND): of the block, or with LOOP-P 1 the
   cycles of one iteration in the steady state of +MCAK-LITERS+; a negative double when the
   iterations are past +MCAK-CELLS+"
  (declare (type u32 loop-p))
  (let* ((n (mcakg n)) (iters (if (= loop-p 1) +mcak-liters+ 1)))
    (if (> (* n iters) +mcak-cells+)
        (progn (setf (mcakg failed) +mcak-full-cells+) -1d0)
        (progn
          (dotimes (c (* n iters)) (setf (mcakg tm c) 0d0))
          (dotimes (it iters)
            (dotimes (i n)
              (let ((s 0d0))
                (dotimes (k 3)
                  (let ((d (mcakg dep (+ (* 3 i) k))))
                    (when (>= d 0)
                      (let ((car-p (= (mcakg carried (+ (* 3 i) k)) 1)))
                        (unless (and car-p (= it 0))
                          (let ((v (mcakg tm (+ (* (if car-p (1- it) it) n) d))))
                            (when (> v s) (setq s v))))))))
                (setf (mcakg tm (+ (* it n) i)) (+ s (float (mcakg lat i) 1d0))))))
          (if (= loop-p 0)
              (let ((best 0d0))
                (dotimes (i n)
                  (when (> (mcakg tm i) best) (setq best (mcakg tm i))))
                best)
              (let ((a 0d0) (z 0d0))
                (dotimes (i n)
                  (let ((va (mcakg tm (+ (* (- +mcak-lfrom+ 1) n) i)))
                        (vz (mcakg tm (+ (* (1- iters) n) i))))
                    (when (> va a) (setq a va))
                    (when (> vz z) (setq z vz))))
                (/ (- z a) (float (- iters +mcak-lfrom+) 1d0))))))))

;;; ---- the registers live at once -----------------------------------------------------------

(defun mcak-su-need (m self)
  "Sethi-Ullman over one node of M operands (KN their needs, KH what each holds), in the order of
   KN - KH, the larger first (stable) -> the registers the node needs; SELF 1: its result is of the
   class (mca.lisp's MCA-SU-NEED)"
  (declare (type u32 m self))
  ;; a stable insertion sort of at most 3, the larger first
  (loop for a from 1 below m
        do (let ((n (mcakg kn a)) (h (mcakg kh a)) (b a))
             (loop while (and (> b 0) (< (- (mcakg kn (1- b)) (mcakg kh (1- b))) (- n h)))
                   do (setf (mcakg kn b) (mcakg kn (1- b)) (mcakg kh b) (mcakg kh (1- b)))
                      (setq b (1- b)))
             (setf (mcakg kn b) n (mcakg kh b) h)))
  (let ((need 0) (held 0))
    (dotimes (k m)
      (setq need (max need (+ held (mcakg kn k))) held (+ held (mcakg kh k))))
    (if (= self 1) (max need 1) need)))

(defun mcak-live ()
  "LIVE 1 to 3: the registers of each class the block needs at once in the best order of each
   instruction's operands (mca.lisp's MCA-LIVE-OF)"
  (let ((n (mcakg n)))
    (dotimes (c 4) (setf (mcakg live c) 0))
    (dotimes (i n) (setf (mcakg seen i) 0))
    (dotimes (i n)
      (let ((d0 -1) (d1 -1) (d2 -1) (nd 0))
        ;; the operands read from the block, each once, in their order
        (dotimes (k 3)
          (let ((d (mcakg dep (+ (* 3 i) k))))
            (when (and (>= d 0) (= (mcakg carried (+ (* 3 i) k)) 0) (< d i) (/= d d0) (/= d d1))
              (cond ((= nd 0) (setq d0 d))
                    ((= nd 1) (setq d1 d))
                    (t (setq d2 d)))
              (setq nd (1+ nd)))))
        (loop for c from 1 to 3
              do (dotimes (k nd)
                   (let* ((d (cond ((= k 0) d0) ((= k 1) d1) (t d2)))
                          (hold (if (= (mcakg cls d) c) 1 0)))
                     (setf (mcakg kn k) (if (= (mcakg seen d) 1) hold (mcakg need (+ (* d 4) c)))
                           (mcakg kh k) hold)))
                 (let ((v (mcak-su-need nd (if (= (mcakg cls i) c) 1 0))))
                   (setf (mcakg need (+ (* i 4) c)) v)
                   (when (> v (mcakg live c)) (setf (mcakg live c) v))))
        (dotimes (k nd)
          (setf (mcakg seen (cond ((= k 0) d0) ((= k 1) d1) (t d2))) 1))))
    0))

;;; ---- the entries: what mca.lisp calls -----------------------------------------------------

(defmacro mca-entry (name c-name lambda-list &body body)
  "an entry of MCA's price, for mca.lisp: ctil lowers it into itself, as mcac_C-NAME (core's
   DEFINE-ENGINE-ENTRY), and runs that C in its place"
  `(define-engine-entry mcacore ,name ,c-name ,lambda-list ,@body))

(mca-entry mcag-begin "begin" (n)
  "a block of N instructions -> 1, or 0 when N is past +MCAK-INSNS+"
  (declare (type u32 n))
  (setf (mcakg failed) 0 (mcakg n) 0)
  (if (> n +mcak-insns+)
      (progn (setf (mcakg failed) +mcak-full-insns+) 0)
      (progn (setf (mcakg n) n) 1)))

(mca-entry mcag-insn "insn" (i lat-rtp uops ports d0 d1 d2 flags)
  "instruction I: LAT-RTP the bits of its single-float latency, and above them of its reciprocal
   throughput; UOPS; PORTS; D0..D2 its operands (-1: none); FLAGS C0 C1 C2 NOP (bits 0 to 3) and its
   CLASS (bits 4 to 7)"
  (declare (type u32 i uops flags) (type u64 lat-rtp ports) (type s32 d0 d1 d2))
  (setf (mcakg lat i) (mcak-single (ldb (byte 32 0) lat-rtp))
        (mcakg rtp i) (mcak-single (ldb (byte 32 32) lat-rtp))
        (mcakg uops i) uops (mcakg ports i) ports
        (mcakg dep (* 3 i)) d0 (mcakg dep (+ (* 3 i) 1)) d1 (mcakg dep (+ (* 3 i) 2)) d2
        (mcakg carried (* 3 i)) (ldb (byte 1 0) flags)
        (mcakg carried (+ (* 3 i) 1)) (ldb (byte 1 1) flags)
        (mcakg carried (+ (* 3 i) 2)) (ldb (byte 1 2) flags)
        (mcakg nop i) (ldb (byte 1 3) flags)
        (mcakg cls i) (ldb (byte 4 4) flags))
  1)

(mca-entry mcag-pressure "pressure" ()
  "the load of each port of the block (MCAG-PR)"
  (mcak-pressure)
  1)

(mca-entry mcag-pr "pr" (p)
  "the bits of the double float load of port P, after MCAG-PRESSURE or MCAG-DAG"
  (declare (type u32 p))
  (mcak-double-bits (mcakg pr p)))

(mca-entry mcag-latency "latency" (loop-p)
  "the bits of the double float critical path (MCAK-LATENCY); MCAG-FAILED names a loop too long"
  (declare (type u32 loop-p))
  (mcak-double-bits (mcak-latency loop-p)))

(mca-entry mcag-live "live" ()
  "the registers live at once (MCAG-LIVE-OF)"
  (mcak-live)
  1)

(mca-entry mcag-live-of "live_of" (c)
  "the registers of class C (1 to 3) live at once, after MCAG-LIVE or MCAG-DAG"
  (declare (type u32 c))
  (mcakg live c))

(mca-entry mcag-dag "dag" (width rob sched spill regs-p n1 n2 n3)
  "the block's analytic price (mca.lisp's MCA-DAG-COST): the larger of the busiest port's load, the
   front end's cycles and the critical path over the overlap of the window; with REGS-P 1, each value
   past the N1 N2 N3 registers of its class (0: no limit) is spilled, 2 uops more and SPILL (the bits
   of a single float) cycles more. MCAG-OUT, MCAG-BUSIEST, MCAG-SPILLS and MCAG-LIVE-OF give it"
  (declare (type u32 width rob sched spill regs-p n1 n2 n3))
  (let ((n (mcakg n)))
    (dotimes (k 5) (setf (mcakg out k) 0d0))
    (setf (mcakg busiest) 0 (mcakg spills) 0)
    (dotimes (c 4) (setf (mcakg live c) 0))
    (when (> n 0)
      (mcak-pressure)
      (let ((busiest 0) (uops 0d0))
        (dotimes (p +mcak-ports+)
          (when (> (mcakg pr p) (mcakg pr busiest)) (setq busiest p)))
        (dotimes (i n)
          (when (= (mcakg nop i) 0)
            (setq uops (+ uops (float (mcakg uops i) 1d0)))))
        (let* ((port-bound (mcakg pr busiest))
               (fe-bound (/ uops (float width 1d0)))
               (lat-bound (mcak-latency 0))
               (win (float (min sched rob) 1d0))
               (ov (if (> uops 0d0) (max 1d0 (/ win uops)) 1d0))
               (c (max port-bound fe-bound (/ lat-bound ov)))
               (spills 0))
          (mcak-live)
          (when (and (= regs-p 1) (> c 0d0))
            (when (and (> n1 0) (> (mcakg live 1) n1)) (setq spills (+ spills (- (mcakg live 1) n1))))
            (when (and (> n2 0) (> (mcakg live 2) n2)) (setq spills (+ spills (- (mcakg live 2) n2))))
            (when (and (> n3 0) (> (mcakg live 3) n3)) (setq spills (+ spills (- (mcakg live 3) n3)))))
          (setf (mcakg busiest) busiest (mcakg spills) spills
                (mcakg out 1) lat-bound (mcakg out 2) port-bound)
          (if (= spills 0)
              (setf (mcakg out 0) c (mcakg out 3) fe-bound (mcakg out 4) uops)
              ;; a store and a reload for each spill, and its cycles
              (let* ((uops2 (+ uops (* 2d0 (float spills 1d0))))
                     (fe2 (/ uops2 (float width 1d0)))
                     (ov2 (max 1d0 (/ win uops2))))
                (setf (mcakg out 0) (+ (max port-bound fe2 (/ lat-bound ov2))
                                       (* (float spills 1d0) (float (mcak-single spill) 1d0)))
                      (mcakg out 3) fe2 (mcakg out 4) uops2))))))
    1))

(mca-entry mcag-out "out" (k)
  "the bits of the double float K of MCAG-DAG's price: 0 the cost, 1 the latency, 2 the busiest port's
   load, 3 the front end, 4 the uops"
  (declare (type u32 k))
  (mcak-double-bits (mcakg out k)))

(mca-entry mcag-busiest "busiest" ()
  "the busiest port of MCAG-DAG"
  (mcakg busiest))

(mca-entry mcag-spills "spills" ()
  "the values MCAG-DAG spilled"
  (mcakg spills))

(mca-entry mcag-failed "failed" ()
  "0, or why the block was not priced (+MCAK-FULL-...+)"
  (mcakg failed))

;; the evaluator runs ctil's C of the entries above from here on, when ctil was built from this file
#+ctil (%engine 'mcacore)
