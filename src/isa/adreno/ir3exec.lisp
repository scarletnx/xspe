;;;; ir3exec.lisp - a guest Adreno's compute: an ir3 program run on a work group's fibers in lockstep, by the instructions' described meanings.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The reference the raw back end (src/isel/grvadreno.lisp) is checked against without a device, as
;;;; src/isa/i915/euexec.lisp is gen 9's. Evaluated only (tests load it after the model's files): each word is
;;;; decoded by ir3-decode, its fields read by name from the leaf (gen/ir3.lisp), and an ALU instruction's value
;;;; is its DEFIR3SEM's (alu.lisp) at 32 bits, made once a form into a function.
;;;;
;;;; The fibers of a work group run in lockstep: each step takes the lowest program counter among the fibers that
;;;; run, and every fiber there executes that instruction (lane order, for memory and atomics): a branch sends
;;;; each its own way, and they meet again where their counters do (Mesa's (jp) points), as the hardware's
;;;; branch stack has them. A fiber at bar waits until every fiber that has not ended is at one. Timing is not
;;;; modelled: nops, (rpt), (sy), (ss) and (jp) do nothing here, so a program this passes may still need the
;;;; device for its latencies (tests/isa/adreno/grvkdev.lisp).
;;;;
;;;; A fiber's registers: 256 components (r0.x .. r63.w; p0.x is 248). At the start r0.x is its id in the
;;;; group, r48.x the group's id; everything else 0. The constants c[] are given; UAV U of bindless base 0 is
;;;; the words of MEM from BASES[U], element I its word I. atomic.b.add's first source is a pair (Mesa's
;;;; emit_intrinsic_atomic_ssbo, and the F8: the value is the register after the result's).
;;;;
;;;;   (ir3-exec code n groups local consts mem bases &optional inputs) -> 1, or 0 after saying why (an instruction
;;;;                                                     it does not take, a counter out of the program, a step limit)
;;;;
;;;; A fragment program (INPUTS given: grvrun.lisp's frame layout, input component k of lane l at k * 8 + l, at most
;;;; 8 lanes): bary.f of component k is the lane's input k (the interpolation is the caller's); the lanes are 2x2
;;;; quads (lane 4q + i: i 0 at (x, y), 1 at (x + 1, y), 2 at (x, y + 1), 3 at (x + 1, y + 1)); dsxpp.1 (and its .p
;;;; half: Mesa's pair) the fine difference, the lane's row's right lane less its left, dsypp.1 its column's bottom
;;;; less its top; dsx and dsy the coarse one, lane 1 less lane 0 and lane 2 less lane 0 for the whole quad (what the
;;;; a610 gave); each an f32 difference as ir3 computes one (denormals flushed: alu.lisp's); kill marks the lanes p0 holds for (their bits in *IX-KILLED*), which run on for their quad's
;;;; derivatives and write no memory: the hardware's kill is Mesa's demote too (ir3_compiler_nir.c emits both as
;;;; OPC_KILL, instr-a3xx.h's OPC_DEMOTE being a logical opcode). The lanes' registers at the end are *IX-REGS*'.
;;;; A sample (sam, samb, saml, samgq) is the caller's *IX-SAMPLER*: (funcall *ix-sampler* name tex samp sources
;;;; second p lane) -> the four result words, SOURCES the first source's words (2 coordinates, a third when P, which
;;;; no a6xx divides by; samgq's 8), SECOND the second source's word (samb's bias, saml's level; 0 for the others),
;;;; TEX and SAMP the bindless immediate indices (CAT5_BINDLESS_IMM: the plain TEX field's top bits 6); the words
;;;; WRMASK names are written from DST on.

(in-package :isa.adreno)

(defvar *ix-fns* (make-hash-table :test 'equal) "\"name/cond\" -> the function of the ALU value")

(defun ix-field (leaf name word)
  "field NAME of WORD (LEAF's), or nil when the leaf has none"
  (let ((f (find name (ir3-leaf-fields leaf) :key #'first :test #'string=)))
    (and f (ldb (byte (1+ (- (third f) (second f))) (second f)) word))))

(defun ix-alu-fn (name cond)
  (let ((key (format nil "~A/~D" name cond)))
    (or (gethash key *ix-fns*)
        (let ((sem (find-ir3-sem name 32)))
          (unless sem (error "ir3exec: ~A has no semantics at 32 bits" name))
          (setf (gethash key *ix-fns*)
                (eval `(lambda (s0 s1 s2) (declare (ignorable s0 s1 s2))
                         ,(ir3-sem-form sem :srcs '(s0 s1 s2) :sat 0 :cond cond))))))))

(defun ix-multisrc (v regs consts)
  "a cat2 #multisrc's value: an 11-bit immediate, a constant, or a register"
  (cond ((= (logand v #x3800) #x2000) (wrap 32 (sext 11 (logand v #x7FF))))
        ((= (logand v #x1800) #x1000) (aref consts (logand v #x7FF)))
        (t (aref regs (logand v #xFF)))))

(defun ix-cat3src (v regs consts)
  "a cat3 #cat3-src's value: a register, or a constant"
  (if (= (logand v #x1000) #x1000) (aref consts (logand v #x7FF)) (aref regs (logand v #xFF))))

(defvar *ix-killed* 0 "the lanes a fragment program killed (a bit a lane)")
(defvar *ix-sampler* nil "a fragment program's texture unit: (name tex samp sources second p lane) -> 4 words")
(defvar *ix-regs* nil "the lanes' registers when the last group ended")

(defun ix-derivative (name vals l)
  "dsx, dsy (coarse), dsxpp.1 or dsypp.1 (fine: NAME) at lane L from the quad's values VALS (one a lane)"
  (let* ((q (* 4 (floor l 4))) (i (if (member name '("dsx" "dsy") :test #'string=) 0 (- l q)))
         (x (member name '("dsx" "dsxpp.1") :test #'string=))
         (hi (aref vals (+ q (if x (logior i 1) (logior i 2)))))
         (lo (aref vals (+ q (if x (logand i 2) (logand i 1))))))
    (fdaz :f32 (fsub :f32 :rne (fdaz :f32 hi) (fdaz :f32 lo)))))

;;; Timing is not run, but one rule is checked: an ALU result (cat1, cat2, cat3) read by an instruction that is not
;;; the ALU's (cat4, cat5, cat6) waits 6 slots (Mesa's ir3_delayslots: the a6xx's non_alu; "worst case is cat1-3
;;; (alu) -> cat4/5 needing 6 cycles"); the M3's rcp read the old value 3 slots after a mov. A branch, or a jump's
;;; target, ends what the check knows of the writes.

(defun ix-reads (name f)
  "the registers instruction NAME (its fields F) reads, for the delay check: the non-ALU ones grvadreno writes"
  (flet ((gpr (v) (if (or (= (logand v #x3800) #x2000) (= (logand v #x1800) #x1000)) nil (list (logand v #xFF)))))
    (cond ((member name '("rcp" "rsq" "sqrt" "log2" "exp2" "sin" "cos") :test #'string=) (gpr (funcall f "SRC")))
          ((member name '("dsx" "dsy" "dsxpp.1" "dsypp.1") :test #'string=) (list (funcall f "SRC1")))
          ((member name '("sam" "samb" "saml" "samgq") :test #'string=)
           (append (loop for i below (if (string= name "samgq") 8 2) collect (+ (funcall f "SRC1") i))
                   (when (member name '("samb" "saml") :test #'string=) (list (funcall f "SRC2")))))
          ((string= name "ldib.b") (list (funcall f "SRC2")))
          ((string= name "stib.b") (list (funcall f "SRC1") (funcall f "SRC2")))
          ((string= name "atomic.b.add") (list (1+ (funcall f "SRC1")) (funcall f "SRC2"))))))

(defun ir3-check-delays (code n)
  "every non-ALU read of an ALU result fewer than 6 slots after it -> a list of (reader writer slots), nil when none"
  (let ((written (make-hash-table)) (targets (make-hash-table)) (cycle 0) (bad nil))
    (flet ((decode (pc)
             (let* ((word (aref code pc)) (i (ir3-decode (ldb (byte 32 0) word) (ldb (byte 32 32) word)))
                    (leaf (and (>= i 0) (nth i (ir3-leaves)))))
               (values leaf (and leaf (ir3-leaf-name leaf)) (lambda (fname) (ix-field leaf fname word))))))
      (dotimes (pc n)
        (multiple-value-bind (leaf name f) (decode pc)
          (when (and leaf (member name '("br" "jump") :test #'string=))
            (setf (gethash (+ pc (sext 32 (funcall f "IMMED"))) targets) t))))
      (dotimes (pc n (nreverse bad))
        (multiple-value-bind (leaf name f) (decode pc)
          (when (gethash pc targets) (clrhash written))
          (when leaf
            (let ((chain (ir3-leaf-prop leaf :chain)))
              (dolist (r (ix-reads name f))
                (let ((w (gethash r written)))
                  (when (and w (< (- cycle (cdr w)) 7)) (push (list pc (car w) (- cycle (cdr w) 1)) bad))))
              (when (and (intersection chain '("#instruction-cat1" "#instruction-cat2" "#instruction-cat3") :test #'string=)
                         (funcall f "DST") (< (funcall f "DST") 248))
                ;; a cov to a 16-bit type writes half register DST: full component DST / 2
                (setf (gethash (if (member (funcall f "DST_TYPE") '(0 2 4)) (ash (funcall f "DST") -1) (funcall f "DST"))
                               written)
                      (cons pc cycle)))
              (incf cycle (if (string= name "nop") (1+ (or (funcall f "REPEAT") 0)) 1))
              (when (member name '("br" "jump") :test #'string=) (clrhash written)))))))))

(defun ir3-exec (code n groups local consts mem bases &optional inputs)
  (setq *ix-killed* 0)
  (let ((regs (make-array local)) (pcs (make-array local)) (state (make-array local)) (steps 0))
    (setq *ix-regs* regs)
    (dotimes (g groups 1)
      (dotimes (l local)
        (let ((r (make-array 256 :initial-element 0)))
          (setf (aref r 0) l (aref r #xc0) g (aref regs l) r (aref pcs l) 0 (aref state l) 0)))
      ;; state: 0 runs, 1 at bar, 2 ended
      (loop
        (let ((pc nil))
          (dotimes (l local) (when (= (aref state l) 0) (setq pc (if pc (min pc (aref pcs l)) (aref pcs l)))))
          (unless pc
            ;; none runs: all ended, or the rest at bar (released together)
            (if (some (lambda (s) (= s 1)) state)
                (dotimes (l local) (when (= (aref state l) 1) (setf (aref state l) 0) (incf (aref pcs l))))
                (return)))
          (when pc
            (when (or (>= pc n) (> (incf steps) 50000000))
              (format t "ir3exec: group ~D: ~A~%" g (if (>= pc n) (format nil "counter ~D past the program's ~D" pc n)
                                                        "past 50000000 steps"))
              (return-from ir3-exec 0))
            (let* ((word (aref code pc)) (i (ir3-decode (ldb (byte 32 0) word) (ldb (byte 32 32) word)))
                   (leaf (and (>= i 0) (nth i (ir3-leaves)))) (name (and leaf (ir3-leaf-name leaf))))
              (unless leaf
                (format t "ir3exec: word ~D ~16,'0X decodes to no instruction (~D)~%" pc word i)
                (return-from ir3-exec 0))
              (let ((fields nil) (fn nil)
                    ;; a derivative reads the quad's values before any lane writes its own
                    (vals (and (member name '("dsx" "dsy" "dsxpp.1" "dsypp.1") :test #'string=)
                               (let ((v (make-array local :initial-element 0)))
                                 (dotimes (l local v)
                                   (setf (aref v l) (aref (aref regs l) (ix-field leaf "SRC1" word))))))))
               ;; the word's fields read once a step, its ALU function made once a step
               (flet ((f (fname) (let ((c (assoc fname fields :test #'string=)))
                                   (if c (cdr c)
                                       (let ((v (ix-field leaf fname word))) (push (cons fname v) fields) v)))))
              (dotimes (l local)
                (when (and (= (aref state l) 0) (= (aref pcs l) pc))
                  (let ((r (aref regs l)) (next (+ pc 1)))
                    (progn
                      (cond
                        ((member name '("nop" "fence") :test #'string=))
                        ((string= name "end") (setf (aref state l) 2))
                        ((string= name "bar") (setf (aref state l) 1 next pc))
                        ((string= name "jump") (setq next (+ pc (sext 32 (f "IMMED")))))
                        ((string= name "br")
                         (let ((p (/= (aref r (+ #xf8 (f "COMP1"))) 0)))
                           (when (if (= (f "INV1") 1) (not p) p) (setq next (+ pc (sext 32 (f "IMMED")))))))
                        ((string= name "bary.f")
                         (unless inputs
                           (format t "ir3exec: word ~D: bary.f in a program given no inputs~%" pc)
                           (return-from ir3-exec 0))
                         (setf (aref r (f "DST")) (aref inputs (+ (* 8 (ix-multisrc (f "SRC1") r consts)) l))))
                        ((string= name "kill")
                         (let ((p (/= (aref r (+ #xf8 (f "COMP1"))) 0)))
                           (when (if (= (f "INV1") 1) (not p) p)
                             (setq *ix-killed* (logior *ix-killed* (ash 1 l))))))
                        ((member name '("dsx" "dsy" "dsxpp.1" "dsypp.1") :test #'string=)
                         (setf (aref r (f "DST")) (ix-derivative name vals l)))
                        ((member name '("sam" "samb" "saml" "samgq") :test #'string=)
                         (unless (and *ix-sampler* (= (f "S2EN_BINDLESS") 1) (= (ash (f "TEX") -4) 6))
                           (format t "ir3exec: word ~D: ~A with no sampler given or not by bindless immediate indices~%"
                                   pc name)
                           (return-from ir3-exec 0))
                         (let* ((p (f "P")) (src (f "SRC1"))
                                (m (if (string= name "samgq") 8 (+ 2 p)))
                                (res (funcall *ix-sampler* name (logand (f "TEX") 15) (f "SAMP")
                                              (loop for i below m collect (aref r (+ src i)))
                                              (if (member name '("samb" "saml") :test #'string=) (aref r (f "SRC2")) 0)
                                              p l)))
                           (dotimes (k 4)
                             (when (logbitp k (f "WRMASK")) (setf (aref r (+ (f "DST") k)) (nth k res))))))
                        ((string= name "mov-immed") (setf (aref r (f "DST")) (f "SRC")))
                        ((string= name "mov-const") (setf (aref r (f "DST")) (aref consts (f "SRC"))))
                        ((string= name "mov-gpr")
                         ;; a cov when its types differ; a 16-bit type's register is a half one, half number 2c
                         ;; sharing full component c (merged registers), here its low 16 bits
                         (let* ((st (f "SRC_TYPE")) (dt (f "DST_TYPE")) (s (f "SRC")) (d (f "DST"))
                                (v (if (member st '(0 2 4)) (ldb (byte 16 (* 16 (logand s 1))) (aref r (ash s -1))) (aref r s)))
                                (w (cond ((= st dt) v)
                                         ((and (= st 1) (= dt 0))
                                          (if (= (f "ROUND") 1) (fcvt :f16 :f32 :rne v) (fcvt :f16 :f32 :rtz v)))
                                         ((and (= st 0) (= dt 1)) (fcvt :f32 :f16 :rne v))
                                         ((and (= st 3) (= dt 2)) (logand v #xFFFF))
                                         ((and (= st 2) (= dt 3)) v)
                                         (t (format t "ir3exec: word ~D: a cov from type ~D to ~D is not taken here~%" pc st dt)
                                            (return-from ir3-exec 0)))))
                           (if (member dt '(0 2 4))
                               (setf (aref r (ash d -1)) (dpb w (byte 16 (* 16 (logand d 1))) (aref r (ash d -1))))
                               (setf (aref r d) w))))
                        ((member name '("ldib.b" "stib.b" "atomic.b.add") :test #'string=)
                         (let* ((at (+ (aref bases (f "UAV")) (aref r (f "SRC2")))) (d (f "SRC1")))
                           (when (>= at (length mem))
                             (format t "ir3exec: ~A at word ~D past the memory's ~D~%" name at (length mem))
                             (return-from ir3-exec 0))
                           (cond ((string= name "ldib.b") (setf (aref r d) (aref mem at)))
                                 ;; a killed lane stores nothing
                                 ((logbitp l *ix-killed*))
                                 ((string= name "stib.b") (setf (aref mem at) (aref r d)))
                                 ;; an atomic's first source is a pair: .x gets the old value, .y is added
                                 (t (let ((old (aref mem at)))
                                      (setf (aref mem at) (wrap 32 (+ old (aref r (+ d 1)))) (aref r d) old))))))
                        ((member "#instruction-cat3" (ir3-leaf-prop leaf :chain) :test #'string=)
                         (setf (aref r (f "DST"))
                               (wrap 32 (funcall (or fn (setq fn (ix-alu-fn name 0)))
                                                 (ix-cat3src (f "SRC1") r consts) (aref r (f "SRC2"))
                                                 (ix-cat3src (f "SRC3") r consts)))))
                        ((member "#instruction-cat4" (ir3-leaf-prop leaf :chain) :test #'string=)
                         (setf (aref r (f "DST"))
                               (wrap 32 (funcall (or fn (setq fn (ix-alu-fn name 0))) (ix-multisrc (f "SRC") r consts) 0 0))))
                        ((member "#instruction-cat2" (ir3-leaf-prop leaf :chain) :test #'string=)
                         (unless (= (or (f "FULL") 1) 1)
                           (format t "ir3exec: word ~D: a half-register ~A~%" pc name)
                           (return-from ir3-exec 0))
                         (setf (aref r (f "DST"))
                               (wrap 32 (funcall (or fn (setq fn (ix-alu-fn name (or (f "COND") 0))))
                                                 (ix-multisrc (f "SRC1") r consts)
                                                 (if (f "SRC2") (ix-multisrc (f "SRC2") r consts) 0) 0))))
                        (t (format t "ir3exec: word ~D: ~A is not taken here~%" pc name)
                           (return-from ir3-exec 0))))
                    (when (= (aref state l) 0) (setf (aref pcs l) next))))))))))))))
