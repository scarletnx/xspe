;;;; pipe.lisp - TI TMS320C6000 pipeline: the fetch of an execute packet and the writes of a cycle.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; FETCH-PACKET follows the p-bits [TIC6X-CPU] 3.5: an instruction whose p-bit is 1 executes
;;;; with the next one. Only from C64x on may a packet cross into the next fetch packet.
;;;; COMMIT ends a cycle: stores, then the results due in it, then the flags its units set.

(in-package :isa.c6x)

(defconstant +pk-half+ 1)   ; from a fetch packet with a compact header
(defconstant +pk-prot+ 2)   ; whose header protects loads
(defconstant +pk-bad+  4)   ; not an instruction

(defun c6x-pk-push (cpu word pc flags)
  (declare (type c6x-cpu cpu) (type (unsigned-byte 32) word pc flags))
  (let ((n (logand (c6x-pk-n cpu) 15)))
    (setf (aref (c6x-pk-word cpu) n) word
          (aref (c6x-pk-pc cpu) n) pc
          (aref (c6x-pk-flag cpu) n) flags
          (c6x-pk-n cpu) (+ n 1))
    0))

(defc6xfn fetch-packet ()
  "The execute packet at the pc: its instructions, and the address of the next packet as npc."
  (let ((addr (logand (c6x-pc cpu) #xFFFFFFFE)) (more 1) (header 0) (word 0))
    (declare (type (unsigned-byte 32) addr more header word))
    (setf (c6x-pk-n cpu) 0 (c6x-epc cpu) addr)
    (loop while (= more 1) do
      (let ((base (logand addr #xFFFFFFE0)) (i (ldb (byte 3 2) addr)))
        (setq header (feature-case (:c64xp (c6x-mem-r32 cpu (+ base 28))) (t 0)))
        (cond
          ;; Word 7 of a compact fetch packet is no instruction and no branch target.
          ((and (= (ash header -28) #xE) (= i 7))
           (c6x-pk-push cpu 0 addr +pk-bad+)
           (setq addr (wrap 32 (+ base 32)) more 0))
          ((and (= (ash header -28) #xE) (= (logand (ash header (- (+ 21 i))) 1) 1))
           (let ((bit (+ (* 2 i) (ldb (byte 1 1) addr))))
             (setq word (c6x-expand (c6x-mem-r16 cpu addr) header))
             (c6x-pk-push cpu word addr
                          (logior +pk-half+ (if (= (ldb (byte 1 20) header) 1) +pk-prot+ 0)
                                  (if (= word +no-compact+) +pk-bad+ 0)))
             (setq more (logand (ash header (- bit)) 1)
                   addr (wrap 32 (+ addr 2)))))
          (t
           ;; Without a header only the 30 high bits of a branch target count.
           (when (/= (ash header -28) #xE) (setq addr (logand addr #xFFFFFFFC)))
           (setq word (c6x-mem-r32 cpu (logand addr #xFFFFFFFC)))
           (c6x-pk-push cpu word addr
                        (logior (if (= (ash header -28) #xE)
                                    (logior +pk-half+ (if (= (ldb (byte 1 20) header) 1) +pk-prot+ 0))
                                    0)
                                (if (/= (logand addr 3) 0) +pk-bad+ 0)))
           (setq more (logand word 1)
                 addr (wrap 32 (+ addr 4)))))
        ;; The header of the fetch packet left behind is stepped over.
        (when (and (= (ash header -28) #xE) (= addr (wrap 32 (+ base 28))))
          (setq addr (wrap 32 (+ base 32))))
        (when (and (= (logand addr #x1F) 0) (feature-case (:c64x nil) (t t)))
          (setq more 0))
        (when (= (c6x-pk-n cpu) 8) (setq more 0))))
    (setf (c6x-npc cpu) addr)
    0))

(defun c6x-commit-stores (cpu)
  (declare (type c6x-cpu cpu))
  (let ((k 0))
    (declare (type (unsigned-byte 32) k))
    (loop while (< k (c6x-sq-n cpu)) do
      (let ((addr (aref (c6x-sq-addr cpu) k)) (mask (aref (c6x-sq-mask cpu) k))
            (n (aref (c6x-sq-len cpu) k)) (val (aref (c6x-sq-val cpu) k)) (i 0))
        (declare (type (unsigned-byte 32) i))
        (loop while (< i n) do
          (c6x-mem-w8 cpu (c6x-circ addr (wrap 32 (+ addr i)) mask)
                      (logand (wrap 32 (ash val (- (* 8 i)))) #xFF))
          (setq i (+ i 1))))
      (setq k (+ k 1)))
    (setf (c6x-sq-n cpu) 0)
    0))

(defmacro do-bits ((i mask) &body body)
  "BODY for each set bit I of MASK."
  `(let ((left ,mask))
     (declare (type (unsigned-byte 32) left))
     (loop while (/= left 0) do
       (let ((,i (ctz 32 left)))
         (declare (type (unsigned-byte 32) ,i))
         ,@body
         (setq left (logand left (- left 1)))))))

(defc6xfn same-gie (idx)
  "CSR.GIE is TSR.GIE and CSR.PGIE is ITSR.GIE: after a write of register IDX the other one follows."
  (feature-case
    (:c64xp
     (let ((csr (reg cr +cr-csr+)))
       (cond
         ((= idx +cr-csr+)
          (set-reg cr +cr-tsr+ (logior (logand (reg cr +cr-tsr+) #xFFFFFFFE) (logand csr 1)))
          (set-reg cr +cr-itsr+ (logior (logand (reg cr +cr-itsr+) #xFFFFFFFE) (ldb (byte 1 1) csr))))
         (t (set-reg cr +cr-csr+ (logior (logand csr #xFFFFFFFC)
                                         (logand (reg cr +cr-tsr+) 1)
                                         (ash (logand (reg cr +cr-itsr+) 1) 1)))))
       0))
    (t 0)))

(defc6xfn commit ()
  "The end of a cycle."
  (c6x-commit-stores cpu)
  (let* ((slot (logand (c6x-cycle cpu) 15))
         (val (* slot 64)) (cval (* slot 32))
         (crs (aref (c6x-cw-mask cpu) slot)))
    (when (/= (c6x-left cpu) 0)
      (do-bits (i (aref (c6x-pw-a cpu) slot)) (set-reg a i (aref (c6x-pw-val cpu) (+ val i))))
      (do-bits (i (aref (c6x-pw-b cpu) slot)) (set-reg b i (aref (c6x-pw-val cpu) (+ val 32 i))))
      (do-bits (i crs) (set-reg cr i (aref (c6x-cw-val cpu) (+ cval i))))
      (set-reg cr +cr-ifr+ (logand (reg cr +cr-ifr+) (logxor (aref (c6x-if-clr cpu) slot) #xFFFFFFFF)))
      (do-bits (i (aref (c6x-co-mask cpu) slot))
        (set-reg cr i (logior (reg cr i) (aref (c6x-co-val cpu) (+ cval i)))))
      (setf (aref (c6x-pw-a cpu) slot) 0 (aref (c6x-pw-b cpu) slot) 0
            (aref (c6x-cw-mask cpu) slot) 0 (aref (c6x-co-mask cpu) slot) 0
            (aref (c6x-if-clr cpu) slot) 0
            (c6x-left cpu) (- (c6x-left cpu) 1))
      (cond
        ((/= (logand crs (ash 1 +cr-csr+)) 0) (mcall same-gie +cr-csr+))
        ((/= (logand crs (logior (ash 1 +cr-tsr+) (ash 1 +cr-itsr+))) 0) (mcall same-gie +cr-tsr+))))
    (when (/= (c6x-br-left cpu) 0) (setf (c6x-br-left cpu) (- (c6x-br-left cpu) 1)))
    (when (/= (c6x-tsc-on cpu) 0) (setf (c6x-tsc cpu) (wrap 64 (+ (c6x-tsc cpu) 1))))
    (setf (c6x-cycle cpu) (wrap 32 (+ (c6x-cycle cpu) 1)))
    0))

(defun c6x-later (cpu word lag)
  "Run WORD again in LAG cycles, with the source words it has read so far."
  (declare (type c6x-cpu cpu) (type (unsigned-byte 32) word lag))
  (let* ((slot (logand (+ (c6x-cycle cpu) lag) 3))
         (n (logand (aref (c6x-lq-n cpu) slot) 7))
         (at (+ (* slot 8) n)))
    (setf (aref (c6x-lq-word cpu) at) word
          (aref (c6x-lq-lat0 cpu) at) (c6x-lat0 cpu)
          (aref (c6x-lq-lat1 cpu) at) (c6x-lat1 cpu)
          (aref (c6x-lq-n cpu) slot) (+ n 1)
          (c6x-left cpu) (max (c6x-left cpu) (+ lag 1)))
    0))

;;; ---- The loop buffer (loop.lisp) ----

(defc6xfn loop-idle ()
  (setf (c6x-lp-on cpu) 0)
  (feature-case (:c64xp (set-reg cr +cr-tsr+ (logand (reg cr +cr-tsr+) #xFFFFBFFF))) (t nil))
  0)

(defun c6x-loop-valid (cpu c)
  "Cycle C of the body becomes valid in the invocation being filled."
  (declare (type c6x-cpu cpu) (type (unsigned-byte 32) c))
  (let ((bit (ash (the (unsigned-byte 64) 1) (min c 63))))
    (if (= (c6x-lp-into cpu) 0)
        (setf (c6x-lp-live cpu) (logior (c6x-lp-live cpu) bit))
        (setf (c6x-lp-old cpu) (logior (c6x-lp-old cpu) bit)))
    0))

(defun c6x-loop-load (cpu word k)
  "Put WORD, instruction K of its packet, into the cycle of the body being loaded."
  (declare (type c6x-cpu cpu) (type (unsigned-byte 32) word k))
  (let* ((c (min (c6x-lp-fc cpu) 47)) (n (logand (aref (c6x-lp-n cpu) c) 7)))
    (setf (aref (c6x-lp-word cpu) (+ (* c 8) n)) word
          (aref (c6x-lp-ipc cpu) (+ (* c 8) n)) (aref (c6x-pk-pc cpu) k)
          (aref (c6x-lp-n cpu) c) (+ n 1))
    0))
