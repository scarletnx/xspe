;;;; exec.lisp - per-model TI C6x executors, decoders, step and run.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A step is one cycle [TIC6X-CPU] chapter 4: a branch whose delay slots are over takes
;;;; effect; then an interrupt, a cycle of a multicycle NOP, or the next execute packet; then
;;;; the writes of the cycle. An encoding of gen/opcodes.lisp without semantics refuses with
;;;; +refused-undescribed+. STOP is 1 in IDLE once the pipeline is empty, 2 after an exception
;;;; that has no defined effect (its code stays in EXC) and 3 after a refusal.

(in-package :isa.c6x)

(defmacro define-c6x-unit-fn (m)
  "The function c6x-MODEL-unit: the functional unit of an instruction word, as C6X-ENC-UNIT has it."
  (let ((groups nil))
    (loop for insn in (isa-insn-list (c6x-model-isa m)) for i from 0
          do (push i (cdr (or (assoc (c6x-enc-unit (find-c6x-enc (insn-name insn))) groups :test #'equal)
                              (first (push (list (c6x-enc-unit (find-c6x-enc (insn-name insn)))) groups))))))
    `(defun ,(c6x-sym m 'unit) (cpu word)
       (declare (type c6x-cpu cpu) (type (unsigned-byte 32) word) (ignorable cpu))
       (the (unsigned-byte 32)
            (case (,(c6x-sym m 'decode) word)
              ,@(loop for ((unit side) . indices) in groups
                      collect `(,(reverse indices) ,(if side `(+ ,unit (ldb (byte 1 ,side) word)) unit)))
              (t 8))))))

(defmacro define-c6x-cpu (m)
  (let* ((isa (c6x-model-isa m))
         (missing (let ((have (mapcar #'insn-name (isa-insn-list isa))))
                    (remove-if (lambda (e) (member (first e) have)) (c6x-encodings m))))
         (execute (c6x-sym m 'execute))
         (decode  (c6x-sym m 'decode))
         (illegal (c6x-sym m 'illegal))
         (issue   (c6x-sym m 'issue))
         (unit    (c6x-sym m 'unit))
         (buffer  (c6x-sym m 'buffer))
         (pmem    (c6x-sym m 'pmem))
         (packet  (c6x-sym m 'packet))
         (step    (c6x-sym m 'step))
         (run     (c6x-sym m 'run)))
    `(progn
       ,@(mapcar (lambda (e)
                   `(definsn ,isa ,(first e) ,(second e) (:doc "not described yet: refused")
                      (block c6x-sem (refuse +refused-undescribed+) 0)))
                 missing)
       (defun ,illegal (cpu insn)
         (declare (type c6x-cpu cpu) (type (unsigned-byte 32) insn) (ignorable insn))
         (with-isa (,isa)
           (block c6x-sem (raise :illegal) 0)))
       (define-executor ,execute ,isa :illegal ,illegal)
       (define-decoder ,decode ,isa)
       (defun ,issue (cpu word flags)
         "Execute WORD in this cycle."
         (declare (type c6x-cpu cpu) (type (unsigned-byte 32) word flags))
         (with-isa (,isa)
           (setf (c6x-exc cpu) 0 (c6x-lag cpu) 0
                 (c6x-half cpu) (logand flags +pk-half+)
                 (c6x-prot cpu) (if (/= (logand flags +pk-prot+) 0) 1 0))
           (if (/= (logand flags +pk-bad+) 0) (,illegal cpu word) (,execute cpu word))
           (when (and (/= (c6x-lag cpu) 0) (= (c6x-late cpu) 0)) (c6x-later cpu word (c6x-lag cpu)))
           (let ((code (c6x-exc cpu)))
             (cond ((= code 0) nil)
                   ((= code +exc-refused+) (setf (c6x-stop cpu) 3))
                   (t (mcall note-exception code))))
           0))
       (define-c6x-unit-fn ,m)
       (defun ,buffer (cpu lbc valid mask)
         "The instructions of the loop buffer for cycle LBC of a stage, of the VALID cycles."
         (declare (type c6x-cpu cpu) (type (unsigned-byte 32) lbc mask) (type (unsigned-byte 64) valid))
         (let ((c lbc))
           (declare (type (unsigned-byte 32) c))
           (loop while (< c 48) do
             (when (= (logand (ash valid (- c)) 1) 1)
               (let ((k 0))
                 (declare (type (unsigned-byte 32) k))
                 (loop while (< k (aref (c6x-lp-n cpu) c)) do
                   (let* ((word (aref (c6x-lp-word cpu) (+ (* c 8) k)))
                          (bit (ash 1 (,unit cpu word))))
                     (declare (type (unsigned-byte 32) word bit))
                     ;; A unit SPMASK names belongs to the packet from memory.
                     (when (= (logand mask bit) 0)
                       (when (/= (logand (c6x-units cpu) bit #xFF) 0) (setf (c6x-trap cpu) (logior (c6x-trap cpu) 8)))
                       (setf (c6x-units cpu) (logior (c6x-units cpu) bit)
                             (c6x-pc cpu) (aref (c6x-lp-ipc cpu) (+ (* c 8) k)))
                       (,issue cpu word 0)))
                   (setq k (+ k 1)))))
             (setq c (+ c (c6x-lp-ii cpu))))
           0))
       (defun ,pmem (cpu k loading)
         "Execute instruction K of the packet; the loop buffer takes a copy while it is LOADING."
         (declare (type c6x-cpu cpu) (type (unsigned-byte 32) k loading))
         (let* ((word (aref (c6x-pk-word cpu) k))
                (flags (aref (c6x-pk-flag cpu) k))
                (u (if (/= (logand flags +pk-bad+) 0) 8 (,unit cpu word)))
                (bit (logand (ash 1 u) #xFF)))
           (declare (type (unsigned-byte 32) word flags u bit))
           (when (/= (logand (c6x-units cpu) bit) 0) (setf (c6x-trap cpu) (logior (c6x-trap cpu) 8)))
           (setf (c6x-units cpu) (logior (c6x-units cpu) bit)
                 (c6x-pc cpu) (aref (c6x-pk-pc cpu) k))
           (cond
             ;; What stands beside SPLOOP ran before the interrupt.
             ((and (= (c6x-lp-on cpu) 2) (> k 0)) (setf (c6x-quiet cpu) (c6x-lp-again cpu)))
             ((or (= loading 0) (= u 8)) nil)
             ;; Masked: not part of the body, so it runs once, in the first start only.
             ((or (= u 9) (/= (logand (c6x-lp-mask cpu) bit) 0)) (setf (c6x-quiet cpu) (c6x-lp-again cpu)))
             (t (c6x-loop-load cpu word k)
                (setf (c6x-quiet cpu) (if (= (c6x-lp-act cpu) 2) 1 0))))
           (,issue cpu word flags)
           (setf (c6x-quiet cpu) 0)
           0))
       (defun ,packet (cpu fetch)
         "The instructions of one cycle: with FETCH 1 the packet at the pc, and those of the loop
          buffer. SPMASK leads its packet; the rest of the packet follows the buffer, so that its
          write wins where both write a register, as example 7-15 of the manual has it."
         (declare (type c6x-cpu cpu) (type (unsigned-byte 32) fetch))
         (with-isa (,isa)
           (let* ((k 0) (on (c6x-lp-on cpu)) (pc (c6x-pc cpu))
                  (loading (if (and (= on 1) (= (c6x-lp-fill cpu) 1) (= fetch 1)) 1 0)))
             (declare (type (unsigned-byte 32) k on pc loading))
             ;; A cycle of a NOP loads nothing, and forgets what an earlier loop had there.
             (when (and (= on 1) (= (c6x-lp-fill cpu) 1)) (setf (aref (c6x-lp-n cpu) (min (c6x-lp-fc cpu) 47)) 0))
             (when (= fetch 1)
               (mcall fetch-packet)
               (setq pc (c6x-npc cpu))
               (when (and (= on 1) (= (,unit cpu (aref (c6x-pk-word cpu) 0)) 8))
                 (,pmem cpu 0 loading)
                 (setq k 1)))
             (when (= on 1)
               ;; Back from an interrupt SPMASK does not hold back the buffer (7.13.2).
               (let ((mask (if (and (= loading 1) (= (c6x-lp-again cpu) 1)) 0 (c6x-lp-mask cpu))))
                 (when (/= (c6x-lp-act cpu) 0) (,buffer cpu (c6x-lp-lbc cpu) (c6x-lp-live cpu) mask))
                 (when (/= (c6x-lp-drain cpu) 0) (,buffer cpu (c6x-lp-olbc cpu) (c6x-lp-old cpu) mask))))
             (when (= fetch 1)
               (loop while (< k (c6x-pk-n cpu)) do
                 ;; A refusal leaves the state as it is, with the pc at the instruction.
                 (when (= (c6x-stop cpu) 3) (return-from ,packet 0))
                 (,pmem cpu k loading)
                 (setq k (+ k 1))))
             (when (/= (c6x-stop cpu) 3) (setf (c6x-pc cpu) pc))
             0)))
       (defun ,step (cpu)
         "Run one cycle; 1 if the CPU has stopped."
         (declare (type c6x-cpu cpu))
         (with-isa (,isa)
           (block c6x-sem
             (when (and (= (c6x-stop cpu) 1) (/= (mcall pending-interrupt) 0)) (setf (c6x-stop cpu) 0))
             (when (/= (c6x-stop cpu) 0) (return-from c6x-sem 1))
             (setf (c6x-units cpu) 0 (c6x-lp-back cpu) 0)
             (let* ((slot (logand (c6x-cycle cpu) 7)) (kind (aref (c6x-br-on cpu) slot)))
               (when (/= kind 0)
                 ;; A taken branch ends the loop; while it reloads, only its fetch (7.14).
                 (when (/= (c6x-lp-on cpu) 0)
                   (if (= (c6x-lp-fill cpu) 2) (setf (c6x-lp-off cpu) 1) (mcall loop-idle)))
                 (setf (aref (c6x-br-on cpu) slot) 0
                       (c6x-pc cpu) (aref (c6x-br-pc cpu) slot)
                       (c6x-stall cpu) 0 (c6x-idle cpu) 0)
                 (when (/= kind +br-plain+) (setf (c6x-lp-back cpu) 1))
                 (mcall return-context kind)))
             (mcall loop-begin)
             ;; The later halves of double-precision instructions.
             (let ((slot (logand (c6x-cycle cpu) 3)) (k 0))
               (declare (type (unsigned-byte 32) k))
               (setf (c6x-late cpu) 1)
               (loop while (< k (aref (c6x-lq-n cpu) slot)) do
                 (setf (c6x-lat0 cpu) (aref (c6x-lq-lat0 cpu) (+ (* slot 8) k))
                       (c6x-lat1 cpu) (aref (c6x-lq-lat1 cpu) (+ (* slot 8) k)))
                 (,issue cpu (aref (c6x-lq-word cpu) (+ (* slot 8) k)) 0)
                 (setq k (+ k 1)))
               (setf (c6x-late cpu) 0 (aref (c6x-lq-n cpu) slot) 0))
             (let ((m (if (= (c6x-lp-on cpu) 0) (mcall pending-interrupt) 0)))
               (when (/= m 0) (mcall take-interrupt m)))
             (let ((fetch 0))
               (declare (type (unsigned-byte 32) fetch))
               (cond
                 ((/= (c6x-stall cpu) 0) (setf (c6x-stall cpu) (- (c6x-stall cpu) 1)))
                 ((/= (c6x-idle cpu) 0) nil)
                 (t (setq fetch (mcall loop-fetches))))
               (,packet cpu fetch))
             (when (= (c6x-stop cpu) 3) (return-from c6x-sem 1))
             (when (/= (logand (c6x-trap cpu) 8) 0) (mcall note-exception +exc-conflict+))
             (mcall commit)
             (mcall loop-end)
             (mcall take-exception)
             (when (and (/= (c6x-idle cpu) 0) (= (c6x-left cpu) 0) (= (c6x-br-left cpu) 0) (= (c6x-stop cpu) 0))
               (setf (c6x-stop cpu) 1))
             0)))
       (defun ,run (cpu n)
         "Run up to N cycles, stopping early on IDLE, a stop or a refusal; returns the cycles run."
         (declare (type c6x-cpu cpu) (type (unsigned-byte 32) n))
         (let ((k 0) (stopped 0))
           (declare (type (unsigned-byte 32) k stopped))
           (loop while (and (< k n) (= stopped 0)) do
             (setq stopped (,step cpu))
             (when (= stopped 0) (setq k (+ k 1))))
           k)))))

(defmacro define-c6x-cpus ()
  `(progn ,@(mapcar (lambda (m) `(define-c6x-cpu ,m)) (c6x-models))))
(define-c6x-cpus)
