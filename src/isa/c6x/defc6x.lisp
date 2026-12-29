;;;; defc6x.lisp - encoding registry (DEFC6XENC) and predicated instruction macro (DEFC6X).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.c6x)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defstruct c6x-enc-rec
    name pattern predp fu pipe models syntax also)

  (defvar *c6x-encs* (make-hash-table :test #'eq))
  (defvar *c6x-enc-order* nil)

  (defun c6x-encodings (m)
    "List of (name pattern predp fu syntax) for model keyword M in definition order."
    (let ((out nil))
      (dolist (rec (reverse *c6x-enc-order*))
        (when (member m (c6x-enc-rec-models rec))
          (push (list (c6x-enc-rec-name rec)
                      (c6x-enc-rec-pattern rec)
                      (c6x-enc-rec-predp rec)
                      (c6x-enc-rec-fu rec)
                      (c6x-enc-rec-syntax rec))
                out)))
      (nreverse out)))

  (defun find-c6x-enc (name)
    (or (gethash name *c6x-encs*)
        (error "unknown TI C6x encoding ~S" name))))

(defmacro defc6xenc (name pattern &key (pred nil) fu pipe in syntax also)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (let ((rec (make-c6x-enc-rec :name ',name :pattern ,pattern :predp ,pred
                                  :fu ,fu :pipe ,pipe :models ',in :syntax ,syntax :also ',also)))
       (unless (gethash ',name *c6x-encs*)
         (push rec *c6x-enc-order*))
       (setf (gethash ',name *c6x-encs*) rec))
     ',name))

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; Pipeline type of the opcode table -> (delay slots; 1 when the low word of a pair is
  ;; written one cycle before the high word; cycles from the read of the low source words to
  ;; the read of the high ones). [TIC6X-CPU] chapter 4 and the Delay Slots line of each instruction.
  ;; MPYDP reads src2's high word one cycle before src1's; both must hold still for four
  ;; cycles, so one read in the later cycle sees the same values.
  (defparameter *c6x-pipes*
    '((:nop 0 0 0) (:1cycle 0 0 0) (:1616-m 1 0 0) (:4cycle 3 0 0) (:store 0 0 0) (:load 4 0 0)
      (:branch 5 0 0) (:2cycle-dp 1 1 0) (:intdp 4 1 0) (:dpcmp 1 0 1) (:addsubdp 6 1 1)
      (:mpyi 8 0 0) (:mpyid 9 1 0) (:mpydp 9 1 2) (:mpyspdp 6 1 1) (:mpysp2dp 4 1 0)))

  (defun c6x-enc-timing (rec)
    "(delay split lag) of encoding REC. The opcode table files MPYSP2DP under MPYSPDP; its
     results come in cycles 4 and 5 [TIC6X-CPU]."
    (let ((pipe (if (search "MPYSP2DP" (symbol-name (c6x-enc-rec-name rec))) :mpysp2dp (c6x-enc-rec-pipe rec))))
      (or (rest (assoc pipe *c6x-pipes*))
          (error "TI C6x ~S: unknown pipeline type ~S" (c6x-enc-rec-name rec) pipe)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun c6x-enc-rec-in-loop (rec)
    "True if a model with a loop buffer has the encoding."
    (intersection (c6x-enc-rec-models rec) '(:c64xp :c674x)))
  (defun c6x-enc-unit (rec)
    "What the loop buffer sees of an encoding: the bit of SPMASK of its functional unit on side
     1, and the instruction bit that adds one for side 2; 8 for no unit, 9 for BNOP with a
     displacement, which has a unit in the encoding only. A load or store has the side of
     its address."
    (cond ((eq (c6x-enc-rec-name rec) 'bnop.s) '(9 nil))
          (t (ecase (c6x-enc-rec-fu rec)
               (:nfu '(8 nil)) (:l '(0 1)) (:s '(2 1)) (:m '(6 1))
               (:d (if (search "y:1" (c6x-enc-rec-pattern rec)) '(4 7) '(4 1))))))))

(defmacro defc6x (name options &body body)
  "Define TI C6x instruction NAME for every loaded model whose encoding table contains it.
   A predicated encoding (:pred t) runs BODY only when its condition holds, and the form
   :always in either case. BODY sees DLY, the
   delay slots of its results, SPLIT, and UNIT, the first SSR bit of its functional unit."
  (let* ((rec (find-c6x-enc name))
         (pat (c6x-enc-rec-pattern rec))
         (timing (c6x-enc-timing rec))
         (lag (third timing))
         (models (remove-if-not (lambda (m) (member m (c6x-enc-rec-models rec)))
                                (c6x-models)))
         (doc (getf options :doc))
         (always (getf options :always))
         (unit (ecase (c6x-enc-rec-fu rec) (:l 0) (:s 2) (:m 4) ((:d :nfu) 0)))
         (cond-form (cond ((not (c6x-enc-rec-predp rec)) nil)
                          ;; The condition is read in the first cycle only.
                          ((> lag 0) `(or (/= (c6x-late cpu) 0) (= (mcall pred-ok creg z) 1)))
                          (t `(= (mcall pred-ok creg z) 1))))
         ;; The loop buffer runs some packets as NOPs.
         (cond-form (cond ((not (c6x-enc-rec-in-loop rec)) cond-form)
                          (cond-form `(and (= (c6x-quiet cpu) 0) ,cond-form))
                          (t '(= (c6x-quiet cpu) 0))))
         (inner `(let ((dly ,(- (first timing) lag)) (split ,(second timing)) (unit ,unit))
                   (declare (ignorable dly split unit))
                   ,@body)))
    `(progn
       ,@(mapcar (lambda (m)
                   `(definsn ,(c6x-model-isa m) ,name ,pat
                      (:doc ,doc)
                      (block c6x-sem
                        ,@(when (eq (c6x-enc-rec-pipe rec) :branch)
                            ;; Taken or not, a branch holds off interrupts for its delay slots.
                            `((setf (c6x-br-left cpu) 6)))
                        ,@(when (eq (c6x-enc-rec-pipe rec) :load)
                            ;; A protected load is followed by its delay slots as nops.
                            `((when (= (c6x-prot cpu) 1) (setf (c6x-stall cpu) (max (c6x-stall cpu) 4)))))
                        ,@(when always (list always))
                        ,(if cond-form `(when ,cond-form ,inner) inner)
                        0)))
                 models)
       ',name)))

(defmacro with-dp-sources (lag ((a side-a idx-a) (b side-b idx-b)) &body body)
  "BODY with the pairs A and B, whose low words are read now and whose high words LAG cycles
   later: the step runs the instruction again in that cycle with C6X-LATE set."
  `(if (= (c6x-late cpu) 0)
       (setf (c6x-lat0 cpu) (rf ,side-a (mcall get-pair ,side-a ,idx-a))
             (c6x-lat1 cpu) (rf ,side-b (mcall get-pair ,side-b ,idx-b))
             (c6x-lag cpu) ,lag)
       (let ((,a (logior (c6x-lat0 cpu)
                         (ash (the (unsigned-byte 64) (rf ,side-a (+ (mcall get-pair ,side-a ,idx-a) 1))) 32)))
             (,b (logior (c6x-lat1 cpu)
                         (ash (the (unsigned-byte 64) (rf ,side-b (+ (mcall get-pair ,side-b ,idx-b) 1))) 32))))
         (declare (type (unsigned-byte 64) ,a ,b))
         ,@body)))
