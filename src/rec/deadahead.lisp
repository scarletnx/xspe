;;;; deadahead.lisp - fields of a register that a later instruction of the block overwrites unread (host-neutral)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A guest's operation may say more of itself than its result: which class it has, whether it was rounded. The next
;;;; operation says it again, and mostly nothing asked in between. The pair has a plan without that beside the whole one,
;;;; under the contract (dead-fields SLOT MASK) (core's FP-DEAD-ITEMS), and this file says where the contract holds: the
;;;; block's first pass looks on from an instruction that sets such bits, as far as the block goes, for the ones that
;;;; set them again before one reads them (DEAD-AHEAD-FORM). An instruction that ends the block or stands before a
;;;; hook lets nothing pass, so at every exit of a block the register is right.
;;;;
;;;; Which instruction reads the bits and which sets them is from its description (core's FIELD-USE). One that traps reads
;;;; them, as the handler sees the register, but for a trap that the one that set them has passed (the unit is off); and so
;;;; does one whose effects are not followed. A load or a store does not: the
;;;; bits are ones that a fault inside a block may show stale (DEFFLOAT-MODE :stale-at-fault).
;;;;
;;;; A block may end before the instruction that was counted on: it had no room, or a region was joined early. It is then
;;;; made again without looking on (*REC-DEAD-REACH*). An ahead-of-time block does without: its notes of a block being
;;;; written cannot be taken back.

(in-package :rec)

(declaim (type u32 *rec-dead-reach* *rec-dead-look*) (type u64 *rec-dead-again*) (type (simple-array u32 (*)) *rec-dead-ahead*))
(define-tls *rec-dead-reach* *rec-dead-look* *rec-dead-ahead*)
(defparameter *rec-dead-reach* 0 "how many instructions the block needs for what its fields were called dead by")
(defparameter *rec-dead-look* 1 "0: the block being made does without")
(defparameter *rec-dead-again* 0 "blocks made again, as they ended before that")
(defparameter *rec-dead-ahead* (make-array #.+rec-max-insns+ :element-type 'u32 :initial-element 0) "the bits dead after each instruction")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun plans-dead-fields (plans)
    "(slot . mask), the bits of the register that PLANS ((name variant...) ...) leave as they were under a contract while they
     write the rest of it, or nil; two registers are an error: the glue follows one (*REC-TRACK-OFF*)"
    (let ((out nil))
      (dolist (x plans out)
        (dolist (v (cdr x))
          (loop for (slot . mask) in (isel::contract-dead-masks (second v))
                when (find-if (lambda (w) (core::slot-write-p w slot)) (third v))
                  do (cond ((null out) (setq out (cons slot mask)))
                           ((eq (car out) slot) (setf (cdr out) (logior (cdr out) mask)))
                           (t (error "~S and ~S: a block follows the dead fields of one register" (car out) slot))))))))

  (defun fields-use-cases (isa slot mask)
    "-> (values read set): clauses ((NUMBER ...) BITS) over ISA's instruction numbers, the bits MASK of SLOT that an
     instruction reads and those that it sets whatever they were; one that does neither is in no clause"
    (let* ((isel::*trap-guests* (adjoin isa isel::*trap-guests*)) (clauses (list nil nil))
           (uses (loop for insn in (isa-insn-list isa)
                       for e = (isel::guest-effects isa insn (isel::guest-assumptions insn))
                       collect (if (eq e :fail) (list insn mask 0) (list* insn (append (multiple-value-list (core:field-use e slot mask)) (list e))))))
           (trap (lambda (u) (cdr (assoc isel::*guest-trap-place* (fourth u) :test #'equal))))
           ;; what every one that sets them traps on (the unit is off) did not hold there, so it does not after it until one
           ;; writes what is tested
           (traps (remove-duplicates (loop for u in uses unless (= (third u) 0) collect (funcall trap u)) :test #'equal))
           (passed (and (null (cdr traps)) (car traps))) (tested (writes-slot-reads (list (cons nil passed)))))
      (flet ((note (k bits insn)
               (let ((c (find bits (nth k clauses) :key #'second)))
                 (if c (push (insn-index insn) (first c)) (when (/= bits 0) (push (list (list (insn-index insn)) bits) (nth k clauses)))))))
        (dolist (u uses)
          (destructuring-bind (insn reads sets &optional e) u
            (let ((all (or (not (member (funcall trap u) (list nil passed) :test #'equal))
                           (some (lambda (w) (and (eq (caar w) :slot) (member (second (car w)) tested))) e))))
              (note 0 (if all mask reads) insn)
              (note 1 (if all 0 sets) insn)))))
      (values-list (mapcar (lambda (cs) (mapcar (lambda (c) (list (reverse (first c)) (second c))) cs)) clauses))))

  (defun dead-ahead-defs (prefix isa decode fields)
    "PREFIX's FIELDS-READ and FIELDS-SET, of an instruction word: FIELDS-USE-CASES of FIELDS, PLANS-DEAD-FIELDS' (slot . mask)"
    (multiple-value-bind (reads sets) (fields-use-cases isa (car fields) (cdr fields))
      (loop for (name cases what) in `(("FIELDS-READ" ,reads "that INSN reads") ("FIELDS-SET" ,sets "that INSN sets whatever they were"))
            collect `(defun ,(rec-guest-name prefix name) (insn)
                       ,(format nil "the bits #x~X of ~(~A~) ~A" (cdr fields) (car fields) what)
                       (declare (type u32 insn))
                       (case (,decode insn) ,@cases (t 0))))))

  (defun dead-ahead-form (prefix insn pc n next word hook ends stop)
    "a form that notes the bits dead after INSN, the block's N-th, at PC, for *REC-DEAD-AHEAD* and *REC-DEAD-FIELDS*. NEXT
     (pc) -> the form of the address after it, WORD (pc) -> that of the word there; HOOK and ENDS the guest's tests of a word,
     STOP (pc) -> a test that no block goes on there"
    `(let ((want (if (or (= *rec-dead-look* 0) (= *rec-aot* 1) (rec-prefix-exit-p)) 0 (,(rec-guest-name prefix "FIELDS-SET") ,insn)))
           (dead 0) (k (+ ,n 1)) (kpc ,pc))
       (declare (type u32 want dead k) (type u64 kpc))
       (when (and (/= want 0) (not (,ends ,insn)))
         (loop
           (setq kpc ,(funcall next 'kpc))
           (when (or (>= k +rec-max-insns+) ,(funcall stop 'kpc)) (return))
           (let ((w ,(funcall word 'kpc)))
             (when (,hook w) (return))
             (setq want (logandc2 want (,(rec-guest-name prefix "FIELDS-READ") w)))
             (let ((set (logand want (,(rec-guest-name prefix "FIELDS-SET") w))))
               (declare (type u32 set))
               (setq k (+ k 1))
               (when (/= set 0)
                 (setq dead (logior dead set) want (logandc2 want set))
                 (when (> k *rec-dead-reach*) (setq *rec-dead-reach* k))))
             (when (or (= want 0) (,ends w)) (return)))))
       (setf (aref *rec-dead-ahead* ,n) dead)
       (setq *rec-dead-fields* dead))))

(defun rec-dead-begin (off mask)
  "a block's first pass begins: the bits MASK of the register at OFF are followed, and none is dead"
  (declare (type u32 off mask))
  (setq *rec-track-off* off *rec-track-mask* mask *rec-dead-fields* 0 *rec-dead-reach* 0)
  (dotimes (i +rec-max-insns+) (setf (aref *rec-dead-ahead* i) 0))
  nil)
