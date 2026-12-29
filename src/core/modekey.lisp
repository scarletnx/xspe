;;;; modekey.lisp - the number that tells a guest's modes apart, in the form that the host makes fastest.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A recompiler that makes a block for the mode its thread has finds the block by a key that holds the mode (src/rec,
;;;; REC-KEY-IN-MODE). Which bits of the guest's registers count is the guest's to say, for each of the build's modes
;;;; (DEFFLOAT-MODE :depends, FLOAT-MODE-DEPENDS): what an HLE build drops, an MLE keeps. The rest is a don't-care. The
;;;; number is made at each look-up of a block, so its form is searched for and none is written: MODE-KEY-FORM makes
;;;; the forms there are, asks the host's price of each (COVER, isel's) and gives the cheapest that is proved.
;;;;
;;;; A part is a register, (SLOT WIDTH CARE CONST START): CARE the bits that count, CONST those that the hardware holds at
;;;; one value (DEFREGS :keep), START the value a thread begins with. A form takes of each part what counts, shifts it to
;;;; a place where no other part's bits are, and joins them:
;;;;
;;;;   - no AND where every other bit of the register is constant, and either mask where some are;
;;;;   - the start's bits turned in the part ((logand (lognot x) CARE)) or in the whole, by one LOGXOR at the end;
;;;;   - no shift where the places are apart without; else as few as will do. A register that cannot be placed whole is
;;;;     taken by its runs of bits.
;;;;
;;;; What is proved of a form, for all values of the registers whose constant bits are what they are:
;;;;
;;;;   - each part's bits come back out of it: no two modes have one number;
;;;;   - it is the same with the start's value in every bit that does not count: no mode has two;
;;;;   - it is 0 for the start's values, so a program that stays in the start's mode has the keys that it would have
;;;;     without a mode in them;
;;;;   - it is below 2^BITS.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun mask-runs (mask)
    "((pos width) ...): the runs of ones in MASK, from the lowest"
    (let ((out nil) (at 0))
      (loop (when (= (ash mask (- at)) 0) (return (nreverse out)))
            (if (logbitp at mask)
                (let ((w (loop for i from at while (logbitp i mask) count t)))
                  (push (list at w) out)
                  (incf at w))
                (incf at)))))

  (defun mode-key-shifts (masks bits)
    "the lists of shifts, one for each of MASKS, that put these apart below 2^BITS: those of the fewest shifts there are"
    (let ((n (length masks)))
      (labels ((place (ms left taken)
                 ;; the lists for MS with LEFT shifts among them, TAKEN the bits that are used
                 (cond ((null ms) (and (= left 0) (list nil)))
                       ((> left (length ms)) nil)
                       (t (let ((m (first ms)) (out nil))
                            (flet ((try (s left)
                                     (let ((at (ash m s)))
                                       (when (and (= (ash at (- s)) m) (= (logand at taken) 0) (= (ash at (- bits)) 0))
                                         (dolist (more (place (rest ms) left (logior taken at))) (push (cons s more) out))))))
                              (try 0 left)
                              (when (> left 0)
                                (loop for s from (- (1- (integer-length m))) to (1- bits)
                                      unless (= s 0) do (try s (1- left)))))
                            (nreverse out))))))
        (loop for k from 0 to n
              do (let ((found (place masks k 0))) (when found (return found)))))))

  (defun mode-key-terms (part shift bits)
    "((term . turned) ...): the ways to take PART's bits, shifted by SHIFT, below 2^BITS; TURNED is what the start's values
     leave in the term"
    (destructuring-bind (slot width care const start) part
      (let* ((x `(:slot ,slot)) (all (1- (ash 1 width))) (out nil))
        (flet ((add (form left)
                 (pushnew (cons (if (= shift 0) form `(ash ,form ,shift)) (ash left shift)) out :test #'equal)))
          (add `(logand ,x ,care) (logand start care))
          (when (/= (logand start care) 0) (add `(logand (lognot ,x) ,care) (logandc2 care start)))
          ;; a bit that is constant may stay: the whole's LOGXOR takes it out
          (let ((wide (logior care const)))
            (when (and (/= wide care) (= (ash (ash wide shift) (- shift)) wide) (= (ash wide (- shift bits)) 0))
              (add (if (= wide all) x `(logand ,x ,wide)) (logand start wide)))))
        (nreverse out))))

  (defun mode-key-candidates (parts bits)
    "((form (slot mask shift) ...) ...): the forms of PARTS (the header) below 2^BITS, each with the places of its bits"
    (labels ((products (lists) (if lists
                                   (loop for x in (first lists)
                                         append (mapcar (lambda (more) (cons x more)) (products (rest lists))))
                                   (list nil)))
             (forms (parts)
               (loop for shifts in (mode-key-shifts (mapcar #'third parts) bits)
                     for places = (mapcar (lambda (p s) (list (first p) (third p) s)) parts shifts)
                     append (loop for terms in (products (mapcar (lambda (p s) (mode-key-terms p s bits)) parts shifts))
                                  for whole = (if terms (reduce (lambda (a b) (list 'logior a b)) (mapcar #'car terms)) 0)
                                  for left = (reduce #'logior (mapcar #'cdr terms)) ; as the terms are joined
                                  collect (cons (if (= left 0) whole `(logxor ,whole ,left)) places))))
             (runs (part)
               (destructuring-bind (slot width care const start) part
                 (loop for (pos w) in (mask-runs care)
                       ;; a run is taken by its mask: what is constant between two of them is of neither
                       collect (list slot width (ash (1- (ash 1 w)) pos) 0 start)))))
      (or (forms parts) (forms (mapcan #'runs parts)))))

  (defun mode-key-claims (form places parts bits)
    "((a . b) ...): the equalities that make FORM, with PLACES, a key of PARTS below 2^BITS (the header)"
    (labels ((start (slot) (fifth (assoc slot parts)))
             (put (x how) (cond ((atom x) x)
                                ((eq (car x) :slot) (funcall how x))
                                (t (cons (car x) (mapcar (lambda (y) (put y how)) (cdr x)))))))
      (append
       (loop for (slot mask shift) in places
             collect (cons `(logand (:slot ,slot) ,mask)
                           `(logxor (logand ,(if (= shift 0) form `(ash ,form ,(- shift))) ,mask) ,(logand (start slot) mask))))
       (list (cons form (put form (lambda (x)
                                    (destructuring-bind (slot width care const start) (assoc (second x) parts)
                                      (declare (ignore slot const))
                                      `(logior (logand ,x ,care) ,(logand start (logxor care (1- (ash 1 width)))))))))
             (cons 0 (put form (lambda (x) (start (second x)))))
             (cons form `(wrap ,bits ,form))))))

  (defun mode-key-form (parts bits cover proved-p)
    "-> the cheapest form over (:slot SLOT) that is a key of PARTS, ((SLOT WIDTH CARE CONST START) ...), below 2^BITS (the
     header), the places of its bits, ((slot mask shift) ...), and its price; nil when none is. (COVER form): its price
     or nil; (PROVED-P a b assume): are A and B equal where ASSUME, a test, holds?"
    (let ((assume `(and ,@(loop for (slot nil nil const start) in parts
                                unless (= const 0) collect `(= (logand (:slot ,slot) ,const) ,(logand const start)))))
          (priced nil))
      (dolist (c (mode-key-candidates parts bits))
        (let ((price (funcall cover (car c)))) (when price (push (cons price c) priced))))
      (loop for (price form . places) in (stable-sort (nreverse priced) #'< :key #'car)
            when (every (lambda (claim) (funcall proved-p (car claim) (cdr claim) (and (cdr assume) assume)))
                        (mode-key-claims form places parts bits))
              do (return (values form places price))))))
