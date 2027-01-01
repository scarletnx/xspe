;;;; mopcomp.lisp - a machine's operations put together from those that MOP-SOLVE found, as the tables a translator reads.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; mopsolv.lisp finds what single instructions do (derived at build time into <build>/tools/cbcaot/mops/<name>.lisp, DEFMOPS). A translator
;;;; wants every operation of *MOP-OPS* on every machine: here a missing one is a sequence of others (a 32-bit
;;;; constant of a high part and a sum, a byte's zero extension of two shifts), and a sequence is an encoding like
;;;; any other: its bytes one after another, its slot the parts' together.
;;;;
;;;; (DEFMACH name ...) says what is not in an instruction: the ELF file's facts and the system call.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *mops* (make-hash-table :test 'equal) "machine -> (word order nop entries)")
  (defvar *machs* nil "the machines' DEFMACH plists, last first")

  (defstruct (mope (:conc-name mope-)) "an encoding: its bytes, the constant with no bit flipped, ((bit . weight) ...)"
    bytes (base 0) slot)

  (defparameter *mop-ops*
    (append (loop for op in '(mov add sub and or xor)
                  append (loop for d in '(t0 t1 t2) append (loop for s in '(t0 t1 t2) unless (eq d s) collect (list op d s))))
            '((ldc t0) (ldc t1) (ldc t2) (ldc a) (stc t0) (stc t1) (stc t2)
              (ld t0 a) (ld t1 a) (st t0 a) (st t1 a) (ldb t0 a) (ldb t1 a) (stb t0 a) (stb t1 a)
              (jr t0) (li t0) (li t1) (li t2) (lif t0) (lif t1) (lif t2) (lif c) (addi t0) (addi a) (mov a t0) (nop) (trap)
              (ldx 0) (ldx 1) (ldx 2) (ldx 3) (ldx 4) (ldx 5) (ldx 6) (stx 0) (stx 1) (stx 2) (subi a)))
    "the operations of a translator, by number; then come the shifts, (shl d k) and (shr d k)")

  (defun mope-fits (e v w)
    "the slot settings that make V of encoding E, a list of bits, or :no. The lowest bit still wrong is put right
     by the weight of that size, + or -"
    (let* ((mask (1- (ash 1 w))) (r (logand mask (- v (mope-base e)))) (out nil))
      (dotimes (k w (if (= r 0) out :no))
        (when (= r 0) (return out))
        (when (logbitp k r)
          (let ((x (or (find (ash 1 k) (mope-slot e) :key #'cdr) (find (- (ash 1 k)) (mope-slot e) :key #'cdr))))
            (unless x (return :no))
            (push (car x) out)
            (setq r (logand mask (- r (cdr x)))))))))

  (defun mope-covers-p (e lo hi step w)
    "does E's slot make every STEPth constant from LO below HI? Tried at the powers of two around, and all of a short range"
    (if (<= (/ (- hi lo) step) 4096)
        (loop for v from lo below hi by step always (listp (mope-fits e v w)))
        (and (listp (mope-fits e lo w)) (listp (mope-fits e (- hi step) w))
             (loop for k from 0 below w always (or (>= (+ lo (ash 1 k)) hi) (/= 0 (mod (ash 1 k) step)) (listp (mope-fits e (+ lo (ash 1 k)) w))))
             (loop with x = 12345 repeat 400
                   do (setq x (mod (+ (* x 1103515245) 12345) (ash 1 62)))
                   always (listp (mope-fits e (+ lo (* step (mod (ash x -7) (floor (- hi lo) step)))) w))))))

  (defun mope-pow2-p (n) (let ((a (abs n))) (and (/= a 0) (= 0 (logand a (1- a))))))

  (defun mop-entry (name key)
    "the encoding that was found for KEY, its no-ops after it, or nil"
    (destructuring-bind (w order nop . entries) (gethash name *mops*)
      (declare (ignore order w))
      (let ((x (cdr (assoc key entries :test #'equal))))
        (and x (make-mope :bytes (append (first x) (loop repeat (second x) append nop)) :base (third x)
                          :slot (remove-if-not (lambda (y) (mope-pow2-p (cdr y))) (fourth x)))))))

  (defun mope-seq (w &rest es)
    "the encodings ES one after another, each (encoding . factor of its constant), or an encoding with none;
     nil where one is missing"
    (let ((bytes nil) (base 0) (slot nil))
      (dolist (x es (make-mope :bytes bytes :base (logand base (1- (ash 1 w))) :slot slot))
        (let ((e (if (consp x) (car x) x)) (f (if (consp x) (cdr x) 0)))
          (unless e (return nil))
          (unless (= f 0)
            (setq base (+ base (* f (mope-base e)))
                  slot (append slot (loop for (b . v) in (mope-slot e)
                                          when (< (abs (* v f)) (ash 1 w))
                                            collect (cons (+ b (* 8 (length bytes))) (* v f))))))
          (setq bytes (append bytes (mope-bytes e)))))))

  (defun mope-set (e v w)
    "E with the constant V, as an encoding without a slot, or nil"
    (and e (let ((bits (mope-fits e v w)))
             (and (listp bits)
                  (make-mope :bytes (loop for b in (mope-bytes e) for i from 0
                                          collect (logxor b (loop for x in bits when (= (floor x 8) i) sum (ash 1 (mod x 8))))))))))

  (defun mop-shift (name op d k w)
    "a shift by K: found, or the fewest found ones that add up to it"
    (let ((best (make-array (1+ k) :initial-element nil)))
      (setf (aref best 0) (make-mope))
      (loop for n from 1 to k
            do (loop for j from 1 to n
                     do (let ((e (mop-entry name (list op d j))) (r (aref best (- n j))))
                          (when (and e r)
                            (let ((s (mope-seq w r e)))
                              (when (or (null (aref best n)) (< (length (mope-bytes s)) (length (mope-bytes (aref best n)))))
                                (setf (aref best n) s)))))))
      (aref best k)))

  (defun mop-short-li (name d w)
    "a constant in one instruction, or what adds one to 0"
    (let ((li (mop-entry name (list 'li d))) (ad (mop-entry name (list 'addi d))))
      (cond ((and li (mope-covers-p li 0 32 1 w)) li)
            ((and ad (mope-covers-p ad 0 16 1 w) li (mope-set li 0 w)) (mope-seq w (mope-set li 0 w) (cons ad 1)))
            (t li))))

  (defun mop-full-li (name d w bits)
    "any constant of BITS bits, always in the same number of bytes: what an address takes"
    (let* ((li (mop-short-li name d w)) (hi (mop-entry name (list 'lih d))) (best nil) (n bits)
           (parts (remove nil (list (mop-entry name (list 'addi d)) (mop-entry name (list 'ori d))
                                    ;; an exclusive OR adds where the bits are 0, which a shift has made them
                                    (mop-entry name (list 'xori d))))))
      (flet ((keep (e) (when (and e (mope-covers-p e 0 (ash 1 bits) 1 w)
                                  (or (null best) (< (length (mope-bytes e)) (length (mope-bytes best)))))
                         (setq best e))))
        (when li (keep li))
        (dolist (p parts) (when hi (keep (mope-seq w (cons hi 1) (cons p 1)))))
        (unless best
          ;; a piece at a time from the top, C bits each: d = d * 2^C + piece
          (dolist (p parts)
            (let ((c (loop for c from 16 downto 1 when (mope-covers-p p 0 (ash 1 c) 1 w) return c)))
              (when (and c li (mop-shift name 'shl d c w))
                (loop while (and (> c 8) (/= 0 (mod c 8))) do (decf c))
                (let* ((k (ceiling n c)) (top (if (mope-covers-p li 0 (ash 1 (min c (- n (* c (1- k))))) 1 w) li nil))
                       (sh (mop-shift name 'shl d c w)) (seq nil))
                  (unless top (setq top (let ((z (mope-set li 0 w))) (and z (mope-seq w z (cons p 1))))))
                  (when (and top sh)
                    (setq seq (list (cons top (ash 1 (* c (1- k))))))
                    (loop for j from (- k 2) downto 0
                          do (setq seq (append seq (list sh (cons p (ash 1 (* c j)))))))
                    (keep (apply #'mope-seq w seq))))))))
        best)))

  (defun mop-need (mach key)
    "the encoding of operation KEY of machine MACH, or nil"
    (let* ((name (getf mach :mops)) (w (first (gethash name *mops*))) (wb (/ w 8)) (op (first key)) (d (second key)) (s (third key)))
      (flet ((e (&rest k) (mop-entry name k)))
        (case op
          (nop (make-mope :bytes (third (gethash name *mops*))))
          (trap (make-mope :bytes (getf mach :trap)))
          (mov (or (e 'mov d s)
                   (mope-seq w (mope-set (mop-short-li name d w) 0 w) (e 'add d s))
                   (mope-seq w (mope-set (mop-short-li name d w) 0 w) (e 'or d s))))
          (sub (or (e 'sub d s)
                   ;; d - s = ~(~d + s)
                   (let ((x (mope-set (e 'xori d) (1- (ash 1 w)) w))) (mope-seq w x (e 'add d s) x))))
          (and (or (e 'and d s)
                   ;; VAX has d and not s alone: s is inverted for it, and put back
                   (let ((x (mope-set (e 'xori s) (1- (ash 1 w)) w))) (mope-seq w x (e 'bic d s) x))))
          ((or xor add) (e op d s))
          ((ldc stc)
           (let ((direct (cond ((eq op 'stc) (e 'st d 'c))
                               ((e 'ld d 'c))
                               ;; an address register that no word is loaded in (Cyber 180): through X0
                               ((eq d 'a) (let ((x (e 'ld 'x0 'c)) (y (e 'mov 'a 'x0))) (and x y (mope-seq w (cons x 1) y)))))))
             (if (and direct (mop-c-bias mach))
                 direct
                 ;; no reach: the address in A. A load of A itself too
                 (let ((la (mop-full-li name 'a w 31)) (x (if (eq op 'ldc) (e 'ld d 'a) (e 'st d 'a))))
                   (and la x (mope-seq w (cons la 1) (mope-set x 0 w)))))))
          ((ld st) (e op d s))
          (ldb (or (e 'ldb d s)
                   (let ((x (e 'ldbs d s)) (l (mop-shift name 'shl d (- w 8) w)) (r (mop-shift name 'shr d (- w 8) w)))
                     (and x l r (mope-seq w (cons x 1) l r)))
                   (mope-seq w (mope-set (mop-short-li name d w) 0 w) (cons (e 'ldbm d s) 1))))
          (stb (e 'stb d s))
          (jr (or (e 'jr d) (mope-seq w (e 'mov 'a d) (e 'jr 'a)) (mope-seq w (e 'mov 'v d) (e 'jr 'v))))
          (li (mop-short-li name d w))
          (lif (or (mop-full-li name d w 31)
                   (and (eq d 'c) (mope-seq w (cons (mop-full-li name 't0 w 31) 1) (or (e 'mov 'c 't0))))))
          (addi (e 'addi d))
          (subi (or (e 'subi d) (make-mope))) ; only where there is one
          (ldx (let ((r (nth d (getf mach :args)))) (if r (mop-need-x mach 'ld r wb) (make-mope))))
          (stx (let ((r (nth d (getf mach :results)))) (if r (mop-need-x mach 'st r wb) (make-mope))))
          (t (error "MOP-NEED: ~S" key))))))

  (defun mop-need-x (mach op r wb)
    (declare (ignore wb))
    (let ((name (getf mach :mops)))
      (if (mop-c-bias mach)
          (mop-entry name (list op r 'c))
          ;; through A: the last to be loaded where it is an argument too
          (mope-seq (first (gethash name *mops*)) (cons (mop-full-li name 'a (first (gethash name *mops*)) 31) 1)
                    (let ((x (mop-entry name (list op r 'a)))) (and x (mope-set x 0 (first (gethash name *mops*)))))))))

  (defun mop-c-bias (mach)
    "how far into the state C points for its loads and stores to reach 4096 bytes: 0, 2048 or the last word; nil: they do not"
    (let* ((name (getf mach :mops)) (w (first (gethash name *mops*))) (wb (/ w 8)) (es nil))
      (dolist (r '(t0 t1 t2)) (push (mop-entry name (list 'ld r 'c)) es) (push (mop-entry name (list 'st r 'c)) es))
      (and (notany #'null es)
           (dolist (b (list 0 2048 (- 4096 wb)) nil)
             (when (every (lambda (e) (mope-covers-p e (- b) (- 4096 b) wb w)) es) (return b))))))

  (defun mach-ops (mach)
    "every operation's encoding, in the order of *MOP-OPS* and then the shifts; :missing those there are none of"
    (let* ((name (getf mach :mops)) (w (first (gethash name *mops*))))
      (append (mapcar (lambda (k) (or (mop-need mach k) (list :missing k))) *mop-ops*)
              (loop for op in '(shl shr)
                    append (loop for d in '(t0 t1 t2)
                                 append (loop for k from 1 below 64
                                              collect (if (< k w) (or (mop-shift name op d k w) (list :missing (list op d k)))
                                                          (make-mope))))))))

  (defun mach-missing (mach) (loop for e in (mach-ops mach) when (consp e) collect (second e))))

(defmacro defmops (name word order nop &rest entries)
  "what MOP-SOLVE found for NAME"
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setf (gethash ,name *mops*) '(,word ,order ,nop ,@entries))))

(defmacro defmach (name &rest plist)
  "a machine that a program is written for: :TARGETS xcc's targets whose bitcode it runs, :MOPS its DEFMOPS, :MACHINE and :FLAGS the ELF header's e_machine and
   e_flags, :PAGE the largest page of its systems, :TRAP the system call instruction's bytes (with no-ops where it has a
   delay slot), :ARGS the registers of the number and the arguments, :RESULTS those of the result, the error flag and
   the start's data (T0, T1, T2, A, C or X0...: the solver's names), :ARGC where argc is from there, argv, the
   environment and the auxiliary vector after it (default 0: the stack pointer points at it), :ERR how an error shows,
   :NUMBERS its system calls', :OPEN-FLAGS its O_CREAT, O_EXCL, O_TRUNC and O_APPEND where not Linux's generic ones"
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *machs* (cons '(:name ,name ,@plist) (remove ,name *machs* :key (lambda (x) (getf x :name)) :test #'equal)))))
