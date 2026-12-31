;;;; mopsolv.lisp - machine ops: the encodings of a few register operations of an ISA, found by running its own instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A program is translated to an ISA through some forty fixed operations on five registers: T0 T1 T2 (data),
;;;; A and C (addresses). Which instruction does each is not written down: MOP-SOLVE runs every encoding of the
;;;; ISA's DEFINSNs, with these registers in its fields, on the ISA's own step function from known states, and
;;;; keeps the encodings that do one of the operations and nothing else that the operations can see.
;;;;
;;;;   (add d s) (sub d s) (and d s) (or d s) (xor d s)   d = d op s, W bits
;;;;   (mov d s)                                           d = s
;;;;   (bic d s)                                           d = d and not s (where no (and d s) is)
;;;;   (shl d k) (shr d k)                                 a constant shift, one encoding for each k found
;;;;   (ld d b) (st s b)         slot                      the word at b + slot, in the memory's order
;;;;   (ldb d a) (stb s a)       slot                      a byte, zero-extended
;;;;   (ldbm d a)                slot                      a byte into the low 8 bits, the others kept
;;;;   (ldbs d a)                slot                      a byte, sign-extended (where no (ldb d a) is)
;;;;   (subi d)                  slot                      an addi whose constants are all 0 or less
;;;;   (lih d)                   slot                      a constant whose low bits are 0 (at least 8 of them)
;;;;   (li d) (addi d) (ori d) (xori d)  slot              a constant
;;;;   (jr s)                                              to the address in s
;;;;
;;;; A slot is the list of the encoding's bits that a constant is spread over, each with its weight: the constant
;;;; is the sum of the weights of the bits that are 1 (and of a base, the constant of the encoding as found). The
;;;; weights are measured, a bit at a time, and the sum then checked on random settings, so a split, scaled,
;;;; inverted or sign-extended field needs no description: its top bit just has a negative weight.
;;;;
;;;; Encodings are strings of bytes as they lie in memory. After one, SETTLE more steps (of the ISA's no-op) may
;;;; have to go by before its result is there: a branch's or a load's delay slots, part of the encoding found.
;;;;
;;;; What an ISA says (MOP-SOLVE): its step function, the constructor and the mode of its state, the registers. These
;;;; are the files tools/cbcaot/solve/<name>.lisp; what comes out, as a DEFMOPS, is tools/cbcaot/mops/<name>.lisp. With
;;;; that table loaded before the declaration nothing is searched: each of its entries is run and checked (MOP-CHECK).

(in-package :core)

(defvar *mop-seed* 88172645463325252)
(defun mop-random (bits)
  "BITS (at most 64) bits of a fixed xorshift sequence [VIGNA-XORSHIFT]: the same encodings are found every time"
  (let ((x *mop-seed*))
    (setq x (logand (logxor x (ash x 13)) #xFFFFFFFFFFFFFFFF))
    (setq x (logxor x (ash x -7)))
    (setq x (logand (logxor x (ash x 17)) #xFFFFFFFFFFFFFFFF))
    (setq *mop-seed* x)
    (ash x (- bits 64))))

(defstruct (mopm (:conc-name mopm-))
  name word order isas
  names          ; the operation registers' names, in the order of the vectors below
  numbers        ; what a field holds to name each
  getters setters
  others         ; (cpu): arbitrary values in the other registers
  make           ; () -> a state in its mode
  step           ; (cpu)
  pc             ; (cpu) -> the pc
  start          ; (cpu a): the next instruction is at A
  exc            ; (cpu) -> 0 where nothing went wrong and the machine still runs
  settle nop     ; the most no-ops after an encoding, and their bytes
  fix            ; ((field . value) ...): fields with one value (ARM's condition)
  (regw 7)       ; the widest field that may name a register
  (main 5)       ; the registers that every operation is looked for on: these five, and V
  (align 1)      ; an encoding is filled up to a multiple of this with no-ops
  (pad 0)        ; zeros after the unit: extension words, which the pc's advance counts in
  tail           ; lists of bytes that may follow the first unit, one list for each following byte
  units          ; (bytes) -> the bytes as they lie, or nil
  only           ; the names of the instructions to try, or nil for all
  without        ; the names of instructions not to take
  abits          ; the bits of the addresses that A and C hold, where that is less than a word, or nil
  fields         ; (insn) -> its fields ((name position width) ...), where the ISA keeps them elsewhere, or nil
  (code #x4000) (areg #x5100) (creg #x6200))

(defvar *mopm* nil)
(defvar *mop-found* nil "((op . operands) bytes settle base slot) ...")

(defvar *mop-wide* nil "is the ISA's memory the wide space?")
(defun mop-put8 (a v) (if *mop-wide* (host-wmem-write8 a v) (host-mem-write8 a v)))

(defun mop-mem (m a n)
  "the N bytes at A as a number of the machine's order"
  (let ((v 0))
    (dotimes (i n v)
      (let ((b (mop-byte (+ a (if (eq (mopm-order m) :le) (- n 1 i) i)))))
        (setq v (logior (ash v 8) b))))))

(defvar *mop-back* (make-hash-table) "address -> the byte put there before the run")
(defun mop-poke (a v) (setf (gethash a *mop-back*) v) (mop-put8 a v))
(defun mop-byte (a) (if *mop-wide* (host-wmem-read8 a) (host-mem-read8 a)))

;;; ---- one run ---------------------------------------------------------------------------------

(defstruct (mopr (:conc-name mopr-)) regs after pc changed)

(defun mop-state (m)
  "a sample: values for the registers, A and C at their places, the memory there"
  (let* ((w (mopm-word m)) (v (mapcar (lambda (n) (declare (ignore n)) (mop-random w)) (mopm-names m))))
    (setf (nth 3 v) (mopm-areg m) (nth 4 v) (mopm-creg m))
    v))

(defun mop-fill (m)
  (dolist (b (list (mopm-areg m) (mopm-creg m)))
    (loop for i from 0 below 16 do (mop-poke (+ b i) (logior (mop-random 8) (if (= i 0) 128 0))))))

(defun mop-put-code (m bytes)
  (let ((a (mopm-code m)) (nop (mopm-nop m)))
    (dolist (b bytes) (mop-put8 a b) (incf a))
    (when nop
      (dotimes (k (+ 2 (mopm-settle m)))
        (dolist (b nop) (mop-put8 a b) (incf a))))))

(defvar *mop-cpu* nil "the state of the last run")
(defvar *mop-uses* 0)
(defun mop-cpu (m fresh)
  "a state to run on: a fresh one to verify on; the search goes on with the last for a while, unless it stopped"
  (when (or fresh (null *mop-cpu*) (> (incf *mop-uses*) 100))
    (setq *mop-cpu* (funcall (mopm-make m)) *mop-uses* 0))
  *mop-cpu*)

(defun mop-run (m bytes regs steps &optional others (fresh others))
  "the state after BYTES and STEPS - 1 no-ops from REGS -> the registers and the pc, or nil when it stopped.
   OTHERS: arbitrary values in the other registers; FRESH: on a new state"
  (let ((cpu (mop-cpu m fresh)))
    (funcall (mopm-start m) cpu (mopm-code m))
    (when others (funcall (mopm-others m) cpu))
    (loop for s in (mopm-setters m) for v in regs do (funcall s cpu v))
    (dotimes (k steps)
      (funcall (mopm-step m) cpu)
      (unless (eql (funcall (mopm-exc m) cpu) 0) (setq *mop-cpu* nil) (return-from mop-run nil)))
    (values (mapcar (lambda (g) (logand (funcall g cpu) (1- (ash 1 (mopm-word m))))) (mopm-getters m))
            (funcall (mopm-pc m) cpu))))

(defun mop-mem-changes (m)
  "the addresses near A and C whose byte is not what was put there"
  (let ((out nil))
    (dolist (b (list (mopm-areg m) (mopm-creg m)) (nreverse out))
      (loop for i from 0 below 16
            unless (= (mop-byte (+ b i)) (gethash (+ b i) *mop-back*)) do (push (+ b i) out)))))

(defun mop-restore (as) (dolist (a as) (mop-put8 a (gethash a *mop-back*))))

;;; ---- what a run did --------------------------------------------------------------------------

(defun mop-name (m k) (nth k (mopm-names m)))

(defun mop-one (key) (list (list key)))

(defun mop-classify (m before after pc end again)
  "the operation that BEFORE -> AFTER (memory as it is now) may be, a list of (key . constant)"
  (let* ((w (mopm-word m)) (mask (1- (ash 1 w))) (d nil) (many nil) (wb (/ w 8))
         (writes nil))
    (loop for b in before for a in after for k from 0
          unless (= a b) do (if d (setq many t) (setq d k)))
    ;; memory is looked at only where no register changed: what an earlier run left there is put back first
    (when (and (null d) (= pc end) (mop-mem-changes m))
      (mop-restore (mop-mem-changes m))
      (funcall again)
      (setq writes (mop-mem-changes m)))
    (cond
      (many (mop-restore writes) nil)
      ((/= pc end)
       (mop-restore writes)
       (and (null d) (null writes)
            (let ((k (position-if (lambda (v) (= (logandc2 v 3) (logandc2 pc 3))) before))) (and k (list (list (list 'jr (mop-name m k))))))))
      (writes
       (prog1
           (and (null d)
                (loop for (base . bn) in (list (cons (mopm-areg m) 3) (cons (mopm-creg m) 4))
                      do (loop for v in before for k from 0
                               do (cond ((and (every (lambda (a) (<= base a (+ base wb -1))) writes)
                                              (> (length writes) (floor wb 2))
                                              (= (mop-mem m base wb) v))
                                         (return-from mop-classify
                                           (progn (mop-restore writes) (mop-one (list 'st (mop-name m k) (mop-name m bn))))))
                                        ((and (equal writes (list base)) (= (mop-byte base) (logand v 255)))
                                         (return-from mop-classify
                                           (progn (mop-restore writes) (mop-one (list 'stb (mop-name m k) (mop-name m bn)))))))))
                nil)
         (mop-restore writes)))
      ((null d) nil)
      (t
       (let ((x (nth d before)) (y (nth d after)) (dn (mop-name m d)))
         (loop for s in before for k from 0
               do (let ((sn (mop-name m k)))
                    (flet ((is (op v) (when (= y (logand v mask)) (return-from mop-classify (mop-one (list op dn sn))))))
                      (unless (= k d)
                        (is 'mov s) (is 'add (+ x s)) (is 'sub (- x s))
                        (when (and (= (logand y 255) (gethash (mopm-areg m) *mop-back*)) (= (ash y -8) (ash x -8)))
                          (return-from mop-classify (mop-one (list 'ldbm dn (mop-name m 3)))))
                        (is 'and (logand x s)) (is 'or (logior x s)) (is 'xor (logxor x s))
                        (is 'bic (logandc2 x s))))))
         (loop for (base . bn) in (list (cons (mopm-areg m) 3) (cons (mopm-creg m) 4))
               do (let ((b0 (gethash base *mop-back*)))
                    (cond ((= y (mop-mem m base wb)) (return-from mop-classify (mop-one (list 'ld dn (mop-name m bn)))))
                          ((and (= y b0) (> b0 7)) (return-from mop-classify (mop-one (list 'ldb dn (mop-name m bn)))))
                          ((and (> b0 127) (= y (logand mask (- b0 256))))
                           (return-from mop-classify (mop-one (list 'ldbs dn (mop-name m bn))))))))
         (let ((diff (logand mask (- y x))) (o (logxor y x)))
           (flet ((simple (v) (or (< v #x20000) (> v (- mask #x20000)))))
             ;; one sample does not tell a sum from an OR or a constant from a sum: each is tried
             ;; A is shifted left too: its constants are made of pieces where no instruction has a long one
             (append (and (< d 4)
                          (loop for k from 1 below w
                                when (= y (logand mask (ash x k))) collect (list (list 'shl dn k))
                                when (and (< d 3) (= y (ash x (- k)))) collect (list (list 'shr dn k))))
                     (and (simple y) (list (cons (list 'li dn) y)))
                     (and (simple diff) (list (cons (list 'addi dn) diff)))
                     (and (simple o) (= y (logior x o)) (list (cons (list 'ori dn) o)))
                     (and (simple o) (list (cons (list 'xori dn) o)))))))))))

(defun mop-expect (m key const before)
  "what KEY with constant CONST makes of BEFORE -> the registers after, the pc or nil, the store (address bytes value) or nil.
   Its memory operand is at the base register's value + CONST"
  (let* ((w (mopm-word m)) (mask (1- (ash 1 w))) (after (copy-list before)) (wb (/ w 8))
         (op (first key)) (di (position (second key) (mopm-names m))) (x (nth di before))
         (s (third key)) (sv (cond ((integerp s) s) (s (nth (position s (mopm-names m)) before)))))
    (flet ((d (v) (setf (nth di after) (logand v mask))))
      (ecase op
        (jr (return-from mop-expect (values after x nil)))
        (st (return-from mop-expect (values after nil (list (logand mask (+ sv const)) wb x))))
        (stb (return-from mop-expect (values after nil (list (logand mask (+ sv const)) 1 (logand x 255)))))
        (mov (d sv)) (add (d (+ x sv))) (sub (d (- x sv))) (and (d (logand x sv))) (or (d (logior x sv)))
        (xor (d (logxor x sv))) (bic (d (logandc2 x sv))) (shl (d (ash x sv))) (shr (d (ash x (- sv))))
        (ld (d (mop-mem m (logand mask (+ sv const)) wb)))
        (ldb (d (mop-byte (logand mask (+ sv const)))))
        (ldbm (d (logior (logandc2 x 255) (mop-byte (logand mask (+ sv const))))))
        (ldbs (let ((b (mop-byte (logand mask (+ sv const))))) (d (if (> b 127) (- b 256) b))))
        (li (d const)) ((addi subi) (d (+ x const))) (ori (d (logior x const))) (xori (d (logxor x const))))
      (values after nil nil))))

(defun mop-pages () (+ (hash-table-count *guest-memory*) (hash-table-count *guest-wide-memory*)))

(defun mop-holds (m key const bytes steps)
  "do BYTES do KEY, from fresh states?"
  (mop-forget-pages)
  (prog1 (mop-holds-1 m key const bytes steps)
    (setf (mopm-code m) #x4000)))

(defun mop-data-places (m regs)
  "the addresses that T0 T1 T2 of REGS name, where a store with a writeback (an ADD to all appearances) goes; from
   the 16 bytes' first: a semaphore's store aligns its address down (PA-RISC's LDCW)"
  (loop for v0 in regs for k below 3 for v = (logandc2 v0 15)
        append (loop for i below 24 collect (if *mop-wide* (+ v i) (logand #xFFFFFFFF (+ v i))))))

(defvar *mop-quick* nil "two samples are enough: a slot is being measured, and what comes of it is checked in full")

(defun mop-narrow (m regs)
  "the values REGS as addresses that A can hold"
  (dotimes (k (length regs)) (setf (nth k regs) (logand (nth k regs) (1- (ash 1 (mopm-abits m)))))))

(defun mop-holds-1 (m key const bytes steps)
  (let ((wb (/ (mopm-word m) 8)))
    (dotimes (n (cond (*mop-quick* 2) ((member (first key) '(shl shr)) 24) (t 12)) t)
      (let* ((before (mop-state m))
             (edge (case n (1 (1- (ash 1 (1- (mopm-word m))))) (2 (1- (ash 1 (mopm-word m)))) (3 (ash 1 (1- (mopm-word m))))
                     ;; the top bit clear in all three: a shift by W - 1 is not the constant 1
                     (4 (1- (ash 1 (1- (mopm-word m))))) (5 1))))
        (when edge (setf (nth 0 before) edge (nth 1 before) (if (= n 1) (nth 1 before) edge) (nth 2 before) edge))
        ;; 0 in the data registers that KEY does not name: a move on a condition (TriCore's CMOV asks D15) is none
        (when (= n 8)
          (dotimes (k 3) (unless (member (nth k (mopm-names m)) (rest key)) (setf (nth k before) 0))))
        ;; 0 in those that it does name, both and each: no other sample has it, and X < 1 (TriCore's LT) is X >> 31 but for 0
        (when (<= 9 n 11)
          (dolist (r (case n (9 (rest key)) (10 (list (second key))) (t (cddr key))))
            (let ((k (position r (mopm-names m)))) (when (and k (< k 3)) (setf (nth k before) 0)))))
        ;; the code too, by some bytes and by pages: a constant that is relative to it, or to its page, is none
        (setf (mopm-code m) (+ #x4000 (* 16 (mop-random 4)) (if (and (oddp n) (>= (mopm-word m) 32)) #x40000 0)))
        (mop-put-code m bytes)
        ;; A and C elsewhere each time: a constant that is an address by chance is none
        (setf (nth 3 before) (+ (mopm-areg m) (* 16 (mop-random 4))) (nth 4 before) (+ (mopm-creg m) (* 16 (mop-random 4))))
        (when (equal (subseq key 0 (min 2 (length key))) '(shl a)) (setf (nth 3 before) (mop-random (mopm-word m))))
        ;; past the largest number and past the least, whatever the registers: MIPS's ADD, SUB and ADDI trap there
        (when (and (member (first key) '(add sub addi)) (<= 6 n 7))
          (let ((top (ash 1 (1- (mopm-word m)))) (up (if (eq (first key) 'sub) (= n 7) (= n 6))))
            (setf (nth (position (second key) (mopm-names m)) before) (if (= n 6) (1- top) top))
            (when (third key) (setf (nth (position (third key) (mopm-names m)) before) (if up 1 (1- (* 2 top)))))))
        (when (eq (first key) 'jr)
          (setf (nth (position (second key) (mopm-names m)) before) (+ #x7000 (* 16 (mop-random 7)))))
        (when (and (mopm-abits m) (or (eq (first key) 'jr) (member (second key) '(a c)))) (mop-narrow m before))
        (mop-fill m)
        (when (member (first key) '(ld ldb ldbs ldbm st stb))
          (let ((ea (logand (1- (ash 1 (mopm-word m)))
                            (+ const (nth (position (third key) (mopm-names m)) before)))))
            (when (> ea #xFFFFF) (return nil))
            ;; on the code itself: the code goes elsewhere
            (when (< (- (mopm-code m) 64) ea (+ (mopm-code m) 128))
              (setf (mopm-code m) (+ (mopm-code m) #x200))
              (mop-put-code m bytes))
            (dotimes (i wb) (mop-poke (+ ea i) (mop-random 8)))))
        (multiple-value-bind (after pc store) (mop-expect m key const before)
          (let* ((places (append (mop-data-places m before) (mop-data-places m after))) (there nil))
          ;; not 0, or a semaphore that clears them is not seen (the machine's own places are below 10000h). In two of
          ;; the samples: each makes pages
          (when (<= 6 n 7) (dolist (a places) (when (and (>= a #x10000) (= (mop-byte a) 0)) (mop-put8 a (logior 1 (mop-random 8))))))
          (setq there (mapcar #'mop-byte places))
          (let ((pages (mop-pages))) (multiple-value-bind (got gpc) (mop-run m bytes before steps t (= n 0))
            (let ((ok (and got (equal got after)
                           ;; no access where another register points: the memory has no new page
                           (= pages (mop-pages))
                           (or store (equal there (mapcar #'mop-byte places)))
                           (= gpc (or pc (+ (mopm-code m) (length bytes) (* (1- steps) (length (mopm-nop m))))))
                           (if store
                               (= (if (= (second store) 1) (mop-byte (first store)) (mop-mem m (first store) wb)) (third store))
                               t)))
                  (stray nil))
              (dolist (a (mop-mem-changes m))
                (unless (and store (<= (first store) a (+ (first store) (second store) -1))) (setq stray t))
                (mop-restore (list a)))
              (when store (loop for i below wb do (mop-restore (list (+ (first store) i)))))
              (unless (and ok (not stray)) (return nil)))))))))))

;;; ---- slots -----------------------------------------------------------------------------------

(defun mop-flip (bytes bit) "BYTES with bit BIT (of byte BIT/8) flipped"
  (let ((k (floor bit 8)) (i -1))
    (mapcar (lambda (b) (if (= (incf i) k) (logxor b (ash 1 (mod bit 8))) b)) bytes)))

(defun mop-const (m key bytes steps &optional base)
  "the constant with which BYTES do KEY, or nil; nil too where one run shows that it is BASE, which a slot has no use for"
  (let* ((mask (1- (ash 1 (mopm-word m)))) (before (mop-state m)) (op (first key))
         (bi (and (third key) (position (third key) (mopm-names m))))
         (wb (/ (mopm-word m) 8)))
    (flet ((try (c) (and c (not (eql c base)) (mop-holds m key c bytes steps) c)))
      (mop-fill m) (mop-put-code m bytes)
      (case op
        ((li addi ori xori)
         (multiple-value-bind (got) (mop-run m bytes before steps)
           (mop-restore (mop-mem-changes m))
           (and got
                (let* ((d (position (second key) (mopm-names m))) (x (nth d before)) (y (nth d got)))
                  (try (ecase op (li y) (addi (logand mask (- y x))) (ori (and (= y (logior x (logxor x y))) (mop-or-const m bytes steps d before)))
                         (xori (logxor x y))))))))
        ((ld ldb ldbs ldbm st stb)
         ;; where it reaches: every displacement of a power of two has other bytes, so one run shows which it is
         (let* ((b (nth bi before)) (di (position (second key) (mopm-names m))) (x (nth di before))
                (cs (loop for k from -1 to 19
                          append (remove-if-not (lambda (c) (and (or (member op '(ldb ldbs ldbm stb)) (zerop (mod c wb))) (> (+ b c) 0)))
                                                (if (< k 0) (list 0) (list (ash 1 k) (- (ash 1 k))))))))
           (dolist (c cs) (dotimes (i wb) (mop-poke (+ b c i) (if (eq op 'stb) (logxor 255 (logand x 255)) (mop-random 8)))))
           (mop-put-code m bytes)
           (let* ((got (mop-run m bytes before steps)) (y (and got (nth di got)))
                  (hits (and got
                             (remove-if-not
                              (lambda (c)
                                (let ((ea (+ b c)))
                                  (ecase op
                                    (ld (= y (mop-mem m ea wb)))
                                    ((ldb ldbm) (= (logand y 255) (mop-byte ea)))
                                    (ldbs (= (logand y 255) (mop-byte ea)))
                                    (st (= x (mop-mem m ea wb)))
                                    (stb (/= (mop-byte ea) (gethash ea *mop-back*))))))
                              cs))))
             (dolist (c cs) (dotimes (i wb) (mop-restore (list (+ b c i)))))
             (dolist (c hits)
               (when (try c) (return-from mop-const (logand mask c)))))
           nil))))))

(defun mop-or-const (m bytes steps d before)
  "the bits an OR sets: from 0"
  (let ((b (copy-list before)))
    (setf (nth d b) 0)
    (nth d (mop-run m bytes b steps))))

(defun mop-sum (base weights bits mask) "the constant with the slot's BITS (a list of 0 and 1) flipped"
  (logand mask (+ base (loop for (nil . w) in weights for b in bits sum (if (= b 1) w 0)))))

(defun mop-settings (n more)
  "settings (lists of 0 and 1) to check a slot of N bits with: every one of a short slot, whose field may stand for 8
   where it is 0 (M68K's ADDQ), else the result of MORE, called with the count 0, 1, 2"
  (if (<= n 6)
      (loop for v below (ash 1 n) collect (loop for i below n collect (logand 1 (ash v (- i)))))
      (loop for k below 3 collect (funcall more k))))

(defun mop-slot (m key bytes steps base)
  "((bit . weight) ...) of the constant of KEY in BYTES; the weights of the bits as they are flipped from BYTES'"
  (let* ((*mop-quick* t) (mask (1- (ash 1 (mopm-word m)))) (half (ash 1 (1- (mopm-word m)))) (out nil))
    (dotimes (bit (* 8 (length bytes)))
      (let ((c (mop-const m key (mop-flip bytes bit) steps base)))
        (when (and c (/= c base))
          (let* ((d (logand mask (- c base))) (v (if (>= d half) (- d mask 1) d)))
            ;; a bit of a constant weighs a power of two; another turns the operation into one with another constant
            (when (= 0 (logand (abs v) (1- (abs v)))) (push (cons bit v) out))))))
    ;; the sum has to hold for any setting: drop what spoils it (a bit that is of the operation, not of the constant)
    (setq out (sort out #'< :key (lambda (x) (abs (cdr x)))))
    (let ((keep nil))
      (dolist (x out keep)
        (let ((try (append keep (list x))))
          (when (and (not (find (cdr x) keep :key #'cdr))
                     (dolist (bits (mop-settings (length try) (lambda (n) (loop for y in try collect (if (or (= n 0) (eq y x)) 1 (mop-random 1))))) t)
                       (let* ((b bytes)
                              (c (mop-sum base try bits mask)))
                         (loop for (bit . nil) in try for v in bits when (= v 1) do (setq b (mop-flip b bit)))
                         (unless (if (member (first key) '(ld ldb ldbs ldbm st stb))
                                     (or (< c #x4000) (> c (- mask #x4000)) (return t))
                                     t)
                           (return nil))
                         (unless (mop-holds m key c b steps) (return nil)))))
            (setq keep try)))))))

;;; ---- the search ------------------------------------------------------------------------------

(defun mop-word-bytes (m isa word)
  (let* ((info (find-isa isa)) (bits (isa-word-bits info)) (n (floor bits 8)))
    (if (mopm-units m)
        (funcall (mopm-units m) isa word)
        (loop for i below n collect (ldb (byte 8 (* 8 (if (member (isa-endian info) '(:big :be)) (- n 1 i) i))) word)))))

(defun mop-fields (m insn) (if (mopm-fields m) (funcall (mopm-fields m) insn) (insn-fields insn)))

(defun mop-field-values (m insn f)
  (let* ((name (first f)) (w (third f)) (fix (assoc (symbol-name name) (mopm-fix m) :test #'string=)))
    (declare (ignore insn))
    (cond (fix (if (listp (cdr fix)) (remove-if (lambda (v) (>= v (ash 1 w))) (cdr fix)) (list (cdr fix))))
          ((<= w 3) (loop for i below (ash 1 w) collect i))
          ((<= w (mopm-regw m)) (remove-if (lambda (v) (>= v (ash 1 w))) (remove-duplicates (append (mopm-numbers m) (list 0 (1- (ash 1 w)))))))
          (t (list 0 1 6)))))

(defun mop-better-p (new old)
  "is the encoding NEW (bytes settle base slot insn) better than OLD? The slot's reach first, then the length"
  (let ((rn (length (fourth new))) (ro (length (fourth old)))
        (ln (+ (length (first new)) (* 4 (second new)))) (lo (+ (length (first old)) (* 4 (second old)))))
    (or (> rn ro) (and (= rn ro) (< ln lo)))))

(defvar *mop-tries* nil "key and instruction -> encodings verified for it")
(defvar *mop-insn* nil "the instruction of the candidate")

(defun mop-keep (m key const bytes steps)
  (let* ((slotp (member (first key) '(ld ldb ldbs ldbm st stb li addi ori xori)))
         (old (cdr (assoc key *mop-found* :test #'equal)))
         (n (gethash (prin1-to-string (cons *mop-insn* key)) *mop-tries* 0)))
    ;; the count: 16 for one that holds (4 for a constant), 1 for one that does not. A constant has more: a load of
    ;; memory that is 0 is one too, and an instruction with many modes (M68K's MOVE) has many of those before its immediate
    (when (< n (if (eq (first key) 'li) 512 64))
      (when (or (and slotp
                     ;; a slot is dear to measure: not again for a longer encoding where a good one is known
                     (not (and old (>= (length (fourth old)) (if (eq (first key) 'li) (mopm-word m) 12))
                               (>= (+ (length bytes) (* 4 (1- steps))) (+ (length (first old)) (* 4 (second old)))))))
                (null old) (< (+ (length bytes) (* 4 (1- steps))) (+ (length (first old)) (* 4 (second old)))))
        (setf (gethash (prin1-to-string (cons *mop-insn* key)) *mop-tries*) (1+ n))
        (when (mop-holds m key const bytes steps)
          (setf (gethash (prin1-to-string (cons *mop-insn* key)) *mop-tries*) (+ n (if (eq (first key) 'li) 4 16)))
          (let* ((new (list bytes (1- steps) const (and slotp (mop-slot m key bytes steps const)) *mop-insn*))
                 (w (mapcar (lambda (x) (abs (cdr x))) (fourth new))))
            ;; a load of a constant's high part (LUI) is another operation than one of its low part
            (when (and (eq (first key) 'li) w (>= (reduce #'min w) 256))
              (setq key (list 'lih (second key)) old (cdr (assoc key *mop-found* :test #'equal))))
            ;; and an addition that goes only down (Am29000's SUB with 8 bits) than one that goes up
            (when (and (eq (first key) 'addi) w
                       (<= (+ (sext (mopm-word m) const) (loop for x in (fourth new) when (> (cdr x) 0) sum (cdr x))) 0))
              (setq key (list 'subi (second key)) old (cdr (assoc key *mop-found* :test #'equal))))
            ;; checked as a table's entry is, twice, before a better one goes for it
            (when (and (or (null old) (mop-better-p new old))
                       (mop-entry-holds m (cons key new)) (mop-entry-holds m (cons key new)))
              (setq *mop-found* (cons (cons key new) (remove key *mop-found* :key #'car :test #'equal))))))))))

(defun mop-try (m bytes)
  "one candidate, from one state, and where A holds less than a word, from one of addresses"
  (or (mop-try-1 m bytes nil) (and (mopm-abits m) (mop-try-1 m bytes t))))

(defun mop-try-1 (m bytes narrow)
  "one candidate, from one state. The bytes it took: the pc's advance"
  (mop-forget-pages)
  (mop-put-code m bytes)
  (let ((before (mop-state m)) (nl (length (mopm-nop m))))
    ;; the low bits 0, so that a small constant shows and an address is one
    (dotimes (k 3) (setf (nth k before) (logandc2 (nth k before) 7)))
    ;; a store of the byte that is there already does not show
    (dotimes (k (length before))
      (unless (<= 3 k 4)
        (dotimes (n 2)
          (when (member (logand (nth k before) 255) (list (mop-byte (mopm-areg m)) (mop-byte (mopm-creg m))))
            (setf (nth k before) (logxor (nth k before) (ash 8 n)))))))
    (when narrow (mop-narrow m before))
    (loop for steps from 1 to (1+ (mopm-settle m))
          do (multiple-value-bind (after pc) (mop-run m bytes before steps)
               (unless after (return nil))
               (let* ((len (- pc (mopm-code m) (* (1- steps) nl)))
                      (end (if (<= 1 len (length bytes)) pc -1))
                      ;; filled up with no-ops to the ISA's alignment (M32R's pairs)
                      (c (if (and (/= end -1) (/= 0 (mod (+ len (* (1- steps) nl)) (mopm-align m))))
                             nil
                             (mop-classify m before after pc end (lambda () (mop-run m bytes before steps))))))
                 (when c
                   (let ((b (if (= end -1) bytes (subseq bytes 0 len))))
                     (dolist (x c) (mop-keep m (car x) (or (cdr x) 0) b steps))
                     (return t))))))))

(defun mop-wanted-p (m i)
  (let ((n (string (insn-name i))))
    (and (or (null (mopm-only m)) (member n (mopm-only m) :test #'string-equal))
         (not (member n (mopm-without m) :test #'string-equal)))))

(defun mop-tails (m)
  (let ((out (list nil)))
    (dolist (set (reverse (mopm-tail m)) out)
      (setq out (loop for b in set append (mapcar (lambda (x) (cons b x)) out))))))

(defun mop-active-p (m isa i vals tails)
  "does instruction I do anything to a register, memory or the pc in 160 random settings? Most do not: other files'.
   A field is 0 a third of the time: a store shows only where all parts of its displacement are"
  (dotimes (n 160 nil)
    (let ((word (insn-match i)))
      (loop for v in vals for f in (mop-fields m i)
            do (unless (and (member 0 v) (= 0 (mod (mop-random 16) 3)))
                 (setq word (logior word (ash (nth (mod (mop-random 16) (length v)) v) (second f))))))
      (let ((bytes (append (mop-word-bytes m isa word) (nth (mod (mop-random 16) (length tails)) tails)
                           (make-list (mopm-pad m) :initial-element 0))) (before (mop-state m)))
        (mop-put-code m bytes)
        (multiple-value-bind (after pc) (mop-run m bytes before (1+ (mopm-settle m)))
          (when (and after (or (not (equal before after)) (not (<= 0 (- pc (mopm-code m)) 16)) (mop-mem-changes m)))
            (mop-restore (mop-mem-changes m))
            (return t)))))))

(defun mop-forget-pages ()
  "drop the reference memory's pages that stray stores made (mem.lisp keeps each for good): all but the first 16, where
   the code, A and C are"
  (dolist (h (list *guest-memory* *guest-wide-memory*))
    (when (> (hash-table-count h) 2048)
      (let ((old nil))
        (maphash (lambda (k v) (declare (ignore v)) (when (> k 15) (push k old))) h)
        (dolist (k old) (remhash k h))))))

(defconstant +mop-most+ 5000 "the settings of one instruction that are tried: the four 3-bit fields of M68K's MOVE are 4096")

(defun mop-search-insn (m isa i tails &optional known)
  "every setting of I's fields; -> how many. KNOWN: I does something, no need to see first"
  (setq *mop-insn* (insn-name i))
  (let* ((n 0) (fs (mop-fields m i)) (vals (mapcar (lambda (f) (mop-field-values m i f)) fs)) (all (copy-list vals)))
    ;; too many settings: the widest field that has several keeps 0 (a part of a displacement), or its first
    (loop while (> (* (length tails) (reduce #'* (mapcar #'length vals) :initial-value 1)) +mop-most+)
          do (let ((p nil))
               (loop for f in fs for v in vals for k from 0
                     when (and (> (length v) 1) (or (null p) (> (third f) (third (nth p fs))))) do (setq p k))
               (setf (nth p vals) (list (if (member 0 (nth p vals)) 0 (first (nth p vals)))))))
    (labels ((walk (fs vals word)
               (if fs
                   (dolist (v (first vals))
                     (walk (rest fs) (rest vals) (logior word (ash v (second (first fs))))))
                   (unless (some (lambda (x) (= (logand word (car x)) (cdr x))) (insn-excludes i))
                     (let ((b (mop-word-bytes m isa word)))
                       (dolist (tl tails) (incf n) (mop-try m (append b tl (make-list (mopm-pad m) :initial-element 0)))))))))
      (when (or known (mop-active-p m isa i vals tails))
        (walk fs vals (insn-match i))
        ;; the field that kept 0 may have been a register: those again with every register, the others at 0
        (unless (equal vals all)
          (let ((regs (loop for f in fs for v in all
                            collect (if (and (> (length v) 1) (not (<= 4 (third f) (mopm-regw m)))) (list (if (member 0 v) 0 (first v))) v))))
            (when (<= (* (length tails) (reduce #'* (mapcar #'length regs) :initial-value 1)) +mop-most+)
              (walk fs regs (insn-match i)))))))
    n))

(defun mop-search (m)
  (let ((tails (mop-tails m)) (n 0) (all (mopm-numbers m)))
    (mop-fill m)
    (setf (mopm-numbers m) (subseq all 0 (mopm-main m)))
    (dolist (isa (mopm-isas m))
      (dolist (i (isa-insn-list isa))
        (when (mop-wanted-p m i)
          (incf n (mop-search-insn m isa i tails)))))
    ;; the other registers are only loaded and stored: by the instructions that do it with T0; and moved to an A that no
    ;; word is loaded in
    (when (nthcdr (mopm-main m) all)
      (setf (mopm-numbers m) (list* (nth 3 all) (nth 4 all) (nthcdr (mopm-main m) all)))
      (dolist (key (append '((ld t0 c) (st t0 c)) (and (mopm-abits m) '((mov a t0)))))
        (let ((x (cdr (assoc key *mop-found* :test #'equal))))
          (when x
            (dolist (isa (mopm-isas m))
              (dolist (i (isa-insn-list isa))
                (when (eq (insn-name i) (fifth x)) (incf n (mop-search-insn m isa i tails t)))))))))
    (setf (mopm-numbers m) all)
    n))

(defun mop-shifts (m)
  "every constant of a shift: each bit of a shift found flipped, until nothing new comes"
  (let ((todo (remove-if-not (lambda (x) (member (caar x) '(shl shr))) *mop-found*)) (seen nil))
    (loop while todo
          do (let ((x (pop todo)))
               (push (first x) seen)
               (setq *mop-insn* (sixth x))
               (dotimes (bit (* 8 (length (second x))))
                 (let ((b (mop-flip (second x) bit)))
                   (mop-put-code m b)
                   (let* ((before (mop-state m)) (after (mop-run m b before (1+ (third x)))))
                     (when after
                       (dolist (c (mop-classify m before after 0 0 (lambda () nil)))
                         (when (and c (member (caar c) '(shl shr)) (not (assoc (car c) *mop-found* :test #'equal)))
                           (mop-keep m (car c) 0 b (1+ (third x)))
                           (let ((y (assoc (car c) *mop-found* :test #'equal)))
                             (when y (push y todo))))))))))))) 

(defun mop-coupled-try (m isa i regs free d k)
  "I with register D in the fields REGS, and every one of FREE over what a shift by K can want of it; -> did one shift by K?"
  (let* ((w (mopm-word m)) (vals (list 0 (1- w) k (- w k) (- w 1 k))) (hit nil)
         (keys (list (list 'shl (nth d (mopm-names m)) k) (list 'shr (nth d (mopm-names m)) k))) (base (insn-match i)))
    ;; an amount of 6 bits may lie in two fields, the low 5 and a 1, or with its top bit last (PowerPC's MD form)
    (setq vals (remove-duplicates
                (append vals (when (= w 64)
                               (cons 1 (loop for v in vals append (list (logand v 31) (logior (ash (logand v 31) 1) (ash v -5)))))))))
    (dolist (f (mop-fields m i))
      (let ((fix (assoc (symbol-name (first f)) (mopm-fix m) :test #'string=)))
        (when (and fix (integerp (cdr fix))) (setq base (logior base (ash (cdr fix) (second f)))))))
    (dolist (f regs) (setq base (logior base (ash (nth d (mopm-numbers m)) (second f)))))
    (labels ((walk (left word)
               (if left
                   (dolist (v vals)
                     (when (< v (ash 1 (third (first left)))) (walk (rest left) (logior word (ash v (second (first left)))))))
                   (let* ((bytes (mop-word-bytes m isa word)) (before (mop-state m)))
                     (mop-put-code m bytes)
                     (multiple-value-bind (after pc) (mop-run m bytes before (1+ (mopm-settle m)))
                       (when after
                         (dolist (c (mop-classify m before after pc pc (lambda () nil)))
                           (when (member (car c) keys :test #'equal)
                             (setq hit t)
                             (unless (assoc (car c) *mop-found* :test #'equal) (mop-keep m (car c) 0 bytes 1))))))))))
      (walk free base))
    hit))

(defun mop-coupled-shifts (m)
  "the shifts of the instructions whose fields go together: a rotation and the ends of its mask. Too many settings to
   try all: which two fields are the registers is found with the shifts by 5 of T0, and then the others are tried"
  (let ((w (mopm-word m)))
    (dolist (isa (mopm-isas m))
      (dolist (i (isa-insn-list isa))
        (let ((fs (remove-if-not (lambda (f) (and (<= 3 (third f) 8) (not (assoc (symbol-name (first f)) (mopm-fix m) :test #'string=))))
                                 (mop-fields m i)))
              (bits (remove-if-not (lambda (f)
                                     (and (= w 64) (= (third f) 1)
                                          (not (assoc (symbol-name (first f)) (mopm-fix m) :test #'string=))))
                                   (mop-fields m i))))
          (when (and (<= 4 (length fs) 5) (mop-wanted-p m i))
            (setq *mop-insn* (insn-name i))
            (loop for (a . more) on fs
                  do (dolist (b more)
                       (let* ((regs (list a b)) (free (append (remove a (remove b fs)) bits)))
                         (when (mop-coupled-try m isa i regs free 0 5)
                           (dotimes (d 3)
                             (loop for k from 1 below w do (mop-coupled-try m isa i regs free d k)))))))))))))

(defun mop-table (name)
  "the DEFMOPS that is loaded for NAME, or nil"
  (let ((v (find-symbol "*MOPS*" :core))) (and v (boundp v) (gethash name (symbol-value v)))))

(defun mop-report (m)
  "the operations found, as mopcomp.lisp's DEFMOPS"
  (let ((all (sort (copy-list *mop-found*) #'string< :key (lambda (x) (prin1-to-string (car x))))) (*package* (find-package :core)))
    (format t "~&(in-package :core)~%(defmops ~S ~D ~(~S~) ~(~S~)" (mopm-name m) (mopm-word m) (mopm-order m) (mopm-nop m))
    (dolist (x all) (format t "~% ~(~S~)" (append (butlast x) (list (string (car (last x)))))))
    (format t ")~%")
    all))

(defun mop-entry-holds (m x)
  "does the entry X of a table do what it says, with its constant as found and with settings of its slot?"
  (destructuring-bind (key bytes settle base slot insn) x
    (declare (ignore insn))
    (let ((key (if (eq (first key) 'lih) (list 'li (second key)) key)) (mask (1- (ash 1 (mopm-word m)))))
      (flet ((near (c) (or (not (member (first key) '(ld ldb ldbs ldbm st stb))) (< c #x4000) (> c (- mask #x4000)))))
        (and (mop-holds m key base bytes (1+ settle))
             (or (null slot)
                 (dolist (bits (mop-settings (length slot) (lambda (n) (if (= n 0) (loop for nil in slot collect 1) (loop for nil in slot collect (mop-random 1))))) t)
                   (let* ((c (mop-sum base slot bits mask)) (b bytes))
                     (loop for (bit . nil) in slot for v in bits when (= v 1) do (setq b (mop-flip b bit)))
                     (when (and (near c) (not (mop-holds m key c b (1+ settle)))) (return nil))))))))))

(defun mop-check (m table)
  "every entry of TABLE, a DEFMOPS' (word order nop . entries), run again; an error names those that do not hold"
  (mop-fill m)
  (let ((bad nil))
    (unless (and (eql (first table) (mopm-word m)) (eq (second table) (mopm-order m)) (equal (third table) (mopm-nop m)))
      (error "~A: the table's word, order or no-op is not the declaration's" (mopm-name m)))
    (dolist (x (cdddr table)) (mop-forget-pages) (unless (mop-entry-holds m x) (push (list (first x) (sixth x)) bad)))
    (format t "~A: ~D operations, ~D wrong~%" (mopm-name m) (length (cdddr table)) (length bad))
    (when bad (error "~A: operations that do not hold: ~S" (mopm-name m) (nreverse bad)))))

(defun mop-missing (m)
  "print the operations that the translation takes and were not found"
  (declare (ignorable m))
  (flet ((need (&rest key) (let ((x (cdr (assoc key *mop-found* :test #'equal))))
                             (if (null x) (format t "; no ~S~%" key)
                                 (when (member (first key) '(li addi ori ld st ldb stb))
                                   (format t "; ~S +~D ~S~%" key (third x) (mapcar #'cdr (fourth x))))))))
    (dolist (op '(add sub and or xor mov))
      (dolist (d '(t0 t1 t2)) (dolist (s '(t0 t1 t2)) (unless (eq d s) (need op d s)))))
    (dolist (r '(t0 t1 t2)) (need 'ld r 'c) (need 'st r 'c) (need 'ld r 'a) (need 'st r 'a) (need 'mov 'a r)
      (need 'li r) (need 'addi r) (need 'ori r) (need 'ldb r 'a) (need 'stb r 'a) (need 'jr r))
    (when (= (mopm-main m) 6) (need 'mov 'v 't0) (need 'jr 'v))
    (need 'ld 'a 'c) (need 'li 'c) (need 'addi 'a) (need 'mov 'a 'c)
    (loop for (k) in *mop-found* when (member (first k) '(shl shr)) collect (third k) into x
          finally (format t "; shifts ~S~%" (sort (remove-duplicates x) #'<)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun mop-code-mask (f)
    "the bits of flags register F that are condition codes"
    (if (eq (rf-codes f) t)
        (1- (ash 1 (rf-width f)))
        (let ((mask 0))
          (dolist (c (rf-codes f) mask)
            (let ((x (find c (rf-fields f) :key #'first :test #'string-equal)))
              (setq mask (logior mask (ash (1- (ash 1 (third x))) (second x))))))))))

(defvar *mop-declare-only* nil "MOP-SOLVE leaves its machine in *MOPM* and does no more (tests/xcc/mop/own.lisp)")
(defmacro mop-solve (name &key isas make step word order file data addr pc (via nil) (more nil) init (settle 0) nop fix tail units only without fields abits exc stop start keep wide (regw 7) (align 1) (pad 0))
  "find NAME's operations and print them. DATA: the places of T0 T1 T2, ADDR: of A and C, VIA: a list
   of V, the one that a jump takes where it takes none of these (PowerPC's CTR), MORE: of others that a
   system call takes, each (place number), PLACE a form on CPU,
   or a number in the array FILE; STOP: the place that is not 0 in a machine that halted; INIT forms put CPU in its mode;
   PC: where the next step runs, if the state's program counter does not say so;
   WITHOUT: names of instructions that hold only by what a program may not count on;
   FIELDS: a function, an instruction -> ((name position width) ...), for an ISA whose operands are not in its patterns;
   ABITS: A and C are registers for addresses, of these bits: what is put there is no larger"
  (let* ((state (isa-state (find-isa (first isas)))) (c (find-control state))
         (regs (mapcar (lambda (r) (if (integerp r) `((aref ,file ,r) ,r) r)) (append data addr via more)))
         (names (append '(t0 t1 t2 a c) (and via '(v)) (loop for r in more for k from 0 collect (intern (format nil "X~D" k) :core))))
         (cpu (intern "CPU" (symbol-package state)))
         (n (getf c :insn-bytes)))
    `(with-isa (,(first isas))
       (let ((m (make-mopm :name ,name :word ,word :order ,order :isas ',isas :names ',names :numbers ',(mapcar #'second regs)
                 :getters (list ,@(mapcar (lambda (r) `(lambda (,cpu) ,(first r))) regs))
                 :setters (list ,@(mapcar (lambda (r) `(lambda (,cpu v) (setf ,(first r) v))) regs))
                 :others (lambda (,cpu)
                           (declare (ignorable ,cpu))
                           ,@(loop for f in (find-regs state nil)
                                   when (and (eq (rf-role f) :gpr) (rf-count f) (integerp (rf-width f)) (rf-slot f))
                                     collect `(dotimes (i ,(rf-count f))
                                                (unless (member i '(,(rf-zero f) ,@keep))
                                                  (setf (aref (,(rf-slot f) ,cpu) i) (mop-random ,(min word (rf-width f)))))))
                           ;; the condition codes too: an operation that reads one (an add with carry) is none of these
                           ,@(loop for f in (find-regs state nil)
                                   when (and (eq (rf-role f) :flags) (rf-slot f) (null (rf-count f)) (integerp (rf-width f)) (rf-codes f))
                                     collect (let ((mask (mop-code-mask f)))
                                               `(setf (,(rf-slot f) ,cpu)
                                                      (logior (logandc2 (,(rf-slot f) ,cpu) ,mask) (logand (mop-random ,(rf-width f)) ,mask))))))
                 :make (lambda () (let ((,cpu (,make))) ,@init ,cpu))
                 :step (lambda (,cpu) (,step ,cpu))
                 :pc (lambda (,cpu) ,(or pc (getf c :pc)))
                 :start ,(or start
                             `(lambda (,cpu a) (setf ,(getf c :pc) a ,(getf c :npc) ,(if (integerp n) `(+ a ,n) 'a)
                                                 ,@(when (getf c :nnpc) `(,(getf c :nnpc) (+ a ,(* 2 n))))
                                                 ,@(when (getf c :taken) `(,(getf c :taken) 0)))))
                 :exc (lambda (,cpu) (if (and (eql ,(or exc (exct-place (find-exceptions state))) 0) (eql ,(or stop 0) 0)) 0 1))
                 :regw ,regw :main ,(if via 6 5) :align ,align :pad ,pad :settle ,settle :nop ',nop :fix ',fix :tail ',tail :units ,units :only ',only :without ',without :fields ,fields :abits ,abits)))
         (setq *mopm* m *mop-wide* ,wide *mop-found* nil *mop-tries* (make-hash-table :test 'equal))
         (cond (*mop-declare-only*)
               ((mop-table ,name) (mop-check m (mop-table ,name)))
               (t (format t ";;;; ~A.lisp - what MOP-SOLVE found for ~A (src/rec/mopsolv.lisp): generated, not edited.~%" ,name ,name)
                  (format t ";;;; SPDX-License-Identifier: GPL-3.0-or-later~%")
                  (let ((n (mop-search m)))
                    (mop-shifts m)
                    (mop-coupled-shifts m)
                    (format t "~&; ~D candidates, ~D operations~%" n (length *mop-found*)))
                  ;; once more with other samples: what held by chance goes
                  (setq *mop-found* (remove-if-not (lambda (x) (mop-entry-holds m x)) *mop-found*))
                  (mop-missing m)
                  (mop-report m)))))))
