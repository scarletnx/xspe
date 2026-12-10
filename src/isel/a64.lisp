;;;; a64.lisp - the A64 host layer: src/isa/a64's forms as tiles, each body its own semantics (GUEST-WRITES), for every guest.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The tiles are made as ir3.lisp makes the Adreno's: a list of forms (*A64-TILE-SPECS*), each an encoding of
;;;; src/isa/a64 with some of its fields fixed and some taken as the tile's immediates; the body is what the
;;;; form writes to Rd, read from the instruction's own canonical body by symbolic execution (guest.lisp's
;;;; GUEST-WRITES, the one the pairs read their guests with), its register reads Rn, Rm and Ra the tile's
;;;; sources S0, S1 and S2. No semantics is written twice: a form's tile is what isa/a64 says it does.
;;;;
;;;; A register is 64 bits, of the kind :i64 (tile.lisp: "a GPR"); a 32-bit form reads its registers' low halves
;;;; and writes its result zero-extended, as its body says. The register fields are given distinct values below
;;;; 31 by the base assumptions (GUEST-ASSUMPTIONS), so no tile reads the zero register or the SP: the emitter never
;;;; places a value in X31.
;;;;
;;;; The hot paths first (DraVee, 09/12): the integer forms a PPU's logic runs most (add, subtract, logic, shifts by
;;;; a register and by an immediate through UBFM and SBFM, EXTR's rotates, multiplies and divides, CLZ, byte
;;;; reversals, moves of immediates); the flags (NZCV, CSEL), memory and NEON come after (notas: PLANO.md).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(a64-tiles a64-tile-of a64-tile-emit *a64-tile-specs*))

  ;; (op name fixed imms &key cost): OP the tile's form, NAME its encoding in src/isa/a64, FIXED ((field . value) ...)
  ;; the fields it sets, IMMS the fields that are the tile's immediate operands, in order after the sources
  (defparameter *a64-tile-specs*
    (append
     (loop for (op name) in '(("add" add-addsub-shift) ("sub" sub-addsub-shift))
           append (loop for w in '(64 32)
                        collect (list (format nil "~A.~A" op (if (= w 64) "x" "w"))
                                      (intern (format nil "~:@(~A-~D~)" name w) :isa.a64)
                                      '((shift . 0) (imm6 . 0)) nil)))
     ;; BIC, ORN and EON are encodings of their own (their N fixed in them), each its second operand inverted
     (loop for (op name) in '(("and" and-log-shift) ("orr" orr-log-shift) ("eor" eor-log-shift)
                              ("bic" bic-log-shift) ("orn" orn-log-shift) ("eon" eon))
           append (loop for w in '(64 32)
                        collect (list (format nil "~A.~A" op (if (= w 64) "x" "w"))
                                      (intern (format nil "~:@(~A-~D~)" name w) :isa.a64)
                                      '((shift . 0) (imm6 . 0)) nil)))
     (loop for (op name) in '(("lslv" lslv) ("lsrv" lsrv) ("asrv" asrv) ("rorv" rorv) ("udiv" udiv) ("sdiv" sdiv)
                              ("clz" clz-int))
           append (loop for w in '(64 32)
                        collect (list (format nil "~A.~A" op (if (= w 64) "x" "w"))
                                      (intern (format nil "~:@(~A-~D~)" name w) :isa.a64) nil nil)))
     (loop for w in '(64 32)
           for s = (if (= w 64) "x" "w")
           append (list* (list (format nil "mul.~A" s) (intern (format nil "MADD-~D" w) :isa.a64) '((ra . 31)) nil)
                        (list (format nil "madd.~A" s) (intern (format nil "MADD-~D" w) :isa.a64) nil nil)
                        (list (format nil "msub.~A" s) (intern (format nil "MSUB-~D" w) :isa.a64) nil nil)
                        (list (format nil "add.~A.imm" s) (intern (format nil "ADD-ADDSUB-IMM-~D" w) :isa.a64) '((sh . 0)) '(imm12))
                        (list (format nil "sub.~A.imm" s) (intern (format nil "SUB-ADDSUB-IMM-~D" w) :isa.a64) '((sh . 0)) '(imm12))
                        ;; the moves of a halfword by its place, each a tile (a 32-bit form's hw past 1 is not
                        ;; an encoding); MOVK keeps the other halfwords, so Rd is read too: the first source, tied
                        ;; to the result
                        (loop for hw below (if (= w 64) 4 2)
                              collect (list (format nil "movz.~A.~D" s (* 16 hw)) (intern (format nil "MOVZ-~D" w) :isa.a64)
                                            `((hw . ,hw)) '(imm16))
                              collect (list (format nil "movk.~A.~D" s (* 16 hw)) (intern (format nil "MOVK-~D" w) :isa.a64)
                                            `((hw . ,hw)) '(imm16) :tied t)
                              collect (list (format nil "movn.~A.~D" s (* 16 hw)) (intern (format nil "MOVN-~D" w) :isa.a64)
                                            `((hw . ,hw)) '(imm16)))))
     ;; UBFM, SBFM and EXTR by their aliases' values, each a tile of its own (their bodies with free immr and imms are
     ;; DecodeBitMasks whole, which no cover matches): LSL, LSR and ASR by n, ROR by n (EXTR of one register), the
     ;; sign and zero extensions
     (loop for w in '(64 32)
           for s = (if (= w 64) "x" "w")
           for nb = (if (= w 64) 1 0)
           append (loop for n from 1 below w
                        collect (list (format nil "lsl.~A.~D" s n) (intern (format nil "UBFM-~D" w) :isa.a64)
                                      `((n . ,nb) (immr . ,(mod (- n) w)) (imms . ,(- w 1 n))) nil)
                        collect (list (format nil "lsr.~A.~D" s n) (intern (format nil "UBFM-~D" w) :isa.a64)
                                      `((n . ,nb) (immr . ,n) (imms . ,(- w 1))) nil)
                        collect (list (format nil "asr.~A.~D" s n) (intern (format nil "SBFM-~D" w) :isa.a64)
                                      `((n . ,nb) (immr . ,n) (imms . ,(- w 1))) nil)
                        collect (list (format nil "ror.~A.~D" s n) (intern (format nil "EXTR-~D" w) :isa.a64)
                                      `((n . ,nb) (imms . ,n)) nil :same '(rn rm))))
     ;; the rotates by an immediate: EXTR of one register by lsb is ROR by lsb, and by (w - k) mod w ROL by k
     (loop for w in '(64 32)
           for s = (if (= w 64) "x" "w")
           for wb = (if (= w 64) 6 5)
           collect (list (format nil "ror.~A.imm" s) (intern (format nil "EXTR-~D" w) :isa.a64)
                         `((n . ,(if (= w 64) 1 0))) '(imms) :same '(rn rm) :widths `((imms . ,wb)))
           collect (list (format nil "rol.~A.imm" s) (intern (format nil "EXTR-~D" w) :isa.a64)
                         `((n . ,(if (= w 64) 1 0))) '(k) :same '(rn rm) :widths `((k . ,wb))
                         :exprs `((imms . (mod (- ,w k) ,w)))))
     (loop for (op name w imms) in '(("sxtb.x" sbfm-64 64 7) ("sxth.x" sbfm-64 64 15) ("sxtw.x" sbfm-64 64 31)
                                     ("sxtb.w" sbfm-32 32 7) ("sxth.w" sbfm-32 32 15)
                                     ("uxtb.w" ubfm-32 32 7) ("uxth.w" ubfm-32 32 15))
           collect (list op (intern (symbol-name name) :isa.a64) `((n . ,(if (= w 64) 1 0)) (immr . 0) (imms . ,imms)) nil))
     '(("umulh" isa.a64::umulh nil nil) ("smulh" isa.a64::smulh nil nil)
       ;; REV's encodings leave bit 10 (opc's low bit) to the semantics: REV of 64 bits has it 1, of 32 bits 0
       ("rev.x" isa.a64::rev-64 nil nil :bits ((10 . 1))) ("rev.w" isa.a64::rev-32 nil nil :bits ((10 . 0)))
       ("rev32.x" isa.a64::rev32-int nil nil)
       ("rev16.w" isa.a64::rev16-int-32 nil nil) ("rev16.x" isa.a64::rev16-int-64 nil nil)))
    "the A64 forms offered as tiles (the hot integer ones first)")

  (defparameter *a64-source-fields* '(isa.a64::rn isa.a64::rm isa.a64::ra)
    "the register fields a form reads, in the order of the tile's sources")

  (defun a64-sym-tree (e)
    "E with its symbols in isa.a64 but the core vocabulary's and CL's (a field expression of a spec)"
    (cond ((consp e) (cons (car e) (mapcar #'a64-sym-tree (cdr e))))
          ((and e (symbolp e) (not (keywordp e))) (intern (symbol-name e) :isa.a64))
          (t e)))

  (defun a64-field-width (insn field)
    (let ((f (find field (insn-fields insn) :key #'first)))
      (unless f (error "a64.lisp: ~S has no field ~S" (insn-name insn) field))
      (third f)))

  (defvar *a64-param-widths* nil "((param . bits) ...): the tile's immediates A64-FOLD knows the width of")

  (defvar *a64-fixed-bits* nil
    "(mask . match) of the encoding A64-FOLD works on: a bit of the word INSN that the encoding fixes is known")

  (defun a64-fold (x)
    "X with every part that reads no source or immediate computed (a fixed field's DecodeBitMasks, a shift's
     amount, a fixed bit of the word), and an IF whose test is then known replaced by its branch"
    (cond ((atom x) x)
          ((eq (car x) 'quote) x)
          ((and *a64-fixed-bits* (eq (car x) 'bit-at) (symbolp (second x)) (string= (symbol-name (second x)) "INSN")
                (integerp (third x)) (logbitp (third x) (car *a64-fixed-bits*)))
           (if (logbitp (third x) (cdr *a64-fixed-bits*)) 1 0))
          ;; a bit past an immediate's width (*A64-PARAM-WIDTHS*), or past the modulus of a MOD by a power of 2
          ((and (eq (car x) 'bit-at) (integerp (third x))
                (let ((v (second x)))
                  (or (and (symbolp v) (let ((b (cdr (assoc v *a64-param-widths*)))) (and b (>= (third x) b))))
                      (and (consp v) (eq (car v) 'mod) (integerp (third v)) (= (logcount (third v)) 1)
                           (>= (third x) (1- (integer-length (third v))))))))
           0)
          ((eq (car x) 'if)
           (let ((test (a64-fold (second x))))
             (cond ((or (eq test t) (integerp test)) (a64-fold (third x)))
                   ((null test) (a64-fold (fourth x)))
                   (t (list 'if test (a64-fold (third x)) (a64-fold (fourth x)))))))
          (t (let ((y (cons (car x) (mapcar #'a64-fold (cdr x)))))
               (if (and (not (free-symbols-p y)) (plain-calls-p y))
                   (let ((v (eval y))) (if (or (integerp v) (eq v t) (null v)) v y))
                   y)))))

  ;; ---- the bodies in the shape the guests' semantics have ------------------------------------------------------
  ;; A form's body is what its encoding's semantics computes, and an alias's encoding computes it in the general
  ;; form's way: LSL #n is UBFM's rotate and mask, SXTW SBFM's mask and sign fill. The cover matches shapes (with
  ;; its rewrites), so these are put in the shapes a guest's semantics uses by exact identities of w-bit values,
  ;; each a rule below; A64-CHECK-TILES tests every normalized body against its raw one on sample values.

  (defun a64-ones (w) (1- (ash 1 w)))

  (defun a64-clean (x)
    "X after one pass of the identities, bottom up"
    (if (or (atom x) (eq (car x) 'quote))
        x
        (let ((x (cons (car x) (mapcar #'a64-clean (cdr x)))))
          (case (car x)
            ;; x << 0 = x
            (ash (if (eql (third x) 0) (second x) x))
            ;; b + ~a + 1 = b - a modulo 2^w (the cover's COMPLEMENT-SECOND-ADD-IS-SUB, tile.lisp): A64's
            ;; AddWithCarry spells SUB so, and the x86-64 tiles and the cover's normal form have (- b a)
            (wrap
             (let ((w (second x)) (e (third x)))
               (or (and (integerp w) (consp e) (eq (car e) '+) (= (length e) 4) (eql (fourth e) 1)
                        (let ((c (third e)))
                          (when (and (consp c) (eq (car c) 'wrap) (integerp (second c)) (>= (second c) w))
                            (setq c (third c)))
                          (and (consp c) (eq (car c) 'lognot) `(wrap ,w (- ,(second e) ,(second c))))))
                   x)))
            ;; EXTR's rotate: (x >> n) | (x's low n bits << (w - n)) is (rotr w x n), and EXTR's n = 0 case
            ;; (Rm whole) is its value too
            (if
             (let ((c (second x)) (a (third x)) (b (fourth x)))
               (or (and (consp c) (eq (car c) '=) (eql (third c) 0) (consp b) (eq (car b) 'rotr)
                        (equal (fourth b) (second c)) (equal (a64-unwrap a (second b)) (a64-unwrap (third b) (second b)))
                        b)
                   x)))
            (rotr
             ;; rotating right by (w - k) mod w is rotating left by k
             (let ((w (second x)) (n (fourth x)))
               (or (and (consp n) (eq (car n) 'mod) (eql (third n) w) (consp (second n)) (eq (car (second n)) '-)
                        (eql (second (second n)) w) (= (length (second n)) 3)
                        `(rotl ,w ,(third x) ,(third (second n))))
                   x)))
            ;; 0 is the unit of + and the ORs
            ((+ logxor)
             (let ((args (remove 0 (cdr x))))
               (cond ((null args) 0) ((null (cdr args)) (car args)) (t (cons (car x) args)))))
            (logior
             (let ((args (remove 0 (cdr x))))
               (cond ((null args) 0) ((null (cdr args)) (car args))
                     ;; (x >> n) | (x's low n bits << (w - n)), x a w-bit value: rotate right by n
                     ((and (= (length args) 2) (a64-rotr-parts (first args) (second args))))
                     (t (cons (car x) args)))))
            (logand
             (let ((a (second x)) (m (third x)))
               (cond
                 ((not (and (= (length x) 3) (integerp m))) x)
                 ;; a mask on a select is the select of the masked values
                 ((and (consp a) (eq (car a) 'if))
                  (a64-fold (list 'if (second a) (list 'logand (third a) m) (list 'logand (fourth a) m))))
                 ;; rotate right by r and mask: w = (rotr w x r)'s width
                 ((and (consp a) (eq (car a) 'rotr) (integerp (second a)) (integerp (fourth a)))
                  (let* ((w (second a)) (v (third a)) (r (fourth a)) (n (mod (- w r) w)))
                    (cond ((= m (a64-ones w)) (if (= r 0) `(wrap ,w ,v) a))
                          ;; the high w - n bits: x << n
                          ((and (> n 0) (= m (logand (a64-ones w) (ash (a64-ones w) n)))) `(wrap ,w (ash ,v ,n)))
                          ;; the low w - r bits: x >> r (logical)
                          ((and (> r 0) (= m (a64-ones (- w r)))) `(ash (wrap ,w ,v) ,(- r)))
                          ;; no rotate and the low j bits: x mod 2^j
                          ((and (= r 0) (= m (a64-ones (integer-length m)))) `(wrap ,(integer-length m) ,v))
                          (t x))))
                 ;; the low j bits: x mod 2^j
                 ((and (> m 0) (= m (a64-ones (integer-length m)))) `(wrap ,(integer-length m) ,a))
                 (t x))))
            (t x)))))

  (defun a64-rotr-parts (hi lo)
    "(rotr w x n) when HI is (ash (wrap w x) (- n)) and LO (ash (bit-field (wrap w x) 0 n) (- w n)), else nil"
    (and (consp hi) (eq (car hi) 'ash)
         (or (and (integerp (third hi)) (< (third hi) 0))
             (and (consp (third hi)) (eq (car (third hi)) '-) (= (length (third hi)) 2)))
         (consp (second hi)) (eq (car (second hi)) 'wrap) (integerp (second (second hi)))
         (let* ((w (second (second hi))) (x (third (second hi)))
                (n (if (integerp (third hi)) (- (third hi)) (second (third hi)))))
           (and (consp lo) (eq (car lo) 'ash) (consp (second lo)) (eq (car (second lo)) 'bit-field)
                (equal (a64-unwrap (second (second lo)) w) (a64-unwrap x w)) (eql (third (second lo)) 0)
                (equal (fourth (second lo)) n)
                (if (integerp n) (eql (third lo) (- w n)) (equal (third lo) `(- ,w ,n)))
                `(rotr ,w ,x ,n)))))

  (defun a64-unwrap (x k)
    "X without the wraps of K bits or more around it: their value's low K bits are X's"
    (loop while (and (consp x) (eq (car x) 'wrap) (integerp (second x)) (>= (second x) k)) do (setq x (third x)))
    x)

  (defun a64-sign-fill (x)
    "X with SBFM's sign fill in its guest shape: (logior (if (= (bit-at v b) 1) H 0) L), H the bits above L, is
     the sign extension of L's top bit, read from v: (sext k (wrap k v)) when L is (wrap k v), the arithmetic
     shift (ash (sext w v) -n) when L is (ash (wrap w v) -n), each wrapped to the register's W"
    (if (or (atom x) (eq (car x) 'quote))
        x
        (let ((x (cons (car x) (mapcar #'a64-sign-fill (cdr x)))))
          (or (and (eq (car x) 'logior) (= (length x) 3)
                   (let ((sel (second x)) (low (third x)))
                     (and (consp sel) (eq (car sel) 'if) (eql (fourth sel) 0) (integerp (third sel))
                          (consp (second sel)) (eq (car (second sel)) '=) (eql (third (second sel)) 1)
                          (consp (second (second sel))) (eq (car (second (second sel))) 'bit-at)
                          (let* ((bit (second (second sel))) (v (second bit)) (b (third bit)) (h (third sel))
                                 (w (integer-length h)))
                            (setq v (a64-unwrap v (1+ b)))
                            (cond
                              ;; (wrap k v), H the bits k .. w-1, b = k - 1
                              ((and (consp low) (eq (car low) 'wrap) (equal (a64-unwrap (third low) (second low)) v)
                                    (= b (1- (second low))) (= h (logand (a64-ones w) (ash (a64-ones w) (second low)))))
                               `(wrap ,w (sext ,(second low) (wrap ,(second low) ,v))))
                              ;; (ash (wrap w v) -n), H the top n bits, b = w - 1
                              ((and (consp low) (eq (car low) 'ash) (integerp (third low)) (< (third low) 0)
                                    (consp (second low)) (eq (car (second low)) 'wrap) (= (second (second low)) w)
                                    (equal (a64-unwrap (third (second low)) w) v) (= b (1- w))
                                    (= h (logand (a64-ones w) (ash (a64-ones w) (+ w (third low))))))
                               `(wrap ,w (ash (sext ,w (wrap ,w ,v)) ,(third low))))
                              (t nil))))))
              x))))

  (defun a64-normal (x)
    "X folded, cleaned until nothing changes, and its sign fills put in their guest shape"
    (let ((y (a64-fold x)))
      (loop for z = (a64-fold (a64-clean y)) until (equal z y) do (setq y z))
      (a64-sign-fill y)))

  (defun a64-amount-shape (x params)
    "X with a register shift amount in the guests' shape: (mod p 2^k) of a param is (bit-field p 0 k), as the fronts
     spell a shift by a register's low bits; and a param shifted right, already within 64 bits, loses LSRV's wrap"
    (cond ((atom x) x)
          ((and (eq (car x) 'mod) (member (second x) params) (integerp (third x)) (> (third x) 1)
                (= (logcount (third x)) 1))
           `(bit-field ,(second x) 0 ,(1- (integer-length (third x)))))
          ((and (eq (car x) 'wrap) (eql (second x) 64) (consp (third x)) (eq (car (third x)) 'ash)
                (member (second (third x)) params) (consp (third (third x))) (eq (car (third (third x))) '-))
           (a64-amount-shape (third x) params))
          (t (cons (car x) (mapcar (lambda (y) (a64-amount-shape y params)) (cdr x))))))

  (defun a64-tile (spec)
    "the tile of SPEC (an entry of *A64-TILE-SPECS*): its body the write to Rd of its encoding's semantics"
    (destructuring-bind (op name fixed0 imms0 &key (cost 1) tied same bits widths exprs) spec
      (declare (ignore cost))
      (flet ((a64-sym (f) (intern (symbol-name f) :isa.a64)))
        (let* ((fixed (loop for (f . v) in fixed0 collect (cons (a64-sym f) v)))
               (imms (mapcar #'a64-sym imms0))
               ;; WIDTHS ((field . bits) ...): an immediate narrower than its field (a 32-bit form's shift), or a
               ;; tile's own immediate that no field is (EXPRS gives the fields computed from it)
               (widths (loop for (f . b) in widths collect (cons (a64-sym f) b)))
               (exprs (loop for (f . e) in exprs collect (cons (a64-sym f) (a64-sym-tree e))))
               (same (mapcar #'a64-sym same))
               (insn (find-insn 'isa.a64::a64 name))
               (base0 (remove-if (lambda (a) (or (assoc (car a) fixed) (assoc (car a) exprs))) (guest-assumptions insn)))
               ;; fields that name one register (ROR: EXTR's Rn and Rm) take the first one's assumed value
               (base (if same
                         (let ((v (cdr (assoc (first same) base0))))
                           (loop for a in base0 collect (if (member (car a) (rest same)) (cons (car a) v) a)))
                         base0))
               (assume (append fixed base))
               (writes (guest-writes insn assume))
               (w (find-if (lambda (x) (equal (car x) '(:reg isa.a64::rd))) writes))
               (regs (append (when tied '(isa.a64::rd))
                             (loop for f in *a64-source-fields*
                                   when (and (assoc f base) (not (assoc f fixed)) (not (member f (rest same))))
                                     collect f)))
               (params (loop for i below (+ (length regs) (length imms)) collect (intern (format nil "S~D" i) :isel)))
               (sub (append (loop for f in regs for p in params collect (cons (list :reg f) p))
                            (loop for f in (rest same) collect (cons (list :reg f) (second (assoc (first same) (mapcar #'list regs params)))))
                            (loop for f in imms for p in (nthcdr (length regs) params) collect (cons f p))))
               ;; a field computed from the tile's immediates (EXPRS), its expression over their params
               (computed (loop for (f . e) in exprs collect (cons f (sublis sub e :test #'equal))))
               ;; a fixed field the body reads as a value (imm6, sh), not only in a guard: its value
               (body (sublis (append sub computed fixed) (cdr w) :test #'equal))
               ;; the word's bits the encoding fixes, and those the spec sets (BITS: ((bit . value) ...))
               (*a64-fixed-bits* (cons (logior (insn-mask insn) (loop for (b . v) in bits sum (ash 1 b)))
                                       (logior (logandc2 (insn-match insn) (loop for (b . v) in bits sum (ash 1 b)))
                                               (loop for (b . v) in bits sum (ash v b)))))
               (raw (let-inline body))
               (*a64-param-widths* (loop for f in imms for p in (nthcdr (length regs) params)
                                         collect (cons p (or (cdr (assoc f widths)) (a64-field-width insn f))))))
          (unless w (error "a64.lisp: ~A (~S) writes no Rd: ~S" op name writes))
          ;; :insn, :fixed and :fields are the emitter's: the encoding, its set fields, and the field of each param
          ;; (Rd for a tied first source: the emitter puts that value in the result register first)
          (list :op op :rkind :i64 :params params :tied (and tied 0)
                :okinds (append (loop repeat (length regs) collect :i64)
                                (loop for f in imms
                                      collect (list :imm (or (cdr (assoc f widths)) (a64-field-width insn f)) :zext)))
                ;; in the shape the x86-64 tiles have (x86.lisp, X86-TILE-VARIANT): simplified with every source a
                ;; 64-bit register, its operand wraps left to the host's :operand
                :body (let ((*uwidth-leaf* (lambda (x) (and (member x params) 64))))
                        (a64-amount-shape (simp (strip-operand-wraps (simp (a64-normal raw)) params)) params))
                :raw (a64-fold raw)
                :insn name :fixed fixed :fields (append regs imms) :same same :bits bits :exprs exprs)))))

  ;; ---- comparisons: CMP or TST, then CSET or CSEL ------------------------------------------------------------
  ;; The A64 forms that read NZCV take a condition code; a comparison of two values is a pair of forms, the producer
  ;; that sets NZCV (SUBS for CMP, ANDS for TST, their Rd the zero register) and the consumer (CSINC for CSET,
  ;; CSEL). The pair is one tile whose body is the canonical comparison the two compute together (host-x86.lisp's
  ;; X86-CC-CANDIDATES, the same comparisons the x86-64 pairs read), by the condition code that gives it.

  (defparameter *a64-conditions*
    '((eq . 0) (ne . 1) (hs . 2) (lo . 3) (mi . 4) (pl . 5) (hi . 8) (ls . 9) (ge . 10) (lt . 11) (gt . 12) (le . 13))
    "the A64 condition codes the comparison tiles use, by their number in the cond field")

  (defun a64-cc-table (w)
    "((candidate producer condition) ...): each canonical comparison of PA and PB at width W (X86-CC-CANDIDATES)
     with the producer (:cmp, SUBS; :tst, ANDS) and the condition code that computes it; the bit tests have none"
    (let ((cs (x86-cc-candidates 'pa 'pb w)))
      (loop for c in cs
            for (producer cond) in '((:cmp lt) (:cmp le) (:cmp gt) (:cmp ge) (:cmp lo) (:cmp ls) (:cmp hi) (:cmp hs)
                                     (:cmp eq) (:cmp ne) (:tst eq) (:tst ne) (:tst mi) (:tst pl) (nil nil) (nil nil))
            when producer collect (list c producer cond))))

  (defun a64-cc-tiles ()
    "the comparison tiles: for each width, comparison and immediate or register second operand, the pair with
     CSET ((b2i c)) and with CSEL ((if c src dest))"
    (let ((*uwidth-leaf* (lambda (v) (and (member v '(pa pb src dest)) 64))) (out nil))
      (dolist (w '(64 32) (nreverse out))
        (loop for (c producer cond) in (a64-cc-table w)
              do (dolist (imm (if (eq producer :cmp) '(nil t) '(nil)))
                   (let ((pk (if imm '(:imm 12 :zext) :i64))
                         (pinsn (intern (format nil "~A-~D" (ecase producer
                                                              (:cmp (if imm "SUBS-ADDSUB-IMM" "SUBS-ADDSUB-SHIFT"))
                                                              (:tst "ANDS-LOG-SHIFT"))
                                                w)
                                        :isa.a64)))
                     (push (list :op (list :cc producer w cond (and imm :imm) :cset)
                                 :rkind :i64 :params '(pa pb) :okinds (list :i64 pk) :body (simp `(b2i ,c))
                                 :insn pinsn :consumer (intern (format nil "CSINC-~D" 64) :isa.a64)
                                 :cond (cdr (assoc cond *a64-conditions*)) :cmp-width w)
                           out)
                     (push (list :op (list :cc producer w cond (and imm :imm) :csel)
                                 :rkind :i64 :params '(pa pb src dest) :okinds (list :i64 pk :i64 :i64)
                                 :body (simp `(wrap 64 (if ,c src dest)))
                                 :insn pinsn :consumer (intern (format nil "CSEL-~D" 64) :isa.a64)
                                 :cond (cdr (assoc cond *a64-conditions*)) :cmp-width w)
                           out)))))))

  ;; ---- memory: the guest's offset from the base of its memory ------------------------------------------------
  ;; A load or a store reads (le-mem w addr) or writes (le-store w addr v) at the 32-bit offset ADDR (host.lisp);
  ;; the emitter adds guest memory's host address, a register it holds, by the register-offset forms (LDR Wt,
  ;; [Xbase, Waddr, UXTW]). LDRB and LDRH zero-extend, a 32-bit LDR zero-extends into the 64-bit register.

  (defparameter *a64-memory-forms*
    '((8 isa.a64::ldrb-reg isa.a64::strb-reg) (16 isa.a64::ldrh-reg isa.a64::strh-reg)
      (32 isa.a64::ldr-32-reg isa.a64::str-32-reg) (64 isa.a64::ldr-64-reg isa.a64::str-64-reg))
    "(width load store): the register-offset forms of each width")

  (defun a64-memory-tiles ()
    (loop for (w load store) in *a64-memory-forms*
          collect (list :op (list :mem :load w) :rkind :i64 :params '(addr) :okinds '(:i64)
                        :body `(le-mem ,w addr) :insn load :mem-width w)
          collect (list :op (list :mem :store w) :rkind :effect :params '(v addr) :okinds '(:i64 :i64)
                        :body (let ((*uwidth-leaf* (lambda (x) (and (member x '(v addr)) 64))))
                                (simp (strip-operand-wraps `(le-store ,w addr (wrap ,w v)) '(v addr))))
                        :insn store :mem-width w)
          ;; the same store of a value already w bits wide in the guest's expression (a byte-swapped word: the
          ;; front writes (le-store 32 a (bswap 32 v)), no wrap around it)
          when (> w 8)
            collect (list :op (list :mem :store-whole w) :rkind :effect :params '(v addr) :okinds '(:i64 :i64)
                          :body `(le-store ,w addr v) :insn store :mem-width w)
          ;; a big-endian guest's halfword store, (le-store 16 a (bswap 16 v)): REV16 into the emitter's scratch,
          ;; then STRH, which stores only the low half REV16 swapped (rec-a64-rev16)
          when (= w 16)
            collect (list :op (list :mem :store-swap w) :rkind :effect :params '(v addr) :okinds '(:i64 :i64)
                          :body `(le-store ,w addr (bswap ,w v)) :insn store :mem-width w)))

  ;; ---- shifts by a 7-bit amount: LSLV or LSRV, zero past 63 -------------------------------------------------
  ;; A 64-bit guest shift by a register's low 7 bits (the PowerPC's sld, srd) is 0 for an amount of 64 or more,
  ;; where LSLV and LSRV take the amount modulo 64; the emitter masks their result with bit 6 of the amount (UBFX,
  ;; SUB 1, AND: rec-a64-shift7), so the tile's body is the guest's whole shift.

  (defun a64-shift7-tiles ()
    (list (list :op '(:shift7 :left) :rkind :i64 :params '(s0 s1) :okinds '(:i64 :i64)
                :body '(wrap 64 (ash s0 (bit-field s1 0 7))) :insn 'isa.a64::lslv-64 :consumer 'isa.a64::and-log-shift-64)
          (list :op '(:shift7 :right) :rkind :i64 :params '(s0 s1) :okinds '(:i64 :i64)
                :body '(ash s0 (- (bit-field s1 0 7))) :insn 'isa.a64::lsrv-64 :consumer 'isa.a64::and-log-shift-64)))

  (defvar *a64-tiles* nil)
  (defvar *a64-tile-index* nil "the tiles by their :op (EQUAL)")

  (defun a64-tiles ()
    "every A64 tile: the forms of *A64-TILE-SPECS*, the comparisons and the loads and stores"
    (or *a64-tiles*
        (let ((ts (append (mapcar #'a64-tile *a64-tile-specs*) (a64-cc-tiles) (a64-memory-tiles) (a64-shift7-tiles)))
              (h (make-hash-table :test #'equal)))
          (dolist (tl ts) (setf (gethash (getf tl :op) h) tl))
          (setq *a64-tile-index* h *a64-tiles* ts))))

  (defun a64-tile-of (op)
    (a64-tiles)
    (or (gethash op *a64-tile-index*) (error "a64.lisp: no tile ~S" op)))

  ;; ---- the host table's functions (i386.lisp's, for a 64-bit register) -------------------------------------

  (defun a64-operand-value (kind x)
    "operand X as an A64 form sees it: a register its 64 bits, an immediate of w bits its low w bits"
    (cond ((eq kind :i64) `(wrap 64 ,x))
          ((and (consp kind) (eq (car kind) :imm))
           (if (eq (third kind) :sext)
               `(sext ,(second kind) (wrap ,(second kind) ,x))
               `(wrap ,(second kind) ,x)))
          (t x)))

  (defun a64-leaf-p (expr kind leaves)
    "a register operand: a guest register, a word of the guest's state or a float register's 64 bits (a GPR holds
     them: loads, stores and moves of floats need no float unit), or a constant (loaded: MOVZ and MOVKs);
     an immediate: a constant that fits it"
    (declare (ignore leaves))
    (cond ((eq kind :i64)
           (or (and (consp expr) (member (car expr) '(:reg :slot :fpr)))
               (and (static-p expr)
                    (multiple-value-bind (lo hi) (const-range expr)
                      (and lo (>= lo (- (ash 1 63))) (< hi (ash 1 64)))))))
          ((consp kind)
           (and (static-p expr)
                (multiple-value-bind (lo hi) (const-range expr)
                  (and lo
                       (if (eq (third kind) :sext)
                           (and (>= lo (- (ash 1 (1- (second kind))))) (< hi (ash 1 (1- (second kind)))))
                           (and (>= lo 0) (< hi (ash 1 (second kind)))))))))
          (t nil)))

  (defun a64-bind-target (tile var kind sub)
    "a register operand holds (wrap 64 SUB): sound when SUB is a 64-bit value or the tile uses the operand only
     modulo 2^64 or as a signed 64-bit value (I386-BIND-TARGET at 64 bits)"
    (cond ((consp kind)
           (let ((m (modular-width var (getf tile :body))) (w (second kind)))
             (cond ((and m (<= m w) (not (a64-leaf-p sub kind nil)))
                    (simp (if (eq (third kind) :sext) `(sext ,m (wrap ,m ,sub)) `(wrap ,m ,sub))))
                   (t sub))))
          ((not (eq kind :i64)) sub)
          ((let ((w (uwidth sub))) (and w (<= w 64))) sub)
          ((let ((m (modular-width var (getf tile :body)))) (and m (<= m 64))) (simp `(wrap 64 ,sub)))
          ((and (signed-only-p var 64 (getf tile :body))
                (or (not (static-p sub))
                    (multiple-value-bind (lo hi) (const-range sub)
                      (and lo (>= lo (- (ash 1 63))) (< hi (ash 1 63))))))
           (simp `(wrap 64 ,sub)))
          (t :reject)))

  (defun a64-units (insn)
    "the price of encoding INSN in A64's cost model (isa/a64/cost.lisp)"
    (or (isa.a64::a64-insn-cost-units insn) (error "a64.lisp: ~S has no price" insn)))

  (defparameter *a64-alu-forms* '("UBFM" "SBFM" "EXTR" "MOVZ" "MOVK" "MOVN")
    "the encodings priced as one ALU form (an ADD's): the cost model prices a form by what its semantics does, and
     these semantics are the general bitfield and wide-move procedures, which the hardware runs in one ALU step")

  (defun a64-form-units (insn)
    (if (some (lambda (p) (let ((n (symbol-name insn))) (and (>= (length n) (length p)) (string= p n :end2 (length p)))))
              *a64-alu-forms*)
        (a64-units 'isa.a64::add-addsub-shift-64)
        (a64-units insn)))

  (defun a64-cost (op kind)
    "OP's price: its form's, a comparison's two forms', a load's or a store's"
    (declare (ignore kind))
    (let ((tl (a64-tile-of op)))
      (+ (a64-form-units (getf tl :insn)) (if (getf tl :consumer) (a64-form-units (getf tl :consumer)) 0))))

  (defun a64-constant-moves (v)
    "how many forms put the 64-bit constant V in a register: a MOVZ and a MOVK per further nonzero halfword"
    (let ((v (ldb (byte 64 0) v)))
      (max 1 (loop for i below 4 count (/= 0 (ldb (byte 16 (* 16 i)) v))))))

  (defun a64-leaf-cost (expr kind)
    "a constant as a register operand is moved in first (MOVZ, MOVKs); guest registers and immediates are free"
    (cond ((not (eq kind :i64)) 0)
          ((and (consp expr) (member (car expr) '(:reg :slot))) 0)
          ((integerp expr) (* (a64-constant-moves expr) (a64-form-units 'isa.a64::movz-64)))
          (t (a64-form-units 'isa.a64::movz-64))))

  ;; the host table (tile.lisp): what a pair onto A64 binds with
  (define-isel-host :a64
    :tiles a64-tiles :leaf-p a64-leaf-p :cost a64-cost :leaf-cost a64-leaf-cost
    :bind-target a64-bind-target :operand a64-operand-value
    :memory (:order :le :read le-mem :write le-store :address-width 32)))
