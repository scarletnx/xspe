;;;; cbctree.lisp - the tree of one function, as ctil hands it to its C bitcode generator
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ctil lowers a description to C bitcode (src/isa/cbc) with no C between (#6851). The boundary is this tree: a
;;;; function is its statements and expressions as nodes, each with its type; cbcgen.lisp makes the words of it and
;;;; cbcimg.lisp the image. The nodes are gone at the function's end, so that a whole kit takes the memory of its
;;;; largest function. Whoever makes the tree (today cbcread.lisp, from the lowering's text) calls the N-... functions
;;;; below, which fold constants; everything that C leaves to its compiler is said here already: each conversion is a
;;;; node, and a pointer's sum is scaled.
;;;;
;;;; A value is one 64-bit register: an unsigned one zero-extended, a signed one sign-extended from its type, a float
;;;; its bits. A u128 is two of them. What is larger is a value by its address.

(in-package :ctil)

;;; ---- numbers ------------------------------------------------------------------------------------

(defmacro cb-enum (fmt start &rest names)
  "constants +FMT-NAME+ for NAMES, from START on"
  `(progn ,@(loop for n in names for i from start
                  collect `(defconstant ,(intern (format nil "+~A-~A+" fmt n) :ctil) ,i))))

(defconstant +m64+ #xFFFFFFFFFFFFFFFF)

;; types of a fixed number; an even one from 2 to 9 is signed
(cb-enum "TY" 1 void i8 u8 i16 u16 i32 u32 i64 u64 f32 f64 u128 u256 u512)
(defconstant +ty-first+ 16 "the first type that is made")
(cb-enum "TK" 1 void int flt ptr arr struct fn)

;; nodes: an expression's first, then the statements
(cb-enum "N" 1
  const flit                            ; V the value's 64 bits
  local                                 ; the variable A
  laddr                                 ; the address of the variable A, V bytes on
  gaddr                                 ; an address V bytes into section A (+sec-...+)
  load                                  ; what is at the address A, V bytes on
  conv neg not lnot
  add sub mul div rem and or xor shl shr eq ne lt le gt ge
  land lor
  cond                                  ; A, then B or V
  comma set                             ; A, B
  call                                  ; function A of the arguments B
  calli                                 ; the function at the address A of the arguments B
  arg                                   ; the argument A, its next one in NX
  let                                   ; the variable A is B in V (a u128's is A and the next one, its high half)
  pair                                  ; the u128 of the low half A and the high one B
  bits                                  ; the bits of A as another type of its size
  check                                 ; A holds, or the trap B (a string's place) at V (a node): nothing else
  fsqrt
  lda stl                               ; an atomic load at A, an atomic store of B
  none                                  ; an expression or statement that is not there
  do                                    ; the expression A for its effect
  block                                 ; the statements A
  if                                    ; A, then B or V
  for                                   ; while A: the body V, the step B
  dowhile                               ; the body A, the test B
  switch                                ; the value A, the body B
  case default                          ; V the value
  break continue
  goto label                            ; the label A
  ret                                   ; A
  decl                                  ; the variable A is alive to the end of its block
  stmts)                                ; an expression of no value: the statement A

(cb-enum "SEC" 1 data bss fn host tls seen)

;; what a node's FL says
(defconstant +nf-call+ 1 "it calls a function: the registers of a call do not live across it")
(defconstant +nf-effect+ 2 "it does something: it may not be left out nor done twice")
(defconstant +nf-fault+ 4 "it may fault, or is dear: it is not done before its test")
(defconstant +nf-seen+ 8 "an object that another thread reads or writes: each load and store of it stays, once and where it is")

;; a variable's flags
(defconstant +vf-param+ 1)
(defconstant +vf-mem+ 2 "its address is taken, or it is no single value")
(defconstant +vf-temp+ 4 "N-LET's")
(defconstant +vf-set+ 8 "some N-SET has it")
(defconstant +vf-arg+ 16 "a parameter of a function that is put in, which only its first value sets")

;; a declared name
(cb-enum "DK" 1 typedef global func local macro prim ignored word tls)

;; a function's flags
(defconstant +ff-static+ 1)
(defconstant +ff-defined+ 2)
(defconstant +ff-noreturn+ 4)
(defconstant +ff-host+ 8 "the host has it")
(defconstant +ff-variadic+ 16)
(defconstant +ff-step+ 32 "an instruction of the machine that runs ctil: it is never reached in C bitcode, and a call is a trap")

;;; ---- capacities ---------------------------------------------------------------------------------

(defconstant +cb-names+ 1048576)
(defconstant +cb-name-slots+ 2097152 "a power of 2, twice the names")
(defconstant +cb-name-bytes+ 33554432)
(defconstant +cb-types+ 65536)
(defconstant +cb-members+ 262144)
(defconstant +cb-member-slots+ 524288 "a power of 2, twice the members")
(defconstant +cb-fns+ 262144)
(defconstant +cb-params+ 1048576)
(defconstant +cb-nodes+ 4194304 "of one function")
(defconstant +cb-vars+ 1048576 "of one function")
(defconstant +cb-labels+ 1048576 "of one function")

(defstore cbs *cbs*
  ;; why it stopped (a name, +cb-...), 0 while it goes on
  (failed) (fail-arg) (fail-line)
  ;; names, each once: its bytes at NPOS, found by its hash in NSLOT (number + 1); what it is now (DK, DT, DV)
  (prefix) (mlen) (mhash) (nname) (nbytes) (npos +cb-names+) (nlen +cb-names+) (nhash +cb-names+)
  (nslot +cb-name-slots+) (nbyte +cb-name-bytes+ (unsigned-byte 8))
  (dk +cb-names+ (unsigned-byte 8)) (dt +cb-names+) (dv +cb-names+ (unsigned-byte 64))
  ;; a type's tag (struct NAME), a name's label in this function
  (dtag +cb-names+) (dlabel +cb-names+)
  ;; types
  (ntype) (tkind +cb-types+ (unsigned-byte 8)) (tsize +cb-types+) (talign +cb-types+) (telem +cb-types+)
  (tcount +cb-types+) (tptr +cb-types+) (tarr +cb-types+) (tnext +cb-types+) (tmem +cb-types+)
  (nmem) (mname +cb-members+) (mty +cb-members+) (moff +cb-members+) (mnext +cb-members+) (mof +cb-members+)
  (mslot +cb-member-slots+)
  ;; functions: the name, the result's type, the parameters' types at FPAR, the address of its code, its host number + 1
  (nfn) (fname +cb-fns+) (fret +cb-fns+) (fpar +cb-fns+) (fnpar +cb-fns+) (fflag +cb-fns+)
  (fat +cb-fns+ (unsigned-byte 64)) (fhost +cb-fns+)
  (fkeep +cb-fns+)                      ; its number among the kept ones (cbcinline.lisp), 0 for none
  (npar) (par +cb-params+)
  ;; what of the host's the generator calls itself
  (fn-trap) (fn-memcpy) (fn-memset) (fn-div128) (fn-errno)
  ;; the function that runs before all others, 0 for none
  (fn-first)
  ;; the function that is made: its number, its nodes, its variables, its labels
  (cur)
  (nnode) (op +cb-nodes+ (unsigned-byte 8)) (fl +cb-nodes+ (unsigned-byte 8)) (ty +cb-nodes+ (unsigned-byte 16))
  (na +cb-nodes+) (nb +cb-nodes+) (nx +cb-nodes+) (nv +cb-nodes+ (unsigned-byte 64))
  (nvar) (vty +cb-vars+) (vflag +cb-vars+) (vat +cb-vars+)
  (vlen +cb-vars+)                      ; the variable that says how many elements of this array there are, 0 for all
  (nlabel)
  ;; the most nodes a function had; the functions too large for the optimizer; the frame's words are for it
  (most-nodes) (infn))

(defmacro cb (slot &optional (index nil index-p))
  "the store's counter SLOT, or element INDEX of its array SLOT"
  (let ((reader (intern (format nil "CBS-~A" slot) :ctil)))
    (if index-p `(aref (,reader *cbs*) ,index) `(,reader *cbs*))))

;;; ---- stopping -----------------------------------------------------------------------------------

;; why: what is wrong, whose name CB-FAIL-ARG has. cbccore.lisp has the sentences
(cb-enum "CBF" 1
  full                                  ; a capacity, its number in the argument
  form                                  ; a form of the text that the reader does not know
  name                                  ; a name with no declaration
  call                                  ; a function that the generator does not know how to call
  member type args deep wide undefined signature label)

;; the first cause is kept: what follows one means nothing, and everything that goes on asks CB-FAILED-P
(defun cb-fail (why arg)
  (declare (type u32 why arg))
  (when (= (cb failed) 0)
    (setf (cb failed) why (cb fail-arg) arg))
  0)

(defun cb-failed-p () (/= (cb failed) 0))

(defmacro cb-take (counter capacity number)
  "the next number of COUNTER, or 0 past CAPACITY, whose NUMBER the error names"
  `(let ((n (cb ,counter)))
     (declare (type u32 n))
     (cond ((>= n ,capacity) (cb-fail +cbf-full+ ,number) 0)
           (t (setf (cb ,counter) (+ n 1)) n))))

;;; ---- names --------------------------------------------------------------------------------------

(defhost cb-src ((at u64)) u8)          ; byte AT of the text that is read
(defhost cb-prefix ((i u32)) u8)        ; byte I of the prefix of the program's names, 0 past its end

(defun cb-hash-step (h b)
  (declare (type u32 h b))
  (wrap 32 (* (logxor h b) 16777619)))

(defun name-made (h len)
  "the name whose LEN bytes stand after the pool's last, H their hash"
  (declare (type u32 h len))
  (let ((at (cb nbytes)) (slot (logand (logxor h (ash h -15)) (- +cb-name-slots+ 1))) (found 0))
    (declare (type u32 at slot found))
    (loop
      (let ((k (cb nslot slot)))
        (declare (type u32 k))
        (when (= k 0)
          (let ((n (cb-take nname +cb-names+ 1)))
            (declare (type u32 n))
            (setf (cb npos n) at (cb nlen n) len (cb nhash n) h (cb nslot slot) (+ n 1)
                  (cb dk n) 0 (cb dt n) 0 (cb dv n) 0 (cb dtag n) 0 (cb dlabel n) 0
                  (cb nbytes) (+ at len))
            (setq found n)
            (return)))
        (let ((n (- k 1)))
          (declare (type u32 n))
          (when (and (= (cb nhash n) h) (= (cb nlen n) len)
                     (let ((same 1))
                       (declare (type u32 same))
                       (dotimes (i len)
                         (when (/= (cb nbyte (+ (cb npos n) i)) (cb nbyte (+ at i))) (setq same 0) (return)))
                       (= same 1)))
            (setq found n)
            (return))))
      (setq slot (logand (+ slot 1) (- +cb-name-slots+ 1))))
    found))

(defun name-start () (setf (cb mlen) 0 (cb mhash) 2166136261) 0)

(defun name-add (b)
  "the next byte of the name that is made"
  (declare (type u32 b))
  (let ((at (+ (cb nbytes) (cb mlen))))
    (cond ((>= at +cb-name-bytes+) (cb-fail +cbf-full+ 2))
          (t (setf (cb nbyte at) b (cb mlen) (+ (cb mlen) 1) (cb mhash) (cb-hash-step (cb mhash) b))))
    0))

(defun name-end () (name-made (cb mhash) (cb mlen)))

(defun name-add-prefix ()
  "the names of ctil's own functions start with the program's prefix"
  (let ((p (cb prefix)))
    (declare (type u32 p))
    (dotimes (i (cb nlen p)) (name-add (cb nbyte (+ (cb npos p) i))))
    0))

(defmacro name-of (s &optional prefix)
  "the name of the string S, after the program's prefix when PREFIX"
  `(progn (name-start)
          ,@(when prefix '((name-add-prefix)))
          ,@(loop for c across s collect `(name-add ,(char-code c)))
          (name-end)))

(defun names-drop (mark)
  "forget every name from MARK on, the last first, so that the table is what it was"
  (declare (type u32 mark))
  (loop while (> (cb nname) mark)
        do (let* ((n (- (cb nname) 1)) (h (cb nhash n))
                  (slot (logand (logxor h (ash h -15)) (- +cb-name-slots+ 1))))
             (declare (type u32 n h slot))
             (loop while (/= (cb nslot slot) (+ n 1))
                   do (setq slot (logand (+ slot 1) (- +cb-name-slots+ 1))))
             (setf (cb nslot slot) 0 (cb nbytes) (cb npos n) (cb nname) n)))
  0)

(defun name-declare (n kind type value)
  (declare (type u32 n kind type) (type u64 value))
  (setf (cb dk n) kind (cb dt n) type (cb dv n) value)
  0)

;;; ---- types --------------------------------------------------------------------------------------

(defun type-new (kind size align elem count)
  (declare (type u32 kind size align elem count))
  (let ((n (cb-take ntype +cb-types+ 3)))
    (declare (type u32 n))
    (setf (cb tkind n) kind (cb tsize n) size (cb talign n) align (cb telem n) elem (cb tcount n) count
          (cb tptr n) 0 (cb tarr n) 0 (cb tnext n) 0 (cb tmem n) 0)
    n))

(defun type-ptr (elem)
  (declare (type u32 elem))
  (when (= (cb tptr elem) 0)
    (setf (cb tptr elem) (type-new +tk-ptr+ 8 8 elem 0)))
  (cb tptr elem))

(defun type-arr (elem count)
  (declare (type u32 elem count))
  (let ((n (cb tarr elem)))
    (declare (type u32 n))
    (loop while (and (/= n 0) (/= (cb tcount n) count)) do (setq n (cb tnext n)))
    (when (= n 0)
      (let ((bytes (* (cb tsize elem) count)))
        (declare (type u64 bytes))
        (when (> bytes #xFFFFFFFF) (cb-fail +cbf-wide+ 1) (setq bytes 0))
        (setq n (type-new +tk-arr+ (wrap 32 bytes) (cb talign elem) elem count))
        (setf (cb tnext n) (cb tarr elem) (cb tarr elem) n)))
    n))

(defun type-int-p (ty) (declare (type u32 ty)) (= (cb tkind ty) +tk-int+))
(defun type-flt-p (ty) (declare (type u32 ty)) (= (cb tkind ty) +tk-flt+))
(defun type-ptr-p (ty) (declare (type u32 ty)) (= (cb tkind ty) +tk-ptr+))
(defun type-struct-p (ty) (declare (type u32 ty)) (= (cb tkind ty) +tk-struct+))
(defun type-signed-p (ty) (declare (type u32 ty)) (and (<= ty +ty-u64+) (type-int-p ty) (evenp ty)))
(defun type-bits (ty) (declare (type u32 ty)) (* 8 (cb tsize ty)))
(defun type-reg-p (ty)
  "a value of type TY is one register"
  (declare (type u32 ty))
  (let ((k (cb tkind ty))) (declare (type u32 k)) (or (= k +tk-int+) (= k +tk-flt+) (= k +tk-ptr+))))

(defun member-hash (ty name)
  (declare (type u32 ty name))
  (logand (ash (wrap 32 (* (logxor (wrap 32 (* ty 40503)) name) 2654435761)) -7) (- +cb-member-slots+ 1)))

(defun member-add (ty name mty align)
  "a member of the struct TY, which has SIZE and ALIGN so far; ALIGN its own alignment, 0 for its type's"
  (declare (type u32 ty name mty align))
  (let* ((m (cb-take nmem +cb-members+ 4))
         (al (max align (cb talign mty)))
         (off (* (ceiling (cb tsize ty) al) al))
         (slot (member-hash ty name)))
    (declare (type u32 m al slot) (type u64 off))
    (setf (cb mname m) name (cb mty m) mty (cb moff m) (wrap 32 off) (cb mnext m) 0 (cb mof m) ty)
    (setf (cb tsize ty) (wrap 32 (+ off (cb tsize mty))) (cb talign ty) (max (cb talign ty) al))
    ;; the members in order, TELEM the last one
    (if (= (cb tmem ty) 0) (setf (cb tmem ty) m) (setf (cb mnext (cb telem ty)) m))
    (setf (cb telem ty) m)
    (loop while (/= (cb mslot slot) 0) do (setq slot (logand (+ slot 1) (- +cb-member-slots+ 1))))
    (setf (cb mslot slot) (+ m 1))
    m))

(defun struct-end (ty)
  "the members of TY are all there: its size a multiple of its alignment"
  (declare (type u32 ty))
  (setf (cb tsize ty) (wrap 32 (* (ceiling (cb tsize ty) (cb talign ty)) (cb talign ty))))
  0)

(defun member-find (ty name)
  "the member NAME of the struct TY, 0 when it has none"
  (declare (type u32 ty name))
  (let ((slot (member-hash ty name)) (found 0))
    (declare (type u32 slot found))
    (loop
      (let ((k (cb mslot slot)))
        (declare (type u32 k))
        (when (= k 0) (return))
        (when (and (= (cb mname (- k 1)) name) (= (cb mof (- k 1)) ty)) (setq found (- k 1)) (return)))
      (setq slot (logand (+ slot 1) (- +cb-member-slots+ 1))))
    (when (= found 0) (cb-fail +cbf-member+ name))
    found))

(defun fn-new (name ret)
  (declare (type u32 name ret))
  (let ((f (cb-take nfn +cb-fns+ 5)))
    (declare (type u32 f))
    (setf (cb fname f) name (cb fret f) ret (cb fpar f) (cb npar) (cb fnpar f) 0 (cb fflag f) 0 (cb fat f) 0
          (cb fhost f) 0 (cb fkeep f) 0)
    f))

(defun fn-param (f ty)
  (declare (type u32 f ty))
  (let ((p (cb-take npar +cb-params+ 6)))
    (declare (type u32 p))
    (setf (cb par p) ty (cb fnpar f) (+ (cb fnpar f) 1))
    0))

(defun tree-reset ()
  (setf (cb failed) 0 (cb fail-arg) 0 (cb fail-line) 0
        (cb nname) 1 (cb nbytes) 1 (cb ntype) 1 (cb nmem) 1 (cb nfn) 1 (cb npar) 0 (cb most-nodes) 0 (cb infn) 0)
  (dotimes (i +cb-name-slots+) (setf (cb nslot i) 0))
  (dotimes (i +cb-member-slots+) (setf (cb mslot i) 0))
  (type-new +tk-void+ 0 1 0 0)
  (dotimes (i 8)
    (let ((bytes (ash 1 (ash i -1)))) (declare (type u32 bytes)) (type-new +tk-int+ bytes bytes 0 0)))
  (type-new +tk-flt+ 4 4 0 0)
  (type-new +tk-flt+ 8 8 0 0)
  (setf (cb ntype) +ty-first+)
  0)

;;; ---- nodes --------------------------------------------------------------------------------------

(defun fn-begin (f)
  (declare (type u32 f))
  (setf (cb cur) f (cb nnode) 1 (cb nvar) 1 (cb nlabel) 1)
  0)

(defun var-new (ty flags)
  (declare (type u32 ty flags))
  (let ((v (cb-take nvar +cb-vars+ 7)))
    (declare (type u32 v))
    (setf (cb vty v) ty (cb vat v) 0 (cb vlen v) 0
          (cb vflag v) (if (or (type-reg-p ty) (= ty +ty-u128+)) flags (logior flags +vf-mem+)))
    v))

(defun label-new () (cb-take nlabel +cb-labels+ 8))

(defun node (op ty a b v)
  (declare (type u32 op ty a b) (type u64 v))
  (let ((n (cb-take nnode +cb-nodes+ 9)))
    (declare (type u32 n))
    (setf (cb op n) op (cb fl n) 0 (cb ty n) ty (cb na n) a (cb nb n) b (cb nx n) 0 (cb nv n) v)
    n))

(defun calls-of (n)
  (declare (type u32 n))
  (logand (cb fl n) +nf-call+))

(defun node-flag (n flags)
  "N, with FLAGS said of it"
  (declare (type u32 n flags))
  (setf (cb fl n) (logior (cb fl n) flags))
  n)

(defun node1 (op ty a v)
  (declare (type u32 op ty a) (type u64 v))
  (node-flag (node op ty a 0 v) (cb fl a)))

(defun node2 (op ty a b)
  (declare (type u32 op ty a b))
  (node-flag (node op ty a b 0) (logior (cb fl a) (cb fl b))))

(defun node3 (op ty a b c)
  (declare (type u32 op ty a b c))
  (node-flag (node op ty a b c) (logior (cb fl a) (cb fl b) (cb fl c))))

(defun canon (v ty)
  "the 64 bits V as a value of the integer or pointer type TY"
  (declare (type u64 v) (type u32 ty))
  (let ((bits (type-bits ty)))
    (declare (type u32 bits))
    (cond ((>= bits 64) v)
          ((type-signed-p ty)
           (let ((low (logand v (- (ash 1 bits) 1))))
             (declare (type u64 low))
             (if (logbitp (- bits 1) low) (logior low (logxor +m64+ (- (ash 1 bits) 1))) low)))
          (t (logand v (- (ash 1 bits) 1))))))

(defun n-const (v ty)
  (declare (type u64 v) (type u32 ty))
  (node +n-const+ ty 0 0 (canon v ty)))

(defun const-p (n) (declare (type u32 n)) (= (cb op n) +n-const+))

(defun n-conv (a ty)
  "A as a value of type TY"
  (declare (type u32 a ty))
  (let ((from (cb ty a)))
    (declare (type u32 from))
    (cond ((= from ty) a)
          ((= ty +ty-void+) a)
          ((not (and (type-reg-p from) (type-reg-p ty))) (cb-fail +cbf-type+ ty) a)
          ((and (const-p a) (not (type-flt-p ty))) (node +n-const+ ty 0 0 (canon (cb nv a) ty)))
          ;; between two types of one register: a conversion that keeps the value is a name for it alone, and the
          ;; generator does nothing for it
          (t (node1 +n-conv+ ty a 0)))))

(defun signed64 (v)
  (declare (type u64 v))
  (the s64 (if (logbitp 63 v) (- v (ash 1 64)) v)))

(defun fold2 (op ty a b)
  "the constant A OP B of the integer type TY, 0 and 0 in the store's FOLDED when it is none"
  (declare (type u32 op ty) (type u64 a b) (ignorable ty))
  (let ((sgn (type-signed-p ty)))
    (cond ((= op +n-add+) (wrap 64 (+ a b)))
          ((= op +n-sub+) (wrap 64 (- a b)))
          ((= op +n-mul+) (wrap 64 (* a b)))
          ((= op +n-and+) (logand a b))
          ((= op +n-or+) (logior a b))
          ((= op +n-xor+) (logxor a b))
          ((= op +n-shl+) (if (< b 64) (wrap 64 (ash a (logand b 63))) 0))
          ((= op +n-eq+) (if (= a b) 1 0))
          ((= op +n-ne+) (if (/= a b) 1 0))
          ((= op +n-lt+) (if (if sgn (< (signed64 a) (signed64 b)) (< a b)) 1 0))
          ((= op +n-le+) (if (if sgn (<= (signed64 a) (signed64 b)) (<= a b)) 1 0))
          ((= op +n-gt+) (if (if sgn (> (signed64 a) (signed64 b)) (> a b)) 1 0))
          (t (if (if sgn (>= (signed64 a) (signed64 b)) (>= a b)) 1 0)))))

(defun n-bin (op ty a b)
  "A OP B, both of one type (a shift's count of any); TY the result's"
  (declare (type u32 op ty a b))
  (let ((flt (type-flt-p (cb ty a))) (div (or (= op +n-div+) (= op +n-rem+))))
    (cond ((and (const-p a) (const-p b) (not div) (not flt) (/= op +n-shr+))
           (n-const (fold2 op (cb ty a) (cb nv a) (cb nv b)) ty))
          ((and (const-p a) (const-p b) (= op +n-shr+) (not (type-signed-p (cb ty a))))
           (n-const (if (< (cb nv b) 64) (ash (cb nv a) (- (the (integer 0 63) (logand (cb nv b) 63)))) 0) ty))
          ;; nothing added, nothing shifted
          ((and (const-p b) (= (cb nv b) 0) (not flt) (= (cb ty a) ty)
                (or (= op +n-add+) (= op +n-sub+) (= op +n-or+) (= op +n-xor+) (= op +n-shl+) (= op +n-shr+)))
           a)
          ((and (const-p b) (= (cb nv b) 1) (not flt) (= (cb ty a) ty) (or (= op +n-mul+) (= op +n-div+))) a)
          (t (node-flag (node2 op ty a b) (if (and div (not flt)) +nf-fault+ 0))))))

(defun n-lnot (a)
  (declare (type u32 a))
  (cond ((const-p a) (n-const (if (= (cb nv a) 0) 1 0) +ty-i32+))
        (t (node1 +n-lnot+ +ty-i32+ a 0))))

(defun n-land (a b)
  (declare (type u32 a b))
  (cond ((const-p a) (if (= (cb nv a) 0) a (n-truth b)))
        ((and (const-p b) (/= (cb nv b) 0)) (n-truth a))
        (t (node2 +n-land+ +ty-i32+ a b))))

(defun n-lor (a b)
  (declare (type u32 a b))
  (cond ((const-p a) (if (/= (cb nv a) 0) (n-const 1 +ty-i32+) (n-truth b)))
        ((and (const-p b) (= (cb nv b) 0)) (n-truth a))
        (t (node2 +n-lor+ +ty-i32+ a b))))

(defun truth-p (a)
  "A is 0 or 1 already"
  (declare (type u32 a))
  (let ((op (cb op a)))
    (declare (type u32 op))
    (or (and (>= op +n-eq+) (<= op +n-lor+)) (= op +n-lnot+) (and (= op +n-const+) (<= (cb nv a) 1)))))

(defun n-truth (a)
  "1 when A is not 0, else 0"
  (declare (type u32 a))
  (cond ((truth-p a) (n-conv a +ty-i32+))
        (t (n-bin +n-ne+ +ty-i32+ a (if (type-flt-p (cb ty a)) (node +n-flit+ (cb ty a) 0 0 0) (n-const 0 (cb ty a)))))))

(defun n-take-address (v)
  (declare (type u32 v))
  (setf (cb vflag v) (logior (cb vflag v) +vf-mem+))
  0)

(defun n-offset (a off ty)
  "the address A, OFF bytes on, as the pointer type TY"
  (declare (type u32 a ty) (type u64 off))
  (let ((op (cb op a)))
    (declare (type u32 op))
    (cond ((or (= op +n-laddr+) (= op +n-gaddr+)) (node op ty (cb na a) 0 (wrap 64 (+ (cb nv a) off))))
          ((= op +n-const+) (node op ty 0 0 (wrap 64 (+ (cb nv a) off))))
          ((and (= op +n-add+) (const-p (cb nb a)))
           (node2 +n-add+ ty (cb na a) (n-const (wrap 64 (+ (cb nv (cb nb a)) off)) +ty-u64+)))
          ((= off 0) (if (= (cb ty a) ty) a (node1 +n-conv+ ty a 0)))
          (t (node2 +n-add+ ty a (n-const off +ty-u64+))))))

(defun n-address (a)
  "the address of the object A"
  (declare (type u32 a))
  (let ((op (cb op a)) (ty (type-ptr (cb ty a))))
    (declare (type u32 op ty))
    (cond ((= op +n-local+) (n-take-address (cb na a)) (node +n-laddr+ ty (cb na a) 0 0))
          ((= op +n-load+) (n-offset (cb na a) (cb nv a) ty))
          (t (cb-fail +cbf-form+ op) a))))

(defun n-at (a off ty)
  "the object of type TY at the address A, OFF bytes on"
  (declare (type u32 a ty) (type u64 off))
  (loop while (and (= (cb op a) +n-conv+) (type-ptr-p (cb ty a)) (type-ptr-p (cb ty (cb na a))))
        do (setq a (cb na a)))
  (when (and (= (cb op a) +n-add+) (const-p (cb nb a)))
    (setq off (wrap 64 (+ off (cb nv (cb nb a)))) a (cb na a)))
  (node-flag (node1 +n-load+ ty a off) +nf-fault+))

(defun n-local (v)
  (declare (type u32 v))
  (node +n-local+ (cb vty v) v 0 0))

(defconstant +cb-copy-here+ 256 "a copy of more bytes is the host's memcpy")

(defun n-set (a b)
  "the object A becomes B, a value of its type"
  (declare (type u32 a b))
  (when (= (cb op a) +n-local+) (setf (cb vflag (cb na a)) (logior (cb vflag (cb na a)) +vf-set+)))
  (node-flag (node2 +n-set+ (cb ty a) a b)
             (logior +nf-effect+
                     (if (and (not (type-reg-p (cb ty a))) (> (cb tsize (cb ty a)) +cb-copy-here+)) +nf-call+ 0))))

(defun n-cond (c a b ty)
  (declare (type u32 c a b ty))
  (cond ((const-p c) (if (/= (cb nv c) 0) a b))
        ;; C holds or the trap B
        ((and (= (cb op a) +n-none+) (= (cb op b) +n-check+) (const-p (cb na b)))
         (n-check c (cb nb b) (wrap 32 (cb nv b))))
        ;; a value that no register holds is made in its place
        ((not (or (type-reg-p ty) (= ty +ty-void+) (= ty +ty-u128+)))
         (let ((v (var-new ty +vf-temp+)))
           (declare (type u32 v))
           (n-let v (n-none)
                  (n-comma (node3 +n-cond+ +ty-void+ c (n-set (n-local v) a) (n-set (n-local v) b)) (n-local v)))))
        (t (node3 +n-cond+ ty c a b))))

(defun n-comma (a b)
  (declare (type u32 a b))
  (if (= (logand (cb fl a) +nf-effect+) 0) b (node2 +n-comma+ (cb ty b) a b)))

(defun n-pair (lo hi)
  (declare (type u32 lo hi))
  (node2 +n-pair+ +ty-u128+ lo hi))

(defun n-arg (a next)
  (declare (type u32 a next))
  (let ((n (node1 +n-arg+ (cb ty a) a 0)))
    (declare (type u32 n))
    (setf (cb nx n) next)
    n))

(defun n-call (f args)
  (declare (type u32 f args))
  (node-flag (node +n-call+ (cb fret f) f args 0) (logior +nf-call+ +nf-effect+)))

(defun n-check (c what where)
  "C holds, or the program stops with the string WHAT (a place in the data) at the string WHERE (a node)"
  (declare (type u32 c what where))
  (cond ((and (const-p c) (/= (cb nv c) 0)) (node +n-none+ +ty-void+ 0 0 0))
        (t (node-flag (node +n-check+ +ty-void+ c what where) (logior (cb fl c) +nf-effect+ +nf-fault+)))))

(defun n-let (var value body)
  (declare (type u32 var value body))
  (node-flag (node +n-let+ (cb ty body) var value body) (logior (cb fl value) (cb fl body))))

(defun n-bits (a ty)
  (declare (type u32 a ty))
  (if (or (const-p a) (= (cb op a) +n-flit+))
      (if (type-flt-p ty) (node +n-flit+ ty 0 0 (cb nv a)) (n-const (cb nv a) ty))
      (node1 +n-bits+ ty a 0)))

(defun n-none () (node +n-none+ +ty-void+ 0 0 0))

(defun n-ret (a)
  (declare (type u32 a))
  (node-flag (node1 +n-ret+ (cb ty a) a 0)
             (logior +nf-effect+ (if (and (/= (cb ty a) +ty-void+) (not (type-reg-p (cb ty a)))
                                          (> (cb tsize (cb ty a)) +cb-copy-here+))
                                     +nf-call+ 0))))

(defun n-block (first)
  "the block of the statements from FIRST on"
  (declare (type u32 first))
  (let ((n (node +n-block+ +ty-void+ first 0 0)) (flags 0) (s first))
    (declare (type u32 n flags s))
    (loop while (/= s 0) do (setq flags (logior flags (cb fl s)) s (cb nx s)))
    (node-flag n flags)))
