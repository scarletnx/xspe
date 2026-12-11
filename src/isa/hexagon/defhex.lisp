;;;; defhex.lisp - DEFHEXINSN (the generated tables) and their instantiation per model: operands, extenders, write-backs, refusals.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; gen/insns.lisp and gen/hvx.lisp (tools/hexgen, from QEMU's tables
;;;; [QEMUHEX]) give each instruction as
;;;;
;;;;   (defhexinsn A2_add "1111 0011 000 s:5 -- 0 t:5 --- d:5"
;;;;     :class :normal :syntax "Rd32=add(Rs32,Rt32)"
;;;;     :regs ((:r d 32) (:r s 32) (:r t 32)) :imms ()
;;;;     :attribs (...) :since 5 :sem (progn (:= RdV (:add RsV RtV))))
;;;;
;;;; DEFHEXINSN only records it. DEFINE-HEX-INSNS then defines, for a model,
;;;; every instruction the model has (:since <= its version) with core's
;;;; DEFINSN: a 32-bit one in the ISA vNN, a duplex sub-instruction in
;;;; vNN-sub. Each field of the encoding is renamed F<name> (the field t
;;;; would be Lisp's T). The body:
;;;;
;;;;   (block hex-sem                    ; a raise or a cancel leaves it
;;;;     (let* (operands ... immediates ... ($EA 0))
;;;;       (block hex-body semantics)    ; csem.lisp's lowering
;;;;       write-backs)                  ; the destinations, to the logs
;;;;     0)
;;;;
;;;; The operands (QEMU's names, hex_common.py; csem.lisp's variables):
;;;;
;;;;   Rx (R) Rs RsV, a pair Rss RssV (R(s+1):R(s)); its number RsN. A field
;;;;          of 16 registers names R0-R7, R16-R23; a pair field of 8
;;;;          R1:0 ... R7:6, R17:16 ... R23:22 ([QEMUHEX] decode.c's maps)
;;;;   P      PuV; PuN its .new value (the packet's log)
;;;;   C      CsV, read through READ-CTRL (ctrl.lisp); Css pairs
;;;;   M      MuV (C6 or C7); MuN its number (0 or 1)
;;;;   N      NtN: the .new value of the register the packet decoder found
;;;;          for the instruction (nreg, packet.lisp)
;;;;
;;;; The letters d e are written, x y read and written, s t u v read
;;;; [QEMUHEX] hex_common.py. A register's value is signed (int32_t,
;;;; int64_t for a pair), a predicate's an 8-bit unsigned one.
;;;;
;;;; The immediates: siV uiV riV miV, or SjV UjV for the second (QEMU's SiV,
;;;; field I, gen/'s field j), each a signed 32-bit value as QEMU's helpers
;;;; take them: the field's bits sign-extended (s r m) or not (u), then
;;;; scaled. With a constant extender before the instruction, the immediate
;;;; its semantics name in fIMMEXT or fMUST_IMMEXT is the extender's 26 bits
;;;; above the field's low 6 bits, not scaled [QEMUHEX] decode.c
;;;; (apply_extender), gen_trans_funcs.py (shift_left).
;;;;
;;;; Refused, with the reason recorded at transpile time (*hex-refusals*,
;;;; hex-refusal-count) and hex-refused at run time: an instruction whose
;;;; semantics csem.lisp cannot read yet (+refused-semantics+, or
;;;; +refused-float+ for the floating point), the privileged ones and those
;;;; whose system-mode semantics are not described (+refused-system+), HVX
;;;; whose semantics csem.lisp cannot read yet (+refused-hvx+). HVX operands
;;;; (hvx.lisp): a vector, pair or predicate is its base in vbuf, a source
;;;; the copy its readers see (vsrc), a destination the packet's copy (vdst,
;;;; qdst), a read-write one both (vrw); an Os8 .new operand the register
;;;; decode found. A :priv instruction runs in Monitor mode, a :guest one
;;;; in Guest or Monitor mode (sys.lisp's mode), else it raises; the
;;;; semantics of sys.lisp's defhexsem replace gen/'s.
;;;;
;;;; Per ISA, the packet decoder's tables (DEFINE-HEX-TABLES), indexed by
;;;; the decoder's index: the attributes it reads (+a-...+), the slots an
;;;; instruction may go in, its first destination register's field (for a
;;;; .new consumer) and its N field.

(in-package :isa.hexagon)

;;; ---- the record ------------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *hex-insns* nil "the instructions read, the last first: (name . plist)")
  (defvar *hex-by-name* (make-hash-table :test 'eq) "an instruction's name -> (name . plist)")
  (defvar *hex-bodies* (make-hash-table :test 'eq) "an instruction's name -> its body (lowered once)")
  (defvar *hex-refusals* nil "((name kind reason) ...): the instructions refused, and why")

  (defun hex-insns ()
    "every instruction read, in order: ((name . plist) ...)"
    (reverse *hex-insns*))

  (defun hex-insn-info (name) (gethash name *hex-by-name*))
  (defun hx (i key) (getf (cdr i) key))

  (defun hex-sub-p (i) (member (hx i :class) '(:sub-a :sub-l1 :sub-l2 :sub-s1 :sub-s2)))
  (defun hex-hvx-p (i) (eq (hx i :class) :hvx))
  (defun hex-attr-p (i a) (member a (hx i :attribs)))

  (defun hex-in-model-p (i version hvx)
    "does a model of VERSION (with HVX or not) have the instruction I?"
    (and (<= (or (hx i :since) 5) version)
         (or (null (hx i :removed)) (< version (hx i :removed)))
         (or (not (hex-hvx-p i)) hvx)
         (stringp (hx i :encoding)))))

(defmacro defhexinsn (name encoding &rest plist)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (let ((e (list* ',name :encoding ,encoding ',plist)))
       (unless (gethash ',name *hex-by-name*) (push e *hex-insns*))
       (setf *hex-insns* (substitute e (gethash ',name *hex-by-name*) *hex-insns*))
       (setf (gethash ',name *hex-by-name*) e))
     ',name))

;;; ---- the encoding, its fields renamed ------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun hex-split (s)
    "S's tokens, split at spaces"
    (let ((out nil) (start nil))
      (dotimes (i (length s))
        (if (char= (char s i) #\Space)
            (when start (push (subseq s start i) out) (setq start nil))
            (unless start (setq start i))))
      (when start (push (subseq s start) out))
      (nreverse out)))

  (defun hex-encoding (enc)
    "ENC with each field NAME:W as FNAME:W"
    (format nil "~{~A~^ ~}"
            (mapcar (lambda (tok) (if (position #\: tok) (concatenate 'string "f" tok) tok)) (hex-split enc))))

  (defun hex-enc-fields (enc)
    "the fields of ENC: ((name width lsb) ...), MSB first, NAME as in gen/ (lower case)"
    (let ((pos (loop for tok in (hex-split enc)
                     sum (let ((c (position #\: tok))) (if c (parse-integer tok :start (1+ c)) (length tok)))))
          (out nil))
      (dolist (tok (hex-split enc) (nreverse out))
        (let* ((c (position #\: tok)) (w (if c (parse-integer tok :start (1+ c)) (length tok))))
          (decf pos w)
          (when c (push (list (subseq tok 0 c) w pos) out))))))

  (defun hex-field-var (name)
    "the variable DEFINSN binds to the field NAME (\"s\" -> FS)"
    (intern (string-upcase (concatenate 'string "f" name)) :isa.hexagon))

  (defun hex-imm-pieces (enc letter)
    "the fields of immediate LETTER (\"i\" or \"j\"): ((name width) ...) MSB first"
    (let ((fs (remove-if-not (lambda (f) (let ((n (first f)))
                                            (or (string= n letter)
                                                (and (> (length n) 2) (string= (subseq n 0 2) (concatenate 'string letter "_"))))))
                             (hex-enc-fields enc))))
      ;; the pieces in the order of their suffix, the largest (the most significant) first
      (sort (copy-list fs) #'> :key (lambda (f) (if (> (length (first f)) 2) (parse-integer (first f) :start 2) 0))))))

;;; ---- the operands -----------------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun c-sym (&rest parts)
    "the symbol the semantics' C names (as the reader read gen/)"
    (intern (string-upcase (apply #'concatenate 'string parts)) :isa.hexagon))

  (defun hex-reg-number (kind id width)
    "the form of the register number of operand (KIND ID WIDTH) from its field"
    (let ((f (hex-field-var (subseq id 0 1))) (pair (= (length id) 2)))
      (cond ((and (eq kind :r) (= width 16)) `(if (< ,f 8) ,f (+ ,f 8)))
            ((and (eq kind :r) (= width 8) pair) `(if (< ,f 4) (* 2 ,f) (+ (* 2 ,f) 8)))
            (t f))))

  (defun hex-written-p (id) (find (char id 0) "dexy"))
  (defun hex-read-p (id) (find (char id 0) "stuvxy"))

  (defun hex-operands (i)
    "(values bindings vars writes reason clears): the LET* bindings, csem's variables ((c-sym var type) ...),
     the write-back forms, or a reason the operands are not described; CLEARS the forms that fill the written
     vectors' qfloat extension bits before the semantics (hex-vext-fill)"
    (let ((binds nil) (vars nil) (writes nil) (vouts nil))
      (flet ((bind (csym type init)
               (let ((v (cs-var-name csym)))
                 (push (list v init type) binds)
                 (push (list csym v type) vars)
                 v)))
        (dolist (r (hx i :regs))
          (destructuring-bind (kind id width &optional new) r
            (let* ((letter (string-upcase (symbol-name kind))) (id (string-downcase (symbol-name id)))
                   (pair (= (length id) 2)) (num (hex-reg-number kind id width))
                   (val (c-sym letter id "V")))
              (case kind
                (:r
                 (bind (c-sym letter id "N") :s32 num)
                 (let ((v (bind val (if pair :s64 :s32)
                                (cond ((not (hex-read-p id)) 0)
                                      (pair `(sext 64 (logior (ash (reg r (logand (+ ,num 1) 31)) 32) (reg r ,num))))
                                      (t `(sext 32 (reg r ,num)))))))
                   (when (hex-written-p id)
                     (push (if pair
                               `(progn (hex-wr ,num ,v) (hex-wr (+ ,num 1) (ash ,v -32)))
                               `(hex-wr ,num ,v))
                           writes))))
                (:p
                 (bind (c-sym letter id "N") :u8 (if (hex-read-p id) `(aref (hex-pnew cpu) ,num) 0))
                 (let ((v (bind val :u8 (if (hex-read-p id) `(reg p ,num) 0))))
                   (when (hex-written-p id) (push `(hex-wp ,num ,v) writes)))
                 (when (and new (not (hex-read-p id))) (return-from hex-operands (values nil nil nil "a .new predicate written"))))
                (:c
                 (let ((v (bind val (if pair :s64 :s32)
                                (cond ((not (hex-read-p id)) 0)
                                      (pair `(sext 64 (logior (ash (mcall read-ctrl (logand (+ ,num 1) 31)) 32)
                                                              (mcall read-ctrl ,num))))
                                      (t `(sext 32 (mcall read-ctrl ,num)))))))
                   (when (hex-written-p id)
                     (push (if pair
                               `(progn (mcall wc ,num (wrap 32 ,v)) (mcall wc (+ ,num 1) (wrap 32 (ash ,v -32))))
                               `(mcall wc ,num (wrap 32 ,v)))
                           writes))))
                (:m
                 (bind (c-sym letter id "N") :s32 num)
                 (bind val :s32 `(sext 32 (reg c (+ ,+c-m0+ ,num)))))
                (:n
                 (bind (c-sym letter id "N") :s32 `(sext 32 (aref (hex-rnew cpu) (logand (hex-nreg cpu) 31)))))
                ((:v :q)
                 ;; HVX (hvx.lisp): the base of the vector, pair or predicate; writes go to the packet's copies
                 (let* ((tmp (or (hex-attr-p i :cvi-tmp) (hex-attr-p i :cvi-tmp-dst)))
                        (vkind (cond (tmp 2) ((hex-attr-p i :cvi-new) 1) (t 0)))
                        (rd (hex-read-p id)) (wr (hex-written-p id)))
                   (bind (c-sym letter id "N") :s32 num)
                   (cond
                     ((eq kind :q)
                      (when pair (return-from hex-operands (values nil nil nil "a predicate pair"))))
                     (t nil))
                   (let ((one (lambda (n)
                                (cond ((eq kind :q) (if wr `(mcall qdst ,n) `(+ +qb-arch+ (* 4 (logand ,n 3)))))
                                      ((and rd wr) `(mcall vrw ,n ,vkind))
                                      (wr `(mcall vdst ,n ,vkind))
                                      (t `(mcall vsrc ,n))))))
                     (if pair
                         (let ((v0 (cs-var-name (c-sym letter id "V0"))) (v1 (cs-var-name (c-sym letter id "V1"))))
                           (push (list v0 (funcall one num) :s32) binds)
                           (push (list v1 (funcall one `(logxor ,num 1)) :s32) binds)
                           (push (list val (list v0 v1) :vpair) vars)
                           (when (and wr (eq kind :v)) (push v0 vouts) (push v1 vouts)))
                         (let ((v (cs-var-name val)))
                           (push (list v (funcall one num) :s32) binds)
                           (push (list val v (if (eq kind :q) :qreg :vec)) vars)
                           (when (and wr (eq kind :v)) (push v vouts)))))))
                (:o
                 ;; an HVX .new source: the register the packet's decode found (packet.lisp)
                 (bind (c-sym letter id "N") :s32 '(hex-nreg cpu)))
                ((:g :s)
                 ;; system and guest registers (sys.lisp): read-sreg/ws, read-greg/wg
                 (let* ((rd (if (eq kind :s) 'read-sreg 'read-greg)) (wr (if (eq kind :s) 'ws 'wg))
                        (m (if (eq kind :s) 127 31))
                        (v (bind val (if pair :s64 :s32)
                                 (cond ((not (hex-read-p id)) 0)
                                       (pair `(sext 64 (logior (ash (mcall ,rd (logand (+ ,num 1) ,m)) 32) (mcall ,rd ,num))))
                                       (t `(sext 32 (mcall ,rd ,num)))))))
                   (when (hex-written-p id)
                     (push (if pair
                               `(progn (mcall ,wr ,num (wrap 32 ,v)) (mcall ,wr (logand (+ ,num 1) ,m) (wrap 32 (ash ,v -32))))
                               `(mcall ,wr ,num (wrap 32 ,v)))
                           writes))))
                (t (return-from hex-operands (values nil nil nil (format nil "the operand kind ~S" kind)))))))))
      (values (nreverse binds) vars (nreverse writes) nil (hex-vext-clears i (nreverse vouts)))))

  (defun hex-tree-has-p (tree name)
    (cond ((symbolp tree) (and tree (string= (symbol-name tree) name)))
          ((consp tree) (or (hex-tree-has-p (car tree) name) (hex-tree-has-p (cdr tree) name)))
          (t nil)))

  (defun hex-vext-clears (i bases)
    "the fills of the written vectors' extension bits (BASES their variables): QEMU's gen_clear_ext, under
     a :condexec instruction's predicate (its first P operand's bit 0: clear for fLSBOLDNOT, else set)"
    (when bases
      (let ((fills (mapcar (lambda (b) `(hex-vext-fill ,b)) bases))
            (p (find :p (hx i :regs) :key #'first)))
        (if (and (hex-attr-p i :condexec) p)
            (let ((pv (cs-var-name (c-sym "P" (string-downcase (symbol-name (second p))) "V"))))
              `((when (= (logand ,pv 1) ,(if (hex-tree-has-p (hx i :sem) "FLSBOLDNOT") 0 1)) ,@fills)))
            fills))))

  (defun hex-extended-imm (sem)
    "the name of the immediate fIMMEXT or fMUST_IMMEXT names in SEM (\"SIV\"), or nil"
    (cond ((atom sem) nil)
          ((and (symbolp (car sem)) (member (symbol-name (car sem)) '("FIMMEXT" "FMUST_IMMEXT") :test #'string=)
                (symbolp (second sem)))
           (symbol-name (second sem)))
          (t (or (hex-extended-imm (car sem)) (hex-extended-imm (cdr sem))))))

  (defun hex-immediates (i)
    "(values bindings vars reason) of I's immediates"
    (let ((binds nil) (vars nil) (ext (hex-extended-imm (hx i :sem))))
      (dolist (im (hx i :imms))
        (destructuring-bind (type bits shift field) im
          (let* ((letter (string-downcase (symbol-name field)))
                 (csym (c-sym (string-downcase (symbol-name type)) letter "V"))
                 (pieces (hex-imm-pieces (hx i :encoding) letter))
                 (signed (member type '(:s :r :m)))
                 (raw (let ((acc nil))
                        (dolist (p pieces acc)
                          (let ((v (hex-field-var (first p))))
                            (setq acc (if acc `(logior (ash ,acc ,(second p)) ,v) v))))))
                 (normal (when raw
                           (let ((x (if signed `(sext ,bits ,raw) raw)))
                             `(sext 32 ,(if (= shift 0) x `(ash ,x ,shift))))))
                 (width (reduce #'+ (mapcar #'second pieces)))
                 (v (cs-var-name csym)))
            ;; J2_pause encodes 10 immediate bits (i_2:2, i_1:5, i_0:3) for syntax #u8 in QEMU's encode_pp.def
            (unless (and pieces (or (= width bits) (and (not signed) (>= width bits))))
              (return-from hex-immediates
                (values nil nil (format nil "the immediate ~A: its fields ~S are not ~D bits" csym pieces bits))))
            (push (list v (if (equal ext (symbol-name csym))
                              `(if (= (hex-extv cpu) 1)
                                   (sext 32 (logior (hex-ext cpu) (ldb (byte 6 0) ,raw)))
                                   ,normal)
                              normal)
                        :s32)
                  binds)
            (push (list csym v :s32) vars))))
      (values (nreverse binds) vars nil)))

  (defun hex-refusal-kind (i reason)
    (cond ((hex-hvx-p i) '+refused-hvx+)
          ((or (search "guest or system" reason) (hex-attr-p i :priv) (hex-attr-p i :guest)) '+refused-system+)
          ((or (hex-attr-p i :fpop) (search "FLOAT" reason) (search "DOUBLE" reason) (search "fSF" reason)
               (search "FSF" reason) (search "FDF" reason))
           '+refused-float+)
          (t '+refused-semantics+)))

  (defun hex-refused-body (i kind reason)
    (pushnew (list (car i) kind reason) *hex-refusals* :key #'first)
    `(block hex-sem
       (setf (hex-refused-insn cpu) ,(position (car i) (hex-insns) :key #'car))
       (refuse ,kind)
       0))

  (defun hex-body (i)
    "the body of instruction I (cached): its semantics lowered, or a refusal"
    (or (gethash (car i) *hex-bodies*)
        (setf (gethash (car i) *hex-bodies*)
              (let ((sem (or (gethash (string-upcase (symbol-name (car i))) *hex-sem-override*) (hx i :sem)))
                    ;; the mode an instruction needs: Monitor (:priv) raises 0x1B elsewhere, Guest (:guest) 0x1A in User
                    (check (cond ((hex-attr-p i :priv) '((unless (= (mcall mode) +mode-monitor+) (raise :privileged))))
                                 ((hex-attr-p i :guest) '((when (= (mcall mode) +mode-user+) (raise :guest-privileged))))
                                 (t nil))))
                (cond
                  ((and (consp sem) (eq (car sem) :unparsed))
                   (hex-refused-body i '+refused-semantics+ (format nil "hexgen could not read it: ~A" (third sem))))
                  (t
                   (multiple-value-bind (rbinds rvars writes rwhy clears) (hex-operands i)
                     (multiple-value-bind (ibinds ivars iwhy) (if rwhy (values nil nil nil) (hex-immediates i))
                       (let* ((why (or rwhy iwhy))
                              (ea (cs-var-name 'ea))
                              (vars (append ivars rvars (list (list 'ea ea :u32)))))
                         (if why
                             (hex-refused-body i (hex-refusal-kind i why) why)
                             (multiple-value-bind (body reason) (cs-lower sem vars)
                               (if reason
                                   (hex-refused-body i (hex-refusal-kind i reason) reason)
                                   (let ((all (append rbinds ibinds)))
                                     `(block hex-sem
                                        (let* (,@(mapcar (lambda (b) (list (first b) (second b))) all)
                                               (,ea 0))
                                          (declare ,@(mapcar (lambda (b) `(type ,(ct-lisp-type (third b)) ,(first b))) all)
                                                   (type (unsigned-byte 32) ,ea)
                                                   (ignorable ,@(mapcar #'first all) ,ea))
                                          ,@check
                                          ,@clears
                                          (block hex-body ,body)
                                          ,@writes)
                                        0))))))))))))))

  (defun hex-refusal-count (&optional kind (print nil))
    "the instructions refused (of KIND, a +refused-...+ symbol, or all); with PRINT the count printed
too, then each by kind and name: refused N, then a line per instruction (name kind reason)"
    (let* ((rs (remove-if-not (lambda (r) (or (null kind) (eq (second r) kind))) *hex-refusals*))
           (n (length rs)))
      (when print
        (format t "refused ~D~%" n)
        (dolist (r (sort (copy-list rs) (lambda (a b)
                                          (let ((ka (symbol-name (second a))) (kb (symbol-name (second b))))
                                            (or (string< ka kb)
                                                (and (string= ka kb)
                                                     (string< (symbol-name (first a)) (symbol-name (first b)))))))))
          (format t "  ~A ~(~A~) ~A~%" (first r) (second r) (third r))))
      n)))

;;; ---- per model -------------------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun hex-model-insns (m)
    "the instructions of model M (a keyword), in order"
    (let* ((isa (hexagon-model-isa m)) (model (isa-model isa))
           (v (model-prop model :version)) (hvx (model-prop model :hvx)))
      (remove-if-not (lambda (i) (hex-in-model-p i v hvx)) (hex-insns)))))

(defmacro define-hex-insns (m)
  "every instruction of model M as DEFINSN (the 32-bit ones in vNN, the sub-instructions in vNN-sub)"
  (let ((isa (hexagon-model-isa m)) (sub (hexagon-model-sub-isa m)))
    `(progn
       ,@(mapcar (lambda (i)
                   `(definsn ,(if (hex-sub-p i) sub isa) ,(car i) ,(hex-encoding (hx i :encoding))
                      (:doc ,(hx i :syntax))
                      ,(hex-body i)))
                 (hex-model-insns m))
       ',m)))

;; the endloops (gen/'s :pseudo): (vNN-endloop0 cpu), -endloop1, -endloop01, as the packet runs them
(defmacro define-hex-endloops (m)
  (let ((isa (hexagon-model-isa m)))
    `(progn
       ,@(loop for (name fn) in '((|J2_endloop0| endloop0) (|J2_endloop1| endloop1) (|J2_endloop01| endloop01))
               for i = (or (hex-insn-info (intern (string-upcase (symbol-name name)) :isa.hexagon))
                           (error "no ~A in gen/insns.lisp" name))
               collect `(defun ,(hex-sym m fn) (cpu)
                          (declare (type hexagon cpu))
                          (with-isa (,isa) ,(hex-body i))))
       ',m)))

;;; ---- the packet decoder's tables -------------------------------------------------------------------

;; the attribute bits (hex-a-... tables)
(defconstant +a-store+ 1)
(defconstant +a-load+ 2)
(defconstant +a-dotnew+ 4)          ; reads a .new register (DOTNEWVALUE)
(defconstant +a-newcmpjump+ 8)
(defconstant +a-pred-dest+ 16)      ; writes a predicate it does not read
(defconstant +a-writes-p3+ 32)
(defconstant +a-writes-p0+ 64)
(defconstant +a-endloop+ 128)
(defconstant +a-memlike+ 256)       ; MEMLIKE or MEMLIKE_PACKET_RULES
(defconstant +a-subinsn+ 512)
(defconstant +a-extender+ 1024)
(defconstant +a-cof+ 2048)          ; may change the flow (decode.c's decode_opcode_can_jump)
(defconstant +a-hvx+ 4096)
(defconstant +a-cvi-early+ 8192)    ; an HVX .cur or .tmp load: runs before the HVX instructions before it
(defconstant +a-cvi-newst+ 16384)   ; an HVX .new store: runs last
(defconstant +a-cvi-gather+ 32768)  ; a gather: a .new store of its vtmp stores what it gathered

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun hex-attr-bits (i)
    (let ((name (symbol-name (car i))))
      (logior (if (hex-attr-p i :store) +a-store+ 0)
              (if (hex-attr-p i :load) +a-load+ 0)
              (if (hex-attr-p i :dotnewvalue) +a-dotnew+ 0)
              (if (hex-attr-p i :newcmpjump) +a-newcmpjump+ 0)
              (if (find-if (lambda (r) (and (eq (first r) :p) (hex-written-p (string-downcase (symbol-name (second r))))
                                            (not (hex-read-p (string-downcase (symbol-name (second r)))))))
                           (hx i :regs))
                  +a-pred-dest+ 0)
              (if (hex-attr-p i :implicit-writes-p3) +a-writes-p3+ 0)
              (if (hex-attr-p i :implicit-writes-p0) +a-writes-p0+ 0)
              (if (or (hex-attr-p i :hwloop0-end) (hex-attr-p i :hwloop1-end)) +a-endloop+ 0)
              (if (or (hex-attr-p i :memlike) (hex-attr-p i :memlike-packet-rules)) +a-memlike+ 0)
              (if (or (hex-attr-p i :subinsn) (hex-sub-p i)) +a-subinsn+ 0)
              (if (hex-attr-p i :it-extender) +a-extender+ 0)
              (if (and (or (hex-attr-p i :jump) (hex-attr-p i :call)
                           (member name '("J2_TRAP0" "J2_TRAP1" "J2_TRAP2" "J2_RTE" "J2_PAUSE") :test #'string=))
                       (not (string= name "J4_HINTJUMPR")))
                  +a-cof+ 0)
              (if (hex-hvx-p i) +a-hvx+ 0)
              (if (and (hex-hvx-p i) (or (and (hex-attr-p i :load) (hex-attr-p i :cvi-new)) (hex-attr-p i :cvi-tmp)))
                  +a-cvi-early+ 0)
              (if (and (hex-hvx-p i) (hex-attr-p i :store) (hex-attr-p i :cvi-new) (not (hex-attr-p i :cvi-scatter-release)))
                  +a-cvi-newst+ 0)
              (if (hex-attr-p i :cvi-gather) +a-cvi-gather+ 0))))

  (defun hex-slot-mask (i)
    "the slots I may go in, a mask ([QEMUHEX] iclass.c find_iclass_slots)"
    (let ((name (symbol-name (car i))))
      (cond ((hex-hvx-p i)
             ;; [QEMUHEX] decode_ext_mmvec.c mmvec_ext_decode_find_iclass_slots
             (cond ((hex-attr-p i :cvi-vm)
                    (cond ((hex-attr-p i :restrict-slot0only) 1) ((hex-attr-p i :restrict-slot1only) 2) (t 3)))
                   ((hex-attr-p i :restrict-slot2only) 4)
                   ((or (hex-attr-p i :cvi-vx) (hex-attr-p i :cvi-vs-vx)) 12)
                   (t #xF)))
            ((hex-attr-p i :icop) 4)
            ((hex-attr-p i :restrict-slot0only) 1)
            ((hex-attr-p i :restrict-slot1only) 2)
            ((hex-attr-p i :restrict-slot2only) 4)
            ((hex-attr-p i :restrict-slot3only) 8)
            ((and (hex-attr-p i :cof) (hex-attr-p i :indirect)
                  (not (hex-attr-p i :memlike)) (not (hex-attr-p i :memlike-packet-rules)))
             4)
            ((hex-attr-p i :restrict-noslot1) 1)
            ((member name '("J2_TRAP0" "J2_TRAP2" "Y2_ISYNC" "J2_PAUSE") :test #'string=) 4)
            ((string= name "J4_HINTJUMPR") 12)
            ((hex-attr-p i :crslot23) 12)
            ((hex-attr-p i :restrict-preferslot0) 1)
            ((or (hex-attr-p i :subinsn) (hex-sub-p i)) 3)
            ((hex-attr-p i :call) 12)
            ((member name '("J4_JUMPSETI" "J4_JUMPSETR") :test #'string=) 12)
            (t (let* ((iclass (parse-integer (remove #\Space (subseq (remove #\Space (hx i :encoding)) 0 4)) :radix 2))
                      (e (assoc iclass *hex-iclass-slots*)))
                 (reduce #'logior (map 'list (lambda (c) (ash 1 (digit-char-p c))) (third e))))))))

  (defun hex-reg-map (kind id width)
    "the map of a register field: 0 itself, 1 R_16, 2 R__8"
    (cond ((and (eq kind :r) (= width 16)) 1)
          ((and (eq kind :r) (= width 8) (= (length (symbol-name id)) 2)) 2)
          (t 0)))

  (defun hex-field-at (i letter)
    "(width lsb) of I's field LETTER, or nil"
    (let ((f (find letter (hex-enc-fields (hx i :encoding)) :key #'first :test #'string=)))
      (and f (list (second f) (third f)))))

  (defun hex-dest-code (i)
    "the first destination register (alphabetically by its id, as QEMU's dest_idx): its field's lsb, width
     and map as lsb | width << 5 | map << 8 | 1 << 11; 0 without one"
    (let* ((ws (remove-if-not (lambda (r) (hex-written-p (string-downcase (symbol-name (second r))))) (hx i :regs)))
           (d (first (sort (copy-list ws) #'string< :key (lambda (r) (string-downcase (symbol-name (second r))))))))
      (if (null d)
          0
          (let ((f (hex-field-at i (string-downcase (subseq (symbol-name (second d)) 0 1)))))
            (if f
                (logior (second f) (ash (first f) 5) (ash (hex-reg-map (first d) (second d) (third d)) 8) (ash 1 11))
                0)))))

  (defun hex-nfield-code (i)
    "the N (.new) field of I: lsb | width << 5 | 1 << 11; 0 without one"
    (let ((n (or (find :n (hx i :regs) :key #'first) (find :o (hx i :regs) :key #'first))))
      (if (null n)
          0
          (let ((f (hex-field-at i (string-downcase (subseq (symbol-name (second n)) 0 1)))))
            (if f (logior (second f) (ash (first f) 5) (ash 1 11)) 0))))))

;; the tables of ISA (the definitions of its instructions read): -ATTR (u16), -SLOTS (u8), -DEST and -NFIELD (u16)
(defmacro define-hex-tables (isa)
  (let* ((insns (mapcar (lambda (ii) (hex-insn-info (insn-name ii))) (isa-insn-list isa)))
         (n (max 1 (length insns)))
         (tabs `((attr u16 ,(mapcar #'hex-attr-bits insns))
                 (slots u8 ,(mapcar #'hex-slot-mask insns))
                 (dest u16 ,(mapcar #'hex-dest-code insns))
                 (nfield u16 ,(mapcar #'hex-nfield-code insns)))))
    `(progn
       ,@(loop for (suffix type vals) in tabs
               for name = (intern (format nil "*~A-~A*" (symbol-name isa) (symbol-name suffix)) :isa.hexagon)
               append `((declaim (type (simple-array ,type (,n)) ,name))
                        (defparameter ,name (make-array ,n :element-type ',type :initial-contents ',(or vals '(0))))))
       ',isa)))
