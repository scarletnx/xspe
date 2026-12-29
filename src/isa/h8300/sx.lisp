;;;; sx.lisp - the H8SX general addressing modes: MOV, arithmetic, logic, shifts, bit fields and MOVA on any operand.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From the H8SX Family Software Manual [H8SX-SM]: section 1.8 (addressing modes), 2.2 (instructions) and
;;;; 2.4 (codes). An effective address is a mode nibble M and a register nibble R:
;;;;
;;;;   M     0       1 2 3        4 (R 0/8)     8      9      A      B      C             D       E      F
;;;;   form  @ERn    @(d:2,ERn)   @aa:16/:32    @ERn+  @+ERn  @ERn-  @-ERn  @(d,ERn)      RnL.B   Rn.W   ERn.L
;;;;
;;;; In C to F, bit 3 of R selects a 32-bit displacement over a 16-bit one. The index of D to F is zero-extended
;;;; and multiplied by the operand size, as the d:2 is (sections 1.8.3 and 1.8.4). An address is computed, and its
;;;; register updated, before a source register is read and before the second address is computed (1.8.5, examples
;;;; 1 to 3). Extension words follow in the order: source address, (third word), destination address, immediate.

(in-package :isa.h8300)

;;; ---- The effective address

(defh8fn (sx-ea-ok (unsigned-byte 32)) ((m (unsigned-byte 32)) (r (unsigned-byte 32)) (all (unsigned-byte 32)))
  ;; 1 when (M, R) is an address form; without ALL, @ERn and @aa are not (they have an own prefix word)
  (:only :h8sx)
  (cond ((= m 0) (if (and (= all 1) (< r 8)) 1 0))
        ((= m 4) (if (and (= all 1) (= (logand r 7) 0)) 1 0))
        ((or (< m 4) (and (>= m 8) (< m 12))) (if (< r 8) 1 0))
        ((>= m 12) 1)
        (t 0)))

(defh8fn (sx-ea (unsigned-byte 32)) ((m (unsigned-byte 32)) (r (unsigned-byte 32)) (size (unsigned-byte 32)))
  ;; the address of form (M, R) for an operand of SIZE bytes: fetches its extension words, updates its register
  (:only :h8sx)
  (let* ((n (logand r 7)) (er (mcall r32 n)))
    (cond ((< m 4) (wrap 32 (+ er (* m size))))
          ((= m 4) (if (= r 0) (mcall abs16-addr (mcall fetch16)) (mcall fetch32)))
          ((= m 8) (mcall set-r32 n (wrap 32 (+ er size))) er)
          ((= m 9) (let ((a (wrap 32 (+ er size)))) (mcall set-r32 n a) a))
          ((= m 10) (mcall set-r32 n (wrap 32 (- er size))) er)
          ((= m 11) (let ((a (wrap 32 (- er size)))) (mcall set-r32 n a) a))
          (t (let ((d (if (< r 8) (wrap 32 (sext 16 (mcall fetch16))) (mcall fetch32)))
                   (x (cond ((= m 12) er)
                            ((= m 13) (wrap 32 (* (ldb (byte 8 0) er) size)))
                            ((= m 14) (wrap 32 (* (ldb (byte 16 0) er) size)))
                            (t (wrap 32 (* er size))))))
               (wrap 32 (+ d x)))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *sx-forms*
    '(("ind" 0) ("d2" d) ("a16" 4 0) ("a32" 4 8) ("pinc" 8) ("prei" 9) ("postd" 10) ("pdec" 11)
      ("d16" 12 0) ("d32" 12 8) ("xb16" 13 0) ("xw16" 14 0) ("xl16" 15 0) ("xb32" 13 8) ("xw32" 14 8) ("xl32" 15 8))
    "operand tag of gen/opcodes.lisp -> mode nibble, bit 3 of the register nibble")

  (defun sx-sym (fmt &rest args)
    (intern (string-upcase (apply #'format nil fmt args)) :isa.h8300))

  (defun sx-ea-form (tag reg size)
    "the form that computes the address of operand TAG with the register field REG"
    (destructuring-bind (m &optional (hi 0)) (rest (find tag *sx-forms* :key #'first :test #'string=))
      `(mcall sx-ea ,m ,(cond ((eql m 4) hi) ((= hi 0) reg) (t `(logior ,reg ,hi))) ,size)))

  (defun sx-d2-check (tag)
    "@(d:2,ERn) has d = 1, 2 or 3"
    (when (string= tag "d2") '((when (= d 0) (raise :illegal)))))

  ;; accessors by operand size
  (defun sx-r (bits i) `(mcall ,(ecase bits (8 'r8) (16 'r16) (32 'r32)) ,i))
  (defun sx-set-r (bits i) `(mcall ,(ecase bits (8 'set-r8) (16 'set-r16) (32 'set-r32)) ,i))
  (defun sx-rd (bits a) `(mcall ,(ecase bits (8 'rd8) (16 'rd16) (32 'rd32)) ,a))
  (defun sx-wr (bits a) `(mcall ,(ecase bits (8 'wr8) (16 'wr16) (32 'wr32)) ,a))
  (defun sx-letter (bits) (ecase bits (8 "b") (16 "w") (32 "l")))

  (defparameter *sx-alu* '(("add" 1) ("cmp" 2) ("sub" 3) ("or" 4) ("xor" 5) ("and" 6))
    "the operation nibble of the forms with an effective address")

  (defun sx-alu-form (op bits get set src)
    "the form that does GET op SRC, with the flags, and stores by SET"
    (cond ((string= op "add") `(h8-do-add ,bits ,get ,set ,src))
          ((string= op "cmp") `(h8-do-cmp ,bits ,get ,src))
          ((string= op "sub") `(h8-do-sub ,bits ,get ,set ,src))
          ((string= op "or") `(h8-do-logic ,bits logior ,get ,set ,src))
          ((string= op "xor") `(h8-do-logic ,bits logxor ,get ,set ,src))
          ((string= op "and") `(h8-do-logic ,bits logand ,get ,set ,src))
          ((string= op "addx") `(h8-do-addx ,bits ,get ,set ,src))
          ((string= op "subx") `(h8-do-subx ,bits ,get ,set ,src))
          (t (error "sx-alu-form: ~S" op)))))

(defmacro sx-need-ea (m r all)
  `(when (= (mcall sx-ea-ok ,m ,r ,all) 0) (raise :illegal)))

;;; ---- MOV

(defmacro sx-move (bits value set)
  `(let ((v ,value)) (set-nzv0 ,bits v) (,@set v)))

(defmacro def-sx-movs ()
  `(progn
     ,@(loop for bits in '(8 16 32) for size in '(1 2 4)
             for s = (sx-letter bits)
             collect `(defh8 ,(sx-sym "mov.~A.ea.ea" s) (:doc "MOV <EAs>, <EAd>")
                        (sx-need-ea m r 1) (sx-need-ea m2 r2 1)
                        (let* ((s ,(sx-rd bits `(mcall sx-ea m r ,size))) (ea (mcall sx-ea m2 r2 ,size)))
                          (sx-move ,bits s ,(sx-wr bits 'ea))))
             collect `(defh8 ,(sx-sym "mov.~A.i8.ea" s) (:doc "MOV #xx:8, <EAd> (zero-extended)")
                        (sx-need-ea m r 1)
                        (let ((ea (mcall sx-ea m r ,size))) (sx-move ,bits imm ,(sx-wr bits 'ea))))
             append (loop for tag in '("pinc" "postd" "prei" "d2" "xb16" "xw16" "xl16" "xb32" "xw32" "xl32")
                          collect `(defh8 ,(sx-sym "mov.~A.rs~D.~A" s bits tag) (:doc "MOV Rs, <EAd>")
                                     ,@(sx-d2-check tag)
                                     (let ((ea ,(sx-ea-form tag 'rd size)))
                                       (sx-move ,bits ,(sx-r bits 'rs) ,(sx-wr bits 'ea)))))
             append (loop for tag in '("postd" "prei" "pdec" "d2" "xb16" "xw16" "xl16" "xb32" "xw32" "xl32")
                          collect `(defh8 ,(sx-sym "mov.~A.~A.rd~D" s tag bits) (:doc "MOV <EAs>, Rd")
                                     ,@(sx-d2-check tag)
                                     (let ((s ,(sx-rd bits (sx-ea-form tag 'rs size))))
                                       (sx-move ,bits s ,(sx-set-r bits 'rd)))))
             ;; #xx:16 or #xx:32 comes before the word with the address byte
             append (loop for (imm fetch) in (ecase bits (8 nil) (16 '((16 fetch16))) (32 '((16 fetch16) (32 fetch32))))
                          collect `(defh8 ,(sx-sym "mov.~A.i~D.ea" s imm) (:doc "MOV #xx, <EAd>")
                                     (let* ((s (mcall ,fetch)) (w (mcall fetch16))
                                            (m (ldb (byte 4 12) w)) (r (ldb (byte 4 8) w)))
                                       (when (/= (ldb (byte 8 0) w) 0) (raise :illegal))
                                       (sx-need-ea m r 1)
                                       (let ((ea (mcall sx-ea m r ,size))) (sx-move ,bits s ,(sx-wr bits 'ea))))))
             when (< bits 32)
               append (loop for tag in '("a16" "a32")
                            collect `(defh8 ,(sx-sym "mov.~A.i4.~A" s tag) (:doc "MOV #xx:4, @aa")
                                       (let ((ea ,(sx-ea-form tag 0 size))) (sx-move ,bits imm ,(sx-wr bits 'ea))))))))
(def-sx-movs)

;;; ---- MOVA with the index in memory: ERd = disp + (index << 0, 1 or 2)

(defmacro def-sx-movas ()
  `(progn
     ,@(loop for s in '("b" "w" "l") for scale in '(1 2 4)
             append (loop for (idx bits size) in '(("xb" 8 1) ("xw" 16 2))
                          append (loop for disp in '(16 32)
                                       collect `(defh8 ,(sx-sym "mova-~A.l.~A~D.ea.r332" s idx disp)
                                                    (:doc "MOVA @(d,<EAs>), ERd")
                                                  (sx-need-ea m r 1)
                                                  (let* ((x ,(sx-rd bits `(mcall sx-ea m r ,size)))
                                                         (d ,(if (= disp 16)
                                                                 '(wrap 32 (sext 16 (mcall fetch16)))
                                                                 '(mcall fetch32))))
                                                    (mcall set-r32 r3 (wrap 32 (+ d (* x ,scale)))))))))))
(def-sx-movas)

;;; ---- ADD, SUB, CMP, AND, OR, XOR with the operation in the second word

(defmacro def-sx-alu ()
  `(progn
     ,@(loop for bits in '(8 16 32) for size in '(1 2 4)
             for s = (sx-letter bits) for all = (if (= bits 32) 1 0)
             append
             (loop for (op) in *sx-alu*
                   for on-ea = (lambda (src) (sx-alu-form op bits (sx-rd bits 'ea) (sx-wr bits 'ea) src))
                   collect `(defh8 ,(sx-sym "~A.~A.rs~D.ea" op s bits) (:doc "op Rs, <EAd>")
                              (sx-need-ea m r ,all)
                              (let ((ea (mcall sx-ea m r ,size))) ,(funcall on-ea (sx-r bits 'rs))))
                   collect `(defh8 ,(sx-sym "~A.~A.ea.rd~D" op s bits) (:doc "op <EAs>, Rd")
                              (sx-need-ea m r ,all)
                              (let ((s ,(sx-rd bits `(mcall sx-ea m r ,size))))
                                ,(sx-alu-form op bits (sx-r bits 'rd) (sx-set-r bits 'rd) 's)))
                   when (< bits 32)
                     collect `(defh8 ,(sx-sym "~A.~A.ind.ea" op s) (:doc "op @ERs, <EAd>")
                                (sx-need-ea m r 1)
                                (let* ((s ,(sx-rd bits '(mcall r32 rs))) (ea (mcall sx-ea m r ,size)))
                                  ,(funcall on-ea 's)))
                   append (loop for (imm fetch) in (ecase bits
                                                     (8 nil) (16 '((16 fetch16))) (32 '((16 fetch16) (32 fetch32))))
                                collect `(defh8 ,(sx-sym "~A.~A.i~D.ea" op s imm) (:doc "op #xx, <EAd>")
                                           (sx-need-ea m r 1)
                                           (let* ((ea (mcall sx-ea m r ,size)) (s (mcall ,fetch)))
                                             ,(funcall on-ea 's))))))))
(def-sx-alu)

;;; ---- op <EAs>, <EAd>: the third word is (M, R, operation, 0) of the destination

(defmacro def-sx-alu-to-memory ()
  `(progn
     ,@(loop for bits in '(8 16 32) for size in '(1 2 4)
             for s = (sx-letter bits) for fn = (sx-sym "sx-alu-to-~A" s)
             collect `(defh8fn ,fn ((s (unsigned-byte ,bits))) (:only :h8sx)
                        (let* ((w (mcall fetch16))
                               (m (ldb (byte 4 12) w)) (r (ldb (byte 4 8) w)) (op (ldb (byte 4 4) w)))
                          (when (or (/= (ldb (byte 4 0) w) 0) (= op 0) (> op 6)) (raise :illegal))
                          (sx-need-ea m r 1)
                          (let ((ea (mcall sx-ea m r ,size)))
                            (case op
                              ,@(loop for (name n) in *sx-alu*
                                      collect `(,(if (= n 6) t n)
                                                ,(sx-alu-form name bits (sx-rd bits 'ea) (sx-wr bits 'ea) 's)))))
                          0))
             append (loop for (tag) in *sx-forms*
                          unless (and (string= tag "ind") (< bits 32))
                            collect `(defh8 ,(sx-sym "alu.~A.~A.ea" s tag) (:doc "op <EAs>, <EAd>")
                                       ,@(sx-d2-check tag)
                                       (mcall ,fn ,(sx-rd bits (sx-ea-form tag 'r size))))))))
(def-sx-alu-to-memory)

;; ADDX and SUBX memory to memory: both operands @ERn, or both @ERn-
(defmacro def-sx-addx-to-memory ()
  `(progn
     ,@(loop for bits in '(8 16 32) for size in '(1 2 4)
             append (loop for (tag mode) in '(("ind" 0) ("postd" 10))
                          collect `(defh8 ,(sx-sym "addsubx.~A.~A.~:*~A" (sx-letter bits) tag)
                                       (:doc "ADDX/SUBX <EAs>, <EAd>")
                                     (let* ((s ,(sx-rd bits (sx-ea-form tag 'r size)))
                                            (w (mcall fetch16)) (op (ldb (byte 8 0) w)) (r2 (ldb (byte 4 8) w)))
                                       (when (or (/= (ldb (byte 4 12) w) ,mode) (> r2 7) (and (/= op #x10) (/= op #x30)))
                                         (raise :illegal))
                                       (let ((ea ,(sx-ea-form tag 'r2 size)))
                                         (if (= op #x10)
                                             ,(sx-alu-form "addx" bits (sx-rd bits 'ea) (sx-wr bits 'ea) 's)
                                             ,(sx-alu-form "subx" bits (sx-rd bits 'ea) (sx-wr bits 'ea) 's)))))))))
(def-sx-addx-to-memory)

;;; ---- Operations with one memory operand: the operation word is the second word after the prefixes of @ERn
;;; ---- and @aa:8, and a later word after every other form. One table gives both.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun sx-word-pattern (name word zero)
    "opcode word WORD (0, 1) of encoding NAME: mask, match and the fields ((name width shift) ...), the fields of
the list ZERO taken as fixed zeros"
    (let* ((e (or (find name *h8300-encodings* :key #'first) (error "sx: no encoding ~S" name)))
           (str (second e)) (bar (position #\| str))
           (str (if (= word 0) (subseq str 0 bar) (subseq str (1+ bar))))
           (mask 0) (match 0) (pos 16) (fields nil) (i 0))
      (loop while (< i (length str))
            do (let* ((end (or (position #\Space str :start i) (length str))) (tok (subseq str i end))
                      (colon (position #\: tok)))
                 (cond ((= end i))
                       (colon
                        (let ((f (sx-sym "~A" (subseq tok 0 colon))) (width (parse-integer tok :start (1+ colon))))
                          (decf pos width)
                          (if (member f zero)
                              (setq mask (dpb -1 (byte width pos) mask))
                              (push (list f width pos) fields))))
                       (t (loop for c across tok
                                do (decf pos)
                                   (setq mask (dpb 1 (byte 1 pos) mask)
                                         match (dpb (if (char= c #\1) 1 0) (byte 1 pos) match)))))
                 (setq i (1+ end))))
      (unless (= pos 0) (error "sx: ~S word ~D has not 16 bits" name word))
      (values mask match (nreverse fields))))

  (defun sx-table-name (template tag)
    "TEMPLATE with @ replaced by the operand TAG, as a symbol"
    (let ((p (position #\@ template)))
      (sx-sym "~A~A~A" (subseq template 0 p) tag (subseq template (1+ p)))))

  (defun sx-address-field (name)
    "the field of word 0 of encoding NAME that holds the address register"
    (first (first (nth-value 2 (sx-word-pattern name 0 nil)))))

  (defun sx-table-bodies (bits table)
    "the DEFH8s of the table's entries under the prefix words of @ERn and @aa:8"
    (loop for (template nil word . body) in table
          append (loop for tag in '("ind" "a8")
                       for name = (and (null word) (sx-table-name template tag))
                       when (and name (find name *h8300-encodings* :key #'first))
                         collect `(defh8 ,name (:doc "op with a memory operand")
                                    (let* ((ea ,(if (string= tag "ind")
                                                    `(mcall r32 ,(sx-address-field name))
                                                    '(mcall abs8-addr abs)))
                                           (val ,(sx-rd bits 'ea)))
                                      ,@body)))))

  (defun sx-table-dispatch (table)
    "the COND clauses that find the operation of word OPW, for the classes CLS"
    (loop for (template class word . body) in table
          collect (multiple-value-bind (mask match fields)
                      (if word
                          (sx-word-pattern (first word) (second word) (cddr word))
                          (sx-word-pattern (sx-table-name template "ind") 1 nil))
                    `((and (= (logand opw ,mask) ,match) (/= (logand cls ,class) 0))
                      (let ,(loop for (f width pos) in fields collect `(,f (ldb (byte ,width ,pos) opw)))
                        ,@body)))))

  ;; classes: which operations a prefix has
  (defconstant +sx-unary+ 1)   ; NOT, NEG, EXTS, EXTU, shifts, rotates
  (defconstant +sx-imm+ 2)     ; #xx:8
  (defconstant +sx-more+ 4)    ; Rs, #xx:3, bit and bit-field operations: only @ERn and @aa
  (defconstant +sx-carry+ 8)   ; ADDX, SUBX

  (defun sx-unary-table (bits)
    (let ((s (sx-letter bits)) (get 'val) (set (sx-wr bits 'ea)))
      (flet ((entry (op count form)
               ;; the word is that of the register form with register field 0
               (let ((tag (if count (format nil "c~D." count) "")))
                 (list (format nil "~A.~A.~A@" op s tag) +sx-unary+
                       (and (= bits 32)
                            (if count
                                (list (sx-sym "~A.~A.~Ard~D" op s tag bits) 0 'rd)
                                (list (sx-sym "~A.~A.rs~D" op s bits) 0 'rs)))
                       form))))
        (append
         (list (entry "not" nil `(let ((v (wrap ,bits (lognot val)))) (set-nzv0 ,bits v) (,@set v)))
               (entry "neg" nil `(h8-do-sub ,bits 0 ,set val)))
         (when (= bits 16)
           (list (entry "exts" nil `(let ((v (wrap 16 (sext 8 (ldb (byte 8 0) val))))) (set-nzv0 16 v) (,@set v)))
                 (entry "extu" nil `(let ((v (ldb (byte 8 0) val))) (set-nzv0 16 v) (,@set v)))))
         (when (= bits 32)
           (list (entry "exts" nil `(let ((v (wrap 32 (sext 16 (ldb (byte 16 0) val))))) (set-nzv0 32 v) (,@set v)))
                 (entry "extu" nil `(let ((v (ldb (byte 16 0) val))) (set-nzv0 32 v) (,@set v)))
                 (entry "exts" 2 `(let ((v (wrap 32 (sext 8 (ldb (byte 8 0) val))))) (set-nzv0 32 v) (,@set v)))
                 (entry "extu" 2 `(let ((v (ldb (byte 8 0) val))) (set-nzv0 32 v) (,@set v)))))
         (loop for op in '("shal" "shar" "rotl" "rotr" "rotxl" "rotxr" "shll" "shlr")
               append (loop for n in (append '(1 2)
                                             (when (member op '("shll" "shlr") :test #'string=)
                                               (ecase bits (8 '(4)) (16 '(4 8)) (32 '(4 8 16)))))
                            collect (entry op (and (> n 1) n) `(,(sx-sym "h8-do-~A" op) ,bits ,get ,set ,n))))))))

  (defun sx-binary-entry (op bits template class word src &optional setup)
    `(,template ,class ,word
      ,@setup
      ,(sx-alu-form op bits 'val (sx-wr bits 'ea) src)))

  (defparameter *sx-bit-ops*
    ;; BSET, BCLR if the Z flag says so; BSTZ, BISTZ store Z or its inverse
    (append
     (loop for (op set) in '(("bset" t) ("bclr" nil))
           append (loop for (cc z) in '(("eq" 1) ("ne" 0))
                        append (loop for (src bit) in '(("i3" imm) ("rs8" (logand (mcall r8 rs) 7)))
                                     collect `(,(format nil "~A-~A.~A.@" op cc src) ,+sx-more+ nil
                                               (when (= (reg-field ccr z) ,z)
                                                 (let ((b (ash 1 ,bit)))
                                                   (mcall wr8 ea ,(if set '(logior val b) '(logandc2 val b)))))))))
     (loop for (op inv) in '(("bstz" 0) ("bistz" 1))
           collect `(,(format nil "~A.i3.@" op) ,+sx-more+ nil
                     (mcall wr8 ea (dpb (logxor (reg-field ccr z) ,inv) (byte 1 imm) val))))
     ;; BFST: Rs, right-aligned, into the bits of the mask #xx:8
     `(("bfst.rs8.i8.@" ,+sx-more+ nil
        (let ((low (ctz 8 imm)))
          (mcall wr8 ea (logior (logandc2 val imm) (logand (wrap 8 (ash (mcall r8 rs) low)) imm))))))))

  (defparameter *sx-rmw8*
    (append (sx-unary-table 8)
            (loop for (op) in (append *sx-alu* '(("addx") ("subx")))
                  for x = (member op '("addx" "subx") :test #'string=)
                  collect (sx-binary-entry op 8 (format nil "~A.b.i8.@" op) (if x +sx-carry+ +sx-imm+) nil 'imm)
                  collect (sx-binary-entry op 8 (format nil "~A.b.rs8.@" op) (if x +sx-carry+ +sx-more+) nil
                                           '(mcall r8 rs)))
            *sx-bit-ops*))

  (defparameter *sx-rmw16*
    (append (sx-unary-table 16)
            (loop for op in '("add" "sub" "cmp")
                  collect (sx-binary-entry op 16 (format nil "~A.w.i3nz.@" op) +sx-more+ nil 'imm
                                           '((when (= imm 0) (raise :illegal)))))
            (loop for (op) in *sx-alu*
                  collect (sx-binary-entry op 16 (format nil "~A.w.rs16.@" op) +sx-more+ nil '(mcall r16 rs)))
            (loop for op in '("addx" "subx")
                  collect (sx-binary-entry op 16 (format nil "~A.w.rs16.@" op) +sx-carry+ nil '(mcall r16 rs))
                  collect (sx-binary-entry op 16 (format nil "~A.w.i16.@" op) +sx-carry+ nil '(mcall fetch16)))))

  (defparameter *sx-rmw32*
    (append (sx-unary-table 32)
            (loop for op in '("addx" "subx")
                  collect (sx-binary-entry op 32 "" +sx-carry+ (list (sx-sym "~A.l.rs32.rd32" op) 1 'rd) '(mcall r32 rs))
                  collect (sx-binary-entry op 32 "" +sx-carry+ (list (sx-sym "~A.l.i32.rd32" op) 1 'rd)
                                           '(mcall fetch32)))))

  ;; the memory operand is the source
  (defparameter *sx-load8*
    (append
     (loop for (op) in (append *sx-alu* '(("addx") ("subx")))
           for x = (member op '("addx" "subx") :test #'string=)
           collect `(,(format nil "~A.b.@.rd8" op) ,(if x +sx-carry+ +sx-more+) nil
                     ,(sx-alu-form op 8 '(mcall r8 rd) '(mcall set-r8 rd) 'val)))
     ;; BFLD: the bits of the mask #xx:8, right-aligned
     `(("bfld.i8.@.r38" ,+sx-more+ nil
        (mcall set-r8 r3 (ash (logand val imm) (- (ctz 8 imm))))))
     (loop for (cc bit) in '(("bc" 0) ("bs" 1))
           collect `(,(format nil "bra-~A.i3.@.r8" cc) ,+sx-more+ nil
                     (when (= (bit-at val imm) ,bit)
                       (branch-now (addr-mask (wrap 32 (+ (h8-npc cpu) (sext 8 disp)))))))
           collect `(,(format nil "bra-~A.i3.@.r16" cc) ,+sx-more+ nil
                     (let ((d (sext 16 (mcall fetch16))))
                       (when (= (bit-at val imm) ,bit)
                         (branch-now (addr-mask (wrap 32 (+ (h8-npc cpu) d)))))))
           collect `(,(format nil "bsr-~A.i3.@.r16" cc) ,+sx-more+ nil
                     (let ((d (sext 16 (mcall fetch16))))
                       (when (= (bit-at val imm) ,bit)
                         (mcall push-pc (h8-npc cpu))
                         (branch-now (addr-mask (wrap 32 (+ (h8-npc cpu) d)))))))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *sx-load16*
    (append
     (loop for (op) in *sx-alu*
           collect `(,(format nil "~A.w.@.rd16" op) ,+sx-more+ nil
                     ,(sx-alu-form op 16 '(mcall r16 rd) '(mcall set-r16 rd) 'val)))
     (loop for op in '("addx" "subx")
           collect `(,(format nil "~A.w.@.rd16" op) ,+sx-carry+ nil
                     ,(sx-alu-form op 16 '(mcall r16 rd) '(mcall set-r16 rd) 'val)))))

  (defparameter *sx-load32*
    (loop for op in '("addx" "subx")
          collect `("" ,+sx-carry+ (,(sx-sym "~A.l.rs32.rd32" op) 1 rs)
                    ,(sx-alu-form op 32 '(mcall r32 rd) '(mcall set-r32 rd) 'val)))))

(defmacro def-sx-table (fn bits table)
  "(FN ea opw cls): do operation word OPW on the operand at EA; and the two-word forms of TABLE"
  (let ((entries (symbol-value table)))
    `(progn
       (defh8fn ,fn ((ea (unsigned-byte 32)) (opw (unsigned-byte 16)) (cls (unsigned-byte 32))) (:only :h8sx)
         (let ((val ,(sx-rd bits 'ea)))
           (cond ,@(sx-table-dispatch entries)
                 (t (raise :illegal)))
           0))
       ,@(sx-table-bodies bits entries))))

(def-sx-table sx-rmw-b 8 *sx-rmw8*)
(def-sx-table sx-rmw-w 16 *sx-rmw16*)
(def-sx-table sx-rmw-l 32 *sx-rmw32*)
(def-sx-table sx-load-b 8 *sx-load8*)
(def-sx-table sx-load-w 16 *sx-load16*)
(def-sx-table sx-load-l 32 *sx-load32*)

(defmacro def-sx-memory-operand ()
  (flet ((def (name fn tag size cls)
           `(defh8 ,name (:doc "op with a memory operand, the operation in a later word")
              ,@(sx-d2-check tag)
              (let* ((ea ,(sx-ea-form tag 'r size)) (opw (mcall fetch16)))
                (mcall ,fn ea opw ,cls)))))
    `(progn
       ,@(loop for bits in '(8 16 32) for size in '(1 2 4)
               for s = (sx-letter bits) for fn = (sx-sym "sx-rmw-~A" s) for load = (sx-sym "sx-load-~A" s)
               append (loop for (tag) in *sx-forms*
                            for name = (sx-sym "rmw.~A.~A" s tag)
                            when (find name *h8300-encodings* :key #'first)
                              collect (def name fn tag size
                                        (logior +sx-unary+
                                                (if (= bits 8) +sx-imm+ 0)
                                                (if (and (= bits 8) (string= tag "postd")) +sx-carry+ 0)
                                                (if (and (= bits 16) (member tag '("a16" "a32") :test #'string=))
                                                    +sx-more+ 0))))
               append (loop for tag in '("ind" "postd")
                            for rmwx = (sx-sym "rmwx.~A.~A" s tag) for loadx = (sx-sym "addsubx.~A.~A.rd" s tag)
                            when (find rmwx *h8300-encodings* :key #'first)
                              collect (def rmwx fn tag size +sx-carry+)
                            when (find loadx *h8300-encodings* :key #'first)
                              collect (def loadx load tag size +sx-carry+)))
       ,(def 'alu.w.a16.rd16 'sx-load-w "a16" 2 +sx-more+)
       ,(def 'alu.w.a32.rd16 'sx-load-w "a32" 2 +sx-more+))))
(def-sx-memory-operand)
