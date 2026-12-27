;;;; shortwords.lisp - an EVEX form's shorter word: the VEX form of the same instruction, from the description, proved.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; AVX-512 gives most of AVX's instructions a second encoding: 62h, three more prefix bytes, and what they can
;;;; say (registers 16 to 31, an opmask, a broadcast, a rounding). Where an instruction says none of it, VEX's
;;;; two or three bytes give the same instruction, one or two bytes shorter ([SDM] Vol. 2A, 2.3 and 2.7). A plan
;;;; names an EVEX form for what the host's registers may need; whoever writes the code knows the registers.
;;;;
;;;; (x86-short-words) -> the pairs ((EVEX form VEX form . operands) ...), and the EVEX forms with none
;;;; ((form . why) ...). OPERANDS is :all, or :registers where the VEX form takes no memory (a shift by an immediate).
;;;; A pair is two forms of the x86 description (src/isa/x86/gen), of which all of this holds:
;;;;   - one opcode: the map, the prefix (pp), the opcode byte, W (a VEX form that ignores it takes both), the
;;;;     ModRM digit and the immediate are the same, so the bytes after the opcode are too;
;;;;   - one length, 128 bits (or scalar) or 256, and no rounding of the EVEX form's own (EVEX.b). The description's
;;;;     EVEX forms have no opmask and no broadcast. Both forms clear a vector register above what they write
;;;;     (src/isa/x86/README.md: a VEX or EVEX write clears the upper bits);
;;;;   - the same operands: place, class, width, access and memory width, and the same rule for a memory
;;;;     operand's alignment (X86-UNALIGNED-MEMORY-P), so that the same accesses fault; or, for :registers, the
;;;;     same but for the memory the VEX form does not take;
;;;;   - the same semantics for every input: written alike, or proved (PROVE-SAME) from their tiles;
;;;;   - no CPU feature beyond the EVEX form's own and *X86-SHORT-WORD-FEATURES*: AVX-VNNI's VPDPBUSD is
;;;;     AVX512-VNNI's in VEX, and a CPU may have one and not the other.
;;;; Read by the recompiler's x86-64 layer (src/rec/emitx86.lisp, REC-SHORT-FORM). The proofs are isel's (its package,
;;;; its prover and its x86 tiles), so the file is listed after them, by who reads it (src/rec/files.cmake) and not with
;;;; the description (files.cmake): no plan search asks for a word's length, and a file they load names their cache.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(x86-short-words x86-short-imm8-words *x86-short-word-features*))

  (defparameter *x86-short-word-features* '(:avx :avx2 :fma :f16c)
    "the CPU features a pair's VEX form may ask beyond its EVEX form's, x86-64-v3's: who writes the short words asks
     for all of them at once, so one that a CPU with AVX-512 may lack (AES) would take every short word away there")

  (defun x86-word-field (name e)
    "the field NAME (*X86-ENC-FIELDS*) of the encoding word E"
    (destructuring-bind (width pos) (isa.x86::x86-enc-field name) (ldb (byte width pos) e)))

  (defun x86-word-opcode (e)
    "what the encoding word E says besides its prefix's own bits (VEX or EVEX, W)"
    (flet ((f (name) (x86-word-field name e)))
      (mapcar #'f '(isa.x86::vexl isa.x86::map isa.x86::pp isa.x86::opc isa.x86::modrm isa.x86::extra isa.x86::imm isa.x86::imm2
                    isa.x86::is4 isa.x86::regcls isa.x86::rmcls isa.x86::vvvvcls))))

  (defun x86-word-opcode-no-pp (e)
    "X86-WORD-OPCODE without the mandatory prefix PP: catches EVEX forms (such as VMOVDQU8/16, F2) whose unmasked
     VEX equivalent (VMOVDQU, F3) carries another PP; still proved semantically identical by X86-WORD-SAME"
    (flet ((f (name) (x86-word-field name e)))
      (mapcar #'f '(isa.x86::vexl isa.x86::map isa.x86::opc isa.x86::modrm isa.x86::extra isa.x86::imm isa.x86::imm2
                    isa.x86::is4 isa.x86::regcls isa.x86::rmcls isa.x86::vvvvcls))))

  (defun x86-word-operands (a b)
    "what the forms A and B share of their operands, their names aside: :all, with the same faults on a memory
     one; :registers, where A's r/m may be memory and B's is a register alone; or nil"
    (flet ((ops (f) (mapcar #'cdr (isa.x86:x86f-operands f)))
           (bare (ops) (mapcar (lambda (o) (let ((k (position :mem o))) (if k (append (subseq o 0 k) (nthcdr (+ k 2) o)) o))) ops)))
      (let ((oa (ops a)) (ob (ops b)))
        (cond ((equal oa ob) (and (eq (and (x86-unaligned-memory-p a) t) (and (x86-unaligned-memory-p b) t)) :all))
              ((and (equal (bare oa) ob) (= 0 (x86-word-field 'isa.x86::rmmem (isa.x86:x86f-enc a)))) :registers)))))

  (defvar *x86-word-tiles* nil "form name -> its register tile, while X86-SHORT-WORDS-1 works")

  (defun x86-word-tile-table ()
    "form name -> its register tile (X86-TILES)"
    (let ((h (make-hash-table :test 'eq)))
      (dolist (tl (x86-tiles) h)
        (let ((op (getf tl :op)))
          (when (and (symbolp op) (null (getf tl :mem)) (null (gethash op h))) (setf (gethash op h) tl))))))

  (defun x86-word-same (a b)
    "are the forms A and B the same instruction? :same, :differs (refuted, or not proved), or :unread (a part of
     the semantics the description could not read, or no tile to compare)"
    (cond ((or (isa.x86:x86f-unread a) (isa.x86:x86f-unread b)) :unread)
          ((and (equal (isa.x86:x86f-body a) (isa.x86:x86f-body b))
                (equal (mapcar #'car (isa.x86:x86f-operands a)) (mapcar #'car (isa.x86:x86f-operands b))))
           :same)
          (t (let ((ta (gethash (isa.x86:x86f-name a) *x86-word-tiles*)) (tb (gethash (isa.x86:x86f-name b) *x86-word-tiles*)))
               (cond ((not (and ta tb)) :unread)
                     ((not (and (equal (getf ta :okinds) (getf tb :okinds)) (eq (getf ta :rkind) (getf tb :rkind)))) :differs)
                     (t (let* ((ps (getf ta :params))
                               (body (getf ta :body))
                               (other (sublis (mapcar #'cons (getf tb :params) ps) (getf tb :body)))
                               (vecs (loop for p in ps for k in (getf ta :okinds)
                                           for w = (case k (:v128 128) (:v256 256))
                                           when w collect (cons p w)))
                               (slots (loop for (p) in vecs collect (cons p (list :slot p))))
                               (imm (x86-word-field 'isa.x86::imm (isa.x86:x86f-enc a))))
                          (if (or (equal (simp body) (simp other))
                                  (eq :proved
                                      (car (prove-same (sublis slots body) (sublis slots other) :isa nil
                                                       :slots vecs
                                                       :fields (loop for p in ps for k in (getf ta :okinds)
                                                                     unless (assoc p vecs)
                                                                       collect (cons p (if (eq k :i64) 64 (* 8 imm))))))))
                              :same
                              :differs))))))))

  (defun x86-short-word (f twins)
    "(VEX form . :all or :registers), the form of TWINS (X86-WORD-OPCODE's) that is the EVEX form F with those
     operands; or nil and why there is none"
    (let ((e (isa.x86:x86f-enc f)) (why "no VEX form has its opcode"))
      (flet ((w (e) (x86-word-field 'isa.x86::vexw e)) (wig (e) (= 1 (x86-word-field 'isa.x86::wig e))))
        (cond ((/= 0 (x86-word-field 'isa.x86::evexb e)) (values nil "its rounding is in the word"))
              ((> (isa.x86:x86f-vlen f) 256) (values nil "it is longer than 256 bits"))
              (t (dolist (v twins (values nil why))
                   (let ((ve (isa.x86:x86f-enc v)) (operands (x86-word-operands f v)))
                     (cond ((not (or (wig ve) (wig e) (= (w e) (w ve)))) nil)
                           ((not operands) (setq why "the VEX form has other operands"))
                           ((set-difference (isa.x86:x86f-cpuid v)
                                            (append (isa.x86:x86f-cpuid f) *x86-short-word-features*))
                            (setq why "the VEX form asks for a CPU feature of its own"))
                           (t (let ((same (x86-word-same f v)))
                                (when (eq same :same) (return (values (cons (isa.x86:x86f-name v) operands) nil)))
                                (setq why (if (eq same :differs)
                                              "the VEX form is another instruction"
                                              "its semantics cannot be compared"))))))))))))

  (defun x86-short-words-1 (forms)
    "X86-SHORT-WORDS of FORMS, worked out"
    (let ((twins (make-hash-table :test 'equal)) (twins-no-pp (make-hash-table :test 'equal))
          (pairs nil) (left nil) (*x86-word-tiles* (x86-word-tile-table)))
      (dolist (f forms)
        (let ((e (isa.x86:x86f-enc f)))
          (when (= 1 (x86-word-field 'isa.x86::vex e))
            (push f (gethash (x86-word-opcode e) twins))
            (push f (gethash (x86-word-opcode-no-pp e) twins-no-pp)))))
      (dolist (f forms (list (nreverse pairs) (nreverse left)))
        (let ((e (isa.x86:x86f-enc f)))
          (when (= 1 (x86-word-field 'isa.x86::evex e))
            (multiple-value-bind (v why) (x86-short-word f (gethash (x86-word-opcode e) twins))
              (unless v
                (let ((alt (remove-if (lambda (c) (member c (gethash (x86-word-opcode e) twins)))
                                      (gethash (x86-word-opcode-no-pp e) twins-no-pp))))
                  (when alt
                    (multiple-value-bind (v2 why2) (x86-short-word f alt)
                      (when v2 (setq v v2 why why2))))))
              (if v (push (cons (isa.x86:x86f-name f) v) pairs) (push (cons (isa.x86:x86f-name f) why) left))))))))

  (defun x86-imm8-shape (e)
    "encoding shape shared by a 32-bit immediate form and its sign-extended imm8 twin"
    (flet ((f (name) (x86-word-field name e)))
      (mapcar #'f '(isa.x86::modrm isa.x86::extra isa.x86::plusr isa.x86::rmmem isa.x86::rmreg
                    isa.x86::regcls isa.x86::rmcls isa.x86::rexw isa.x86::p66 isa.x86::rep isa.x86::byte))))

  (defun x86-imm8-operands-match-p (a b)
    "do forms A (imm32) and B (sign-extended imm8) have identical operands except A's 32-bit immediate vs B's
     sign-extended 8-bit immediate at the same operand width (32 or 64)?"
    (let ((oa (isa.x86:x86f-operands a)) (ob (isa.x86:x86f-operands b))
          (w (isa.x86:x86f-opsize a)) (saw-imm nil))
      (and (member w '(32 64)) (eql w (isa.x86:x86f-opsize b)) (= (length oa) (length ob))
           (every (lambda (x y)
                    (if (and (eq (second x) :imm) (eq (second y) :imm))
                        (and (not saw-imm)
                             (setq saw-imm t)
                             (eq (first x) (first y)) (eq (third x) 'isa.x86::imm) (eq (third y) 'isa.x86::imm)
                             (eql (fourth x) 32) (eql (fourth y) 8)
                             (eq (fifth x) :r) (eq (fifth y) :r)
                             (equal (nthcdr 5 y) (list :sext w))
                             (or (null (nthcdr 5 x)) (equal (nthcdr 5 x) (list :sext w))))
                        (equal x y)))
                  oa ob)
           saw-imm)))

  (defvar *x86-short-imm8-words* nil "(how many forms . ((long . short) ...))")

  (defun x86-short-imm8-words ()
    "legacy imm32 forms whose description defines a shorter sign-extended imm8 twin with identical semantics
     (such as 81 /r -> 83 /r, 69 /r -> 6B /r, 68 -> 6A), proved from the forms' bodies -> ((LONG . SHORT) ...)"
    (let ((forms (isa.x86::x86-form-list)))
      (unless (eql (car *x86-short-imm8-words*) (length forms))
        (let ((by-shape (make-hash-table :test 'equal)) (pairs nil))
          (dolist (f forms)
            (let ((e (isa.x86:x86f-enc f)))
              (when (and (= 0 (x86-word-field 'isa.x86::evex e)) (= 0 (x86-word-field 'isa.x86::vex e))
                         (= 1 (x86-word-field 'isa.x86::imm e)) (= 0 (x86-word-field 'isa.x86::imm2 e))
                         (null (isa.x86:x86f-unread f)) (isa.x86:x86f-body f))
                (push f (gethash (x86-imm8-shape e) by-shape)))))
          (dolist (f forms)
            (let ((e (isa.x86:x86f-enc f)))
              (when (and (= 0 (x86-word-field 'isa.x86::evex e)) (= 0 (x86-word-field 'isa.x86::vex e))
                         (= 4 (x86-word-field 'isa.x86::imm e)) (= 0 (x86-word-field 'isa.x86::imm2 e))
                         (null (isa.x86:x86f-unread f)) (isa.x86:x86f-body f))
                (let ((twin (find-if (lambda (s)
                                       (and (x86-imm8-operands-match-p f s)
                                            (null (set-difference (isa.x86:x86f-cpuid s) (isa.x86:x86f-cpuid f)))
                                            (equal (isa.x86:x86f-body f) (isa.x86:x86f-body s))
                                            (< (isa.x86::x86-form-size 'isa.x86::x86 (isa.x86:x86f-name s))
                                               (isa.x86::x86-form-size 'isa.x86::x86 (isa.x86:x86f-name f)))))
                                     (gethash (x86-imm8-shape e) by-shape))))
                  (when twin (push (cons (isa.x86:x86f-name f) (isa.x86:x86f-name twin)) pairs))))))
          (setq *x86-short-imm8-words* (cons (length forms) (nreverse pairs)))))
      (cdr *x86-short-imm8-words*)))

  (defvar *x86-short-words* nil "(how many forms . X86-SHORT-WORDS-1's result), the last ones asked")

  (defun x86-short-words ()
    "the EVEX forms' VEX words: the pairs ((EVEX VEX . operands) ...), and the forms that have none ((EVEX . why) ...)"
    (let ((forms (isa.x86::x86-form-list)))
      (unless (eql (car *x86-short-words*) (length forms))
        (setq *x86-short-words*
              (cons (length forms)
                    (core:cached-search-eval
                     "x86-short-words"
                     ;; a form has a tile, which its proof needs, where the build's CPU runs it and its cost model prices it
                     ;; (X86-TILE): what one build proves is not what another does
                     (list :v5 *x86-short-word-features*
                           (loop for f in forms for e = (isa.x86:x86f-enc f)
                                 when (or (= 1 (x86-word-field 'isa.x86::evex e)) (= 1 (x86-word-field 'isa.x86::vex e)))
                                   collect (list (isa.x86:x86f-name f) e (isa.x86:x86f-operands f)
                                                 (isa.x86:x86f-cpuid f) (isa.x86:x86f-unread f)
                                                 (isa.x86:x86f-body f)
                                                 (and (isa.x86:x86-form-host-p f)
                                                      (isa.x86::x86-form-cost-units (isa.x86:x86f-name f)) t))))
                     (lambda () (x86-short-words-1 forms))))))
      (values (second *x86-short-words*) (third *x86-short-words*)))))
