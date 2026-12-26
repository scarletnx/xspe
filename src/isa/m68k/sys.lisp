;;;; sys.lisp - the 680x0 system instructions: MOVEC MOVES, CAS CAS2, MOVE16, the cache instructions, CPU32 TBL*.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [M68000PM] chapter 4 and 6, [MC68040UM] 9, [MC68060UM] 4.
;;;;
;;;; MOVEC's control registers by model [M68000PM] "MOVEC" table:
;;;;   all (68010, CPU32 and later)   000 SFC  001 DFC  800 USP  801 VBR
;;;;   68020, 68030                    002 CACR 802 CAAR 803 MSP 804 ISP
;;;;   68040                           002 CACR 003 TC 004 ITT0 005 ITT1
;;;;                                   006 DTT0 007 DTT1 803 MSP 804 ISP
;;;;                                   805 MMUSR 806 URP 807 SRP
;;;;   68060                           002 CACR 003 TC 004-007 the TTs
;;;;                                   008 BUSCR 806 URP 807 SRP 808 PCR
;;;; The 68EC040 has no TC, MMUSR, URP and SRP, the 68EC060 no TC, URP and
;;;; SRP *(unverified: [MC68040UM] B, [MC68060UM] appendix A describe
;;;; the EC parts' TTs as their access control registers)*. Another number
;;;; is an illegal instruction. CACR keeps the model's bits (:cacr-mask);
;;;; SFC and DFC their three bits; the 68060's PCR its writable bits 7-0
;;;; (bits 31-8 the revision, read only *(unverified)*).
;;;;
;;;; The caches are not modelled: memory is coherent, so CINV and CPUSH,
;;;; and the cache bits of CACR, change no state. Gap: a copyback line that
;;;; CINV discards without a push keeps its data here.

(in-package :isa.m68k)

;; the model's control register numbers (header)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun m68k-cregs (env)
    (if (env-model-has env :coldfire)
        ;; ColdFire control registers ([CFPRM] Table 1-4):
        ;; CACR(#x002), ACR0(#x004), ACR1(#x005), VBR(#x801), OTHER_A7(#x800),
        ;; ROMBAR0(#xC00), ROMBAR1(#xC01), RAMBAR0(#xC04), RAMBAR1(#xC05), MBAR(#xC0F);
        ;; ISA_B adds ACR2(#x006), ACR3(#x007); V4e adds ASID(#x003), MMUBAR(#x008),
        ;; MPCR(#xC0C), EDRAMBAR(#xC0D), SECMBAR(#xC0E) *(unverified for MPCR..SECMBAR)*.
        (append '(#x002 #x004 #x005 #x800 #x801 #xC00 #xC01 #xC04 #xC05 #xC0F)
                (when (env-model-has env :cf-isa-b) '(#x006 #x007))
                (when (env-model-has env :cf-mmu) '(#x003 #x008 #xC0C #xC0D #xC0E)))
        (let ((mmu (env-model-prop env :mmu)) (frames (env-model-prop env :frames)))
          (append '(#x000 #x001 #x800 #x801)
                  (when (= (env-model-prop env :level) 2) '(#x002))
                  (when (env-model-has env :caar) '(#x802))
                  (when (env-model-has env :msp) '(#x803 #x804))
                  (when (member mmu '(:68040 :68060)) '(#x003 #x806 #x807))
                  (when (member frames '(:m68040 :m68060)) '(#x004 #x005 #x006 #x007))
                  (when (eq mmu :68040) '(#x805))
                  (when (eq frames :m68060) '(#x008 #x808)))))))

;; does the model have control register NUM?
(defmacro creg-p (num &environment env)
  `(case ,num (,(m68k-cregs env) t) (t nil)))

(defm68k movec.creg.r (:doc "MOVEC Rc,Rn (privileged)")
  (supervisor-only
    (if (not (creg-p creg))
        (raise :illegal)
        (let ((v (case creg
                   (#x000 (reg sfc)) (#x001 (reg dfc)) (#x002 (reg cacr))
                   (#x003 (m68k-tc cpu)) (#x004 (m68k-itt0 cpu)) (#x005 (m68k-itt1 cpu))
                   (#x006 (m68k-dtt0 cpu)) (#x007 (m68k-dtt1 cpu)) (#x008 (m68k-buscr cpu))
                   (#x800 (reg usp)) (#x801 (reg vbr)) (#x802 (reg caar))
                   (#x803 (mode-sp :msp)) (#x804 (mode-sp :isp))
                   (#x805 (m68k-mmusr cpu)) (#x806 (m68k-urp cpu)) (#x807 (wrap 32 (m68k-srp cpu)))
                   (t (m68k-pcr cpu)))))
          (if (= (bit-at r1 3) 1) (set-reg a (wrap 3 r1) v) (set-reg d (wrap 3 r1) v))))))

(defm68k movec.r.creg (:doc "MOVEC Rn,Rc (privileged)")
  (supervisor-only
    (if (not (creg-p creg))
        (raise :illegal)
        (let ((v (if (= (bit-at r1 3) 1) (reg a (wrap 3 r1)) (reg d (wrap 3 r1)))))
          (case creg
            (#x000 (set-reg sfc (wrap 3 v))) (#x001 (set-reg dfc (wrap 3 v)))
            (#x002 (set-reg cacr (logand v (model-value :cacr-mask))))
            (#x003 (feature-case
                     (:coldfire (setf (m68k-asid cpu) (wrap 8 v)))
                     (t (setf (m68k-tc cpu) (wrap 16 v)))))
            (#x004 (setf (m68k-itt0 cpu) v)) (#x005 (setf (m68k-itt1 cpu) v))
            (#x006 (setf (m68k-dtt0 cpu) v)) (#x007 (setf (m68k-dtt1 cpu) v))
            (#x008 (feature-case
                     (:coldfire (setf (m68k-mmubar cpu) v))
                     (t (setf (m68k-buscr cpu) v))))
            (#x800 (set-reg usp v)) (#x801 (set-reg vbr v)) (#x802 (set-reg caar v))
            (#x803 (set-mode-sp :msp v)) (#x804 (set-mode-sp :isp v))
            (#x805 (setf (m68k-mmusr cpu) v))
            (#x806 (setf (m68k-urp cpu) (logand v #xFFFFFE00)))
            (#x807 (setf (m68k-srp cpu) (logand v #xFFFFFE00)))
            (#xC00 (setf (m68k-rombar0 cpu) v)) (#xC01 (setf (m68k-rombar1 cpu) v))
            (#xC04 (setf (m68k-rambar0 cpu) v)) (#xC05 (setf (m68k-rambar1 cpu) v))
            (#xC0C (setf (m68k-mpcr cpu) v)) (#xC0D (setf (m68k-edrambar cpu) v))
            (#xC0E (setf (m68k-secmbar cpu) v)) (#xC0F (setf (m68k-mbar cpu) v))
            (t (setf (m68k-pcr cpu) (logior (logand (m68k-pcr cpu) #xFFFFFF00) (wrap 8 v)))))))))

;; MOVES (68010 and later, privileged): an access in the address space of
;; SFC (read) or DFC (write); an address register is written whole, a
;; byte or word sign-extended
(defm68k* (movesb.ea.r movesw.ea.r movesl.ea.r)
  (:doc "MOVES <ea>,Rn")
  (supervisor-only
    (with-ea (loc ea (ash sz -3))
      (let ((v (rd-fc sz (loc-val loc) (wrap 3 (reg sfc)))))
        (if (= (bit-at r1 3) 1)
            (set-reg a (wrap 3 r1) (wrap 32 (sext sz v)))
            (set-dn sz (wrap 3 r1) v))))))
(defm68k* (movesb.r.ea movesw.r.ea movesl.r.ea)
  (:doc "MOVES Rn,<ea>")
  (supervisor-only
    (let ((v (wrap sz (if (= (bit-at r1 3) 1) (reg a (wrap 3 r1)) (reg d (wrap 3 r1))))))
      (with-ea (loc ea (ash sz -3))
        (wr-fc sz (loc-val loc) v (wrap 3 (reg dfc)))))))

;;; ---- CAS CAS2 (68020 and later, not the CPU32) ---------------------------------
;;;
;;; CAS Dc,Du,<ea>: the operand compared with Dc (the codes of CMP); equal:
;;; Du written to it, else it is loaded into Dc. One indivisible
;;; read-modify-write. The 68060 traps a misaligned word or long operand,
;;; and CAS2 always, to its unimplemented integer handler [MC68060UM] 4.

(defm68k* (casb.d.d.ea casw.d.d.ea casl.d.d.ea)
  (:doc "CAS Dc,Du,<ea>")
  (with-ea (loc ea (ash sz -3))
    (if (and (model-has :unimp-int) (> sz 8) (/= (logand (loc-val loc) 1) 0))
        (raise :unimplemented-int)
        (let ((v (loc-read sz loc)) (c (wrap sz (reg d d3))))
          (ccr-cmp sz c v)
          (if (= v c)
              (loc-write sz loc (wrap sz (reg d d2)))
              (set-dn sz d3 v))))))

;; CAS2 Dc1:Dc2,Du1:Du2,(Rn1):(Rn2): both compared; both equal: both
;; updated, else both loaded (Dc1 first: Dc2 wins when they are the same)
;; [M68000PM] "CAS2". The third opcode word holds Rn2, Du2, Dc2.
(defm68k* (cas2w.d.d.d.d.ri.ri cas2l.d.d.d.d.ri.ri)
  (:doc "CAS2 Dc1:Dc2,Du1:Du2,(Rn1):(Rn2)")
  (feature-case
    (:unimp-int (raise :unimplemented-int))
    (t
     (let* ((w2 (next-word))
            (a1 (if (= (bit-at r1 3) 1) (reg a (wrap 3 r1)) (reg d (wrap 3 r1))))
            (r2 (bit-field w2 12 4))
            (a2 (if (= (bit-at r2 3) 1) (reg a (wrap 3 r2)) (reg d (wrap 3 r2))))
            (du2 (bit-field w2 6 3)) (dc2 (bit-field w2 0 3))
            (v1 (rd sz a1)) (v2 (rd sz a2))
            (c1 (wrap sz (reg d d3))) (c2 (wrap sz (reg d dc2))))
       (if (/= v1 c1)
           (ccr-cmp sz c1 v1)
           (ccr-cmp sz c2 v2))
       (if (and (= v1 c1) (= v2 c2))
           (progn (wr sz a1 (wrap sz (reg d d2)))
                  (wr sz a2 (wrap sz (reg d du2))))
           (progn (set-dn sz d3 v1)
                  (set-dn sz dc2 v2)))))))

;;; ---- MOVE16 (68040, 68060) ---------------------------------------------------------
;;;
;;; A 16-byte line from one address to another, both taken modulo 16 (bits
;;; 3-0 ignored); (An)+ steps by 16 [MC68040UM] "MOVE16".

(defmacro move16 (from to)
  `(let ((s (logand ,from #xFFFFFFF0)) (dst (logand ,to #xFFFFFFF0)))
     (let ((w0 (rd 32 s)) (w1 (rd 32 (+ s 4))) (w2 (rd 32 (+ s 8))) (w3 (rd 32 (+ s 12))))
       (wr 32 dst w0) (wr 32 (+ dst 4) w1) (wr 32 (+ dst 8) w2) (wr 32 (+ dst 12) w3))))

(defm68k move16.pi.pi (:doc "MOVE16 (Ax)+,(Ay)+")
  (let ((s (reg a ay)) (dst (reg a a1)))
    (move16 s dst)
    (set-reg a ay (wrap 32 (+ s 16)))
    (set-reg a a1 (wrap 32 (+ (reg a a1) 16)))))
(defm68k move16.pi.abs (:doc "MOVE16 (Ay)+,(xxx).L")
  (let ((to (next-long)) (s (reg a ay)))
    (move16 s to)
    (set-reg a ay (wrap 32 (+ s 16)))))
(defm68k move16.abs.pi (:doc "MOVE16 (xxx).L,(Ay)+")
  (let ((from (next-long)) (dst (reg a ay)))
    (move16 from dst)
    (set-reg a ay (wrap 32 (+ dst 16)))))
(defm68k move16.ai.abs (:doc "MOVE16 (Ay),(xxx).L")
  (let ((to (next-long))) (move16 (reg a ay) to)))
(defm68k move16.abs.ai (:doc "MOVE16 (xxx).L,(Ay)")
  (let ((from (next-long))) (move16 from (reg a ay))))

;;; ---- the caches (68040, 68060): not modelled (header) ---------------------------------

(defm68k cinva.cache (:doc "CINVA (privileged)") (supervisor-only nil))
(defm68k cinvl.cache.ai (:doc "CINVL (privileged)") (supervisor-only nil))
(defm68k cinvp.cache.ai (:doc "CINVP (privileged)") (supervisor-only nil))
(defm68k cpusha.cache (:doc "CPUSHA (privileged)") (supervisor-only nil))
(defm68k cpushl.cache.ai (:doc "CPUSHL (privileged)") (supervisor-only nil))
(defm68k cpushp.cache.ai (:doc "CPUSHP (privileged)") (supervisor-only nil))

;;; ---- TBL (CPU32) -------------------------------------------------------------------
;;;
;;; TBLS TBLSN TBLU TBLUN [CPU32RM] "TBLS, TBLSN", "TBLU, TBLUN":
;;; linear table lookup and interpolation between two SZ-bit entries E1, E2
;;; using the 8-bit unsigned fraction in Dx[7:0] (table form <ea>,Dx also
;;; uses Dx[15:8] as the unsigned table index; register form Dym:Dyn,Dx
;;; takes E1 from Dym and E2 from Dyn).
;;;
;;; Rounded (TBLS, TBLU): E1 + round((E2 - E1) * frac / 256) where the
;;; CPU32 rounding table adjusts by -1 for fraction <= -1/2, 0 for
;;; -1/2 < fraction < +1/2, and +1 for fraction >= +1/2; writes SZ bits to
;;; Dx (upper bits preserved for .B and .W); X unchanged, N/Z from result,
;;; V=0, C=0.
;;;
;;; Unrounded (TBLSN, TBLUN): E1 * 256 + (E2 - E1) * frac, written as a
;;; 32-bit value to Dx (8-bit fraction in Dx[7:0], integer in Dx[31:8],
;;; sign-extended for TBLSN .B/.W and zero-extended for TBLUN .B/.W);
;;; X unchanged, N/Z from 32-bit result, C=0, V=1 on .L when the result
;;; overflows 32 bits (signed [-2^23, 2^23-1] / unsigned [0, 2^24-1]).

(defmacro tbl-compute (sz signed rounded e1-form e2-form)
  (let ((x1 (if signed `(sext ,sz ,e1-form) e1-form))
        (x2 (if signed `(sext ,sz ,e2-form) e2-form)))
    (if rounded
        `(let* ((e1 ,x1) (e2 ,x2)
                (frac (bit-field (reg d d1) 0 8))
                (delta (* (- e2 e1) frac))
                (adj (if (>= delta 0)
                         (ash (+ delta 128) -8)
                         (- (ash (+ (- delta) 128) -8))))
                (res (wrap ,sz (+ e1 adj))))
           (set-dn ,sz d1 res)
           (ccr-logic ,sz res))
        `(let* ((e1 ,x1) (e2 ,x2)
                (frac (bit-field (reg d d1) 0 8))
                (raw (+ (ash e1 8) (* (- e2 e1) frac)))
                (lo (wrap 32 raw)))
           (set-reg d d1 lo)
           (set-reg-fields sr n (bit-at lo 31) z (b2i (= lo 0))
                           v ,(if (= sz 32)
                                  `(b2i (/= raw ,(if signed '(sext 32 lo) 'lo)))
                                  0)
                           c 0)))))

(defmacro tbl-ea-body (sz signed rounded)
  `(with-ea (loc ea ,(ash sz -3))
     (let* ((base (ea-address loc))
            (idx (bit-field (reg d d1) 8 8))
            (a1 (wrap 32 (+ base (* idx ,(ash sz -3)))))
            (a2 (wrap 32 (+ a1 ,(ash sz -3))))
            (v1 (rd ,sz a1))
            (v2 (rd ,sz a2)))
       (tbl-compute ,sz ,signed ,rounded v1 v2))))

(defmacro tbl-reg-body (sz signed rounded)
  `(let ((v1 (wrap ,sz (reg d dy)))
         (v2 (wrap ,sz (reg d d3))))
     (tbl-compute ,sz ,signed ,rounded v1 v2)))

(defm68k* (tblsb.ea.d tblsw.ea.d tblsl.ea.d) (:doc "TBLS <ea>,Dx (CPU32)") (tbl-ea-body sz t t))
(defm68k* (tblsb.d.d.d tblsw.d.d.d tblsl.d.d.d) (:doc "TBLS Dym:Dyn,Dx (CPU32)") (tbl-reg-body sz t t))
(defm68k* (tblsnb.ea.d tblsnw.ea.d tblsnl.ea.d) (:doc "TBLSN <ea>,Dx (CPU32)") (tbl-ea-body sz t nil))
(defm68k* (tblsnb.d.d.d tblsnw.d.d.d tblsnl.d.d.d) (:doc "TBLSN Dym:Dyn,Dx (CPU32)") (tbl-reg-body sz t nil))
(defm68k* (tblub.ea.d tbluw.ea.d tblul.ea.d) (:doc "TBLU <ea>,Dx (CPU32)") (tbl-ea-body sz nil t))
(defm68k* (tblub.d.d.d tbluw.d.d.d tblul.d.d.d) (:doc "TBLU Dym:Dyn,Dx (CPU32)") (tbl-reg-body sz nil t))
(defm68k* (tblunb.ea.d tblunw.ea.d tblunl.ea.d) (:doc "TBLUN <ea>,Dx (CPU32)") (tbl-ea-body sz nil nil))
(defm68k* (tblunb.d.d.d tblunw.d.d.d tblunl.d.d.d) (:doc "TBLUN Dym:Dyn,Dx (CPU32)") (tbl-reg-body sz nil nil))
