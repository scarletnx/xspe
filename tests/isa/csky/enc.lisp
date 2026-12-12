;;;; enc.lisp - verify every generated C-SKY encoding across all 7 models (ck610..ck860).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.csky)

(defun check-model-encodings (m)
  (let* ((isa (csky-model-isa m))
         (encs (csky-encodings m))
         (total 0)
         (matched 0)
         (shadowed 0))
    (dolist (e encs)
      (incf total)
      (let* ((name (first e))
             (info (find-insn isa name))
             ;; pick a representative word: fixed bits + non-zero test pattern in operand bits
             ;; that avoids hitting a more-specific subset instruction (use fixed match first;
             ;; if shadowed by a more-specific instruction like rts/nop/divu, try free-bit pattern).
             (base (insn-match info))
             (got (csky-decode-name m base)))
        (cond
          ((eq got name) (incf matched))
          (t
           ;; Try setting operand bits to a non-trivial value to step away from fixed aliases (e.g. mov r0,r0 -> nop)
           (let* ((free (logandc2 (if (eq m :ck610) #xffff #xffffffff) (insn-mask info)))
                  (alt (logior base (logand free (if (eq m :ck610) #x5a5a #x5a5a5a5a))))
                  (got2 (csky-decode-name m alt)))
             (if (eq got2 name)
                 (incf matched)
                 (progn
                   (incf shadowed)
                   (format t "SHADOW ~A ~A: base->~A alt->~A~%" m name got got2))))))))
    (format t "~A: ~D encodings, ~D decoded, ~D shadowed~%" m total matched shadowed)
    (chk (format nil "~A-no-shadow" m) shadowed 0)))

(dolist (m (csky-models))
  (check-model-encodings m))

;; Check illegal encodings decode to NIL
(chk "ck610-illegal" (csky-decode-name :ck610 #x000f) nil)
(chk "ck801-illegal" (csky-decode-name :ck801 #x00010000) nil)
(chk "ck860-illegal" (csky-decode-name :ck860 #xc000ffff) nil)

;; Spot-check key ABIv1 and ABIv2 encodings
(chk "ck610-addu"  (csky-decode-name :ck610 (csky-encode :ck610 'v1.addu :o0 3 :o1 5)) 'v1.addu)
(chk "ck610-rts"   (csky-decode-name :ck610 #x00cf) 'v1.rts)
(chk "ck610-divu"  (csky-decode-name :ck610 (csky-encode :ck610 'v1.divu :o0 4)) 'v1.divu)
(chk "ck801-addu16" (csky-decode-name :ck801 (csky-encode :ck801 'addu.16 :o0 2 :o1 3)) 'addu.16)
(chk "ck803-divs32" (csky-decode-name :ck803 (csky-encode :ck803 'divs.32 :o0 4 :o1 5 :o2 6)) 'divs.32)
(chk "ck810-fadds"  (csky-decode-name :ck810 (csky-encode :ck810 'fadds.32 :o0 1 :o1 2 :o2 3)) 'fadds.32)
(chk "ck860-fadd32" (csky-decode-name :ck860 (csky-encode :ck860 'fadd.32.32 :o0 17 :o1 18 :o2 19)) 'fadd.32.32)

(summary "csky_enc")
