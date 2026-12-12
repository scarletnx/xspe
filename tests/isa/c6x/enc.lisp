;;;; enc.lisp - verify every generated TI C6x encoding across all 5 models (c62x..c674x).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.c6x)

(defun check-model-encodings (m)
  (let* ((isa (c6x-model-isa m))
         (encs (c6x-encodings m))
         (total 0)
         (matched 0)
         (shadowed 0))
    (dolist (e encs)
      (incf total)
      (let* ((name (first e))
             (info (find-insn isa name))
             (base (insn-match info))
             (got (c6x-decode-name m base)))
        (cond
          ((eq got name) (incf matched))
          (t
           (let* ((free (logandc2 #xffffffff (insn-mask info)))
                  (alt (logior base (logand free #x205a5a5a))) ; avoid creg:z=0001 and op=0xf
                  (got2 (c6x-decode-name m alt)))
             (if (eq got2 name)
                 (incf matched)
                 (progn
                   (incf shadowed)
                   (format t "SHADOW ~A ~A: base->~A alt->~A~%" m name got got2))))))))
    (format t "~A: ~D encodings, ~D decoded, ~D shadowed~%" m total matched shadowed)
    (chk (format nil "~A-no-shadow" m) shadowed 0)))

(dolist (m (c6x-models))
  (check-model-encodings m))

;; Spot-check key encodings across models
(chk "c62x-add.l"   (c6x-decode-name :c62x  (c6x-encode :c62x  'add.l_si_xsi_si :dst 3 :src2 2 :src1 1 :s 0 :x 0)) 'add.l_si_xsi_si)
(chk "c62x-idle"    (c6x-decode-name :c62x  #x0001e000) 'idle.nfu)
(chk "c62x-nop"     (c6x-decode-name :c62x  #x00000000) 'nop.nfu)
(chk "c64x-dotp2"   (c6x-decode-name :c64x  (c6x-encode :c64x  'dotp2.m_s2_xs2_si :dst 4 :src2 5 :src1 6)) 'dotp2.m_s2_xs2_si)
(chk "c64xp-callp"  (c6x-decode-name :c64xp (c6x-encode :c64xp 'callp.s :cst 4)) 'callp.s)
(chk "c64xp-mpy32"  (c6x-decode-name :c64xp (c6x-encode :c64xp 'mpy32.32_32_32 :dst 7 :src2 8 :src1 9)) 'mpy32.32_32_32)
(chk "c67x-addsp"   (c6x-decode-name :c67x  (c6x-encode :c67x  'addsp.l :dst 2 :src2 3 :src1 4)) 'addsp.l)
(chk "c674x-adddp"  (c6x-decode-name :c674x (c6x-encode :c674x 'adddp.s :dst 2 :src2 4 :src1 6)) 'adddp.s)
(chk "c62x-illegal" (c6x-decode-name :c62x  #x00000002) nil)

(summary "c6x_enc")
