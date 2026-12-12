;;;; flow.lisp - Sunplus S+core 32-bit branches, jumps, tests, traps, system, CR/SR/CE/COP and TLB ops.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.score)

;;; ---- 32-bit PC-relative branches (b<cond> / b<cond>l) ---------------------

(defmacro def-score-br (name cc link-p)
  `(defscore ,name (:doc "32-bit conditional PC-relative branch")
     (when (score-cond-p cpu ,cc)
       ,@(when link-p `((score-r-write cpu 3 (wrap 32 (+ (score-pc cpu) 4)))))
       (let* ((disp (logior (ash disp1 10) (ash disp0 1)))
              (off (score-sext32 disp 20)))
         (score-take-branch cpu (wrap 32 (+ (score-pc cpu) off)))))))

(def-score-br bcs   0 nil) (def-score-br bcsl   0 t)
(def-score-br bcc   1 nil) (def-score-br bccl   1 t)
(def-score-br bgtu  2 nil) (def-score-br bgtul  2 t)
(def-score-br bleu  3 nil) (def-score-br bleul  3 t)
(def-score-br beq   4 nil) (def-score-br beql   4 t)
(def-score-br bne   5 nil) (def-score-br bnel   5 t)
(def-score-br bgt   6 nil) (def-score-br bgtl   6 t)
(def-score-br ble   7 nil) (def-score-br blel   7 t)
(def-score-br bge   8 nil) (def-score-br bgel   8 t)
(def-score-br blt   9 nil) (def-score-br bltl   9 t)
(def-score-br bmi  10 nil) (def-score-br bmil  10 t)
(def-score-br bpl  11 nil) (def-score-br bpll  11 t)
(def-score-br bvs  12 nil) (def-score-br bvsl  12 t)
(def-score-br bvc  13 nil) (def-score-br bvcl  13 t)
(def-score-br bcnz 14 nil) (def-score-br bcnzl 14 t)
(def-score-br b    15 nil) (def-score-br bl    15 t)

;;; ---- 32-bit register-indirect branches (br<cond> / br<cond>l) -------------

(defmacro def-score-brr (name cc link-p)
  `(defscore ,name (:doc "32-bit conditional register-indirect branch")
     (when (score-cond-p cpu ,cc)
       (let ((tgt (score-r-read cpu ra)))
         ,@(when link-p `((score-r-write cpu 3 (wrap 32 (+ (score-pc cpu) 4)))))
         (score-take-branch cpu tgt)))))

(def-score-brr brcs   0 nil) (def-score-brr brcsl   0 t)
(def-score-brr brcc   1 nil) (def-score-brr brccl   1 t)
(def-score-brr brgtu  2 nil) (def-score-brr brgtul  2 t)
(def-score-brr brleu  3 nil) (def-score-brr brleul  3 t)
(def-score-brr breq   4 nil) (def-score-brr breql   4 t)
(def-score-brr brne   5 nil) (def-score-brr brnel   5 t)
(def-score-brr brgt   6 nil) (def-score-brr brgtl   6 t)
(def-score-brr brle   7 nil) (def-score-brr brlel   7 t)
(def-score-brr brge   8 nil) (def-score-brr brgel   8 t)
(def-score-brr brlt   9 nil) (def-score-brr brltl   9 t)
(def-score-brr brmi  10 nil) (def-score-brr brmil  10 t)
(def-score-brr brpl  11 nil) (def-score-brr brpll  11 t)
(def-score-brr brvs  12 nil) (def-score-brr brvsl  12 t)
(def-score-brr brvc  13 nil) (def-score-brr brvcl  13 t)
(def-score-brr brcnz 14 nil) (def-score-brr brcnzl 14 t)
(def-score-brr br    15 nil) (def-score-brr brl    15 t)

;;; ---- 32-bit jumps (j / jl) and Score3 compare-and-branch ------------------

(defscore j (:doc "32-bit jump within 32 MiB segment")
  (score-take-branch cpu (logior (logand (score-pc cpu) #xFE000000) (ash disp24 1))))

(defscore jl (:doc "32-bit jump and link within 32 MiB segment")
  (score-r-write cpu 3 (wrap 32 (+ (score-pc cpu) 4)))
  (score-take-branch cpu (logior (logand (score-pc cpu) #xFE000000) (ash disp24 1))))

(defscore bcmpeq (:doc "Score3 compare-and-branch if equal (rb=0 compares against 0)")
  (let ((a (score-r-read cpu ra))
        (b (if (= rb 0) 0 (score-r-read cpu rb))))
    (when (= a b)
      (let* ((disp (logior (ash disp2 5) (ash disp1 2) (ash disp0 1)))
             (off (score-sext32 disp 10)))
        (score-take-branch cpu (wrap 32 (+ (score-pc cpu) off)))))))

(defscore bcmpne (:doc "Score3 compare-and-branch if not equal (rb=0 compares against 0)")
  (let ((a (score-r-read cpu ra))
        (b (if (= rb 0) 0 (score-r-read cpu rb))))
    (when (/= a b)
      (let* ((disp (logior (ash disp2 5) (ash disp1 2) (ash disp0 1)))
             (off (score-sext32 disp 10)))
        (score-take-branch cpu (wrap 32 (+ (score-pc cpu) off)))))))

;;; ---- Condition-test instructions (t<cond>) --------------------------------

(defmacro def-score-test (name cc)
  `(defscore ,name (:doc "Set T flag from condition")
     (score-set-t cpu (if (score-cond-p cpu ,cc) 1 0))))

(def-score-test tcs   0) (def-score-test tcc   1) (def-score-test tgtu  2) (def-score-test tleu  3)
(def-score-test teq   4) (def-score-test tne   5) (def-score-test tgt   6) (def-score-test tle   7)
(def-score-test tge   8) (def-score-test tlt   9) (def-score-test tmi  10) (def-score-test tpl  11)
(def-score-test tvs  12) (def-score-test tvc  13) (def-score-test tcnz 14) (def-score-test tset 15)

;;; ---- Conditional traps, syscall, breakpoint, exceptions -------------------

(defmacro def-score-trap (name cc)
  `(defscore ,name (:doc "Conditional trap")
     (when (score-cond-p cpu ,cc)
       (score-raise cpu (logior #x300 imm5)))))

(def-score-trap trapcs   0) (def-score-trap trapcc   1) (def-score-trap trapgtu  2) (def-score-trap trapleu  3)
(def-score-trap trapeq   4) (def-score-trap trapne   5) (def-score-trap trapgt   6) (def-score-trap traple   7)
(def-score-trap trapge   8) (def-score-trap traplt   9) (def-score-trap trapmi  10) (def-score-trap trappl  11)
(def-score-trap trapvs  12) (def-score-trap trapvc  13) (def-score-trap trap    15)

(defscore syscall (:doc "System call exception")
  (score-raise cpu (logior #x20000 imm15)))

(defscore sdbbp (:doc "Software debug breakpoint")
  (score-raise cpu (logior #x400 imm5)))

(defscore nop (:doc "32-bit no operation") nil)
(defscore pflush (:doc "Pipeline flush") nil)
(defscore score-sleep (:doc "Enter low-power sleep state") (setf (score-halted cpu) 1) nil)

(defscore rte (:doc "Return from exception (PC <- CR5/EPC)")
  (score-take-branch cpu (aref (score-cr cpu) 5)))

(defscore drte (:doc "Return from debug exception (PC <- CR29/DEPC)")
  (score-take-branch cpu (aref (score-cr cpu) 29)))

(defscore rti (:doc "Return from interrupt (Score3: PC <- CR5/EPC, IE <- 1)")
  (setf (aref (score-cr cpu) 0) (logior (aref (score-cr cpu) 0) 1))
  (score-take-branch cpu (aref (score-cr cpu) 5)))

;;; ---- Register moves: CE, SR, CR, Coprocessors, TLB ------------------------

(defscore mfce (:doc "Move from Custom Engine register (er=1 CEL, er=2 CEH, er=3 CEH->rd & CEL->ra)")
  (case er
    (1 (score-r-write cpu rd (score-cel cpu)))
    (2 (score-r-write cpu rd (score-ceh cpu)))
    (3 (score-r-write cpu rd (score-ceh cpu))
       (score-r-write cpu ra (score-cel cpu)))
    (t (score-r-write cpu rd (score-cel cpu)))))

(defscore mtce (:doc "Move to Custom Engine register (er=1 CEL, er=2 CEH, er=3 rd->CEH & ra->CEL)")
  (case er
    (1 (setf (score-cel cpu) (score-r-read cpu rd)))
    (2 (setf (score-ceh cpu) (score-r-read cpu rd)))
    (3 (setf (score-ceh cpu) (score-r-read cpu rd)
             (score-cel cpu) (score-r-read cpu ra)))
    (t (setf (score-cel cpu) (score-r-read cpu rd)))))

(defscore mfsr (:doc "Move from special register sr[imm5]")
  (score-r-write cpu rd (aref (score-sr cpu) imm5)))

(defscore mtsr (:doc "Move to special register sr[imm5]")
  (setf (aref (score-sr cpu) imm5) (score-r-read cpu ra)))

(defscore mfcr (:doc "Move from control register cr[ra]")
  (score-r-write cpu rd (aref (score-cr cpu) ra)))

(defscore mtcr (:doc "Move to control register cr[ra]")
  (setf (aref (score-cr cpu) ra) (score-r-read cpu rd)))

(defmacro def-score-cop-mv (mfc mtc mfcc mtcc cop-op cop-idx)
  (let ((base (* (1- cop-idx) 32)))
    `(progn
       (defscore ,mfc (:doc "Move from coprocessor data register")
         (score-r-write cpu rd (aref (score-cop cpu) (+ ,base ra))))
       (defscore ,mtc (:doc "Move to coprocessor data register")
         (setf (aref (score-cop cpu) (+ ,base ra)) (score-r-read cpu rd)))
       (defscore ,mfcc (:doc "Move from coprocessor control register")
         (score-r-write cpu rd (aref (score-cop cpu) (+ ,base ra))))
       (defscore ,mtcc (:doc "Move to coprocessor control register")
         (setf (aref (score-cop cpu) (+ ,base ra)) (score-r-read cpu rd)))
       (defscore ,cop-op (:doc "Coprocessor operation")
         (let ((a (aref (score-cop cpu) (+ ,base ra)))
               (b (aref (score-cop cpu) (+ ,base rb))))
           (setf (aref (score-cop cpu) (+ ,base rd))
                 (case (logand imm5 3)
                   (0 (wrap 32 (+ a b)))
                   (1 (wrap 32 (- a b)))
                   (2 (logand a b))
                   (t (logxor a b)))))))))

(def-score-cop-mv mfc1 mtc1 mfcc1 mtcc1 cop1 1)
(def-score-cop-mv mfc2 mtc2 mfcc2 mtcc2 cop2 2)
(def-score-cop-mv mfc3 mtc3 mfcc3 mtcc3 cop3 3)

(defscore stlb (:doc "Search TLB for PEADDR (CR9); write index into TLBPT (CR8)")
  (let ((vpn (logand (aref (score-cr cpu) 9) #xFFFFF000))
        (found #x80000000))
    (declare (type (unsigned-byte 32) vpn found))
    (dotimes (i 16)
      (when (= (logand (aref (score-tlb cpu) i) #xFFFFF000) vpn)
        (setq found i)))
    (setf (aref (score-cr cpu) 8) found)))

(defscore mftlb (:doc "Read TLB entry at TLBPT (CR8) into PEVN (CR11)")
  (setf (aref (score-cr cpu) 11) (aref (score-tlb cpu) (logand (aref (score-cr cpu) 8) 15))))

(defscore mtptlb (:doc "Write PEVN (CR11) into TLB entry at TLBPT (CR8)")
  (setf (aref (score-tlb cpu) (logand (aref (score-cr cpu) 8) 15)) (aref (score-cr cpu) 11)))

(defscore mtrtlb (:doc "Write PEVN (CR11) into TLB entry at TLBRPT (CR10)")
  (setf (aref (score-tlb cpu) (logand (aref (score-cr cpu) 10) 15)) (aref (score-cr cpu) 11)))
