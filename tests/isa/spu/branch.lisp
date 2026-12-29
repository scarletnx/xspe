;; SPU branches, calls, loops, stores, halts, stop and the decoder
;; sum 1..10 in a loop; a call through brsl / bi; stores and loads

(in-package :isa.spu)

(let ((cpu (run-spu
            '((il 3 10) (il 4 0)
              loop (a 4 4 3) (ai 3 3 -1) (brnz 3 loop)
              (brsl 0 double)                 ; r4 = 2 * r4
              (ila 5 table) (stqd 4 16 5)     ; table+16 = r4
              (lqa 6 table)                   ; table: the quad below
              (lqd 7 16 5)
              (il 8 0) (brz 8 skip) (il 9 99)
              skip (ilh 10 #x0100) (brhz 10 bad) (brhnz 10 good)
              bad (stop 1)
              good (ila 11 tail) (bi 11)
              double (a 4 4 4) (bi 0)
              tail (stop #x3FF)
              (:align 16)
              table (:quad #x0123456789ABCDEFFEDCBA9876543210)))))
  (show-regs cpu 0 3 4 6 7 9 10))
;; halts and an invalid instruction
(run-spu '((il 1 5) (heqi 1 5) (stop 1)))
(run-spu '((il 1 5) (hgti 1 5) (stop 2)))
(run-spu '((:word 0) (stop 3)))                      ; word 0 is stop 0
(run-spu '((:word #x00800000) (stop 4)))             ; not an instruction
;; a halt as text: the words up to it and the registers that they name, each once, the halt's own first; a halt at the
;; local store's start shows no more words than there are, and only the last sixteen are shown
(let ((cpu (run-spu '((il 5 7) (ilhu 6 #x1234) (a 7 5 6) (shufb 8 7 6 5) (lnop) (heq 5 7) (heqi 5 7) (stop 1)))))
  (spu-halt-say cpu))
(spu-halt-say (run-spu '((heqi 9 0) (stop 1))))
(spu-halt-say (run-spu `((il 1 1) (il 2 2) ,@(loop repeat 14 collect '(nop)) (hlgti 3 -2) (hgt 2 1) (stop 1))))
;; stopd and the decoder
(run-spu '((stopd 0 0 0)))
(dolist (p '((il 3 10) (ai 3 3 -1) (shufb 5 6 7 8) (lqd 1 32 2) (brnz 3 0) (stop #x2000)
             (cflts 3 4 0) (rdch 3 29) (wrch 28 3)))
  (let ((w (car (spu-assemble (list p)))))
    (format t "~A ~8,'0X ~A~%" (car p) w (spu-decode w))))
