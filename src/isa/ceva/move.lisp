;;;; move.lisp - CEVA XpertTeak register/memory moves, push/pop, swap, and bank switching.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ceva)

(defun ceva-read-rnold (cpu idx)
  (declare (type ceva cpu) (type (unsigned-byte 8) idx))
  (let ((i (logand idx 7)))
    (cond ((< i 6) (aref (ceva-r cpu) i))
          ((= i 6) (aref (ceva-r cpu) 7))
          (t (ceva-y0 cpu)))))

(defun ceva-write-rnold (cpu idx val)
  (declare (type ceva cpu) (type (unsigned-byte 8) idx) (type (unsigned-byte 16) val))
  (let ((i (logand idx 7)))
    (cond ((< i 6) (setf (aref (ceva-r cpu) i) val))
          ((= i 6) (setf (aref (ceva-r cpu) 7) val))
          (t (setf (ceva-y0 cpu) val)))))

(defun ceva-do-banke (cpu flags)
  (declare (type ceva cpu) (type (unsigned-byte 8) flags))
  (when (/= (logand flags 1) 0)
    (rotatef (ceva-cfgi cpu) (ceva-cfgib cpu))
    (when (/= (logand (ash (ceva-mod1 cpu) -12) 1) 0)
      (rotatef (ceva-stepi0 cpu) (ceva-stepi0b cpu))))
  (when (/= (logand flags 2) 0) (rotatef (aref (ceva-r cpu) 4) (ceva-r4b cpu)))
  (when (/= (logand flags 4) 0) (rotatef (aref (ceva-r cpu) 1) (ceva-r1b cpu)))
  (when (/= (logand flags 8) 0) (rotatef (aref (ceva-r cpu) 0) (ceva-r0b cpu)))
  (when (/= (logand flags 16) 0) (rotatef (aref (ceva-r cpu) 7) (ceva-r7b cpu)))
  (when (/= (logand flags 32) 0)
    (rotatef (ceva-cfgj cpu) (ceva-cfgjb cpu))
    (when (/= (logand (ash (ceva-mod1 cpu) -12) 1) 0)
      (rotatef (ceva-stepj0 cpu) (ceva-stepj0b cpu)))))

(defun ceva-do-bankr-all (cpu)
  (declare (type ceva cpu))
  (dotimes (i 2) (rotatef (aref (ceva-ar cpu) i) (aref (ceva-arb cpu) i)))
  (dotimes (i 4) (rotatef (aref (ceva-arp cpu) i) (aref (ceva-arpb cpu) i))))

(defun ceva-swap-one (cpu from from2 to to2)
  "FROM into TO and FROM2 into TO2, both read before either is written; the flags follow the second."
  (declare (type ceva cpu) (type (unsigned-byte 8) from from2 to to2))
  (let ((u (ceva-get-ab cpu from))
        (v (ceva-get-ab cpu from2)))
    (ceva-sat-and-set-ab cpu to u)
    (ceva-sat-and-set-ab cpu to2 v)))

(defun ceva-do-swap (cpu st)
  "SwapType 0..13; Ab 0 b0, 1 b1, 2 a0, 3 a1."
  (declare (type ceva cpu) (type (unsigned-byte 8) st))
  (case (logand st #xF)
    (0 (ceva-swap-one cpu 2 0 0 2))
    (1 (ceva-swap-one cpu 2 1 1 2))
    (2 (ceva-swap-one cpu 3 0 0 3))
    (3 (ceva-swap-one cpu 3 1 1 3))
    (4 (ceva-swap-one cpu 3 1 1 3) (ceva-swap-one cpu 2 0 0 2))
    (5 (ceva-swap-one cpu 3 0 0 3) (ceva-swap-one cpu 2 1 1 2))
    (6 (ceva-swap-one cpu 2 0 0 3))
    (7 (ceva-swap-one cpu 2 1 1 3))
    (8 (ceva-swap-one cpu 3 0 0 2))
    (9 (ceva-swap-one cpu 3 1 1 2))
    (10 (ceva-swap-one cpu 2 0 1 2))
    (11 (ceva-swap-one cpu 3 0 1 3))
    (12 (ceva-swap-one cpu 2 1 0 2))
    (13 (ceva-swap-one cpu 3 1 0 3))
    ;; 14 and 15 are reserved
    (t (setf (ceva-exc cpu) 3))))

(defun ceva-context-store (cpu)
  (declare (type ceva cpu))
  (setf (ceva-st0s cpu) (ceva-st0 cpu)
        (ceva-stt0s cpu) (ceva-stt0 cpu)
        (ceva-mod0s cpu) (ceva-mod0 cpu)
        (ceva-mod1s cpu) (ceva-mod1 cpu)
        (ceva-mod2s cpu) (ceva-mod2 cpu)
        (ceva-mod3s cpu) (ceva-mod3 cpu))
  (ceva-do-bankr-all cpu)
  (when (= (logand (ash (ceva-mod3 cpu) -15) 1) 0)
    (rotatef (ceva-repc cpu) (ceva-repcs cpu)))
  (when (= (logand (ash (ceva-mod3 cpu) -13) 1) 0)
    (rotatef (ceva-a1 cpu) (ceva-a1s cpu))
    (rotatef (ceva-b1 cpu) (ceva-b1s cpu))))

(defun ceva-context-restore (cpu)
  (declare (type ceva cpu))
  (setf (ceva-st0 cpu) (ceva-st0s cpu)
        (ceva-stt0 cpu) (ceva-stt0s cpu)
        (ceva-mod0 cpu) (ceva-mod0s cpu)
        (ceva-mod1 cpu) (ceva-mod1s cpu)
        (ceva-mod2 cpu) (ceva-mod2s cpu)
        (ceva-mod3 cpu) (ceva-mod3s cpu))
  (ceva-do-bankr-all cpu)
  (when (= (logand (ash (ceva-mod3 cpu) -15) 1) 0)
    (rotatef (ceva-repc cpu) (ceva-repcs cpu)))
  (when (= (logand (ash (ceva-mod3 cpu) -13) 1) 0)
    (rotatef (ceva-a1 cpu) (ceva-a1s cpu))
    (rotatef (ceva-b1 cpu) (ceva-b1s cpu))))

(defceva swap (:asm swaptype) 
  (ceva-do-swap cpu swaptype))

(defceva banke (:asm bankflags) 
  (ceva-do-banke cpu bankflags))

(defceva bankr (:asm) 
  (ceva-do-bankr-all cpu))

(defceva bankr_1 (:asm ar) 
  (rotatef (aref (ceva-ar cpu) ar) (aref (ceva-arb cpu) ar)))

(defceva bankr_2 (:asm ar arp) 
  (progn (rotatef (aref (ceva-ar cpu) ar) (aref (ceva-arb cpu) ar)) (rotatef (aref (ceva-arp cpu) arp) (aref (ceva-arpb cpu) arp))))

(defceva bankr_3 (:asm arp) 
  (rotatef (aref (ceva-arp cpu) arp) (aref (ceva-arpb cpu) arp)))

(defceva cntx_s (:asm) 
  (ceva-context-store cpu))

(defceva cntx_r (:asm) 
  (ceva-context-restore cpu))

(defceva load_ps (:asm imm2) 
  (setf (ceva-mod0 cpu) (logior (logand (ceva-mod0 cpu) #xF3FF) (ash imm2 10))))

(defceva load_stepi (:asm imm7s) 
  (setf (ceva-cfgi cpu) (logior (logand (ceva-cfgi cpu) #xFF80) imm7s)))

(defceva load_stepj (:asm imm7s) 
  (setf (ceva-cfgj cpu) (logior (logand (ceva-cfgj cpu) #xFF80) imm7s)))

(defceva load_page (:asm imm8) 
  (setf (ceva-page cpu) imm8))

(defceva load_modi (:asm imm9) 
  (setf (ceva-cfgi cpu) (logior (logand (ceva-cfgi cpu) #x007F) (ash imm9 7))))

(defceva load_modj (:asm imm9) 
  (setf (ceva-cfgj cpu) (logior (logand (ceva-cfgj cpu) #x007F) (ash imm9 7))))

(defceva load_movpd (:asm imm2) 
  (setf (ceva-pcmhi cpu) imm2))

(defceva load_ps01 (:asm imm4) 
  (setf (ceva-mod0 cpu) (logior (logand (ceva-mod0 cpu) #x93FF) (ash (logand imm4 3) 10) (ash (logand (ash imm4 -2) 3) 13))))

(defceva push (:asm word2) 
  (ceva-push16 cpu word2))

(defceva push_1 (:asm register) 
  (ceva-push16 cpu (ceva-read-reg5 cpu register)))

(defceva push_2 (:asm abe)
  ;; bits 32..47 of the saturated accumulator, its sign above bit 39
  (let ((v (ceva-get-sat-ab cpu abe)))
    (ceva-push16 cpu (logior (logand (ash v -32) #xFF) (if (/= (logand v #x8000000000) 0) #xFF00 0)))))

(defceva push_3 (:asm ararpsttmod) 
  (ceva-push16 cpu (ceva-read-ararpsttmod cpu ararpsttmod)))

(defceva push_prpage (:asm) 
  (ceva-push16 cpu (ceva-prpage cpu)))

(defceva push_4 (:asm px) 
  (let ((pv (ceva-product-bus40 cpu px))) (ceva-push16 cpu (logand pv #xFFFF)) (ceva-push16 cpu (logand (ash pv -16) #xFFFF))))

(defceva push_r6 (:asm) 
  (ceva-push16 cpu (aref (ceva-r cpu) 6)))

(defceva push_repc (:asm) 
  (ceva-push16 cpu (ceva-repc cpu)))

(defceva push_x0 (:asm) 
  (ceva-push16 cpu (ceva-x0 cpu)))

(defceva push_x1 (:asm) 
  (ceva-push16 cpu (ceva-x1 cpu)))

(defceva push_y1 (:asm) 
  (ceva-push16 cpu (ceva-y1 cpu)))

(defceva pusha (:asm ax) 
  (let ((v (ceva-get-sat-ab cpu (+ 2 ax)))) (ceva-push16 cpu (logand v #xFFFF)) (ceva-push16 cpu (logand (ash v -16) #xFFFF))))

(defceva pusha_1 (:asm bx) 
  (let ((v (ceva-get-sat-ab cpu bx))) (ceva-push16 cpu (logand v #xFFFF)) (ceva-push16 cpu (logand (ash v -16) #xFFFF))))

(defceva pop (:asm register) 
  (ceva-write-reg5 cpu register (ceva-pop16 cpu)))

(defceva pop_1 (:asm abe) 
  (let* ((e (ceva-sext8-16 (logand (ceva-pop16 cpu) #xFF))) (acc (ceva-get-ab cpu abe)) (nv (logior (logand acc #xFFFFFFFF) (ash (logand e #xFF) 32)))) (ceva-set-acc-flags cpu nv) (ceva-set-ab cpu abe nv)))

(defceva pop_2 (:asm ararpsttmod) 
  (ceva-write-ararpsttmod cpu ararpsttmod (ceva-pop16 cpu)))

(defceva pop_3 (:asm bx) 
  (ceva-sat-and-set-ab cpu bx (ceva-sext16-40 (ceva-pop16 cpu))))

(defceva pop_prpage (:asm) 
  (setf (ceva-prpage cpu) (logand (ceva-pop16 cpu) #xF)))

(defceva pop_4 (:asm px)
  (let ((hi (ceva-pop16 cpu))
        (lo (ceva-pop16 cpu)))
    (ceva-set-p32 cpu px (logior lo (ash hi 16)))))

(defceva pop_r6 (:asm) 
  (setf (aref (ceva-r cpu) 6) (ceva-pop16 cpu)))

(defceva pop_repc (:asm) 
  (setf (ceva-repc cpu) (ceva-pop16 cpu)))

(defceva pop_x0 (:asm) 
  (setf (ceva-x0 cpu) (ceva-pop16 cpu)))

(defceva pop_x1 (:asm) 
  (setf (ceva-x1 cpu) (ceva-pop16 cpu)))

(defceva pop_y1 (:asm) 
  (setf (ceva-y1 cpu) (ceva-pop16 cpu)))

(defceva popa (:asm ab) 
  (let* ((hi (ceva-pop16 cpu)) (lo (ceva-pop16 cpu)) (v (ceva-sext32-40 (logior lo (ash hi 16))))) (ceva-set-acc-flags cpu v) (ceva-set-ab cpu ab v)))

(defun ceva-do-modr (cpu rn step dmod)
  (declare (type ceva cpu) (type (unsigned-byte 8) rn step dmod))
  (ceva-rn-modify cpu rn (logand step 7) dmod)
  (ceva-set-st0-bit cpu 4 (if (= (aref (ceva-r cpu) (logand rn 7)) 0) 1 0)))

(defceva modr (:asm rn stepzids) 
  (progn (ceva-rn-step cpu rn stepzids) (ceva-set-st0-bit cpu 4 (if (= (aref (ceva-r cpu) rn) 0) 1 0))))

(defceva modr_i2 (:asm rn) 
  (progn (ceva-rn-step-ex cpu rn 4) (ceva-set-st0-bit cpu 4 (if (= (aref (ceva-r cpu) rn) 0) 1 0))))

(defceva modr_i2_dmod (:asm rn)
  (ceva-do-modr cpu rn 4 1))

(defceva modr_d2 (:asm rn) 
  (progn (ceva-rn-step-ex cpu rn 5) (ceva-set-st0-bit cpu 4 (if (= (aref (ceva-r cpu) rn) 0) 1 0))))

(defceva modr_d2_dmod (:asm rn)
  (ceva-do-modr cpu rn 5 1))

(defceva mov (:asm ab ab1)
  (ceva-sat-and-set-ab cpu ab1 (ceva-get-ab cpu ab)))

(defceva mov_x0 (:asm abl) 
  (setf (ceva-x0 cpu) (logand (ceva-get-sat-ab cpu abl) #xFFFF)))

(defceva mov_x1 (:asm abl) 
  (setf (ceva-x1 cpu) (logand (ceva-get-sat-ab cpu abl) #xFFFF)))

(defceva mov_y1 (:asm abl) 
  (setf (ceva-y1 cpu) (logand (ceva-get-sat-ab cpu abl) #xFFFF)))

(defceva mov_1 (:asm ablh memimm8) 
  (ceva-write-memimm8 cpu memimm8 (ceva-read-ablh cpu ablh)))

(defceva mov_2 (:asm axl word2) 
  (ceva-dmem-write cpu word2 (logand (ceva-get-sat-ab cpu (+ 2 axl)) #xFFFF)))

(defceva mov_3 (:asm axl word2) 
  (ceva-write-memr7imm16 cpu word2 (logand (ceva-get-sat-ab cpu (+ 2 axl)) #xFFFF)))

(defceva mov_4 (:asm axl memr7imm7s) 
  (ceva-write-memr7imm7s cpu memr7imm7s (logand (ceva-get-sat-ab cpu (+ 2 axl)) #xFFFF)))

(defceva mov_5 (:asm word2 ax) 
  (ceva-sat-and-set-ax cpu ax (ceva-sext16-40 (ceva-dmem-read cpu word2))))

(defceva mov_6 (:asm memimm8 ab) 
  (ceva-sat-and-set-ab cpu ab (ceva-sext16-40 (ceva-read-memimm8 cpu memimm8))))

(defceva mov_7 (:asm memimm8 ablh) 
  (ceva-write-ablh cpu ablh (ceva-read-memimm8 cpu memimm8)))

(defceva mov_8 (:asm memimm8 rnold) 
  (ceva-write-rnold cpu rnold (ceva-read-memimm8 cpu memimm8)))

(defceva mov_sv (:asm memimm8) 
  (setf (ceva-sv cpu) (ceva-read-memimm8 cpu memimm8)))

(defceva mov_9 (:asm word2 bx) 
  (ceva-sat-and-set-ab cpu bx (ceva-sext16-40 word2)))

(defceva mov_10 (:asm word2 register) 
  (ceva-write-reg5 cpu register word2))

(defceva mov_11 (:asm imm8s axh) 
  (ceva-sat-and-set-ax cpu axh (ceva-sext32-40 (ash (ceva-sext8-16 imm8s) 16))))

(defceva mov_12 (:asm imm8s rnold) 
  (ceva-write-rnold cpu rnold (ceva-sext8-16 imm8s)))

(defceva mov_sv_1 (:asm imm8s) 
  (setf (ceva-sv cpu) (ceva-sext8-16 imm8s)))

(defceva mov_13 (:asm word2 ax) 
  (ceva-sat-and-set-ax cpu ax (ceva-sext16-40 (ceva-read-memr7imm16 cpu word2))))

(defceva mov_14 (:asm memr7imm7s ax) 
  (ceva-sat-and-set-ax cpu ax (ceva-sext16-40 (ceva-read-memr7imm7s cpu memr7imm7s))))

(defceva mov_15 (:asm rn stepzids bx) 
  (ceva-sat-and-set-ab cpu bx (ceva-sext16-40 (ceva-dmem-read cpu (ceva-rn-step cpu rn stepzids)))))

(defceva mov_16 (:asm rn stepzids register) 
  (ceva-write-reg5 cpu register (ceva-dmem-read cpu (ceva-rn-step cpu rn stepzids))))

(defceva mov_17 (:asm rnold memimm8) 
  (ceva-write-memimm8 cpu memimm8 (ceva-read-rnold cpu rnold)))

(defceva mov_18 (:asm register rn stepzids) 
  (let ((v (ceva-read-reg5 cpu register)))
    (ceva-dmem-write cpu (ceva-rn-step cpu rn stepzids) v)))

(defceva mov_19 (:asm register rn stepzids) 
  (let ((v (ceva-read-reg5 cpu (logior 16 register))))
    (ceva-dmem-write cpu (ceva-rn-step cpu rn stepzids) v)))

(defceva mov_20 (:asm register rn stepzids) 
  (let ((v (ceva-read-reg5 cpu (logior 26 register))))
    (ceva-dmem-write cpu (ceva-rn-step cpu rn stepzids) v)))

(defceva mov_21 (:asm register rn stepzids) 
  (let ((v (ceva-read-reg5 cpu (logior 28 register))))
    (ceva-dmem-write cpu (ceva-rn-step cpu rn stepzids) v)))

(defceva mov_22 (:asm register bx)
  (case register
    ((24 25) (ceva-sat-and-set-ab cpu bx (ceva-get-ax cpu (- register 24))))
    (11 (ceva-sat-and-set-ab cpu bx (ceva-product-bus40 cpu 0)))
    (t (ceva-sat-and-set-ab cpu bx (ceva-sext16-40 (ceva-read-reg5 cpu register))))))

(defceva mov_23 (:asm register1 register)
  (case register1
    ;; from p the destination is a0 or a1, by its low bit
    (11 (ceva-sat-and-set-ax cpu register (ceva-product-bus40 cpu 0)))
    (12 (if (or (= register 24) (= register 25))
            (ceva-sat-and-set-ax cpu register (ceva-npc cpu))
            (ceva-write-reg5 cpu register (logand (ceva-npc cpu) #xFFFF))))
    (t (ceva-write-reg5 cpu register (ceva-read-reg5 cpu register1)))))

(defceva mov_24 (:asm register1 register) 
  (ceva-write-reg5 cpu register (ceva-read-reg5 cpu (logior 16 register1))))

(defceva mov_25 (:asm register1 register) 
  (ceva-write-reg5 cpu register (ceva-read-reg5 cpu (logior 26 register1))))

(defceva mov_26 (:asm register1 register) 
  (ceva-write-reg5 cpu register (ceva-read-reg5 cpu (logior 28 register1))))

(defceva mov_repc_to (:asm ab) 
  (ceva-sat-and-set-ab cpu ab (ceva-sext16-40 (ceva-repc cpu))))

(defceva mov_sv_to (:asm memimm8) 
  (ceva-write-memimm8 cpu memimm8 (ceva-sv cpu)))

(defceva mov_x0_to (:asm ab) 
  (ceva-sat-and-set-ab cpu ab (ceva-sext16-40 (ceva-x0 cpu))))

(defceva mov_x1_to (:asm ab) 
  (ceva-sat-and-set-ab cpu ab (ceva-sext16-40 (ceva-x1 cpu))))

(defceva mov_y1_to (:asm ab) 
  (ceva-sat-and-set-ab cpu ab (ceva-sext16-40 (ceva-y1 cpu))))

(defceva mov_27 (:asm word2 ararp) 
  (ceva-write-ararp cpu ararp word2))

(defceva mov_r6 (:asm word2) 
  (setf (aref (ceva-r cpu) 6) word2))

(defceva mov_repc (:asm word2) 
  (setf (ceva-repc cpu) word2))

(defceva mov_stepi0 (:asm word2) 
  (setf (ceva-stepi0 cpu) word2))

(defceva mov_stepj0 (:asm word2) 
  (setf (ceva-stepj0 cpu) word2))

(defceva mov_28 (:asm word2 sttmod) 
  (ceva-write-sttmod cpu sttmod word2))

(defceva movp (:asm axl register)
  (let* ((addr (logior (logand (ceva-get-ax cpu axl) #xFFFF) (ash (ceva-pcmhi cpu) 16)))
         (pv (with-isa (ceva) (mem 16 (ash addr 1)))))
    (ceva-write-reg5 cpu register pv)))

(defceva movp_1 (:asm ax register) 
  (let* ((addr (logand (ceva-get-ax cpu ax) #x3FFFF)) (pv (with-isa (ceva) (mem 16 (ash addr 1))))) (ceva-write-reg5 cpu register pv)))

(defceva movp_2 (:asm rn stepzids1 r0123 stepzids) 
  (let* ((pa (logior (ceva-rn-step cpu rn stepzids1) (ash (ceva-pcmhi cpu) 16))) (da (ceva-rn-step cpu r0123 stepzids)) (pv (with-isa (ceva) (mem 16 (ash pa 1))))) (ceva-dmem-write cpu da pv)))

(defceva mov_a0h_stepi0 (:asm)
  (setf (ceva-stepi0 cpu) (logand (ash (ceva-get-sat-ab cpu 2) -16) #xFFFF)))

(defceva mov_a0h_stepj0 (:asm)
  (setf (ceva-stepj0 cpu) (logand (ash (ceva-get-sat-ab cpu 2) -16) #xFFFF)))

(defceva mov_stepi0_a0h (:asm)
  (ceva-sat-and-set-ab cpu 2 (ceva-sext32-40 (ash (ceva-stepi0 cpu) 16))))

(defceva mov_stepj0_a0h (:asm)
  (ceva-sat-and-set-ab cpu 2 (ceva-sext32-40 (ash (ceva-stepj0 cpu) 16))))

(defceva mov_repc_1 (:asm abl) 
  (setf (ceva-repc cpu) (logand (ceva-get-sat-ab cpu abl) #xFFFF)))

(defceva mov_37 (:asm ararpsttmod word2) 
  (ceva-write-memr7imm16 cpu word2 (ceva-read-ararpsttmod cpu ararpsttmod)))

(defceva mov_38 (:asm word2 ararpsttmod) 
  (ceva-write-ararpsttmod cpu ararpsttmod (ceva-read-memr7imm16 cpu word2)))

(defceva mov_pc (:asm ax)
  ;; a jump to the accumulator
  (setf (ceva-npc cpu) (logand (ceva-get-ax cpu ax) #x3FFFF)))

(defceva mov_pc_1 (:asm bx)
  (setf (ceva-npc cpu) (logand (ceva-get-ab cpu bx) #x3FFFF)))

(defceva mov_p0 (:asm ab)
  (ceva-set-p32 cpu 0 (logand (ceva-get-sat-ab cpu ab) #xFFFFFFFF)))

(defceva mov_p1_to (:asm ab) 
  (ceva-sat-and-set-ab cpu ab (ceva-product-bus40 cpu 1)))

(defceva mov_r6_to (:asm bx) 
  (ceva-sat-and-set-ab cpu bx (ceva-sext16-40 (aref (ceva-r cpu) 6))))

(defceva mov_r6_to_1 (:asm register) 
  (ceva-write-reg5 cpu register (aref (ceva-r cpu) 6)))

(defceva mov_r6_1 (:asm register) 
  (setf (aref (ceva-r cpu) 6) (ceva-read-reg5 cpu register)))

(defceva mov_r6_to_2 (:asm rn stepzids)
  (let ((v (aref (ceva-r cpu) 6)))
    (ceva-dmem-write cpu (ceva-rn-step cpu rn stepzids) v)))

(defceva mov_r6_2 (:asm rn stepzids) 
  (setf (aref (ceva-r cpu) 6) (ceva-dmem-read cpu (ceva-rn-step cpu rn stepzids))))

(defceva movs (:asm memimm8 ab) 
  (ceva-shift-bus40 cpu (ceva-sext16-40 (ceva-read-memimm8 cpu memimm8)) (ceva-sv cpu) ab))

(defceva movs_1 (:asm rn stepzids ab) 
  (ceva-shift-bus40 cpu (ceva-sext16-40 (ceva-dmem-read cpu (ceva-rn-step cpu rn stepzids))) (ceva-sv cpu) ab))

(defceva movs_2 (:asm register ab) 
  (ceva-shift-bus40 cpu (ceva-sext16-40 (ceva-read-reg5-raw cpu register)) (ceva-sv cpu) ab))

(defceva movsi (:asm rnold ab imm5s) 
  (ceva-shift-bus40 cpu (ceva-sext16-40 (ceva-read-rnold cpu rnold)) (ceva-sext5-16 imm5s) ab))

(defun ceva-round-word (cpu w ax)
  "W + #x8000 as 16-bit arithmetic into a[AX]: fc0 takes the carry and fv is cleared."
  (declare (type ceva cpu) (type (unsigned-byte 16) w) (type (unsigned-byte 8) ax))
  (let ((v (+ w #x8000)))
    (ceva-set-st0-bit cpu 7 (logand (ash v -16) 1))
    (ceva-set-st0-bit cpu 8 0)
    (ceva-sat-and-set-ax cpu ax (logand v #xFFFF))))

(defceva movr (:asm arrn2 arstep2 abh)
  (let ((w (ceva-dmem-read cpu (ceva-arrn-addr cpu arrn2 arstep2))))
    (ceva-sat-and-set-ab cpu abh (ceva-addsub40 cpu (ceva-sext32-40 (ash w 16)) #x8000 0))))

(defceva movr_1 (:asm rn stepzids ax)
  (ceva-round-word cpu (ceva-dmem-read cpu (ceva-rn-step cpu rn stepzids)) ax))

(defceva movr_2 (:asm register ax)
  (case register
    ((24 25) (ceva-sat-and-set-ax cpu ax (ceva-addsub40 cpu (ceva-get-ax cpu (- register 24)) #x8000 0)))
    (11 (ceva-sat-and-set-ax cpu ax (ceva-addsub40 cpu (ceva-product-bus40 cpu 0) #x8000 0)))
    (t (ceva-round-word cpu (ceva-read-reg5-raw cpu register) ax))))

(defceva movr_3 (:asm bx ax) 
  (ceva-sat-and-set-ax cpu ax (ceva-addsub40 cpu (ceva-get-ab cpu bx) #x8000 0)))

;;; ---------------------------------------------------------------------------
;;; Modify-only addressing, bit reverse, control registers, pair moves and exchanges
;;; ---------------------------------------------------------------------------

(defun ceva-do-modr-pair (cpu ap si sj dmodi dmodj)
  (declare (type ceva cpu) (type (unsigned-byte 8) ap si sj dmodi dmodj))
  (ceva-rn-modify cpu (ceva-arp-rn cpu ap 0) (ceva-arp-step cpu si 0) dmodi)
  (ceva-rn-modify cpu (ceva-arp-rn cpu ap 1) (ceva-arp-step cpu sj 1) dmodj)
  0)

(defceva modr_dmod (:asm stepzids rn) (ceva-do-modr cpu rn stepzids 1))
(defceva modr_eemod (:asm arprn2 arpstep2 arpstep21) (ceva-do-modr-pair cpu arprn2 arpstep21 arpstep2 0 0))
(defceva modr_edmod (:asm arprn2 arpstep2 arpstep21) (ceva-do-modr-pair cpu arprn2 arpstep21 arpstep2 0 1))
(defceva modr_demod (:asm arprn2 arpstep2 arpstep21) (ceva-do-modr-pair cpu arprn2 arpstep21 arpstep2 1 0))
(defceva modr_ddmod (:asm arprn2 arpstep2 arpstep21) (ceva-do-modr-pair cpu arprn2 arpstep21 arpstep2 1 1))

(defceva bitrev_dbrv (:asm rn)
  (progn
    (setf (aref (ceva-r cpu) rn) (ceva-bitrev16 (aref (ceva-r cpu) rn)))
    (setf (ceva-mod2 cpu) (logand (ceva-mod2 cpu) (logxor (ash 1 (+ 8 rn)) #xFFFF)))))

(defceva bitrev_ebrv (:asm rn)
  (progn
    (setf (aref (ceva-r cpu) rn) (ceva-bitrev16 (aref (ceva-r cpu) rn)))
    (setf (ceva-mod2 cpu) (logior (ceva-mod2 cpu) (ash 1 (+ 8 rn))))))

(defun ceva-get-icr (cpu)
  "nimc and ic0..ic2 (bits 0..3, those of mod3), lp (4), bcn (5..7)."
  (declare (type ceva cpu))
  (logior (logand (ceva-mod3 cpu) #xF) (ash (ceva-lp cpu) 4) (ash (ceva-bcn cpu) 5)))

(defun ceva-set-icr (cpu val)
  "Writing 1 to bit 4 leaves all block repeats; lp and bcn are not otherwise written."
  (declare (type ceva cpu) (type (unsigned-byte 16) val))
  (setf (ceva-mod3 cpu) (logior (logand (ceva-mod3 cpu) #xFFF0) (logand val #xF)))
  (when (/= (logand val #x10) 0)
    (setf (ceva-lp cpu) 0 (ceva-bcn cpu) 0))
  0)

(defun ceva-write-ab16 (cpu ab val)
  "A 16-bit bus value into a whole accumulator, sign-extended."
  (declare (type ceva cpu) (type (unsigned-byte 8) ab) (type (unsigned-byte 16) val))
  (ceva-sat-and-set-ab cpu ab (ceva-sext16-40 val)))

(defun ceva-write-abl (cpu ab val)
  "A 16-bit bus value into the low half of an accumulator, the rest cleared."
  (declare (type ceva cpu) (type (unsigned-byte 8) ab) (type (unsigned-byte 16) val))
  (ceva-sat-and-set-ab cpu ab val))

(defun ceva-read-abl (cpu ab)
  "The low half of an accumulator, saturated on the way out unless mod0.sat."
  (declare (type ceva cpu) (type (unsigned-byte 8) ab))
  (logand (ceva-get-sat-ab cpu ab) #xFFFF))

(defceva mov_icr_to (:asm ab) (ceva-write-ab16 cpu ab (ceva-get-icr cpu)))
(defceva mov_icr (:asm imm5) (ceva-set-icr cpu (logior (logand (ceva-get-icr cpu) #xFFE0) imm5)))
(defceva mov_icr_1 (:asm register) (ceva-set-icr cpu (ceva-read-reg5 cpu register)))

(defceva mov_ext0 (:asm imm8s) (setf (aref (ceva-ext cpu) 0) (ceva-sext8-16 imm8s)))
(defceva mov_ext1 (:asm imm8s) (setf (aref (ceva-ext cpu) 1) (ceva-sext8-16 imm8s)))
(defceva mov_ext2 (:asm imm8s) (setf (aref (ceva-ext cpu) 2) (ceva-sext8-16 imm8s)))
(defceva mov_ext3 (:asm imm8s) (setf (aref (ceva-ext cpu) 3) (ceva-sext8-16 imm8s)))

(defceva mov_eu (:asm axh memimm8)
  (let* ((w (ceva-read-memimm8 cpu memimm8))
         (v (logior (logand (ceva-get-ax cpu axh) #xFF00000000) (ash w 16))))
    (ceva-set-acc-flags cpu v)
    (ceva-set-ax cpu axh v)))

(defceva mov_memsp_to (:asm register) (ceva-write-reg5 cpu register (ceva-dmem-read cpu (ceva-sp cpu))))
(defceva mov_memsp_r6 (:asm) (setf (aref (ceva-r cpu) 6) (ceva-dmem-read cpu (ceva-sp cpu))))

(defceva mov_mixp (:asm register) (setf (ceva-mixp cpu) (ceva-read-reg5 cpu register)))
(defceva mov_mixp_to (:asm register) (ceva-write-reg5 cpu register (ceva-mixp cpu)))
(defceva mov_mixp_to_1 (:asm bx) (ceva-write-ab16 cpu bx (ceva-mixp cpu)))
(defceva mov_mixp_r6 (:asm) (setf (aref (ceva-r cpu) 6) (ceva-mixp cpu)))
(defceva mov_r6_mixp (:asm) (setf (ceva-mixp cpu) (aref (ceva-r cpu) 6)))

(defun ceva-p0h (cpu)
  (declare (type ceva cpu))
  (logand (ash (ceva-product-bus40 cpu 0) -16) #xFFFF))

(defceva mov_p0h_to (:asm bx) (ceva-write-ab16 cpu bx (ceva-p0h cpu)))
(defceva mov_p0h_to_1 (:asm register) (ceva-write-reg5 cpu register (ceva-p0h cpu)))
(defceva mov_p0h_r6 (:asm) (setf (aref (ceva-r cpu) 6) (ceva-p0h cpu)))

(defceva mov_prpage (:asm imm4) (setf (ceva-prpage cpu) imm4))
(defceva mov_prpage_1 (:asm abl) (setf (ceva-prpage cpu) (logand (ceva-get-ab cpu abl) #xF)))
(defceva mov_prpage_to (:asm abl) (ceva-write-abl cpu abl (ceva-prpage cpu)))

(defceva movd (:asm stepzids stepzids1 r45 r0123)
  (let* ((from (ceva-rn-step cpu r0123 stepzids1))
         (to (logior (ceva-rn-step cpu (+ 4 r45) stepzids) (ash (ceva-pcmhi cpu) 16)))
         (w (ceva-dmem-read cpu from)))
    (mem-write 16 (ash to 1) w :little)))

(defceva movpdw (:asm ax)
  (let ((addr (logand (ceva-get-ax cpu ax) #x3FFFF)))
    (with-isa (ceva)
      (let* ((h (mem 16 (ash addr 1)))
             (l (mem 16 (ash (+ addr 1) 1))))
        (setf (ceva-npc cpu) (logand (logior l (ash h 16)) #x3FFFF))))))

(defceva mov_29 (:asm abl ararp) (ceva-write-ararp cpu ararp (ceva-read-abl cpu abl)))
(defceva mov_30 (:asm abl sttmod) (ceva-write-sttmod cpu sttmod (ceva-read-abl cpu abl)))
(defceva mov_31 (:asm abl ararp) (ceva-write-abl cpu abl (ceva-read-ararp cpu ararp)))
(defceva mov_32 (:asm abl sttmod) (ceva-write-abl cpu abl (ceva-read-sttmod cpu sttmod)))
(defceva mov_repc_to_1 (:asm abl) (ceva-write-abl cpu abl (ceva-repc cpu)))

;; to memory through an ArRn: the address steps before the source register is read
(defceva mov_repc_to_2 (:asm arrn1 arstep1)
  (let ((address (ceva-arrn-addr cpu arrn1 arstep1)))
    (ceva-dmem-write cpu address (ceva-repc cpu))))
(defceva mov_33 (:asm arrn1 arstep1 ararp)
  (let ((address (ceva-arrn-addr cpu arrn1 arstep1)))
    (ceva-dmem-write cpu address (ceva-read-ararp cpu ararp))))
(defceva mov_34 (:asm arrn1 arstep1 sttmod)
  (let ((address (ceva-arrn-addr cpu arrn1 arstep1)))
    (ceva-dmem-write cpu address (ceva-read-sttmod cpu sttmod))))
(defceva mov_repc_2 (:asm arrn1 arstep1)
  (setf (ceva-repc cpu) (ceva-dmem-read cpu (ceva-arrn-addr cpu arrn1 arstep1))))
(defceva mov_35 (:asm ararp arrn1 arstep1)
  (ceva-write-ararp cpu ararp (ceva-dmem-read cpu (ceva-arrn-addr cpu arrn1 arstep1))))
(defceva mov_36 (:asm sttmod arrn1 arstep1)
  (ceva-write-sttmod cpu sttmod (ceva-dmem-read cpu (ceva-arrn-addr cpu arrn1 arstep1))))

(defceva mov_repc_to_3 (:asm word2) (ceva-write-memr7imm16 cpu word2 (ceva-repc cpu)))
(defceva mov_repc_3 (:asm word2) (setf (ceva-repc cpu) (ceva-read-memr7imm16 cpu word2)))

(defun ceva-do-store-pair (cpu arrn arstep hi lo)
  "Store LO at the offset address and then HI at the address, so HI stays when both are one word."
  (declare (type ceva cpu) (type (unsigned-byte 8) arrn arstep) (type (unsigned-byte 16) hi lo))
  (let* ((u (ceva-arrn-unit cpu arrn))
         (address (ceva-rn-step-ex cpu u (ceva-arstep-val cpu arstep))))
    (ceva-dmem-write cpu (ceva-offset-address cpu u address (ceva-aroffset cpu arstep) 0) lo)
    (ceva-dmem-write cpu address hi)))

(defun ceva-do-load-pair (cpu arrn arstep)
  "32 bits: the high half at the address, the low half at its offset."
  (declare (type ceva cpu) (type (unsigned-byte 8) arrn arstep))
  (let* ((u (ceva-arrn-unit cpu arrn))
         (address (ceva-rn-step-ex cpu u (ceva-arstep-val cpu arstep)))
         (lo (ceva-dmem-read cpu (ceva-offset-address cpu u address (ceva-aroffset cpu arstep) 0)))
         (hi (ceva-dmem-read cpu address)))
    (logior (ash hi 16) lo)))

(defceva mov2 (:asm arrn2 arstep2 px)
  (let ((v (if (= px 0) (ceva-p0 cpu) (ceva-p1 cpu))))
    (ceva-do-store-pair cpu arrn2 arstep2 (logand (ash v -16) #xFFFF) (logand v #xFFFF))))

(defceva mov2s (:asm arrn2 arstep2 px)
  (let ((v (ceva-product-bus40 cpu px)))
    (ceva-do-store-pair cpu arrn2 arstep2 (logand (ash v -16) #xFFFF) (logand v #xFFFF))))

(defceva mov2_1 (:asm arrn2 arstep2 px)
  (ceva-set-p32 cpu px (ceva-do-load-pair cpu arrn2 arstep2)))

(defceva mova (:asm ab arrn2 arstep2)
  (let ((v (ceva-get-sat-ab cpu ab)))
    (ceva-do-store-pair cpu arrn2 arstep2 (logand (ash v -16) #xFFFF) (logand v #xFFFF))))

(defceva mova_1 (:asm ab arrn2 arstep2)
  (ceva-sat-and-set-ab cpu ab (ceva-sext32-40 (ceva-do-load-pair cpu arrn2 arstep2))))

(defun ceva-acc-high (cpu ab)
  (declare (type ceva cpu) (type (unsigned-byte 8) ab))
  (logand (ash (ceva-get-sat-ab-noflag cpu ab) -16) #xFFFF))

(defceva movs_r6_to (:asm ax)
  (ceva-shift-bus40 cpu (ceva-sext16-40 (aref (ceva-r cpu) 6)) (ceva-sv cpu) (+ 2 ax)))

(defceva movr_r6_to (:asm ax)
  (ceva-round-word cpu (aref (ceva-r cpu) 6) ax))

(defceva mov2_axh_m_y0_m (:asm axh arrn2 arstep2)
  (ceva-do-store-pair cpu arrn2 arstep2 (ceva-acc-high cpu (+ 2 axh)) (ceva-y0 cpu)))

(defceva mov2_abh_m (:asm abh abh1 arrn1 arstep1)
  (let ((u (ceva-acc-high cpu abh))
        (v (ceva-acc-high cpu abh1)))
    (ceva-do-store-pair cpu arrn1 arstep1 u v)))

(defun ceva-do-mov2-ax (cpu ab ap si sj swap)
  "High half at i and low half at j, or SWAPped (and then j is written first)."
  (declare (type ceva cpu) (type (unsigned-byte 8) ab ap si sj swap))
  (multiple-value-bind (i j) (ceva-arp-addr-pair cpu ap si sj)
    (let* ((v (ceva-get-sat-ab-noflag cpu ab))
           (hi (logand (ash v -16) #xFFFF))
           (lo (logand v #xFFFF)))
      (ceva-dmem-write cpu (if (= swap 1) j i) hi)
      (ceva-dmem-write cpu (if (= swap 1) i j) lo))))

(defun ceva-do-mov2-to-ax (cpu ab ap si sj swap)
  (declare (type ceva cpu) (type (unsigned-byte 8) ab ap si sj swap))
  (multiple-value-bind (i j) (ceva-arp-addr-pair cpu ap si sj)
    (let ((hi (ceva-dmem-read cpu (if (= swap 1) j i)))
          (lo (ceva-dmem-read cpu (if (= swap 1) i j))))
      (ceva-set-ab cpu ab (ceva-sext32-40 (logior (ash hi 16) lo))))))

(defceva mov2_ax_mij (:asm ab arprn1 arpstep1 arpstep11)
  (ceva-do-mov2-ax cpu ab arprn1 arpstep11 arpstep1 0))
(defceva mov2_ax_mji (:asm ab arprn1 arpstep1 arpstep11)
  (ceva-do-mov2-ax cpu ab arprn1 arpstep11 arpstep1 1))
(defceva mov2_mij_ax (:asm ab arprn1 arpstep1 arpstep11)
  (ceva-do-mov2-to-ax cpu ab arprn1 arpstep11 arpstep1 0))
(defceva mov2_mji_ax (:asm arprn1 ab arpstep1 arpstep11)
  (ceva-do-mov2-to-ax cpu ab arprn1 arpstep11 arpstep1 1))

(defun ceva-do-exchange (cpu ax ap si sj side round)
  "Store the high half of a[AX] on SIDE (1: j, 0: i) and load it from the other side, ROUNDed by #x8000."
  (declare (type ceva cpu) (type (unsigned-byte 8) ax ap si sj side round))
  (multiple-value-bind (i j) (ceva-arp-addr-pair cpu ap si sj)
    (ceva-dmem-write cpu (if (= side 1) j i) (ceva-acc-high cpu (+ 2 ax)))
    (let ((w (ceva-dmem-read cpu (if (= side 1) i j))))
      (ceva-set-ax cpu ax (ceva-sext32-40 (logior (ash w 16) (if (= round 1) #x8000 0)))))))

(defceva exchange_iaj (:asm arprn2 axh arpstep2 arpstep21)
  (ceva-do-exchange cpu axh arprn2 arpstep21 arpstep2 1 0))
(defceva exchange_riaj (:asm axh arprn2 arpstep2 arpstep21)
  (ceva-do-exchange cpu axh arprn2 arpstep21 arpstep2 1 1))
(defceva exchange_jai (:asm axh arprn2 arpstep2 arpstep21)
  (ceva-do-exchange cpu axh arprn2 arpstep21 arpstep2 0 0))
(defceva exchange_rjai (:asm axh arprn2 arpstep2 arpstep21)
  (ceva-do-exchange cpu axh arprn2 arpstep21 arpstep2 0 1))
