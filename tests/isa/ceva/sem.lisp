;;;; sem.lisp - Semantic checks for CEVA XpertTeak DSP ISA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ceva)

;;; 1. Pure A0 arithmetic/logic, 40-bit flags (fz/fm/fe/fn/fc0/fv), and ALU(And, Imm8) quirk
(let ((cpu (setup '((mov_imm8_a0l #x5A)
                    (or_imm8_a0  #xA5)
                    (xor_imm8_a0 #xFF)
                    (add_imm8_a0 #x0F)
                    (sub_imm8_a0 #x02)
                    (cmp_imm8_a0 #x0D)
                    (inc_a0)
                    (dec_a0)
                    (neg_a0)
                    (not_a0)
                    (clr_a0)
                    ;; Verify teakra Imm8 AND quirk preserves bits 8..15
                    (mov_10 #x1234 a0l)
                    (and_imm8_a0 #x0F)))))
  (steps cpu 1)
  (want "mov_imm8_a0l" (ceva-a0 cpu) #x5A)
  (steps cpu 1)
  (want "or_imm8_a0" (ceva-a0 cpu) #xFF)
  (steps cpu 1)
  (want "xor_imm8_a0" (ceva-a0 cpu) #x00)
  (want "xor fz=1" (ldb (byte 1 11) (ceva-st0 cpu)) 1)
  (steps cpu 1)
  (want "add_imm8_a0 0+0F" (ceva-a0 cpu) #x0F)
  (steps cpu 1)
  (want "sub_imm8_a0 0F-02" (ceva-a0 cpu) #x0D)
  (steps cpu 1)
  (want "cmp_imm8_a0 keeps a0" (ceva-a0 cpu) #x0D)
  (want "cmp_imm8_a0 fz=1" (ldb (byte 1 11) (ceva-st0 cpu)) 1)
  (steps cpu 2)
  (want "inc/dec roundtrip" (ceva-a0 cpu) #x0D)
  (steps cpu 1)
  (want "neg_a0 0D->FFFFFFFFFFF3" (logand (ceva-a0 cpu) #xFFFF) #xFFF3)
  (want "neg_a0 fm=1" (ldb (byte 1 10) (ceva-st0 cpu)) 1)
  (steps cpu 1)
  (want "not_a0" (logand (ceva-a0 cpu) #xFFFF) #x000C)
  (steps cpu 1)
  (want "clr_a0" (ceva-a0 cpu) 0)
  (steps cpu 2)
  (want "and_imm8_a0 preserves hi byte" (ceva-a0 cpu) #x1204))

;;; 2. 40-bit saturation (sata=0), shifts, DMEM page/Rn+StepZIDS, stack push/pop
(let ((cpu (setup '((mov_10 #x7FFF a0h)   ; a0 = 0x007FFF0000
                    (shfi a0 a0 1)       ; a0 <<= 1 -> 0x00FFFE0000
                    (mov_28 #x0000 mod0) ; enable sata=0 (bit 1 = 0)
                    (inc_a0)             ; saturates to +0x7FFFFFFF and sets flm=1
                    (mov_10 #x0100 r0)   ; DMEM ptr
                    (load_page #x02)     ; page=2 -> #x0200+off
                    (mov_10 #x0123 a0l)
                    (mov_2 a0l #x0205)   ; dmem[#x0205] <- a0l
                    (clr_a0)
                    (mov_6 #x05 a0)      ; load dmem[#x0205] -> a0
                    (mov_10 #x0400 sp)
                    (push #xBEEF)
                    (pop r1)))))
  (steps cpu 4)
  (want "sat40 clamp max signed32" (ceva-a0 cpu) #x007FFFFFFF)
  (want "sat40 latched flm=1" (ldb (byte 1 5) (ceva-st0 cpu)) 1)
  (steps cpu 6)
  (want "dmem write+read via a0l" (ceva-a0 cpu) #x0123)
  (steps cpu 3)
  (want "push #xBEEF / pop r1" (aref (ceva-r cpu) 1) #xBEEF)
  (want "sp restored to #x0400" (ceva-sp cpu) #x0400))

;;; 3. Multiply / MAC / MSU, REP single-insn loop, BKREP block loop, CALL/RET, BANK
(let ((cpu (setup `(start
                    (clr_a0)
                    ;; Initialize DMEM[0..2] = 2, 3, 4; DMEM[10..12] = 5, 6, 7
                    (mov_10 2 a0l) (mov_2 a0l 0)
                    (mov_10 3 a0l) (mov_2 a0l 1)
                    (mov_10 4 a0l) (mov_2 a0l 2)
                    (mov_10 5 a0l) (mov_2 a0l 10)
                    (mov_10 6 a0l) (mov_2 a0l 11)
                    (mov_10 7 a0l) (mov_2 a0l 12)
                    ;; REP loop: increment a0 1 + 4 = 5 times
                    (clr_a0)
                    (rep 4)
                    (inc_a0)
                    ;; Set R0=0, R4=10 and compute 3 MAC terms via BKREP (lc=2 -> 3 iters)
                    (mov_10 0 r0)
                    (mov_10 10 r4)
                    (clrp)
                    (clr_a0)
                    (bkrep 2 loop_end)
                    loop_end
                    (mul_1 mac r4 +1 r0 +1 a0)
                    (app_2 a0)
                    ;; Test subroutine call + ret + banke r0
                    (mov_10 #xAAAA r0)
                    (banke #x08) ; swap r0 <-> r0b
                    (mov_10 #x5555 r0)
                    (call sub_fn sub_fn true)
                    (trap)
                    sub_fn
                    (banke #x08) ; restore #xAAAA back into r0
                    (ret true)))))
  (ceva-run cpu 80)
  (want "ceva-run halted on trap" (ceva-stop cpu) 1)
  (want "mac dot 2*5+3*6+4*7" (ceva-a0 cpu) 56)
  (want "r0 restored via banke" (aref (ceva-r cpu) 0) #xAAAA)
  (want "r0b holds #x5555" (ceva-r0b cpu) #x5555))

;;; 4. Decode/length spot-check (1-word vs 2-word, 65466 valid primary words)
(want "ceva-length nop = 1" (ceva-length (ceva-enc/nop)) 1)
(want "ceva-length push imm16 = 2" (ceva-length (ceva-enc/push)) 2)
(let ((valid 0))
  (dotimes (i 65536)
    (let ((d (ceva-decode i)))
      (when (and d (>= d 0) (< d 502)) (incf valid))))
  (want "ceva-decode valid words = 65466" valid 65466))

;;; 5. The instructions that complete the table.  Their values were compared with a reference interpreter on
;;;    random states; here are worked cases, the encoding round trip and one run of each from a fixed state.
(defun seeded ()
  (let ((cpu (make-ceva)))
    (ceva-start cpu 0)
    (dotimes (i 8) (setf (aref (ceva-r cpu) i) (+ #x200 (* 16 i))))
    (dotimes (i #x200) (ceva-dmem-write cpu (+ #x180 i) (+ (* i 37) 11)))
    (setf (ceva-a0 cpu) #x0012345678 (ceva-a1 cpu) #xFFF0000001
          (ceva-b0 cpu) #x007FFF8000 (ceva-b1 cpu) #x00000300FF
          (ceva-x0 cpu) #x1234 (ceva-y0 cpu) #x8001 (ceva-x1 cpu) 7 (ceva-y1 cpu) #xFFFF
          (ceva-p0 cpu) #x00012345 (ceva-p1 cpu) #x80000000 (ceva-pe1 cpu) 1
          (ceva-sv cpu) 3 (ceva-sp cpu) #x300)
    cpu))

;; modulo: Rn0 with modulus 3 wraps from 3 back to 0
(let ((cpu (seeded)))
  (setf (ceva-mod2 cpu) 1 (ceva-cfgi cpu) (ash 3 7) (aref (ceva-r cpu) 0) #x203)
  (ceva-execute cpu (ceva-enc/modr 1 0))
  (want "modr +1 wraps at the modulus" (aref (ceva-r cpu) 0) #x200))

(let ((cpu (seeded)))
  (setf (aref (ceva-arp cpu) 0) #x0000 (aref (ceva-arp cpu) 1) #x0000)
  (ceva-dmem-write cpu #x200 2)
  (ceva-dmem-write cpu #x240 5)
  (ceva-execute cpu (ceva-enc/add_add 2 0 0 0))
  (want "add_add: both halves 5+2" (ceva-a0 cpu) #x70007)
  (ceva-execute cpu (ceva-enc/sub_sub 3 0 0 0))
  (want "sub_sub: both halves 5-2" (ceva-a1 cpu) #x30003))

(let ((cpu (seeded)))
  (setf (ceva-a0 cpu) 5 (ceva-a1 cpu) 9)
  (ceva-execute cpu (ceva-enc/max_ge 0 1))
  (want "max_ge takes a1" (ceva-a0 cpu) 9)
  (want "max_ge keeps r0 in mixp" (ceva-mixp cpu) #x200)
  (want "max_ge steps r0" (aref (ceva-r cpu) 0) #x201))

(let ((cpu (seeded)))
  (setf (ceva-lp cpu) 1 (ceva-bcn cpu) 1
        (aref (ceva-bkrep-start cpu) 0) #x10123 (aref (ceva-bkrep-end cpu) 0) #x20456
        (aref (ceva-bkrep-cnt cpu) 0) 77)
  (ceva-execute cpu (ceva-enc/bkrepsto_memsp 0))
  (want "bkrepsto leaves the loop" (ceva-bcn cpu) 0)
  (want "bkrepsto moves sp down 4" (ceva-sp cpu) #x2FC)
  (ceva-execute cpu (ceva-enc/bkreprst_memsp 0))
  (want "bkreprst start" (aref (ceva-bkrep-start cpu) 0) #x10123)
  (want "bkreprst end" (aref (ceva-bkrep-end cpu) 0) #x20456)
  (want "bkreprst count" (aref (ceva-bkrep-cnt cpu) 0) 77)
  (want "bkreprst sp" (ceva-sp cpu) #x300))

(let ((cpu (seeded)))
  (ceva-execute cpu (ceva-enc/tstb 0 1))
  (want "tstb: fz is the bit" (logand (ash (ceva-st0 cpu) -11) 1) (logand (ceva-read-memimm8 cpu 1) 1))
  (ceva-execute cpu (ceva-enc/mov_p0 2))
  (want "mov a0, p0 writes p0" (ceva-p0 cpu) #x12345678))

(defun hash-state (cpu)
  (let ((h 0))
    (flet ((mix (v) (setq h (logand (+ (* h 1000003) v 1) #xFFFFFFFFFFFF))))
      (mix (ceva-a0 cpu)) (mix (ceva-a1 cpu)) (mix (ceva-b0 cpu)) (mix (ceva-b1 cpu))
      (mix (ceva-x0 cpu)) (mix (ceva-x1 cpu)) (mix (ceva-y0 cpu)) (mix (ceva-y1 cpu))
      (mix (ceva-p0 cpu)) (mix (ceva-p1 cpu)) (mix (ceva-pe0 cpu)) (mix (ceva-pe1 cpu))
      (dotimes (i 8) (mix (aref (ceva-r cpu) i)))
      (dotimes (i 4) (mix (aref (ceva-ext cpu) i)))
      (mix (ceva-sp cpu)) (mix (ceva-sv cpu)) (mix (ceva-repc cpu)) (mix (ceva-mixp cpu))
      (mix (ceva-vtr0 cpu)) (mix (ceva-vtr1 cpu)) (mix (ceva-prpage cpu))
      (mix (ceva-st0 cpu)) (mix (ceva-stt0 cpu)) (mix (ceva-mod0 cpu)) (mix (ceva-mod1 cpu))
      (mix (ceva-mod2 cpu)) (mix (ceva-mod3 cpu)) (mix (ceva-npc cpu)) (mix (ceva-exc cpu))
      (dotimes (i #x200) (mix (ceva-dmem-read cpu (+ #x180 i)))))
    h))

(defmacro each-new (&rest names)
  "For each NAME: the encoder with every field 0 and with every field all ones decodes back to NAME, and the
state after one run of the all-zero and the low-bit form."
  `(let ((bad 0) (cpu nil))
     ,@(loop for n in names
             for insn = (find n (isa-insn-list 'ceva) :key #'insn-name :test #'string-equal)
             for enc = (ceva-encoder-name (insn-name insn))
             for widths = (mapcar #'third (insn-fields insn))
             for zeros = (mapcar (lambda (w) (declare (ignore w)) 0) widths)
             for ones = (mapcar (lambda (w) (1- (ash 1 w))) widths)
             for low = (mapcar (lambda (w) (declare (ignore w)) 1) widths)
             collect `(progn
                        (unless (and (= (ceva-decode (,enc ,@zeros)) ,(insn-index insn))
                                     (= (ceva-decode (,enc ,@ones)) ,(insn-index insn)))
                          (incf bad)
                          (format t "~A does not round-trip~%" ,(string n)))
                        (setq cpu (seeded))
                        (ceva-execute cpu (,enc ,@low))
                        (format t "~A ~X" ,(string-downcase (string n)) (hash-state cpu))
                        (setq cpu (seeded))
                        (ceva-execute cpu (,enc ,@zeros))
                        (format t " ~X~%" (hash-state cpu))))
     (want "new instructions that do not round-trip" bad 0)))

(each-new
  add_add add_sub add_sub_i_mov_j add_sub_j_mov_i add_sub_sv addhp and bitrev_dbrv bitrev_ebrv bkreprst
  bkreprst_memsp bkrepsto bkrepsto_memsp cbs cbs_1 cbs_2 exchange_iaj exchange_jai exchange_riaj exchange_rjai
  max2_vtr max2_vtr_1 max2_vtr_movh max2_vtr_movh_1 max2_vtr_movij max2_vtr_movji max2_vtr_movl max2_vtr_movl_1
  max_ge max_ge_r0 max_gt max_gt_r0 min2_vtr min2_vtr_1 min2_vtr_movh min2_vtr_movh_1 min2_vtr_movij
  min2_vtr_movji min2_vtr_movl min2_vtr_movl_1 min_le min_le_r0 min_lt min_lt_r0 mma_mov mma_mov_1 mma_mov_2
  mma_mov_3 mma_mov_4 mma_mov_5 mma_mov_6 mma_mov_7 mma_mx_xy mma_mx_xy_1 mma_my_my mma_my_my_1 mma_my_my_10
  mma_my_my_11 mma_my_my_2 mma_my_my_3 mma_my_my_4 mma_my_my_5 mma_my_my_6 mma_my_my_7 mma_my_my_8 mma_my_my_9
  mma_xy_mx mma_xy_mx_1 modr_ddmod modr_demod modr_dmod modr_edmod modr_eemod mov2 mov2_1 mov2_abh_m
  mov2_ax_mij mov2_ax_mji mov2_axh_m_y0_m mov2_mij_ax mov2_mji_ax mov2s mov_29 mov_30 mov_31 mov_32 mov_33
  mov_34 mov_35 mov_36 mov_eu mov_ext0 mov_ext1 mov_ext2 mov_ext3 mov_icr mov_icr_1 mov_icr_to mov_memsp_r6
  mov_memsp_to mov_mixp mov_mixp_r6 mov_mixp_to mov_mixp_to_1 mov_p0h_r6 mov_p0h_to mov_p0h_to_1 mov_prpage
  mov_prpage_1 mov_prpage_to mov_r6_mixp mov_repc_2 mov_repc_3 mov_repc_to_1 mov_repc_to_2 mov_repc_to_3
  mov_sv_app mov_sv_app_1 mov_sv_app_2 mov_sv_app_3 mov_sv_app_4 mov_sv_app_5 mov_sv_app_6 mov_sv_app_7
  mov_sv_app_8 mov_sv_app_9 mova mova_1 movd movpdw movr_r6_to movs_r6_to sqr_mpysu_add3a sqr_sqr_add3
  sqr_sqr_add3_1 sub_add sub_add_i_mov_j_sv sub_add_j_mov_i_sv sub_add_sv sub_sub tst4b tst4b_1 vtrclr vtrclr0
  vtrclr1 vtrmov vtrmov0 vtrmov1 vtrshr)

(summary)
