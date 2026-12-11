;; RV64G (all 156 encodings: I, M, A, F, D, Zicsr, Zifencei) coverage,
;; encode/decode round-trips, LLVM encoding checks, and semantics tests.
(in-package :isa.rv64)

(defparameter *wrong* 0)

(defun check (label got expected)
  (unless (eql got expected)
    (format t "WRONG ~A: got #x~X want #x~X~%" label got expected)
    (incf *wrong*)))

(defun run1 (cpu name &rest fields)
  (setf (rv64-pc cpu) #x1000 (rv64-npc cpu) #x1004 (rv64-exc cpu) 0)
  (rv64-execute cpu (apply #'isa-encode 'rv64 name fields)))

;; 1. Verify all 156 generated encodings have semantics and round-trip decode.
(let ((all (rv64-encodings)) (sem (isa-insn-list 'rv64)))
  (format t "rv64g encodings: ~D, with semantics: ~D~%" (length all) (length sem))
  (check "156/156 semantics" (length sem) (length all))
  (let ((ok 0) (seed 13))
    (flet ((rnd (bits)
             (setq seed (mod (+ (* seed 1103515245) 12345) 2147483648))
             (ldb (byte bits 0) (ash seed -3))))
      (dolist (i sem)
        (dotimes (k 10)
          (let* ((plist (loop for (f pos w) in (insn-fields i)
                              append (list (intern (symbol-name f) :keyword) (rnd w))))
                 (word (apply #'isa-encode 'rv64 (insn-name i) plist)))
            (if (and (= (rv64-decode word) (insn-index i))
                     (equal (isa-fields-of 'rv64 (insn-name i) word) plist))
                (incf ok)
                (progn (format t "WRONG round-trip ~A ~S -> ~8,'0X~%" (insn-name i) plist word)
                       (incf *wrong*)))))))
    (format t "round trips: ~D~%" ok)))

;; 2. Check assembler words against llvm-mc --triple=riscv64 -mattr=+m,+a,+f,+d,+zicsr,+zifencei
(let ((words (rv64-assemble
              '((lui 1 #x12345)
                (auipc 2 #x10)
                (jal 1 -8)
                (jalr 1 2 -4)
                (mul 1 2 3)
                (amoadd.w 1 2 3 0 0)
                (fadd.s 1 2 3 0)
                (fadd.d 1 2 3 1)
                (csrrw 1 3 2)
                (fence.i))
              0))
      (llvm '(#x123450B7 #x00010117 #xFF9FF0EF #xFFC100E7 #x023100B3
              #x0021A0AF #x003100D3 #x023110D3 #x003110F3 #x0000100F)))
  (loop for w in words for e in llvm for idx from 0
        do (check (format nil "llvm word ~D" idx) w e)))

;; 3. Semantics checks across I, M, A, F, D, Zicsr, Zifencei
(let ((cpu (make-rv64)))
  (flet ((x (n) (aref (rv64-x cpu) n))
         (setx (n v) (setf (aref (rv64-x cpu) n) v))
         (f (n) (aref (rv64-f cpu) n))
         (setfreg (n v) (setf (aref (rv64-f cpu) n) v)))

    ;; --- RV64I ---
    (run1 cpu 'lui :rd 1 :imm20 #x80001)
    (check "lui sign-ext" (x 1) #xFFFFFFFF80001000)
    (run1 cpu 'auipc :rd 1 :imm20 2)
    (check "auipc" (x 1) #x3000)
    (setx 2 #xFFFFFFFFFFFFFFFB) ; -5
    (run1 cpu 'slti :rd 1 :rs1 2 :imm12 0)
    (check "slti -5 < 0" (x 1) 1)
    (run1 cpu 'sltiu :rd 1 :rs1 2 :imm12 #xFFF) ; u64(-5) < u64(-1)
    (check "sltiu -5 < -1" (x 1) 1)
    (run1 cpu 'srai :rd 1 :rs1 2 :shamtd 1)
    (check "srai -5 >> 1" (x 1) #xFFFFFFFFFFFFFFFD)
    (run1 cpu 'srli :rd 1 :rs1 2 :shamtd 60)
    (check "srli -5 >>> 60" (x 1) #xF)
    (setx 2 #x7FFFFFFF)
    (run1 cpu 'addiw :rd 1 :rs1 2 :imm12 1)
    (check "addiw wrap+sext" (x 1) #xFFFFFFFF80000000)
    (setx 2 #x0000000180000004)
    (run1 cpu 'sraw :rd 1 :rs1 2 :rs2 3)
    (check "sraw shamt 0" (x 1) #xFFFFFFFF80000004)
    (setx 3 2)
    (run1 cpu 'srlw :rd 1 :rs1 2 :rs2 3)
    (check "srlw" (x 1) #x20000001)
    (setx 4 #x3000)
    (setx 5 #x89ABCDEF)
    (run1 cpu 'sw :rs1 4 :rs2 5 :imm12hi 0 :imm12lo 0)
    (run1 cpu 'lb :rd 1 :rs1 4 :imm12 0)
    (check "lb sext" (x 1) #xFFFFFFFFFFFFFFEF)
    (run1 cpu 'lbu :rd 1 :rs1 4 :imm12 0)
    (check "lbu zext" (x 1) #xEF)
    (run1 cpu 'lh :rd 1 :rs1 4 :imm12 0)
    (check "lh sext" (x 1) #xFFFFFFFFFFFFCDEF)
    (run1 cpu 'lhu :rd 1 :rs1 4 :imm12 0)
    (check "lhu zext" (x 1) #xCDEF)
    (run1 cpu 'lw :rd 1 :rs1 4 :imm12 0)
    (check "lw sext" (x 1) #xFFFFFFFF89ABCDEF)
    (run1 cpu 'lwu :rd 1 :rs1 4 :imm12 0)
    (check "lwu zext" (x 1) #x89ABCDEF)
    (setx 1 #x2005)
    (run1 cpu 'jalr :rd 1 :rs1 1 :imm12 0) ; rd==rs1 + LSB clear
    (check "jalr link" (x 1) #x1004)
    (check "jalr target" (rv64-npc cpu) #x2004)
    (run1 cpu 'ecall)
    (check "ecall exc" (rv64-exc cpu) +exc-ecall+)
    (run1 cpu 'ebreak)
    (check "ebreak exc" (rv64-exc cpu) +exc-ebreak+)

    ;; --- RV64M ---
    (setx 2 #xFFFFFFFFFFFFFFF6) ; -10
    (setx 3 3)
    (run1 cpu 'mul :rd 1 :rs1 2 :rs2 3)
    (check "mul -10*3" (x 1) #xFFFFFFFFFFFFFFE2)
    (run1 cpu 'mulh :rd 1 :rs1 2 :rs2 3)
    (check "mulh -10*3" (x 1) #xFFFFFFFFFFFFFFFF)
    (run1 cpu 'mulhsu :rd 1 :rs1 2 :rs2 3)
    (check "mulhsu -10*3" (x 1) #xFFFFFFFFFFFFFFFF)
    (run1 cpu 'mulhu :rd 1 :rs1 2 :rs2 3)
    (check "mulhu" (x 1) 2)
    (run1 cpu 'div :rd 1 :rs1 2 :rs2 3)
    (check "div -10/3" (x 1) #xFFFFFFFFFFFFFFFD)
    (run1 cpu 'rem :rd 1 :rs1 2 :rs2 3)
    (check "rem -10%3" (x 1) #xFFFFFFFFFFFFFFFF)
    (setx 3 0)
    (run1 cpu 'div :rd 1 :rs1 2 :rs2 3)
    (check "div /0" (x 1) #xFFFFFFFFFFFFFFFF)
    (run1 cpu 'divu :rd 1 :rs1 2 :rs2 3)
    (check "divu /0" (x 1) #xFFFFFFFFFFFFFFFF)
    (run1 cpu 'rem :rd 1 :rs1 2 :rs2 3)
    (check "rem /0" (x 1) #xFFFFFFFFFFFFFFF6)
    (setx 2 #x8000000000000000)
    (setx 3 #xFFFFFFFFFFFFFFFF)
    (run1 cpu 'div :rd 1 :rs1 2 :rs2 3)
    (check "div INT64_MIN/-1" (x 1) #x8000000000000000)
    (run1 cpu 'rem :rd 1 :rs1 2 :rs2 3)
    (check "rem INT64_MIN/-1" (x 1) 0)
    (setx 2 #x80000000)
    (run1 cpu 'divw :rd 1 :rs1 2 :rs2 3)
    (check "divw INT32_MIN/-1" (x 1) #xFFFFFFFF80000000)
    (run1 cpu 'remw :rd 1 :rs1 2 :rs2 3)
    (check "remw INT32_MIN/-1" (x 1) 0)

    ;; --- RV64A ---
    (setx 4 #x3100)
    (rv-store 32 #x3100 #x00000010)
    (run1 cpu 'lr.w :rd 1 :rs1 4 :aq 0 :rl 0)
    (check "lr.w" (x 1) #x10)
    (setx 2 #x25)
    (run1 cpu 'sc.w :rd 1 :rs1 4 :rs2 2 :aq 0 :rl 0)
    (check "sc.w ok" (x 1) 0)
    (check "sc.w mem" (rv-load 32 #x3100) #x25)
    (run1 cpu 'sc.w :rd 1 :rs1 4 :rs2 2 :aq 0 :rl 0)
    (check "sc.w miss" (x 1) 1)
    (setx 2 7)
    (run1 cpu 'amoadd.w :rd 1 :rs1 4 :rs2 2 :aq 0 :rl 0)
    (check "amoadd.w old" (x 1) #x25)
    (check "amoadd.w mem" (rv-load 32 #x3100) #x2C)
    (setx 2 #xFFFFFFFFFFFFFFFB) ; -5
    (run1 cpu 'amomin.w :rd 1 :rs1 4 :rs2 2 :aq 0 :rl 0)
    (check "amomin.w mem" (rv-load 32 #x3100) #xFFFFFFFB)
    (setx 2 10)
    (run1 cpu 'amomaxu.w :rd 1 :rs1 4 :rs2 2 :aq 0 :rl 0)
    (check "amomaxu.w mem" (rv-load 32 #x3100) #xFFFFFFFB)
    (rv-store 64 #x3110 #x0100000000000005)
    (setx 4 #x3110)
    (setx 2 3)
    (run1 cpu 'amoadd.d :rd 1 :rs1 4 :rs2 2 :aq 0 :rl 0)
    (check "amoadd.d old" (x 1) #x0100000000000005)
    (check "amoadd.d mem" (rv-load 64 #x3110) #x0100000000000008)

    ;; --- RV64F ---
    (setf (rv64-fcsr cpu) 0)
    (setx 1 #x3FC00000) ; 1.5f
    (run1 cpu 'fmv.w.x :fd 1 :rs1 1)
    (check "fmv.w.x NaN-boxed" (f 1) #xFFFFFFFF3FC00000)
    (setx 1 #x40200000) ; 2.5f
    (run1 cpu 'fmv.w.x :fd 2 :rs1 1)
    (run1 cpu 'fadd.s :fd 3 :fs1 1 :fs2 2 :rm 0)
    (check "fadd.s 1.5+2.5=4.0" (f 3) #xFFFFFFFF40800000)
    (run1 cpu 'fsqrt.s :fd 4 :fs1 3 :rm 0)
    (check "fsqrt.s 4.0=2.0" (f 4) #xFFFFFFFF40000000)
    (run1 cpu 'fmadd.s :fd 5 :fs1 1 :fs2 4 :fs3 2 :rm 0) ; 1.5*2.0+2.5=5.5
    (check "fmadd.s 5.5" (f 5) #xFFFFFFFF40B00000)
    (run1 cpu 'fcvt.w.s :rd 6 :fs1 5 :rm 1) ; RTZ 5.5 -> 5, NX set
    (check "fcvt.w.s 5" (x 6) 5)
    (check "fcsr NX bit0" (logand (rv64-fcsr cpu) 1) 1)
    ;; unboxed f32 treated as canonical qNaN; fcvt.w.s(NaN) -> INT32_MAX + NV
    (setfreg 7 #x000000003F800000) ; improperly boxed!
    (run1 cpu 'fclass.s :rd 6 :fs1 7)
    (check "unboxed fclass.s qNaN" (x 6) #x200)
    (setf (rv64-fcsr cpu) 0)
    (run1 cpu 'fcvt.w.s :rd 6 :fs1 7 :rm 0)
    (check "fcvt.w.s NaN -> INT32_MAX" (x 6) #x7FFFFFFF)
    (check "fcvt.w.s NaN -> NV bit4" (rv64-fcsr cpu) #x10)
    ;; reserved rm=5 raises illegal
    (run1 cpu 'fadd.s :fd 3 :fs1 1 :fs2 2 :rm 5)
    (check "fadd.s rm=5 illegal" (rv64-exc cpu) +exc-illegal+)

    ;; --- RV64D ---
    (setf (rv64-fcsr cpu) 0)
    (run1 cpu 'fcvt.d.s :fd 10 :fs1 1 :rm 0) ; 1.5d = #x3FF8000000000000
    (check "fcvt.d.s 1.5" (f 10) #x3FF8000000000000)
    (setx 1 #x4004000000000000) ; 2.5d
    (run1 cpu 'fmv.d.x :fd 11 :rs1 1)
    (run1 cpu 'fmul.d :fd 12 :fs1 10 :fs2 11 :rm 0) ; 3.75d = #x400E000000000000
    (check "fmul.d 3.75" (f 12) #x400E000000000000)
    (run1 cpu 'fcvt.s.d :fd 13 :fs1 12 :rm 0) ; 3.75f = #x40700000
    (check "fcvt.s.d 3.75" (f 13) #xFFFFFFFF40700000)
    (run1 cpu 'flt.d :rd 6 :fs1 10 :fs2 11)
    (check "flt.d 1.5 < 2.5" (x 6) 1)
    (run1 cpu 'fclass.d :rd 6 :fs1 12)
    (check "fclass.d +normal" (x 6) #x040)
    (run1 cpu 'fcvt.lu.d :rd 6 :fs1 12 :rm 1) ; RTZ 3.75 -> 3
    (check "fcvt.lu.d 3" (x 6) 3)

    ;; --- Zicsr & Zifencei ---
    (setx 2 #x25) ; frm=1 (RTZ), fflags=5 (OF|NX)
    (run1 cpu 'csrrw :rd 1 :csr #x003 :rs1 2)
    (run1 cpu 'csrrs :rd 3 :csr #x002 :rs1 0) ; read frm
    (check "csr frm" (x 3) 1)
    (run1 cpu 'csrrs :rd 3 :csr #x001 :rs1 0) ; read fflags
    (check "csr fflags" (x 3) 5)
    (run1 cpu 'csrrci :rd 3 :csr #x001 :zimm5 1) ; clear NX
    (check "csrrci old" (x 3) 5)
    (run1 cpu 'csrrsi :rd 3 :csr #x001 :zimm5 2) ; set UF
    (check "csrrsi old" (x 3) 4)
    (check "fcsr final" (rv64-fcsr cpu) #x26)
    (run1 cpu 'fence.i)
    (check "fence.i ok" (rv64-exc cpu) 0)))

(format t "~D wrong~%" *wrong*)
(unless (= *wrong* 0) (error "~D RV64G checks failed" *wrong*))
