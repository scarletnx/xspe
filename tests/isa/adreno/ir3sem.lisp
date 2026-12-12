;;;; ir3sem.lisp - tests for ir3's non-ALU semantics (src/isa/adreno/ir3sem.lisp) and ir3exec.lisp execution.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.adreno)

;;; ---- 1. Complete ISA accounting check --------------------------------------------------------------------

(let* ((leaves (ir3-leaves))
       (none (ir3-op-not-described))
       (alu-names (remove-duplicates (mapcar #'ir3s-name (ir3-sem-list)) :test #'string=))
       (op-names (mapcar #'ir3o-name (ir3-op-sem-list)))
       (all-leaves (remove-duplicates
                    (mapcar #'ir3-leaf-name
                            (remove-if-not (lambda (l) (string= (ir3-leaf-root l) "#instruction")) *ir3-all-leaves*))
                    :test #'string=))
       (all-done (count-if (lambda (n) (or (find-ir3-sem n 32) (find-ir3-sem n 16) (find-ir3-op-sem n))) all-leaves)))
  (format t "model ~(~A~) (gen ~D): ~D leaves on model, ~D described, ~D refused~%"
          (adreno-model) (ir3-gen) (length leaves) (- (length leaves) (length none)) (length none))
  (format t "all generations: ~D / ~D instructions described (~D ALU + ~D non-ALU), ~D refused~%"
          all-done (length all-leaves) (length alu-names) (length op-names) (- (length all-leaves) all-done))
  (dolist (r none)
    (format t "  refused ~A: ~A~%" (first r) (second r))))

;;; ---- helpers to assemble and run small ir3 programs ------------------------------------------------------

(defun run-prog (words &key (groups 1) (local 4) (consts (make-array 64 :initial-element 0))
                            (mem (make-array 64 :initial-element 0))
                            (bases (make-array 8 :initial-element 0)) inputs)
  (let* ((n (length words))
         (code (make-array n :initial-contents words))
         (ok (ir3-exec code n groups local consts mem bases inputs)))
    (unless (= ok 1) (error "ir3-exec failed (~D)" ok))
    (values *ix-regs* mem consts)))

(defun lane-vals (regs reg &optional (local 4))
  (loop for l below local collect (aref (aref regs l) reg)))

(defun gpr (r) (ir3-encode "#multisrc-gpr" :src r))
(defun imm (v) (ir3-encode "#mulitsrc-immed" :immed (logand v #x7FF)))
(defun movi (dst val &optional (tp 3))
  (ir3-encode "mov-immed" :dst dst :src (logand val #xFFFFFFFF) :src_type tp :dst_type tp))
(defun movg (dst src &optional (st 3) (dt 3))
  (ir3-encode "mov-gpr" :dst dst :src src :src_type st :dst_type dt))

;;; ---- 2. Cat0 control flow, predication, wave election, preamble ------------------------------------------

;; braa / brao: p0.x = (lane < 2), p0.y = (lane & 1)
;; braa p0.x, p0.y -> taken only for lane 1; brao p0.x, p0.y -> taken for lanes 0, 1, 3
(multiple-value-bind (regs)
    (run-prog
     (list
      (ir3-encode "cmps.u" :dst #xf8 :src1 (gpr 0) :src2 (imm 2) :cond 0 :full 1)        ; p0.x = (l < 2)
      (ir3-encode "and.b" :dst 4 :src1 (gpr 0) :src2 (imm 1) :full 1)                    ; r1.x = l & 1
      (ir3-encode "cmps.u" :dst #xf9 :src1 (gpr 4) :src2 (imm 0) :cond 5 :full 1)        ; p0.y = (l&1 != 0)
      (ir3-encode "braa" :comp1 0 :inv1 0 :comp2 1 :inv2 0 :immed 2)                     ; if p0.x && p0.y -> +2
      (movi 8 10)                                                                        ; r2.x = 10
      (ir3-encode "brao" :comp1 0 :inv1 0 :comp2 1 :inv2 0 :immed 2)                     ; if p0.x || p0.y -> +2
      (movi 9 20)                                                                        ; r2.y = 20 (only lane 2)
      (ir3-encode "end")))
  (format t "cat0 braa/brao: r2.x=~{~D~^,~} r2.y=~{~D~^,~}~%" (lane-vals regs 8) (lane-vals regs 9)))

;; bany / ball across 4 lanes
(multiple-value-bind (regs)
    (run-prog
     (list
      (ir3-encode "cmps.u" :dst #xf8 :src1 (gpr 0) :src2 (imm 3) :cond 4 :full 1)        ; p0.x = (l == 3)
      (ir3-encode "bany" :comp1 0 :inv1 0 :immed 2)                                      ; any true -> skip mov 1
      (movi 4 1)
      (ir3-encode "ball" :comp1 0 :inv1 0 :immed 2)                                      ; not all true -> falls through
      (movi 5 2)
      (ir3-encode "cmps.u" :dst #xf9 :src1 (gpr 0) :src2 (imm 10) :cond 0 :full 1)       ; p0.y = (l < 10), all true
      (ir3-encode "ball" :comp1 1 :inv1 0 :immed 2)                                      ; all true -> skip mov 3
      (movi 6 3)
      (ir3-encode "end")))
  (format t "cat0 bany/ball: r1.x=~{~D~^,~} r1.y=~{~D~^,~} r1.z=~{~D~^,~}~%"
          (lane-vals regs 4) (lane-vals regs 5) (lane-vals regs 6)))

;; brac: bit 3 of *ix-bool-cf-mask*
(let ((*ix-bool-cf-mask* #b1000))
  (multiple-value-bind (regs)
      (run-prog
       (list
        (ir3-encode "brac" :index 3 :immed 2)                                            ; bit 3 set -> skip
        (movi 4 11)
        (ir3-encode "brac" :index 2 :immed 2)                                            ; bit 2 clear -> fall through
        (movi 5 22)
        (ir3-encode "end"))
       :local 2)
    (format t "cat0 brac: r1.x=~D r1.y=~D~%" (aref (aref regs 0) 4) (aref (aref regs 0) 5))))

;; call / ret
(multiple-value-bind (regs)
    (run-prog
     (list
      (movi 4 5)                                                                         ; pc 0: r1.x = 5
      (ir3-encode "call" :immed 3)                                                       ; pc 1: call pc 4
      (ir3-encode "add.u" :dst 4 :src1 (gpr 4) :src2 (imm 100) :full 1)                  ; pc 2: r1.x += 100
      (ir3-encode "end")                                                                 ; pc 3: end
      (ir3-encode "add.u" :dst 4 :src1 (gpr 4) :src2 (gpr 0) :full 1)                    ; pc 4: r1.x += lane
      (ir3-encode "ret")))                                                               ; pc 5: ret -> pc 2
  (format t "cat0 call/ret: r1.x=~{~D~^,~}~%" (lane-vals regs 4)))

;; predt / predf / prede
(multiple-value-bind (regs)
    (run-prog
     (list
      (ir3-encode "and.b" :dst 4 :src1 (gpr 0) :src2 (imm 1) :full 1)                    ; r1.x = l & 1
      (ir3-encode "cmps.u" :dst #xf8 :src1 (gpr 4) :src2 (imm 0) :cond 4 :full 1)        ; p0.x = even
      (ir3-encode "predt")                                                               ; even lanes active
      (movi 8 100)                                                                       ; r2.x = 100 (even)
      (ir3-encode "predf")                                                               ; odd lanes active
      (movi 8 200)                                                                       ; r2.x = 200 (odd)
      (ir3-encode "prede")                                                               ; all active
      (ir3-encode "add.u" :dst 8 :src1 (gpr 8) :src2 (gpr 0) :full 1)                    ; r2.x += lane
      (ir3-encode "end")))
  (format t "cat0 predt/predf/prede: r2.x=~{~D~^,~}~%" (lane-vals regs 8)))

;; getone + getlast (8 lanes: getone elects lane 0; getlast lets lane 7 fall through)
(multiple-value-bind (regs)
    (run-prog
     (list
      (ir3-encode "getone" :immed 2)
      (movi 4 1)                                                                         ; only lane 0
      (ir3-encode "getlast" :w 2 :immed 2)                                               ; lanes 0..6 jump, lane 7 falls through
      (movi 5 7)                                                                         ; only lane 7
      (ir3-encode "end"))
     :local 8)
  (format t "cat0 getone/getlast: r1.x=~{~D~^,~} r1.y=~{~D~^,~}~%"
          (lane-vals regs 4 8) (lane-vals regs 5 8)))

;; shps + getone + stc + shpe (shader preamble populating c0.x..c0.y)
(multiple-value-bind (regs mem consts)
    (run-prog
     (list
      (ir3-encode "shps" :immed 6)                                                       ; pc 0
      (ir3-encode "getone" :immed 5)                                                     ; pc 1
      (movi 4 42)                                                                        ; pc 2: r1.x = 42
      (movi 5 99)                                                                        ; pc 3: r1.y = 99
      (ir3-encode "stc" :dst 0 :src 4 :size 2 :type 3)                                   ; pc 4: c[0..1] = 42, 99
      (ir3-encode "shpe")                                                                ; pc 5
      (ir3-encode "mov-const" :dst 8 :src 0 :src_type 3 :dst_type 3)                     ; pc 6: r2.x = c[0]
      (ir3-encode "mov-const" :dst 9 :src 1 :src_type 3 :dst_type 3)                     ; pc 7: r2.y = c[1]
      (ir3-encode "end")))
  (declare (ignore mem))
  (format t "cat0 shps/shpe + stc: c0=(~D,~D) r2.x=~{~D~^,~} r2.y=~{~D~^,~}~%"
          (aref consts 0) (aref consts 1) (lane-vals regs 8) (lane-vals regs 9)))

;;; ---- 3. Cat1 moves, conversions, relative addressing, movs, swz/gat/sct, movmsk --------------------------

;; conversions via mov-gpr (s32->f32, f32->s32, s16->s32), relative gpr/const/dst via a0.x
(let ((consts (make-array 16 :initial-element 0)))
  (setf (aref consts 3) 777)
  (multiple-value-bind (regs)
      (run-prog
       (list
        (movi 4 #xFFFFFFFB 5)                                                            ; r1.x = -5 (s32)
        (ir3-encode "mov-gpr" :dst 5 :src 4 :src_type 5 :dst_type 1 :round 1)            ; r1.y = s32->f32(-5) = C0A00000
        (ir3-encode "mov-gpr" :dst 6 :src 5 :src_type 1 :dst_type 5 :round 0)            ; r1.z = f32->s32 = FFFFFFFB
        ;; mova a0.x, 2 (s16), read c<a0.x + 1> = c[3] = 777, store to r<a0.x + 6> = r[8]
        (movi #xf4 2 4)                                                                  ; a0.x = 2
        (ir3-encode "mov-relconst" :dst 7 :src 1 :src_type 3 :dst_type 3)                ; r1.w = c[2+1] = 777
        (ir3-encode "mov-gpr" :dst 6 :dst_rel 1 :src 7 :src_type 3 :dst_type 3)          ; r[2+6] = r2.x = 777
        (ir3-encode "mov-relgpr" :dst 9 :src 6 :src_type 3 :dst_type 3)                  ; r2.y = r[2+6] = 777
        (ir3-encode "end"))
       :local 1 :consts consts)
    (format t "cat1 cov+rel: s32->f32=~8,'0X f32->s32=~8,'0X relconst=~D reldst=~D relgpr=~D~%"
            (aref (aref regs 0) 5) (aref (aref regs 0) 6) (aref (aref regs 0) 7)
            (aref (aref regs 0) 8) (aref (aref regs 0) 9))))

;; movs-immed, movs-a0, swz, gat, sct, movmsk
(multiple-value-bind (regs)
    (run-prog
     (list
      (ir3-encode "add.u" :dst 4 :src1 (gpr 0) :src2 (imm 10) :full 1)                   ; r1.x = 10 + lane
      (ir3-encode "movs-immed" :dst #xc1 :src 4 :invocation 2 :src_type 3 :dst_type 3)   ; r48.y = lane 2's r1.x = 12
      (movi #xf4 3 4)                                                                    ; a0.x = 3
      (ir3-encode "movs-a0" :dst #xc2 :src 4 :src_type 3 :dst_type 3)                    ; r48.z = lane 3's r1.x = 13
      ;; swz: swap r1.x and r1.y in parallel
      (movi 5 99)                                                                        ; r1.y = 99
      (ir3-encode "swz" :dst0 4 :dst1 5 :src0 5 :src1 4 :src_type 3 :dst_type 3)         ; r1.x=99, r1.y=10+lane
      ;; gat: gather r0.x, r1.x, r1.y, r48.y into r2.xyzw (8..11)
      (ir3-encode "gat" :dst0 8 :src0 0 :src1 4 :src2 5 :src3 #xc1 :src_type 3 :dst_type 3)
      ;; sct: scatter r2.xyzw into r3.w, r3.z, r3.y, r3.x (15, 14, 13, 12)
      (ir3-encode "sct" :dst0 15 :dst1 14 :dst2 13 :dst3 12 :src0 8 :src_type 3 :dst_type 3)
      ;; movmsk: all 4 lanes active -> #xF; then only odd lanes -> #xA
      (ir3-encode "movmsk" :dst 16 :repeat 0)
      (ir3-encode "and.b" :dst 18 :src1 (gpr 0) :src2 (imm 1) :full 1)
      (ir3-encode "cmps.u" :dst #xf8 :src1 (gpr 18) :src2 (imm 0) :cond 5 :full 1)
      (ir3-encode "predt")
      (ir3-encode "movmsk" :dst 17 :repeat 0)
      (ir3-encode "prede")
      (ir3-encode "end")))
  (format t "cat1 movs: imm=~D a0=~D; swz l1=(~D,~D); sct l1=(~D,~D,~D,~D); movmsk all=~X odd=~X~%"
          (aref (aref regs 0) #xc1) (aref (aref regs 0) #xc2)
          (aref (aref regs 1) 4) (aref (aref regs 1) 5)
          (aref (aref regs 1) 12) (aref (aref regs 1) 13) (aref (aref regs 1) 14) (aref (aref regs 1) 15)
          (aref (aref regs 0) 16) (aref (aref regs 1) 17)))

;;; ---- 4. Cat2 flat.b and Cat3 wmm / wmm.accu --------------------------------------------------------------

(let ((inputs (make-array 16 :initial-element 0)))
  (dotimes (l 4) (setf (aref inputs (+ 8 l)) (+ #x100 l)))
  (multiple-value-bind (regs)
      (run-prog
       (list
        (ir3-encode "flat.b" :dst 4 :src1 (imm 1) :src2 (imm 1) :full 1)
        (ir3-encode "end"))
       :inputs inputs)
    (format t "cat2 flat.b: r1.x=~{~X~^,~}~%" (lane-vals regs 4))))

;; wmm & wmm.accu: x=(1,2,3,4), y=(1,2,3,4) -> y_sum=10, result=(10,20,30,40)
;; wmm.accu on same dst -> dst.x=10 (overwritten), dst.yzw=(40,60,80)
(multiple-value-bind (regs)
    (run-prog
     (list
      (movi 4 #x3F800000 1) (movi 5 #x40000000 1) (movi 6 #x40400000 1) (movi 7 #x40800000 1)
      (ir3-encode "wmm" :dst 8 :src1 (ir3-encode "#cat3-src-gpr" :src 4) :src2 4 :src3 0 :full 1 :dst_full 1)
      (ir3-encode "wmm.accu" :dst 12 :src1 (ir3-encode "#cat3-src-gpr" :src 4) :src2 4 :src3 0 :full 1 :dst_full 1)
      ;; run wmm.accu a second time into r2.xyzw (8..11) which already holds (10,20,30,40)
      (ir3-encode "wmm.accu" :dst 8 :src1 (ir3-encode "#cat3-src-gpr" :src 4) :src2 4 :src3 0 :full 1 :dst_full 1)
      (ir3-encode "end"))
     :local 1)
  (let ((r (aref regs 0)))
    (format t "cat3 wmm/wmm.accu: first=(~8,'0X,~8,'0X,~8,'0X,~8,'0X) accu=(~8,'0X,~8,'0X,~8,'0X,~8,'0X)~%"
            (aref r 12) (aref r 13) (aref r 14) (aref r 15)
            (aref r 8) (aref r 9) (aref r 10) (aref r 11))))

;;; ---- 5. Cat5 brcst.active, quad_shuffle.*, isam/gather4/getinfo/rgetpos ----------------------------------

;; brcst.active.w8: Mesa's worked example from ir3-cat5.xml:611-621
;; All 8 lanes active: SRC=10..17, DST_before=100..107 -> DST_after=100,101,102,103,13,13,13,13
;; Lanes 2 and 3 inactive: DST_after for lanes 4..7 = 11,11,11,11
(multiple-value-bind (regs)
    (run-prog
     (list
      (ir3-encode "add.u" :dst 4 :src1 (gpr 0) :src2 (imm 10) :full 1)                   ; r1.x = 10 + l
      (ir3-encode "add.u" :dst 8 :src1 (gpr 0) :src2 (imm 100) :full 1)                  ; r2.x = 100 + l
      (ir3-encode "brcst.active" :dst 8 :src1 4 :w 2 :type 3 :wrmask 1 :full 1)          ; w8 all active
      ;; now mask out lanes 2 and 3 (active iff l < 2 || l >= 4)
      (ir3-encode "add.u" :dst 9 :src1 (gpr 0) :src2 (imm 200) :full 1)                  ; r2.y = 200 + l
      (ir3-encode "cmps.u" :dst #xf8 :src1 (gpr 0) :src2 (imm 2) :cond 0 :full 1)        ; l < 2
      (ir3-encode "cmps.u" :dst 10 :src1 (gpr 0) :src2 (imm 4) :cond 3 :full 1)          ; l >= 4
      (ir3-encode "or.b" :dst #xf8 :src1 (gpr #xf8) :src2 (gpr 10) :full 1)              ; p0.x = (l<2 || l>=4)
      (ir3-encode "predt")
      (ir3-encode "brcst.active" :dst 9 :src1 4 :w 2 :type 3 :wrmask 1 :full 1)          ; w8 with lanes 2,3 inactive
      (ir3-encode "prede")
      (ir3-encode "end"))
     :local 8)
  (format t "cat5 brcst.active.w8: all=~{~D~^,~} masked=~{~D~^,~}~%"
          (lane-vals regs 8 8) (lane-vals regs 9 8)))

;; quad_shuffle.horiz, .vert, .diag, .brcst
(multiple-value-bind (regs)
    (run-prog
     (list
      (ir3-encode "add.u" :dst 4 :src1 (gpr 0) :src2 (imm 10) :full 1)                   ; r1.x = 10,11,12,13
      (movi 5 2)                                                                         ; r1.y = 2
      (ir3-encode "quad_shuffle.horiz" :dst 8 :src1 4 :type 3 :wrmask 1 :full 1)         ; 11,10,13,12
      (ir3-encode "quad_shuffle.vert" :dst 9 :src1 4 :type 3 :wrmask 1 :full 1)          ; 12,13,10,11
      (ir3-encode "quad_shuffle.diag" :dst 10 :src1 4 :type 3 :wrmask 1 :full 1)         ; 13,12,11,10
      (ir3-encode "quad_shuffle.brcst" :dst 11 :src1 4 :src2 5 :type 3 :wrmask 1 :full 1); 12,12,12,12
      (ir3-encode "end")))
  (format t "cat5 quad_shuffle: h=~{~D~^,~} v=~{~D~^,~} d=~{~D~^,~} b=~{~D~^,~}~%"
          (lane-vals regs 8) (lane-vals regs 9) (lane-vals regs 10) (lane-vals regs 11)))

;; cat5 texture ops via *ix-sampler* (isam, gather4r, getinfo, rgetpos)
(let ((*ix-sampler* (lambda (name tex samp srcs second p lane)
                      (declare (ignore samp srcs second p lane))
                      (cond ((string= name "isam") (list (+ 10 tex) (+ 20 tex) 0 0))
                            ((string= name "gather4r") '(1 2 3 4))
                            ((string= name "getinfo") '(14 8 5 4))
                            ((string= name "rgetpos") '(#x3E800000 #xBE800000 0 0))
                            (t '(0 0 0 0))))))
  (multiple-value-bind (regs)
      (run-prog
       (list
        (ir3-encode "isam" :dst 4 :src1 0 :tex 3 :type 3 :wrmask 3 :full 1)
        (ir3-encode "gather4r" :dst 8 :src1 0 :tex 0 :samp 0 :type 3 :wrmask #xF :full 1)
        (ir3-encode "getinfo" :dst 12 :tex 0 :type 3 :wrmask #xF :full 1)
        (ir3-encode "rgetpos" :dst 16 :src1 0 :type 1 :wrmask 3 :full 1)
        (ir3-encode "end"))
       :local 1)
    (let ((r (aref regs 0)))
      (format t "cat5 tex: isam=(~D,~D) gather4r=(~D,~D,~D,~D) getinfo=(~D,~D,~D,~D) rgetpos=(~8,'0X,~8,'0X)~%"
              (aref r 4) (aref r 5) (aref r 8) (aref r 9) (aref r 10) (aref r 11)
              (aref r 12) (aref r 13) (aref r 14) (aref r 15) (aref r 16) (aref r 17)))))

;;; ---- 6. Cat6 memory (ldl/stl, ldp/stp, ldg/stg, ldg.a/stg.a, ldc/ldc.k), shfl, IDs, atomics --------------

;; ldl/stl + bar + ldp/stp (private per-lane isolation)
(multiple-value-bind (regs)
    (run-prog
     (list
      (ir3-encode "shl.b" :dst 4 :src1 (gpr 0) :src2 (imm 2) :full 1)                    ; r1.x = lane * 4
      (ir3-encode "add.u" :dst 5 :src1 (gpr 0) :src2 (imm 50) :full 1)                   ; r1.y = 50 + lane
      (ir3-encode "stl" :dst 4 :src 5 :size 1 :type 3)                                   ; lmem[l] = 50 + l
      (ir3-encode "bar" :l 1 :w 1 :r 1)
      ;; read neighbor's local mem slot: ((lane + 1) & 3) * 4
      (ir3-encode "add.u" :dst 6 :src1 (gpr 0) :src2 (imm 1) :full 1)
      (ir3-encode "and.b" :dst 6 :src1 (gpr 6) :src2 (imm 3) :full 1)
      (ir3-encode "shl.b" :dst 6 :src1 (gpr 6) :src2 (imm 2) :full 1)
      (ir3-encode "ldl" :dst 8 :src 6 :size 1 :type 3)                                   ; r2.x = 51,52,53,50
      ;; stp / ldp at private offset 0 (same address 0, distinct per lane!)
      (movi 7 0)
      (ir3-encode "stp" :dst 7 :src 5 :size 1 :type 3)
      (ir3-encode "ldp" :dst 9 :src 7 :size 1 :type 3)                                   ; r2.y = 50,51,52,53
      (ir3-encode "end")))
  (format t "cat6 ldl/stl+ldp/stp: ldl=~{~D~^,~} ldp=~{~D~^,~}~%"
          (lane-vals regs 8) (lane-vals regs 9)))

;; ldg/stg + ldg.a/stg.a + ldc/ldc.k + resinfo.b/resbase
(let ((*ix-ubos* (vector (make-array 8 :initial-contents '(11 22 33 44 55 66 77 88))))
      (*ix-resinfo* (lambda (uav d) (declare (ignore uav d)) '(640 480 1)))
      (*ix-resbase* (lambda (uav) (declare (ignore uav)) '(#xDEAD0000 #x0000BEEF))))
  (multiple-value-bind (regs mem consts)
      (run-prog
       (list
        (movi 4 16)                                                                      ; base byte addr = 16 (word 4)
        (movi 5 0)                                                                       ; hi 32 bits = 0
        (movi 6 #x1234)                                                                  ; value to store
        (ir3-encode "stg" :src1 4 :src3 6 :off_lo 4 :size 1 :type 3)                     ; mem[5] = 0x1234
        (ir3-encode "ldg" :dst 7 :src1 4 :off 4 :size 1 :type 3)                         ; r1.w = 0x1234
        ;; ldg.a / stg.a (encoding differs between gen 600 and gen 700+)
        (movi 8 2)                                                                       ; index = 2 (a6xx: *4 = +8; a8xx: +2)
        (macrolet ((gen-a (a6 a7) (if (< (ir3-gen) 700) a6 a7)))
          (gen-a (ir3-encode "stg.a" :src1 4 :src2 8 :src2_shift 0 :off 1 :src3 6 :size 1 :type 3)
                 (ir3-encode "stg.a" :src1 4 :src2 8 :off 10 :src3 6 :size 1 :type 3)))
        (macrolet ((gen-a (a6 a7) (if (< (ir3-gen) 700) a6 a7)))
          (gen-a (ir3-encode "ldg.a" :dst 9 :src1 4 :src2 8 :src2_shift 0 :off 1 :size 1 :type 3)
                 (ir3-encode "ldg.a" :dst 9 :src1 4 :src2 8 :off 10 :size 1 :type 3)))
        ;; ldc (vec4 1, comp 1 -> 66, 77) and ldc.k (vec4 0 -> consts[4..7])
        (ir3-encode "ldc" :dst 10 :ubo 0 :src1 1 :src1_im 1 :offset 1 :type_size_minus_one 1)
        (movi #xf5 4 2)                                                                  ; a1.x = 4
        (ir3-encode "ldc.k" :ubo 0 :src1 0 :src1_im 1 :load_size_minus_one 0)
        (ir3-encode "resinfo.b" :dst 12 :uav 0 :d_minus_one 2 :type 3)
        (ir3-encode "resbase" :dst 16 :uav 0 :type 3)
        (ir3-encode "end"))
       :local 1)
    (let ((r (aref regs 0)))
      (format t "cat6 ldg/stg/ldc/res: ldg=~X ldg.a=~X mem7=~X ldc=(~D,~D) ldc.k=(~D,~D,~D,~D) resinfo=(~D,~D,~D) resbase=(~8,'0X,~8,'0X)~%"
              (aref r 7) (aref r 9) (aref mem 7) (aref r 10) (aref r 11)
              (aref consts 4) (aref consts 5) (aref consts 6) (aref consts 7)
              (aref r 12) (aref r 13) (aref r 14) (aref r 16) (aref r 17)))))

;; shfl (all 5 modes: xor, up, down, rup, rdown) + getfiberid/getwid/getspid
(let ((*ix-sp-id* 3))
  (multiple-value-bind (regs)
      (run-prog
       (list
        (ir3-encode "add.u" :dst 4 :src1 (gpr 0) :src2 (imm 10) :full 1)                 ; 10,11,12,13
        (ir3-encode "shfl" :dst 8 :src1 4 :src2 1 :src2_im 1 :mode 1 :type 3)            ; xor 1 -> 11,10,13,12
        (ir3-encode "shfl" :dst 9 :src1 4 :src2 1 :src2_im 1 :mode 2 :type 3)            ; up 1  -> 0,10,11,12
        (ir3-encode "shfl" :dst 10 :src1 4 :src2 1 :src2_im 1 :mode 3 :type 3)           ; down 1 -> 11,12,13,0
        (ir3-encode "shfl" :dst 11 :src1 4 :src2 1 :src2_im 1 :mode 6 :type 3)           ; rup 1 -> 13,10,11,12
        (ir3-encode "shfl" :dst 12 :src1 4 :src2 1 :src2_im 1 :mode 7 :type 3)           ; rdown 1 -> 11,12,13,10
        (ir3-encode "getfiberid" :dst 13 :type 3)
        (ir3-encode "getwid" :dst 14 :type 3)
        (ir3-encode "getspid" :dst 15 :type 3)
        (ir3-encode "end")))
    (format t "cat6 shfl: xor=~{~D~^,~} up=~{~D~^,~} dn=~{~D~^,~} rup=~{~D~^,~} rdn=~{~D~^,~}; ids=(~{~D~^,~};w=~D;sp=~D)~%"
            (lane-vals regs 8) (lane-vals regs 9) (lane-vals regs 10) (lane-vals regs 11) (lane-vals regs 12)
            (lane-vals regs 13) (aref (aref regs 0) 14) (aref (aref regs 0) 15))))

;; atomics: local, bindless (atomic.b.*), and global (atomic.g.*)
(let ((lmem (make-array 16 :initial-element 0)))
  (setf (aref lmem 0) 10 (aref lmem 1) #xFF)
  (let ((*ix-local-mem* lmem))
    (multiple-value-bind (regs mem)
        (run-prog
         (list
          (movi 4 0)                                                                     ; byte addr 0 -> lmem[0]
          (movi 5 5)                                                                     ; data = 5
          (ir3-encode "atomic.add" :dst 8 :src1 4 :src2 5 :type 3)                       ; 10 -> 15, old=10
          (ir3-encode "atomic.sub" :dst 9 :src1 4 :src2 5 :type 3)                       ; 15 -> 10, old=15
          (movi 6 10) (movi 7 42)                                                        ; cmp=10, val=42
          (ir3-encode "atomic.cmpxchg" :dst 10 :src1 4 :src2 6 :type 3)                  ; 10->42, old=10
          (movi 11 4) (movi 12 #x0F)                                                     ; lmem[1] = #xFF
          (ir3-encode "atomic.and" :dst 13 :src1 11 :src2 12 :type 3)                    ; #xFF -> #x0F
          (ir3-encode "atomic.or" :dst 14 :src1 11 :src2 5 :type 3)                      ; #x0F -> #x0F
          (ir3-encode "atomic.xor" :dst 15 :src1 11 :src2 12 :type 3)                    ; #x0F -> 0
          ;; bindless atomic.b.add, atomic.b.max, atomic.b.cmpxchg on mem[0]
          (movi 16 0) (movi 17 7)                                                        ; pair r4.xy: data=7
          (ir3-encode "atomic.b.add" :src1 16 :src2 4 :uav 0 :type 3)                    ; mem[0]: 0 -> 7
          (movi 17 20)
          (ir3-encode "atomic.b.max" :src1 16 :src2 4 :uav 0 :type 3)                    ; mem[0]: 7 -> 20
          (movi 17 20) (movi 18 99)                                                      ; triple: cmp=20, val=99
          (ir3-encode "atomic.b.cmpxchg" :src1 16 :src2 4 :uav 0 :type 3)                ; mem[0]: 20 -> 99
          ;; global atomic.g.add on mem[1] (byte addr 4)
          (movi 20 4) (movi 21 0) (movi 22 33)
          (ir3-encode "atomic.g.add" :dst 23 :src1 20 :src2 22 :type 3)                  ; mem[1]: 0 -> 33
          (ir3-encode "end"))
         :local 1)
      (let ((r (aref regs 0)))
        (format t "cat6 atomics: local=(~D,~D) old=(~D,~D,~D) mem=(~D,~D) b.old=~D g.old=~D~%"
                (aref lmem 0) (aref lmem 1) (aref r 8) (aref r 9) (aref r 10)
                (aref mem 0) (aref mem 1) (aref r 16) (aref r 23))))))

;;; ---- 7. Cat7 sync/cache/sleep/lock/alias + gen>=700 stsc & ray_intersection ------------------------------

(macrolet ((gen700-cat7 ()
             (when (>= (ir3-gen) 700)
               `(list
                 (ir3-encode "ccinv")
                 (ir3-encode "lock")
                 (ir3-encode "unlock")
                 (ir3-encode "alias" :scope_hi 0 :scope_lo 0 :dst 4 :src #x3F800000 :src_reg_type 2 :type_size 1))))
           (gen700-extra ()
             (when (>= (ir3-gen) 700)
               `(let ((*ix-shared-consts* (make-array 8 :initial-contents '(100 200 300 400 0 0 0 0)))
                      (*ix-ray* (lambda (lo hi idx ray flags lane)
                                  (declare (ignore hi idx ray flags lane))
                                  (list lo 1 2 3 4))))
                  (multiple-value-bind (regs mem consts)
                      (run-prog
                       (list
                        (ir3-encode "stsc" :dst_lo 2 :dst_hi 0 :src 1 :size 2 :type 3)
                        (movi 4 #xCAFE) (movi 5 0)
                        (ir3-encode "ray_intersection" :dst 8 :src1 4 :src2 0 :src3 16 :src4 0)
                        (ir3-encode "end"))
                       :local 1)
                    (declare (ignore mem))
                    (let ((r (aref regs 0)))
                      (format t "gen700+ stsc/ray: c2..3=(~D,~D) ray=(~X,~D,~D,~D,~D)~%"
                              (aref consts 2) (aref consts 3)
                              (aref r 8) (aref r 9) (aref r 10) (aref r 11) (aref r 12))))))))
  (multiple-value-bind (regs)
      (run-prog
       (append
        (list
         (ir3-encode "sleep" :duration 0)
         (ir3-encode "icinv")
         (ir3-encode "dccln" :type 1)
         (ir3-encode "dcinv" :type 1)
         (ir3-encode "dcflu" :type 1)
         (ir3-encode "fence" :g 1 :l 1 :r 1 :w 1))
        (gen700-cat7)
        (list (movi 4 123) (ir3-encode "end")))
       :local 1)
    (format t "cat7 sync/cache: r1.x=~D aliases=~D~%" (aref (aref regs 0) 4) (length *ix-aliases*)))
  (gen700-extra))

;;; ---- 8. Complete ISA coverage: remaining cat0/1/2/3/5 instructions ---------------------------------------

;; cat0 emit, cut, flow_rev, bkt, brax
(let ((*ix-aux-cond* t))
  (multiple-value-bind (regs)
      (run-prog
       (list
        (ir3-encode "emit")
        (ir3-encode "cut")
        (ir3-encode "flow_rev")
        (ir3-encode "bkt" :immed 2)                                                      ; skip mov 11
        (movi 4 11)
        (ir3-encode "brax" :immed 2)                                                     ; aux-cond true -> skip mov 22
        (movi 5 22)
        (movi 6 33)
        (ir3-encode "end"))
       :local 2)
    (format t "cat0 emit/cut/bkt/brax: gs=~D bkt=~D r1=(~D,~D,~D)~%"
            (length *ix-gs-events*) (length *ix-breakpoints*)
            (aref (aref regs 0) 4) (aref (aref regs 0) 5) (aref (aref regs 0) 6))))

;; cat2 cmpv.f/u/s, rndaz.f, setrm, shb, msad + cat3 mad.u16/s16/sh.u16/u24 + sel.s16/s32/f16/f32
(multiple-value-bind (regs)
    (run-prog
     (list
      (movi 4 #x40200000 1)                                                               ; r1.x = 2.5f
      (movi 5 #xC0200000 1)                                                               ; r1.y = -2.5f
      (ir3-encode "rndaz.f" :dst 6 :src1 (gpr 4) :full 1)                                ; 2.5 -> 3.0 (40400000)
      (ir3-encode "rndaz.f" :dst 7 :src1 (gpr 5) :full 1)                                ; -2.5 -> -3.0 (C0400000)
      (ir3-encode "cmpv.f" :dst 8 :src1 (gpr 5) :src2 (gpr 4) :cond 0 :full 1)           ; -2.5 < 2.5 -> FFFFFFFF
      (ir3-encode "cmpv.u" :dst 9 :src1 (imm 5) :src2 (imm 3) :cond 2 :full 1)           ; 5 > 3 -> FFFFFFFF
      (ir3-encode "cmpv.s" :dst 10 :src1 (imm #x7FF) :src2 (imm 0) :cond 0 :full 1)      ; -1 < 0 -> FFFFFFFF
      (ir3-encode "setrm" :dst 11 :src1 (imm 2) :full 1)                                 ; rm = 2
      (movi 12 #x12345678)
      (ir3-encode "shb" :dst 13 :src1 (gpr 12) :src2 (imm 1) :full 1)                    ; << 8 = 34567800
      (ir3-encode "shb" :dst 14 :src1 (gpr 12) :src2 (imm #x7FF) :full 1)                ; >> 8 = 00123456
      (movi 15 #x000A0503)                                                               ; ref: byte3=0(masked),10,5,3
      (movi 16 #xFF070901)                                                               ; src: 255,7,9,1 -> |10-7|+|5-9|+|3-1|=9
      (ir3-encode "msad" :dst 17 :src1 (gpr 15) :src2 (gpr 16) :full 1)                  ; 9
      ;; cat3 32-bit: madsh.u16, mad.u24, sel.s32, sel.f32
      (movi 18 #x0003) (movi 19 #x0004) (movi 20 #x0005)
      (ir3-encode "madsh.u16" :dst 21 :src1 (ir3-encode "#cat3-src-gpr" :src 18) :src2 19
                              :src3 (ir3-encode "#cat3-src-gpr" :src 20))                 ; (3*4<<16)+5 = 000C0005
      (ir3-encode "mad.u24" :dst 22 :src1 (ir3-encode "#cat3-src-gpr" :src 18) :src2 19
                            :src3 (ir3-encode "#cat3-src-gpr" :src 20))                   ; 3*4+5 = 17
      (movi 23 #xFFFFFFFF)                                                               ; -1 (s32)
      (ir3-encode "sel.s32" :dst 24 :src1 (ir3-encode "#cat3-src-gpr" :src 18) :src2 23
                            :src3 (ir3-encode "#cat3-src-gpr" :src 20))                   ; -1 < 0 -> s2 = 5
      (ir3-encode "sel.f32" :dst 25 :src1 (ir3-encode "#cat3-src-gpr" :src 4) :src2 4
                            :src3 (ir3-encode "#cat3-src-gpr" :src 5))                    ; 2.5 >= 0 -> 2.5 (40200000)
      ;; cat3 16-bit: mad.u16, mad.s16, sel.s16, sel.f16 (half regs hr13.x=52, hr13.y=53, hr13.z=54)
      (movi 52 3 2) (movi 53 4 2) (movi 54 5 2)
      (ir3-encode "mad.u16" :dst 55 :src1 (ir3-encode "#cat3-src-gpr" :src 52) :src2 53
                            :src3 (ir3-encode "#cat3-src-gpr" :src 54))                   ; 3*4+5 = 17
      (movi 56 #xFFFE 4)                                                                 ; -2 (s16)
      (ir3-encode "mad.s16" :dst 57 :src1 (ir3-encode "#cat3-src-gpr" :src 56) :src2 53
                            :src3 (ir3-encode "#cat3-src-gpr" :src 54))                   ; -2*4+5 = -3 (FFFD)
      (ir3-encode "sel.s16" :dst 58 :src1 (ir3-encode "#cat3-src-gpr" :src 52) :src2 56
                            :src3 (ir3-encode "#cat3-src-gpr" :src 54))                   ; -2 < 0 -> 5
      (movi 59 #x3C00 0) (movi 60 #xBC00 0)                                              ; +1.0h, -1.0h
      (ir3-encode "sel.f16" :dst 61 :src1 (ir3-encode "#cat3-src-gpr" :src 59) :src2 60
                            :src3 (ir3-encode "#cat3-src-gpr" :src 60))                   ; -1.0 < 0 -> BC00
      (ir3-encode "end"))
     :local 1)
  (let ((r (aref regs 0)))
    (format t "cat2/3 extra: rndaz=(~8,'0X,~8,'0X) cmpv=(~8,'0X,~8,'0X,~8,'0X) rm=~D shb=(~8,'0X,~8,'0X) msad=~D~%"
            (aref r 6) (aref r 7) (aref r 8) (aref r 9) (aref r 10) *ix-rm* (aref r 13) (aref r 14) (aref r 17))
    (format t "cat3 mad/sel: madsh.u16=~8,'0X mad.u24=~D sel.s32=~D sel.f32=~8,'0X h16=(~D,~4,'0X,~D,~4,'0X)~%"
            (aref r 21) (aref r 22) (aref r 24) (aref r 25)
            (ix-read-reg-typed r 55 2) (ix-read-reg-typed r 57 2)
            (ix-read-reg-typed r 58 2) (ix-read-reg-typed r 61 2))))

;; cat5 conv, convm, getpos, rgetinfo, tcinv
(let ((*ix-sampler* (lambda (name tex samp srcs second p lane)
                      (declare (ignore samp srcs second p lane))
                      (cond ((string= name "conv") (list (+ 100 tex) 1 0 0))
                            ((string= name "convm") (list (+ 200 tex) 2 0 0))
                            ((string= name "getpos") '(#x3E800000 #x3E800000 0 0))
                            ((string= name "rgetinfo") '(4 1 0 0))
                            (t '(0 0 0 0))))))
  (multiple-value-bind (regs)
      (run-prog
       (list
        (ir3-encode "conv" :dst 4 :src1 0 :src2 0 :tex 2 :samp 0 :type 3 :wrmask 3 :full 1)
        (ir3-encode "convm" :dst 6 :src1 0 :src2 0 :tex 3 :samp 0 :type 3 :wrmask 3 :full 1)
        (ir3-encode "getpos" :dst 8 :src1 0 :tex 1 :type 1 :wrmask 3 :full 1)
        (ir3-encode "rgetinfo" :dst 10 :type 3 :wrmask 3 :full 1)
        (ir3-encode "tcinv")
        (ir3-encode "end"))
       :local 1)
    (let ((r (aref regs 0)))
      (format t "cat5 extra: conv=(~D,~D) convm=(~D,~D) getpos=(~8,'0X,~8,'0X) rgetinfo=(~D,~D)~%"
              (aref r 4) (aref r 5) (aref r 6) (aref r 7) (aref r 8) (aref r 9) (aref r 10) (aref r 11)))))

;; gen>=700 mul2/div2 + gen>=800 mova.r
(macrolet ((gen700-scale ()
             (when (>= (ir3-gen) 700)
               `(multiple-value-bind (regs)
                    (run-prog
                     (list
                      (movi 4 #x3F800000 1) (movi 5 #x40400000 1) (movi 6 #x40000000 1)  ; 1.0, 3.0, 2.0
                      (ir3-encode "add.f.mul2" :dst 8 :src1 (gpr 4) :src2 (gpr 5) :full 1) ; (1+3)*2 = 8.0 (41000000)
                      (ir3-encode "add.f.div2" :dst 9 :src1 (gpr 4) :src2 (gpr 5) :full 1) ; (1+3)/2 = 2.0 (40000000)
                      (ir3-encode "mul.f.mul2" :dst 10 :src1 (gpr 5) :src2 (gpr 6) :full 1) ; (3*2)*2 = 12.0 (41400000)
                      (ir3-encode "mul.f.div2" :dst 11 :src1 (gpr 5) :src2 (gpr 6) :full 1) ; (3*2)/2 = 3.0 (40400000)
                      (ir3-encode "mad.f32.mul2" :dst 12 :src1 (ir3-encode "#cat3-src-gpr" :src 5) :src2 6
                                                 :src3 (ir3-encode "#cat3-src-gpr" :src 4)) ; (3*2+1)*2 = 14.0 (41600000)
                      (ir3-encode "mad.f32.div2" :dst 13 :src1 (ir3-encode "#cat3-src-gpr" :src 5) :src2 6
                                                 :src3 (ir3-encode "#cat3-src-gpr" :src 4)) ; (3*2+1)/2 = 3.5 (40600000)
                      (movi 32 #x3C00 0) (movi 33 #x4000 0) (movi 34 #x4200 0)            ; 1.0h, 2.0h, 3.0h
                      (ir3-encode "mad.f16.mul2" :dst 35 :src1 (ir3-encode "#cat3-src-gpr" :src 33) :src2 34
                                                 :src3 (ir3-encode "#cat3-src-gpr" :src 32)) ; (2*3+1)*2 = 14.0h (4B00)
                      (ir3-encode "mad.f16.div2" :dst 36 :src1 (ir3-encode "#cat3-src-gpr" :src 33) :src2 34
                                                 :src3 (ir3-encode "#cat3-src-gpr" :src 32)) ; (2*3+1)/2 = 3.5h (4300)
                      (ir3-encode "end"))
                     :local 1)
                  (let ((r (aref regs 0)))
                    (format t "gen700+ mul2/div2: add=(~8,'0X,~8,'0X) mul=(~8,'0X,~8,'0X) mad32=(~8,'0X,~8,'0X) mad16=(~4,'0X,~4,'0X)~%"
                            (aref r 8) (aref r 9) (aref r 10) (aref r 11) (aref r 12) (aref r 13)
                            (ix-read-reg-typed r 35 2) (ix-read-reg-typed r 36 2))))))
           (gen800-movar ()
             (when (>= (ir3-gen) 800)
               `(multiple-value-bind (regs)
                    (run-prog
                     (list
                      (ir3-encode "mova-r-immed" :src 7 :src_type 4 :dst_type 4 :r0 0 :r1 16)
                      (movg 4 #xf4 4 3)                                                   ; r1.x = a0.x (7)
                      (movi 10 9 4)                                                       ; hr2.z = 9
                      (ir3-encode "mova-r-gpr" :src 10 :src_type 4 :dst_type 4 :r0 2 :r1 12)
                      (movg 5 #xf4 4 3)                                                   ; r1.y = a0.x (9)
                      (ir3-encode "end"))
                     :local 1)
                  (let ((r (aref regs 0)))
                    (format t "gen800+ mova.r: a0=(~D,~D) ranges=~D~%"
                            (aref r 4) (aref r 5) (length *ix-mova-ranges*)))))))
  (gen700-scale)
  (gen800-movar))

(format t "ir3sem: PASS~%")
