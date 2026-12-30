;;;; grvdecl.lisp - cross-ISA verification of src/core/grvdecl.lisp (DEFREGS/DEFINSN derivation & grvenc bridge).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(defvar *gd-pass* 0)
(defvar *gd-fail* 0)

(defun gd-chk (label got want)
  (if (equal got want)
      (incf *gd-pass*)
      (progn
        (incf *gd-fail*)
        (format t "FAIL ~A: got ~S, want ~S~%" label got want))))

;; 1. DEFREGS register-file layout derivation across 4 GPU ISAs (CUDA, DXBC, SM89, Adreno ir3)
(gd-chk "cuda-gpr-count"    (grv-isa-gpr-count 'isa.cuda::cuda) 64)
(gd-chk "cuda-gpr-width"    (grv-isa-gpr-width 'isa.cuda::cuda) 64)
(gd-chk "cuda-zero-reg"     (grv-isa-zero-reg 'isa.cuda::cuda) nil)
(gd-chk "cuda-alloc-regs"   (grv-isa-alloc-regs 'isa.cuda::cuda) 64)
(gd-chk "cuda-pred-count"   (grv-isa-pred-count 'isa.cuda::cuda) 64)

(gd-chk "dxbc-gpr-count"    (grv-isa-gpr-count 'isa.dxbc::dxbc) 64)
(gd-chk "dxbc-gpr-width"    (grv-isa-gpr-width 'isa.dxbc::dxbc) 32)
(gd-chk "dxbc-zero-reg"     (grv-isa-zero-reg 'isa.dxbc::dxbc) nil)
(gd-chk "dxbc-alloc-regs"   (grv-isa-alloc-regs 'isa.dxbc::dxbc) 64)
(gd-chk "dxbc-pred-count"   (grv-isa-pred-count 'isa.dxbc::dxbc) 0)

(gd-chk "sm89-gpr-count"    (grv-isa-gpr-count 'isa.nvsass::sm89) 256)
(gd-chk "sm89-gpr-width"    (grv-isa-gpr-width 'isa.nvsass::sm89) 32)
(gd-chk "sm89-zero-reg"     (grv-isa-zero-reg 'isa.nvsass::sm89) 255)
(gd-chk "sm89-alloc-pair"   (grv-isa-alloc-regs 'isa.nvsass::sm89 :pair-align 2) 254)
(gd-chk "sm89-pred-count"   (grv-isa-pred-count 'isa.nvsass::sm89) 8)

(gd-chk "ir3-gpr-count"     (grv-isa-gpr-count 'isa.adreno::ir3) 256)
(gd-chk "ir3-gpr-width"     (grv-isa-gpr-width 'isa.adreno::ir3) 32)
(gd-chk "ir3-zero-reg"      (grv-isa-zero-reg 'isa.adreno::ir3) nil)
(gd-chk "ir3-alloc-regs"    (grv-isa-alloc-regs 'isa.adreno::ir3) 256)
(gd-chk "ir3-pred-count"    (grv-isa-pred-count 'isa.adreno::ir3) 0)

;; 2. DEFINSN operand/result register-file derivation (CUDA, DXBC, SM89)
(multiple-value-bind (d a f) (grv-insn-reg-files 'isa.cuda::cuda 'isa.cuda::add)
  (gd-chk "cuda-add-dst" d :gpr)
  (gd-chk "cuda-add-args" a '(:gpr :gpr))
  (gd-chk "cuda-add-fields" (mapcar #'symbol-name f) '("RA" "RB")))

(multiple-value-bind (d a f) (grv-insn-reg-files 'isa.cuda::cuda 'isa.cuda::setp.lt.u)
  (gd-chk "cuda-setp-dst" d :pred)
  (gd-chk "cuda-setp-args" a '(:gpr :gpr))
  (gd-chk "cuda-setp-fields" (mapcar #'symbol-name f) '("RA" "RB")))

(multiple-value-bind (d a f) (grv-insn-reg-files 'isa.cuda::cuda 'isa.cuda::selp)
  (gd-chk "cuda-selp-dst" d :gpr)
  (gd-chk "cuda-selp-args" a '(:gpr :gpr :pred))
  (gd-chk "cuda-selp-fields" (mapcar #'symbol-name f) '("RA" "RB" "RC")))

(multiple-value-bind (d a f) (grv-insn-reg-files 'isa.cuda::cuda 'isa.cuda::and.pred)
  (gd-chk "cuda-andp-dst" d :pred)
  (gd-chk "cuda-andp-args" a '(:pred :pred))
  (gd-chk "cuda-andp-fields" (mapcar #'symbol-name f) '("RA" "RB")))

(multiple-value-bind (d a f) (grv-insn-reg-files 'isa.cuda::cuda 'isa.cuda::bfi)
  (gd-chk "cuda-bfi-dst" d :gpr)
  (gd-chk "cuda-bfi-args" a '(:gpr :gpr :gpr :gpr))
  (gd-chk "cuda-bfi-fields" (mapcar #'symbol-name f) '("RD" "RA" "RB" "RC")))

(multiple-value-bind (d a) (grv-insn-reg-files 'isa.cuda::cuda 'isa.cuda::setp.nan.f)
  (gd-chk "cuda-nan-dst" d :pred)
  (gd-chk "cuda-nan-args" a '(:gpr :gpr)))

;; Exhaustive check: GRV-INSN-REG-FILES matches CUDA-DEFINSN-TYPES for every ALU/float/cmp/cvt/select DEFINSN
(let ((checked 0) (mismatches 0))
  (dolist (inst (isa.cuda:cuda-inst-list))
    (multiple-value-bind (rt ops) (isa.cuda::cuda-definsn-types inst)
      (when rt
        (incf checked)
        (let ((want-d (if (eq rt 'isa.cuda::bool) :pred :gpr))
              (want-a (mapcar (lambda (ty) (if (eq ty 'isa.cuda::bool) :pred :gpr)) ops)))
          (multiple-value-bind (got-d got-a) (grv-insn-reg-files 'isa.cuda::cuda (isa.cuda::cudi-name inst))
            (unless (and (eq got-d want-d) (equal got-a want-a))
              (incf mismatches)
              (format t "FAIL cuda-all ~A: got (~S ~S), want (~S ~S)~%"
                      (isa.cuda::cudi-name inst) got-d got-a want-d want-a)))))))
  (gd-chk "cuda-all-definsn-count" (> checked 80) t)
  (gd-chk "cuda-all-definsn-zero-mismatch" mismatches 0))

(multiple-value-bind (d a f) (grv-insn-reg-files 'isa.dxbc::dxbc 'isa.dxbc::add)
  (gd-chk "dxbc-add-dst" d :gpr)
  (gd-chk "dxbc-add-args" a '(:gpr :gpr))
  (gd-chk "dxbc-add-slots" f '(1 2)))

(multiple-value-bind (d a f) (grv-insn-reg-files 'isa.dxbc::dxbc 'isa.dxbc::movc)
  (gd-chk "dxbc-movc-dst" d :gpr)
  (gd-chk "dxbc-movc-args" a '(:gpr :gpr :gpr))
  (gd-chk "dxbc-movc-slots" f '(1 2 3)))

(multiple-value-bind (d a f) (grv-insn-reg-files 'isa.nvsass::sm89 'isa.nvsass::iadd3-rr)
  (gd-chk "sm89-iadd3-dst" d :gpr)
  (gd-chk "sm89-iadd3-has-ra" (and (member "RA" (mapcar #'symbol-name f) :test #'string=) t) t)
  (gd-chk "sm89-iadd3-has-rb" (and (member "RB" (mapcar #'symbol-name f) :test #'string=) t) t)
  (gd-chk "sm89-iadd3-all-gpr-ra" (eq (nth (position "RA" (mapcar #'symbol-name f) :test #'string=) a) :gpr) t))

(multiple-value-bind (d a f) (grv-insn-reg-files 'isa.nvsass::sm89 'isa.nvsass::sel-rr)
  (let ((names (mapcar #'symbol-name f)))
    (gd-chk "sm89-sel-dst" d :gpr)
    (gd-chk "sm89-sel-pred-s" (nth (position "PRED-S" names :test #'string=) a) :pred)))

(multiple-value-bind (d a f) (grv-insn-reg-files 'isa.nvsass::sm89 'isa.nvsass::isetp-rr)
  (let ((names (mapcar #'symbol-name f)))
    (gd-chk "sm89-isetp-dst" d :pred)
    (gd-chk "sm89-isetp-ra" (nth (position "RA" names :test #'string=) a) :gpr)
    (gd-chk "sm89-isetp-rb" (nth (position "RB" names :test #'string=) a) :gpr)))

;; 3. DEFINSN assembly-head & binary encoding round-trip via grv-decl-enc-word / grvenc
(gd-chk "cuda-asm-head" (grv-insn-asm-head 'isa.cuda::cuda 'isa.cuda::selp) "selp")
(gd-chk "dxbc-asm-head" (grv-insn-asm-head 'isa.dxbc::dxbc 'isa.dxbc::movc) "movc")

(let* ((w (grv-decl-enc-word isa.cuda::cuda isa.cuda::add :rd 3 :ra 1 :rb 2 :rc 0))
       (idx (isa.cuda::cuda-decode (wrap 32 w)))
       (in (and (>= idx 0) (nth idx (isa-insn-list 'isa.cuda::cuda)))))
  (gd-chk "cuda-enc-word-decode" (and in (insn-name in)) 'isa.cuda::add)
  (gd-chk "cuda-enc-word-rd" (grv-enc-read-u64 w isa.cuda::cuda isa.cuda::add rd) 3)
  (gd-chk "cuda-enc-word-ra" (grv-enc-read-u64 w isa.cuda::cuda isa.cuda::add ra) 1)
  (gd-chk "cuda-enc-word-rb" (grv-enc-read-u64 w isa.cuda::cuda isa.cuda::add rb) 2))

(let* ((w (grv-decl-enc-word isa.dxbc::dxbc isa.dxbc::add :ext 0 :len 7 :ctrl 0))
       (idx (isa.dxbc::dxbc-decode (wrap 32 w)))
       (in (and (>= idx 0) (nth idx (isa-insn-list 'isa.dxbc::dxbc)))))
  (gd-chk "dxbc-enc-word-decode" (and in (insn-name in)) 'isa.dxbc::add)
  (gd-chk "dxbc-enc-word-len" (grv-enc-read-u64 w isa.dxbc::dxbc isa.dxbc::add len) 7))

;; 4. Shared build-time tile projection & leaf predicate
(let ((proj (grv-decl-project-tiles
             '((:op "add.f" :rkind :f32 :okinds (:f32 :f32) :body b1)
               (:op "add.f" :rkind :f32 :okinds (:f32 :f32) :body b2)
               (:op "rcp.approx.f" :rkind :f32 :okinds (:f32) :body b3))
             :dedup-op t
             :approx-p (lambda (op rk oks tl) (declare (ignore rk oks tl)) (string= op "rcp.approx.f")))))
  (gd-chk "proj-dedup-len" (length proj) 2)
  (gd-chk "proj-f32-to-u32" (getf (first proj) :rkind) :u32)
  (gd-chk "proj-orig-rkind" (getf (first proj) :orig-rkind) :f32)
  (gd-chk "proj-approx-flag" (getf (second proj) :approx) t))

(gd-chk "leaf-u32-max" (grv-decl-leaf-p #xFFFFFFFF :u32 nil) t)
(gd-chk "leaf-u32-oob" (grv-decl-leaf-p #x100000000 :u32 nil) nil)
(gd-chk "leaf-bool-bit" (grv-decl-leaf-p 1 :bool nil) t)
(gd-chk "leaf-bool-2-no" (grv-decl-leaf-p 2 :bool nil) nil)
(gd-chk "leaf-bool-mask" (grv-decl-leaf-p #xFFFFFFFF :bool nil :bool-mask t) t)

(format t "grvdecl: ~D passed, ~D failed~%" *gd-pass* *gd-fail*)
(when (> *gd-fail* 0)
  (error "isel_grvdecl: ~D check(s) failed" *gd-fail*))
