;;;; rsxunnorm.lisp - 3D linear border Z extent/offset, VP TXL unnormalized coordinates, and TXD unnormalized gradient scaling.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(defun ru-check (what got want)
  (format t "~:[FAIL~;ok~] ~A~:[: got ~S, want ~S~;~]~%" (equal got want) what (equal got want) got want))

(defun ru-spv-count (nwords op)
  "count occurrences of SPIR-V opcode OP in *GS-WORDS* (length NWORDS)"
  (let ((i 5) (n 0))
    (loop while (< i nwords)
          do (let* ((w (aref *gs-words* i))
                    (wc (ash w -16))
                    (oc (logand w #xFFFF)))
               (when (= oc op) (incf n))
               (incf i (max 1 wc))))
    n))

;; 1. 3D linear border Z extent and slice offset (depth > 1 vs depth = 1)
(let ((a8 #x10085)
      (lin (gfx-code texture-layout linear)))
  ;; 2D linear 4x4x1 with border=1: row=(4+2)*4=24, rows=4+2=6, slices=1 -> 144 bytes; (0,0,0) at 1*24+4 = 28
  (ru-check "2D linear border level-bytes" (isa.rsx::rsx-texture-level-bytes a8 lin 4 4 1 0 1 0) 144)
  (ru-check "2D linear border offset (0,0,0)" (isa.rsx:rsx-texel-offset a8 lin 4 4 1 0 1 0 0 0 0) 28)
  ;; 3D linear 4x4x3 with border=1: row=24, rows=6 (144/slice), slices=3+2=5 -> 720 bytes; (0,0,0) skips front slice -> 144+28 = 172
  (ru-check "3D linear border level-bytes" (isa.rsx::rsx-texture-level-bytes a8 lin 4 4 3 0 1 0) 720)
  (ru-check "3D linear border offset (0,0,0)" (isa.rsx:rsx-texel-offset a8 lin 4 4 3 0 1 0 0 0 0) 172)
  (ru-check "3D linear border offset (3,3,2)" (isa.rsx:rsx-texel-offset a8 lin 4 4 3 0 1 0 3 3 2) 544))

;; 2. VP TXL propagates +shade-sample-texels+ when rsk-vtex-unnorm bit is set
(let ((prog (make-array 2176 :element-type 'u32 :initial-element 0))
      (k (make-rsx-shade-key))
      (insn (isa.rsx::vp-assemble :vec 'isa.rsx::vtxl :dst 0 :vres t :vmask "xyzw"
                                  :src0 (isa.rsx::vp-src-bits :input 0) :isrc 0
                                  :src1 (isa.rsx::vp-src-bits :temp 0) :end t)))
  (dotimes (w 4) (setf (aref prog w) (ldb (byte 32 (* 32 (- 3 w))) insn)))
  (flet ((compile-vp (unnorm)
           (setf (rsk-vtex-unnorm k) unnorm)
           (setq *gs-use-iface* 1 *gs-harness* 0 *gs-nan-preserve* 0 *gs-denorm-preserve* 0)
           (let* ((ok (rsxgrv-vp-stage-graph prog 0 65536 k *gs-iface* 0))
                  (nw (if (= ok 1) (grvspv-compile-vs) 0)))
             (setq *gs-use-iface* 0)
             (list nw (ru-spv-count nw (isa.spirv::spv-opcode isa.spirv::OpImageQuerySizeLod))
                   (ru-spv-count nw (isa.spirv::spv-opcode isa.spirv::OpFDiv))))))
    (setf (rsk-vtex-unnorm k) 0)
    (let ((h0 (rsx-shade-key-hash k 0 1)))
      (setf (rsk-vtex-unnorm k) 1)
      (ru-check "VP vtex-unnorm changes key hash" (/= h0 (rsx-shade-key-hash k 0 1)) t))
    (destructuring-bind (nw0 q0 d0) (compile-vp 0)
      (ru-check "VP TXL norm has 0 QuerySizeLod and 0 FDiv" (list (> nw0 0) q0 d0) '(t 0 0)))
    (destructuring-bind (nw1 q1 d1) (compile-vp 1)
      (ru-check "VP TXL unnorm emits QuerySizeLod and 2 FDiv" (list (> nw1 0) q1 d1) '(t 1 2)))))

;; 3. FP TXD divides gx/gy gradients by texture size when unnormalized (+shade-sample-texels+) is set
(let ((k (make-rsx-shade-key))
      (cslots (make-array 256 :element-type 'u32 :initial-element 0))
      (addr #x26000))
  (loop for w in (isa.rsx::fp-memory-words
                  (list (isa.rsx::fp-assemble 'isa.rsx::txd :dst 0 :tex 0 :attr 4
                                              :src0 (isa.rsx::fp-src-bits :input 0)
                                              :src1 (isa.rsx::fp-src-bits :input 0)
                                              :src2 (isa.rsx::fp-src-bits :input 0) :end t)))
        for a from addr by 4 do (mem-write 32 a w))
  (flet ((compile-txd (kind ctl)
           (setf (rsk-shader-control k) #x40
                 (aref (rsk-tex-kind k) 0) kind
                 (aref (rsk-tex-control k) 0) ctl)
           (setq *gs-use-iface* 1 *gs-harness* 0 *gs-nan-preserve* 0 *gs-denorm-preserve* 0)
           (let* ((nc (rsxgrv-fp-stage-graph addr k *gs-iface* cslots))
                  (nw (if (/= nc #xFFFFFFFF) (grvspv-compile-fs) 0)))
             (setq *gs-use-iface* 0)
             (list (> nw 0) (ru-spv-count nw (isa.spirv::spv-opcode isa.spirv::OpImageQuerySizeLod))
                   (ru-spv-count nw (isa.spirv::spv-opcode isa.spirv::OpFDiv))))))
    (ru-check "FP TXD 2D norm: 0 QuerySizeLod, 0 FDiv" (compile-txd 1 0) '(t 0 0))
    (ru-check "FP TXD 2D unnorm: 1 QuerySizeLod, 4 FDiv (s,t,gx,gy)" (compile-txd 1 #x1000) '(t 1 4))
    (ru-check "FP TXD 3D unnorm: 1 QuerySizeLod, 5 FDiv (s,t,r,gx,gy)" (compile-txd 2 #x1000) '(t 1 5))))
