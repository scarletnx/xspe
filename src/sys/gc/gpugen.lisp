;;;; gpugen.lisp - host-neutral GX fallback and core:grv hook bridge when XSPE_GPU_HAS_VK is OFF.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded by the binary only (XSPE_MACHINE_MAIN) in place of gpupresent.lisp on
;;;; non-Vulkan GPU hosts (dx12, mtl, amdgpu, rsx, nvrm, d3dkmt_nv, adreno, sw, i915):
;;;; GX uses its reference rasterizer (src/isa/gx) and wires core:gx-tev-*-graph into
;;;; the active presenter's host-neutral PRESENT-GRV-FP-* / PRESENT-GRV-VP-* hooks when
;;;; available, while the VI scans out from guest memory through show.lisp.

(in-package :sys.gc)

(defun isa.gx:gx-host-clock ()
  (run:host-real-usec))

(defun gc-gpu-set-raster-check (n)
  (declare (type u64 n) (ignore n))
  nil)

(defun gc-gpu-write-back-all () nil)
(defun gc-gpu-forget-all () nil)
(defun gc-gpu-say-status () nil)

(defun gc-show ()
  (gc-show-memory)
  nil)

(defmacro define-gc-grv-hooks ()
  (let* ((pp (find-package :present))
         (fp-g (and pp (find-symbol "PRESENT-GRV-FP-GRAPH" pp)))
         (gx-fp-h (and pp (find-symbol "PRESENT-GX-GRV-FP-HASH" pp)))
         (gx-fp-g (and pp (find-symbol "PRESENT-GX-GRV-FP-GRAPH" pp)))
         (gx-fp-c (and pp (find-symbol "PRESENT-GX-GRV-FP-CONSTANTS" pp)))
         (gx-fp-i (and pp (find-symbol "PRESENT-GX-GRV-FP-INPUT" pp)))
         (gx-fp-z (and pp (find-symbol "PRESENT-GX-GRV-FP-WRITES-DEPTH" pp)))
         (gx-fp-r (and pp (find-symbol "PRESENT-GX-GRV-FP-REFUSAL" pp)))
         (gx-vp-h (and pp (find-symbol "PRESENT-GX-GRV-VP-HASH" pp)))
         (gx-vp-g (and pp (find-symbol "PRESENT-GX-GRV-VP-GRAPH" pp)))
         (gx-vp-c (and pp (find-symbol "PRESENT-GX-GRV-VP-CONSTANTS" pp))))
    (when (and fp-g (fboundp fp-g) gx-fp-g (fboundp gx-fp-g))
      `(progn
         (defun present::present-grv-fp-hash () (,gx-fp-h))
         (defun present::present-grv-fp-graph () (,gx-fp-g))
         (defun present::present-grv-fp-constants (banks)
           (declare (type (simple-array u32 (4096)) banks))
           (,gx-fp-c banks))
         (defun present::present-grv-fp-input (input back)
           (declare (type u32 input back))
           (,gx-fp-i input back))
         (defun present::present-grv-fp-writes-depth () (,gx-fp-z))
         (defun present::present-grv-fp-refusal () (,gx-fp-r))
         (defun present::present-grv-vp-hash () (,gx-vp-h))
         (defun present::present-grv-vp-graph () (,gx-vp-g))
         (defun present::present-grv-vp-constants (banks)
           (declare (type (simple-array u32 (4096)) banks))
           (,gx-vp-c banks))))))
(define-gc-grv-hooks)
