;;;; ctrl.lisp - tests for DXBC SM 5.0/5.1 structured control flow and declarations.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.dxbc)

(defun check (name cond)
  (unless cond
    (error "dxbc_ctrl FAILED: ~A" name)))

;; 1. Structured IF / ELSE / ENDIF (_nz and _z, nested)
(dxbc-cf-reset)
(check "cf-init-active" (dxbc-cf-active-p))
(check "if-nz-taken" (= (dxbc-eval (if u32 :ops (u32 u32)) 5 1) 1))
(check "if-nz-active" (dxbc-cf-active-p))
(check "nested-if-z-false" (= (dxbc-eval (if u32 :ops (u32 u32)) 3 0) 0))
(check "nested-if-inactive" (not (dxbc-cf-active-p)))
(check "nested-else-active" (= (dxbc-eval (else u32)) 1))
(check "nested-endif" (= (dxbc-eval (endif u32)) 1))
(check "outer-else-inactive" (= (dxbc-eval (else u32)) 0))
(check "outer-endif-active" (= (dxbc-eval (endif u32)) 1))

;; 2. LOOP / CONTINUE / CONTINUEC / BREAK / BREAKC / ENDLOOP
(dxbc-cf-reset)
(check "loop-enter" (= (dxbc-eval (loop u32)) 1))
(check "continuec-false" (= (dxbc-eval (continuec u32 :ops (u32 u32)) 0 1) 0))
(check "continuec-still-active" (dxbc-cf-active-p))
(check "continue-uncond" (= (dxbc-eval (continue u32)) 1))
(check "after-continue-inactive" (not (dxbc-cf-active-p)))
(check "endloop-repeats" (= (dxbc-eval (endloop u32)) 1))
(check "after-endloop-active" (dxbc-cf-active-p))
(check "breakc-z-true" (= (dxbc-eval (breakc u32 :ops (u32 u32)) 0 0) 1))
(check "after-breakc-inactive" (not (dxbc-cf-active-p)))
(check "endloop-exits" (= (dxbc-eval (endloop u32)) 0))
(check "after-loop-active" (dxbc-cf-active-p))

(check "loop2-enter" (= (dxbc-eval (loop u32)) 1))
(check "break-uncond" (= (dxbc-eval (break u32)) 1))
(check "loop2-exit" (= (dxbc-eval (endloop u32)) 0))

;; 3. RET / RETC
(dxbc-cf-reset)
(check "retc-false" (= (dxbc-eval (retc u32 :ops (u32 u32)) 0 1) 0))
(check "retc-still-active" (dxbc-cf-active-p))
(check "ret-uncond" (= (dxbc-eval (ret u32)) 1))
(check "after-ret-inactive" (not (dxbc-cf-active-p)))

;; 4. All 12 shader declarations (dcl_*)
(dxbc-decls-reset)
(dxbc-eval (dcl_globalflags void :ops (u32)) +dxbc-gf-refactoring+)
(dxbc-eval (dcl_temps void :ops (u32)) 8)
(dxbc-eval (dcl_thread_group void :ops (u32 u32 u32)) 64 1 1)
(dxbc-eval (dcl_input void :ops (u32 u32)) 0 +dxbc-mask-xyzw+)
(dxbc-eval (dcl_output void :ops (u32 u32)) 0 +dxbc-mask-xyzw+)
(dxbc-eval (dcl_cbuffer void :ops (u32 u32)) 0 16)
(dxbc-eval (dcl_uav_raw void :ops (u32 u32)) 0 0)
(dxbc-eval (dcl_uav_structured void :ops (u32 u32 u32)) 1 16 0)
(dxbc-eval (dcl_tgsm_raw void :ops (u32 u32)) 0 256)
(dxbc-eval (dcl_tgsm_structured void :ops (u32 u32 u32)) 1 4 64)
(dxbc-eval (dcl_res_raw void :ops (u32)) 0)
(dxbc-eval (dcl_res_structured void :ops (u32 u32)) 1 32)
(check "dcl-globalflags" (= (dxbc-decl-get :global-flags 0) +dxbc-gf-refactoring+))
(check "dcl-temps" (= (dxbc-decl-get :temps 0) 8))
(check "dcl-thread-group" (equal (dxbc-decl-get :thread-group 0) '(64 1 1)))
(check "dcl-input" (= (dxbc-decl-get :input 0) +dxbc-mask-xyzw+))
(check "dcl-output" (= (dxbc-decl-get :output 0) +dxbc-mask-xyzw+))
(check "dcl-cbuffer" (= (dxbc-decl-get :cbuffer 0) 16))
(check "dcl-uav-raw" (= (dxbc-decl-get :uav-raw 0) 0))
(check "dcl-uav-structured" (equal (dxbc-decl-get :uav-structured 1) '(16 0)))
(check "dcl-tgsm-raw" (= (dxbc-decl-get :tgsm-raw 0) 256))
(check "dcl-tgsm-structured" (equal (dxbc-decl-get :tgsm-structured 1) '(4 64)))
(check "dcl-res-raw" (eq (dxbc-decl-get :res-raw 0) t))
(check "dcl-res-structured" (= (dxbc-decl-get :res-structured 1) 32))

;; 5. Cost classes for declarations and control flow
(check "cost-dcl-free" (eq (nth-value 1 (dxbc-op-cost 'dcl_temps 'void)) :free))
(check "cost-if" (not (null (nth-value 1 (dxbc-op-cost 'if 'void)))))

(format t "dxbc_ctrl: all checks passed (~D insns)~%" (length *dxbc-inst-list*))
