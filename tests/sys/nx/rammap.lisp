;;;; rammap.lisp - MC carveout/TZDRAM and SE_TZRAM_SECURITY changes invalidate A57 cached code and links (#6639 H1).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.ccplex)

(defparameter *code-inv-all* 0)
(defparameter *code-inv-page* 0)

(defun isa.a64::a64-code-changed (pa)
  (declare (type u64 pa))
  (if (= pa #xFFFFFFFFFFFFFFFF)
      (setq *code-inv-all* (+ *code-inv-all* 1))
      (setq *code-inv-page* (+ *code-inv-page* 1)))
  nil)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +mc+ #x70019000)
(defconstant +mc01+ #x7001C000)
(defconstant +se+ #x70012000)

(defun test-h1-rammap ()
  (soc-reset)
  (ccplex-reset)
  (setq *code-inv-all* 0 *code-inv-page* 0 *soc-ns* 0)

  ;; 1. Unrelated MC write (SMMU_TLB_FLUSH) must NOT drop all A57 recompiled code
  (let ((before *code-inv-all*))
    (soc-write32 (+ +mc+ #x030) 1 +all+)
    (check "MC SMMU_TLB_FLUSH does not drop all A57 code" (- *code-inv-all* before) 0))

  ;; 2. Per-frame soc-state-resume must NOT drop all A57 recompiled code
  (let ((before *code-inv-all*))
    (soc-state-resume)
    (check "soc-state-resume does not drop all A57 code" (- *code-inv-all* before) 0))

  ;; 3. Secure TZDRAM configuration (MC_SECURITY_CFG0/1/3) MUST drop all A57 code and links
  (let ((before *code-inv-all*))
    (soc-write32 (+ +mc+ #x070) #x80100000 +all+)
    (soc-write32 (+ +mc+ #x074) 1 +all+)
    (check "MC TZDRAM CFG0/CFG1 change invalidates all A57 code" (- *code-inv-all* before) 2))

  ;; 4. Non-secure write to MC_SECURITY_CFG0 is ignored and must NOT invalidate A57 code
  (setq *soc-ns* 1)
  (let ((before *code-inv-all*))
    (soc-write32 (+ +mc+ #x070) #x80500000 +all+)
    (check "denied NS write to MC TZDRAM does not invalidate A57 code" (- *code-inv-all* before) 0))
  (setq *soc-ns* 0)

  ;; 5. MC_SECURITY_CFG3 via mc01 mirror (#x7001C9BC) MUST drop all A57 code
  (let ((before *code-inv-all*))
    (soc-write32 (+ +mc01+ #x9BC) 1 +all+)
    (check "MC01 mirror CFG3 change invalidates all A57 code" (- *code-inv-all* before) 1))

  ;; 6. SEC carveout setup + lock (#x670/#x674/#x678), then locked write ignored
  (let ((before *code-inv-all*))
    (soc-write32 (+ +mc+ #x670) #x80300000 +all+)
    (soc-write32 (+ +mc+ #x674) 1 +all+)
    (soc-write32 (+ +mc+ #x678) 1 +all+)
    (check "MC SEC carveout setup and lock invalidates all A57 code" (- *code-inv-all* before) 3))
  (let ((before *code-inv-all*))
    (soc-write32 (+ +mc+ #x670) #x80400000 +all+)
    (check "write to already-locked carveout does not invalidate A57 code" (- *code-inv-all* before) 0))

  ;; 7. Non-secure write to SE_TZRAM_SECURITY (#x004) is ignored and must NOT invalidate A57 code
  (setq *soc-ns* 1)
  (let ((before *code-inv-all*))
    (soc-write32 (+ +se+ #x004) 0 +all+)
    (check "denied NS write to SE_TZRAM_SECURITY does not invalidate A57 code" (- *code-inv-all* before) 0))
  (setq *soc-ns* 0)

  ;; 8. Unrelated SE write (SE_INT_ENABLE #x00C) must NOT invalidate A57 code
  (let ((before *code-inv-all*))
    (soc-write32 (+ +se+ #x00C) 1 +all+)
    (check "unrelated SE register write does not invalidate A57 code" (- *code-inv-all* before) 0))

  ;; 9. Secure write clearing SE_TZRAM_SECURITY bit 0 (1 -> 0) MUST drop all A57 code and links
  (let ((before *code-inv-all*))
    (soc-write32 (+ +se+ #x004) 0 +all+)
    (check "SE_TZRAM_SECURITY 1->0 invalidates all A57 code" (- *code-inv-all* before) 1))

  ;; 10. Repeated secure write leaving SE_TZRAM_SECURITY at 0 does NOT spuriously invalidate
  (let ((before *code-inv-all*))
    (soc-write32 (+ +se+ #x004) 0 +all+)
    (check "no-op SE_TZRAM_SECURITY 0->0 does not invalidate A57 code" (- *code-inv-all* before) 0))

  ;; 11. No page-only invalidations were emitted
  (check "page-only invalidations remain zero" *code-inv-page* 0)
  (format t "nx_rammap: all passed~%"))

(test-h1-rammap)
