;;;; wait_plan.lisp - wait/hint DEFINSNs, no-result STEP-INSN-C, host *COST-CPU* selection,
;;;;                  wake-ceiling WAIT-PLAN invariants, and unpriced CONCPLAN defaults.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defun wp-check (label cond)
  (unless cond
    (error "core_wait_plan FAILED: ~A" label)))

(defun wp-check-eq (label got want)
  (unless (equal got want)
    (error "core_wait_plan FAILED (~A): got ~S, want ~S" label got want)))

;;; ---- 1. Wait/hint encodings & no-result STEP-INSN-C / STEP-INSN-C-NONE -------------------

;; None of the wait/hint instructions may leak into value-tile search (STEP-INSN-PARTS).
(dolist (spec '((isa.x86:x86 isa.x86::pause)
                (isa.x86:x86 isa.x86::monitorx)
                (isa.x86:x86 isa.x86::mwaitx)
                (isa.x86:x86 isa.x86::tpause)
                (isa.a64:a64 isa.a64::yield)
                (isa.a64:a64 isa.a64::wfe)
                (isa.a64:a64 isa.a64::wfet)))
  (destructuring-bind (isa name) spec
    (let ((i (find-insn isa name)))
      (wp-check (format nil "~A excluded from step-insn-parts" name)
                (null (car (step-insn-parts i)))))))

;; x86 machine-code encodings match llvm-mc (--triple=x86_64 -mattr=+mwaitx,+waitpkg)
(let ((buf (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)))
  (flet ((emit-bytes (form rm)
           (let ((n (isa.x86::x86-emit buf 0 (isa.x86::x86f-index (isa.x86::x86-form-named form)) 0 rm 0 0)))
             (loop for i below n collect (aref buf i)))))
    (wp-check-eq "x86 pause bytes" (emit-bytes 'isa.x86::pause 0) '(#xF3 #x90))
    (wp-check-eq "x86 monitorx bytes" (emit-bytes 'isa.x86::monitorx 0) '(#x0F #x01 #xFA))
    (wp-check-eq "x86 mwaitx bytes" (emit-bytes 'isa.x86::mwaitx 0) '(#x0F #x01 #xFB))
    (wp-check-eq "x86 tpause ecx bytes" (emit-bytes 'isa.x86::tpause 1) '(#x66 #x0F #xAE #xF1))))

;; A64 machine-code encodings and decoding match llvm-mc (--triple=aarch64 -mattr=+wfxt)
(wp-check-eq "a64 yield word" (isa-encode 'isa.a64:a64 'isa.a64::yield) #xD503203F)
(wp-check-eq "a64 wfe word" (isa-encode 'isa.a64:a64 'isa.a64::wfe) #xD503205F)
(wp-check-eq "a64 wfet x0 word" (isa-encode 'isa.a64:a64 'isa.a64::wfet :rd 0) #xD5031000)
(wp-check-eq "a64 wfet x5 word" (isa-encode 'isa.a64:a64 'isa.a64::wfet :rd 5) #xD5031005)
(flet ((a64-dec-name (word)
         (let* ((idx (isa.a64::a64-decode word))
                (insn (and (>= idx 0) (gethash idx (isa-insns-by-index (find-isa 'isa.a64:a64))))))
           (and insn (insn-name insn)))))
  (wp-check-eq "decode nop -> hint" (a64-dec-name #xD503201F) 'isa.a64::hint)
  (wp-check-eq "decode yield" (a64-dec-name #xD503203F) 'isa.a64::yield)
  (wp-check-eq "decode wfe" (a64-dec-name #xD503205F) 'isa.a64::wfe)
  (wp-check-eq "decode wfet x5" (a64-dec-name #xD5031005) 'isa.a64::wfet))

;; STEP-INSN-C and STEP-INSN-C-NONE emit valid void inline C for every wait/hint instruction
(dolist (spec
         `((isa.x86:x86 isa.x86::pause
            ,(format nil "CTIL_INLINE void CTIL_N(host_step_pause)(void)~%{~%	__asm__ __volatile__(\"pause\" : : : \"memory\");~%}~%")
            ,(format nil "CTIL_INLINE void CTIL_N(host_step_pause)(void) { }~%"))
           (isa.x86:x86 isa.x86::monitorx
            ,(format nil "CTIL_INLINE void CTIL_N(host_step_monitorx)(uint64_t addr, uint64_t ext, uint64_t hints)~%{~%	__asm__ __volatile__(\"monitorx\" : : \"a\" (addr), \"c\" (ext), \"d\" (hints) : \"memory\");~%}~%")
            ,(format nil "CTIL_INLINE void CTIL_N(host_step_monitorx)(uint64_t a0, uint64_t a1, uint64_t a2) { (void)a0; (void)a1; (void)a2; }~%"))
           (isa.x86:x86 isa.x86::mwaitx
            ,(format nil "CTIL_INLINE void CTIL_N(host_step_mwaitx)(uint64_t hints, uint64_t timeout, uint64_t ext)~%{~%	__asm__ __volatile__(\"mwaitx\" : : \"a\" (hints), \"b\" (timeout), \"c\" (ext) : \"memory\");~%}~%")
            ,(format nil "CTIL_INLINE void CTIL_N(host_step_mwaitx)(uint64_t a0, uint64_t a1, uint64_t a2) { (void)a0; (void)a1; (void)a2; }~%"))
           (isa.x86:x86 isa.x86::tpause
            ,(format nil "CTIL_INLINE void CTIL_N(host_step_tpause)(uint64_t ctrl, uint64_t hi, uint64_t lo)~%{~%	__asm__ __volatile__(\"tpause %k0\" : : \"r\" (ctrl), \"d\" (hi), \"a\" (lo) : \"memory\");~%}~%")
            ,(format nil "CTIL_INLINE void CTIL_N(host_step_tpause)(uint64_t a0, uint64_t a1, uint64_t a2) { (void)a0; (void)a1; (void)a2; }~%"))
           (isa.a64:a64 isa.a64::yield
            ,(format nil "CTIL_INLINE void CTIL_N(host_step_yield)(void)~%{~%	__asm__ __volatile__(CTIL_STEP_WORD(\"0xD503203F\") : : : \"memory\");~%}~%")
            ,(format nil "CTIL_INLINE void CTIL_N(host_step_yield)(void) { }~%"))
           (isa.a64:a64 isa.a64::wfe
            ,(format nil "CTIL_INLINE void CTIL_N(host_step_wfe)(void)~%{~%	__asm__ __volatile__(CTIL_STEP_WORD(\"0xD503205F\") : : : \"memory\");~%}~%")
            ,(format nil "CTIL_INLINE void CTIL_N(host_step_wfe)(void) { }~%"))
           (isa.a64:a64 isa.a64::wfet
            ,(format nil "CTIL_INLINE void CTIL_N(host_step_wfet)(uint64_t rd)~%{~%	__asm__ __volatile__(CTIL_STEP_WORD(\"0xD5031000 | (.Lstep_%0 << 0)\") : : \"r\" (rd) : \"memory\");~%}~%")
            ,(format nil "CTIL_INLINE void CTIL_N(host_step_wfet)(uint64_t a0) { (void)a0; }~%"))))
  (destructuring-bind (isa name want-c want-none) spec
    (wp-check-eq (format nil "step-insn-c ~A" name) (step-insn-c isa name) want-c)
    (wp-check-eq (format nil "step-insn-c-none ~A" name) (step-insn-c-none isa name) want-none)))
(format t "step-insn-c wait/hint: 7 ok~%")

;;; ---- 2. Neutral WAIT-WAY-* constants & WAIT-PLAN wake-ceiling invariants -----------------

(wp-check "neutral constants"
          (and (= wait-way-sleep 1)
               (= wait-way-spin 2)
               (= wait-way-timed 3)
               (= wait-way-sleep-spin 4)
               (= wait-way-sleep-timed 5)
               (= wait-way-spin-pause wait-way-spin)
               (= wait-way-spin-mwaitx wait-way-timed)
               (= wait-way-sleep-pause wait-way-sleep-spin)
               (= wait-way-sleep-mwaitx wait-way-sleep-timed)))

;; Unpriced (0) always returns sleep; wake ceiling late = 0 always returns sleep.
(wp-check-eq "unpriced -> sleep" (wait-plan 2000 1000000 8000 0 0 1000) wait-way-sleep)
(wp-check-eq "late=0 -> sleep" (wait-plan 2000 1000000 0 23 220 46) wait-way-sleep)
;; Wake ceiling: when ns > late, NEVER return pure wait-way-spin or wait-way-timed (even if busy=0!)
(wp-check-eq "ns>late busy=0 -> sleep-timed" (wait-plan 100000 1 8000 23 220 0) wait-way-sleep-timed)
(wp-check-eq "ns>late strong spin-only -> sleep-spin" (wait-plan 50000 1000000 8000 23 0 1000) wait-way-sleep-spin)
(wp-check-eq "ns<=late weak timed -> timed" (wait-plan 4000 1 8000 23 220 46) wait-way-timed)
(format t "wait-plan invariants: ok~%")

;;; ---- 3. Cost models: generic unpriced, x86 clocks, A64 WFE/WFET preference, PPC cell-ppu -

;; generic-cpu has no fabricated :timedwait row and no clock
(wp-check "generic-cpu has no :timedwait row" (null (cost-class-entry 'generic-cpu :timedwait)))
(let ((*cost-cpu* 'generic-cpu))
  (wp-check-eq "generic-cpu wait-prices" (wait-prices) '(0 0 1000 0)))
;; Generic x86 level (x86v4) has no fabricated clock
(let ((*cost-cpu* 'isa.x86::x86v4))
  (wp-check-eq "x86v4 wait-prices" (wait-prices) '(0 0 1000 0)))
;; Clocked x86 models
(dolist (spec '((isa.x86::znver4 5240 t)
                (isa.x86::znver5 5400 t)
                (isa.x86::skl 4000 nil)
                (isa.x86::core2 2600 nil)))
  (destructuring-bind (m want-mhz has-timed) spec
    (let ((*cost-cpu* m))
      (destructuring-bind (spin timed busy mhz) (wait-prices)
        (wp-check-eq (format nil "~A mhz" m) mhz want-mhz)
        (wp-check (format nil "~A spin>0" m) (> spin 0))
        (wp-check (format nil "~A timed" m) (if has-timed (and (> timed 0) (< busy 500)) (= timed 0)))))))

;; Clocked Amberlith A64 models prefer low-power WFE/WFET (wait-way-timed / sleep-timed) over hot yield spin
(dolist (m '(isa.a64::a64-a53 isa.a64::a64-a73 isa.a64::a64-oryon-perf isa.a64::a64-oryon-prime))
  (let ((*cost-cpu* m))
    (destructuring-bind (spin timed busy mhz) (wait-prices)
      (wp-check (format nil "~A clocked and priced" m)
                (and (> mhz 0) (> spin 0) (> timed 0) (< busy 500)))
      (wp-check-eq (format nil "~A 4us weak wait prefers timed" m)
                   (wait-plan 4000 1 16000 spin timed busy) wait-way-timed)
      (wp-check-eq (format nil "~A 100us weak wait prefers sleep-timed" m)
                   (wait-plan 100000 1 16000 spin timed busy) wait-way-sleep-timed))))

;; Cell PPU has 3200 MHz clock, unified wait/timebase costs (fence 12 + mftb 48 + pause 54 = 114 cyc -> 36 ns), no timedwait
(let ((*cost-cpu* 'isa.ppc::cell-ppu))
  (destructuring-bind (spin timed busy mhz) (wait-prices)
    (wp-check-eq "cell-ppu mhz" mhz 3200)
    (wp-check-eq "cell-ppu spin" spin 36)
    (wp-check-eq "cell-ppu timed=0" timed 0)
    (wp-check-eq "cell-ppu busy=1000" busy 1000)
    (wp-check-eq "cell-ppu short wait -> spin" (wait-plan 4000 1 7200 spin timed busy) wait-way-spin)
    (wp-check-eq "cell-ppu strong long wait -> sleep-spin"
                 (wait-plan 50000 wait-strong-late-weight 7200 spin timed busy) wait-way-sleep-spin)))
(format t "cost-model wait-prices: ok~%")

;;; ---- 4. Host *COST-CPU* selection vs foreign-host preservation ---------------------------

(let ((saved-models *models*)
      (saved-build (gethash (symbol-name 'build) *models-by-name*))
      (saved-cost-models *cost-models*)
      (saved-cpu *cost-cpu*)
      (dummy-rows '((:alu (:x 1 0.5 1 "ALU" :test)))))
  (unwind-protect
      (progn
        ;; x86 host build loading A64 or PPC guest preserves x86 *cost-cpu*
        (register-model 'build '(:family build :role :build :rec-host :x86))
        (setq *cost-cpu* 'isa.x86::znver4)
        (isa.a64::register-a64-cost 'isa.a64::a64-test-preserve :cycle "test" '(:clock-mhz 2000) dummy-rows)
        (wp-check-eq "x86 host preserves *cost-cpu* over a64" *cost-cpu* 'isa.x86::znver4)
        (isa.ppc::register-ppc-cost 'isa.ppc::ppc-test-preserve :cycle "test" '(:clock-mhz 3200) dummy-rows)
        (wp-check-eq "x86 host preserves *cost-cpu* over ppc" *cost-cpu* 'isa.x86::znver4)
        ;; A64 registration preserves *cost-cpu* until buildmodel.cmake selects the real host A64 model
        (register-model 'build '(:family build :role :build :rec-host :a64))
        (setq *cost-cpu* 'generic-cpu)
        (isa.a64::register-a64-cost 'isa.a64::a64-test-select :cycle "test" '(:clock-mhz 3533) dummy-rows)
        (wp-check-eq "a64 registration preserves *cost-cpu*" *cost-cpu* 'generic-cpu)
        ;; PPC/LV2 host build selects registered PPC model over generic-cpu
        (register-model 'build '(:family build :role :build :rec-host :ppc))
        (setq *cost-cpu* 'generic-cpu)
        (isa.ppc::register-ppc-cost 'isa.ppc::ppc-test-select :cycle "test" '(:clock-mhz 3200) dummy-rows)
        (wp-check-eq "ppc host selects ppc model" *cost-cpu* 'isa.ppc::ppc-test-select))
    (setq *models* saved-models *cost-models* saved-cost-models *cost-cpu* saved-cpu)
    (if saved-build
        (setf (gethash (symbol-name 'build) *models-by-name*) saved-build)
        (remhash (symbol-name 'build) *models-by-name*))))
(format t "host *cost-cpu* selection: ok~%")

;;; ---- 5. CONCPLAN unpriced spin = 0 (no fabricated 12 ns fallback) ------------------------

(let ((*cost-cpu* 'generic-cpu))
  (concplan-host-from-env :wp-unpriced-env)
  (wp-check-eq "concplan-host-from-env unpriced spin=0"
               (getf (concplan-host :wp-unpriced-env) :spin-turn-ns) 0)
  (wp-check-eq "concplan-host-from-env unpriced mwait=0"
               (getf (concplan-host :wp-unpriced-env) :mwait-turn-ns) 0)
  (register-conc-host :wp-unpriced-reg '(:handoff-ns 3000))
  (wp-check-eq "register-conc-host default spin=0"
               (getf (concplan-host :wp-unpriced-reg) :spin-turn-ns) 0)
  (let ((tbl (concplan-make-rt-table :wp-unpriced-env)))
    (wp-check-eq "unpriced spin budget=0" (cc-rt-spin-budget tbl 400 800 1) 0)
    (wp-check-eq "unpriced sync picks futex (sleep)"
                 (cc-rt-pick-sync tbl 400 800 0 1 1 0) +cc-sync-futex+)))
(format t "concplan unpriced default: ok~%")

(format t "core_wait_plan: PASS~%")
