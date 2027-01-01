;;;; gmulti.lisp - runtime multi-slot calibration, contention-aware split, and CPU affinity masks (lowered C99).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;; Exercises the static-subset Step 2 runtime path in src/core/gpuslot.lisp and src/core/cputopo.lisp:
;;   1. Uncalibrated :dynamic GPU slot is skipped until calibrated via RT-GPU-SLOT-CALIBRATE-MEASURED.
;;   2. After calibration, RT-GPU-PLAN-SPLIT splits across sw CPU + 2 GPU slots with link transfer cost.
;;   3. Unknown/pessimistic shared resource (cap=0) collapses cleanly to the single fastest slot via CONTEND-TOGETHER-P.
;;   4. Known ample shared resource allows parallel overlap; saturated bandwidth collapses cleanly.
;;   5. Closed GPU slot is excluded automatically.
;;   6. Per-slot CPU affinity masks derived from runtime-probed heterogeneous clusters (TOPO-SLOT-INIT-FROM-RT).

(in-package :core)

(defvar *gm-out* (make-array 8 :element-type 'u64 :initial-element 0))

(defun gm-show-split (label n gran bpi)
  (declare (type u64 n gran bpi))
  (let ((end (rt-gpu-plan-split n gran bpi *gm-out*)))
    (declare (type u64 end))
    (host-write-string label)
    (host-write-string ": end=") (host-write-dec end)
    (host-write-string " shares=") (host-write-dec (aref *gm-out* 0))
    (host-write-string ",") (host-write-dec (aref *gm-out* 1))
    (host-write-string ",") (host-write-dec (aref *gm-out* 2))
    (host-newline)))

(define-entry main "main" ()
  ;; 1. Setup: slot 0 = sw CPU (calibrated, 0 launch, 20 ns/item, res bit 0 = shared DRAM),
  ;;    slot 1 = :dynamic GPU (uncalibrated, open, res bit 0 = shared DRAM),
  ;;    slot 2 = static discrete GPU (open, 400 ns launch, 10 ns/item, 100000 fs/byte link xfer, res bit 1 = link)
  (rt-gpu-slots-reset)
  (rt-gpu-slot-set 0 +rt-gslot-cpu+ +rt-gslot-flag-calibrated+ 0 20000000 0 1)
  (rt-gpu-slot-set 1 +rt-gslot-gpu+ (logior +rt-gslot-flag-dynamic+ +rt-gslot-flag-open+) 0 0 0 1)
  (rt-gpu-slot-set 2 +rt-gslot-gpu+ (logior +rt-gslot-flag-calibrated+ +rt-gslot-flag-open+) 400000000 10000000 100000 2)
  (host-write-string "ready before cal: ")
  (host-write-dec (rt-gpu-slot-ready-p 0)) (host-write-string " ")
  (host-write-dec (rt-gpu-slot-ready-p 1)) (host-write-string " ")
  (host-write-dec (rt-gpu-slot-ready-p 2)) (host-newline)
  ;; Before calibrating slot 1, only slot 0 and slot 2 receive work
  (gm-show-split "pre-cal" 120 4 0)

  ;; 2. Calibrate :dynamic slot 1 from measured probe=100 ns, batch=1100 ns for 200 items
  ;;    -> launch = 100,000,000 fs (100 ns), per = 5,000,000 fs (5 ns/item)
  (host-write-string "cal ok: ")
  (host-write-dec (rt-gpu-slot-calibrate-measured 1 100 1100 200))
  (host-write-string " ready=") (host-write-dec (rt-gpu-slot-ready-p 1))
  (host-write-string " launch=") (host-write-dec (rt-gpu-slot-launch-fs 1))
  (host-write-string " per=") (host-write-dec (rt-gpu-slot-per-fs 1))
  (host-newline)
  ;; No contention resources registered yet: all 3 slots share work (slot 2 has 10 ns + 64*0.1 ns = 16.4 ns/item)
  (gm-show-split "3way-nocontend" 200 4 64)

  ;; 3. Shared DRAM with unknown bandwidth (cap=0 -> pessimistic exclusive): drops slower slot 0, keeps slot 1 + slot 2
  (rt-gpu-res-set 0 0 1000 0)
  (rt-gpu-res-set 1 32000 900 0)
  (gm-show-split "dram-unknown" 200 4 64)

  ;; 4. Shared DRAM with ample known bandwidth (cap=50000 MB/s, eff=900): CPU + iGPU + dGPU all overlap cleanly
  (rt-gpu-res-set 0 50000 900 0)
  (gm-show-split "dram-ample" 200 4 64)

  ;; 5. Shared DRAM saturated by heavy per-item traffic (cap=5000 MB/s, eff=700, 64 B/item -> > ta+tb): collapses
  (rt-gpu-res-set 0 5000 700 0)
  (gm-show-split "dram-saturated" 200 4 64)

  ;; 6. Closed GPU slot is automatically excluded (slot 1 closed -> work goes to slot 0 + slot 2)
  (rt-gpu-res-set 0 50000 900 0)
  (rt-gpu-slot-set-open 1 0)
  (gm-show-split "slot1-closed" 200 4 64)

  ;; 7. Per-slot CPU affinity masks from runtime-probed heterogeneous clusters (prime + eff)
  (cpu-rt-topo-reset)
  (topo-slot-affinity-reset)
  (cpu-rt-topo-add #x00000000000000FF 0 8 1 5200 32768 1024 1)
  (cpu-rt-topo-add #x000000000000FF00 0 8 1 3800 16384 640 2)
  (host-write-string "aff set: ")
  (host-write-dec (topo-slot-init-from-rt 0 0)) (host-write-string " ")
  (host-write-dec (topo-slot-init-from-rt 1 2)) (host-newline)
  (host-write-string "aff0 lo=") (host-write-dec (topo-slot-affinity-lo 0))
  (host-write-string " cores=") (host-write-dec (topo-slot-affinity-cores 0))
  (host-write-string " aff1 lo=") (host-write-dec (topo-slot-affinity-lo 1))
  (host-write-string " cores=") (host-write-dec (topo-slot-affinity-cores 1))
  (host-newline))
