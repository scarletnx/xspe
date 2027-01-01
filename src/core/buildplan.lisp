;;;; buildplan.lisp - solver-driven build part granularity and concurrent job dispatch
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mirrors cmake/buildplan.cmake on top of src/core/cputopo.lisp (*CPU-CLUSTERS*, TOPO-HETEROGENEOUS-P)
;;;; so both configure-time Ninja pool generation and Lisp build tools derive part counts from total
;;;; physical RAM + LTO availability and concurrent worker limits from live available RAM + probed CPU
;;;; clusters without hardcoded per-platform exclusions or magic RAM cliffs (#6851).

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(+ctil-part-mask-bits+ topo-physical-cores topo-logical-cpus solve-kit-build-plan) :core))

(defconstant +ctil-part-mask-bits+ 64
  "architectural bitmask width (uint64_t reach_parts) of ctil --emit-parts")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun topo-physical-cores (&optional (clusters *cpu-clusters*))
    "total physical cores across CLUSTERS (minimum 1 when topology is empty)"
    (max 1 (loop for (nil . props) in clusters sum (or (getf props :cores) 0))))

  (defun topo-logical-cpus (&optional (clusters *cpu-clusters*))
    "total logical hardware threads across CLUSTERS (at least TOPO-PHYSICAL-CORES)"
    (let ((phys (topo-physical-cores clusters))
          (logical (loop for (nil . props) in clusters sum (length (getf props :cpus)))))
      (max phys logical)))

  (defun solve-kit-build-plan (&key (clusters *cpu-clusters*)
                                    phys-cores
                                    logical-cpus
                                    hetero-p
                                    (total-mib 1024)
                                    avail-mib
                                    (kit-lisp-kib 1024)
                                    (user-parts 0)
                                    dev-fast
                                    (kit-cc :cc)
                                    (lto-p t))
    "Solve (:parts P :compile-jobs J :search-workers W :lto-jobs L :per-part-mib M) from probed
     host topology CLUSTERS (or explicit PHYS-CORES/LOGICAL-CPUS/HETERO-P), TOTAL-MIB and live
     AVAIL-MIB in MiB, measured KIT-LISP-KIB description size, KIT-CC, and LTO-P:
     - Part count (:parts) depends on TOTAL-MIB (invariant across configures) and splits across
       CPU cores only when LTO-P is true so non-ThinLTO targets preserve single-TU inlining unless
       TOTAL-MIB requires RAM sharding. For KIT-CC != :CC (xcc/cbcaot), :parts is 1 because
       kitcc-aot.cmake lowers one whole-program image until per-function Lisp->CBC lowering lands.
     - Concurrent slots (:compile-jobs, :search-workers, :lto-jobs) depend on live AVAIL-MIB and
       are not capped by :parts so C resolutes compile in parallel even when :parts is 1."
    (let* ((phys (max 1 (or phys-cores (topo-physical-cores clusters))))
           (logical (max phys (or logical-cpus (topo-logical-cpus clusters))))
           (hetero (if (or phys-cores hetero-p) (not (null hetero-p)) (topo-heterogeneous-p clusters)))
           (tot (max 64 total-mib))
           (stable-mib (max 64 (truncate (* tot 3) 4)))
           (usable (max 64 (if (and avail-mib (> avail-mib 0) (<= avail-mib tot))
                               avail-mib
                               stable-mib)))
           (kib (max 64 kit-lisp-kib))
           (search-workers (max 1 (min logical (max 1 (truncate usable 512)))))
           (est-tu-mib (max 96 (truncate kib 2)))
           (shared-mib (max 48 (truncate kib 32)))
           (parts (cond ((not (eq kit-cc :cc)) 1)
                        ((> user-parts 0) (min +ctil-part-mask-bits+ user-parts))
                        (dev-fast +ctil-part-mask-bits+)
                        (t
                         (let* ((parts-cores (if (and lto-p (> phys 1)) (* phys (if hetero 2 1)) 1))
                                (budget-var (max 32 (- (truncate stable-mib 2) shared-mib)))
                                (parts-ram (if (> est-tu-mib budget-var)
                                               (truncate (+ est-tu-mib budget-var -1) budget-var)
                                               1)))
                           (min +ctil-part-mask-bits+ (max 1 parts-cores parts-ram))))))
           (per-part-mib (max 64 (+ shared-mib (truncate (+ est-tu-mib parts -1) parts))))
           (per-compile-mib (if (eq kit-cc :cc) per-part-mib 128))
           (compile-by-ram (max 1 (truncate usable per-compile-mib)))
           (compile-jobs (max 1 (min phys compile-by-ram)))
           (lto-per-mib (max 256 (* per-part-mib 4)))
           (lto-by-ram (max 1 (truncate usable lto-per-mib)))
           (lto-jobs (max 1 (min phys parts lto-by-ram))))
      (list :parts parts
            :compile-jobs compile-jobs
            :search-workers search-workers
            :lto-jobs lto-jobs
            :per-part-mib per-part-mib))))
