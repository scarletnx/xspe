;;;; buildplan.lisp - verify src/core/buildplan.lisp matches cmake/buildplan.cmake across all host tiers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(let ((fails 0))
  (flet ((check (name got want)
           (if (equal got want)
               (format t "OK ~A~%" name)
               (progn
                 (incf fails)
                 (format t "FAIL ~A: got ~S, want ~S~%" name got want)))))
    ;; 1. PS3 LV2 self-hosted tier (2 cores, 256 MiB total / 213 MiB avail, 5120 KiB Lisp, no ThinLTO) -> 64 parts, 1 compile job
    (let ((p1 (core:solve-kit-build-plan :phys-cores 2 :logical-cpus 2 :hetero-p nil
                                         :total-mib 256 :avail-mib 213 :kit-lisp-kib 5120 :lto-p nil)))
      (check "ps3-213m"
             (list (getf p1 :parts) (getf p1 :compile-jobs) (getf p1 :search-workers) (getf p1 :lto-jobs))
             '(64 1 1 1)))
    ;; 2. 4 GiB SBC (4 cores, 4096 MiB total, 12288 KiB Lisp, ThinLTO ON) -> 6 parts invariant across avail-mib dips!
    (let ((p2 (core:solve-kit-build-plan :phys-cores 4 :logical-cpus 4 :hetero-p nil
                                         :total-mib 4096 :avail-mib 3200 :kit-lisp-kib 12288 :lto-p t))
          (p2b (core:solve-kit-build-plan :phys-cores 4 :logical-cpus 4 :hetero-p nil
                                          :total-mib 4096 :avail-mib 1500 :kit-lisp-kib 12288 :lto-p t)))
      (check "sbc-4g"
             (list (getf p2 :parts) (getf p2 :compile-jobs) (getf p2 :search-workers) (getf p2 :lto-jobs)
                   (getf p2b :parts) (getf p2b :compile-jobs) (getf p2b :search-workers))
             '(6 2 4 1 6 1 2)))
    ;; 3. 1 GiB tight host (4 cores, 1024 MiB total, 768 MiB avail, 12288 KiB Lisp, no ThinLTO) -> 64 parts, 1 compile job
    (let ((p3 (core:solve-kit-build-plan :phys-cores 4 :logical-cpus 4 :hetero-p nil
                                         :total-mib 1024 :avail-mib 768 :kit-lisp-kib 12288 :lto-p nil)))
      (check "tight-1g"
             (list (getf p3 :parts) (getf p3 :compile-jobs) (getf p3 :search-workers) (getf p3 :lto-jobs))
             '(64 1 1 1)))
    ;; 4. Heterogeneous big.LITTLE cluster list from cputopo.lisp (4+3+1 = 8 phys cores, 6144 MiB avail, 2560 KiB, ThinLTO ON)
    (let* ((pixel '((0 :kind :a520 :cpus (0 1 2 3) :cores 4 :smt 1 :clock-mhz 1950 :l3-kib 0 :capacity 191)
                    (1 :kind :a720 :cpus (4 5 6)   :cores 3 :smt 1 :clock-mhz 2600 :l3-kib 0 :capacity 741)
                    (2 :kind :x4   :cpus (7)       :cores 1 :smt 1 :clock-mhz 3105 :l3-kib 0 :capacity 1024)))
           (p4 (core:solve-kit-build-plan :clusters pixel :total-mib 8192 :avail-mib 6144 :kit-lisp-kib 2560 :lto-p t)))
      (check "hetero-8c-clusters"
             (list (core:topo-physical-cores pixel) (core:topo-logical-cpus pixel)
                   (getf p4 :parts) (getf p4 :compile-jobs) (getf p4 :search-workers) (getf p4 :lto-jobs))
             '(8 8 16 8 8 8)))
    ;; 5. 64 GiB 16c/32t workstation (SMT=2 cluster, 49152 MiB avail, 12288 KiB, ThinLTO ON)
    (let* ((ws '((0 :kind :core :cpus (0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15
                                       16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31)
                    :cores 16 :smt 2 :clock-mhz 5000 :l3-kib 65536 :capacity 1024)))
           (p5 (core:solve-kit-build-plan :clusters ws :total-mib 65536 :avail-mib 49152 :kit-lisp-kib 12288 :lto-p t)))
      (check "ws-64g"
             (list (getf p5 :parts) (getf p5 :compile-jobs) (getf p5 :search-workers) (getf p5 :lto-jobs))
             '(16 16 32 16)))
    ;; 6. Console cross-build without ThinLTO (1 part for full inlining, 11 parallel resolute slots)
    (let ((p6 (core:solve-kit-build-plan :phys-cores 16 :logical-cpus 32 :total-mib 65536 :avail-mib 49152
                                         :kit-lisp-kib 8192 :lto-p nil)))
      (check "console-no-lto" (list (getf p6 :parts) (getf p6 :compile-jobs)) '(1 11)))
    ;; 7. DEV_FAST on tight RAM (64 parts, 1 compile job) & XCC parallel resolutes (16 on ws, 1 on 213 MiB PS3)
    (let ((p7 (core:solve-kit-build-plan :phys-cores 8 :logical-cpus 16 :total-mib 2048 :avail-mib 900
                                         :kit-lisp-kib 12288 :dev-fast t :lto-p nil))
          (p8 (core:solve-kit-build-plan :phys-cores 16 :logical-cpus 32 :hetero-p t :total-mib 65536
                                         :avail-mib 49152 :kit-lisp-kib 12288 :kit-cc :xcc :lto-p nil))
          (p9 (core:solve-kit-build-plan :phys-cores 2 :logical-cpus 2 :total-mib 256 :avail-mib 213
                                         :kit-lisp-kib 5120 :kit-cc :xcc :lto-p nil)))
      (check "devfast-tight" (list (getf p7 :parts) (getf p7 :compile-jobs)) '(64 1))
      (check "xcc-resolutes" (list (getf p8 :parts) (getf p8 :compile-jobs) (getf p9 :parts) (getf p9 :compile-jobs))
             '(1 16 1 1)))
    (format t "TOTAL fails=~D~%" fails)
    (when (> fails 0)
      (error "core_buildplan: ~D check(s) failed" fails))))
