;;;; cellplan.lisp - LV2-as-host Cell Broadband Engine (:ppu / 6x :spu / :rsx) runtime pass-planner.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Shared by every XSPE_PLATFORM=lv2 kit (PS1, N64, PS2, GC, ...) as well as guest PS3 planner
;;;; tooling (src/sys/ps3/cellplan.lisp). Has zero compile-time dependency on src/sys/ps3/ or
;;;; guest ISAs:
;;;;   - When ISA.RSX is loaded (XSPE_GPU=rsx or PS3 builds), delegates to ISA.RSX:CELL-REGISTER-PASS-HOST
;;;;     so all CELL-PPU, CELL-SPU, and RSX-NV47 declarative cost facts stay single-source, and ensures
;;;;     :PPU carries software :DRAW eligibility so :GFX-RASTER units price PPU software raster against
;;;;     RSX hardware raster and fall back cleanly when RSX is unavailable.
;;;;   - When ISA.RSX is not loaded (XSPE_PLATFORM=lv2 with XSPE_GPU=sw), derives :CELL directly from
;;;;     the loaded CELL-PPU and optional CELL-SPU cost models with :RSX marked :AVAILABLE NIL.
;;;;   - Bakes the zero-allocation C99-lowerable runtime Cell dispatcher (CELL-INIT-RT-TABLE,
;;;;     CELL-RT-PICK-DOMAIN, CELL-RT-SOLVE-DAG, CELL-RT-TILE-COUNT, CELL-RT-MFC-CHUNKS,
;;;;     CELL-RT-DOMAIN-COST, CELL-RT-DOMAIN-NAME) and advertises :CELL as the active host pass-planner
;;;;     for DEFUNIT :PASS-OP units (src/core/unit.lisp).

(defpackage :os.lv2.cellplan
  (:use :cl :core)
  (:export
    #:cell-ensure-pass-host
    ;; Compile-time baked :cell domain/memory/op/hardware constants
    #:+cell-dom-ppu+ #:+cell-dom-spu+ #:+cell-dom-rsx+
    #:+cell-mem-xdr+ #:+cell-mem-ls+ #:+cell-mem-gddr3+
    #:+cell-op-scalar+ #:+cell-op-dispatch+ #:+cell-op-draw+
    #:+cell-op-clear+ #:+cell-op-copy+ #:+cell-op-fill+ #:+cell-op-flip+
    #:+cell-spu-ls-bytes+ #:+cell-spu-usable-ls-bytes+
    #:+cell-mfc-max-dma-bytes+ #:+cell-spu-cores+
    ;; Zero-allocation C99-lowerable runtime Cell dispatcher & host table
    #:*cell-rt-table* #:*cell-rt-ready*
    #:cell-init-rt-table #:cell-rt-ensure-init
    #:cell-rt-tile-count #:cell-rt-mfc-chunks
    #:cell-rt-pick-domain #:cell-rt-solve-dag
    #:cell-rt-domain-cost #:cell-rt-domain-name
    #:cell-rt-set-rsx-avail #:cell-rt-set-spu-avail))

(in-package :os.lv2.cellplan)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun cell-register-sw-pass-host (&optional (host :cell))
    "Register :CELL pass-host when ISA.RSX is absent (e.g. XSPE_PLATFORM=lv2, XSPE_GPU=sw):
     derives :PPU and :SPU facts from loaded CELL-PPU / CELL-SPU cost models and marks :RSX
     unavailable so runtime domain queries resolve cleanly to :PPU / :SPU."
    (let* ((ppu-m (find-cost-model 'cell-ppu nil))
           (spu-m (find-cost-model 'cell-spu nil))
           (pp (and ppu-m (costm-props ppu-m)))
           (sp (and spu-m (costm-props spu-m)))
           (ppu-cores (max 1 (* (or (getf pp :cores) 1) (or (getf pp :smt-threads) 2))))
           (ppu-launch (or (getf pp :dispatch-overhead-ns) 40))
           (spu-launch (or (getf sp :dispatch-overhead-ns) 1570))
           (spu-ls-cap (or (getf sp :local-store-bytes) 262144))
           (spu-code-bytes (or (getf sp :default-code-bytes) 32768))
           (spu-usable-ls (max 1 (- spu-ls-cap spu-code-bytes)))
           (spu-dma-chunk (or (getf sp :mfc-max-dma-bytes) 16384))
           (spu-cores (or (getf sp :cores) 6))
           (mfc-setup (or (getf sp :mfc-setup-ns) 75))
           (mfc-wait (or (getf sp :mfc-tag-wait-ns) 70))
           (mbox-ns (or (getf pp :spu-mbox-kick-ns) 785))
           (spu-signal-ns (or (getf sp :spu-signal-ns) (getf pp :spu-signal-ns) 80))
           (xdr-eff-mbps (or (getf sp :xdr-effective-mbps) 11600)))
      (flet ((mbps->ns/kib (mbps) (ceiling 1024000 (max 1 mbps))))
        (core::register-pass-host
         host
         (list :architecture :heterogeneous
               :engines
               (list
                (list :ppu
                      :ops '(:draw :scalar :dispatch :copy :fill :clear :write-back :flip)
                      :memory :xdr
                      :local-capacity nil
                      :cores ppu-cores
                      :pass-capable nil
                      :launch-cost ppu-launch
                      :base-cost 10
                      :per-item-cost 16
                      :op-item-cost '((:scalar . 4) (:dispatch . 16) (:copy . 4)
                                      (:fill . 4) (:clear . 4) (:write-back . 2) (:flip . 0))
                      :switch-cost 0
                      :async-with '(:spu :rsx))
                (list :spu
                      :ops '(:dispatch :copy :fill)
                      :memory :ls
                      :local-capacity spu-ls-cap
                      :usable-capacity spu-usable-ls
                      :dma-chunk-bytes spu-dma-chunk
                      :cores spu-cores
                      :tile-align 16
                      :pass-capable nil
                      :launch-cost spu-launch
                      :base-cost 4
                      :per-item-cost 1
                      :op-item-cost '((:dispatch . 1) (:copy . 1) (:fill . 1))
                      :switch-cost 0
                      :async-with '(:ppu :rsx))
                (list :rsx
                      :ops '(:draw :draw-indirect :clear :clear-masked :copy :fill
                             :resolve :write-back :flip)
                      :memory :gddr3
                      :local-capacity 268435456
                      :pass-capable t
                      :available nil
                      :launch-cost 25000
                      :base-cost 4
                      :per-item-cost 1
                      :op-item-cost '((:draw . 1) (:draw-indirect . 1) (:clear . 1) (:clear-masked . 1)
                                      (:copy . 1) (:fill . 1) (:resolve . 1) (:write-back . 1) (:flip . 0))
                      :switch-cost 12
                      :async-with '(:ppu :spu)))
               :transfers
               (list
                (list :xdr :ls :launch (+ mfc-setup mfc-wait)
                      :per-kib (mbps->ns/kib xdr-eff-mbps) :domains '(:host :copy))
                (list :ls :xdr :launch (+ mfc-setup mfc-wait)
                      :per-kib (mbps->ns/kib xdr-eff-mbps) :domains '(:host :copy)))
               :pass-cost '(:begin 32 :end 32 :load-ram 44 :store-ram 44 :load-clear 8
                            :tile-read nil :pixel-interlock nil)
               :barriers
               (list
                (list :cell-mfc-fence  :cost mfc-wait      :domains '(:copy :shader))
                (list :cell-spu-signal :cost spu-signal-ns :domains '(:shader :copy))
                (list :cell-ppu-sync   :cost 30            :domains '(:host))
                (list :cell-spu-mbox   :cost mbox-ns       :domains '(:host :shader :copy))
                (list :cell-full-sync  :cost 35000         :domains '(:all))))))))

  (defun cell-ensure-pass-host (&optional (host :cell))
    "Ensure heterogeneous :CELL pass-host is registered in CORE:*PASSPLAN-HOSTS* from the loaded
     CELL-PPU, CELL-SPU, and (when present) RSX-NV47 declarative cost models."
    (let* ((rsx-pkg (find-package :isa.rsx))
           (reg-fn (and rsx-pkg (find-symbol "CELL-REGISTER-PASS-HOST" rsx-pkg))))
      (if (and reg-fn (fboundp reg-fn))
          (progn
            (funcall reg-fn host)
            ;; PPU can always execute software rasterization (:draw) at its derived :per-item-cost
            ;; so :gfx-raster units price PPU software raster against RSX hardware raster and fall
            ;; back cleanly to :ppu when RSX is unavailable.
            (let* ((h (core::passplan-host host))
                   (ppu-e (assoc :ppu (getf h :engines))))
              (when (and ppu-e (not (member :draw (getf (cdr ppu-e) :ops))))
                (setf (getf (cdr ppu-e) :ops) (cons :draw (getf (cdr ppu-e) :ops)))))
            host)
          (cell-register-sw-pass-host host))))

  (cell-ensure-pass-host :cell)
  ;; Advertise :CELL as the active host pass-planner for DEFUNIT :PASS-OP units (src/core/unit.lisp).
  (core:unit-set-passplan-host :cell :pick-fn 'cell-rt-pick-domain :unit-suffix " ns"))

;;; ---- Compile-time hardware & passplan index constants (zero runtime overhead in C99) ----------

(defconstant +cell-dom-ppu+   (passplan-domain-index :cell :ppu))
(defconstant +cell-dom-spu+   (passplan-domain-index :cell :spu))
(defconstant +cell-dom-rsx+   (passplan-domain-index :cell :rsx))

(defconstant +cell-mem-xdr+   (passplan-mem-index :cell :xdr))
(defconstant +cell-mem-ls+    (passplan-mem-index :cell :ls))
(defconstant +cell-mem-gddr3+ (passplan-mem-index :cell :gddr3))

(defconstant +cell-op-scalar+   (passplan-op-code :cell :scalar))
(defconstant +cell-op-dispatch+ (passplan-op-code :cell :dispatch))
(defconstant +cell-op-draw+     (passplan-op-code :cell :draw))
(defconstant +cell-op-clear+    (passplan-op-code :cell :clear))
(defconstant +cell-op-copy+     (passplan-op-code :cell :copy))
(defconstant +cell-op-fill+     (passplan-op-code :cell :fill))
(defconstant +cell-op-flip+     (passplan-op-code :cell :flip))

(defconstant +cell-spu-ls-bytes+        (passplan-domain-prop :cell :spu :local-capacity))
(defconstant +cell-spu-usable-ls-bytes+ (passplan-domain-prop :cell :spu :usable-capacity))
(defconstant +cell-mfc-max-dma-bytes+   (passplan-domain-prop :cell :spu :dma-chunk-bytes))
(defconstant +cell-spu-cores+           (passplan-domain-prop :cell :spu :cores))

;;; ---- Data-Oriented static-subset C99-lowerable runtime Cell dispatcher ------------------------

(define-passplan-rt-table cell-init-rt-table :cell)
(define-passplan-rt-tiler cell-rt-tile-count cell-rt-mfc-chunks :cell :spu)

(declaim (type pp-rt-table *cell-rt-table*)
         (type u8 *cell-rt-ready*))
(defparameter *cell-rt-table* (make-pp-rt-table))
(defparameter *cell-rt-ready* 0)

(defun cell-rt-ensure-init ()
  "Lazily initialize the shared LV2 host *CELL-RT-TABLE* once from the baked :CELL pass-host."
  (when (= *cell-rt-ready* 0)
    (cell-init-rt-table *cell-rt-table*)
    (setq *cell-rt-ready* 1))
  *cell-rt-table*)

(defun cell-rt-set-rsx-avail (avail)
  "Toggle runtime RSX availability (1 available, 0 unavailable) in *CELL-RT-TABLE*."
  (declare (type u32 avail))
  (cell-rt-ensure-init)
  (pp-rt-set-domain-avail *cell-rt-table* +cell-dom-rsx+ avail)
  nil)

(defun cell-rt-set-spu-avail (avail)
  "Toggle runtime SPU availability (1 available, 0 unavailable) in *CELL-RT-TABLE*."
  (declare (type u32 avail))
  (cell-rt-ensure-init)
  (pp-rt-set-domain-avail *cell-rt-table* +cell-dom-spu+ avail)
  nil)

(defun cell-rt-pick-domain (tbl op-kind items bytes src-mem dst-mem)
  "Zero-allocation O(ndomains) runtime Cell placement query over baked :cell PP-RT-TABLE."
  (declare (type pp-rt-table tbl) (type u32 op-kind src-mem dst-mem) (type u64 items bytes))
  (pp-rt-pick-domain tbl op-kind items bytes src-mem dst-mem))

(defun cell-rt-solve-dag (dag tbl)
  "Zero-allocation Data-Oriented runtime Cell heterogeneous DAG solver -> total placement cost."
  (declare (type pp-rt-dag dag) (type pp-rt-table tbl))
  (pp-rt-solve-dag dag tbl))

(defun cell-rt-domain-cost (tbl dom op-kind items bytes src-mem dst-mem)
  "Exact runtime cost in ns for running OP-KIND (ITEMS, BYTES, SRC-MEM -> DST-MEM) on Cell domain DOM,
   or #xFFFFFFFFFFFFFFFF if DOM is unavailable or cannot legally run the op."
  (declare (type pp-rt-table tbl) (type u32 dom op-kind src-mem dst-mem) (type u64 items bytes))
  (let ((ok (logand op-kind 31))
        (op-bit (ash 1 (logand op-kind 31))))
    (declare (type u32 ok op-bit))
    (if (and (< dom (pprt-ndomains tbl))
             (logbitp dom (pprt-dom-avail tbl))
             (/= (logand (aref (pprt-dom-op-mask tbl) dom) op-bit) 0))
        (let ((cap (aref (pprt-dom-cap tbl) dom))
              (minb (aref (pprt-dom-min-bytes tbl) dom)))
          (declare (type u64 cap minb))
          (if (and (or (= cap 0) (<= bytes cap))
                   (or (= bytes 0) (>= bytes minb)))
              (let* ((mem (aref (pprt-dom-mem tbl) dom))
                     (exec (pp-rt-exec-cost tbl dom ok items))
                     (cin (if (< src-mem +pp-rt-max-mems+) (pp-rt-xfer-cost tbl src-mem mem bytes) 0))
                     (cout (if (< dst-mem +pp-rt-max-mems+) (pp-rt-xfer-cost tbl mem dst-mem bytes) 0)))
                (declare (type u32 mem) (type u64 exec cin cout))
                (pp-rt-sat-add exec (pp-rt-sat-add cin cout)))
              #xFFFFFFFFFFFFFFFF))
        #xFFFFFFFFFFFFFFFF)))

(defun cell-rt-domain-name (dom)
  "Human-readable lowercase engine name for Cell domain index DOM."
  (declare (type u32 dom))
  (cond ((= dom +cell-dom-ppu+) "ppu")
        ((= dom +cell-dom-spu+) "spu")
        ((= dom +cell-dom-rsx+) "rsx")
        (t "none")))
