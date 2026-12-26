;;;; spulink.lisp - a machine's unit (core/unit.lisp) run by an SPU that takes jobs, for a kit on LV2.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; For a kit whose recompiler writes the unit's code for an SPU too (the switch rec-spu, spuunit.lisp): the functions of that
;;;; writer are called by the names that they have from it (GLUE). There is one unit in a kit, and no name of it here: what is its
;;;; own is the declaration's (ITS, UNIT-OWN), or derived from it by the writer.
;;;;
;;;; This defines <NAME>-UNIT-OPEN, -STEPS, -HOME and -CLOSE, which the machine calls where it runs the unit. It is so by itself in
;;;; such a kit; --no-<name>-spu leaves the unit to the PPU (run/unit.lisp). Where LV2 gives no SPU, that is said and the PPU runs it.
;;;;
;;;; A job: the unit's state goes to a page of guest memory, the SPU fetches it and :MEMORY, runs at most as many instructions as
;;;; the unit may, stops before one that is the PPU's and writes both back. The words of the devices' registers that an instruction
;;;; only reads or keeps (UNIT-WORDS) lie behind the state; every other access is the PPU's, by :STEP. A register file that no
;;;; such instruction names stays on the page until one of the PPU's does, or the unit's run ends.
;;;;
;;;; The programs: one for each content of the unit's code, which one the SPU has, and what of it is still to be written.
;;;;
;;;; --<name>-spu-check: the PPU runs each job's instructions again by :STEP from the same start and compares the state, the memory
;;;; and the registers; its own result stands. The first that differ are said, with where they began.
;;;;
;;;; Who sees what when: the caller writes the pages, then SYNC, then the job's word, which the SPU watches; the SPU writes the
;;;; pages, then its answer, which a fence keeps behind them; the caller reads the answer, then SYNC, then the pages.
;;;;
;;;; The static cost plan (k * (n + c)): derived at compile time from the host ISA cost models (src/isa/ppc/cost.lisp,
;;;; src/isa/spu/cost.lisp), the host :cell pass-planner (src/os/lv2/cellplan.lisp), the unit's DEFUNIT declaration
;;;; (:memory read/write bytes, :code, :window), and the unit's proved SPU plans (spuunit.lisp). At open time,
;;;; CORE:PP-RT-ENVELOPE computes the exact crossover instruction count where SPU beats PPU; at run time,
;;;; OS.LV2.CELLPLAN:CELL-RT-PICK-DOMAIN chooses PPU or SPU from real turn/job instruction counts (never a queue capacity),
;;;; logs the choice once at startup and on regime switches, and validates measured job latency against the static model.
;;;; All decisions depend on instruction counts and static costs alone, so a run is deterministic.
;;;;
;;;; A page is a machine's guest memory, which a save state has whole; a kit on LV2 has no save states. One that gets them ends
;;;; the thread before a load, as the job's line would come back with an old job.

(defpackage :spulink
  (:use :cl :core :lib))
(in-package :spulink)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun written (name) "what the unit's writer has at NAME" (symbol-value (intern name :rec-spu)))
  (defun the-unit () "its name" (funcall (intern "SPU-UNIT-NAME" :rec-spu)))
  (defun unit-text (text) "TEXT with the unit's name for each ~A or ~(~A~) in it" (apply #'format nil text (make-list 4 :initial-element (symbol-name (the-unit))))))

(defmacro its (key) "what the unit's declaration has for KEY, a form" (unit-get (the-unit) key))
(defmacro its-own (fmt) "the unit's variable FMT, with its name for ~A" (unit-symbol (the-unit) fmt))
(defmacro runner () '(its-own "*~A-RUNNER*"))
(defmacro define-its (fmt args &body body) "its function FMT, which the machine calls" `(defun ,(unit-symbol (the-unit) fmt) ,args ,@body))
(defmacro on-cpu (cpu &body body)
  "BODY with the unit's state as CPU"
  `(let ((,cpu (its :cpu))) (declare (type ,(isa-state (find-isa (unit-get (the-unit) :isa))) ,cpu)) ,@body))
(defmacro control (key cpu) "the place KEY of its DEFCONTROL in CPU" `(,(first (getf (find-control (unit-get (the-unit) :isa)) key)) ,cpu))
(defmacro in-slot (cpu) "and the one that is 0 but in a branch's slot" `(,(first (getf (getf (find-control (unit-get (the-unit) :isa)) :delay-state) :flag)) ,cpu))
(defmacro glue (name &rest args) "the function or macro NAME of the unit's writer (spuunit.lisp)" `(,(intern (format nil "SPU-UNIT-~A" name) :rec-spu) ,@args))
(defmacro glue-n (name) "its constant NAME" (intern (format nil "+SPU-UNIT-~A+" name) :rec-spu))
(defmacro spu-n (name) "the constant NAME of every program on an SPU (genspu.lisp)" (intern (format nil "+~A+" name) :rec-spu))
(defmacro head (program name) "what PROGRAM's head has at NAME" `(mem-read 32 (+ ,program (glue-n ,name))))
(defmacro what () "the thread, for LV2's errors" (unit-text "the ~A's SPU"))
(defmacro unit-prefix () "the unit's log prefix, e.g. \"<name>: \"" (unit-text "~(~A~): "))
(defmacro tell (level &rest items)
  "SAY, the line the unit's; a text has its name for each ~A"
  `(say ,level ,(unit-text "~(~A~): ") ,@(mapcar (lambda (i) (if (stringp i) (unit-text i) i)) items)))

;;; ---- the pages -----------------------------------------------------------------------------------------------
;;; In the unit's :PAGES, one after the other from multiples of 4 KiB, or of 64 KiB what is larger than that. A program has the
;;; writer's head and the image of the local store from where programs begin up to the shuffle tables; as many as there is room for.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun up (at n) (* n (ceiling at n)))
  (defun pages ()
    "((name value) ...)"
    (destructuring-bind (at to) (unit-get (the-unit) :pages)
      (let* ((memory (second (first (unit-get (the-unit) :memory)))) (tables (written "+SPU-UNIT-TABLES+")) (out nil)
             (room (up (+ (written "+SPU-UNIT-HEAD+") (- tables (written "+SPU-PROGRAM+"))) 4096)))
        (loop for (name bytes) in `((+line+ 4096) (+state+ 4096) (+again+ 4096) (+start+ ,memory) (+theirs+ ,memory) (+jobs+ ,(- (written "+SPU-UNIT-JOBS-OWN+") (written "+SPU-UNIT-JOBS+")))
                                    (+tables+ ,(- (written "+SPU-UNIT-JOBS+") tables)) (+programs+ ,room))
              do (setq at (up at (if (> bytes 65536) 65536 4096))) (push (list name at) out) (incf at bytes))
        (let ((most (floor (- to (second (first out))) room)))
          (append (nreverse out) (list (list '+room+ room) (list '+most+ most) (list '+memory+ (first (first (unit-get (the-unit) :memory)))) (list '+memory-bytes+ memory))))))))
(defmacro define-pages ()
  (when (< (second (assoc '+most+ (pages))) 1)
    (error "defunit ~A: its :pages ~{~X to ~X~} have no room for one program of ~X bytes" (the-unit) (unit-get (the-unit) :pages) (second (assoc '+room+ (pages)))))
  `(progn ,@(loop for (name value) in (pages) collect `(defconstant ,name ,value))))
(define-pages)
;; +LINE+     the job's line, the SPU's answer, what LV2 reads of the thread (below)
;; +STATE+    the unit's state as the programs have it, the devices' words, the job's line of it (genspu.lisp)
;; +AGAIN+    with a comparison: the PPU's state after the same instructions
;; +START+    and the memory before the job
;; +THEIRS+   and as the SPU left it
;; +JOBS+     the program that takes the jobs
;; +TABLES+   the shuffle tables, on their way to the local store
;; +PROGRAMS+ +MOST+ programs of +ROOM+ bytes, number 0 is none
;; and +MEMORY+ is where the unit's :MEMORY is, +MEMORY-BYTES+ of it

;; Hardware facts sourced from the host cost models and :cell pass-planner (zero hand-written tuning constants)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun spu-plan-derive ()
    "Derive static k*(n+c) cost parameters for THE-UNIT from CELL-PPU, CELL-SPU, :CELL pass-host,
     DEFUNIT (:memory, :code, :window), and REC-SPU proved plans and state layout.
     Returns a plist of compile-time integer constants (all times in ns, sizes in bytes)."
    (let* ((u (the-unit))
           (isa-sym (unit-get u :isa))
           (ppu-m (find-cost-model 'isa.ppc::cell-ppu))
           (spu-m (find-cost-model 'isa.spu::cell-spu))
           (pp (costm-props ppu-m))
           (sp (costm-props spu-m))
           (cell-h (core::passplan-host :cell))
           (ppu-e (cdr (assoc :ppu (getf cell-h :engines))))
           (spu-e (cdr (assoc :spu (getf cell-h :engines))))
           (ppu-sync-b (find :cell-ppu-sync (getf cell-h :barriers) :key (lambda (b) (getf b :name))))
           (ppu-sync-ns (if ppu-sync-b (getf ppu-sync-b :cost) 30))
           ;; True hardware facts
           (cache-line (getf pp :cache-line-bytes))
           (ls-bytes os.lv2.cellplan:+cell-spu-ls-bytes+)
           (mfc-max-dma os.lv2.cellplan:+cell-mfc-max-dma-bytes+)
           ;; Unit work footprint from DEFUNIT + REC-SPU
           (mem-in (unit-memory-read-bytes u))
           (mem-out (unit-memory-write-bytes u))
           (code-bytes (unit-code-bytes u))
           (code-words (max 1 (floor code-bytes 4)))
           (window (or (unit-get u :window) (* 16 code-words)))
           (reached (funcall (intern "SPU-UNIT-REACHED" :rec-spu)))
           (state-bytes (loop for (a . b) in reached sum (- b a)))
           (state-elems (max 1 (length reached)))
           (slots (written "*SPU-UNIT-SLOTS*"))
           (regs (written "*SPU-UNIT-REGISTERS*"))
           (reg-words (+ (length (cdr (first regs))) (length (cdr (second regs)))))
           (job-slot-bytes (+ (loop for (nil nil b n k) in slots when (eq k :job) sum (* b (or n 1)))
                              (* 4 reg-words)))
           ;; Derived per-job fixed delivery cost L_job (ns):
           ;;   1) PPU<->SPU wakeup/wait + 2x PPU sync
           ;;   2) SPU MFC DMA :get (:memory + state list), :begin line, :put (:memory + state list), :mark line
           ;;   3) PPU state-put/state-take/registers marshal + XDR/L2 cache-line coherency
           (mfc-setup (getf sp :mfc-setup-ns))
           (mfc-elem (getf sp :mfc-list-elem-ns))
           (mfc-wait (getf sp :mfc-tag-wait-ns))
           (xdr-mbps (getf sp :xdr-effective-mbps))
           (state-dma-ns (+ mfc-setup
                            (* state-elems mfc-elem)
                            (ceiling (* state-bytes 1000) xdr-mbps)
                            mfc-wait))
           (mem-in-dma-ns (isa.spu::spu-dma-time-ns mem-in :space :xdr :direction :get :wait-p t))
           (mem-out-dma-ns (isa.spu::spu-dma-time-ns mem-out :space :xdr :direction :put :wait-p t))
           (line-dma-ns (isa.spu::spu-dma-time-ns cache-line :space :xdr :direction :put :wait-p t))
           (dispatch-ns (+ (getf sp :dispatch-overhead-ns) (* 2 ppu-sync-ns)))
           (ppu-mhz (getf pp :clock-mhz))
           (ppu-ipc (getf pp :in-order-ipc-milli))
           (nwords (ceiling job-slot-bytes 4))
           (nlines (ceiling job-slot-bytes cache-line))
           (marshal-exec-ns (ceiling (* 4 nwords 1000 1000) (* ppu-ipc ppu-mhz)))
           (marshal-coh-ns (ceiling (* (+ (* nlines (+ (getf pp :xdr-miss-cycles) (getf pp :l2-hit-cycles)))
                                          (getf pp :xdr-miss-cycles))
                                       1000)
                                    ppu-mhz))
           (job-fixed-ns (+ dispatch-ns mem-in-dma-ns state-dma-ns line-dma-ns
                            mem-out-dma-ns state-dma-ns line-dma-ns
                            marshal-exec-ns marshal-coh-ns))
           (read-bytes (+ mem-in state-bytes))
           (write-bytes (+ mem-out state-bytes))
           (job-bytes (max read-bytes write-bytes))
           ;; Transfer cost that :cell's PP-RT-TABLE already accounts for on :xdr <-> :ls for JOB-BYTES
           (xfer-in (find-if (lambda (tr) (and (eq (getf tr :from) :xdr) (eq (getf tr :to) :ls)))
                             (getf cell-h :transfers)))
           (xfer-out (find-if (lambda (tr) (and (eq (getf tr :from) :ls) (eq (getf tr :to) :xdr)))
                              (getf cell-h :transfers)))
           (job-kib (ash (+ job-bytes 1023) -10))
           (rt-xfer-ns (+ (if xfer-in (+ (getf xfer-in :launch) (* (getf xfer-in :per-kib) job-kib)) 0)
                          (if xfer-out (+ (getf xfer-out :launch) (* (getf xfer-out :per-kib) job-kib)) 0)))
           (spu-launch-ns (max 0 (- job-fixed-ns rt-xfer-ns)))
           (ppu-launch-ns (getf pp :dispatch-overhead-ns))
           ;; Derived per-guest-instruction costs k_spu and k_ppu (ns/insn):
           ;;   - avg host SPU instructions per proved guest instruction from REC-SPU::*SPU-UNIT-PAIR*
           ;;   - SPU cycles/guest-insn from CELL-SPU (:in-order-ipc-milli, :ls-load-cycles, :branch-mispredict-cycles, :clock-mhz)
           ;;   - PPU/SPU ratio from :CELL pass-host (:ppu :scalar vs :dispatch over :spu :dispatch),
           ;;     weighted by the fraction of the unit's ISA touching wide (>= 128-bit) :KEPT register files
           (plans (written "*SPU-UNIT-PAIR*"))
           (n-proved 0)
           (sum-host 0)
           (kept-vec (loop for (acc nil b nil k) in slots when (and (eq k :kept) (>= b 16)) collect acc))
           (insns (isa-insn-list isa-sym))
           (n-vec 0)
           (spu-names-fn (intern "SPU-UNIT-NAMES" :rec-spu)))
      (dolist (p plans)
        (unless (eq (second p) :refused)
          (let ((vs (remove-if-not #'consp (rest p))))
            (when vs
              (incf n-proved)
              (incf sum-host (max 1 (first (first vs))))))))
      (dolist (i insns)
        (when (some (lambda (f) (member (core::rf-slot f) kept-vec)) (funcall spu-names-fn i))
          (incf n-vec)))
      (let* ((avg-host (if (> n-proved 0) (/ (float sum-host 1d0) n-proved) 1.0d0))
             (vec-frac (if (> (length insns) 0) (/ (float n-vec 1d0) (length insns)) 0.0d0))
             (spu-mhz (getf sp :clock-mhz))
             (spu-ipc (getf sp :in-order-ipc-milli))
             (spu-cyc (+ (/ (* avg-host 1000.0d0) spu-ipc)
                         (* 2 (getf sp :ls-load-cycles))
                         (/ (float (getf sp :branch-mispredict-cycles) 1d0) 2.0d0)))
             (k-spu-ns (max 1 (round (/ (* spu-cyc 1000.0d0) spu-mhz))))
             (ppu-op-costs (getf ppu-e :op-item-cost))
             (spu-op-costs (getf spu-e :op-item-cost))
             (ppu-sc (or (cdr (assoc :scalar ppu-op-costs)) 4))
             (ppu-dp (or (cdr (assoc :dispatch ppu-op-costs)) (getf ppu-e :per-item-cost) 16))
             (spu-dp (max 1 (or (cdr (assoc :dispatch spu-op-costs)) (getf spu-e :per-item-cost) 1)))
             (ratio (+ (* (- 1.0d0 vec-frac) (/ (float ppu-sc 1d0) spu-dp))
                       (* vec-frac (/ (float ppu-dp 1d0) spu-dp))))
             (k-ppu-ns (max (+ k-spu-ns 1) (round (* k-spu-ns ratio)))))
        (list :cache-line cache-line
              :ls-bytes ls-bytes
              :mfc-max-dma mfc-max-dma
              :read-bytes read-bytes
              :write-bytes write-bytes
              :job-bytes job-bytes
              :k-ppu-ns k-ppu-ns
              :k-spu-ns k-spu-ns
              :job-fixed-ns job-fixed-ns
              :ppu-launch-ns ppu-launch-ns
              :spu-launch-ns spu-launch-ns
              :plan-horizon window
              :cooldown-min code-words
              :cooldown-max (* 2 window)
              :balance-cap-ns (floor (* window k-ppu-ns) 4)
              :balance-probe-ns (max job-fixed-ns (floor (* code-words k-ppu-ns) 2))
              :validate-jobs code-words)))))

(defmacro define-spu-plan-constants ()
  (let ((p (spu-plan-derive)))
    `(progn
       (defconstant +spu-cache-line+ ,(getf p :cache-line) "host cache line bytes (hardware fact from CELL-PPU)")
       (defconstant +spu-ls-bytes+ ,(getf p :ls-bytes) "SPU Local Store bytes (hardware fact from CELL-SPU)")
       (defconstant +spu-mfc-max-dma+ ,(getf p :mfc-max-dma) "SPU MFC max single DMA bytes (hardware fact from CELL-SPU)")
       ;; the line's page: the caller's cache line, the job; the SPU's behind it, its answer (JOBS-MARK); then
       (defconstant +spu-begun+ ,(* 2 (getf p :cache-line)) "the SPU's: the last job that began to write its pages back")
       (defconstant +spu-args+ ,(* 4 (getf p :cache-line)) "what LV2 reads of the thread (sputhread.lisp)")
       ;; Derived static k*(n+c) parameters for this unit (all times in ns, sizes in bytes)
       (defconstant +spu-job-read-bytes+ ,(getf p :read-bytes))
       (defconstant +spu-job-write-bytes+ ,(getf p :write-bytes))
       (defconstant +spu-job-bytes+ ,(getf p :job-bytes))
       (defconstant +spu-k-ppu-ns+ ,(getf p :k-ppu-ns))
       (defconstant +spu-k-spu-ns+ ,(getf p :k-spu-ns))
       (defconstant +spu-job-fixed-ns+ ,(getf p :job-fixed-ns))
       (defconstant +spu-ppu-launch-ns+ ,(getf p :ppu-launch-ns))
       (defconstant +spu-spu-launch-ns+ ,(getf p :spu-launch-ns))
       (defconstant +spu-plan-horizon+ ,(getf p :plan-horizon))
       (defconstant +spu-cooldown-min+ ,(getf p :cooldown-min))
       (defconstant +spu-cooldown-max+ ,(getf p :cooldown-max))
       (defconstant +spu-balance-cap-ns+ ,(getf p :balance-cap-ns))
       (defconstant +spu-balance-probe-ns+ ,(getf p :balance-probe-ns))
       (defconstant +spu-validate-jobs+ ,(getf p :validate-jobs)))))
(define-spu-plan-constants)

(declaim (type pp-rt-table *spu-plan-table*)
         (type pp-rt-env *spu-plan-env*)
         (type u32 *spu-plan-cross* *spu-regime*)
         (type u8 *spu-plan-ready* *spu-plan-warned* *spu-turn-ran*)
         (type u32 *spu-while*)
         (type u64 *spu-whiles* *spu-while-from* *spu-while-ran*)
         (type u8 *spu-check* *spu-ready* *spu-jumped* *spu-away*) (type u64 *spu-until*)
         (type u32 *spu-seq* *spu-loaded* *spu-now* *spu-count* *spu-bad* *spu-stop*)
         (type u64 *spu-inside* *spu-own-kept* *spu-own-others* *spu-runs* *spu-ran* *spu-loads* *spu-checked* *spu-finds* *spu-short* *spu-no-code*
               *spu-dropped* *spu-pieces* *spu-no-run* *spu-us-find* *spu-us-write* *spu-us-load* *spu-us-put* *spu-us-wait* *spu-us-take*))
(defparameter *spu-plan-table* (make-pp-rt-table) "baked :CELL passplan table specialized for this unit's k*(n+c)")
(defparameter *spu-plan-env* (make-pp-rt-env) "lower envelope of PPU vs SPU cost over 1..+SPU-PLAN-HORIZON+")
(defparameter *spu-plan-ready* 0 "1: *SPU-PLAN-TABLE* and *SPU-PLAN-CROSS* are initialized")
(defparameter *spu-plan-cross* #xFFFFFFFF "static crossover instruction count where SPU beats PPU (from PP-RT-ENVELOPE)")
(defparameter *spu-regime* #xFFFFFFFF "last logged execution domain (+CELL-DOM-PPU+ or +CELL-DOM-SPU+)")
(defparameter *spu-plan-warned* 0 "1: runtime job-latency divergence note already emitted")
(defparameter *spu-turn-ran* 0 "1: SPU executed at least one job in the current turn (cleared by UNIT-HOME)")
(defparameter *spu-check* 0 "1 while the caller's processor runs each job again")
(defparameter *spu-until* 0 "the field up to which it does")
(defparameter *spu-ready* 0 "1: the thread takes jobs")
(defparameter *spu-seq* 0 "the last job's number")
(defparameter *spu-own-kept* 0 "instructions that are the caller's, or run there as too few are left, and that name a register which stays with the SPU")
(defparameter *spu-own-others* 0 "and the others")
(defparameter *spu-away* 0 "1: the registers that stay with the SPU are on the state's page alone, as the last job left them")
(defparameter *spu-jumped* 0 "1: the last job ended where there is no code yet")
(defparameter *spu-inside* 0 "instructions that the caller's processor ran as a turn had ended in the middle of a block")
(defparameter *spu-while* +spu-cooldown-min+ "the instructions for which it runs the unit by itself, the next time")
(defparameter *spu-whiles* 0 "how often the planner routed a stretch to PPU") (defparameter *spu-while-ran* 0 "and the instructions in them")
(defparameter *spu-while-from* 0 "the unit's instructions where the last cooldown began, until it is counted")
(defparameter *spu-count* 0 "the programs")
(defparameter *spu-now* 0 "the program for what is in the unit's code")
(defparameter *spu-loaded* 0 "the program that the SPU has")
(defparameter *spu-bad* 0 "jobs that ended otherwise than the machine's own steps")
(defparameter *spu-stop* #xFFFFFFFF "the unit's pc before the caller's instruction at which the last job stopped, FFFFFFFFh: none")
(defparameter *spu-runs* 0) (defparameter *spu-ran* 0) (defparameter *spu-loads* 0) (defparameter *spu-checked* 0)
(defparameter *spu-finds* 0 "how often the code was looked at") (defparameter *spu-pieces* 0 "pieces written")
(defparameter *spu-dropped* 0 "how often all programs were dropped for want of room")
(defparameter *spu-short* 0 "runs that ended with too few left for a block") (defparameter *spu-no-code* 0 "and with nothing written there yet")
(defparameter *spu-no-run* 0 "jobs in which nothing ran")
;; where the time goes, in microseconds of the caller's
(defparameter *spu-us-find* 0 "looking for the program for a new code")
(defparameter *spu-us-write* 0 "writing programs")
(defparameter *spu-us-load* 0 "the SPU fetching them")
(defparameter *spu-us-put* 0 "the registers to their page")
(defparameter *spu-us-wait* 0 "from the job's word to its answer: the pages in, the run, both back")
(defparameter *spu-us-take* 0 "the page back to the registers")

(defmacro define-spu-prog-plan ()
  `(progn
     (declaim (type (simple-array s64 (,+most+)) *spu-prog-saved*)
              (type (simple-array u64 (,+most+)) *spu-prog-jobs* *spu-prog-insns*))
     (defparameter *spu-prog-saved* (make-array ,+most+ :element-type '(signed-byte 64) :initial-element 0)
       "per-program cumulative nanosecond balance (PPU cost - SPU cost) across real jobs")
     (defparameter *spu-prog-jobs* (make-array ,+most+ :element-type '(unsigned-byte 64) :initial-element 0)
       "per-program SPU job count")
     (defparameter *spu-prog-insns* (make-array ,+most+ :element-type '(unsigned-byte 64) :initial-element 0)
       "per-program real guest instructions executed on SPU")
     (define-run-variables *spu-prog-saved* *spu-prog-jobs* *spu-prog-insns*)))
(define-spu-prog-plan)

(define-run-variables *spu-plan-ready* *spu-plan-cross* *spu-regime* *spu-plan-warned* *spu-turn-ran*
  *spu-away* *spu-while* *spu-whiles* *spu-while-from* *spu-while-ran*
  *spu-jumped* *spu-inside* *spu-own-kept* *spu-own-others* *spu-check* *spu-until* *spu-ready* *spu-seq* *spu-loaded* *spu-now* *spu-count* *spu-bad*
  *spu-stop* *spu-runs* *spu-ran* *spu-loads* *spu-checked* *spu-finds* *spu-short* *spu-no-code* *spu-dropped* *spu-pieces* *spu-no-run*
  *spu-us-find* *spu-us-write* *spu-us-load* *spu-us-put* *spu-us-wait* *spu-us-take*)

(defmacro spu-timed (sum &body body)
  "BODY, its microseconds added to SUM"
  `(let ((us-before (run:host-real-usec)))
     (declare (type u64 us-before))
     ,@body
     (setq ,sum (+ ,sum (- (run:host-real-usec) us-before)))))

(eval-when (:compile-toplevel :load-toplevel :execute) (defun code-flag () "the variable that is 1 when the unit's code may have changed, nil: it has none" (second (member :new (unit-get (the-unit) :code)))))
(defmacro code-new-p () "may the code have changed? Without a variable for it, it is looked at before each run" (if (code-flag) `(= ,(code-flag) 1) t))
(defmacro code-new-is (v) (when (code-flag) `(setq ,(code-flag) ,v)))

;;; ---- a job ---------------------------------------------------------------------------------------------------

(defun spu-gone (torn)
  "the SPU's thread has ended with a job: from here on nobody asks for it. TORN 1: nobody can say what the unit's memory is"
  (declare (type u8 torn))
  (setf (runner) 0)
  (when (= torn 1) (its :lost))
  nil)

(defun spu-lost (word)
  "no answer to the job WORD in time. The caller's processor runs the unit from here on, but only once the SPU's thread is gone:
   one that LV2 had only held back would write its job's end over what was done by then -> 1: the job was done after all;
   0: it had written nothing, and the unit is where the last job left it. Where neither is sure the run ends (SPU-GONE)"
  (declare (type u32 word))
  (let ((gone (os.lv2::spu-thread-end (what) (+ +line+ +spu-args+))))
    (declare (type u8 gone))
    (setq *spu-ready* 0)
    (tell 0 "the SPU gave no answer to job " (udec *spu-seq*) ", " (hex word 8) ", in two seconds")
    (when (= gone 0) (tell 0 "and LV2 did not end its thread"))
    (cond ((and (= gone 1) (= (mem-read 32 (+ +line+ (glue-n "JOBS-MARK"))) word))
           (tell 0 "the job was done all the same: the PPU runs the ~A from its end on")
           (spu-gone 0)
           1)
          ((and (= gone 1) (/= (mem-read 32 (+ +line+ +spu-begun+)) word))
           (tell 0 "the job had written nothing: the PPU runs the ~A from its start on")
           (spu-gone 0)
           0)
          (t (tell 0 "the job may have written a part of the ~A's memory: the run ends")
             (spu-gone 1)
             0))))

(defun spu-job (word a b c)
  "the job WORD (SPU-GIVE) with its three words -> 1 when it was done, 0 when the SPU is lost (SPU-LOST)"
  (declare (type u32 word a b c))
  (when (= *spu-ready* 0) (return-from spu-job 0))         ; lost with the job before this one
  (let ((end (+ (run:host-real-usec) 2000000)))
    (declare (type u64 end))
    (mem-write 32 (+ +line+ 4) a) (mem-write 32 (+ +line+ 8) b) (mem-write 32 (+ +line+ 12) c)
    (os.lv2::host-lv2-sync)
    (mem-write 32 +line+ word)
    (loop until (= (mem-read 32 (+ +line+ (glue-n "JOBS-MARK"))) word)
          do (when (> (run:host-real-usec) end) (return-from spu-job (spu-lost word))))
    (os.lv2::host-lv2-sync)
    1))

(defun spu-next () "the next job's number, never 0" (setq *spu-seq* (+ (logand *spu-seq* #x1FFFFFFF) 1)))
(defmacro spu-give (kind &optional (a 0) (b 0) (c 0))
  "a job of KIND: COPY, B bytes from A to the SPU's local store at C; RUN; END -> 1, or 0 when there was no answer"
  `(spu-job (glue "JOBS-WORD" (spu-next) ,kind) ,a ,b ,c))

(defun spu-run (max)
  "one run of at most MAX instructions of the program that the SPU has, from the unit's state in its page and back to there
   -> how many ran, and why it stopped (genspu.lisp's +SPU-STOP-...+), 0: the SPU is lost"
  (declare (type u32 max))
  (let ((line (+ +state+ (- (spu-n "SPU-LINE") (spu-n "SPU-STATE")))) (k 0))
    (declare (type u32 line k))
    (mem-write 32 line max)
    (spu-timed *spu-us-wait* (setq k (spu-give run)))
    (when (= k 0) (return-from spu-run (values 0 0)))
    (setq k (mem-read 32 (+ line 8)))
    (setq *spu-runs* (+ *spu-runs* 1) *spu-ran* (+ *spu-ran* k))
    (when (= k 0) (setq *spu-no-run* (+ *spu-no-run* 1)))
    (values k (mem-read 32 (+ line 4)))))

(defun spu-job-over (pc k why)
  "a run of K instructions has left the unit at PC for the reason WHY"
  (declare (type u32 pc k why))
  ;; the next instruction is the caller's: by what it is, or as its block has more than may run. Where there is no code the unit
  ;; has jumped there. A guarded block-ender that trips its guard on its very first instruction (k = 0, why = CALLER) also hands off to the caller.
  (cond ((= why (spu-n "SPU-STOP-CALLER")) (setq *spu-stop* pc))
        ((and (> k 0) (= why (spu-n "SPU-STOP-NO-CODE"))) (setq *spu-jumped* 1))
        ((> k 0) (setq *spu-stop* pc)))
  (cond ((= why (spu-n "SPU-STOP-LEFT")) (setq *spu-short* (+ *spu-short* 1)))
        ((= why (spu-n "SPU-STOP-NO-CODE")) (setq *spu-no-code* (+ *spu-no-code* 1))))
  nil)

(define-its "~A-UNIT-OPEN" (check)
  "the thread that takes the unit's jobs, up to field CHECK with a comparison -> 1, or 0 when LV2 gives none, which is said"
  (declare (type u32 check))
  (setq *spu-away* 0 *spu-turn-ran* 0 *spu-until* check *spu-check* (if (> check 0) 1 0) *spu-count* 0 *spu-now* 0 *spu-loaded* 0
        *spu-while* +spu-cooldown-min+ *spu-while-from* 0)
  (dotimes (i 128) (mem-write 32 (+ +line+ (* 4 i)) 0))
  (cond ((/= (os.lv2::spu-thread-start (what) (+ +line+ +spu-args+) +jobs+ (glue "JOBS-CODE" +jobs+) (glue-n "JOBS-AT")
                                       (os.lv2::spu-addr +memory+ +memory-bytes+) (os.lv2::spu-addr +state+ 4096)
                                       (os.lv2::spu-addr +line+ (+ +spu-begun+ +spu-cache-line+)))
             0)
         (tell 0 "LV2 gives it no SPU: the PPU runs it")
         0)
        (t
         (setq *spu-ready* 1)
         ;; the shuffle tables of every program, once
         (let ((bytes (glue "TABLES" +tables+)))
           (declare (type u32 bytes))
           (spu-give copy (os.lv2::spu-addr +tables+ bytes) (logand (+ bytes 15) #xFFFFFFF0) (glue-n "TABLES")))
         (when (= *spu-ready* 1)
           (spu-plan-init)
           (if (< *spu-plan-cross* #xFFFFFFFF)
               (progn
                 (spu-regime-set os.lv2.cellplan:+cell-dom-spu+)
                 (when (= *spu-check* 1)
                   (tell 1 "up to field " (udec *spu-until*) " the PPU runs each job again, and its result stands"))
                 (setf (runner) 1)
                 (code-new-is 1))
               (progn
                 (spu-regime-set os.lv2.cellplan:+cell-dom-ppu+)
                 (setf (runner) 0))))
         *spu-ready*)))

;;; ---- static k*(n+c) planner and runtime validation -----------------------------------------------------------

(defun write-us-2 (ns)
  "write NS nanoseconds as X.YY microseconds (rounded to 0.01 us)"
  (declare (type u64 ns))
  (let* ((h (floor (+ ns 5) 10))
         (whole (floor h 100))
         (frac (mod h 100)))
    (declare (type u64 h whole frac))
    (host-write-udec whole)
    (host-write-string (if (< frac 10) ".0" "."))
    (host-write-udec frac))
  nil)

(defun write-us-1 (ns)
  "write NS nanoseconds as X.Y microseconds (rounded to 0.1 us)"
  (declare (type u64 ns))
  (let* ((t10 (floor (+ ns 50) 100))
         (whole (floor t10 10))
         (frac (mod t10 10)))
    (declare (type u64 t10 whole frac))
    (host-write-udec whole)
    (host-write-string ".")
    (host-write-udec frac))
  nil)

(defun spu-plan-init ()
  "initialize *SPU-PLAN-TABLE* from OS.LV2.CELLPLAN and derive the static crossover *SPU-PLAN-CROSS*
   via CORE:PP-RT-ENVELOPE"
  (os.lv2.cellplan:cell-init-rt-table *spu-plan-table*)
  (pp-rt-set-domain-avail *spu-plan-table* os.lv2.cellplan:+cell-dom-rsx+ 0)
  (setf (aref (pprt-dom-launch *spu-plan-table*) os.lv2.cellplan:+cell-dom-ppu+) +spu-ppu-launch-ns+
        (aref (pprt-dom-launch *spu-plan-table*) os.lv2.cellplan:+cell-dom-spu+) +spu-spu-launch-ns+)
  (pp-rt-set-op-cost *spu-plan-table* os.lv2.cellplan:+cell-dom-ppu+ os.lv2.cellplan:+cell-op-dispatch+ +spu-k-ppu-ns+ 0)
  (pp-rt-set-op-cost *spu-plan-table* os.lv2.cellplan:+cell-dom-spu+ os.lv2.cellplan:+cell-op-dispatch+ +spu-k-spu-ns+ 0)
  (let* ((env-bytes (* (the u64 2048) (ash (+ +spu-job-bytes+ 1023) -10)))
         (nsegs (pp-rt-envelope *spu-plan-table* os.lv2.cellplan:+cell-op-dispatch+ +spu-plan-horizon+
                                env-bytes 0 0 os.lv2.cellplan:+cell-mem-xdr+ os.lv2.cellplan:+cell-mem-xdr+
                                *spu-plan-env*))
         (cross #xFFFFFFFF))
    (declare (type u64 env-bytes) (type u32 nsegs cross))
    (dotimes (s nsegs)
      (when (and (= cross #xFFFFFFFF) (= (aref (ppe-dom *spu-plan-env*) s) os.lv2.cellplan:+cell-dom-spu+))
        (setq cross (wrap 32 (aref (ppe-from *spu-plan-env*) s)))))
    (setq *spu-plan-cross* cross
          *spu-plan-ready* 1
          *spu-regime* #xFFFFFFFF
          *spu-plan-warned* 0))
  (dotimes (i +most+)
    (setf (aref *spu-prog-saved* i) +spu-balance-cap-ns+
          (aref *spu-prog-jobs* i) 0
          (aref *spu-prog-insns* i) 0))
  *spu-plan-cross*)

(defun spu-plan-pick (n)
  "query OS.LV2.CELLPLAN:CELL-RT-PICK-DOMAIN for a job of N real guest instructions -> domain index"
  (declare (type u64 n))
  (when (= *spu-plan-ready* 0) (spu-plan-init))
  (os.lv2.cellplan:cell-rt-pick-domain *spu-plan-table* os.lv2.cellplan:+cell-op-dispatch+
                                       n +spu-job-bytes+ os.lv2.cellplan:+cell-mem-xdr+ os.lv2.cellplan:+cell-mem-xdr+))

(defun spu-plan-ppu-cost (n)
  "static PPU cost in ns for N real guest instructions"
  (declare (type u64 n))
  (when (= *spu-plan-ready* 0) (spu-plan-init))
  (os.lv2.cellplan:cell-rt-domain-cost *spu-plan-table* os.lv2.cellplan:+cell-dom-ppu+
                                       os.lv2.cellplan:+cell-op-dispatch+ n +spu-job-bytes+
                                       os.lv2.cellplan:+cell-mem-xdr+ os.lv2.cellplan:+cell-mem-xdr+))

(defun spu-plan-spu-cost (n)
  "static SPU cost in ns for N real guest instructions"
  (declare (type u64 n))
  (when (= *spu-plan-ready* 0) (spu-plan-init))
  (os.lv2.cellplan:cell-rt-domain-cost *spu-plan-table* os.lv2.cellplan:+cell-dom-spu+
                                       os.lv2.cellplan:+cell-op-dispatch+ n +spu-job-bytes+
                                       os.lv2.cellplan:+cell-mem-xdr+ os.lv2.cellplan:+cell-mem-xdr+))

(defun spu-say-choice (dom)
  "log the unit's chosen domain and derived static k*(n+c) prices once at startup and on regime switches"
  (declare (type u32 dom))
  (when (>= *fmt-verbose* 1)
    (host-write-string (unit-prefix))
    (host-write-string (os.lv2.cellplan:cell-rt-domain-name dom))
    (host-write-string " (ppu ")
    (write-us-2 +spu-k-ppu-ns+)
    (host-write-string " us, spu ")
    (write-us-2 +spu-k-spu-ns+)
    (host-write-string " us an instruction, a job ")
    (write-us-1 +spu-job-fixed-ns+)
    (host-write-string " us)")
    (host-newline))
  nil)

(defun spu-regime-set (dom)
  "record active execution domain DOM and log whenever the regime changes"
  (declare (type u32 dom))
  (when (/= dom *spu-regime*)
    (setq *spu-regime* dom)
    (spu-say-choice dom))
  nil)

(defun spu-plan-validate ()
  "check measured SPU job latency against the static k*(n+c) prediction; log a note once on >2x divergence
   without silently disabling the SPU"
  (when (and (= *spu-plan-warned* 0) (> *spu-runs* 0))
    (let* ((meas-us (+ *spu-us-put* *spu-us-wait* *spu-us-take*))
           (meas-ns (floor (* meas-us 1000) *spu-runs*))
           (avg-n (floor *spu-ran* *spu-runs*))
           (pred-ns (spu-plan-spu-cost avg-n)))
      (declare (type u64 meas-us meas-ns avg-n pred-ns))
      (when (and (> meas-ns 0) (< pred-ns #xFFFFFFFFFFFFFFFF)
                 (or (> meas-ns (* 2 pred-ns)) (< (* 2 meas-ns) pred-ns)))
        (setq *spu-plan-warned* 1)
        (when (>= *fmt-verbose* 1)
          (host-write-string (unit-prefix))
          (host-write-string "static plan check: measured job ")
          (write-us-1 meas-ns)
          (host-write-string " us differs from static ")
          (write-us-1 pred-ns)
          (host-write-string " us (avg ")
          (host-write-udec avg-n)
          (host-write-string " insns/job)")
          (host-newline)))))
  nil)

(defun spu-plan-account (delta-ns)
  "apply DELTA-NS (PPU cost - SPU cost, in ns) to the active program's balance; when negative, switch
   to PPU for a derived cooldown (*NAME-RUNNER* 2) and log the regime switch"
  (declare (type s64 delta-ns))
  (when (and (= (runner) 1) (> *spu-now* 0) (<= *spu-now* +most+))
    (let* ((idx (- *spu-now* 1))
           (v (+ (aref *spu-prog-saved* idx) delta-ns)))
      (declare (type u32 idx) (type s64 v))
      (if (< v 0)
          (let ((turn *spu-while*) (now (its :ran)))
            (declare (type u32 turn) (type u64 now))
            (setq *spu-while-from* now
                  *spu-whiles* (+ *spu-whiles* 1)
                  *spu-while* (min +spu-cooldown-max+ (* 2 turn))
                  *spu-stop* #xFFFFFFFF
                  *spu-jumped* 0)
            (setf (aref *spu-prog-saved* idx) +spu-balance-probe-ns+
                  (runner) 2
                  (its-own "*~A-HOST-UNTIL*") (+ now turn))
            (spu-regime-set os.lv2.cellplan:+cell-dom-ppu+))
          (progn
            (setf (aref *spu-prog-saved* idx) (min v +spu-balance-cap-ns+))
            (when (>= v (ash +spu-balance-cap-ns+ -1))
              (setq *spu-while* +spu-cooldown-min+))))))
  nil)

(defun spu-while-over ()
  "a while of the caller's processor has ended, if there was one: what it ran by itself is counted, unless a reset began the
   unit's count anew in it"
  (let ((now (its :ran)))
    (declare (type u64 now))
    (when (> *spu-while-from* 0)
      (when (> now *spu-while-from*) (setq *spu-while-ran* (+ *spu-while-ran* (- now *spu-while-from*))))
      (setq *spu-while-from* 0)))
  nil)

;;; ---- the unit's state and its page ---------------------------------------------------------------------------
;;; By SPU-UNIT-SLOTS (spuunit.lisp). KEPT T: the slots that stay on the page; nil: those that go with every job.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun slots (kept) (remove-if-not (lambda (s) (eq (eq (fifth s) :kept) kept)) (written "*SPU-UNIT-SLOTS*")))
  (defun of-slot (slot cpu page do)
    "DO called with an element of SLOT in CPU, its address in PAGE and its bytes, for each one"
    (destructuring-bind (accessor at bytes n kind) slot
      (declare (ignore kind))
      (if n
          `(dotimes (i ,n) ,(funcall do `(aref (,accessor ,cpu) i) `(+ ,page ,at (* ,bytes i)) bytes))
          (funcall do (list accessor cpu) `(+ ,page ,at) bytes)))))

(defmacro state-put (cpu page kept)
  `(progn ,@(loop for s in (slots kept)
                  collect (of-slot s cpu page
                                   (lambda (place at bytes)
                                     (if (= bytes 16)
                                         `(let ((v ,place))
                                            (declare (type (unsigned-byte 128) v))
                                            (mem-write 64 ,at (ldb (byte 64 64) v)) (mem-write 64 (+ ,at 8) (ldb (byte 64 0) v)))
                                         `(mem-write ,(* 8 bytes) ,at ,place)))))
          nil))

(defmacro state-take (cpu page kept)
  `(progn ,@(loop for s in (slots kept)
                  collect (of-slot s cpu page
                                   (lambda (place at bytes)
                                     `(setf ,place ,(if (= bytes 16)
                                                        `(logior (ash (the (unsigned-byte 128) (mem-read 64 ,at)) 64) (mem-read 64 (+ ,at 8)))
                                                        `(mem-read ,(* 8 bytes) ,at))))))
          nil))

(defmacro define-state-differs ()
  `(defun state-differs (a b)
     "the offset of the first slot in which the states at A and B differ, or FFFFFFFFh; :NEXT is nobody's between two steps"
     (declare (type u32 a b))
     ,@(loop for (nil at bytes n kind) in (written "*SPU-UNIT-SLOTS*") for w = (min 8 bytes)
             unless (eq kind :next)
               collect `(dotimes (i ,(* (or n 1) (floor bytes w)))
                          (let ((off (+ ,at (* ,w i))))
                            (declare (type u32 off))
                            (when (/= (mem-read ,(* 8 w) (+ a off)) (mem-read ,(* 8 w) (+ b off))) (return-from state-differs off)))))
     #xFFFFFFFF))
(define-state-differs)

;;; the words of the devices' registers behind it (UNIT-WORDS and UNIT-REGISTER-OPS), by the functions that the unit's instructions have for them
(defmacro register-at (n) `(mem-read 32 (+ +state+ (glue-n "REGISTERS") ,(* 4 n))))
(defmacro registers-put ()
  (destructuring-bind (&optional ((read . words)) &rest writes) (written "*SPU-UNIT-REGISTERS*")
    (declare (ignore writes))
    (let ((latches (getf (written "*SPU-UNIT-REG-OPS*") :latch)))
      `(progn ,@(loop for (n) in words collect `(mem-write 32 (+ +state+ (glue-n "REGISTERS") ,(* 4 n)) (,read ,n)))
              ,@(loop for (n place) in latches collect `(mem-write 32 (+ +state+ (glue-n "REGISTERS") ,(* 4 n)) ,place))))))
(defmacro registers-take ()
  (destructuring-bind (&optional reads ((write . words))) (written "*SPU-UNIT-REGISTERS*")
    (declare (ignore reads))
    (let* ((ops (written "*SPU-UNIT-REG-OPS*"))
           (direct nil))
      (dolist (l (getf ops :latch)) (pushnew (list (first l) (second l)) direct :key #'first))
      (dolist (c (getf ops :cond-store))
        (pushnew (list (first c) (second c)) direct :key #'first)
        (pushnew (list (fourth c) (fifth c)) direct :key #'first))
      (dolist (g (getf ops :guarded-cs)) (pushnew (list (first g) (second g)) direct :key #'first))
      `(progn ,@(loop for (n) in words collect `(,write ,n (register-at ,n)))
              ,@(loop for (n place) in (nreverse direct) collect `(setf ,place (register-at ,n)))))))
(defmacro registers-differ-p ()
  (destructuring-bind (&optional ((read . reads)) ((write . words))) (written "*SPU-UNIT-REGISTERS*")
    (declare (ignore reads write))
    (let* ((ops (written "*SPU-UNIT-REG-OPS*"))
           (direct nil))
      (dolist (l (getf ops :latch)) (pushnew (list (first l) (second l)) direct :key #'first))
      (dolist (c (getf ops :cond-store))
        (pushnew (list (first c) (second c)) direct :key #'first)
        (pushnew (list (fourth c) (fifth c)) direct :key #'first))
      (dolist (g (getf ops :guarded-cs)) (pushnew (list (first g) (second g)) direct :key #'first))
      `(or ,@(loop for (n mask) in words collect `(/= (logand (register-at ,n) ,mask) (,read ,n)))
           ,@(loop for (n place) in (nreverse direct) collect `(/= (register-at ,n) ,place))
           nil))))

;;; ---- the comparison ------------------------------------------------------------------------------------------

(defun spu-check-end ()
  "the comparison may be over"
  (when (and (= *spu-check* 1) (>= (run:machine-frames) *spu-until*))
    (setq *spu-check* 0)
    (tell 1 "field " (udec (run:machine-frames)) ", compared " (udec *spu-checked*) " instructions in " (udec *spu-runs*) " jobs, jobs that differ " (udec *spu-bad*)
          ": from here on the PPU does not run them again"))
  nil)

(defun spu-keep (from to n)
  "N bytes, a multiple of 8, from FROM to TO"
  (declare (type u32 from to n))
  (dotimes (i (ash n -3)) (mem-write 64 (+ to (* 8 i)) (mem-read 64 (+ from (* 8 i)))))
  nil)

(defun spu-differs (a b n)
  "where the N bytes at A and at B begin to differ, a multiple of 8, or FFFFFFFFh"
  (declare (type u32 a b n))
  (dotimes (i (ash n -3) #xFFFFFFFF)
    (when (/= (mem-read 64 (+ a (* 8 i))) (mem-read 64 (+ b (* 8 i)))) (return (* 8 i)))))

(defun spu-judge (pc k state memory others)
  "the job from PC on, K instructions, beside the machine's own steps: STATE and MEMORY as STATE-DIFFERS and SPU-DIFFERS have it, OTHERS 1 when a
   register of a device's differs. The first four that differ are said"
  (declare (type u32 pc k state memory others))
  (setq *spu-checked* (+ *spu-checked* k))
  (when (or (/= state #xFFFFFFFF) (/= memory #xFFFFFFFF) (/= others 0))
    (when (< *spu-bad* 4)
      (tell 0 "job " (udec *spu-runs*) " DIFFERS: from pc " (hex pc 3) " after " (udec k) " instructions, state at " (hex state 8)
            ", memory at " (hex memory 8) " (FFFFFFFF: the same)"))
    (setq *spu-bad* (+ *spu-bad* 1)))
  nil)

;;; ---- the programs --------------------------------------------------------------------------------------------

(defmacro code-index (pc) "the word of the unit's code at PC, by its number" `(ash (logand ,pc (glue-n "CODE-MASK")) -2))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +code-words+ (written "+SPU-UNIT-CODE-WORDS+") "the words of the unit's code"))

(defmacro define-spu-own ()
  `(progn
     (declaim (type (simple-array u64 (,+code-words+)) *spu-own*))
     (defparameter *spu-own* (make-array ,+code-words+ :element-type '(unsigned-byte 64) :initial-element 0)
       "for each word of the code, it and the next (a branch's slot) when nothing could be written for them: the caller's as long as they stand there")
     (define-run-variables *spu-own*)))
(define-spu-own)
(defmacro two-words (pc) `(logior (ash (the u64 (glue "WORD" ,pc)) 32) (glue "WORD" (+ ,pc 4))))

(defun program-at (k) (declare (type u32 k)) (wrap 32 (+ +programs+ (* +room+ (- k 1)))))

(defun too-long-p (pc max)
  "has the block at PC, where there is code, more than MAX instructions? Its other words are inside it; one of the caller's behind
   it counts too"
  (declare (type u32 pc max))
  (and (< max (glue-n "MOST"))
       (dotimes (k max t)
         (unless (glue "INSIDE-P" (program-at *spu-now*) (+ pc (* 4 k) 4)) (return nil)))))

(defun say-nearest ()
  "for a content that no program holds for: the one that differs in the fewest of its words, and where"
  (let ((best 0) (least (+ +code-words+ 1)) (made 0) (a #xFFFFFFFF) (z 0))
    (declare (type u32 best least made a z))
    (dotimes (k *spu-count*)
      (let ((p (program-at (+ k 1))) (n 0) (m 0) (lo #xFFFFFFFF) (hi 0))
        (declare (type u32 p n m lo hi))
        (dotimes (i +code-words+)
          (when (logbitp (logand i 31) (mem-read 32 (+ p (glue-n "MADE-OF") (* 4 (ash i -5)))))
            (setq m (+ m 1))
            (when (/= (mem-read 32 (+ p (glue-n "WORDS") (* 4 i))) (glue "WORD" (* 4 i)))
              (setq n (+ n 1) hi (* 4 i))
              (when (= lo #xFFFFFFFF) (setq lo (* 4 i))))))
        (when (< n least) (setq best (+ k 1) least n made m a lo z hi))))
    (when (/= best 0)
      (tell 1 "a new program " (udec (+ *spu-count* 1)) ": number " (udec best) " differs least, in " (udec least) " of its " (udec made) " words, from "
            (hex a 3) " to " (hex z 3))))
  nil)

(defun find-program ()
  "*SPU-NOW* is the program for the unit's code, a new one when none of its words' programs holds"
  (setq *spu-finds* (+ *spu-finds* 1))
  ;; of those that hold the one with the most instructions: one with few holds for nearly every content, and would grow by the
  ;; words of another than it was made for
  (let ((best 0) (most 0))
    (declare (type u32 best most))
    (dotimes (i *spu-count*)
      (let ((n (+ (head (program-at (+ i 1)) "INSNS") 1)))
        (declare (type u32 n))
        (when (and (> n most) (glue "HOLDS-P" (program-at (+ i 1)))) (setq best (+ i 1) most n))))
    (when (/= best 0)
      (setq *spu-now* best)
      ;; the writer's functions are for the one asked last
      (when (glue "HOLDS-P" (program-at best)) (return-from find-program nil))))
  (say-nearest)
  (when (= *spu-count* +most+) (setq *spu-count* 0 *spu-loaded* 0 *spu-dropped* (+ *spu-dropped* 1)))
  (setq *spu-count* (+ *spu-count* 1) *spu-now* *spu-count*)
  (let ((idx (- *spu-now* 1)))
    (declare (type u32 idx))
    (setf (aref *spu-prog-saved* idx) +spu-balance-cap-ns+
          (aref *spu-prog-jobs* idx) 0
          (aref *spu-prog-insns* idx) 0))
  (when (= *spu-loaded* *spu-now*) (setq *spu-loaded* 0))
  (when (= (glue "PROGRAM" (program-at *spu-now*) +room+) 0)
    (tell 0 "no room for a program of the SPU's in " (udec +room+) " bytes"))
  nil)

(defun spu-find () "the unit's code has changed" (spu-timed *spu-us-find* (find-program)) nil)

(defun load-program (from to)
  "the program's image from local store FROM up to TO to the SPU -> 1 when it has it"
  (declare (type u32 from to))
  (let* ((a (logand from #x3FFF0)) (n (- (logand (+ to 15) #xFFFFFFF0) a)))
    (declare (type u32 a n))
    (spu-give copy (os.lv2::spu-addr (+ (program-at *spu-now*) (glue-n "HEAD") (- a (spu-n "SPU-PROGRAM"))) n) n a)))

(defun spu-stopped-p (pc)
  "is the instruction at PC the one before which the last job stopped as the caller's? It is asked once"
  (declare (type u32 pc))
  (let ((stop *spu-stop*))
    (declare (type u32 stop))
    (setq *spu-stop* #xFFFFFFFF)
    (= stop pc)))

(defun spu-has-p (pc max)
  "has the SPU a block for the unit at PC with no more than MAX instructions? What is still to be written or fetched is, first"
  (declare (type u32 pc max))
  (let ((ok 1))
    (declare (type u8 ok))
    ;; a block runs whole or not at all. Where a turn ended in one the caller's processor goes on to its end: a piece from there
    ;; would be the rest of the block once more, for each place where a turn ends
    (when (and (= *spu-jumped* 0) (glue "INSIDE-P" (program-at *spu-now*) pc))
      (setq *spu-inside* (+ *spu-inside* 1))
      (return-from spu-has-p nil))
    (setq *spu-jumped* 0)
    (when (= (glue "CODE" pc) 0)
      (when (= (aref *spu-own* (code-index pc)) (two-words pc)) (return-from spu-has-p nil))
      (let ((from 0) (to 0))
        (declare (type u32 from to))
        (spu-timed *spu-us-write* (multiple-value-setq (from to) (glue "PIECE" (program-at *spu-now*) pc)))
        ;; no room, or the instruction is the caller's
        (when (= to 0) (setf (aref *spu-own* (code-index pc)) (two-words pc)) (return-from spu-has-p nil))
        (setq *spu-pieces* (+ *spu-pieces* 1))
        (when (= *spu-loaded* *spu-now*)
          (spu-timed *spu-us-load* (when (or (= (load-program from to) 0) (= (load-program (spu-n "SPU-PROGRAM") (glue-n "ENTRY")) 0)) (setq ok 0))))
        (when (= (glue "CODE" pc) 0)
          (setf (aref *spu-own* (code-index pc)) (two-words pc))
          (return-from spu-has-p nil))))
    (when (too-long-p pc max) (return-from spu-has-p nil))
    (when (and (= ok 1) (/= *spu-loaded* *spu-now*))
      (spu-timed *spu-us-load* (setq ok (wrap 8 (load-program (spu-n "SPU-PROGRAM") (head (program-at *spu-now*) "USED")))))
      (setq *spu-loaded* *spu-now* *spu-loads* (+ *spu-loads* 1)))
    (and (= ok 1) (= *spu-ready* 1))))

;;; ---- the unit's runs ------------------------------------------------------------------------------------------

(defun spu-take-kept ()
  "bring kept registers home from the SPU state page without ending the current turn"
  (when (= *spu-away* 1)
    (setq *spu-away* 0)
    (spu-timed *spu-us-take* (on-cpu cpu (state-take cpu +state+ t))))
  nil)

(defmacro home () `(,(unit-symbol (the-unit) "~A-UNIT-HOME")))
(define-its "~A-UNIT-HOME" ()
  "the registers that stay with the SPU, from the page of the last job, where anything but an SPU looks for them"
  (spu-take-kept)
  (setq *spu-turn-ran* 0)
  nil)

(defmacro own-step (cpu) "one instruction by the machine itself" `(,(unit-get (the-unit) :step) ,cpu))

(defun run-job (max)
  "one run of at most MAX instructions of the program that the SPU has -> how many ran"
  (declare (type u32 max))
  (on-cpu cpu
    (let ((pc (control :pc cpu)) (k 0) (why 0))
      (declare (type u32 pc k why))
      (spu-timed *spu-us-put*
        ;; those that go with every job may have changed since the last one: the PPU ran the instruction at which it stopped. The others
        ;; have not, unless they were brought home for one that names them
        (state-put cpu +state+ nil)
        (when (= *spu-away* 0) (state-put cpu +state+ t))
        (registers-put))
      (when (= *spu-check* 1) (spu-keep +memory+ +start+ +memory-bytes+))
      (multiple-value-setq (k why) (spu-run max))
      (when (= why 0) (return-from run-job 0))
      (if (= *spu-check* 0)
          (spu-timed *spu-us-take*
            (state-take cpu +state+ nil)
            (setq *spu-away* 1)
            (registers-take))
          (let ((at #xFFFFFFFF) (m #xFFFFFFFF))
            (declare (type u32 at m))
            (spu-keep +memory+ +theirs+ +memory-bytes+)     ; the memory as the SPU left it, and as it was before the job
            (spu-keep +start+ +memory+ +memory-bytes+)
            (dotimes (i k) (own-step cpu))
            (state-put cpu +again+ nil)
            (state-put cpu +again+ t)
            (setq at (state-differs +state+ +again+) m (spu-differs +theirs+ +memory+ +memory-bytes+))
            (spu-judge pc k at m (if (registers-differ-p) 1 0))
            ;; the page has what the PPU has: what stays there does as without the comparison, so that it judges that too
            (setq *spu-away* (if (and (= at #xFFFFFFFF) (= m #xFFFFFFFF)) 1 0))))
      (spu-job-over (control :pc cpu) k why)
      (setq *spu-turn-ran* 1)
      (when (and (> *spu-now* 0) (<= *spu-now* +most+))
        (let ((idx (- *spu-now* 1)))
          (declare (type u32 idx))
          (setf (aref *spu-prog-jobs* idx) (+ (aref *spu-prog-jobs* idx) 1)
                (aref *spu-prog-insns* idx) (+ (aref *spu-prog-insns* idx) k))))
      (when (and (= *spu-plan-warned* 0) (>= *spu-runs* +spu-validate-jobs+))
        (spu-plan-validate))
      ;; last, as a cooldown on the PPU begins with nothing of it set
      (let* ((ppu-c (spu-plan-ppu-cost k))
             (spu-c (spu-plan-spu-cost k))
             (delta (- (the s64 ppu-c) (the s64 spu-c))))
        (declare (type u64 ppu-c spu-c) (type s64 delta))
        (spu-plan-account delta))
      k)))

(defun run-steps (max)
  "at most MAX instructions on the SPU -> how many ran, wherever the registers are"
  (declare (type u32 max))
  (on-cpu cpu
    (let* ((pc (control :pc cpu)) (stopped (spu-stopped-p pc)))
      (declare (type u32 pc))
      (spu-check-end)
      ;; a branch's slot is a step, and so is the instruction before which the last job stopped as the PPU's
      (when (or (/= (in-slot cpu) 0) stopped) (return-from run-steps 0))
      (when (code-new-p) (code-new-is 0) (spu-find))
      (if (spu-has-p pc max) (run-job max) 0))))

(define-its "~A-UNIT-STEPS" (max)
  "at most MAX instructions of the unit's on the SPU -> how many ran; 0: the next is the PPU's"
  (declare (type u32 max))
  (spu-while-over)
  ;; Static k*(n+c) turn-budget gate: never dispatch a job whose turn cannot beat PPU
  (if (/= (spu-plan-pick max) os.lv2.cellplan:+cell-dom-spu+)
      (progn
        ;; A tail of < cross instructions right after an SPU job (*SPU-TURN-RAN* = 1) runs on PPU
        ;; without announcing a regime switch; a turn starting below crossover switches regime once.
        (when (and (= *spu-turn-ran* 0) (/= *spu-regime* os.lv2.cellplan:+cell-dom-ppu+))
          (setq *spu-whiles* (+ *spu-whiles* 1))
          (spu-regime-set os.lv2.cellplan:+cell-dom-ppu+))
        (setq *spu-while-ran* (+ *spu-while-ran* 1))
        (when (glue "KEPT-P" (glue "WORD" (on-cpu cpu (control :pc cpu)))) (spu-take-kept))
        0)
      (progn
        (spu-regime-set os.lv2.cellplan:+cell-dom-spu+)
        (let* ((inside *spu-inside*) (n (run-steps max)) (own (if (= inside *spu-inside*) 1 0)))
          (declare (type u32 n own) (type u64 inside))
          (when (= n 0)
            (spu-plan-account (- (the s64 +spu-k-ppu-ns+)))
            (cond ((glue "KEPT-P" (glue "WORD" (on-cpu cpu (control :pc cpu)))) (setq *spu-own-kept* (+ *spu-own-kept* own)) (spu-take-kept))
                  (t (setq *spu-own-others* (+ *spu-own-others* own)))))
          ;; the SPU answers no longer, or the PPU's while begins: from here on nobody asks for them
          (when (/= (runner) 1) (home))
          n))))

;;; ---- the end of the run --------------------------------------------------------------------------------------

(defun say-all ()
  "the thread ends, and what it did is said"
  (spu-plan-validate)
  (let ((pieces 0) (blocks 0) (insns 0) (loads 0) (stores 0) (full 0) (bytes 0))
    (declare (type u32 pieces blocks insns loads stores full bytes))
    (dotimes (i *spu-count*)
      (let* ((p (program-at (+ i 1))) (used (head p "USED")) (pc (head p "PIECES")) (in (head p "INSNS")) (out (head p "FULL")))
        (declare (type u32 p used pc in out))
        (tell 1 "program " (udec (+ i 1)) ": used to " (hex used 5) ", may use to " (hex (head p "ROOM") 5) ", pieces " (udec pc)
              ", instructions " (udec in) ", left out " (udec out))
        (setq bytes (+ bytes (- used (spu-n "SPU-PROGRAM"))) pieces (+ pieces pc) blocks (+ blocks (head p "BLOCKS"))
              insns (+ insns in) loads (+ loads (head p "LOADS")) stores (+ stores (head p "STORES")) full (+ full out))))
    (when (= *spu-ready* 1)
      (spu-give end)
      (setq *spu-ready* 0 os.lv2::*spu-group* 0))
    (tell 1 "an SPU ran " (udec *spu-ran*) " of " (udec (its :ran)) " instructions in " (udec *spu-runs*) " jobs; compared " (udec *spu-checked*)
          ", jobs that differ " (udec *spu-bad*))
    (tell 1 "jobs in which nothing ran " (udec *spu-no-run*) ", ended with too few left " (udec *spu-short*) ", with no code there " (udec *spu-no-code*)
          "; the PPU's instructions: on registers that stay there " (udec *spu-own-kept*) ", others " (udec *spu-own-others*)
          ", and in the middle of a block " (udec *spu-inside*))
    (tell 1 "where jobs did not pay the PPU ran it by itself " (udec *spu-whiles*) " times, " (udec *spu-while-ran*) " instructions")
    (tell 1 (udec *spu-count*) " programs, " (udec bytes) " bytes: pieces " (udec pieces) ", blocks " (udec blocks) ", instructions " (udec insns)
          ", state quadwords loaded " (udec loads) " and stored " (udec stores) ", blocks left out " (udec full) "; written in all " (udec *spu-pieces*)
          " pieces, all dropped " (udec *spu-dropped*) " times")
    (tell 1 "the PPU's time for it, us: find " (udec *spu-us-find*) " in " (udec *spu-finds*) ", write " (udec *spu-us-write*) ", load " (udec *spu-us-load*)
          " in " (udec *spu-loads*) ", put " (udec *spu-us-put*) ", wait " (udec *spu-us-wait*) ", take " (udec *spu-us-take*)))
  nil)

(define-its "~A-UNIT-CLOSE" ()
  "the end of the run"
  (when (/= *spu-seq* 0)                                    ; else there was no thread
    (home)
    (spu-while-over)
    (say-all)
    (setf (runner) 0))
  nil)
