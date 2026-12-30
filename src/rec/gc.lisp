;;;; gc.lisp - the GameCube's and the Wii's PowerPC recompiled: the machine's facts (guest.lisp, DEFINE-REC-MACHINE).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(defun gc-rec-step (cpu cpi)
  "step one interpreted instruction from the recompiler; bill to :step (no-op when already in :step)"
  (declare (type isa.ppc::ppu cpu) (type u32 cpi))
  (lib:with-time-bucket-void (:step)
    (if (= *rec-enabled* 0)
        (sys.gc::gc-interp-step cpu cpi)
        (sys.gc::gc-step-one cpu cpi)))
  nil)

;; MEM2 is data only for the recompiler. Code there is interpreted (REC-PHYS
;; admits only MEM1). Do not extend the code-line bitmap across the MMIO hole.
;; The write-gather pipe's window (REC-GC-PIPE) is appended to in a block only while the DBATs have it at its own
;; physical address; neither HID2[WPE] nor WPAR is read here, as the bus reads neither.
(defmacro gc-data-change (cpu grain)
  (let ((pipe (rec-gc-pipe)))
    `(let ((mapped 1) (wgp 0))
       (declare (type u8 mapped wgp) (ignorable mapped))
       ,@(when (= sys.gc::+gc-wii+ 1)
           `((loop for p of-type u32 from sys.gc::+mem2-base+
                   below (+ sys.gc::+mem2-base+ sys.gc::+mem2-size+) by ,grain
                   do (unless (and ,@(loop for v in (getf (rec-code-watch-of :sys.gc "gc-data-change") :views)
                                           collect `(= (isa.ppc:ppc-translate ,cpu (logior ,v p) 0) p)))
                        (setq mapped 0)
                        (return)))))
       ,@(when pipe
           (let ((ea (first pipe)))
             `((setq wgp (if (= (isa.ppc:ppc-translate ,cpu ,ea 0)
                                ,(- ea (car (last (getf (rec-code-watch-of :sys.gc "gc-data-change") :views)))))
                             1 0)))))
       ;; A remap must retire direct accesses, but leaves MEM1 eligible.
       (when (or ,@(when (= sys.gc::+gc-wii+ 1) '((/= mapped *rec-gc-mem2*)))
                 ,@(when pipe '((/= wgp *rec-gc-wgp*))))
         (rec-reset)
         (rec-link-forget)
         ,@(when (= sys.gc::+gc-wii+ 1) '((setq *rec-gc-mem2* mapped)))
         ,@(when pipe '((setq *rec-gc-wgp* wgp)))))))

(if-guest-profile
  (progn
    (define-rec-machine :sys.gc isa.ppc::ppu
      :step ppu-step :steps rec-gc-steps :insns sys.gc::*insns* :entries :guest
      :clock (:one gc-rec-step :each cpi :now sys.gc::*now* :next-event sys.gc::*next-event*
              :limit sys.gc::*insn-limit* :wait-turns sys.gc::gc-wait-try :links (not (rec-i386-p)))
      :takes sys.gc::cpu-exception
      :pending ((/= sys.gc::*gc-stop* 0) (sys.gc::interrupt-due-p cpu))
      ;; the BATs: 128 KiB is their smallest block. Native accesses use both RAM views (ppc.lisp)
      :translate (:by isa.ppc:ppc-translate :reads isa.ppc::bat-reads :grain #x20000 :data-change gc-data-change
                  :native (and (fboundp 'rec-emit-window-access) (not (rec-i386-p))))
      ;; what GX keeps on the GPU of a copy is written back before code is read there
      :touch (isa.gx:gx-touch sys.gc::*gx* p 4))
    (defun sys.gc::gc-steps (cpu cpi)
      (declare (type isa.ppc::ppu cpu) (type u32 cpi))
      (let ((r0 (rec-ran)))
        (declare (type u64 r0))
        (rec-gc-steps cpu cpi)
        (let ((r1 (rec-ran)))
          (declare (type u64 r1))
          (when (> r1 r0)
            (guest-prof-recompiled sys.gc:gekko (- r1 r0)))))
      nil))
  (define-rec-machine :sys.gc isa.ppc::ppu
    :step ppu-step :steps sys.gc::gc-steps :insns sys.gc::*insns* :entries :guest
    :clock (:one gc-rec-step :each cpi :now sys.gc::*now* :next-event sys.gc::*next-event*
            :limit sys.gc::*insn-limit* :wait-turns sys.gc::gc-wait-try :links (not (rec-i386-p)))
    :takes sys.gc::cpu-exception
    :pending ((/= sys.gc::*gc-stop* 0) (sys.gc::interrupt-due-p cpu))
    ;; the BATs: 128 KiB is their smallest block. Native accesses use both RAM views (ppc.lisp)
    :translate (:by isa.ppc:ppc-translate :reads isa.ppc::bat-reads :grain #x20000 :data-change gc-data-change
                :native (and (fboundp 'rec-emit-window-access) (not (rec-i386-p))))
    ;; what GX keeps on the GPU of a copy is written back before code is read there
    :touch (isa.gx:gx-touch sys.gc::*gx* p 4)))

(defun sys.gc::gc-run-bucket ()
  "the time bucket that GC-RUN bills CPU execution to: :cpu when JIT is active, :step under --interp"
  (if (= *rec-enabled* 0) lib:+tb-step+ lib:+tb-cpu+))

(rec-ppu-guest (rec-host-tilings 'isa.ppc::ppu))
