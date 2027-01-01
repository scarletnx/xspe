;;;; cpubenchvrppc.lisp - declarative VR4300 -> PPC64 CPU micro-benchmark, executing
;;;; emitted big-endian PPC64 blocks through isa.ppc:ppu-run for bit-exact parity,
;;;; static emitted_host_i/g, and exact dynamic PPC64 host_i/g on any host.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

;; Standalone single-block returns inside isa.ppc:ppu-run (no host-pointer link cells)
(defun rec-links-p () nil)

;; Satisfy isa.ppc's :hle hooks under vrbuild.lisp's :hle build model
(defun isa.ppc:hle-trap (cpu index)
  (declare (type isa.ppc::ppu cpu) (type u32 index) (ignore cpu index))
  nil)

(defun isa.ppc:lv2-syscall (cpu)
  (declare (type isa.ppc::ppu cpu) (ignore cpu))
  nil)

(defconstant +cbppc-code-base+ #x00900000)
(defconstant +cbppc-sp-base+   #x00B00000)
(defconstant +cbppc-ent-base+  #x00B80000)
(defconstant +cbppc-ctx-base+  #x00C00000)
(defconstant +cbppc-ret-pc+    #x00D00000)
(defconstant +cbppc-c-entry+   #x00D10100)

(declaim (type isa.ppc::ppu *cbppc-ppu*)
         (type u64 *cbppc-dyn-insns*))
(defvar *cbppc-ppu* (isa.ppc::make-ppu))
(defparameter *cbppc-dyn-insns* 0)

(defmacro cbppc-c-load (reg part)
  (let ((d (or (ppc-host-call :descriptor) nil)))
    (if d
        `(ppcw ld :rt ,reg :ra +ppc-ip1+ :ds ,(ash (getf d part) -2))
        `(ppcw mtspr :rs +ppc-ip1+ :spr +ppc-spr-ctr+))))

(defun vrppc-sync-to-ppc (cpu ctx)
  (declare (type isa.mips::mips cpu) (type u64 ctx))
  (dotimes (g 32)
    (mem-write 64 (+ ctx (slot-offset isa.mips::mips gpr) (* 8 g)) (aref (isa.mips::mips-gpr cpu) g)))
  (dotimes (f 32)
    (mem-write 64 (+ ctx (slot-offset isa.mips::mips fpd) (* 8 f)) (aref (isa.mips::mips-fpd cpu) f)))
  (dotimes (c 32)
    (mem-write 32 (+ ctx (slot-offset isa.mips::mips cop0) (* 4 c)) (aref (isa.mips::mips-cop0 cpu) c)))
  (mem-write 64 (+ ctx (slot-offset isa.mips::mips hi)) (isa.mips::mips-hi cpu))
  (mem-write 64 (+ ctx (slot-offset isa.mips::mips lo)) (isa.mips::mips-lo cpu))
  (mem-write 32 (+ ctx (slot-offset isa.mips::mips pc)) (isa.mips::mips-pc cpu))
  (mem-write 32 (+ ctx (slot-offset isa.mips::mips npc)) (isa.mips::mips-npc cpu))
  (mem-write 32 (+ ctx (slot-offset isa.mips::mips nnpc)) (isa.mips::mips-nnpc cpu))
  (mem-write 32 (+ ctx (slot-offset isa.mips::mips fcr31)) (isa.mips::mips-fcr31 cpu))
  (mem-write 8  (+ ctx (slot-offset isa.mips::mips bd)) (isa.mips::mips-bd cpu))
  (mem-write 8  (+ ctx (slot-offset isa.mips::mips jmp)) (isa.mips::mips-jmp cpu))
  (mem-write 8  (+ ctx (slot-offset isa.mips::mips exc)) (isa.mips::mips-exc cpu))
  nil)

(defun vrppc-sync-from-ppc (cpu ctx)
  (declare (type isa.mips::mips cpu) (type u64 ctx))
  (dotimes (g 32)
    (setf (aref (isa.mips::mips-gpr cpu) g) (mem-read 64 (+ ctx (slot-offset isa.mips::mips gpr) (* 8 g)))))
  (dotimes (f 32)
    (setf (aref (isa.mips::mips-fpd cpu) f) (mem-read 64 (+ ctx (slot-offset isa.mips::mips fpd) (* 8 f)))))
  (dotimes (c 32)
    (setf (aref (isa.mips::mips-cop0 cpu) c) (mem-read 32 (+ ctx (slot-offset isa.mips::mips cop0) (* 4 c)))))
  (setf (isa.mips::mips-hi cpu)    (mem-read 64 (+ ctx (slot-offset isa.mips::mips hi)))
        (isa.mips::mips-lo cpu)    (mem-read 64 (+ ctx (slot-offset isa.mips::mips lo)))
        (isa.mips::mips-pc cpu)    (mem-read 32 (+ ctx (slot-offset isa.mips::mips pc)))
        (isa.mips::mips-npc cpu)   (mem-read 32 (+ ctx (slot-offset isa.mips::mips npc)))
        (isa.mips::mips-nnpc cpu)  (mem-read 32 (+ ctx (slot-offset isa.mips::mips nnpc)))
        (isa.mips::mips-fcr31 cpu) (mem-read 32 (+ ctx (slot-offset isa.mips::mips fcr31)))
        (isa.mips::mips-bd cpu)    (mem-read 8  (+ ctx (slot-offset isa.mips::mips bd)))
        (isa.mips::mips-jmp cpu)   (mem-read 8  (+ ctx (slot-offset isa.mips::mips jmp)))
        (isa.mips::mips-exc cpu)   (mem-read 8  (+ ctx (slot-offset isa.mips::mips exc))))
  nil)

(defun vrppc-bind-entries (ctx-base)
  "Mirror *REC-ENTRY-TAB* into simulated big-endian PPC64 RAM and bind [CTX-BASE + *REC-ENTRIES-OFF*]."
  (declare (type u64 ctx-base))
  (rec-entries-init-all)
  (when (>= *rec-entries-off* 0)
    (dotimes (i 4096)
      (let ((v (aref *rec-entry-tab* i)))
        (declare (type u64 v))
        (when (/= v 0)
          (mem-write 64 (+ +cbppc-ent-base+ (* 8 i)) v))))
    (mem-write 64 (+ ctx-base (the u32 *rec-entries-off*)) +cbppc-ent-base+))
  nil)

(defun vrppc-exec-block (cpu entry)
  "Execute committed PPC64 block at (+ +cbppc-code-base+ ENTRY), returning guest insns run."
  (declare (type isa.mips::mips cpu) (type u32 entry))
  (vrppc-bind-entries +cbppc-ctx-base+)
  (let ((ppu *cbppc-ppu*) (steps 0))
    (declare (type u32 steps))
    (dotimes (r 32) (setf (aref (isa.ppc::ppu-gpr ppu) r) 0))
    (setf (isa.ppc::ppu-cr ppu) 0 (isa.ppc::ppu-xer ppu) 0 (isa.ppc::ppu-ctr ppu) 0
          (isa.ppc::ppu-exc ppu) 0
          (aref (isa.ppc::ppu-gpr ppu) 1) +cbppc-sp-base+
          (aref (isa.ppc::ppu-gpr ppu) 2) #x1122334455667788
          (aref (isa.ppc::ppu-gpr ppu) 3) +cbppc-ctx-base+
          (aref (isa.ppc::ppu-gpr ppu) 4) 0
          (aref (isa.ppc::ppu-gpr ppu) 5) 0
          (isa.ppc::ppu-lr ppu) +cbppc-ret-pc+
          (isa.ppc::ppu-pc ppu) (+ +cbppc-code-base+ entry))
    (loop
      (let ((pc (isa.ppc::ppu-pc ppu)))
        (declare (type u64 pc))
        (when (or (= pc +cbppc-ret-pc+) (/= (isa.ppc::ppu-exc ppu) 0) (>= steps 500000))
          (return))
        (if (= pc +cbppc-c-entry+)
            (progn
              (vrppc-sync-from-ppc cpu +cbppc-ctx-base+)
              (isa.mips::vr4300-step cpu)
              (vrppc-sync-to-ppc cpu +cbppc-ctx-base+)
              (setf (aref (isa.ppc::ppu-gpr ppu) 3) (if (/= (isa.mips::mips-exc cpu) 0) 1 0)
                    (isa.ppc::ppu-pc ppu) (isa.ppc::ppu-lr ppu)))
            (let ((w (mem-read 32 (wrap 32 pc))))
              (declare (type u32 w))
              (cond
                ((= w (cbppc-c-load +ppc-r0+ :entry))
                 (setf (aref (isa.ppc::ppu-gpr ppu) 0) +cbppc-c-entry+
                       (isa.ppc::ppu-pc ppu) (wrap 64 (+ pc 4))))
                ((= w (cbppc-c-load +ppc-toc+ :toc))
                 (setf (aref (isa.ppc::ppu-gpr ppu) 2) #x5566778811223344
                       (isa.ppc::ppu-pc ppu) (wrap 64 (+ pc 4))))
                (t (isa.ppc::ppu-step ppu)))))
        (setq steps (+ steps 1))))
    (setq *cbppc-dyn-insns* (wrap 64 (+ *cbppc-dyn-insns* steps)))
    (ldb (byte 32 0) (aref (isa.ppc::ppu-gpr ppu) 3))))

(defun vrppc-w32 (addr val)
  (declare (type u64 addr) (type u32 val))
  (mem-write 32 (logand addr #x1FFFFFFF) val)
  nil)

(defun vrppc-w8 (addr val)
  (declare (type u64 addr) (type u8 val))
  (mem-write 8 (logand addr #x1FFFFFFF) val)
  nil)

(defun vrppc-r8 (addr)
  (declare (type u64 addr))
  (mem-read 8 (logand addr #x1FFFFFFF)))

(defun vrppc-extra-init (cpu kind org)
  (declare (type isa.mips::mips cpu) (type u8 kind) (type u64 org) (ignore kind))
  (setf (isa.mips::mips-npc cpu) (wrap 32 (+ org 4))
        (isa.mips::mips-nnpc cpu) (wrap 32 (+ org 8))
        (isa.mips::mips-bd cpu) 0
        (isa.mips::mips-jmp cpu) 0
        (isa.mips::mips-fcr31 cpu) 0
        (aref (isa.mips::mips-cop0 cpu) 12) #x24000000) ; CU1 | FR (32x 64-bit FPRs)
  nil)

(defun vrppc-interp-run (cpu stop max)
  (declare (type isa.mips::mips cpu) (type u64 stop) (type u32 max))
  (let ((n 0))
    (declare (type u32 n))
    (loop
      (when (or (>= n max) (/= (isa.mips::mips-exc cpu) 0) (= (isa.mips::mips-pc cpu) stop))
        (return n))
      (isa.mips::vr4300-step cpu)
      (setq n (+ n 1)))))

(defun vrppc-rec-run (cpu stop max)
  (declare (type isa.mips::mips cpu) (type u64 stop) (type u32 max))
  (setq *cbppc-dyn-insns* 0)
  (vrppc-sync-to-ppc cpu +cbppc-ctx-base+)
  (let ((total 0))
    (declare (type u32 total))
    (loop
      (let ((pc (mem-read 32 (+ +cbppc-ctx-base+ (slot-offset isa.mips::mips pc))))
            (exc (mem-read 8 (+ +cbppc-ctx-base+ (slot-offset isa.mips::mips exc))))
            (bd (mem-read 8 (+ +cbppc-ctx-base+ (slot-offset isa.mips::mips bd)))))
        (declare (type u32 pc) (type u8 exc bd))
        (when (or (>= total max) (/= exc 0) (= pc stop))
          (vrppc-sync-from-ppc cpu +cbppc-ctx-base+)
          (return total))
        (if (or (/= bd 0) (= (rec-phys pc) #xFFFFFFFF))
            (progn
              (vrppc-sync-from-ppc cpu +cbppc-ctx-base+)
              (isa.mips::vr4300-step cpu)
              (vrppc-sync-to-ppc cpu +cbppc-ctx-base+)
              (setq total (+ total 1)))
            (let ((slot (rec-slot pc)))
              (declare (type u32 slot))
              (unless (= (aref *rec-tag* slot) (wrap 64 (+ pc 1)))
                (let ((used0 (host-code-used)))
                  (declare (type u32 used0))
                  (setq slot (rec-translate-key pc pc 0))
                  (when (/= slot +rec-no-room+)
                    (dotimes (i *rec-pos*)
                      (mem-write 8 (+ +cbppc-code-base+ used0 i) (aref *rec-code* i))))))
              (if (or (= slot +rec-no-room+) (/= (aref *rec-tag* slot) (wrap 64 (+ pc 1))) (= (aref *rec-len* slot) 0))
                  (progn
                    (vrppc-sync-from-ppc cpu +cbppc-ctx-base+)
                    (isa.mips::vr4300-step cpu)
                    (vrppc-sync-to-ppc cpu +cbppc-ctx-base+)
                    (setq total (+ total 1)))
                  (let ((ran (vrppc-exec-block cpu (aref *rec-entry* slot))))
                    (declare (type u32 ran))
                    (if (= ran 0)
                        (progn
                          (vrppc-sync-from-ppc cpu +cbppc-ctx-base+)
                          (isa.mips::vr4300-step cpu)
                          (vrppc-sync-to-ppc cpu +cbppc-ctx-base+)
                          (setq total (+ total 1)))
                        (setq total (+ total ran)))))))))))

(defun vrppc-host-insns () *cbppc-dyn-insns*)

(define-cpu-bench vrppcb
  :guest-name "vr4300-ppc64"
  :isa isa.mips::vr4300
  :abi core::mips-eabi64
  :state-type isa.mips::mips
  :make-cpu isa.mips::make-mips
  :gpr-accessor isa.mips::mips-gpr
  :pc-accessor isa.mips::mips-pc
  :npc-accessor isa.mips::mips-npc
  :exc-accessor isa.mips::mips-exc
  :fp-accessor isa.mips::mips-fpd
  :fp-count 32
  :run-fn vrppc-interp-run
  :rec-run-fn vrppc-rec-run
  :code-write vrppc-w32
  :mem-write-u8 vrppc-w8
  :mem-read-u8 vrppc-r8
  :mem-write-ptr vrppc-w32
  :org #x80001000
  :data #x80040000
  :smoke-iters 40
  :warm-iters 400
  :mem-warm-iters 512
  :host-insn-bytes 4
  :extra-init-fn vrppc-extra-init
  :host-insns-fn vrppc-host-insns)

(define-entry main "main" ()
  (if (= (vrppcb-run-all 0) 1)
      (progn (host-write-string "rec_cpubench_vr4300_ppc: ok") (host-newline) 0)
      (progn (host-write-string "rec_cpubench_vr4300_ppc: FAIL") (host-newline) 1)))

#-ctil (main)
