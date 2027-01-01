;;;; cpubenchr3kppc.lisp - declarative R3000A -> PPC64 CPU micro-benchmark, executing
;;;; emitted big-endian PPC64 blocks through isa.ppc:ppu-run for bit-exact parity,
;;;; static emitted_host_i/g, and exact dynamic PPC64 host_i/g on any host.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

;; Standalone single-block returns inside isa.ppc:ppu-run (no host-pointer link cells)
(defun rec-links-p () nil)

(defun isa.ppc:hle-trap (cpu index)
  (declare (type isa.ppc::ppu cpu) (type u32 index) (ignore cpu index))
  nil)

(defun isa.ppc:lv2-syscall (cpu)
  (declare (type isa.ppc::ppu cpu) (ignore cpu))
  nil)

(defconstant +r3kppc-code-base+ #x00400000)
(defconstant +r3kppc-sp-base+   #x00600000)
(defconstant +r3kppc-ent-base+  #x00680000)
(defconstant +r3kppc-ctx-base+  #x00700000)
(defconstant +r3kppc-ret-pc+    #x00800000)
(defconstant +r3kppc-c-entry+   #x00810100)

(declaim (type isa.ppc::ppu *r3kppc-ppu*)
         (type u64 *r3kppc-dyn-insns*))
(defvar *r3kppc-ppu* (isa.ppc::make-ppu))
(defparameter *r3kppc-dyn-insns* 0)

(defmacro r3kppc-c-load (reg part)
  (let ((d (or (ppc-host-call :descriptor) nil)))
    (if d
        `(ppcw ld :rt ,reg :ra +ppc-ip1+ :ds ,(ash (getf d part) -2))
        `(ppcw mtspr :rs +ppc-ip1+ :spr +ppc-spr-ctr+))))

(defun r3kppc-sync-to-ppc (cpu ctx)
  (declare (type isa.mips::mips cpu) (type u64 ctx))
  (dotimes (g 32)
    (mem-write 64 (+ ctx (slot-offset isa.mips::mips gpr) (* 8 g)) (aref (isa.mips::mips-gpr cpu) g)))
  (dotimes (c 32)
    (mem-write 32 (+ ctx (slot-offset isa.mips::mips cop0) (* 4 c)) (aref (isa.mips::mips-cop0 cpu) c)))
  (mem-write 64 (+ ctx (slot-offset isa.mips::mips hi)) (isa.mips::mips-hi cpu))
  (mem-write 64 (+ ctx (slot-offset isa.mips::mips lo)) (isa.mips::mips-lo cpu))
  (mem-write 32 (+ ctx (slot-offset isa.mips::mips pc)) (isa.mips::mips-pc cpu))
  (mem-write 32 (+ ctx (slot-offset isa.mips::mips npc)) (isa.mips::mips-npc cpu))
  (mem-write 32 (+ ctx (slot-offset isa.mips::mips nnpc)) (isa.mips::mips-nnpc cpu))
  (mem-write 8  (+ ctx (slot-offset isa.mips::mips bd)) (isa.mips::mips-bd cpu))
  (mem-write 8  (+ ctx (slot-offset isa.mips::mips jmp)) (isa.mips::mips-jmp cpu))
  (mem-write 8  (+ ctx (slot-offset isa.mips::mips ldr)) (isa.mips::mips-ldr cpu))
  (mem-write 64 (+ ctx (slot-offset isa.mips::mips ldv)) (isa.mips::mips-ldv cpu))
  (mem-write 8  (+ ctx (slot-offset isa.mips::mips lfr)) (isa.mips::mips-lfr cpu))
  (mem-write 64 (+ ctx (slot-offset isa.mips::mips lfv)) (isa.mips::mips-lfv cpu))
  (mem-write 8  (+ ctx (slot-offset isa.mips::mips bt)) (isa.mips::mips-bt cpu))
  (mem-write 8  (+ ctx (slot-offset isa.mips::mips exc)) (isa.mips::mips-exc cpu))
  nil)

(defun r3kppc-sync-from-ppc (cpu ctx)
  (declare (type isa.mips::mips cpu) (type u64 ctx))
  (dotimes (g 32)
    (setf (aref (isa.mips::mips-gpr cpu) g) (mem-read 64 (+ ctx (slot-offset isa.mips::mips gpr) (* 8 g)))))
  (dotimes (c 32)
    (setf (aref (isa.mips::mips-cop0 cpu) c) (mem-read 32 (+ ctx (slot-offset isa.mips::mips cop0) (* 4 c)))))
  (setf (isa.mips::mips-hi cpu)   (mem-read 64 (+ ctx (slot-offset isa.mips::mips hi)))
        (isa.mips::mips-lo cpu)   (mem-read 64 (+ ctx (slot-offset isa.mips::mips lo)))
        (isa.mips::mips-pc cpu)   (mem-read 32 (+ ctx (slot-offset isa.mips::mips pc)))
        (isa.mips::mips-npc cpu)  (mem-read 32 (+ ctx (slot-offset isa.mips::mips npc)))
        (isa.mips::mips-nnpc cpu) (mem-read 32 (+ ctx (slot-offset isa.mips::mips nnpc)))
        (isa.mips::mips-bd cpu)   (mem-read 8  (+ ctx (slot-offset isa.mips::mips bd)))
        (isa.mips::mips-jmp cpu)  (mem-read 8  (+ ctx (slot-offset isa.mips::mips jmp)))
        (isa.mips::mips-ldr cpu)  (mem-read 8  (+ ctx (slot-offset isa.mips::mips ldr)))
        (isa.mips::mips-ldv cpu)  (mem-read 64 (+ ctx (slot-offset isa.mips::mips ldv)))
        (isa.mips::mips-lfr cpu)  (mem-read 8  (+ ctx (slot-offset isa.mips::mips lfr)))
        (isa.mips::mips-lfv cpu)  (mem-read 64 (+ ctx (slot-offset isa.mips::mips lfv)))
        (isa.mips::mips-bt cpu)   (mem-read 8  (+ ctx (slot-offset isa.mips::mips bt)))
        (isa.mips::mips-exc cpu)  (mem-read 8  (+ ctx (slot-offset isa.mips::mips exc))))
  nil)

(defun r3kppc-bind-entries (ctx-base)
  "Mirror *REC-ENTRY-TAB* into simulated big-endian PPC64 RAM and bind [CTX-BASE + *REC-ENTRIES-OFF*]."
  (declare (type u64 ctx-base))
  (rec-entries-init-all)
  (when (>= *rec-entries-off* 0)
    (dotimes (i 4096)
      (let ((v (aref *rec-entry-tab* i)))
        (declare (type u64 v))
        (when (/= v 0)
          (mem-write 64 (+ +r3kppc-ent-base+ (* 8 i)) v))))
    (mem-write 64 (+ ctx-base (the u32 *rec-entries-off*)) +r3kppc-ent-base+))
  nil)

(defun r3kppc-exec-block (cpu entry)
  (declare (type isa.mips::mips cpu) (type u32 entry))
  (r3kppc-bind-entries +r3kppc-ctx-base+)
  (let ((ppu *r3kppc-ppu*) (steps 0))
    (declare (type u32 steps))
    (dotimes (r 32) (setf (aref (isa.ppc::ppu-gpr ppu) r) 0))
    (setf (isa.ppc::ppu-cr ppu) 0 (isa.ppc::ppu-xer ppu) 0 (isa.ppc::ppu-ctr ppu) 0
          (isa.ppc::ppu-exc ppu) 0
          (aref (isa.ppc::ppu-gpr ppu) 1) +r3kppc-sp-base+
          (aref (isa.ppc::ppu-gpr ppu) 2) #x1122334455667788
          (aref (isa.ppc::ppu-gpr ppu) 3) +r3kppc-ctx-base+
          (aref (isa.ppc::ppu-gpr ppu) 4) 0
          (aref (isa.ppc::ppu-gpr ppu) 5) 0
          (isa.ppc::ppu-lr ppu) +r3kppc-ret-pc+
          (isa.ppc::ppu-pc ppu) (+ +r3kppc-code-base+ entry))
    (loop
      (let ((pc (isa.ppc::ppu-pc ppu)))
        (declare (type u64 pc))
        (when (or (= pc +r3kppc-ret-pc+) (/= (isa.ppc::ppu-exc ppu) 0) (>= steps 500000))
          (return))
        (if (= pc +r3kppc-c-entry+)
            (progn
              (r3kppc-sync-from-ppc cpu +r3kppc-ctx-base+)
              (isa.mips::r3000a-step cpu)
              (r3kppc-sync-to-ppc cpu +r3kppc-ctx-base+)
              (setf (aref (isa.ppc::ppu-gpr ppu) 3) (if (/= (isa.mips::mips-exc cpu) 0) 1 0)
                    (isa.ppc::ppu-pc ppu) (isa.ppc::ppu-lr ppu)))
            (let ((w (mem-read 32 (wrap 32 pc))))
              (declare (type u32 w))
              (cond
                ((= w (r3kppc-c-load +ppc-r0+ :entry))
                 (setf (aref (isa.ppc::ppu-gpr ppu) 0) +r3kppc-c-entry+
                       (isa.ppc::ppu-pc ppu) (wrap 64 (+ pc 4))))
                ((= w (r3kppc-c-load +ppc-toc+ :toc))
                 (setf (aref (isa.ppc::ppu-gpr ppu) 2) #x5566778811223344
                       (isa.ppc::ppu-pc ppu) (wrap 64 (+ pc 4))))
                (t (isa.ppc::ppu-step ppu)))))
        (setq steps (+ steps 1))))
    (setq *r3kppc-dyn-insns* (wrap 64 (+ *r3kppc-dyn-insns* steps)))
    (ldb (byte 32 0) (aref (isa.ppc::ppu-gpr ppu) 3))))

(defun r3kppc-w32 (addr val)
  (declare (type u64 addr) (type u32 val))
  (mem-write 32 (logand addr #x1FFFFF) (bswap 32 val))
  nil)

(defun r3kppc-w8 (addr val)
  (declare (type u64 addr) (type u8 val))
  (mem-write 8 (logand addr #x1FFFFF) val)
  nil)

(defun r3kppc-r8 (addr)
  (declare (type u64 addr))
  (mem-read 8 (logand addr #x1FFFFF)))

(defun r3kppc-extra-init (cpu kind org)
  (declare (type isa.mips::mips cpu) (type u8 kind) (type u64 org) (ignore kind))
  (dotimes (c 32) (setf (aref (isa.mips::mips-cop0 cpu) c) 0))
  (setf (isa.mips::mips-npc cpu) (wrap 32 (+ org 4))
        (isa.mips::mips-nnpc cpu) (wrap 32 (+ org 8))
        (isa.mips::mips-bd cpu) 0
        (isa.mips::mips-jmp cpu) 0
        (isa.mips::mips-ldr cpu) 0
        (isa.mips::mips-ldv cpu) 0
        (isa.mips::mips-lfr cpu) 0
        (isa.mips::mips-lfv cpu) 0
        (isa.mips::mips-bt cpu) 0)
  nil)

(defun r3kppc-interp-run (cpu stop max)
  (declare (type isa.mips::mips cpu) (type u64 stop) (type u32 max))
  (let ((n 0))
    (declare (type u32 n))
    (loop
      (when (or (>= n max) (/= (isa.mips::mips-exc cpu) 0) (= (isa.mips::mips-pc cpu) stop))
        (return n))
      (isa.mips::r3000a-step cpu)
      (setq n (+ n 1)))))

(defun r3kppc-rec-run (cpu stop max)
  (declare (type isa.mips::mips cpu) (type u64 stop) (type u32 max))
  (setq *r3kppc-dyn-insns* 0)
  (r3kppc-sync-to-ppc cpu +r3kppc-ctx-base+)
  (let ((total 0))
    (declare (type u32 total))
    (loop
      (let ((pc (mem-read 32 (+ +r3kppc-ctx-base+ (slot-offset isa.mips::mips pc))))
            (exc (mem-read 8 (+ +r3kppc-ctx-base+ (slot-offset isa.mips::mips exc))))
            (bd (mem-read 8 (+ +r3kppc-ctx-base+ (slot-offset isa.mips::mips bd))))
            (ldr (mem-read 8 (+ +r3kppc-ctx-base+ (slot-offset isa.mips::mips ldr)))))
        (declare (type u32 pc) (type u8 exc bd ldr))
        (when (or (>= total max) (/= exc 0) (= pc stop))
          (r3kppc-sync-from-ppc cpu +r3kppc-ctx-base+)
          (return total))
        (if (or (/= bd 0) (/= ldr 0) (= (rec-phys pc) #xFFFFFFFF))
            (progn
              (r3kppc-sync-from-ppc cpu +r3kppc-ctx-base+)
              (isa.mips::r3000a-step cpu)
              (r3kppc-sync-to-ppc cpu +r3kppc-ctx-base+)
              (setq total (+ total 1)))
            (let ((slot (rec-slot pc)))
              (declare (type u32 slot))
              (unless (= (aref *rec-tag* slot) (wrap 64 (+ pc 1)))
                (let ((used0 (host-code-used)))
                  (declare (type u32 used0))
                  (setq slot (rec-translate-key pc pc 0))
                  (when (/= slot +rec-no-room+)
                    (dotimes (i *rec-pos*)
                      (mem-write 8 (+ +r3kppc-code-base+ used0 i) (aref *rec-code* i))))))
              (if (or (= slot +rec-no-room+) (/= (aref *rec-tag* slot) (wrap 64 (+ pc 1))) (= (aref *rec-len* slot) 0))
                  (progn
                    (r3kppc-sync-from-ppc cpu +r3kppc-ctx-base+)
                    (isa.mips::r3000a-step cpu)
                    (r3kppc-sync-to-ppc cpu +r3kppc-ctx-base+)
                    (setq total (+ total 1)))
                  (let ((ran (r3kppc-exec-block cpu (aref *rec-entry* slot))))
                    (declare (type u32 ran))
                    (if (= ran 0)
                        (progn
                          (r3kppc-sync-from-ppc cpu +r3kppc-ctx-base+)
                          (isa.mips::r3000a-step cpu)
                          (r3kppc-sync-to-ppc cpu +r3kppc-ctx-base+)
                          (setq total (+ total 1)))
                        (setq total (+ total ran)))))))))))

(defun r3kppc-host-insns () *r3kppc-dyn-insns*)

(define-cpu-bench r3kppcb
  :guest-name "r3000a-ppc64"
  :isa isa.mips::r3000a
  :abi core::mips-o32
  :state-type isa.mips::mips
  :make-cpu isa.mips::make-mips
  :gpr-accessor isa.mips::mips-gpr
  :pc-accessor isa.mips::mips-pc
  :npc-accessor isa.mips::mips-npc
  :exc-accessor isa.mips::mips-exc
  :run-fn r3kppc-interp-run
  :rec-run-fn r3kppc-rec-run
  :code-write r3kppc-w32
  :mem-write-u8 r3kppc-w8
  :mem-read-u8 r3kppc-r8
  :mem-write-ptr r3kppc-w32
  :org #x80001000
  :data #x80040000
  :smoke-iters 40
  :warm-iters 400
  :mem-warm-iters 512
  :host-insn-bytes 4
  :extra-init-fn r3kppc-extra-init
  :host-insns-fn r3kppc-host-insns)

(define-entry main "main" ()
  (if (= (r3kppcb-run-all 0) 1)
      (progn (host-write-string "rec_cpubench_r3000a_ppc: ok") (host-newline) 0)
      (progn (host-write-string "rec_cpubench_r3000a_ppc: FAIL") (host-newline) 1)))

#-ctil (main)
