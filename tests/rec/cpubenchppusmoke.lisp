;;;; cpubenchppusmoke.lisp - fast parity smoke CTest for declarative PPU -> x86-64 CPU micro-benchmark.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(defun lv2-syscall (cpu)
  (declare (type ppu cpu) (ignore cpu))
  nil)

(defun hle-trap (cpu index)
  (declare (type ppu cpu) (ignore index))
  (setf (ppu-npc cpu) (ppu-lr cpu)))

(defun ppub-w32 (addr val)
  (declare (type u64 addr) (type u32 val))
  (mem-write 32 (wrap 32 addr) val)
  nil)

;; The call_ind kernel loads its table of targets at the PPU's address width: 4 bytes on a PS3 tree (Cell under
;; LV2), 8 where the model keeps all 64 bits.  The store has to be as wide.
(defmacro ppub-store-ptr (addr val)
  (let ((bits (isa.ppc::ppu-addr-width)))
    `(mem-write ,bits (wrap 32 ,addr) (wrap ,bits ,val))))

(defun ppub-wptr (addr val)
  (declare (type u64 addr val))
  (ppub-store-ptr addr val)
  nil)

(defun ppub-w8 (addr val)
  (declare (type u64 addr) (type u8 val))
  (mem-write 8 (wrap 32 addr) val)
  nil)

(defun ppub-r8 (addr)
  (declare (type u64 addr))
  (mem-read 8 (wrap 32 addr)))

(defun ppub-extra-init (cpu kind org)
  (declare (type ppu cpu) (type u8 kind) (type u64 org) (ignore kind org))
  (setf (ppu-cr cpu) 0 (ppu-xer cpu) 0 (ppu-ctr cpu) 0 (ppu-lr cpu) 0 (ppu-fpscr cpu) 0)
  nil)

(define-cpu-bench ppub
  :guest-name "ppu"
  :isa isa.ppc::ppu
  :abi core::ppc64-elf
  :state-type isa.ppc::ppu
  :make-cpu isa.ppc::make-ppu
  :gpr-accessor isa.ppc::ppu-gpr
  :pc-accessor isa.ppc::ppu-pc
  :npc-accessor isa.ppc::ppu-npc
  :exc-accessor isa.ppc::ppu-exc
  :fp-accessor isa.ppc::ppu-fpr
  :fp-count 32
  :run-fn isa.ppc::ppu-run
  :rec-run-fn rec-run
  :code-write ppub-w32
  :mem-write-u8 ppub-w8
  :mem-read-u8 ppub-r8
  :mem-write-ptr ppub-wptr
  :org #x10000
  :data #x80000
  :smoke-iters 200
  :warm-iters 200
  :extra-init-fn ppub-extra-init)

(define-entry main "main" ()
  (if (= (ppub-run-all 1) 1)
      (progn (host-write-string "rec_cpubench_ppu_smoke: ok") (host-newline) 0)
      (progn (host-write-string "rec_cpubench_ppu_smoke: FAIL") (host-newline) 1)))

#-ctil (main)
