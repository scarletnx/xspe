;;;; rspunit.lisp - the RSP as a unit (DEFUNIT, core/unit.lisp): what its work is, not where it runs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declares the unit's ISA, code and data memory footprint per job (4 KiB IMEM, 4 KiB DMEM read+write),
;;;; device register interface, compute role/pass-op, and scheduling window. Execution placement (host
;;;; coprocessor vs main processor, and host thread vs in-turn windows) is derived by the host planner
;;;; (src/rec/spuunit.lisp, src/rec/spulink.lisp, src/os/lv2/cellplan.lisp, src/core/sched/unit.lisp):
;;;; in a run on host threads (a build with the threads-host switch, run without --deterministic) the RSP
;;;; runs in windows on its own host thread, and where there is no thread for it in turns with the CPU.
;;;; --deterministic keeps the RSP in step on the CPU's thread (RSP-ADVANCE, loop.lisp), the references'
;;;; and the tests' way: there the CPU goes one instruction at a time while the RSP runs, and no recompiled
;;;; block of the RSP's fits into what one gives it. Save states need the RSP on the CPU's thread (the run
;;;; refuses them otherwise: MACHINE-DETERMINISTIC-P).
;;;;
;;;; What the CPU and the RSP share, before which the CPU calls RSP-SYNC: the SP and DP registers, DMEM and IMEM, the MI's
;;;; registers (bus.lisp), an HLE task's end (loop.lisp). The CPU sees an interrupt of an RSP on its own thread up to two windows
;;;; after the RSP raised it. The RDP runs where DPC_END is written (dp.lisp): on the RSP's thread for a list that the RSP's
;;;; microcode sends. A read of DPC_CLOCK there gives the start of the RSP's window; in turns it gives the window's end,
;;;; which the CPU has reached.

(in-package :sys.n64)

(defconstant +dmem+ #x04000000)
(defconstant +imem+ #x04001000)

(defunit rsp
  :isa isa.mips::rsp :cpu *rsp* :step rsp-step         ; its program and state, and one instruction by the machine itself
  :code (+imem+ #x1000 :read :new *rsp-imem-new*)      ; where its instructions are, and the flag that they changed
  :memory ((+dmem+ #x1000 :read :write))               ; bytes read and written per job (4 KiB DMEM in/out)
  :registers ((rsp-cop0-read rsp-cop0-write) (0 sp) (8 dpc)) ; from this number on, the device's words
  :ran *rsp-insns*                                     ; the count that goes on
  :pages (#x04010000 #x04800000)                       ; guest memory that is nobody's, for the way there
  :lost (setq *n64-stop* 4)                            ; nobody can say what the memory is: the run ends
  :role :compute :pass-op :compute                     ; what the work is (compute/dispatch), not where it runs
  :reads (dmem imem rdram) :writes (dmem rdram)
  :syncs ((rsp-mmio :wait-ns 15000 :late-weight 3))
  :clock *now* :window 16384                           ; PClocks from one edge to the next (175 us of the console's time)
  :span rsp-run-cycles :idle (rsp-idle-p)              ; sp.lisp
  ;; when the RDP draws through a presenter on the GPU, all that goes to the GPU stays on one thread
  :apart (= (isa.rdp::rdp-pair *rdp*) 0)
  :leaves ((mi-change :last ((line 6) op) (mi-line line op))    ; an MI line raised (1) or cleared (2), the SP's or the DP's
           ;; what its DMA wrote, for the recompiler's code lines and the Voodoo pair's copies
           (rsp-code-write :each (p 256 *rdram-size*) (code-write p))
           ;; the graphics HLE took its task (gfx/task.lisp): the task's event one PClock on
           (rsp-hle-event :once () (sched-in ev-sp-task 1))
           ;; LLE: an SP DMA queued on the RSP's thread that may outlive its window
           (rsp-sp-dma-sync :once () (sp-dma-schedule))))
(sched:define-unit-windows rsp)
