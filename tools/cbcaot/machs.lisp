;;;; machs.lisp - the machines that cbcaot_mop writes executables for: the ELF header's numbers, the system call.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; (DEFMACH name ...) is in src/rec/mopcomp.lisp. :NUMBERS are Linux's system calls in the order of cbcrt.c's N_...:
;;;; exit read write open openat close lseek unlink unlinkat brk getpid clock_gettime, :NONE where the machine's Linux
;;;; has none; they and the registers of the call are from Linux's tables as QEMU has them (linux-user/<arch>/
;;;; syscall.tbl, cpu_loop.c). A machine without :NUMBERS has no system: its program's output and status stay in memory
;;;; (cbcrt.c: __cbcrt_console, __cbcrt_status). e_machine and e_flags: [ELF] and the processor's supplement.

(in-package :core)

(defmacro defmach-linux (name numbers &rest plist)
  "DEFMACH with Linux's system calls"
  `(defmach ,name :numbers ,(mapcar (lambda (n) (if (eq n :none) #xFFFFFFFF n)) numbers) ,@plist))

;; [MIPS-ABI]: EM_MIPS 8; EF_MIPS_ABI_O32 0x1000, MIPS I. syscall: $2 the number, $4 to $7; $2 the result, $7 the flag
(defmach-linux "mipsel" (4001 4003 4004 4005 4288 4006 4019 4010 4294 4045 4020 4263)
  :mops "mipsel" :machine 8 :flags #x1000 :page 65536
  :trap (#x0C 0 0 0) :args (x0 x1 x2 x3 x4) :results (x0 x4 x7) :err :flag)
