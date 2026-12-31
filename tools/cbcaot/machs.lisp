;;;; machs.lisp - the machines that cbcaot_mop writes executables for: the ELF header's numbers, the system call.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; (DEFMACH name ...) is in src/rec/mopcomp.lisp. :NUMBERS are Linux's system calls in the order of cbcrt.c's N_...:
;;;; exit read write open openat close lseek unlink unlinkat brk getpid clock_gettime _llseek clock_gettime64 (the last
;;;; two where the ones before are not there), :NONE where the machine's Linux
;;;; has none; they and the registers of the call are from Linux's tables as [QEMU-USER] has them (linux-user/<arch>/
;;;; syscall.tbl, target_fcntl.h, cpu_loop.c: the start's registers too). A machine without :NUMBERS has no system: its
;;;; program's output and status stay in memory (cbcrt.c: __cbcrt_console, __cbcrt_status). e_machine and e_flags: [ELF]
;;;; and the processor's supplement.

(in-package :core)

(defmacro defmach-linux (name numbers &rest plist)
  "DEFMACH with Linux's system calls"
  `(defmach ,name :numbers ,(mapcar (lambda (n) (if (eq n :none) #xFFFFFFFF n)) numbers) ,@plist))

;; [SYSVMIPS]: EM_MIPS 8; EF_MIPS_ABI_O32 0x1000, MIPS I. syscall: $2 the number, $4 to $7; $2 the result, $7 the flag
(defmach-linux "mipsel" (4001 4003 4004 4005 4288 4006 4019 4010 4294 4045 4020 4263)
  :targets ("mipsel-o32")
  :mops "mipsel" :machine 8 :flags #x1000 :page 65536 :open-flags (#x100 #x400 #x200 8)
  :trap (#x0C 0 0 0) :args (x0 x1 x2 x3 x4) :results (x0 x4 x7) :err :flag)

;; the n64 ABI's numbers; e_flags: EF_MIPS_ARCH_64R2
(defmach-linux "mips64" (5058 5000 5001 5002 5247 5003 5008 5085 5253 5012 5038 5222)
  :targets ("mips-n64")
  :mops "mips64" :machine 8 :flags #x80000000 :page 65536 :open-flags (#x100 #x400 #x200 8)
  :trap (0 0 0 #x0C) :args (x0 x1 x2 x3 x4) :results (x0 x4 x7) :err :flag)

;; [SYSVI386]: EM_386 3. int 80h: eax the number, ebx ecx edx esi; eax the result, -errno
(defmach-linux "i386" (1 3 4 5 295 6 19 10 301 45 20 265)
  :targets ("i386-sysv")
  :mops "i386" :machine 3 :trap (#xCD #x80) :args (t0 x0 t1 t2 x1) :results (t0 t0 x2) :err :negative)

;; EM_68K 4. trap #0: d0 the number, d1 to d5; d0 the result, -errno
(defmach-linux "m68k" (1 3 4 5 288 6 19 10 294 45 20 260)
  :targets ("m68k-sysv" "m68k-elf")
  :mops "m68k" :machine 4 :page 8192
  :trap (#x4E #x40) :args (t0 t1 t2 x0 x1) :results (t0 t0 x3) :err :negative)

;; [PPCSVR4]: EM_PPC 20. sc: r0 the number, r3 to r8; r3 the result, CR0's SO the flag, which mfcr r4 and
;; rlwinm r4,r4,4,31,31 put in a register
(defmach-linux "ppc32" (1 3 4 5 286 6 19 10 292 45 20 246)
  :targets ("ppc32-sysv" "ppc32-eabi")
  :mops "ppc32" :machine 20 :page 65536
  :trap (#x44 0 0 2 #x7C #x80 0 #x26 #x54 #x84 #x27 #xFE) :args (x0 x1 x2 x3 x4) :results (x1 x2 x7) :err :flag)

;; EM_SH 42, EF_SH4 9. trapa #0x13: r3 the number, r4 to r7; r0 the result, -errno
(defmach-linux "sh4" (1 3 4 5 295 6 19 10 301 45 20 265)
  :targets ("sh-elf")
  :mops "sh4" :machine 42 :flags 9 :page 65536
  :trap (#x13 #xC3) :args (x0 x1 x2 x3 x4) :results (t0 t0 x5) :err :negative)

;; [RVPSABI]: EM_RISCV 243. ecall: a7 the number, a0 to a5; a0 the result, -errno
(defmach-linux "rv32" (93 63 64 :none 56 57 :none :none 35 214 172 :none 62 403)
  :targets ("riscv32-ilp32" "riscv32-ilp32f" "riscv32-ilp32d")
  :mops "rv32" :machine 243 :trap (#x73 0 0 0) :args (x0 x1 x2 x3 x4 x5) :results (x1 x1 x7) :err :negative)
(defmach-linux "rv64" (93 63 64 :none 56 57 62 :none 35 214 172 113)
  :targets ("riscv64-lp64" "riscv64-lp64f" "riscv64-lp64d")
  :mops "rv64" :machine 243 :trap (#x73 0 0 0) :args (x0 x1 x2 x3 x4) :results (x1 x1 x7) :err :negative)

;; [AAELF32]: EM_ARM 40, EF_ARM_EABI_VER5. svc #0: r7 the number, r0 to r5; r0 the result, -errno
(defmach-linux "arm" (1 3 4 5 322 6 19 10 328 45 20 263)
  :targets ("arm-aapcs" "arm-aapcs-hf")
  :mops "arm" :machine 40 :flags #x05000000 :page 65536
  :trap (0 0 0 #xEF) :args (x0 x1 x2 x3 x4) :results (x1 x1 x7) :err :negative)

;; [LAABI]: EM_LOONGARCH 258, the double-float ABI and object ABI v1, 0x43. syscall 0: a7 the number, a0 to a5; a0
(defmach-linux "la64" (93 63 64 :none 56 57 62 :none 35 214 172 113)
  :targets ("loongarch64-lp64d" "loongarch64-lp64f" "loongarch64-lp64s")
  :mops "la64" :machine 258 :flags #x43 :page 65536
  :trap (0 0 #x2B 0) :args (x0 x1 x2 x3 x4) :results (x1 x1 x7) :err :negative)

;; [SYSVSPARC]: EM_SPARC 2. ta 0x10: g1 the number, o0 to o5; o0 the result, the carry set and errno where it failed,
;; which addx %g0,%g0,%o1 puts in a register. At the start argc is above a register window's 16 words
(defmach-linux "sparc32" (1 3 4 5 284 6 19 10 290 17 20 257)
  :targets ("sparc-sysv")
  :mops "sparc32" :machine 2 :page 65536 :argc 64 :open-flags (#x200 #x800 #x400 8)
  :trap (#x91 #xD0 #x20 #x10 #x92 #x40 0 0) :args (x0 x1 x2 x3 x4) :results (x1 x2 x7) :err :flag)

;; EM_OPENRISC 92. l.sys 1: r11 the number, r3 to r8; r11 the result, -errno
(defmach-linux "or1k" (93 63 64 :none 56 57 :none :none 35 214 172 113 62)
  :targets ("or1k-elf")
  :mops "or1k" :machine 92 :page 8192
  :trap (#x20 0 0 1) :args (x0 x1 x2 x3 x4 x5) :results (x0 x0 x7) :err :negative)

;; [S390XABI]: EM_S390 22. svc 0: r1 the number, r2 to r7; r2 the result, -errno
(defmach-linux "s390x" (1 3 4 5 288 6 19 10 294 45 20 260)
  :targets ("s390x-sysv")
  :mops "s390x" :machine 22 :trap (#x0A 0) :args (x0 x1 x2 x3 x4) :results (x1 x1 x7) :err :negative)

;; the 31-bit s390: the same numbers and call, a file of 32 bits
(defmach-linux "s390" (1 3 4 5 288 6 19 10 294 45 20 260)
  :targets ("s390-sysv")
  :mops "s390" :machine 22 :trap (#x0A 0) :args (x0 x1 x2 x3 x4) :results (x1 x1 x7) :err :negative)

;; EM_ALPHA 0x9026. callsys (call_pal 0x83): v0 the number, a0 to a5; v0 the result, a3 not 0 and errno where it failed
(defmach-linux "alpha" (1 3 4 45 450 6 19 10 456 17 20 420)
  :targets ("alpha-sysv")
  :mops "alpha" :machine #x9026 :page 65536 :open-flags (#x200 #x800 #x400 8)
  :trap (#x83 0 0 0) :args (x0 x1 x2 x3 x4) :results (x0 x4 x7) :err :flag)

;; EM_MICROBLAZE 189. brki r14,8: r12 the number, r5 to r10; r3 the result, -errno
(defmach-linux "microblaze" (1 3 4 5 295 6 19 10 301 45 20 265)
  :targets ("microblaze-elf")
  :mops "microblaze" :machine 189 :page 65536
  :trap (#xB9 #xCC 0 8) :args (x0 x1 x2 x3 x4) :results (x7 x7 x8) :err :negative)

;; EM_PARISC 15, EFA_PARISC_1_1 0x210. ble 0x100(%sr2,%r0), the gateway page, and a no-op in its delay slot: r20 the
;; number, r26 down to r21; r28 the result, -errno. The stack grows upwards: at the start r24 is argv, and argc is the
;; word before it
(defmach-linux "hppa32" (1 3 4 5 275 6 19 10 281 45 20 256)
  :targets ("hppa32-sysv")
  :mops "hppa32" :machine 15 :flags #x210 :page 65536 :osabi 3 :argc -4 :open-flags (#x100 #x400 #x200 8)
  :trap (#xE4 0 #x82 0 #x08 0 #x02 #x40) :args (x0 x1 x2 x3 x4) :results (x7 x7 x3) :err :negative)

;; [PPC64ELFV2]: EM_PPC64 21, e_flags 2: the entry is code, not a descriptor. The call is ppc32's
(defmach-linux "ppc64" (1 3 4 5 286 6 19 10 292 45 20 246)
  :targets ("ppc64-elf" "ppc64-elfv2")
  :mops "ppc64" :machine 21 :flags 2 :page 65536
  :trap (#x44 0 0 2 #x7C #x80 0 #x26 #x54 #x84 #x27 #xFE) :args (x0 x1 x2 x3 x4) :results (x1 x2 x7) :err :flag)

;; [SPARC64ABI]: EM_SPARCV9 43. ta 0x6d, else as sparc32; at the start argc is above the stack's bias, 2047, and the 16
;; double words of a register window
(defmach-linux "sparc64" (1 3 4 5 284 6 19 10 290 17 20 257)
  :targets ("sparc64-sysv")
  :mops "sparc64" :machine 43 :page 65536 :argc 2175 :open-flags (#x200 #x800 #x400 8)
  :trap (#x91 #xD0 #x20 #x6D #x92 #x40 0 0) :args (x0 x1 x2 x3 x4) :results (x1 x2 x7) :err :flag)

;; the little-endian "microblaze"
(defmach-linux "microblazeel" (1 3 4 5 295 6 19 10 301 45 20 265)
  :targets ("microblazeel-elf")
  :mops "microblazeel" :machine 189 :page 65536
  :trap (8 0 #xCC #xB9) :args (x0 x1 x2 x3 x4) :results (x7 x7 x8) :err :negative)

;; EM_ALTERA_NIOS2 113. trap 0: r2 the number, r4 to r9; r2 the result, r7 not 0 and errno where it failed
(defmach-linux "nios2" (93 63 64 :none 56 57 :none :none 35 214 172 113 62)
  :targets ("nios2-elf")
  :mops "nios2" :machine 113 :page 4096
  :trap (#x3A #x68 #x3B 0) :args (x0 x1 x2 x3 x4 x5) :results (x0 x4 x7) :err :flag)

;; [HEXABI]: EM_HEXAGON 164, e_flags the architecture, V73. trap0(#1): r6 the number, r0 to r5; r0 the result, -errno
(defmach-linux "hexagon" (93 63 64 :none 56 57 :none :none 35 214 172 113 62)
  :targets ("hexagon-sysv")
  :mops "hexagon" :machine 164 :flags #x73 :page 65536
  :trap (4 #xC0 0 #x54) :args (x0 x1 x2 x3 x4 x5) :results (x1 x1 x7) :err :negative)

;; EM_XTENSA 94. syscall: a2 the number, a6, a3, a4, a5, a8, a9; a2 the result, -errno
(defmach-linux "xtensa" (118 12 13 8 288 9 15 38 291 83 120 245)
  :targets ("xtensa-call0")
  :mops "xtensa" :machine 94
  :trap (0 #x50 0) :args (x0 x1 x2 x3 x4) :results (x0 x0 x7) :err :negative)

;; [TCEABI]: EM_TRICORE 44. No system
(defmach "tricore" :targets ("tricore-eabi") :mops "tricore" :machine 44)

;; [RXABI]: EM_RX 173. No system
(defmach "rx" :targets ("rx-elf") :mops "rx" :machine 173)

;; [LAABI]: EM_LOONGARCH 258, the double-float ABI and object ABI v1. la64's call; Linux for LA32 has a 64-bit time alone
(defmach-linux "la32" (93 63 64 :none 56 57 :none :none 35 214 172 :none 62 403)
  :targets ("loongarch32-ilp32d" "loongarch32-ilp32f" "loongarch32-ilp32s")
  :mops "la32" :machine 258 :flags #x43 :page 65536
  :trap (0 0 #x2B 0) :args (x0 x1 x2 x3 x4 x5) :results (x1 x1 x7) :err :negative)

;; The machines below have no system here (ARC, C-SKY, CRIS, TILE-Gx, IA-64 and others had a Linux: a call's numbers and
;; registers of it are not in the tree yet). e_machine as binutils has it (include/elf/common.h) *(unverified: from memory)*
(defmach "lm32" :targets ("lm32-elf") :mops "lm32" :machine 138)
(defmach "iq2000" :targets ("iq2000-elf") :mops "iq2000" :machine #xFEBA)
(defmach "m32r" :targets ("m32r-elf") :mops "m32r" :machine 88)
(defmach "csky" :targets ("csky-abiv2" "csky-abiv2-hf") :mops "csky" :machine 252)
(defmach "arc" :targets ("arc-elf") :mops "arc" :machine 93)
(defmach "cris" :targets ("cris-elf" "crisv10-elf") :mops "cris" :machine 76)
(defmach "fr" :targets ("fr-elf") :mops "fr" :machine 84)
(defmach "ft32" :targets ("ft32-elf") :mops "ft32" :machine 222)
(defmach "frv" :targets ("frv-elf") :mops "frv" :machine #x5441)
(defmach "v810" :targets ("v810-elf") :mops "v810" :machine 36)
(defmach "mep" :targets ("mep-elf") :mops "mep" :machine #xF00D)
(defmach "crx" :targets ("crx-elf") :mops "crx" :machine 114)
(defmach "mn10300" :targets ("mn10300-elf") :mops "mn10300" :machine 89)
(defmach "nds32" :targets ("nds32le-elf" "nds32le-hf") :mops "nds32" :machine 167)
(defmach "score" :targets ("score-elf") :mops "score" :machine 135)
(defmach "h8300" :targets ("h8300h-elf") :mops "h8300" :machine 47)
(defmach "bfin" :targets ("bfin-elf") :mops "bfin" :machine 106)
(defmach "clipper" :targets ("clipper-elf" "clipper-sysv") :mops "clipper" :machine 127)
(defmach "videocore" :targets ("vc4-elf") :mops "videocore" :machine 137)
(defmach "c6x" :targets ("tic6x-eabi") :mops "c6x" :machine 140)
(defmach "epiphany" :targets ("epiphany-elf") :mops "epiphany" :machine #x1223)
(defmach "tilepro" :targets ("tilepro-sysv") :mops "tilepro" :machine 188)
(defmach "hppa64" :targets ("hppa64-sysv") :mops "hppa64" :machine 15)
(defmach "tilegx" :targets ("tilegx-sysv") :mops "tilegx" :machine 191)
(defmach "ia64" :targets ("ia64-sysv") :mops "ia64" :machine 50)
(defmach "vax" :targets ("vax-bsd") :mops "vax" :machine 75)
(defmach "ns32k" :targets ("ns32k-elf" "ns32k-bsd") :mops "ns32k" :machine 97)
;; no e_machine was given to these: EM_NONE
(defmach "amd29k" :targets ("amd29k-elf") :mops "amd29k" :machine 0)
(defmach "cy180" :targets ("cy180-nosve") :mops "cy180" :machine 0)
(defmach "cy200" :targets ("cy200-vsos") :mops "cy200" :machine 0)
