;;;; board.lisp - QEMU's LoongArch virt board: a kernel booted from an ELF64 image, and the board's devices as it sees them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The kernel is made here: an ELF64 with one segment at 200000h, its entry a virtual address of a direct map window.
;;;; It prints on the first UART, waits in IDLE for that UART's interrupt, and powers off through the GED. Then the
;;;; board is read as the processor's accesses do. Expected values: [QEMU] include/hw/loongarch/virt.h and
;;;; hw/loongarch/virt.c for the map and the IOCSRs, hw/loongarch/boot.c for what the kernel gets.

(in-package :sys.virt.loong)

(declaim (type u32 *fails*))
(defparameter *fails* 0)

(defun chk (what got want)
  (declare (type u64 got want))
  (host-write-string (if (= got want) "ok " "FAIL ")) (host-write-string what) (host-write-string ": ")
  (host-write-hex got 2)
  (unless (= got want)
    (host-write-string " want ") (host-write-hex want 2)
    (setq *fails* (+ *fails* 1)))
  (host-newline))

(defmacro put-asm (ea &rest lines)
  "the instructions LINES at flat EA -> their bytes"
  `(let ((ea ,ea))
     (declare (type u32 ea))
     (put-words ea ,@(mapcar (lambda (l) (if (stringp l) (la-asm l) l)) lines))
     ,(* 4 (length lines))))

(defun make-kernel ()
  "an ELF64 for LoongArch in the staging area: its file header, one program header, the code at 1000h"
  (let ((k (stage-alloc 8192)))
    (declare (type u32 k))
    (guest-zero k 8192)
    (put32 k #x464C457F) (put32 (+ k 4) #x00010102)
    (put32 (+ k 16) (logior 2 (ash 258 16))) (put32 (+ k 20) 1)
    (put64 (+ k 24) #x9000000000200000)                   ; the entry, in a window
    (put64 (+ k 32) 64)
    (put32 (+ k 52) (logior 64 (ash 56 16))) (put32 (+ k 56) 1)
    (put32 (+ k 64) 1)                                    ; PT_LOAD
    (put64 (+ k 72) #x1000) (put64 (+ k 80) #x9000000000200000) (put64 (+ k 88) #x200000)
    (put64 (+ k 96) #x400) (put64 (+ k 104) #x1000)
    (put-asm (+ k #x1000)
      "lu12i.w $r12, 0x1fe00"                             ; the UART: 1FE001E0h
      "ori $r12, $r12, 0x1e0"
      "addi.w $r13, $r0, 0x4f"                            ; "OK", LF
      "st.b $r13, $r12, 0"
      "addi.w $r13, $r0, 0x4b"
      "st.b $r13, $r12, 0"
      "addi.w $r13, $r0, 10"
      "st.b $r13, $r12, 0"
      ;; the UART's input 2: vector 2 of the extended controller, its line 0, the core's interrupt 2
      "lu12i.w $r14, 0x10000"
      "addi.w $r13, $r0, 2"
      "st.b $r13, $r14, 0x202"                            ; the vector of input 2 (HTMSI vector, 200h + 2)
      "addi.d $r13, $r0, -5"
      "st.d $r13, $r14, 0x20"                             ; the PIC's mask: input 2 open
      "lu12i.w $r15, 1"
      "ori $r15, $r15, 0x600"                             ; EIOINTC's enable, 1600h
      "addi.w $r13, $r0, 4"
      "iocsrwr.w $r13, $r15"
      "addi.w $r13, $r0, 4"
      "csrwr $r13, 4"                                     ; ECFG: interrupt 2
      "addi.w $r13, $r0, 2"
      "st.b $r13, $r12, 1"                                ; IER: THR empty
      "idle 0"
      "csrrd $r16, 5"                                     ; ESTAT
      "lu12i.w $r14, 0x100e0"
      "addi.w $r13, $r0, 0x34"
      "st.b $r13, $r14, 0x1c")                            ; S5, SLP_EN
    (setq *kernel* k *kernel-size* 8192))
  nil)

(defun r (n) (declare (type u32 n)) (aref (loongarch-r *cpu*) n))

(define-entry main "main" ()
  (setq *ram-size* #x20000000)
  (make-kernel)
  (let ((text (stage-alloc 64)))
    (declare (type u32 text))
    (put-literal text "console=ttyS0")
    (la-virt-set-append text 13))
  (chk "boot" (wrap 32 (la-virt-boot)) (wrap 32 fmt-ok))
  (chk "pc at reset" (loongarch-pc *cpu*) #x1C000000)
  (chk "the run ends" (la-virt-run-slice 100000) +stop-exit+)
  (chk "a0" (r 4) 1) (chk "a1" (r 5) 0) (chk "a2" (r 6) #x10000)
  (chk "ESTAT: interrupt 2" (r 16) 4)
  (chk "fewer instructions than ticks" (if (<= *insns* *cycles*) 1 0) 1)
  ;; what the kernel gets
  (chk "the command line" (la-virt-peek32 0) #x736E6F63)
  (chk "the system table" (la-virt-peek32 #x10000) #x20494249)
  (chk "the tree's magic" (bswap 32 (la-virt-peek32 #x100000)) #xD00DFEED)
  ;; the map
  (setf (loongarch-exc *cpu*) 0)
  (isa.loongarch:la-phys-write32 #x8FFFFFFC #x12345678)
  (chk "high RAM's last word" (isa.loongarch:la-phys-read32 #x8FFFFFFC) #x12345678)
  (chk "no fault" (loongarch-exc *cpu*) 0)
  (isa.loongarch:la-phys-read32 #x90000000)
  (chk "after RAM: ADEM" (loongarch-exc *cpu*) isa.loongarch::+exc-adem+)
  (setf (loongarch-exc *cpu*) 0)
  (isa.loongarch:la-phys-read32 #x15000000)
  (chk "a hole: ADEM" (loongarch-exc *cpu*) isa.loongarch::+exc-adem+)
  (setf (loongarch-exc *cpu*) 0)
  (chk "PIC identity" (ash (isa.loongarch:la-phys-read64 #x10000000) -48) #x1F)
  (chk "PCI 0:0.0" (isa.loongarch:la-phys-read32 #x20000000) #x00081B36)
  (chk "PCI 0:2.0, virtio-rng" (isa.loongarch:la-phys-read32 #x20010000) #x10441AF4)
  (chk "PCI 0:3.0, nothing" (isa.loongarch:la-phys-read32 #x20018000) #xFFFFFFFF)
  (chk "PCI memory, nothing" (isa.loongarch:la-phys-read16 #x40000002) #xFFFF)
  ;; fw_cfg: the signature, and etc/memmap by the directory's one file
  (isa.loongarch:la-phys-write16 #x1E020008 0)
  (chk "fw_cfg item 0" (isa.loongarch:la-phys-read32 #x1E020000) #x554D4551)
  (isa.loongarch:la-phys-write16 #x1E020008 #x1900)
  (chk "fw_cfg files" (isa.loongarch:la-phys-read32 #x1E020000) #x01000000)
  (chk "its size" (bswap 32 (isa.loongarch:la-phys-read32 #x1E020000)) 48)
  (isa.loongarch:la-phys-read32 #x1E020000)
  (chk "its name" (isa.loongarch:la-phys-read64 #x1E020000) #x6D6D656D2F637465)
  ;; the IOCSRs
  (chk "IOCSR 0, version" (isa.loongarch:la-iocsr-read 0 4) #x11)
  (chk "IOCSR 8, features" (isa.loongarch:la-iocsr-read 8 4) #x1C)
  (chk "IOCSR 10h, vendor" (isa.loongarch:la-iocsr-read #x10 8) #x6E6F73676E6F6F4C)
  (chk "IOCSR 20h, name" (isa.loongarch:la-iocsr-read #x20 8) #x303030354133)
  (chk "IOCSR 420h, EXTIOI on" (isa.loongarch:la-iocsr-read #x420 8) (ash 1 48))
  ;; an IPI to core 0: the request, the core's interrupt 12
  (isa.loongarch:la-iocsr-write #x1004 4 #xFFFFFFFF)
  (isa.loongarch:la-iocsr-write #x1040 4 5)
  (chk "IPI status" (isa.loongarch:la-iocsr-read #x1000 4) 32)
  (chk "ESTAT.IS 12" (ldb (byte 1 12) (isa.loongarch::la-csr-read *cpu* 5)) 1)
  (isa.loongarch:la-iocsr-write #x100C 4 32)
  (chk "IPI cleared" (ldb (byte 1 12) (isa.loongarch::la-csr-read *cpu* 5)) 0)
  ;; a mail to core 0's box 1, its low byte kept
  (isa.loongarch:la-iocsr-write #x1048 8 (logior (ash #xCAFEF00D 32) (ash 1 27) (ash 2 2) (ash 1 31)))
  (chk "the mail box" (isa.loongarch:la-iocsr-read #x1028 4) #xCAFEF000)
  ;; a message with vector 40
  (isa.loongarch:la-iocsr-write #x1604 4 #x100)
  (isa.loongarch:la-phys-write32 #x2FF00000 40)
  (chk "MSI vector 40 in service" (isa.loongarch:la-iocsr-read #x1804 4) #x100)
  (host-write-string (if (= *fails* 0) "PASS" "FAIL")) (host-write-string " virt/loong") (host-newline)
  (if (= *fails* 0) 0 1))

#-ctil (main)
