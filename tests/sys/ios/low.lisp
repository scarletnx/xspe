;;;; low.lisp - end-to-end AArch64 EL0 guest test for Apple iOS (evaluated & lowered to C).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Runs real AArch64 EL0 instructions that read TPIDRRO_EL0 & Darwin TSD slot 0,
;;;; invoke Mach traps (mach_reply_port, mach_thread_self, mach_task_self, mach_absolute_time)
;;;; and BSD syscalls (getpid, bsdthread_register, mmap/munmap, write) via svc #0x80,
;;;; call a bound libSystem _puts stub, check x18 preservation, and exit(0).

(in-package :sys.ios)

(defparameter *ios-test-code*
  (make-array 56 :element-type '(unsigned-byte 32)
    :initial-contents
    '(;; X19 = 0x0000000100004000 (__DATA results page)
      #xD2880013  ; MOVZ X19, #0x4000
      #xF2C00033  ; MOVK X19, #0x0001, LSL #32
      ;; Read Darwin TLS TPIDRRO_EL0 -> X20, load TSD slot 0 -> X21
      #xD53BD074  ; MRS  X20, TPIDRRO_EL0
      #xF9400295  ; LDR  X21, [X20, #0]
      #xEB15029F  ; CMP  X20, X21
      #x54000081  ; B.NE +16 (skip ok marker)
      #xD28C8028  ; MOVZ X8, #0x6401
      #xF2A20B48  ; MOVK X8, #0x105A, LSL #16 -> 0x105A6401
      #xB9000268  ; STR  W8, [X19, #0x00]
      ;; Mach trap -26: mach_reply_port -> [X19, #0x04]
      #x92800330  ; MOVN X16, #25 (-26)
      #xD4001001  ; SVC  #0x80
      #xB9000660  ; STR  W0, [X19, #0x04]
      ;; Mach trap -27: mach_thread_self -> [X19, #0x08]
      #x92800350  ; MOVN X16, #26 (-27)
      #xD4001001  ; SVC  #0x80
      #xB9000A60  ; STR  W0, [X19, #0x08]
      ;; Mach trap -28: mach_task_self -> [X19, #0x0C]
      #x92800370  ; MOVN X16, #27 (-28)
      #xD4001001  ; SVC  #0x80
      #xB9000E60  ; STR  W0, [X19, #0x0C]
      ;; Mach trap -3: mach_absolute_time -> [X19, #0x10]
      #x92800050  ; MOVN X16, #2 (-3)
      #xD4001001  ; SVC  #0x80
      #xB9001260  ; STR  W0, [X19, #0x10]
      ;; BSD 20: getpid -> [X19, #0x14]
      #xD2800290  ; MOVZ X16, #20
      #xD4001001  ; SVC  #0x80
      #xB9001660  ; STR  W0, [X19, #0x14]
      ;; BSD 366: bsdthread_register
      #xD2802DD0  ; MOVZ X16, #366
      #xD4001001  ; SVC  #0x80
      ;; BSD 197: mmap(0, 0x4000, 3, 0x1002) -> write 0xCAFEBABE, read back, munmap
      #xD2800000  ; MOVZ X0, #0
      #xD2880001  ; MOVZ X1, #0x4000
      #xD2800062  ; MOVZ X2, #3
      #xD2820043  ; MOVZ X3, #0x1002
      #xD28018B0  ; MOVZ X16, #197
      #xD4001001  ; SVC  #0x80
      #xAA0003F6  ; MOV  X22, X0
      #xD29757C8  ; MOVZ X8, #0xBABE
      #xF2B95FC8  ; MOVK X8, #0xCAFE, LSL #16 -> 0xCAFEBABE
      #xB90002C8  ; STR  W8, [X22, #0]
      #xB94002C9  ; LDR  W9, [X22, #0]
      #xB9001A69  ; STR  W9, [X19, #0x18]
      #xAA1603E0  ; MOV  X0, X22
      #xD2880001  ; MOVZ X1, #0x4000
      #xD2800930  ; MOVZ X16, #73 (munmap)
      #xD4001001  ; SVC  #0x80
      ;; BSD 4: write(1, 0x100002000, 10) -> "Hello iOS\n"
      #xD2800020  ; MOVZ X0, #1
      #xD2840001  ; MOVZ X1, #0x2000
      #xF2C00021  ; MOVK X1, #0x0001, LSL #32
      #xD2800142  ; MOVZ X2, #10
      #xD2800090  ; MOVZ X16, #4
      #xD4001001  ; SVC  #0x80
      ;; Verify x18 preserved == TPIDRRO_EL0 (X20) -> store 0x600D600D at [X19, #0x1C]
      #xEB14025F  ; CMP  X18, X20
      #x54000081  ; B.NE +16
      #xD28C01A8  ; MOVZ X8, #0x600D
      #xF2AC01A8  ; MOVK X8, #0x600D, LSL #16
      #xB9001E68  ; STR  W8, [X19, #0x1C]
      ;; BSD 1: exit(0)
      #xD2800000  ; MOVZ X0, #0
      #xD2800030  ; MOVZ X16, #1
      #xD4001001))) ; SVC #0x80

(declaim (type (simple-array (unsigned-byte 32) (56)) *ios-test-code*))

(define-entry main "main" ()
  (ios-reset)
  (dotimes (i 56)
    (ios-w32 (wrap 64 (+ +default-image-base+ (* i 4))) (aref *ios-test-code* i)))
  ;; Write "Hello iOS\n" at 0x100002000
  (let ((msg-va #x100002000))
    (declare (type u64 msg-va))
    (ios-w8 (+ msg-va 0) 72)  ; H
    (ios-w8 (+ msg-va 1) 101) ; e
    (ios-w8 (+ msg-va 2) 108) ; l
    (ios-w8 (+ msg-va 3) 108) ; l
    (ios-w8 (+ msg-va 4) 111) ; o
    (ios-w8 (+ msg-va 5) 32)  ; ' '
    (ios-w8 (+ msg-va 6) 105) ; i
    (ios-w8 (+ msg-va 7) 79)  ; O
    (ios-w8 (+ msg-va 8) 83)  ; S
    (ios-w8 (+ msg-va 9) 10)) ; \n
  (setq *ios-entry* +default-image-base+
        *ios-sp* +stack-top+)
  (ios-boot)
  (setq *insn-limit* 1000 *frame-limit* 2)
  (ios-run)
  (ios-flush-console)
  (say 0 "ios: stop " (udec *ios-stop*) " exit " (udec *exit-code*)
       " bsd " (udec *bsd-calls*) " mach " (udec *mach-calls*)
       " insns " (udec *insns*))
  (say 0 "tls " (hex (ios-peek32 #x4000) 8)
       " ports " (hex (ios-peek32 #x4004) 4)
       " " (hex (ios-peek32 #x4008) 4)
       " " (hex (ios-peek32 #x400C) 4)
       " tick " (udec (ios-peek32 #x4010)))
  (say 0 "pid " (udec (ios-peek32 #x4014))
       " mmap " (hex (ios-peek32 #x4018) 8)
       " x18 " (hex (ios-peek32 #x401C) 8))
  0)
