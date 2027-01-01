;;;; dev.lisp - unit tests for Apple iOS AArch64 EL0 HLE: wide mem, Darwin TLS, BSD/Mach svc #0x80,
;;;;            libSystem HLE stubs, Mach-O 64-bit & LC_DYLD_CHAINED_FIXUPS loader, and clean refusals.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ios)

(defparameter *fail* 0)
(defun chk (name got want)
  (unless (= got want)
    (format t "FAIL ~A: got ~X want ~X~%" name got want)
    (incf *fail*)))

(defun st-w32 (a v) (mem-write 32 a v :le))
(defun st-w64 (a v) (mem-write 64 a v :le))
(defun st-w16 (a v) (mem-write 16 a v :le))
(defun st-str (a s)
  (dotimes (i (length s))
    (mem-write 8 (+ a i) (char-code (char s i))))
  (mem-write 8 (+ a (length s)) 0))

(defun run-dev-tests ()
  (ios-reset)
  (ios-boot)

  ;; 1. 39-bit wide memory & Darwin TLS (TPIDRRO_EL0 & x18)
  (ios-w64 #x100004000 #x1122334455667788)
  (chk "wmem-r64" (ios-r64 #x100004000) #x1122334455667788)
  (chk "wmem-peek32" (ios-peek32 #x4000) #x55667788)
  (chk "tls-tpidrro" (a64-tpidrro *cpu*) +tls-base+)
  (chk "tls-slot0-self" (ios-r64 +tls-base+) +tls-base+)
  (chk "tls-slot2-reply" (ios-r64 (+ +tls-base+ #x10)) +mach-reply-port+)
  (chk "tls-slot3-thread" (ios-r64 (+ +tls-base+ #x18)) +mach-thread-self+)
  (chk "x18-init" (aref (a64-x *cpu*) 18) +tls-base+)

  ;; 2. Darwin BSD syscalls via darwin-syscall
  ;; getpid (20)
  (setf (aref (a64-x *cpu*) 16) 20)
  (darwin-syscall *cpu*)
  (chk "bsd-getpid" (aref (a64-x *cpu*) 0) 1000)
  (chk "bsd-getpid-c0" (logand (a64-nzcv *cpu*) 2) 0)

  ;; bsdthread_register (366)
  (setf (aref (a64-x *cpu*) 16) 366
        (aref (a64-x *cpu*) 0) #x100001234
        (aref (a64-x *cpu*) 1) #x100005678
        (aref (a64-x *cpu*) 5) #x20)
  (darwin-syscall *cpu*)
  (chk "bsd-threadreg-rc" (aref (a64-x *cpu*) 0) 0)
  (chk "bsd-threadreg-flag" *bsdthread-registered* 1)

  ;; gettimeofday (116) — live host epoch via GET-UNIVERSAL-TIME, then deterministic override
  (setq *now* 24000000) ; 1.000000 s
  (setq *hle-unix-epoch* 0)
  (setf (aref (a64-x *cpu*) 16) 116
        (aref (a64-x *cpu*) 0) #x100005000
        (aref (a64-x *cpu*) 1) 0)
  (darwin-syscall *cpu*)
  (chk "bsd-gtod-rc" (aref (a64-x *cpu*) 0) 0)
  (chk "bsd-gtod-live" (if (>= (ios-r64 #x100005000) +unix-deterministic-epoch+) 1 0) 1)
  (chk "bsd-gtod-usec" (ios-r32 #x100005008) 0)
  (setq *hle-unix-epoch* 1700000000)
  (setf (aref (a64-x *cpu*) 16) 116
        (aref (a64-x *cpu*) 0) #x100005000
        (aref (a64-x *cpu*) 1) 0)
  (darwin-syscall *cpu*)
  (chk "bsd-gtod-sec" (ios-r64 #x100005000) 1700000001)
  (setq *hle-unix-epoch* 0)

  ;; mmap (197) + munmap (73)
  (setf (aref (a64-x *cpu*) 16) 197
        (aref (a64-x *cpu*) 0) 0
        (aref (a64-x *cpu*) 1) #x4000
        (aref (a64-x *cpu*) 2) 3
        (aref (a64-x *cpu*) 3) #x1002)
  (darwin-syscall *cpu*)
  (let ((va (aref (a64-x *cpu*) 0)))
    (chk "bsd-mmap-base" va +mmap-base+)
    (chk "bsd-mmap-cnt1" *mmap-count* 1)
    (setf (aref (a64-x *cpu*) 16) 73
          (aref (a64-x *cpu*) 0) va
          (aref (a64-x *cpu*) 1) #x4000)
    (darwin-syscall *cpu*)
    (chk "bsd-munmap-rc" (aref (a64-x *cpu*) 0) 0)
    (chk "bsd-munmap-cnt0" *mmap-count* 0))

  ;; write(1, "OK", 2) & read(0) & read(99 -> EBADF with C=1)
  (ios-w8 #x100005100 (char-code #\O))
  (ios-w8 #x100005101 (char-code #\K))
  (setf (aref (a64-x *cpu*) 16) 4
        (aref (a64-x *cpu*) 0) 1
        (aref (a64-x *cpu*) 1) #x100005100
        (aref (a64-x *cpu*) 2) 2)
  (darwin-syscall *cpu*)
  (chk "bsd-write-rc" (aref (a64-x *cpu*) 0) 2)
  (chk "bsd-write-len" *console-len* 2)
  (chk "bsd-write-b0" (aref *console-buf* 0) (char-code #\O))
  (chk "bsd-write-b1" (aref *console-buf* 1) (char-code #\K))
  (setf (aref (a64-x *cpu*) 16) 3 (aref (a64-x *cpu*) 0) 0)
  (darwin-syscall *cpu*)
  (chk "bsd-read-stdin" (aref (a64-x *cpu*) 0) 0)
  (setf (aref (a64-x *cpu*) 16) 3 (aref (a64-x *cpu*) 0) 99)
  (darwin-syscall *cpu*)
  (chk "bsd-read-ebadf" (aref (a64-x *cpu*) 0) 9)
  (chk "bsd-read-c1" (logand (a64-nzcv *cpu*) 2) 2)

  ;; 3. Darwin Mach traps (negative X16)
  (setf (aref (a64-x *cpu*) 16) (logand -26 #xFFFFFFFFFFFFFFFF))
  (darwin-syscall *cpu*)
  (chk "mach-reply-port" (aref (a64-x *cpu*) 0) +mach-reply-port+)
  (setf (aref (a64-x *cpu*) 16) (logand -27 #xFFFFFFFFFFFFFFFF))
  (darwin-syscall *cpu*)
  (chk "mach-thread-self" (aref (a64-x *cpu*) 0) +mach-thread-self+)
  (setf (aref (a64-x *cpu*) 16) (logand -28 #xFFFFFFFFFFFFFFFF))
  (darwin-syscall *cpu*)
  (chk "mach-task-self" (aref (a64-x *cpu*) 0) +mach-task-self+)
  (setf (aref (a64-x *cpu*) 16) (logand -3 #xFFFFFFFFFFFFFFFF))
  (darwin-syscall *cpu*)
  (chk "mach-abstime" (aref (a64-x *cpu*) 0) 24000000)
  (setf (aref (a64-x *cpu*) 16) (logand -89 #xFFFFFFFFFFFFFFFF)
        (aref (a64-x *cpu*) 0) #x100005200)
  (darwin-syscall *cpu*)
  (chk "mach-tb-numer" (ios-r32 #x100005200) 125)
  (chk "mach-tb-denom" (ios-r32 #x100005204) 3)

  ;; x18 must be preserved across all BSD/Mach calls
  (chk "x18-preserved" (aref (a64-x *cpu*) 18) +tls-base+)

  ;; 4. libSystem HLE stubs (malloc, memset, memcpy, free)
  (setf (aref (a64-x *cpu*) 0) 32)
  (libsystem-call *cpu* +stub-malloc+)
  (let ((p1 (aref (a64-x *cpu*) 0)))
    (chk "libsys-malloc-p1" p1 +heap-base+)
    (setf (aref (a64-x *cpu*) 0) p1 (aref (a64-x *cpu*) 1) #xAB (aref (a64-x *cpu*) 2) 16)
    (libsystem-call *cpu* +stub-memset+)
    (chk "libsys-memset" (ios-r32 p1) #xABABABAB)
    (setf (aref (a64-x *cpu*) 0) 32)
    (libsystem-call *cpu* +stub-malloc+)
    (let ((p2 (aref (a64-x *cpu*) 0)))
      (setf (aref (a64-x *cpu*) 0) p2 (aref (a64-x *cpu*) 1) p1 (aref (a64-x *cpu*) 2) 16)
      (libsystem-call *cpu* +stub-memcpy+)
      (chk "libsys-memcpy" (ios-r32 p2) #xABABABAB)
      (setf (aref (a64-x *cpu*) 0) p1)
      (libsystem-call *cpu* +stub-free+)
      (chk "libsys-free-cnt" *free-count* 1)))

  ;; 5. Mach-O clean refusals (Fat, 32-bit, non-ARM64, FairPlay encrypted)
  (let ((st #x02000000))
    (st-w32 st +fat-cigam+)
    (chk "refuse-fat" (ios-load-bytes st 64) fmt-e-unsupported)
    (st-w32 st +mh-magic-32+)
    (chk "refuse-32bit" (ios-load-bytes st 64) fmt-e-unsupported)
    (st-w32 st +mh-magic-64+)
    (st-w32 (+ st 4) #x01000007) ; CPU_TYPE_X86_64
    (chk "refuse-x86_64" (ios-load-bytes st 64) fmt-e-unsupported)
    ;; Encrypted Mach-O (LC_ENCRYPTION_INFO_64 with cryptid=1)
    (st-w32 st +mh-magic-64+)
    (st-w32 (+ st 4) +cpu-type-arm64+)
    (st-w32 (+ st 16) 1)  ; ncmds=1
    (st-w32 (+ st 20) 24) ; sizeofcmds=24
    (st-w32 (+ st 32) +lc-encryption-info-64+)
    (st-w32 (+ st 36) 24)
    (st-w32 (+ st 48) 1)  ; cryptid=1
    (chk "refuse-encrypted" (ios-load-bytes st 64) fmt-e-unsupported))

  ;; 6. Mach-O 64-bit LC_UNIXTHREAD entry parsing
  (let ((st #x02010000))
    (dotimes (i 512) (mem-write 8 (+ st i) 0))
    (st-w32 st +mh-magic-64+)
    (st-w32 (+ st 4) +cpu-type-arm64+)
    (st-w32 (+ st 16) 1)
    (st-w32 (+ st 20) 288)
    (st-w32 (+ st 32) +lc-unixthread+)
    (st-w32 (+ st 36) 288)
    (st-w32 (+ st 40) +arm-thread-state64+)
    (st-w32 (+ st 44) 68)
    (st-w64 (+ st 32 16 (* 31 8)) #x0000007E00000000) ; SP
    (st-w64 (+ st 32 16 (* 32 8)) #x0000000100001000) ; PC
    (chk "load-unixthread" (ios-load-bytes st 512) fmt-ok)
    (chk "unixthread-pc" *ios-entry* #x0000000100001000)
    (chk "unixthread-sp" *ios-sp* #x0000007E00000000))

  ;; 7. Mach-O 64-bit with LC_SEGMENT_64 + LC_MAIN + LC_DYLD_CHAINED_FIXUPS (rebase + bind)
  (let ((st #x02020000))
    (dotimes (i #x400) (mem-write 8 (+ st i) 0))
    ;; Header: 4 load commands: __TEXT (72), __DATA (72), LC_MAIN (24), LC_DYLD_CHAINED_FIXUPS (16) = 184 bytes
    (st-w32 st +mh-magic-64+)
    (st-w32 (+ st 4) +cpu-type-arm64+)
    (st-w32 (+ st 16) 4)
    (st-w32 (+ st 20) 184)
    ;; LC_SEGMENT_64 __TEXT at +32 (fileoff=0, filesize=0x200, vmaddr=0x100000000, vmsize=0x200)
    (let ((p (+ st 32)))
      (st-w32 p +lc-segment-64+) (st-w32 (+ p 4) 72)
      (st-w64 (+ p 24) #x100000000) (st-w64 (+ p 32) #x200)
      (st-w64 (+ p 40) 0) (st-w64 (+ p 48) #x200) (st-w32 (+ p 60) 5))
    ;; LC_SEGMENT_64 __DATA at +104 (fileoff=0x200, filesize=0x100, vmaddr=0x100004000, vmsize=0x100)
    (let ((p (+ st 104)))
      (st-w32 p +lc-segment-64+) (st-w32 (+ p 4) 72)
      (st-w64 (+ p 24) #x100004000) (st-w64 (+ p 32) #x100)
      (st-w64 (+ p 40) #x200) (st-w64 (+ p 48) #x100) (st-w32 (+ p 60) 3))
    ;; LC_MAIN at +176 (entryoff=0x180)
    (let ((p (+ st 176)))
      (st-w32 p +lc-main+) (st-w32 (+ p 4) 24) (st-w64 (+ p 8) #x180))
    ;; LC_DYLD_CHAINED_FIXUPS at +200 (dataoff=0x300, datasize=0x100)
    (let ((p (+ st 200)))
      (st-w32 p +lc-dyld-chained-fixups+) (st-w32 (+ p 4) 16)
      (st-w32 (+ p 8) #x300) (st-w32 (+ p 12) #x100))
    ;; __DATA chain at fileoff 0x200 (vmaddr 0x100004000):
    ;; slot 0 (+0x00): rebase (bind=0, next=2 -> +8 bytes, target=0x180)
    (st-w64 (+ st #x200) (logior (ash 2 51) #x180))
    ;; slot 1 (+0x08): bind (bind=1, next=0, ordinal=0 -> "_puts")
    (st-w64 (+ st #x208) (ash 1 63))
    ;; Chained fixups blob at fileoff 0x300:
    (let ((f (+ st #x300)))
      (st-w32 (+ f 0) 0)     ; fixups_version = 0
      (st-w32 (+ f 4) 32)    ; starts_offset = 32
      (st-w32 (+ f 8) 96)    ; imports_offset = 96
      (st-w32 (+ f 12) 112)  ; symbols_offset = 112
      (st-w32 (+ f 16) 1)    ; imports_count = 1
      (st-w32 (+ f 20) 1)    ; DYLD_CHAINED_IMPORT
      (st-w32 (+ f 24) 0)    ; uncompressed symbols
      ;; starts_in_image at +32: seg_count=2, seg[0]=0, seg[1]=16
      (st-w32 (+ f 32) 2)
      (st-w32 (+ f 36) 0)
      (st-w32 (+ f 40) 16)
      ;; starts_in_segment at +48:
      (st-w32 (+ f 48) 24)     ; size
      (st-w16 (+ f 52) #x4000) ; page_size
      (st-w16 (+ f 54) +dyld-chained-ptr-64-offset+)
      (st-w64 (+ f 56) #x4000) ; segment_offset from __TEXT
      (st-w16 (+ f 68) 1)      ; page_count = 1
      (st-w16 (+ f 70) 0)      ; page_start[0] = 0
      ;; imports[0] at +96: name_offset=0 (bits 31:9)
      (st-w32 (+ f 96) 0)
      ;; symbols at +112: "_puts\0"
      (st-str (+ f 112) "_puts"))
    (chk "load-macho64" (ios-load-bytes st #x400) fmt-ok)
    (chk "macho-entry" *ios-entry* #x100000180)
    (chk "macho-rebases" *ios-rebases* 1)
    (chk "macho-binds" *ios-binds* 1)
    (chk "fixup-rebased" (ios-r64 #x100004000) #x100000180)
    (chk "fixup-bound-puts" (ios-r64 #x100004008) (ios-stub-addr +stub-puts+)))

  (format t "ios_dev: ~D failures~%" *fail*))

(run-dev-tests)
