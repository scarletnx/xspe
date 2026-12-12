;;;; darwin.lisp - Darwin/XNU ARM64 svc #0x80 BSD/Mach syscall dispatch, TLS (TPIDRRO_EL0) & libSystem HLE.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ios)

;; Mach port names (deterministic non-zero send-right names)
(defconstant +mach-reply-port+  #x00000103)
(defconstant +mach-thread-self+ #x00000203)
(defconstant +mach-task-self+   #x00000303)
(defconstant +mach-host-self+   #x00000403)

;; Darwin BSD errno values
(defconstant +ebadf+  9)
(defconstant +enomem+ 12)
(defconstant +einval+ 22)
(defconstant +enosys+ 78)

;; BSD syscall numbers (XNU bsd/kern/syscalls.master)
(defconstant +sys-exit+               1)
(defconstant +sys-read+               3)
(defconstant +sys-write+              4)
(defconstant +sys-getpid+            20)
(defconstant +sys-munmap+            73)
(defconstant +sys-gettimeofday+     116)
(defconstant +sys-mmap+             197)
(defconstant +sys-bsdthread-reg+    366)
(defconstant +sys-thread-selfid+    372)

;; Mach trap magnitudes (negative X16; XNU osfmk/arm64/sleh.c & osfmk/kern/syscall_sw.c)
(defconstant +trap-mach-abstime+      3)  ; -3  MACH_ARM_TRAP_ABSTIME
(defconstant +trap-mach-conttime+     4)  ; -4  MACH_ARM_TRAP_CONTTIME
(defconstant +trap-mach-reply-port+  26)  ; -26 _kernelrpc_mach_reply_port
(defconstant +trap-mach-thread-self+ 27)  ; -27 thread_self_trap
(defconstant +trap-mach-task-self+   28)  ; -28 task_self_trap
(defconstant +trap-mach-host-self+   29)  ; -29 host_self_trap
(defconstant +trap-mach-timebase+    89)  ; -89 mach_timebase_info_trap

;; libSystem HLE symbol stub IDs (each stub at +stub-base+ + id*8: SVC #(#x1000+id); RET)
(defconstant +stub-unresolved+   0)
(defconstant +stub-puts+         1)
(defconstant +stub-write+        2)
(defconstant +stub-malloc+       3)
(defconstant +stub-calloc+       4)
(defconstant +stub-free+         5)
(defconstant +stub-memcpy+       6)
(defconstant +stub-memset+       7)
(defconstant +stub-exit+         8)
(defconstant +stub-mach-abstime+ 9)
(defconstant +stub-getpid+      10)
(defconstant +stub-pthread-self+ 11)
(defconstant +stub-count+       12)

;; mmap tracking table (64 active anonymous regions)
(defconstant +max-mmaps+ 64)

(declaim (type u32 *ios-pid* *bsd-calls* *mach-calls* *libsys-calls* *unhandled-syscalls*
                   *bsdthread-registered* *mmap-count* *free-count* *console-len*)
         (type u64 *heap-ptr* *mmap-ptr* *bsdthread-start* *bsdthread-wq* *bsdthread-tsd-off*)
         (type (simple-array (unsigned-byte 64) (64)) *mmap-va* *mmap-len*)
         (type (simple-array (unsigned-byte 8) (1024)) *console-buf*))

(defparameter *ios-pid* 1000)
(defparameter *bsd-calls* 0)
(defparameter *mach-calls* 0)
(defparameter *libsys-calls* 0)
(defparameter *unhandled-syscalls* 0)
(defparameter *bsdthread-registered* 0)
(defparameter *bsdthread-start* 0)
(defparameter *bsdthread-wq* 0)
(defparameter *bsdthread-tsd-off* 0)
(defparameter *heap-ptr* +heap-base+)
(defparameter *mmap-ptr* +mmap-base+)
(defparameter *mmap-count* 0)
(defparameter *free-count* 0)
(defparameter *console-len* 0)
(defparameter *mmap-va*  (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mmap-len* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *console-buf* (make-array 1024 :element-type '(unsigned-byte 8) :initial-element 0))

(defun darwin-reset ()
  (setq *ios-pid* 1000
        *bsd-calls* 0
        *mach-calls* 0
        *libsys-calls* 0
        *unhandled-syscalls* 0
        *bsdthread-registered* 0
        *bsdthread-start* 0
        *bsdthread-wq* 0
        *bsdthread-tsd-off* 0
        *heap-ptr* +heap-base+
        *mmap-ptr* +mmap-base+
        *mmap-count* 0
        *free-count* 0
        *console-len* 0)
  (dotimes (i +max-mmaps+)
    (setf (aref *mmap-va* i) 0
          (aref *mmap-len* i) 0))
  (dotimes (i 1024)
    (setf (aref *console-buf* i) 0))
  nil)

(defun ios-stub-addr (id)
  "Return the guest virtual address of libSystem HLE trampoline ID."
  (declare (type u32 id))
  (wrap 64 (+ +stub-base+ (* id 8))))

(defun ios-install-stubs ()
  "Populate libSystem HLE trampolines at +stub-base+ and exit thunk at +exit-thunk+."
  (dotimes (id +stub-count+)
    (let* ((va (ios-stub-addr id))
           (imm (if (= id +stub-unresolved+) #x1FFF (+ #x1000 id)))
           (svc-insn (logior #xD4000001 (ash imm 5))))
      (declare (type u64 va) (type u32 imm svc-insn))
      (ios-w32 va svc-insn)
      (ios-w32 (wrap 64 (+ va 4)) #xD65F03C0))) ; RET
  ;; Default return thunk for main(): MOVZ X16, #1; SVC #0x80
  (ios-w32 +exit-thunk+ #xD2800030)            ; MOVZ X16, #1 (BSD exit)
  (ios-w32 (wrap 64 (+ +exit-thunk+ 4)) #xD4001001) ; SVC #0x80
  nil)

(defun ios-tls-init (cpu)
  "Initialise Darwin ARM64 TLS page (TPIDRRO_EL0 TSD slots) and preserve x18 platform register."
  (declare (type a64 cpu))
  ;; Clear first 512 bytes of TSD page
  (dotimes (i 64)
    (ios-w64 (wrap 64 (+ +tls-base+ (* i 8))) 0))
  ;; Standard Darwin libpthread TSD slot layout (libpthread tsd_private.h)
  (ios-w64 (wrap 64 (+ +tls-base+ #x00)) +tls-base+)         ; slot 0: pthread_self()
  (ios-w64 (wrap 64 (+ +tls-base+ #x08)) (+ +tls-base+ #x800)) ; slot 1: errno pointer
  (ios-w64 (wrap 64 (+ +tls-base+ #x10)) +mach-reply-port+)  ; slot 2: mig_reply_port
  (ios-w64 (wrap 64 (+ +tls-base+ #x18)) +mach-thread-self+) ; slot 3: mach_thread_self
  (ios-w64 (wrap 64 (+ +tls-base+ #x20)) +stack-top+)        ; slot 4: stack top
  (ios-w64 (wrap 64 (+ +tls-base+ #x28)) #x5A5A5A5A5A5A5A5A) ; slot 5: stack guard
  (ios-w64 (wrap 64 (+ +tls-base+ #x800)) 0)                 ; errno storage = 0
  ;; TPIDRRO_EL0 holds the TSD base pointer (low 3 bits = 0 -> CPU 0); TPIDR_EL0 = 0
  (setf (a64-tpidrro cpu) +tls-base+
        (a64-tpidr cpu) 0
        ;; Darwin ARM64 ABI reserves x18 as platform register; never clobbered by syscalls/stubs
        (aref (a64-x cpu) 18) +tls-base+)
  nil)

;;; ---- Console output buffer -----------------------------------------------------------------

(defun console-push-byte (b)
  (declare (type u8 b))
  (when (< *console-len* 1024)
    (setf (aref *console-buf* *console-len*) b)
    (mem-write 8 (+ +console-mem+ *console-len*) b)
    (setq *console-len* (+ *console-len* 1)))
  nil)

(defun ios-flush-console ()
  "Print captured console bytes (trimmed of trailing newline) if non-empty."
  (when (> *console-len* 0)
    (let ((n *console-len*))
      (declare (type u32 n))
      (loop while (and (> n 0)
                       (let ((c (aref *console-buf* (- n 1))))
                         (declare (type u8 c))
                         (or (= c 10) (= c 13))))
            do (setq n (- n 1)))
      (when (> n 0)
        (say 0 "ios console: " (text +console-mem+ n)))))
  nil)

;;; ---- Heap & anonymous mmap allocators ------------------------------------------------------

(defun ios-heap-alloc (sz zero-p)
  (declare (type u64 sz) (type u8 zero-p))
  (let* ((req (if (> sz 0) sz 16))
         (aligned (logand (wrap 64 (+ req 15)) #xFFFFFFFFFFFFFFF0))
         (p *heap-ptr*))
    (declare (type u64 req aligned p))
    (if (> (+ p aligned) +heap-limit+)
        0
        (progn
          (setq *heap-ptr* (+ p aligned))
          (when (= zero-p 1)
            (let ((i 0))
              (declare (type u64 i))
              (loop while (< i aligned) do
                (ios-w8 (wrap 64 (+ p i)) 0)
                (setq i (+ i 1)))))
          p))))

(defun ios-mmap-alloc (hint len flags)
  (declare (type u64 hint len) (type u32 flags) (ignore flags))
  (when (= len 0) (return-from ios-mmap-alloc 0))
  (let* ((aligned (logand (wrap 64 (+ len (- +page-size+ 1))) #xFFFFFFFFFFFFC000))
         (va (if (and (>= hint +mmap-base+) (< (+ hint aligned) +mmap-limit+)
                      (= (logand hint (- +page-size+ 1)) 0))
                 hint
                 *mmap-ptr*)))
    (declare (type u64 aligned va))
    (when (> (+ va aligned) +mmap-limit+)
      (return-from ios-mmap-alloc 0))
    (when (= va *mmap-ptr*)
      (setq *mmap-ptr* (+ va aligned)))
    ;; Zero newly mapped pages (bounded to first 1 MiB for fast deterministic startup)
    (let ((zlen (min aligned #x100000))
          (i 0))
      (declare (type u64 zlen i))
      (loop while (< i zlen) do
        (ios-w64 (wrap 64 (+ va i)) 0)
        (setq i (+ i 8))))
    ;; Record in mapping table
    (dotimes (slot +max-mmaps+)
      (when (= (aref *mmap-len* slot) 0)
        (setf (aref *mmap-va* slot) va
              (aref *mmap-len* slot) aligned)
        (setq *mmap-count* (+ *mmap-count* 1))
        (return)))
    va))

(defun ios-munmap (va len)
  (declare (type u64 va len) (ignore len))
  (dotimes (slot +max-mmaps+)
    (when (and (> (aref *mmap-len* slot) 0) (= (aref *mmap-va* slot) va))
      (setf (aref *mmap-va* slot) 0
            (aref *mmap-len* slot) 0)
      (when (> *mmap-count* 0)
        (setq *mmap-count* (- *mmap-count* 1)))
      (return-from ios-munmap 0)))
  0)

;;; ---- Darwin ARM64 carry-flag return helpers ------------------------------------------------
;;; On Darwin ARM64, BSD syscalls return with PSTATE.C=0 on success (X0=result) and PSTATE.C=1
;;; on error (X0=positive errno). NZCV layout in isa.a64: bit 1 is C.

(defun bsd-ok (cpu val)
  (declare (type a64 cpu) (type u64 val))
  (setf (aref (a64-x cpu) 0) (wrap 64 val)
        (a64-nzcv cpu) (logand (a64-nzcv cpu) #xD))
  nil)

(defun bsd-err (cpu err)
  (declare (type a64 cpu) (type u32 err))
  (setf (aref (a64-x cpu) 0) err
        (a64-nzcv cpu) (logior (a64-nzcv cpu) #x2))
  nil)

;;; ---- Darwin/XNU svc #0x80 syscall dispatch -------------------------------------------------

(defun darwin-write-guest (fd buf count)
  "Write COUNT bytes from guest VA BUF to console if FD is 1 or 2 -> bytes written, or -1."
  (declare (type u32 fd) (type u64 buf count))
  (if (or (= fd 1) (= fd 2))
      (let ((n (min count 1024))
            (i 0))
        (declare (type u64 n i))
        (loop while (< i n) do
          (console-push-byte (ios-r8 (wrap 64 (+ buf i))))
          (setq i (+ i 1)))
        (wrap 64 count))
      #xFFFFFFFFFFFFFFFF))

(defun darwin-bsd-syscall (cpu num)
  (declare (type a64 cpu) (type u32 num))
  (setq *bsd-calls* (+ *bsd-calls* 1))
  (let ((a0 (aref (a64-x cpu) 0))
        (a1 (aref (a64-x cpu) 1))
        (a2 (aref (a64-x cpu) 2))
        (a3 (aref (a64-x cpu) 3))
        (a4 (aref (a64-x cpu) 4))
        (a5 (aref (a64-x cpu) 5)))
    (declare (type u64 a0 a1 a2 a3 a4 a5) (ignore a4 a5))
    (case num
      (#.+sys-exit+
       (setq *exit-code* (logand a0 #xFF)
             *ios-stop* 2)
       (bsd-ok cpu 0))
      (#.+sys-read+
       (if (= (logand a0 #xFFFFFFFF) 0)
           (bsd-ok cpu 0)               ; stdin EOF
           (bsd-err cpu +ebadf+)))
      (#.+sys-write+
       (let ((fd (logand a0 #xFFFFFFFF)))
         (declare (type u32 fd))
         (if (or (= fd 1) (= fd 2))
             (bsd-ok cpu (darwin-write-guest fd a1 a2))
             (bsd-err cpu +ebadf+))))
      (#.+sys-getpid+
       (bsd-ok cpu *ios-pid*))
      (#.+sys-munmap+
       (ios-munmap a0 a1)
       (bsd-ok cpu 0))
      (#.+sys-gettimeofday+
       (let* ((us (ios-clock-usec))
              (sec (+ 1700000000 (floor us 1000000)))
              (usec (mod us 1000000)))
         (declare (type u64 us sec usec))
         (when (/= a0 0)
           (ios-w64 a0 sec)
           (ios-w32 (wrap 64 (+ a0 8)) (logand usec #xFFFFFFFF))
           (ios-w32 (wrap 64 (+ a0 12)) 0))
         (when (/= a1 0)
           (ios-w64 a1 0))
         (bsd-ok cpu 0)))
      (#.+sys-mmap+
       (let ((va (ios-mmap-alloc a0 a1 (logand a3 #xFFFFFFFF))))
         (declare (type u64 va))
         (if (= va 0)
             (bsd-err cpu +enomem+)
             (bsd-ok cpu va))))
      (#.+sys-bsdthread-reg+
       (setq *bsdthread-start* a0
             *bsdthread-wq* a1
             *bsdthread-tsd-off* a5
             *bsdthread-registered* 1)
       (bsd-ok cpu 0))
      (#.+sys-thread-selfid+
       (bsd-ok cpu 1))
      (t
       (setq *unhandled-syscalls* (+ *unhandled-syscalls* 1))
       (say 1 "ios: unhandled BSD syscall " (udec num))
       (bsd-err cpu +enosys+))))
  nil)

(defun darwin-mach-trap (cpu trap)
  (declare (type a64 cpu) (type u32 trap))
  (setq *mach-calls* (+ *mach-calls* 1))
  (let ((a0 (aref (a64-x cpu) 0)))
    (declare (type u64 a0))
    (case trap
      (#.+trap-mach-abstime+
       (setf (aref (a64-x cpu) 0) *now*))
      (#.+trap-mach-conttime+
       (setf (aref (a64-x cpu) 0) *now*))
      (#.+trap-mach-reply-port+
       (setf (aref (a64-x cpu) 0) +mach-reply-port+))
      (#.+trap-mach-thread-self+
       (setf (aref (a64-x cpu) 0) +mach-thread-self+))
      (#.+trap-mach-task-self+
       (setf (aref (a64-x cpu) 0) +mach-task-self+))
      (#.+trap-mach-host-self+
       (setf (aref (a64-x cpu) 0) +mach-host-self+))
      (#.+trap-mach-timebase+
       ;; 24 MHz -> 125/3 ns per tick
       (when (/= a0 0)
         (ios-w32 a0 125)
         (ios-w32 (wrap 64 (+ a0 4)) 3))
       (setf (aref (a64-x cpu) 0) 0))
      (t
       (setq *unhandled-syscalls* (+ *unhandled-syscalls* 1))
       (say 1 "ios: unhandled Mach trap -" (udec trap))
       (setf (aref (a64-x cpu) 0) #xFFFFFFFFFFFFFFFD)))) ; KERN_FAILURE / -3
  nil)

(defun darwin-syscall (cpu)
  "Dispatch Darwin/XNU ARM64 svc #0x80 via signed 32-bit X16 (positive: BSD, negative: Mach)."
  (declare (type a64 cpu))
  (let ((raw32 (logand (aref (a64-x cpu) 16) #xFFFFFFFF)))
    (declare (type u32 raw32))
    (if (/= (logand raw32 #x80000000) 0)
        (darwin-mach-trap cpu (wrap 32 (- 0 raw32)))
        (darwin-bsd-syscall cpu raw32)))
  nil)

;;; ---- Minimal libSystem HLE stub handlers ---------------------------------------------------

(defun libsystem-call (cpu id)
  "Handle a bound libSystem HLE stub call ID (from SVC #(#x1000 + ID)). Never clobbers x18."
  (declare (type a64 cpu) (type u32 id))
  (setq *libsys-calls* (+ *libsys-calls* 1))
  (let ((a0 (aref (a64-x cpu) 0))
        (a1 (aref (a64-x cpu) 1))
        (a2 (aref (a64-x cpu) 2)))
    (declare (type u64 a0 a1 a2))
    (case id
      (#.+stub-puts+
       (let ((p a0) (n 0))
         (declare (type u64 p) (type u32 n))
         (loop
           (let ((b (ios-r8 p)))
             (declare (type u8 b))
             (when (or (= b 0) (>= n 512)) (return))
             (console-push-byte b)
             (setq p (wrap 64 (+ p 1)) n (+ n 1))))
         (console-push-byte 10)
         (setf (aref (a64-x cpu) 0) (+ n 1))))
      (#.+stub-write+
       (let ((r (darwin-write-guest (logand a0 #xFFFFFFFF) a1 a2)))
         (declare (type u64 r))
         (setf (aref (a64-x cpu) 0) r)))
      (#.+stub-malloc+
       (setf (aref (a64-x cpu) 0) (ios-heap-alloc a0 0)))
      (#.+stub-calloc+
       (setf (aref (a64-x cpu) 0) (ios-heap-alloc (wrap 64 (* a0 a1)) 1)))
      (#.+stub-free+
       (when (and (>= a0 +heap-base+) (< a0 +heap-limit+))
         (setq *free-count* (+ *free-count* 1))))
      (#.+stub-memcpy+
       (let ((i 0))
         (declare (type u64 i))
         (loop while (< i a2) do
           (ios-w8 (wrap 64 (+ a0 i)) (ios-r8 (wrap 64 (+ a1 i))))
           (setq i (+ i 1))))
       (setf (aref (a64-x cpu) 0) a0))
      (#.+stub-memset+
       (let ((b (logand a1 #xFF))
             (i 0))
         (declare (type u8 b) (type u64 i))
         (loop while (< i a2) do
           (ios-w8 (wrap 64 (+ a0 i)) b)
           (setq i (+ i 1))))
       (setf (aref (a64-x cpu) 0) a0))
      (#.+stub-exit+
       (setq *exit-code* (logand a0 #xFF)
             *ios-stop* 2))
      (#.+stub-mach-abstime+
       (setf (aref (a64-x cpu) 0) *now*))
      (#.+stub-getpid+
       (setf (aref (a64-x cpu) 0) *ios-pid*))
      (#.+stub-pthread-self+
       (setf (aref (a64-x cpu) 0) +tls-base+))
      (t
       (say 0 "ios: call to unresolved libSystem symbol (stub " (udec id) ")")
       (setq *ios-stop* 3))))
  nil)

;;; ---- Symbol name lookup in 32-bit staging memory (for Mach-O bind / symtab) ----------------

(defmacro stage-streq (addr literal)
  "Compile-time-unrolled ASCII NUL-terminated string comparison at staging ADDR."
  (let ((a (gensym "A"))
        (n (length literal)))
    `(let ((,a ,addr))
       (declare (type u32 ,a))
       (and ,@(loop for idx from 0 below n
                    collect `(= (mem-read 8 (+ ,a ,idx)) ,(char-code (char literal idx))))
            (= (mem-read 8 (+ ,a ,n)) 0)))))

(defun lookup-libsystem-sym (stage-str-addr)
  "Match a Mach-O symbol name at staging STAGE-STR-ADDR to a libSystem HLE stub ID (0 = unknown)."
  (declare (type u32 stage-str-addr))
  (cond
    ((or (stage-streq stage-str-addr "_puts") (stage-streq stage-str-addr "puts")) +stub-puts+)
    ((or (stage-streq stage-str-addr "_write") (stage-streq stage-str-addr "write")) +stub-write+)
    ((or (stage-streq stage-str-addr "_malloc") (stage-streq stage-str-addr "malloc")) +stub-malloc+)
    ((or (stage-streq stage-str-addr "_calloc") (stage-streq stage-str-addr "calloc")) +stub-calloc+)
    ((or (stage-streq stage-str-addr "_free") (stage-streq stage-str-addr "free")) +stub-free+)
    ((or (stage-streq stage-str-addr "_memcpy") (stage-streq stage-str-addr "memcpy")) +stub-memcpy+)
    ((or (stage-streq stage-str-addr "_memset") (stage-streq stage-str-addr "memset")) +stub-memset+)
    ((or (stage-streq stage-str-addr "_exit") (stage-streq stage-str-addr "__exit")
         (stage-streq stage-str-addr "exit")) +stub-exit+)
    ((or (stage-streq stage-str-addr "_mach_absolute_time")
         (stage-streq stage-str-addr "mach_absolute_time")) +stub-mach-abstime+)
    ((or (stage-streq stage-str-addr "_getpid") (stage-streq stage-str-addr "getpid")) +stub-getpid+)
    ((or (stage-streq stage-str-addr "_pthread_self")
         (stage-streq stage-str-addr "pthread_self")) +stub-pthread-self+)
    (t +stub-unresolved+)))
