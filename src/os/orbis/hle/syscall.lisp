;;;; syscall.lisp - Orbis / Prospero raw x86-64 SYSCALL (0F 05) & libkernel syscall(2) dispatcher.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Medium-Level Emulation (MLE) kernel boundary shared by PS4 (Orbis OS, FreeBSD 9 base) and PS5
;;;; (Prospero OS, FreeBSD 11 base). Both raw guest SYSCALL instructions (via cpu.lisp's ORBIS-CPU-RUN
;;;; -> ORBIS-SYSCALL-ENTER) and libkernel's syscall()/__syscall() NIDs route through
;;;; ORBIS-SYSCALL-DISPATCH. PS5-only syscalls (676..707) chain through the notinline hook
;;;; ORBIS-PS5-SYSCALL (overridden in src/sys/ps5/hle/sysps5.lisp).
;;;;
;;;; x86-64 FreeBSD/Orbis SYSCALL ABI:
;;;;   IN : RAX = syscall number (0 / 198 indirect: RDI = number, args shift right, 6th at [RSP+8])
;;;;        RDI, RSI, RDX, R10, R8, R9 = arguments a0..a5
;;;;   OUT: RCX = RIP + 2, R11 = old RFLAGS
;;;;        On error (SCE_KERNEL_ERROR_ in [#x80020000, #x80030000)): RFLAGS.CF = 1, RAX = errno
;;;;        On success: RFLAGS.CF = 0, RAX = return value
;;;;
;;;; Syscall numbers cross-referenced from FreeBSD 9 sys/syscall.h, [PROSPERITY]
;;;; (*(unverified: from [PROSPERITY])*), [SHADPS4], and [FPPS4].

(in-package :os.orbis)

(defconstant +orbis-nosys+ #x8002004E)                  ; SCE_KERNEL_ERROR_ENOSYS (78)

(declaim (type u8 *in-raw-syscall*)
         (type (simple-array u8 (1024)) *sys-unhandled-said*))
(defparameter *in-raw-syscall* 0)
(defparameter *sys-unhandled-said* (make-array 1024 :element-type 'u8 :initial-element 0))

;;; ---- PS5 extension hook (overridden in src/sys/ps5/hle/sysps5.lisp) -------------------------------

(declaim (notinline orbis-ps5-syscall))
(defun orbis-ps5-syscall (num a0 a1 a2 a3 a4 a5)
  "machine-specific Prospero syscalls (676..707): default returns ENOSYS on PS4"
  (declare (type u64 num a0 a1 a2 a3 a4 a5) (ignorable num a0 a1 a2 a3 a4 a5))
  +orbis-nosys+)

;;; ---- shared syscall helpers -----------------------------------------------------------------------

(defun orbis-syscall-yield ()
  "yield the current thread safely from either raw SYSCALL (0F 05) or HLE thunk"
  (if (= *in-raw-syscall* 1)
      (when (= *cpu-nested* 0)
        (let* ((c *cpu*) (pc (isa.x86:x86-rip c)) (fl (isa.x86:x86-rflags c)))
          (setf (aref (isa.x86:x86-gprs c) 0) 0
                (aref (isa.x86:x86-gprs c) 1) (wrap 64 (+ pc 2))
                (aref (isa.x86:x86-gprs c) 11) fl
                (isa.x86:x86-rflags c) (logand fl (lognot 1))
                (isa.x86:x86-rip c) (wrap 64 (+ pc 2))
                *cpu-rip-set* 1)
          (thread-switch)))
      (thread-yield 0))
  0)

(defun ko-fd-copy (from to)
  "duplicate descriptor FROM into slot TO -> TO"
  (declare (type u64 from to))
  (let ((k (aref *fd-kind* from)))
    (declare (type u64 k))
    (setf (aref *fd-host* to) (aref *fd-host* from) (aref *fd-pos* to) (aref *fd-pos* from)
          (aref *fd-size* to) (aref *fd-size* from) (aref *fd-kind* to) k)
    (when (or (= k +fd-jitshm+) (= k +fd-shm+))
      (let ((s (fd-h from)))
        (when (< s +ko-shm-max+) (setf (aref *ko-shm-ref* s) (+ (aref *ko-shm-ref* s) 1)))))
    (when (= k +fd-dirent+)
      (guest-move (wrap 32 (+ +fd-paths+ (* to +fd-path-max+)))
                  (wrap 32 (+ +fd-paths+ (* from +fd-path-max+))) +fd-path-max+)))
  to)

(defun ko-fcntl (fd cmd arg)
  (declare (type u64 fd cmd arg))
  (cond ((not (or (< fd 3) (fd-ok fd))) (kerr -9))
        ((= cmd 0)                                      ; F_DUPFD
         (let ((n (fd-free))) (if (< n 0) (kerr -24) (ko-fd-copy fd n))))
        ((or (= cmd 1) (= cmd 2) (= cmd 4)) 0)
        ((= cmd 3)
         (cond ((= fd 0) 0)
               ((< fd 3) 1)
               ((= (aref *fd-kind* fd) +fd-sock+) 0)
               ((= (aref *fd-kind* fd) +fd-fs+) 2)
               (t 0)))
        (t (say 2 "syscall: fcntl fd " (udec fd) " cmd " (udec cmd) " arg " (hex arg 1) ": EINVAL")
           (kerr -22))))

(defun ko-poll-us (fds count usec infinite)
  "poll FDS[0..COUNT-1] waiting up to USEC microseconds (or indefinitely when INFINITE=1)"
  (declare (type u64 fds count usec infinite))
  (let ((ready 0))
    (declare (type u64 ready))
    (dotimes (i count)
      (let* ((p (+ fds (* 8 i))) (fd (mem-read 32 p :le)) (want (mem-read 16 (+ p 4) :le))
             (got (cond ((logbitp 31 fd) 0)
                        ((< (sock-of fd) +net-sockets+) (logand (net-events (sock-of fd)) (logior want #x38)))
                        ((or (< fd 3) (fd-ok fd)) (logand want 5))
                        (t #x20))))
        (declare (type u64 got))
        (mem-write 16 (+ p 6) got :le)
        (unless (= got 0) (setq ready (+ ready 1)))))
    (cond ((or (> ready 0) (and (= infinite 0) (= usec 0)) (= (thread-timed-out-p) 1)) (onet-woken) ready)
          ((= (thread-block +wait-net+ 0 (if (= infinite 1) 0 usec)) 1) 0)
          (t ready))))

(defun ko-poll (fds count timeout)
  (declare (type u64 fds count timeout))
  (if (logbitp 31 timeout)
      (ko-poll-us fds count 0 1)
      (ko-poll-us fds count (* 1000 (wrap 32 timeout)) 0)))

(defun ko-select (nfds rd wr ex usec has-zero)
  (declare (type u64 nfds rd wr ex usec has-zero))
  (let* ((n (min (wrap 32 nfds) 1024)) (ready (select-scan n rd wr ex 0)))
    (declare (type u64 n ready))
    (cond ((logbitp 31 nfds) (kerr -22))
          ((= ready #xFFFFFFFF) (kerr -9))
          ((or (> ready 0) (= has-zero 1) (= (thread-timed-out-p) 1))
           (onet-woken)
           (select-scan n rd wr ex 1))
          ((= (thread-block +wait-net+ 0 usec) 1) 0)
          (t (select-scan n rd wr ex 1)))))

(defun ko-virtual-query (addr flags info size all)
  "sys_virtual_query (572) / sys_virtual_query_all (674)"
  (declare (type u64 addr flags info size all))
  (when (or (= info 0) (/= size 72) (> flags 1)) (return-from ko-virtual-query (kerr -22)))
  (let ((vi (vrange-find addr flags)) (mi -1) (mstart #xFFFFFFFFFFFFFFFF) (mend 0) (mname 0) (mnlen 0))
    (declare (type (signed-byte 32) vi mi) (type u64 mstart mend mname) (type u32 mnlen))
    (when (= all 1)
      (dotimes (m *mod-count*)
        (let ((b (aref *mod-base* m)) (e (aref *mod-end* m)))
          (declare (type u64 b e))
          (when (and (> e addr) (or (= flags 1) (<= b addr)) (< b mstart))
            (setq mi m mstart b mend e mname (aref *mod-name* m) mnlen (aref *mod-namelen* m))))))
    (let ((use-vr (and (>= vi 0) (or (< mi 0) (<= (aref *vr-start* vi) mstart)))))
      (cond (use-vr
             (let ((k (aref *vr-kind* vi)) (name (aref *vr-name* vi)))
               (guest-zero (wrap 32 info) 72)
               (mem-write 64 info (aref *vr-start* vi) :le)
               (mem-write 64 (+ info 8) (aref *vr-end* vi) :le)
               (mem-write 64 (+ info 16) (aref *vr-offset* vi) :le)
               (mem-write 32 (+ info 24) (aref *vr-prot* vi) :le)
               (mem-write 32 (+ info 28) (vrange-mem-type vi) :le)
               (mem-write 32 (+ info 32) (case k (0 #b10001) (1 #b10010) (t 0)) :le)
               (when (/= name 0)
                 (guest-move (wrap 32 (+ info 36)) (wrap 32 name) (cstr-len (wrap 32 name) 31)))
               0))
            ((>= mi 0)
             (guest-zero (wrap 32 info) 72)
             (mem-write 64 info mstart :le)
             (mem-write 64 (+ info 8) mend :le)
             (mem-write 32 (+ info 24) 5 :le)
             (mem-write 32 (+ info 32) #b10000 :le)
             (when (and (/= mname 0) (> mnlen 0))
               (guest-move (wrap 32 (+ info 36)) (wrap 32 mname) (min 31 mnlen)))
             0)
            (t (kerr -13))))))

(defun ko-query-mem-prot (addr start end prot)
  "sys_query_memory_protection (547)"
  (declare (type u64 addr start end prot))
  (let ((i (vrange-find addr 0)) (m (module-of-addr addr)) (lo 0) (hi 0) (p 0))
    (declare (type u64 lo hi p))
    (cond ((>= i 0) (setq lo (aref *vr-start* i) hi (aref *vr-end* i) p (aref *vr-prot* i)))
          ((>= m 0)
           (let* ((top *stage-top*) (info (stage-alloc #x1A8)))
             (put-module-info-ex (wrap 32 m) info)
             (dotimes (k (min 4 (mem-read 32 (+ info #x1A0) :le)))
               (let ((a (mem-read 64 (+ info #x160 (* 16 k)) :le)) (n (mem-read 32 (+ info #x168 (* 16 k)) :le)))
                 (when (and (= hi 0) (>= addr a) (< addr (+ a n)))
                   (setq lo a hi (+ a n) p (mem-read 32 (+ info #x16C (* 16 k)) :le)))))
             (setq *stage-top* top))))
    (if (= hi 0)
        (kerr -13)
        (progn (when (/= start 0) (mem-write 64 start lo :le))
               (when (/= end 0) (mem-write 64 end hi :le))
               (when (/= prot 0) (mem-write 32 prot p :le))
               0))))

(defun ko-getrlimit (res out)
  (declare (type u64 res out))
  (let ((r (wrap 32 res)))
    (cond ((>= r 15) (kerr -22))
          ((= out 0) (kerr -14))
          (t (let ((v (case r (3 #x200000) (7 1) (8 +max-fds+) (otherwise #x7FFFFFFFFFFFFFFF))))
               (mem-write 64 out v :le) (mem-write 64 (+ out 8) v :le) 0)))))

(defun ko-uuidgen (store count)
  (declare (type u64 store count))
  (let ((n (sext 32 (wrap 32 count))))
    (declare (type (signed-byte 64) n))
    (cond ((or (= store 0) (< n 1) (> n 2048)) (kerr -22))
          (t (dotimes (i (wrap 32 n))
               (let ((p (+ store (* 16 i))))
                 (mem-write 64 p (dev-rand-next) :le)
                 (mem-write 64 (+ p 8) (dev-rand-next) :le)
                 (mem-write 8 (+ p 6) (logior #x40 (logand (mem-read 8 (+ p 6)) 15)))
                 (mem-write 8 (+ p 8) (logior #x80 (logand (mem-read 8 (+ p 8)) #x3F)))))
             0))))

(defun ko-mmap-dmem (addr len mtype prot flags start)
  "sys_mmap_dmem (628): map direct memory at physical offset START -> mapped address or kernel error"
  (declare (type u64 addr len mtype prot flags start) (ignorable mtype))
  (let* ((top *stage-top*) (cell (stage-alloc 8)))
    (mem-write 64 cell addr :le)
    (let ((err (direct-map cell len prot flags start 0 0))
          (res (mem-read 64 cell :le)))
      (setq *stage-top* top)
      (if (= err 0) res err))))

(defun ko-mdbg-call (a0 a1 a2)
  "sys_mdbg_call (573) / sys_mdbg_service (601): virtual range naming & debugger stubs"
  (declare (type u64 a0 a1 a2))
  (when (and (/= a0 0) (= (mem-read 32 a0 :le) 1) (/= a1 0))
    ;; MDBG_SET_VMRANGE_NAME: {addr(+0), len(+8), name(+16)}
    (let ((addr (mem-read 64 a1 :le)) (len (mem-read 64 (+ a1 8) :le)) (name (mem-read 64 (+ a1 16) :le)))
      (when (and (/= addr 0) (/= len 0) (/= name 0))
        (let ((end (+ addr len)))
          (dotimes (i *vr-count*)
            (when (and (< (aref *vr-start* i) end) (> (aref *vr-end* i) addr))
              (setf (aref *vr-name* i) name)))))))
  (when (/= a2 0) (mem-write 32 a2 0 :le))
  0)

;;; ---- master FreeBSD 9 + Orbis OS syscall table ----------------------------------------------------

(defmacro define-orbis-syscalls (&rest clauses)
  "generate ORBIS-SYSCALL-DISPATCH from (NUM BODY...) clauses, falling through to ORBIS-PS5-SYSCALL"
  `(defun orbis-syscall-dispatch (num a0 a1 a2 a3 a4 a5)
     "dispatch Orbis/Prospero syscall NUM(a0..a5) -> non-negative result or SCE_KERNEL_ERROR_"
     (declare (type u64 num a0 a1 a2 a3 a4 a5) (ignorable a0 a1 a2 a3 a4 a5))
     (case (wrap 32 num)
       ,@(mapcar (lambda (c) `(,(first c) ,@(rest c))) clauses)
       (otherwise
        (let ((ps5 (orbis-ps5-syscall num a0 a1 a2 a3 a4 a5)))
          (declare (type u64 ps5))
          (if (/= ps5 +orbis-nosys+)
              ps5
              (progn
                (when (or (>= (wrap 32 num) 1024) (= (aref *sys-unhandled-said* (wrap 32 num)) 0))
                  (when (< (wrap 32 num) 1024) (setf (aref *sys-unhandled-said* (wrap 32 num)) 1))
                  (say 1 "syscall: unhandled Orbis syscall #" (udec (wrap 32 num))
                       " (" (hex a0 1) ", " (hex a1 1) ", " (hex a2 1) ", " (hex a3 1) "): ENOSYS"))
                +orbis-nosys+)))))))

(define-orbis-syscalls
  ;; ---- Process exit, IDs, signals, limits, scheduling (FreeBSD 9) ----------------------------------
  (1 (say 1 "syscall: _exit(" (udec (wrap 32 a0)) ")") (setq *cpu-stopped* 1 *exit-code* (wrap 32 a0)) 0)
  (3 (fd-read-at a0 a1 a2))                                     ; read
  (4 (fd-write a0 a1 a2))                                       ; write
  (5 (let ((fd (file-open a0 a1))) (if (< fd 0) (kerr fd) fd))) ; open
  (6 (fd-close a0))                                             ; close
  (7 (kerr -10))                                                ; wait4 -> ECHILD
  (10 (path-unlink a0))                                         ; unlink
  (12 (orbis-chdir a0))                                         ; chdir
  (15 (path-there a0))                                          ; chmod
  (20 1)                                                        ; getpid
  (23 (if (= (wrap 32 a0) 0) 0 (kerr -1)))                      ; setuid
  (24 0)                                                        ; getuid
  (25 0)                                                        ; geteuid
  ;; ---- BSD sockets (FreeBSD 9) ---------------------------------------------------------------------
  (27 (sock-recvmsg a0 a1 a2))                                  ; recvmsg
  (28 (sock-sendmsg a0 a1 a2))                                  ; sendmsg
  (29 (sock-recvfrom a0 a1 a2 a3 a4 a5))                        ; recvfrom
  (30 (sock-accept a0 a1 a2))                                   ; accept
  (31 (sock-peer a0 a1 a2))                                     ; getpeername
  (32 (sock-name a0 a1 a2))                                     ; getsockname
  ;; ---- Files, signals, descriptors -----------------------------------------------------------------
  (33 (orbis-access a0))                                        ; access
  (34 (path-there a0))                                          ; chflags
  (35 (if (fd-ok a0) 0 (kerr -9)))                              ; fchflags
  (36 0)                                                        ; sync
  (37 0)                                                        ; kill
  (39 0)                                                        ; getppid
  (41 (let ((n (fd-free))) (cond ((not (fd-ok a0)) (kerr -9)) ((< n 0) (kerr -24)) (t (ko-fd-copy a0 n))))) ; dup
  (43 0)                                                        ; getegid
  (47 0)                                                        ; getgid
  (53 (when (/= a1 0) (guest-zero (wrap 32 a1) 24) (mem-write 32 (+ a1 16) 4 :le)) 0) ; sigaltstack
  (54 (fd-ioctl a0 a1 a2))                                      ; ioctl
  (60 (let ((old *proc-umask*)) (setq *proc-umask* (wrap 16 (logand a0 #o777))) old)) ; umask
  (65 0)                                                        ; msync
  (73 (if (= a1 0) (kerr -22) (kmem-unmap a0 a1)))              ; munmap
  (74 (if (/= (logand a2 (lognot #x37)) 0) (kerr -22) (vrange-set-prot a0 a1 a2))) ; mprotect
  (75 0)                                                        ; madvise
  (78 (if (= a2 0)
          (kerr -14)
          (let ((pages (floor (+ (- (+ a0 a1) (logand a0 (lognot #x3FFF))) #x3FFF) #x4000)))
            (dotimes (i (min pages #x100000)) (mem-write 8 (+ a2 i) 1))
            0)))                                                ; mincore
  (81 1)                                                        ; getpgrp
  (82 (if (or (= (wrap 32 a0) 0) (= (wrap 32 a0) 1)) (kerr -1) (kerr -3))) ; setpgid
  (89 +max-fds+)                                                ; getdtablesize
  (90 (cond ((or (not (fd-ok a0)) (>= a1 +max-fds+)) (kerr -9))
            ((= a0 a1) a1)
            (t (when (fd-ok a1) (fd-close a1)) (ko-fd-copy a0 a1)))) ; dup2
  (92 (ko-fcntl a0 a1 a2))                                      ; fcntl
  (93 (let ((usec (if (= a4 0) 0 (+ (* 1000000 (mem-read 64 a4 :le)) (mem-read 64 (+ a4 8) :le)))))
        (ko-select a0 a1 a2 a3 usec (if (and (/= a4 0) (= usec 0)) 1 0)))) ; select
  (95 (if (fd-ok a0) 0 (kerr -9)))                              ; fsync
  (96 (if (> (wrap 32 a0) 2) (kerr -22) 0))                     ; setpriority
  (97 (sock-open a0 a1 a2))                                     ; socket
  (98 (sock-connect a0 a1 a2))                                  ; connect
  (100 (if (> (wrap 32 a0) 2) (kerr -22) 0))                    ; getpriority
  (104 (sock-bind a0 a1 a2))                                    ; bind
  (105 (sock-setopt a0 a1 a2 a3 a4))                            ; setsockopt
  (106 (sock-listen a0 a1))                                     ; listen
  (113 (sock-open a1 a2 a3))                                    ; socketex(name, domain, type, proto)
  (114 (fd-close a0))                                           ; socketclose
  (116 (unless (= a1 0) (mem-write 64 a1 0 :le)) (if (= a0 0) 0 (put-timeval a0))) ; gettimeofday
  (117 (cond ((= a1 0) (kerr -14))
             (t (guest-zero (wrap 32 a1) 144)
                (let ((us (guest-usec)))
                  (mem-write 64 a1 (floor us 1000000) :le) (mem-write 64 (+ a1 8) (mod us 1000000) :le))
                0)))                                            ; getrusage
  (118 (sock-getopt a0 a1 a2 a3 a4))                            ; getsockopt
  (120 (iov-each a0 a1 a2 0))                                   ; readv
  (121 (iov-each a0 a1 a2 1))                                   ; writev
  (122 (kerr -1))                                               ; settimeofday -> EPERM
  (124 (fd-chmod a0))                                           ; fchmod
  (128 (path-rename a0 a1))                                     ; rename
  (131 (cond ((not (fd-ok a0)) (kerr -9)) ((= (aref *fd-kind* a0) +fd-sock+) (kerr -45))
             ((= (logand a1 11) 0) (kerr -22)) (t 0)))          ; flock
  (133 (sock-sendto a0 a1 a2 a3 a4 a5))                         ; sendto
  (134 (sock-shutdown a0 a1))                                   ; shutdown
  (136 (path-mkdir a0))                                         ; mkdir
  (137 (path-rmdir a0))                                         ; rmdir
  (138 (path-there a0))                                         ; utimes
  (147 1)                                                       ; setsid
  (165 (orbis-sysarch a0 a1))                                   ; sysarch
  (181 (if (= (wrap 32 a0) 0) 0 (kerr -1)))                     ; setgid
  (182 (if (= (wrap 32 a0) 0) 0 (kerr -1)))                     ; setegid
  (183 (if (= (wrap 32 a0) 0) 0 (kerr -1)))                     ; seteuid
  (188 (path-stat a0 a1))                                       ; stat (FreeBSD 9)
  (189 (if (fd-ok a0) (put-stat a1 (fd-size a0) (fd-dir a0)) (kerr -9))) ; fstat (FreeBSD 9)
  (190 (path-stat a0 a1))                                       ; lstat (FreeBSD 9)
  (194 (ko-getrlimit a0 a1))                                    ; getrlimit
  (195 (if (or (>= (wrap 32 a0) 15) (= a1 0)) (kerr -22) 0))    ; setrlimit
  (196 (getdirentries a0 a1 a2 a3))                             ; getdirentries
  (202 (orbis-sysctl-mib a0 a1 a2 a3 a4))                       ; __sysctl
  (203 0)                                                       ; mlock
  (204 0)                                                       ; munlock
  (206 (fd-chmod a0))                                           ; futimes
  (207 (if (or (= (wrap 32 a0) 0) (= (wrap 32 a0) 1)) 1 (kerr -3))) ; getpgid
  (209 (ko-poll a0 a1 a2))                                      ; poll
  (232 (cond ((= a1 0) (kerr -14)) ((not (clock-id-valid-p a0)) (kerr -22)) (t (put-timespec-clock a0 a1)))) ; clock_gettime
  (233 (kerr -1))                                               ; clock_settime -> EPERM
  (234 (when (/= a1 0) (mem-write 64 a1 0 :le) (mem-write 64 (+ a1 8) 1 :le)) 0) ; clock_getres
  (240 (cond ((= a0 0) (kerr -14))
             ((not (timespec-valid-p a0)) (kerr -22))
             (t (let ((sec (mem-read 64 a0 :le)) (nsec (mem-read 64 (+ a0 8) :le))
                      (us (timespec-usec a0)))
                  (when (/= a1 0) (mem-write 64 a1 0 :le) (mem-write 64 (+ a1 8) 0 :le))
                  (if (and (= sec 0) (= nsec 0))
                      (orbis-syscall-yield)
                      (thread-sleep (max 1 us))))))) ; nanosleep
  (253 0)                                                       ; issetugid
  (272 (fd-getdents a0 a1 a2))                                  ; getdents
  (276 (path-there a0))                                         ; lutimes
  (289 (iov-at a0 a1 a2 a3 0))                                  ; preadv
  (290 (iov-at a0 a1 a2 a3 1))                                  ; pwritev
  (310 (if (or (= (wrap 32 a0) 0) (= (wrap 32 a0) 1)) 1 (kerr -3))) ; getsid
  (311 0)                                                       ; setresuid
  (312 0)                                                       ; setresgid
  (321 (orbis-syscall-yield))                                   ; yield
  (324 (if (or (= a0 0) (/= (logand a0 (lognot 3)) 0)) (kerr -22) 0)) ; mlockall
  (325 0)                                                       ; munlockall
  (326 (orbis-getcwd a0 a1))                                    ; __getcwd
  (327 (if (= a1 0) (kerr -14) 0))                              ; sched_setparam
  (328 (if (= a1 0) (kerr -14) (progn (mem-write 32 a1 700 :le) 0))) ; sched_getparam
  (329 (if (= a2 0) (kerr -14) 2))                              ; sched_setscheduler
  (330 2)                                                       ; sched_getscheduler
  (331 (orbis-syscall-yield))                                   ; sched_yield
  (332 767)                                                     ; sched_get_priority_max
  (333 256)                                                     ; sched_get_priority_min
  (334 (if (= a1 0) (kerr -14) (progn (mem-write 64 a1 0 :le) (mem-write 64 (+ a1 8) 10000000 :le) 0))) ; sched_rr_get_interval
  ;; signals (no asynchronous delivery; accept masks & actions cleanly)
  (340 (when (/= a2 0) (guest-zero (wrap 32 a2) 16)) 0)         ; sigprocmask
  (341 0)                                                       ; sigsuspend
  (343 (when (/= a0 0) (guest-zero (wrap 32 a0) 16)) 0)         ; sigpending
  (345 (kerr -35))                                              ; sigtimedwait -> EAGAIN
  (346 (kerr -35))                                              ; sigwaitinfo -> EAGAIN
  (360 (if (or (= a0 0) (= a1 0) (= a2 0)) (kerr -14) (progn (mem-write 32 a0 0 :le) (mem-write 32 a1 0 :le) (mem-write 32 a2 0 :le) 0))) ; getresuid
  (361 (if (or (= a0 0) (= a1 0) (= a2 0)) (kerr -14) (progn (mem-write 32 a0 0 :le) (mem-write 32 a1 0 :le) (mem-write 32 a2 0 :le) 0))) ; getresgid
  ;; ---- kqueue / kevent (FreeBSD 9) -----------------------------------------------------------------
  (362 (orbis-kqueue))                                          ; kqueue
  (363 (orbis-kevent a0 a1 a2 a3 a4 a5))                        ; kevent
  (376 (orbis-access a0))                                       ; eaccess
  (378 (if (or (/= (logand a1 1) 0) (< a1 4) (> a1 1024)) (kerr -22) (kerr -1))) ; nmount
  (392 (ko-uuidgen a0 a1))                                      ; uuidgen
  (396 (if (= a0 0) (kerr -14) (put-statfs a1)))                ; statfs
  (397 (cond ((not (fd-ok a0)) (kerr -9)) ((= (aref *fd-kind* a0) +fd-sock+) (kerr -45)) (t (put-statfs a1)))) ; fstatfs
  (416 (cond ((or (< (wrap 32 a0) 1) (>= (wrap 32 a0) 128)) (kerr -22))
             (t (when (/= a2 0) (guest-zero (wrap 32 a2) 32))
                (when (/= a1 0) (setf (aref *exc-handler* (wrap 32 a0)) (mem-read 64 a1 :le)))
                0)))                                            ; sigaction
  (429 (kerr -35))                                              ; sigwait -> EAGAIN
  ;; ---- FreeBSD kernel threads & UMTX (431..466) ----------------------------------------------------
  (431 (orbis-thr-exit a0))                                     ; thr_exit
  (432 (orbis-thr-self a0))                                     ; thr_self
  (433 0)                                                       ; thr_kill
  (442 (orbis-thr-suspend a0))                                  ; thr_suspend
  (443 (orbis-thr-wake a0))                                     ; thr_wake
  (454 (orbis-umtx-op a0 a1 a2 a3 a4))                          ; _umtx_op
  (455 (orbis-thr-new a0 a1))                                   ; thr_new
  (463 (say 0 "syscall: abort2") (setq *cpu-stopped* 1 *exit-code* 134) 0) ; abort2
  (464 (orbis-thr-set-name a0 a1))                              ; thr_set_name
  (466 (cond ((= a2 0) (kerr -14))
             ((= a0 0) (mem-write 16 a2 3 :le) (mem-write 16 (+ a2 2) 0 :le) 0)
             ((= a0 1) 0)
             (t (kerr -22))))                                   ; rtprio_thread
  ;; ---- FreeBSD 9 64-bit file/mmap/cpuset/*at syscalls (475..522) -----------------------------------
  (475 (if (fd-ok a0) (file-read a0 a1 a2 a3) (kerr -9)))       ; pread
  (476 (file-write a0 a1 a2 a3))                                ; pwrite
  (477 (do-mmap-prot a0 a1 a2 a3 a4 a5))                        ; mmap
  (478 (fd-seek a0 a1 a2))                                      ; lseek
  (479 (path-truncate a0 a1))                                   ; truncate
  (480 (fd-truncate a0 a1))                                     ; ftruncate
  (481 0)                                                       ; thr_kill2
  (482 (orbis-shm-open a0 a1 a2))                               ; shm_open
  (483 (orbis-shm-unlink a0))                                   ; shm_unlink
  (484 (if (= a0 0) (kerr -14) (progn (mem-write 32 a0 1 :le) 0))) ; cpuset
  (485 (if (= a2 0) (kerr -14) (progn (mem-write 32 a2 1 :le) 0))) ; cpuset_setid
  (486 (if (= a3 0) (kerr -14) (progn (mem-write 32 a3 1 :le) 0))) ; cpuset_getid
  (487 (cond ((/= a3 16) (kerr -34))
             ((= a4 0) (kerr -14))
             (t (mem-write 64 a4 (- (ash 1 +orbis-ncpu+) 1) :le) (mem-write 64 (+ a4 8) 0 :le) 0))) ; cpuset_getaffinity
  (488 (cond ((= a4 0) (kerr -14)) ((> a3 32) (kerr -34)) (t 0))) ; cpuset_setaffinity
  (489 (orbis-access a1))                                       ; faccessat
  (490 (path-there a1))                                         ; fchmodat
  (493 (path-stat a1 a2))                                       ; fstatat
  (494 (path-there a1))                                         ; futimesat
  (496 (path-mkdir a1))                                         ; mkdirat
  (499 (let ((fd (file-open a1 a2))) (if (< fd 0) (kerr fd) fd))) ; openat
  (501 (path-rename a1 a3))                                     ; renameat
  (503 (if (logbitp 9 a2) (path-rmdir a1) (path-unlink a1)))    ; unlinkat
  (522 (if (and (/= a4 0) (not (timespec-valid-p a4)))
           (kerr -22)
           (let ((usec (if (= a4 0) 0 (timespec-usec a4))))
             (ko-select a0 a1 a2 a3 usec (if (and (/= a4 0) (= (mem-read 64 a4 :le) 0) (= (mem-read 64 (+ a4 8) :le) 0)) 1 0))))) ; pselect
  ;; ---- Sony Orbis OS custom syscalls (532..675, *(unverified: from [PROSPERITY])*) -----------------
  (532 (orbis-regmgr-call a0 a1 a2 a3))                         ; regmgr_call
  (533 (orbis-jitshm-create a0 a1 a2))                          ; jitshm_create
  (534 (orbis-jitshm-alias a0 a1))                              ; jitshm_alias
  (535 (orbis-dynlib-get-list a0 a1 a2))                        ; dl_get_list
  (536 (orbis-dynlib-get-info a0 a1 0))                         ; dl_get_info
  (538 (orbis-evf-create a0 a1 a2))                             ; evf_create
  (539 (orbis-evf-delete a0))                                   ; evf_delete
  (540 (orbis-evf-open a0))                                     ; evf_open
  (541 (if (= (ko-evf-get a0) 0) (kerr -3) 0))                  ; evf_close
  (542 (orbis-evf-wait a0 a1 a2 a3 a4 0))                       ; evf_wait
  (543 (orbis-evf-wait a0 a1 a2 a3 0 1))                        ; evf_trywait
  (544 (orbis-evf-set a0 a1))                                   ; evf_set
  (545 (orbis-evf-clear a0 a1))                                 ; evf_clear
  (546 (orbis-evf-cancel a0 a1 a2))                             ; evf_cancel
  (547 (ko-query-mem-prot a0 a1 a2 a3))                         ; query_memory_protection
  (548 (orbis-batch-map a0 a1 a2))                              ; batch_map
  (549 (orbis-osem-create a0 a1 a2 a3))                         ; osem_create
  (550 (orbis-osem-delete a0))                                  ; osem_delete
  (551 (orbis-osem-open a0))                                    ; osem_open
  (552 (if (= (ko-osem-get a0) 0) (kerr -3) 0))                 ; osem_close
  (553 (orbis-osem-wait a0 a1 a2 0))                            ; osem_wait
  (554 (orbis-osem-wait a0 a1 0 1))                             ; osem_trywait
  (555 (orbis-osem-post a0 a1))                                 ; osem_post
  (556 (orbis-osem-cancel a0 a1 a2))                            ; osem_cancel
  (557 (orbis-namedobj-create a0 a1 a2))                        ; namedobj_create
  (558 (orbis-namedobj-delete a0 a1))                           ; namedobj_delete
  (559 0)                                                       ; set_vm_container
  (560 0)                                                       ; debug_init
  (568 (orbis-budget-create a0))                                ; budget_create
  (569 (orbis-budget-delete a0))                                ; budget_delete
  (570 (if (= a1 0) (kerr -14) (progn (mem-write 32 a1 0 :le) 0))) ; budget_get
  (571 0)                                                       ; budget_set
  (572 (ko-virtual-query a0 a1 a2 a3 0))                        ; virtual_query
  (573 (ko-mdbg-call a0 a1 a2))                                 ; mdbg_call
  (580 (orbis-eport-create a0))                                 ; eport_create
  (581 (orbis-eport-delete a0))                                 ; eport_delete
  (582 (orbis-eport-trigger a0 a1))                             ; eport_trigger
  (583 a0)                                                      ; eport_open
  (584 0)                                                       ; eport_close
  (585 1)                                                       ; is_in_sandbox
  (586 0)                                                       ; dmem_container
  (587 (orbis-authinfo a0 a1))                                  ; get_authinfo
  (588 (if (or (= a0 0) (= a1 0) (= a2 0))
           (kerr -22)
           (let ((end (+ a0 a1)))
             (dotimes (i *vr-count*)
               (when (and (< (aref *vr-start* i) end) (> (aref *vr-end* i) a0)) (setf (aref *vr-name* i) a2)))
             0)))                                               ; mname
  (591 (orbis-dynlib-dlsym a0 a1 a2))                           ; dynlib_dlsym
  (592 (orbis-dynlib-get-list a0 a1 a2))                        ; dynlib_get_list
  (593 (orbis-dynlib-get-info a0 a1 0))                         ; dynlib_get_info
  (594 (orbis-dynlib-load-prx a0 a1 a2 a3))                     ; dynlib_load_prx
  (595 (orbis-dynlib-unload-prx a0))                            ; dynlib_unload_prx
  (596 0)                                                       ; dynlib_do_copy_relocations (done at load)
  (597 0)                                                       ; dynlib_prepare_dlclose
  (598 (orbis-dynlib-get-proc-param a0 a1))                     ; dynlib_get_proc_param
  (599 0)                                                       ; dynlib_process_needed_and_relocate
  (600 (if (= a1 0) (kerr -14) (progn (mem-write 8 (+ a1 (put-literal a1 "/")) 0) 0))) ; sandbox_path
  (601 (ko-mdbg-call a0 a1 a2))                                 ; mdbg_service
  (602 (orbis-randomized-path a0 a1 a2))                        ; randomized_path
  (603 (cond ((not (or (= (wrap 32 a0) 0) (= (wrap 32 a0) 1) (= (wrap 32 a0) #xFFFFFFFF))) (kerr -3))
             ((not (fd-ok a1)) (kerr -9))
             (t (let ((n (fd-free))) (if (< n 0) (kerr -24) (ko-fd-copy a1 n)))))) ; rdup
  (606 0)                                                       ; is_development_mode
  (607 (orbis-authinfo 0 a1))                                   ; get_self_auth_info
  (608 (orbis-dynlib-get-info a0 a2 1))                         ; dynlib_get_info_ex(handle, flags, info)
  (609 0)                                                       ; budget_getid
  (610 (orbis-budget-get-ptype a0))                             ; budget_get_ptype
  (612 (orbis-proc-type-info a0))                               ; get_proc_type_info
  (613 (if (or (= a1 0) (= a2 0))
           (kerr -14)
           (let ((p (floor (- *kmem-next* +kmem-base+) #x4000)))
             (mem-write 64 a1 p :le) (mem-write 64 a2 p :le) 0))) ; get_resident_count
  (614 0)                                                       ; prepare_to_suspend_process
  (615 (if (or (= a1 0) (= a2 0))
           (kerr -14)
           (let ((p (floor (- *kmem-next* +kmem-base+) #x4000)))
             (mem-write 64 a1 p :le) (mem-write 64 a2 p :le) 0))) ; get_resident_fmem_count
  (616 (orbis-thr-get-name a0 a1 a2))                           ; thr_get_name
  (617 (setq *kernel-gpo* (wrap 32 a0)) 0)                      ; set_gpo
  (620 (if (= a1 0) (kerr -22) (kmem-unmap a0 a1)))             ; free_stack
  (622 0)                                                       ; ipmimgr_call
  (623 *kernel-gpo*)                                            ; get_gpo
  (624 (if (= a0 0) (kerr -14) (progn (mem-write 64 a0 *cpu-insns* :le) 0))) ; get_vm_map_timestamp
  (627 (when (/= a0 0) (guest-zero (wrap 32 a0) 32)) 0)         ; get_cpu_usage_all
  (628 (ko-mmap-dmem a0 a1 a2 a3 a4 a5))                        ; mmap_dmem
  (629 (orbis-shm-open a0 a1 a2))                               ; physhm_open
  (630 (orbis-shm-unlink a0))                                   ; physhm_unlink
  (632 (orbis-thr-ucontext a0 0 0))                             ; thr_suspend_ucontext
  (633 (orbis-thr-ucontext a0 0 1))                             ; thr_resume_ucontext
  (634 (orbis-thr-ucontext a0 a1 2))                            ; thr_get_ucontext
  (635 (orbis-thr-ucontext a0 a1 3))                            ; thr_set_ucontext
  (636 0)                                                       ; set_timezone_info
  (637 0)                                                       ; set_phys_fmem_limit
  (638 (unless (= a1 0) (mem-write 64 a1 a0 :le))
       (unless (= a2 0) (mem-write 64 a2 a0 :le) (mem-write 64 (+ a2 8) 0 :le))
       (unless (= a3 0) (mem-write 32 a3 0 :le))
       0)                                                       ; utc_to_localtime
  (639 (if (= a3 0)
           (kerr -22)
           (progn (mem-write 64 a3 0 :le)
                  (unless (= a2 0) (mem-write 64 a2 a0 :le))
                  (unless (= a4 0) (mem-write 32 a4 0 :le))
                  0)))                                          ; localtime_to_utc
  (640 0)                                                       ; set_uevt
  (641 (when (/= a1 0) (guest-zero (wrap 32 a1) 16)) 0)         ; get_cpu_usage_proc
  (642 (when (/= a0 0) (guest-zero (wrap 32 a0) 32)) 0)         ; get_map_statistics
  (643 0)                                                       ; set_chicken_switches
  (646 (when (/= a0 0) (guest-zero (wrap 32 a0) 64)) 0)         ; get_kernel_mem_statistics
  (647 (if (= a1 0) (kerr -22) (progn (mem-write 32 a1 (procparam-sdk) :le) 0))) ; get_sdk_compiled_version
  (648 0)                                                       ; app_state_change
  (649 (orbis-dynlib-get-obj-member a0 a1 a2))                  ; dynlib_get_obj_member
  (650 (orbis-budget-get-ptype-of a0))                          ; budget_get_ptype_of_budget
  (651 0)                                                       ; prepare_to_resume_process
  (652 (setq *cpu-stopped* 1 *exit-code* 0) 0)                  ; process_terminate
  (653 (orbis-blockpool-open a0))                               ; blockpool_open
  (654 (orbis-blockpool-map a0 a1 a2 a3))                       ; blockpool_map
  (655 (orbis-blockpool-unmap a0 a1))                           ; blockpool_unmap
  (656 (orbis-dynlib-get-info a0 a1 1))                         ; dynlib_get_info_for_libdbg
  (657 (orbis-blockpool-batch a0 a1 a2 a3))                     ; blockpool_batch
  (658 (if (fd-ok a0) 0 (kerr -9)))                             ; fdatasync
  (659 (orbis-dynlib-get-list a0 a1 a2))                        ; dynlib_get_list2
  (660 (orbis-dynlib-get-info a0 a1 0))                         ; dynlib_get_info2
  (661 (aio-submit a0 (wrap 32 a1) a3 0))                       ; aio_submit_cmd (read)
  (662 (aio-submit-each a0 (wrap 32 a1) a3 0))                  ; aio_multi_submit
  (663 (aio-many a0 (wrap 32 a1) a2 1))                         ; aio_multi_wait
  (664 (aio-many a0 (wrap 32 a1) a2 0))                         ; aio_multi_poll
  (665 (if (= a1 0) (kerr -14) (progn (mem-write 32 a1 (aio-state a0 1) :le) 0))) ; aio_get_data
  (666 (aio-many a0 (wrap 32 a1) a2 2))                         ; aio_multi_delete
  (667 (aio-many a0 (wrap 32 a1) a2 0))                         ; aio_multi_cancel
  (668 (aio-submit a0 (wrap 32 a1) a3 1))                       ; aio_submit_write
  (669 0)                                                       ; aio_create
  (670 0)                                                       ; aio_destroy
  (671 (if (or (= a0 0) (= a1 0) (= a2 0) (= a3 0))
           (kerr -14)
           (progn (mem-write 32 a0 2048 :le) (mem-write 32 a1 2048 :le)
                  (mem-write 32 a2 2048 :le) (mem-write 32 a3 2048 :le) 0))) ; get_page_table_stats
  (672 (orbis-dynlib-get-list a0 a1 a2))                        ; dynlib_get_list_for_libdbg
  (673 (orbis-blockpool-move a0 a1 a2))                         ; blockpool_move
  (674 (ko-virtual-query a0 a1 a2 a3 1))                        ; virtual_query_all
  (675 (let ((p (kmem-alloc (page-up (max #x200000 a1) #x200000) #x200000)))
         (if (= p 0) (kerr -12) (progn (vrange-add p (page-up (max #x200000 a1) #x200000) 0 0 +vr-reserved+ 0) p))))) ; reserve_2mb_page

;;; ---- Raw x86-64 SYSCALL (0F 05) entry & libkernel syscall()/__syscall() ---------------------------

(defun orbis-syscall-enter (cpu)
  "execute FreeBSD/Orbis SYSCALL (0F 05) on CPU; sets RCX/R11/RFLAGS.CF/RAX unless blocked or RIP changed"
  (declare (type isa.x86:x86 cpu))
  (let* ((gprs (isa.x86:x86-gprs cpu))
         (pc (isa.x86:x86-rip cpu))
         (fl (isa.x86:x86-rflags cpu))
         (num (wrap 32 (aref gprs 0)))
         (a0 (aref gprs 7)) (a1 (aref gprs 6)) (a2 (aref gprs 2))
         (a3 (aref gprs 10)) (a4 (aref gprs 8)) (a5 (aref gprs 9)))
    (declare (type u64 pc fl num a0 a1 a2 a3 a4 a5))
    ;; indirect syscalls: 0 (SYS_syscall) and 198 (SYS___syscall) shift arguments
    (when (or (= num 0) (= num 198))
      (setq num (wrap 32 a0) a0 a1 a1 a2 a2 a3 a3 a4 a4 a5
            a5 (mem-read 64 (+ (aref gprs 4) 8) :le)))
    (when (>= *fmt-verbose* 3)
      (say 3 "syscall: #" (udec num) " (" (hex a0 1) ", " (hex a1 1) ", " (hex a2 1) ", " (hex a3 1)
           ") t" (udec *cur-thread*) " at " (hex pc 8)))
    (let ((seq (thread-wait-seq)) (th *cur-thread*) (res 0))
      (declare (type u64 seq res) (type u32 th))
      (setq *in-raw-syscall* 1)
      (setq res (orbis-syscall-dispatch num a0 a1 a2 a3 a4 a5))
      (setq *in-raw-syscall* 0)
      (thread-call-done seq th)
      (when (and (= *cpu-rip-set* 0) (= *cpu-stopped* 0))
        (setf (aref gprs 1) (wrap 64 (+ pc 2))
              (aref gprs 11) fl)
        (if (and (>= res #x80020000) (< res #x80030000))
            (setf (isa.x86:x86-rflags cpu) (logior fl 1)
                  (aref gprs 0) (- res #x80020000))
            (setf (isa.x86:x86-rflags cpu) (logand fl (lognot 1))
                  (aref gprs 0) (wrap 64 res))))))
  nil)

(defhle "libkernel" "syscall" :ret :i64 :args ((num :i32)) :variadic 1
  (posix-ret (orbis-syscall-dispatch (wrap 32 num) (hle-arg 1) (hle-arg 2) (hle-arg 3)
                                     (hle-arg 4) (hle-arg 5) (stack-arg 0))))

(defhle "libkernel" "__syscall" :ret :i64 :args ((num :i32)) :variadic 1
  (posix-ret (orbis-syscall-dispatch (wrap 32 num) (hle-arg 1) (hle-arg 2) (hle-arg 3)
                                     (hle-arg 4) (hle-arg 5) (stack-arg 0))))
