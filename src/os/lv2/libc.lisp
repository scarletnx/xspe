;;;; libc.lisp - LV2 (__PS3__) ephemeral libc and syscall overlay over xcc's <xcc/sys.h>.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Maps LV2 user-space system calls declared in src/os/lv2/svc.lisp onto the bitcode's portable sys call so
;;;; programs compiled under __PS3__ run freestanding on xcc's C library with zero host syslibs.

(in-package :libc)

;; CellOS LV2 sysPrxForUser sys_process_exit ([PSL1GHT] ppu/include/sys/process.h; src/sys/ps3/lv2/prx4user.lisp):
;; the C library's exit() runs C atexit handlers and flushes stdio streams before calling sys_process_exit,
;; so sys_process_exit itself terminates the process directly via _Exit (matching _sys_process_exit).
(defcfun "sys_process_exit" ((status :int)) :void (:clause "LV2 sys_process_exit" :os :lv2)
  ("_Exit" status))

(defcfun "sys_timer_usleep" ((usec "uint64_t")) :int (:clause "LV2 sys_timer_usleep" :os :lv2)
  (let ((ts (array "uint64_t" 2)))
    (setf (aref ts 0) (/ usec 1000000))
    (setf (aref ts 1) (* (mod usec 1000000) 1000))
    (if (< (__xcc-sys "XCC_SYS_NANOSLEEP" (cast :llong (cast "uintptr_t" ts)) 0 0 0 0 0) 0)
        (return -1)
        (return 0))))

(defcfun "sys_timer_sleep" ((sec :uint)) :int (:clause "LV2 sys_timer_sleep" :os :lv2)
  (let ((ts (array "uint64_t" 2)))
    (setf (aref ts 0) (cast "uint64_t" sec))
    (setf (aref ts 1) 0)
    (if (< (__xcc-sys "XCC_SYS_NANOSLEEP" (cast :llong (cast "uintptr_t" ts)) 0 0 0 0 0) 0)
        (return -1)
        (return 0))))

(defcfun "sys_time_get_current_time" ((sec (* "int64_t")) (nsec (* "int64_t"))) :int
    (:clause "LV2 sys_time_get_current_time" :os :lv2)
  (let ((ts (array "uint64_t" 2)))
    (when (< (__xcc-sys "XCC_SYS_CLOCK" 0 (cast :llong (cast "uintptr_t" ts)) 0 0 0 0) 0)
      (return -1))
    (when sec (setf (deref sec) (cast "int64_t" (aref ts 0))))
    (when nsec (setf (deref nsec) (cast "int64_t" (aref ts 1))))
    (return 0)))

(defcfun "sys_tty_write" ((ch :int) (buf (const (* :void))) (len "uint32_t") (pwritelen (* "uint32_t"))) :int
    (:clause "LV2 sys_tty_write" :os :lv2)
  (let ((fd :int (? (= ch 2) 2 1))
        (r :llong (__xcc-sys "XCC_SYS_WRITE" fd (cast :llong (cast "uintptr_t" buf)) (cast :llong len) 0 0 0)))
    (when (< r 0)
      (when pwritelen (setf (deref pwritelen) 0))
      (return -1))
    (when pwritelen (setf (deref pwritelen) (cast "uint32_t" r)))
    (return 0)))
