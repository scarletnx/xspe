;;;; libc.lisp - Horizon ephemeral SVC overlay over xcc's <xcc/sys.h>.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :libc)

;; Horizon kernel SVC #x07 ExitProcess ([SWITCHBREW] SVC ExitProcess): terminates the process immediately
;; without running C atexit handlers or flushing stdio streams.
(defcfun "svcExitProcess" () :void (:clause "Horizon ExitProcess" :os :horizon)
  ("_Exit" 0))

;; Horizon kernel SVC #x0B SleepThread ([SWITCHBREW] SVC SleepThread): positive ns sleeps for that duration;
;; 0 (YieldWithoutCoreMigration), -1 (YieldWithCoreMigration) and -2 (YieldToAnyThread) yield the thread.
(defcfun "svcSleepThread" ((ns "int64_t")) :void (:clause "Horizon SleepThread" :os :horizon)
  (let ((ts (array "uint64_t" 2)))
    (if (> ns 0)
        (progn
          (setf (aref ts 0) (cast "uint64_t" (/ ns 1000000000)))
          (setf (aref ts 1) (cast "uint64_t" (mod ns 1000000000))))
        (progn
          (setf (aref ts 0) 0)
          (setf (aref ts 1) 0)))
    (__xcc-sys "XCC_SYS_NANOSLEEP" (cast :llong (cast "uintptr_t" ts)) 0 0 0 0 0)))
