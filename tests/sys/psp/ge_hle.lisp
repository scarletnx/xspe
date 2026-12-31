;;;; ge_hle.lisp - standalone tests for PSP GE display-list runner and sceGe_user HLE.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies:
;;;;   1. eDRAM queries and address translation width validation
;;;;   2. Display-list enqueue, stall/resume, queue order, EnQueueHead paused start, DeQueue
;;;;   3. Control flow through ISA.GE:GE-EXECUTE: BASE, OFFSET_ADDR, ORIGIN, JUMP, BJUMP,
;;;;      2-level hardware CALL/RET + overflow, and SIGNAL CALL/RET fresh call stack
;;;;   4. Guest MIPS callback execution for SIGNAL (SUSPEND, CONTINUE, PAUSE) and FINISH,
;;;;      both default SDK ($a2 = 0) and SDK 6.60 ($a2 = pc after END)
;;;;   5. PspGeContext save/restore (386-word boundary, busy checks, PspGeListArgs.context)
;;;;   6. sceGeBreak (mode 0/1, ptr/mode validation) and sceGeContinue
;;;;   7. sceGeGetCmd, sceGeGetMtx, sceGeGetStack, and estimated cycle accounting

(in-package :sys.psp)

(defparameter *fails* 0)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (progn
        (incf *fails*)
        (format t "FAIL ~A: got ~S want ~S~%" label got want))))

(defun w32 (addr val)
  (hle-write 32 (logand addr #x1FFFFFFF) (wrap 32 val) :le))

(defun r32 (addr)
  (mem-read 32 (logand addr #x1FFFFFFF) :le))

(defun gword (name &rest kvs)
  (apply #'isa-encode 'isa.ge:ge (intern (symbol-name name) :isa.ge) kvs))

(defun emit-words (base words)
  (let ((a base))
    (dolist (w words)
      (w32 a w)
      (setq a (+ a 4)))
    a))

;; Initialize guest special stubs, RAM allocator, and a dummy current thread stack so
;; MIPS guest callbacks can execute cleanly on *CPU*.
(write-special-stubs)
(mb-init #x08900000 +ram-end+)
(setf (aref *th-stack* 0) #x09FF0000
      (aref *th-stack-size* 0) #x10000
      (aref *th-gp* 0) #x08900000
      (aref (mips-gpr *cpu*) (psp-sp-reg)) #x09FEF000
      *th-cur* 0)
(ge-hle-reset)

;;; ---- 1. eDRAM queries and address translation -------------------------------------------

(check "sceGeEdramGetAddr" (phle-scegeedramgetaddr) #x04000000)
(check "sceGeEdramGetSize" (phle-scegeedramgetsize) #x00200000)
(check "sceGeEdramSetSize valid" (phle-scegeedramsetsize #x00200000) 0)
(check "sceGeEdramSetSize invalid" (phle-scegeedramsetsize #x00100000) #x80000104)
(check "sceGeEdramSetAddrTranslation initial -> 0" (phle-scegeedramsetaddrtranslation 0) 1024)
(check "sceGeEdramSetAddrTranslation 0 -> 2048" (phle-scegeedramsetaddrtranslation 2048) 0)
(check "sceGeEdramSetAddrTranslation invalid" (phle-scegeedramsetaddrtranslation 100) #x800001FE)
(check "sceGeEdramSetAddrTranslation 2048 -> 1024" (phle-scegeedramsetaddrtranslation 1024) 2048)

;;; ---- 2. List enqueue, stall/resume, EnQueueHead, DeQueue, error checks ------------------

(let ((dl #x08810000))
  (emit-words dl
              (list (gword 'ambient-color :r #x11 :g #x22 :b #x33)
                    (gword 'ambient-alpha :alpha #x44)
                    (gword 'finish :arg #x0001)
                    (gword 'end :arg 0)))
  (check "unaligned list rejected" (phle-scegelistenqueue (+ dl 1) 0 #xFFFFFFFF 0) #x80000103)
  (check "unaligned stall rejected" (phle-scegelistenqueue dl (+ dl 2) #xFFFFFFFF 0) #x80000103)
  (let ((q1 (phle-scegelistenqueue dl (+ dl 4) #xFFFFFFFF 0)))
    (check "enqueued stalled status = STALL (3)" (phle-scegelistsync q1 1) 3)
    (check "drawsync(1) while stalled = 3" (phle-scegedrawsync 1) 3)
    (check "first cmd ran before stall" (phle-scegegetcmd +ge-cmd-ambient-color+)
           (gword 'ambient-color :r #x11 :g #x22 :b #x33))
    (check "second cmd not yet run" (phle-scegegetcmd +ge-cmd-ambient-alpha+) (ash +ge-cmd-ambient-alpha+ 24))
    (check "DeQueue active/stalled list returns BUSY" (phle-scegelistdequeue q1) #x80000021)
    (check "EnQueueHead while stalled returns INVALID_VALUE"
           (phle-scegelistenqueuehead dl 0 #xFFFFFFFF 0) #x800001FE)
    (check "Continue while stalled (not paused) returns -1" (phle-scegecontinue) #xFFFFFFFF)
    ;; Unstall -> runs to completion
    (let ((eaten-before *cpu-eaten*))
      (check "UpdateStallAddr to 0 succeeds" (phle-scegelistupdatestalladdr q1 0) 0)
      (check "second cmd ran after unstall" (phle-scegegetcmd +ge-cmd-ambient-alpha+)
             (gword 'ambient-alpha :alpha #x44))
      (check "estimated command cycles accounted" (> *cpu-eaten* eaten-before) t))
    (check "completed list sync = DONE (0)" (phle-scegelistsync q1 1) 0)
    (check "UpdateStallAddr on completed returns ALREADY" (phle-scegelistupdatestalladdr q1 0) #x80000020)
    (check "DeQueue completed returns BUSY" (phle-scegelistdequeue q1) #x80000021)
    ;; EnQueueHead on empty queue starts PAUSED and can be DeQueued
    (let ((qh (phle-scegelistenqueuehead dl 0 #xFFFFFFFF 0)))
      (check "EnQueueHead starts PAUSED (4)" (phle-scegelistsync qh 1) 4)
      (check "DeQueue unstarted head succeeds" (phle-scegelistdequeue qh) 0)
      (check "sync on dequeued head returns INVALID_ID" (phle-scegelistsync qh 1) #x80000100))
    ;; DrawSync(0) clears completed slots
    (check "DrawSync(0) returns 0" (phle-scegedrawsync 0) 0)
    (check "completed list freed after DrawSync(0)" (phle-scegelistsync q1 1) #x80000100)))

;;; ---- 3. Control flow: BASE/ORIGIN/JUMP/BJUMP, 2-deep CALL/RET, SIGNAL CALL/RET ----------

(let ((dl-main #x08811000)
      (dl-sub1 #x08811100)
      (dl-sub2 #x08811200)
      (dl-sub3 #x08811300)
      (dl-sig  #x08811400)
      (dl-sig-sub #x08811500))
  ;; Main: BASE 0, ORIGIN, BJUMP over marker-skip (after BBOX 0), CALL sub1, FINISH
  (emit-words dl-main
              (list (gword 'base :base 0)
                    (gword 'origin)                                 ; offset = dl-main + 4
                    (gword 'bounding-box :count 0)                  ; outside -> BJUMP taken
                    (gword 'bjump :addr #x10)                       ; -> dl-main + 4 + 0x10 = dl-main + 0x14 (idx 5)
                    (gword 'material-emissive :r #xEE)              ; idx 4: skipped!
                    (gword 'base :base #x08)                        ; idx 5
                    (gword 'offset-addr :offset 0)
                    (gword 'call :addr (logand dl-sub1 #xFFFFFF))   ; depth 1
                    (gword 'finish :arg 0)
                    (gword 'end :arg 0)))
  ;; sub1: CALL sub2, RET
  (emit-words dl-sub1
              (list (gword 'ambient-color :r #x01)
                    (gword 'call :addr (logand dl-sub2 #xFFFFFF))   ; depth 2
                    (gword 'ret)))
  ;; sub2: attempt depth-3 CALL sub3 (overflows hw stack, must NOT jump!), then SIGNAL CALL dl-sig, RET
  (emit-words dl-sub2
              (list (gword 'call :addr (logand dl-sub3 #xFFFFFF))   ; depth 3 overflow -> skipped!
                    (gword 'signal :behavior #x11 :arg (ash dl-sig -16))
                    (gword 'end :arg (logand dl-sig #xFFFF))
                    (gword 'material-diffuse :r #x22)               ; runs after SIGNAL RET
                    (gword 'ret)))
  ;; sub3: poison register (must NEVER execute due to hw stack depth 2)
  (emit-words dl-sub3
              (list (gword 'material-specular :r #xFF)
                    (gword 'ret)))
  ;; dl-sig: inside SIGNAL CALL, hw stack is fresh so CALL dl-sig-sub succeeds, then SIGNAL RET
  (emit-words dl-sig
              (list (gword 'base :base #x08)
                    (gword 'call :addr (logand dl-sig-sub #xFFFFFF))
                    (gword 'signal :behavior #x12 :arg 0)
                    (gword 'end :arg 0)))
  (emit-words dl-sig-sub
              (list (gword 'fog-color :r #x55)
                    (gword 'ret)))
  (ge-hle-reset)
  (let ((q (phle-scegelistenqueue dl-main 0 #xFFFFFFFF 0)))
    (check "control-flow list completed" (phle-scegelistsync q 1) 0)
    (check "BJUMP skipped word 4" (phle-scegegetcmd +ge-cmd-material-emissive+) (ash +ge-cmd-material-emissive+ 24))
    (check "sub1 ran" (phle-scegegetcmd +ge-cmd-ambient-color+) (gword 'ambient-color :r #x01))
    (check "depth-3 hw CALL did not jump" (phle-scegegetcmd +ge-cmd-material-specular+) (ash +ge-cmd-material-specular+ 24))
    (check "depth-3 overflow counted" (ge-call-overflows *ge*) 1)
    (check "SIGNAL CALL got fresh hw CALL stack" (phle-scegegetcmd +ge-cmd-fog-color+)
           (gword 'fog-color :r #x55))
    (check "SIGNAL RET resumed sub2" (phle-scegegetcmd +ge-cmd-material-diffuse+)
           (gword 'material-diffuse :r #x22))
    (phle-scegedrawsync 0)))

;;; ---- 4. Guest MIPS callbacks (SIGNAL SUSPEND/PAUSE & FINISH, SDK 0 vs 6.60 $a2) ---------

;; Tiny MIPS callback at #x08812000:
;;   sw $a0, 0($a1)   ; #xACA40000
;;   sw $a2, 4($a1)   ; #xACA60004
;;   jr $ra           ; #x03E00008
;;   nop              ; #x00000000
(let ((cb-code #x08812000)
      (sig-out #x08812100)
      (fin-out #x08812120)
      (cb-data #x08812140)
      (dl      #x08812200))
  (emit-words cb-code '(#xACA40000 #xACA60004 #x03E00008 #x00000000))
  (emit-words cb-data (list cb-code sig-out cb-code fin-out))
  (emit-words dl
              (list (gword 'signal :behavior #x01 :arg #x1234)      ; +0: SUSPEND
                    (gword 'end :arg 0)                             ; +4: pc-after-end = dl + 8
                    (gword 'signal :behavior #x03 :arg #x5678)      ; +8: PAUSE (delivered at next FINISH+END)
                    (gword 'end :arg 0)                             ; +12
                    (gword 'finish :arg 0)                          ; +16: delivers PAUSE callback
                    (gword 'end :arg 0)                             ; +20: pc-after-end = dl + 24
                    (gword 'finish :arg #xABCD)                     ; +24: FINISH
                    (gword 'end :arg 0)))                           ; +28: pc-after-end = dl + 32
  (ge-hle-reset)
  (let ((cbid (phle-scegesetcallback cb-data)))
    (check "sceGeSetCallback returns slot 0" cbid 0)
    ;; Default SDK (0): $a2 must be 0
    (w32 sig-out 0) (w32 (+ sig-out 4) #xDEAD)
    (w32 fin-out 0) (w32 (+ fin-out 4) #xDEAD)
    (phle-scekernelsetcompiledsdkversion 0)
    (let ((q (phle-scegelistenqueue dl 0 cbid 0)))
      (check "SIGNAL PAUSE stopped list in PAUSED (4)" (phle-scegelistsync q 1) 4)
      (check "SIGNAL PAUSE callback received id 0x5678" (r32 sig-out) #x5678)
      (check "SDK 0 callback $a2 = 0" (r32 (+ sig-out 4)) 0)
      (check "FINISH not yet called while paused" (r32 fin-out) 0)
      (check "sceGeContinue resumes paused list" (phle-scegecontinue) 0)
      (check "list DONE after continue" (phle-scegelistsync q 1) 0)
      (check "FINISH callback received id 0xABCD" (r32 fin-out) #xABCD)
      (check "SDK 0 FINISH $a2 = 0" (r32 (+ fin-out 4)) 0)
      (phle-scegedrawsync 0))
    ;; SDK 6.60 (#x06060010): $a2 must be PC right after END
    (phle-scekernelsetcompiledsdkversion #x06060010)
    (let ((q (phle-scegelistenqueue dl 0 cbid 0)))
      (check "SDK 6.60 SIGNAL PAUSE $a2 = dl+24" (r32 (+ sig-out 4)) (+ dl 24))
      (phle-scegecontinue)
      (check "SDK 6.60 FINISH $a2 = dl+32" (r32 (+ fin-out 4)) (+ dl 32))
      (check "list DONE" (phle-scegelistsync q 1) 0)
      (phle-scegedrawsync 0))
    (phle-scekernelsetcompiledsdkversion 0)
    (check "sceGeUnsetCallback succeeds" (phle-scegeunsetcallback cbid) 0)
    (check "double unset returns INVALID_ID" (phle-scegeunsetcallback cbid) #x80000100)))

;;; ---- 5. PspGeContext save/restore, Break(0/1), and GetMtx -------------------------------

(let ((ctx-buf  #x08813000)
      (ctx2-buf #x08813800)
      (mtx-buf  #x08814000)
      (args-buf #x08814100)
      (dl       #x08814200))
  (ge-hle-reset)
  ;; Sentinel at word 386 must remain untouched by sceGeSaveContext
  (dotimes (i 400) (w32 (+ ctx-buf (* i 4)) #xCCCCCCCC))
  (emit-words dl
              (list (gword 'lighting-enable :enable 1)
                    (gword 'world-matrix-number :index 0)
                    (gword 'world-matrix-data :data #x3F8000)
                    (gword 'finish :arg 0)
                    (gword 'end :arg 0)))
  ;; Run list with PspGeListArgs.context pointing to ctx-buf (saves before list, restores after)
  (emit-words args-buf (list 8 ctx-buf))
  (let ((q (phle-scegelistenqueue dl (+ dl 4) #xFFFFFFFF args-buf)))
    (check "busy SaveContext returns -1" (phle-scegesavecontext ctx2-buf) #xFFFFFFFF)
    (check "busy RestoreContext returns BUSY" (phle-scegerestorecontext ctx2-buf) #x80000021)
    (check "LIGHTINGENABLE set while stalled" (phle-scegegetcmd +ge-cmd-lighting-enable+) #x17000001)
    (check "saved context word 26 = LIGHTINGENABLE (17000000)" (r32 (+ ctx-buf (* 26 4))) #x17000000)
    (check "context word 386 sentinel untouched" (r32 (+ ctx-buf (* 386 4))) #xCCCCCCCC)
    ;; Break(0) pauses stalled list
    (check "sceGeBreak(0) returns qid" (phle-scegebreak 0 0) q)
    (check "second sceGeBreak(0) on paused returns BUSY" (phle-scegebreak 0 0) #x80000021)
    (check "SaveContext succeeds while paused" (phle-scegesavecontext ctx2-buf) 0)
    (check "sceGeContinue unpauses stalled list" (phle-scegecontinue) 0)
    ;; Unstall -> completes & automatically restores ctx-buf (LIGHTINGENABLE returns to 17000000)
    (phle-scegelistupdatestalladdr q 0)
    (check "PspGeListArgs.context restored LIGHTINGENABLE to 17000000"
           (phle-scegegetcmd +ge-cmd-lighting-enable+) #x17000000)
    ;; Manual RestoreContext from ctx2-buf restores LIGHTINGENABLE = 1
    (check "manual RestoreContext succeeds" (phle-scegerestorecontext ctx2-buf) 0)
    (check "manual RestoreContext restored LIGHTINGENABLE to 1"
           (phle-scegegetcmd +ge-cmd-lighting-enable+) #x17000001)
    ;; Run dl without context so WORLD mtx[0] persists for sceGeGetMtx
    (phle-scegelistenqueue dl 0 #xFFFFFFFF 0)
    (check "WORLD mtx[0] readable via sceGeGetMtx"
           (progn (phle-scegegetmtx +ge-matrix-world+ mtx-buf) (r32 mtx-buf))
           #x3F8000)
    (check "sceGeGetMtx invalid index" (phle-scegegetmtx 12 mtx-buf) #x80000102)
    (check "sceGeGetCmd invalid index" (phle-scegegetcmd 256) #x80000102)
    (check "sceGeGetStack idle returns 0" (phle-scegegetstack 0 mtx-buf) 0)
    (check "sceGeBreak invalid mode" (phle-scegebreak 2 0) #x80000107)
    (check "sceGeBreak invalid ptr" (phle-scegebreak 0 #x7FFFFFF0) #x80000023)
    (check "sceGeBreak empty queue returns ALREADY" (phle-scegebreak 1 0) #x80000020)
    (phle-scegedrawsync 0)))

(if (= *fails* 0)
    (format t "all psp_ge_hle checks passed~%")
    (error "~D psp_ge_hle checks FAILED" *fails*))
