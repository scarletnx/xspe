;;;; agcpatch.lisp - libSceAgc's packet sizes, the patches of written packets, predication, packet info.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The GetSize functions give the bytes the matching writer (agcdcb.lisp, agcacb.lisp) takes; their
;;;; numbers are KytyPS5's src/libs/agc.cpp [KYTYPS5] and AnyPS5's libSceAgc [ANYPS5], which agree on
;;;; every one (the ACB's are the DCB's). The patches change a field of a packet already written, after
;;;; checking its opcode; a packet of another kind is AGC_ERROR_INVALID_PACKET (KytyPS5's answer; AnyPS5
;;;; raises a guest exception there instead). Field positions are the writers': PM4 type-3 headers have
;;;; the count - 2 in 29:16, the opcode in 15:8, R in 7:2 and the predicate in bit 0.

(in-package :sys.ps5)

(defconstant +pm4-op-cond-exec+ #x22)
(defconstant +pm4-op-write-data+ #x37)
(defconstant +pm4-op-indirect-buffer+ #x3F)
(defconstant +pm4-op-release-mem+ #x49)
(defconstant +pm4-op-dma-data+ #x50)
(defconstant +pm4-op-acquire-mem+ #x58)
(defconstant +pm4-op-rewind+ #x59)
(defconstant +agc-branch-dwords+ 14)                 ; CbBranch's INDIRECT_BUFFER: 14 dwords

(defun agc-op (cmd)
  "the opcode of the packet at CMD"
  (declare (type u64 cmd))
  (ldb (byte 8 8) (mem-read 32 cmd :le)))

(defun agc-set-dw (cmd i keep v)
  "dword I of the packet at CMD: its KEEP bits kept, V's others"
  (declare (type u64 cmd i keep v))
  (let ((a (+ cmd (* 4 i))))
    (mem-write 32 a (logior (logand (mem-read 32 a :le) keep) (logand v (logand (lognot keep) #xFFFFFFFF))) :le)
    0))

;;; ---- sizes (bytes) -------------------------------------------------------------------------------

(defmacro define-agc-size (name bytes)
  "NAME () -> BYTES, the size of its writer's packets"
  `(defhle "libSceAgc" ,name () ,bytes))

(define-agc-size "sceAgcDcbAcquireMemGetSize" 32)
(define-agc-size "sceAgcAcbAcquireMemGetSize" 32)
(define-agc-size "sceAgcDcbAtomicGdsGetSize" 44)
(define-agc-size "sceAgcAcbAtomicGdsGetSize" 44)
(define-agc-size "sceAgcDcbAtomicMemGetSize" 36)
(define-agc-size "sceAgcAcbAtomicMemGetSize" 36)
(define-agc-size "sceAgcDcbCondExecGetSize" 20)
(define-agc-size "sceAgcAcbCondExecGetSize" 20)
(define-agc-size "sceAgcDcbCopyDataGetSize" 24)
(define-agc-size "sceAgcAcbCopyDataGetSize" 24)
(define-agc-size "sceAgcDcbDispatchIndirectGetSize" 12)
(define-agc-size "sceAgcAcbDispatchIndirectGetSize" 16)    ; the ACB's has the address: 4 dwords
(define-agc-size "sceAgcDcbDmaDataGetSize" 28)
(define-agc-size "sceAgcAcbDmaDataGetSize" 28)
(define-agc-size "sceAgcAcbEventWriteGetSize" 8)
(define-agc-size "sceAgcDcbJumpGetSize" 16)
(define-agc-size "sceAgcAcbJumpGetSize" 16)
(define-agc-size "sceAgcDcbPrimeUtcl2GetSize" 20)
(define-agc-size "sceAgcAcbPrimeUtcl2GetSize" 20)
(define-agc-size "sceAgcDcbQueueEndOfShaderActionGetSize" 32)
(define-agc-size "sceAgcAcbQueueEndOfShaderActionGetSize" 32)
(define-agc-size "sceAgcDcbRewindGetSize" 8)
(define-agc-size "sceAgcAcbRewindGetSize" 8)
(define-agc-size "sceAgcCbBranchGetSize" 56)                ; +agc-branch-dwords+ dwords
(define-agc-size "sceAgcCbCondWriteGetSize" 36)
(define-agc-size "sceAgcCbQueueEndOfPipeActionGetSize" 32)
(define-agc-size "sceAgcDcbDrawIndexAutoGetSize" 12)
(define-agc-size "sceAgcDcbDrawIndexGetSize" 24)
(define-agc-size "sceAgcDcbDrawIndexIndirectGetSize" 20)
(define-agc-size "sceAgcDcbDrawIndexIndirectMultiGetSize" 64)
(define-agc-size "sceAgcDcbDrawIndexMultiInstancedGetSize" 60)
(define-agc-size "sceAgcDcbDrawIndexOffsetGetSize" 20)
(define-agc-size "sceAgcDcbDrawIndirectGetSize" 20)
(define-agc-size "sceAgcDcbDrawIndirectMultiGetSize" 64)
(define-agc-size "sceAgcDcbEndOcclusionQueryGetSize" 16)
(define-agc-size "sceAgcDcbGetLodStatsGetSize" 20)
(define-agc-size "sceAgcDcbSetBaseDispatchIndirectArgsGetSize" 16)
(define-agc-size "sceAgcDcbSetBaseDrawIndirectArgsGetSize" 16)
(define-agc-size "sceAgcDcbSetBoolPredicationEnableGetSize" 16)
(define-agc-size "sceAgcDcbSetZPassPredicationEnableGetSize" 16)
(define-agc-size "sceAgcDcbSetPredicationDisableGetSize" 16)
(define-agc-size "sceAgcDcbSetCxRegisterDirectGetSize" 12)
(define-agc-size "sceAgcDcbSetShRegisterDirectGetSize" 12)
(define-agc-size "sceAgcDcbSetUcRegisterDirectGetSize" 12)
(define-agc-size "sceAgcDcbSetIndexBufferGetSize" 12)
(define-agc-size "sceAgcDcbSetIndexCountGetSize" 8)
(define-agc-size "sceAgcDcbSetIndexIndirectArgsGetSize" 16)
(define-agc-size "sceAgcDcbSetIndexSizeGetSize" 12)
(define-agc-size "sceAgcDcbSetNumInstancesGetSize" 8)
(define-agc-size "sceAgcDcbStallCommandBufferParserGetSize" 8)

;; the indirect register sets (count): 5 dwords whatever the count
(defhle "libSceAgc" "sceAgcDcbSetCxRegistersIndirectGetSize" :ret :u32 :args ((n :u32)) (progn n 20))
(defhle "libSceAgc" "sceAgcDcbSetShRegistersIndirectGetSize" :ret :u32 :args ((n :u32)) (progn n 20))
(defhle "libSceAgc" "sceAgcDcbSetUcRegistersIndirectGetSize" :ret :u32 :args ((n :u32)) (progn n 20))

;; the direct register lists (count): 3 dwords a register (a 32-bit byte count, wrapping)
(defhle "libSceAgc" "sceAgcCbSetShRegistersDirectGetSize" :ret :u32 :args ((n :u32)) (wrap 32 (* 12 (logand n #xFFFFFFFF))))
(defhle "libSceAgc" "sceAgcCbSetUcRegistersDirectGetSize" :ret :u32 :args ((n :u32)) (wrap 32 (* 12 (logand n #xFFFFFFFF))))
;; a UCONFIG range (values): the header, the offset, the values
(defhle "libSceAgc" "sceAgcCbSetUcRegisterRangeDirectGetSize" :ret :u32 :args ((n :u32)) (wrap 32 (* 4 (+ (logand n #xFFFFFFFF) 2))))

;; (event type): 16 for the two events #x38 and #x39 (their EVENT_WRITE has an address), else 8
(defhle "libSceAgc" "sceAgcDcbEventWriteGetSize" :ret :u64 :args ((ev :u8)) (if (= (logand ev #xFE) #x38) 16 8))
;; (dwords): WRITE_DATA's 4 dwords and the data
(defhle "libSceAgc" "sceAgcDcbWriteDataGetSize" :ret :u32 :args ((n :u32)) (wrap 32 (+ (* 4 (logand n #xFFFFFFFF)) 16)))
;; (size: 0 a 32-bit wait, 1 a 64-bit one): the tags and WAIT_REG_MEM(_64): 14 or 16 dwords, else 0
(defun agc-wait-on-address-size (size)
  (declare (type u64 size))
  (case (logand size #xFFFFFFFF) (0 56) (1 64) (t 0)))
(defhle "libSceAgc" "sceAgcDcbWaitOnAddressGetSize" :ret :u32 :args ((size :u32)) (agc-wait-on-address-size size))
(defhle "libSceAgc" "sceAgcAcbWaitOnAddressGetSize" :ret :u64 :args ((size :u32)) (agc-wait-on-address-size (logand size #xFF)))
;; (query type): 0 (occlusion) 16, 1 (with the per-RB pipeline stats) #x120, others 0 [ANYPS5 only]
(defhle "libSceAgc" "sceAgcDcbBeginOcclusionQueryGetSize" :ret :u32 :args ((type :i32))
  (case (logand type #xFFFFFFFF) (0 #x10) (1 #x120) (t 0)))
;; (operation): 0 clear 5 dwords, 1 push and 2 pop 27, 3 push-and-clear 32, others 0
(defhle "libSceAgc" "sceAgcDcbContextStateOpGetSize" :ret :u64 :args ((op :u32))
  (case (logand op #xFFFFFFFF) (0 20) ((1 2) 108) (3 128) (t 0)))

;;; ---- packet info ---------------------------------------------------------------------------------

;; (packet) -> its dwords: 1 for the one-dword NOP (header #xFFFF10xx), else the count + 2
(defun agc-packet-dwords (h)
  (declare (type u64 h))
  (if (= (logand h #x3FFFFF00) #x3FFF1000) 1 (+ (ldb (byte 14 16) h) 2)))
(defhle "libSceAgc" "sceAgcGetPacketSize" :ret :u32 :args ((cmd :addr)) (agc-packet-dwords (mem-read 32 cmd :le)))

;; (u32 **addr, packet, type): agcdcb.lisp's AGC-PAYLOAD-ADDRESS
(defhle "libSceAgc" "sceAgcGetDataPacketPayloadAddress" :ret :i32 :args ((out :addr) (cmd :addr) (type :i32)) (agc-payload-address out cmd type))

;; (MemoryRange {u64 base, u64 size} *, packet, type) -> 0: that payload and its bytes (the count's
;; dwords; type 0 one more)
(defhle "libSceAgc" "sceAgcGetDataPacketPayloadRange" :ret :i32 :args ((range :addr) (cmd :addr) (type :i32))
  (let* ((h (mem-read 32 cmd :le)) (bytes (* 4 (ldb (byte 14 16) h))))
    (cond ((/= (logand type #xFFFFFFFF) 0)
           (mem-write 64 range (+ cmd 8) :le) (mem-write 64 (+ range 8) bytes :le))
          ((= (logand (lognot h) #x3FFF0000) 0)
           (mem-write 64 range 0 :le) (mem-write 64 (+ range 8) 0 :le))
          (t (mem-write 64 range (+ cmd 4) :le) (mem-write 64 (+ range 8) (+ bytes 4) :le)))
    0))

;;; ---- predication ---------------------------------------------------------------------------------

;; (packet, predication) -> 0: the header's bit 0 is 1 when the (u8) predication is 1
(defhle "libSceAgc" "sceAgcSetPacketPredication" :ret :i32 :args ((cmd :addr) (pred :u32))
  (agc-set-dw cmd 0 #xFFFFFFFE (if (= (logand pred #xFF) 1) 1 0)))

;; (start, end, predication) -> 0: the same for every packet from START up to END. A type-2 filler
;; dword or a one-dword NOP is one dword long [ANYPS5]; a type-0 or type-1 header stops the walk, an
;; invalid packet
(defhle "libSceAgc" "sceAgcSetRangePredication" :ret :i32 :args ((start :addr) (end :addr) (pred :u32))
  (let ((p start) (bit (if (= (logand pred #xFF) 1) 1 0)) (r 0))
    (loop while (< p end) do
      (let* ((h (mem-read 32 p :le)) (type (ldb (byte 2 30) h)))
        (cond ((or (= type 2) (= (logand h #x3FFFFF00) #x3FFF1000)) (setq p (+ p 4)))
              ((= type 3) (mem-write 32 p (logior (logand h #xFFFFFFFE) bit) :le)
               (setq p (+ p (* 4 (agc-packet-dwords h)))))
              (t (setq r +agc-error-invalid-packet+) (setq p end)))))
    r))

;;; ---- patches -------------------------------------------------------------------------------------

;; (ACQUIRE_MEM packet, engine): dword 1's bit 31 (0 the micro engine, 1 the prefetch parser)
(defhle "libSceAgc" "sceAgcAcquireMemSetEngine" :ret :i32 :args ((cmd :addr) (engine :u8))
  (if (= (agc-op cmd) +pm4-op-acquire-mem+)
      (agc-set-dw cmd 1 #x7FFFFFFF (ash (logand engine 1) 31))
      +agc-error-invalid-packet+))

;; (REWIND packet, state): dword 1's bit 31, the valid bit the parser waits on; the rest kept (KytyPS5;
;; AnyPS5 writes the bit alone)
(defun agc-rewind-patch (cmd state)
  (declare (type u64 cmd state))
  (if (= (agc-op cmd) +pm4-op-rewind+)
      (agc-set-dw cmd 1 #x7FFFFFFF (ash (logand state 1) 31))
      +agc-error-invalid-packet+))
(defhle "libSceAgc" "sceAgcRewindPatchSetRewindState" :ret :i32 :args ((cmd :addr) (state :u8)) (agc-rewind-patch cmd (logand state #xFF)))
(defhle "libSceAgc" "sceAgcAsyncRewindPatchSetRewindState" :ret :i32 :args ((cmd :addr) (state :u8)) (agc-rewind-patch cmd (logand state #xFF)))

;; (COND_EXEC packet, command address): dwords 1-2, dword 1's bits 1:0 kept
(defun agc-cond-exec-address (cmd addr)
  (declare (type u64 cmd addr))
  (if (= (agc-op cmd) +pm4-op-cond-exec+)
      (progn (agc-set-dw cmd 1 3 addr) (agc-set-dw cmd 2 0 (ash addr -32)))
      +agc-error-invalid-packet+))
(defhle "libSceAgc" "sceAgcCondExecPatchSetCommandAddress" :ret :i32 :args ((cmd :addr) (addr :addr)) (agc-cond-exec-address cmd addr))
(defhle "libSceAgc" "sceAgcAsyncCondExecPatchSetCommandAddress" :ret :i32 :args ((cmd :addr) (addr :addr)) (agc-cond-exec-address cmd addr))

;; (COND_EXEC packet, end of the conditional dwords): their count (from past the 5-dword packet) in
;; dword 4's 13:0
(defun agc-cond-exec-end (cmd end)
  (declare (type u64 cmd end))
  (if (= (agc-op cmd) +pm4-op-cond-exec+)
      (agc-set-dw cmd 4 #xFFFFC000 (- (ash (wrap 32 (- end cmd)) -2) 5))
      +agc-error-invalid-packet+))
(defhle "libSceAgc" "sceAgcCondExecPatchSetEnd" :ret :i32 :args ((cmd :addr) (end :addr)) (agc-cond-exec-end cmd end))
(defhle "libSceAgc" "sceAgcAsyncCondExecPatchSetEnd" :ret :i32 :args ((cmd :addr) (end :addr)) (agc-cond-exec-end cmd end))

;; (WRITE_DATA packet, ...): the compute queue's address (no alignment asked), the destination
;; (graphics: bit 0 in dword 1's 30, bits 4:1 at 11:8; compute: 4 bits at 11:8), the cache policy 26:25
(defhle "libSceAgc" "sceAgcAsyncWriteDataPatchSetAddressOrOffset" :ret :i32 :args ((cmd :addr) (addr :u64))
  (if (= (agc-op cmd) +pm4-op-write-data+)
      (progn (agc-set-dw cmd 2 0 addr) (agc-set-dw cmd 3 0 (ash addr -32)))
      +agc-error-invalid-packet+))
(defhle "libSceAgc" "sceAgcWriteDataPatchSetDst" :ret :i32 :args ((cmd :addr) (dst :u8))
  (if (= (agc-op cmd) +pm4-op-write-data+)
      (agc-set-dw cmd 1 #xBFFFF0FF (logior (ash (logand dst 1) 30) (ash (logand dst #x1E) 7)))
      +agc-error-invalid-packet+))
(defhle "libSceAgc" "sceAgcAsyncWriteDataPatchSetDst" :ret :i32 :args ((cmd :addr) (dst :u8))
  (if (= (agc-op cmd) +pm4-op-write-data+)
      (agc-set-dw cmd 1 #xFFFFF0FF (ash (logand dst #xF) 8))
      +agc-error-invalid-packet+))
(defun agc-write-data-policy (cmd policy)
  (declare (type u64 cmd policy))
  (if (= (agc-op cmd) +pm4-op-write-data+)
      (agc-set-dw cmd 1 #xF9FFFFFF (ash (logand policy 3) 25))
      +agc-error-invalid-packet+))
(defhle "libSceAgc" "sceAgcWriteDataPatchSetCachePolicy" :ret :i32 :args ((cmd :addr) (policy :u8)) (agc-write-data-policy cmd policy))
(defhle "libSceAgc" "sceAgcAsyncWriteDataPatchSetCachePolicy" :ret :i32 :args ((cmd :addr) (policy :u8)) (agc-write-data-policy cmd policy))

;; (DMA_DATA packet, address): the destination in dwords 4-5, the source (or immediate) in 2-3
(defun agc-dma-patch (cmd i v)
  (declare (type u64 cmd i v))
  (if (= (agc-op cmd) +pm4-op-dma-data+)
      (progn (agc-set-dw cmd i 0 v) (agc-set-dw cmd (1+ i) 0 (ash v -32)))
      +agc-error-invalid-packet+))
(defhle "libSceAgc" "sceAgcDmaDataPatchSetDstAddressOrOffset" :ret :i32 :args ((cmd :addr) (addr :u64)) (agc-dma-patch cmd 4 addr))
(defhle "libSceAgc" "sceAgcDmaDataPatchSetSrcAddressOrOffsetOrImmediate" :ret :i32 :args ((cmd :addr) (addr :u64)) (agc-dma-patch cmd 2 addr))

;; (jump packet: INDIRECT_BUFFER, target, dwords): the target with dword 1's bits 1:0 kept, the count
;; in dword 3's 19:0 (the cache policy and the rest kept)
(defhle "libSceAgc" "sceAgcJumpPatchSetTarget" :ret :i32 :args ((cmd :addr) (target :addr) (size :u32))
  (if (= (agc-op cmd) +pm4-op-indirect-buffer+)
      (progn (agc-set-dw cmd 1 3 target) (agc-set-dw cmd 2 0 (ash target -32))
             (agc-set-dw cmd 3 #xFFF00000 size))
      +agc-error-invalid-packet+))

;; CbBranch's 14-dword INDIRECT_BUFFER: the compare address in dwords 2-3, the then target in 8-10,
;; the else target in 11-13 (address, then the count in 19:0 and the cache policy in 29:28). A packet
;; of another opcode or size is invalid (the fields lie past a jump's 4 dwords)
(defun agc-branch-p (cmd)
  (declare (type u64 cmd))
  (= (logand (mem-read 32 cmd :le) #xFFFFFF00) (logand (agc-pm4 +agc-branch-dwords+ +pm4-op-indirect-buffer+) #xFFFFFF00)))
(defun agc-branch-target (cmd i policy target size)
  "slot I's target; POLICY 4 keeps the slot's cache policy"
  (declare (type u64 cmd i policy target size))
  (if (agc-branch-p cmd)
      (progn (agc-set-dw cmd i 3 target) (agc-set-dw cmd (1+ i) 0 (ash target -32))
             (if (= policy 4)
                 (agc-set-dw cmd (+ i 2) #xFFF00000 size)
                 (agc-set-dw cmd (+ i 2) #xCFF00000 (logior (logand size #xFFFFF) (ash (logand policy 3) 28)))))
      +agc-error-invalid-packet+))
(defhle "libSceAgc" "sceAgcBranchPatchSetThenTarget" :ret :i32 :args ((cmd :addr) (target :addr) (size :u32)) (agc-branch-target cmd 8 4 target size))
(defhle "libSceAgc" "sceAgcBranchPatchSetElseTarget" :ret :i32 :args ((cmd :addr) (target :addr) (size :u32)) (agc-branch-target cmd 11 4 target size))
(defhle "libSceAgc" "sceAgcBranchPatchSetThenTarget_0300" :ret :i32 :args ((cmd :addr) (policy :u8) (target :addr) (size :u32))
  (agc-branch-target cmd 8 (logand policy 3) target size))
(defhle "libSceAgc" "sceAgcBranchPatchSetElseTarget_0300" :ret :i32 :args ((cmd :addr) (policy :u8) (target :addr) (size :u32))
  (agc-branch-target cmd 11 (logand policy 3) target size))
(defhle "libSceAgc" "sceAgcBranchPatchSetCompareAddress" :ret :i32 :args ((cmd :addr) (addr :addr))
  (if (agc-branch-p cmd)
      (progn (agc-set-dw cmd 2 7 addr) (agc-set-dw cmd 3 0 (ash addr -32)))
      +agc-error-invalid-packet+))

;; (RELEASE_MEM packet, ...): the data in dwords 5-6, unless the interrupt field (dword 2's 26:24) is 4
;; (an interrupt alone) or the data select (31:29) is 5 (GDS); the cache actions (GCR_CNTL) in dword
;; 1's 23:12, where a GL2 invalidate (bits 9:8 = 1) also gets its writeback (bit 9) [ANYPS5 only]; the
;; event type in 5:0 with its index in 11:8 (6 for #x2F and up, else 5) [ANYPS5 only]
(defhle "libSceAgc" "sceAgcQueueEndOfPipeActionPatchData" :ret :i32 :args ((cmd :addr) (data :u64))
  (if (= (agc-op cmd) +pm4-op-release-mem+)
      (let ((d2 (mem-read 32 (+ cmd 8) :le)))
        (unless (or (= (ldb (byte 3 24) d2) 4) (= (ldb (byte 3 29) d2) 5))
          (agc-set-dw cmd 5 0 data) (agc-set-dw cmd 6 0 (ash data -32)))
        0)
      +agc-error-invalid-packet+))
(defhle "libSceAgc" "sceAgcQueueEndOfPipeActionPatchGcrCntl" :ret :i32 :args ((cmd :addr) (gcr :u16))
  (if (= (agc-op cmd) +pm4-op-release-mem+)
      (let ((g (logand gcr #xFFF)))
        (agc-set-dw cmd 1 #xFF000FFF (ash (if (= (logand g #x300) #x100) (logior g #x200) g) 12)))
      +agc-error-invalid-packet+))
(defhle "libSceAgc" "sceAgcQueueEndOfPipeActionPatchType" :ret :i32 :args ((cmd :addr) (action :u8))
  (if (= (agc-op cmd) +pm4-op-release-mem+)
      (let ((a (logand action #x3F)))
        (agc-set-dw cmd 1 #xFFFFF0C0 (logior a (ash (if (>= a #x2F) 6 5) 8))))
      +agc-error-invalid-packet+))

;; the indirect register sets (packet, count): the count in dword 4's 13:0
(defun agc-indirect-patch-count (cmd n op)
  (declare (type u64 cmd n op))
  (if (= (agc-op cmd) op) (agc-set-dw cmd 4 #xFFFFC000 n) +agc-error-invalid-packet+))
(defhle "libSceAgc" "sceAgcSetCxRegIndirectPatchSetNumRegisters" :ret :i32 :args ((cmd :addr) (n :u32)) (agc-indirect-patch-count cmd n #x9F))
(defhle "libSceAgc" "sceAgcSetShRegIndirectPatchSetNumRegisters" :ret :i32 :args ((cmd :addr) (n :u32)) (agc-indirect-patch-count cmd n #x63))
(defhle "libSceAgc" "sceAgcSetUcRegIndirectPatchSetNumRegisters" :ret :i32 :args ((cmd :addr) (n :u32)) (agc-indirect-patch-count cmd n #x64))

;; the waits AgcDcbWaitRegMem writes (agcdcb.lisp's AGC-WAIT-OF finds the WAIT_REG_MEM between its
;; tags): the compare function in its dword 1's 2:0, the reference's low dword in dword 4, the mask's
;; low dword in dword 5 (32-bit) or 6 (64-bit)
(defhle "libSceAgc" "sceAgcWaitRegMemPatchCompareFunction" :ret :i32 :args ((cmd :addr) (f :u8))
  (let ((w (agc-wait-of cmd)))
    (if (= w 0) +agc-error-invalid-packet+ (agc-set-dw w 1 #xFFFFFFF8 (logand f 7)))))
(defhle "libSceAgc" "sceAgcWaitRegMemPatchReference" :ret :i32 :args ((cmd :addr) (ref :u32))
  (let ((w (agc-wait-of cmd)))
    (if (= w 0) +agc-error-invalid-packet+ (agc-set-dw w 4 0 ref))))
(defhle "libSceAgc" "sceAgcWaitRegMemPatchMask" :ret :i32 :args ((cmd :addr) (mask :u32))
  (let ((w (agc-wait-of cmd)))
    (if (= w 0) +agc-error-invalid-packet+ (agc-set-dw w (if (= (agc-op w) #x3C) 5 6) 0 mask))))
