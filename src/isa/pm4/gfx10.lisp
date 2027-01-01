;;;; gfx10.lisp - the packets of gfx10's command processor (the PS5's) that Liverpool's has not.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; SET_UCONFIG_REG_INDEX (#x7A) and WAIT_REG_MEM_64 (#x93) as Mesa's src/amd/common/sid.h names them
;;;; (PKT3_SET_UCONFIG_REG_INDEX, PKT3_WAIT_REG_MEM64) [MESADEV]; their bodies and the three
;;;; indirect register sets as KytyPS5's src/libs/agc.cpp writes them for the PS5 [KYTYPS5]:
;;;;
;;;;   SET_UCONFIG_REG_INDEX  (index [31:28], offset [15:0]), values: SET_UCONFIG_REG's
;;;;   WAIT_REG_MEM_64        control (function [2:0], memory [4]), address lo, hi, reference lo,
;;;;                          hi, mask lo, hi, interval: WAIT_REG_MEM on 64 bits
;;;;   SET_SH_REG_INDIRECT #x63, SET_UCONFIG_REG_INDIRECT #x64, SET_CONTEXT_REG_INDIRECT #x9F
;;;;                          address lo (bits [1:0] flags), hi, #x80000000, count [13:0]: COUNT
;;;;                          registers {u32 offset, u32 value} at the address, offsets in the
;;;;                          packet's space
;;;;
;;;; The three indirect sets' opcodes and layouts rest on KytyPS5 alone: *unverified*. Liverpool
;;;; (the PS4) has none of these opcodes, so they run there too, unasked.
;;;;
;;;; Then the packets the PS5's libSceAgc writes beyond those (src/sys/ps5/hle/agccmd.lisp), their
;;;; opcodes as Mesa's sid.h names them (PKT3_ATOMIC_MEM #x1E, SET_PREDICATION #x20, DRAW_INDIRECT_MULTI
;;;; #x2C, DRAW_INDEX_INDIRECT_MULTI #x38, MEM_SEMAPHORE #x39, COND_WRITE #x45, REWIND #x59,
;;;; PRIME_UTCL2 #x5D) [MESAPKT3], their bodies and what the command processor does with them as
;;;; KytyPS5's command processor reads them (src/graphics/guest_gpu/command_processor/pm4Handlers.cpp,
;;;; graphicsRun.cpp [KYTYPS5]); COND_WRITE's body as AnyPS5's writer has it [ANYPS5]. As for the
;;;; waits, a semaphore wait or a rewind not yet valid is not waited for: counted (lvp-waits-failed).
;;;; ATOMIC_MEM and ATOMIC_GDS (no facts on their operations' codes; no GDS), INDEX_ATTRIBUTES_INDIRECT
;;;; (#x91) and a predication other than a clear are refused (counted, said).

(in-package :isa.pm4)

(defpm4 set-uconfig-reg-index #x7A
  (set-regs lvp +reg-uconfig+ a n)
  ;; VGT_INDEX_TYPE: the draw's index size (packet.lisp's INDEX_TYPE)
  (when (= (+ +reg-uconfig+ (logand (arg 0) #xFFFF)) +vgt-index-type+)
    (setf (lvp-index-type lvp) (logand (arg 1) 3))))

(defpm4 wait-reg-mem-64 #x93
  (let* ((c (arg 0)) (f (ldb (byte 3 0) c))
         (v (logand (if (= (ldb (byte 1 4) c) 1)
                        (mem-read 64 (addr64 (arg 1) (arg 2)) :le)
                        (aref (lvp-regs lvp) (logand (arg 1) #xFFFF)))
                    (logior (arg 5) (ash (arg 6) 32))))
         (ref (logior (arg 3) (ash (arg 4) 32)))
         (ok (case f (0 t) (1 (< v ref)) (2 (<= v ref)) (3 (= v ref)) (4 (/= v ref))
               (5 (>= v ref)) (6 (> v ref)) (otherwise t))))
    (unless ok (setf (lvp-waits-failed lvp) (+ (lvp-waits-failed lvp) 1)))))

(defun set-regs-indirect (lvp base a)
  "COUNT {offset, value} pairs from the address in the body at A, each into BASE + offset"
  (declare (type lvp lvp) (type u32 base a))
  (let ((at (addr64 (mem-read 32 a :le) (mem-read 32 (+ a 4) :le))) (count (logand (mem-read 32 (+ a 12) :le) #x3FFF)))
    (dotimes (i count)
      (let ((r (+ base (logand (mem-read 32 (wrap 32 (+ at (* 8 i))) :le) #xFFFF))))
        (when (< r 65536)
          (setf (aref (lvp-regs lvp) r) (mem-read 32 (wrap 32 (+ at (* 8 i) 4)) :le))
          (when (= r +reg-userdata-2+) (pm4-event lvp +pm4-event-userdata+))))))
  nil)

(defpm4 set-sh-reg-indirect #x63 (set-regs-indirect lvp +reg-sh+ a))
(defpm4 set-uconfig-reg-indirect #x64 (set-regs-indirect lvp +reg-uconfig+ a))
(defpm4 set-context-reg-indirect #x9F (set-regs-indirect lvp +reg-context+ a))

;;; ---- the PS5's libSceAgc's other packets -------------------------------------------------------------

(defun pm4-compare (f v ref)
  "WAIT_REG_MEM's compare FUNCTION (0 always, 1 <, 2 <=, 3 =, 4 /=, 5 >=, 6 >; 7 always) of V and REF"
  (declare (type u32 f) (type u64 v ref))
  (case f (1 (< v ref)) (2 (<= v ref)) (3 (= v ref)) (4 (/= v ref)) (5 (>= v ref)) (6 (> v ref)) (otherwise t)))

(defun pm4-refuse (lvp what)
  (declare (type lvp lvp) (type u32 what))
  (setf (lvp-refused lvp) (+ (lvp-refused lvp) 1))
  (when (>= *fmt-verbose* 2)
    (host-write-string "pm4: ") (pm4-op-name what) (host-write-string " refused") (host-newline))
  nil)

;; REWIND: control (valid [31], offload [24]): the parser waits until the driver makes it valid
(defpm4 rewind #x59
  (unless (logbitp 31 (arg 0)) (setf (lvp-waits-failed lvp) (+ (lvp-waits-failed lvp) 1))))

;; MEM_SEMAPHORE: address lo (8-byte aligned), hi [17:0], control (mailbox [16], signal type [20], the
;; select [31:29]: 6 signal, 7 wait). A signal makes the 64-bit counter 1 (signal type 1) or adds 1; a
;; wait takes 1 from a counter above 0
(defpm4 mem-semaphore #x39
  (let* ((at (addr64 (logand (arg 0) #xFFFFFFF8) (arg 1))) (c (arg 2)) (sel (ldb (byte 3 29) c))
         (v (mem-read 64 at :le)))
    (cond ((= sel 6) (mem-write 64 at (if (logbitp 20 c) 1 (wrap 64 (1+ v))) :le))
          ((/= sel 7) (pm4-refuse lvp #x39))
          ((= v 0) (setf (lvp-waits-failed lvp) (+ (lvp-waits-failed lvp) 1)))
          (t (mem-write 64 at (1- v) :le)))))

;; COND_WRITE: control (function [2:0], poll in memory [4], write space [9:8]: 0 a register, 1
;; memory), poll address lo, hi, reference, mask, write address lo, hi, data: the data written when
;; (the polled dword & mask) FUNCTION reference holds
(defpm4 cond-write #x45
  (let* ((c (arg 0)) (space (ldb (byte 2 8) c))
         (v (logand (if (logbitp 4 c) (mem-read 32 (addr64 (arg 1) (arg 2)) :le) (pm4-reg lvp (logand (arg 1) #xFFFF)))
                    (arg 4))))
    (when (pm4-compare (ldb (byte 3 0) c) v (arg 3))
      (case space
        (0 (setf (pm4-reg lvp (logand (arg 5) #xFFFF)) (arg 7)))
        (1 (gpu-write (addr64 (arg 5) (arg 6)) (arg 7) 4))
        (otherwise (pm4-refuse lvp #x45))))))

;; PRIME_UTCL2: no translation cache to prime
(defpm4 prime-utcl2 #x5D)

;; GET_LOD_STATS: size, address lo (64-byte aligned), hi, control. No sampling statistics are kept: a
;; report of at least 64 bytes says so, each of its 2-dword slots past the 16-dword header (at most
;; 256) its id (dword 0, 31:24) and the finest mip 15 (dword 1, 27:24), then dword 0 is 1 (KytyPS5's
;; report with its statistics off)
(defpm4 get-lod-stats #x8E
  (let ((size (arg 0)) (at (addr64 (logand (arg 1) #xFFFFFFC0) (arg 2))))
    (when (and (/= at 0) (>= size 64))
      (dotimes (s (min (floor (- size 64) 8) 256))
        (gpu-write (wrap 32 (+ at 64 (* 8 s))) (ash s 24) 4)
        (gpu-write (wrap 32 (+ at 68 (* 8 s))) (ash 15 24) 4))
      (gpu-write at 1 4))))

;; SET_PREDICATION: control (condition [8], wait [12], op [18:16]), address lo, hi. Op 0 clears the
;; predicate, which draws then ignore, as all of them here do; the others are refused
(defpm4 set-predication #x20
  (unless (= (ldb (byte 3 16) (arg 0)) 0) (pm4-refuse lvp #x20)))

(defpm4 atomic-mem #x1E (pm4-refuse lvp #x1E))
(defpm4 atomic-gds #x1D (pm4-refuse lvp #x1D))
(defpm4 index-attributes-indirect #x91 (pm4-refuse lvp #x91))

;; DRAW_INDIRECT_MULTI (#x2C) and DRAW_INDEX_INDIRECT_MULTI (#x38): data offset, the base vertex's (and
;; first index's) registers, the start instance's, control (the draw index's register [15:0] and its
;; enable [31], the first index's enable [28], the count in memory [30]), the count or the maximum,
;; the count's address lo, hi, the stride, the initiator. Each draw's arguments STRIDE bytes after the
;; last's; the count read from memory is at most the maximum
(defun draw-indirect-multi (lvp a indexed)
  (declare (type lvp lvp) (type u32 a) (type u1 indexed))
  (let* ((ctl (mem-read 32 (wrap 32 (+ a 12)) :le)) (max-count (mem-read 32 (wrap 32 (+ a 16)) :le))
         (count (if (logbitp 30 ctl)
                    (min max-count (mem-read 32 (addr64 (mem-read 32 (wrap 32 (+ a 20)) :le) (mem-read 32 (wrap 32 (+ a 24)) :le)) :le))
                    max-count))
         (stride (mem-read 32 (wrap 32 (+ a 28)) :le))
         (base (wrap 32 (+ (lvp-indirect-base lvp) (mem-read 32 a :le))))
         (w1 (mem-read 32 (wrap 32 (+ a 4)) :le))
         (w2 (logior (logand (mem-read 32 (wrap 32 (+ a 8)) :le) #xFFFF) (logand ctl #x10000000))))
    (dotimes (i count)
      (when (logbitp 31 ctl) (draw-indirect-reg lvp (logand ctl #xFFFF) i))
      (draw-indirect-at lvp (wrap 32 (+ base (* i stride))) w1 w2 indexed)))
  nil)
(defpm4 draw-indirect-multi #x2C (draw-indirect-multi lvp a 0))
(defpm4 draw-index-indirect-multi #x38 (draw-indirect-multi lvp a 1))

;; DRAW_INDEX_MULTI_INST (#x3A): instances, the object ids' address lo, hi, the maximum index count,
;; the indices' address lo, hi, the count, the initiator: an indexed draw of that many instances (none
;; for 0)
(defpm4 draw-index-multi-inst #x3A
  (let ((saved (lvp-instances lvp)))
    (unless (= (arg 0) 0)
      (setf (lvp-index-base lvp) (addr64 (arg 4) (arg 5)) (lvp-index-size lvp) (arg 3) (lvp-instances lvp) (arg 0))
      (draw lvp (arg 6) 1)
      (setf (lvp-instances lvp) saved))))
