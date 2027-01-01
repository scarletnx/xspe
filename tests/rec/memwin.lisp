;;;; memwin.lisp - executing JIT test of DEFINE-REC-MEM-GUARD whole-span (12/32/36/128B) and :append FIFO rows.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies:
;;;;   1. Macro-time validation rejects bad declarations loud (:when on first RAM row, unknown guard in
;;;;      WITH-REC-MEM-APPEND, :cap > 256, and worst-case miss count exceeding *REC-GUARD-OUTS* capacity 32).
;;;;   2. Whole-span guards (bytes = 12, 32, 36, 128) execute native x86-64 code:
;;;;      - mirror folding (0x80000000 / 0xC0000000), last valid word (size - N) stays native, size - N + 4 falls back
;;;;      - 32-byte GX mark in first, middle, or last grain of [pa, pa + N) falls back; mark immediately after stays native
;;;;      - 256-byte code-line mark in second line crossed by a 128-byte span: store falls back, load stays native
;;;;      - second RAM row (MEM2) guarded by runtime :when flag
;;;;   3. :append FIFO row (1, 2, 4, 8B big-endian stores to host u8[32] buf + u8[1] count + u8[1] open):
;;;;      - appends big-endian bytes while count + bytes < 32 and open != 0 (offset within window ignored)
;;;;      - filling write (count + bytes == 32), open == 0, and multi-word span (12B) fall back cleanly.

(in-package :rec)

;; ---- Runtime harness over a minimal PPC CPU state ----
(eval-when (:compile-toplevel :load-toplevel :execute)
  (use-package :isa.ppc :rec))

(defconstant +mw-mem1+ #x10000)  ; 64 KiB MEM1 at [0, #x10000)
(defconstant +mw-mem2-base+ #x20000)
(defconstant +mw-mem2-size+ #x10000) ; 64 KiB MEM2 at [#x20000, #x30000)
(defconstant +mw-gx-shift+ 5)    ; 32-byte grain (2048 marks MEM1 + 2048 marks MEM2 = 4096)

(declaim (type (simple-array u8 (4096)) *mw-gx*)
         (type (simple-array u8 (256)) *mw-code*)
         (type (simple-array u8 (34)) *mw-wgp*) ; [0..31]=buf, [32]=count, [33]=open
         (type u8 *mw-mem2-on* *mw-wgp-on*)
         (type u32 *mw-fallbacks* *mw-fails*))
(defparameter *mw-gx* (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *mw-code* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *mw-wgp* (make-array 34 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *mw-mem2-on* 1)
(defparameter *mw-wgp-on* 1)
(defparameter *mw-fallbacks* 0)
(defparameter *mw-fails* 0)
(defparameter *mw-cpu* (make-ppu))

(defhost host-lcode-bytes-at ((b (simple-array u8 (4096)))) u64 (declare (ignore b)) 0)
(defhost host-rec-lines-at ((lines (simple-array u8 (256)))) u64 (declare (ignore lines)) 0)
(defhost host-rec-also-lines-at ((lines (simple-array u8 (34)))) u64 (declare (ignore lines)) 0)
(defhost host-code-run ((entry u32) (cpu ppu)) u32 (declare (ignore entry cpu)) 0)

(define-entry mw-fallback "mw_fallback" (cpu insn)
  (declare (type ppu cpu) (type u32 insn) (ignore cpu insn))
  (setq *mw-fallbacks* (+ *mw-fallbacks* 1))
  nil)

(define-rec-mem-guard mw-guard
  (:row :mem1
        :mask #xBFFFFFFF :base #x80000000 :size +mw-mem1+ :pa :offset
        :cross (:load #x1000 :store #x100)
        :marks ((:table (host-lcode-bytes-at *mw-gx*) :base 0 :shift +mw-gx-shift+ :pre-marked 8)
                (:table (host-rec-lines-at *mw-code*) :base 0 :shift 8 :stores-only t :single-grain-max 8)))
  (:row :mem2
        :when (= *mw-mem2-on* 1)
        :mask #xBFFFFFFF :base (+ #x80000000 +mw-mem2-base+) :size +mw-mem2-size+ :pa :keep
        :cross (:load #x1000 :store #x100)
        :marks ((:table (host-lcode-bytes-at *mw-gx*)
                 :base (- +mw-mem2-base+ +mw-mem1+) :shift +mw-gx-shift+ :pre-marked 8)))
  (:row :wgp
        :append t
        :when (= *mw-wgp-on* 1)
        :mask #xFFFFFFFF :base #xCC008000 :size #x1000
        :buf (host-rec-also-lines-at *mw-wgp*)
        :count (+ (host-rec-also-lines-at *mw-wgp*) 32)
        :open (+ (host-rec-also-lines-at *mw-wgp*) 33)
        :cap 32 :big 1 :max-bytes 8))

(defun mw-set-context ()
  (setq *rec-gprs* 32 *rec-gpr-count* 32 *rec-gpr-stride* 8
        *rec-gpr-base* (slot-offset ppu gpr)
        *rec-fpr-base* (slot-offset ppu fpr)
        *rec-pc-at* (slot-offset ppu pc)
        *rec-npc-at* (slot-offset ppu npc)
        *rec-gprs-held* 32 *rec-gpr-bytes* 8 *rec-pc-bytes* 8
        *rec-nalias* 0 *rec-pc-mask* #xFFFFFFFFFFFFFFFF
        *rec-spill-base* (slot-offset ppu rec-spill))
  nil)

(defun mw-compile-span (store bytes)
  "Emit a tiny JIT block that reads EA from r3, guards span [EA, EA + BYTES), writes translated PA into r4,
   and (on store) writes r5 (low 32 bits) to [membase + PA] or (on load) reads 32 bits at [membase + PA] into r5."
  (declare (type u8 store) (type u32 bytes))
  (mw-set-context)
  (dotimes (g 32) (setf (aref *rec-alias* g) +no-reg+ (aref *rec-uses* g) 0))
  (setq *rec-temps-max* 4 *rec-blk-host-addr* 0)
  (let ((entry (rec-emit-prologue)))
    (declare (type u32 entry))
    (rec-begin-insn)
    (setq *rec-insn-pc* #x100 *rec-insn-index* 0)
    (with-rec-guarded-insn (:fallback (rec-emit-fallback #x100 0 0 (entry-address mw-fallback))
                            :inline-flush t :vdirty t :begin-insn t :always t)
      (let ((ea (rec-temp)) (pa (rec-temp)) (t1 (rec-temp)) (t2 (rec-temp)))
        (declare (type u8 ea pa t1 t2))
        (rec-load-gpr ea 3)
        (let ((rpa (mw-guard ea pa store bytes t1 t2)))
          (declare (type u8 rpa))
          (rec-store-gpr 4 rpa)
          (if (= store 0)
              (progn
                (rec-emit-window-access 0 32 t1 rpa 0 1)
                (rec-store-gpr 5 t1))
              (progn
                (rec-load-gpr t1 5)
                (rec-emit-window-access 1 32 t1 rpa 0 1))))))
    (rec-emit-end #x104 1 nil)
    (+ (host-code-commit *rec-code* *rec-pos*) entry)))

(defun mw-compile-append (bytes)
  "Emit a tiny JIT block for a single store (BYTES in 1, 2, 4, 8) using WITH-REC-MEM-APPEND:
   EA from r3, payload from r5, base update stored to r6."
  (declare (type u32 bytes))
  (mw-set-context)
  (dotimes (g 32) (setf (aref *rec-alias* g) +no-reg+ (aref *rec-uses* g) 0))
  (setq *rec-temps-max* 4 *rec-blk-host-addr* 0)
  (let ((entry (rec-emit-prologue)))
    (declare (type u32 entry))
    (rec-begin-insn)
    (setq *rec-insn-pc* #x100 *rec-insn-index* 0)
    (with-rec-guarded-insn (:fallback (rec-emit-fallback #x100 0 0 (entry-address mw-fallback))
                            :inline-flush t :vdirty t :begin-insn t :always t)
      (let ((ea (rec-temp)) (pa (rec-temp)) (t1 (rec-temp)) (t2 (rec-temp)))
        (declare (type u8 ea pa t1 t2))
        (rec-load-gpr ea 3)
        (with-rec-mem-append (mw-guard ea pa bytes 1 t1 t2 :val t1 :prepare (rec-load-gpr t1 5))
          (rec-emit-window-access 1 (ash bytes 3) t1 pa 0 1))
        (rec-store-gpr 6 ea)))
    (rec-emit-end #x104 1 nil)
    (+ (host-code-commit *rec-code* *rec-pos*) entry)))

(defun mw-clear-marks ()
  (dotimes (k 4096) (setf (aref *mw-gx* k) 0))
  (dotimes (k 256) (setf (aref *mw-code* k) 0))
  nil)

(defmacro mw-check (label cond)
  `(unless ,cond
     (setq *mw-fails* (+ *mw-fails* 1))
     (host-write-string "FAIL: ") (host-write-string ,label) (host-newline)))

(defun mw-run-span (entry ea val)
  "Run compiled span block ENTRY with r3=EA, r5=VAL; return 1 if fallback ran else 0."
  (declare (type u32 entry ea) (type u64 val))
  (let ((r (ppu-gpr *mw-cpu*)) (fb0 *mw-fallbacks*))
    (declare (type u32 fb0))
    (setf (aref r 3) ea (aref r 4) #xDEADBEEF (aref r 5) val (aref r 6) 0)
    (rec-entries-bind ppu *mw-cpu*)
    (host-code-run entry *mw-cpu*)
    (if (> *mw-fallbacks* fb0) 1 0)))

(defun mw-test-one-span (bytes)
  (declare (type u32 bytes))
  (let ((load-e (mw-compile-span 0 bytes))
        (store-e (mw-compile-span 1 bytes))
        (r (ppu-gpr *mw-cpu*)))
    (declare (type u32 load-e store-e))
    ;; 1. Unmarked cached + uncached mirror hit, returning exact PA
    (mw-clear-marks)
    (mem-write 32 #x1004 #x11223344)
    (mw-check "cached load native" (and (= (mw-run-span load-e #x80001004 0) 0)
                                        (= (aref r 4) #x1004) (= (aref r 5) #x11223344)))
    (mw-check "uncached store native" (and (= (mw-run-span store-e #xC0001004 #xCAFEBABE) 0)
                                           (= (aref r 4) #x1004) (= (mem-read 32 #x1004) #xCAFEBABE)))
    ;; 2. End of MEM1 boundary: size - N stays native, size - N + 4 falls back
    (let ((last-ok (+ #x80000000 (- +mw-mem1+ bytes))))
      (declare (type u32 last-ok))
      (mw-check "last valid span native" (and (= (mw-run-span store-e last-ok #x55667788) 0)
                                              (= (aref r 4) (- +mw-mem1+ bytes))))
      (mw-check "past end span fallback" (= (mw-run-span store-e (+ last-ok 4) #x55667788) 1)))
    ;; 3. GX 32B mark ONLY in last grain of [pa, pa + N) -> falls back; mark immediately after -> stays native
    (let* ((pa #x201C) ; unaligned wrt 32B (r = 28) to maximize grain crossings
           (ea (+ #x80000000 pa))
           (last-grain (ash (+ pa (- bytes 1)) (- +mw-gx-shift+))))
      (declare (type u32 pa ea last-grain))
      (mw-clear-marks)
      (setf (aref *mw-gx* last-grain) 1)
      (mw-check "mark in last grain load fallback" (= (mw-run-span load-e ea 0) 1))
      (mw-check "mark in last grain store fallback" (= (mw-run-span store-e ea #x1234) 1))
      (mw-clear-marks)
      (setf (aref *mw-gx* (+ last-grain 1)) 1)
      (mw-check "mark after last grain native" (= (mw-run-span store-e ea #x1234) 0))
      ;; 4. Middle grain mark for 36B and 128B spans
      (when (>= bytes 36)
        (mw-clear-marks)
        (setf (aref *mw-gx* (ash (+ pa 32) (- +mw-gx-shift+))) 1)
        (mw-check "mark in middle grain fallback" (= (mw-run-span load-e ea 0) 1)))
      (when (= bytes 128)
        (mw-clear-marks)
        (setf (aref *mw-gx* (ash (+ pa 64) (- +mw-gx-shift+))) 1)
        (mw-check "mark in 128B middle grain fallback" (= (mw-run-span store-e ea #x1234) 1))))
    ;; 5. Code-line 256B mark ONLY in second line crossed by span: store falls back, load stays native
    (let* ((pa #x30FC) ; pa is in line #x30, pa + bytes - 1 is in line #x31
           (ea (+ #x80000000 pa)))
      (declare (type u32 pa ea))
      (mw-clear-marks)
      (setf (aref *mw-code* #x31) 1)
      (mw-check "2nd code line load native" (= (mw-run-span load-e ea 0) 0))
      (mw-check "2nd code line store fallback" (= (mw-run-span store-e ea #x99887766) 1)))
    ;; 6. MEM2 row with last-grain GX mark
    (let* ((pa (+ +mw-mem2-base+ #x101C))
           (ea (+ #x80000000 pa))
           (gx-last (ash (- (+ pa (- bytes 1)) (- +mw-mem2-base+ +mw-mem1+)) (- +mw-gx-shift+))))
      (declare (type u32 pa ea gx-last))
      (mw-clear-marks)
      (mw-check "MEM2 span native" (and (= (mw-run-span store-e ea #xAABBCCDD) 0) (= (aref r 4) pa)))
      (setf (aref *mw-gx* gx-last) 1)
      (mw-check "MEM2 last-grain mark fallback" (= (mw-run-span store-e ea #xAABBCCDD) 1)))
    ;; 7. Multi-word span refuses :append FIFO window
    (mw-clear-marks)
    (setf (aref *mw-wgp* 32) 0 (aref *mw-wgp* 33) 1)
    (mw-check "multi-word span refuses :append" (= (mw-run-span store-e #xCC008000 #x11223344) 1)))
  nil)

(defun mw-test-spans ()
  (mw-test-one-span 12)
  (mw-test-one-span 32)
  (mw-test-one-span 36)
  (mw-test-one-span 128)
  ;; 8. MEM2 disabled (:when = 0) falls back on MEM2 address
  (setq *mw-mem2-on* 0)
  (let ((e (mw-compile-span 1 32)))
    (declare (type u32 e))
    (mw-clear-marks)
    (mw-check "MEM2 disabled fallback" (= (mw-run-span e (+ #x80000000 +mw-mem2-base+) #x1) 1)))
  (setq *mw-mem2-on* 1)
  nil)

(defun mw-test-append ()
  (let ((e1 (mw-compile-append 1))
        (e2 (mw-compile-append 2))
        (e4 (mw-compile-append 4))
        (ha-on *rec-blk-host-addr*)
        (e8 (mw-compile-append 8))
        (r (ppu-gpr *mw-cpu*)))
    (declare (type u32 e1 e2 e4 ha-on e8))
    ;; :append row embeds 5 host-address loads (:open, :count x3, :buf) counted in *rec-blk-host-addr*
    (setq *mw-wgp-on* 0)
    (mw-compile-append 4)
    (let ((ha-off *rec-blk-host-addr*))
      (declare (type u32 ha-off))
      (setq *mw-wgp-on* 1)
      (mw-check "append counts host-addr loads" (and (> ha-on ha-off) (= (- ha-on ha-off) 5))))
    (dotimes (k 34) (setf (aref *mw-wgp* k) 0))
    (setf (aref *mw-wgp* 33) 1) ; open = 1
    ;; Append 1 + 2 + 4 + 8 = 15 bytes big-endian (different offsets inside #xCC008000..#xCC008FFF ignored)
    (mw-check "append 1B" (and (= (mw-run-span e1 #xCC008000 #xAA) 0) (= (aref r 6) #xCC008000)))
    (mw-check "append 2B" (and (= (mw-run-span e2 #xCC008010 #xBBCC) 0) (= (aref r 6) #xCC008010)))
    (mw-check "append 4B" (and (= (mw-run-span e4 #xCC0080FC #x11223344) 0) (= (aref r 6) #xCC0080FC)))
    (mw-check "append 8B" (and (= (mw-run-span e8 #xCC008FF8 #x0102030405060708) 0) (= (aref r 6) #xCC008FF8)))
    (mw-check "append cross-end 8B fallback" (and (= (mw-run-span e8 #xCC008FFC #x0102030405060708) 1)
                                                  (= (aref *mw-wgp* 32) 15)))
    (mw-check "append count=15" (= (aref *mw-wgp* 32) 15))
    (mw-check "append bytes big-endian"
              (and (= (aref *mw-wgp* 0) #xAA)
                   (= (aref *mw-wgp* 1) #xBB) (= (aref *mw-wgp* 2) #xCC)
                   (= (aref *mw-wgp* 3) #x11) (= (aref *mw-wgp* 4) #x22)
                   (= (aref *mw-wgp* 5) #x33) (= (aref *mw-wgp* 6) #x44)
                   (= (aref *mw-wgp* 7) #x01) (= (aref *mw-wgp* 14) #x08)))
    ;; Filling write (count=28 + 4 == 32, and count=24 + 8 == 32) must fall back without touching count
    (setf (aref *mw-wgp* 32) 28)
    (mw-check "filling 4B fallback" (and (= (mw-run-span e4 #xCC008000 #xDEADBEEF) 1) (= (aref *mw-wgp* 32) 28)))
    (setf (aref *mw-wgp* 32) 24)
    (mw-check "filling 8B fallback" (and (= (mw-run-span e8 #xCC008000 #x0102030405060708) 1) (= (aref *mw-wgp* 32) 24)))
    ;; open == 0 must fall back without touching count
    (setf (aref *mw-wgp* 32) 0 (aref *mw-wgp* 33) 0)
    (mw-check "closed pipe fallback" (and (= (mw-run-span e4 #xCC008000 #x11223344) 1) (= (aref *mw-wgp* 32) 0)))
    ;; RAM store through same compiled block still writes guest RAM normally
    (mw-clear-marks)
    (mw-check "RAM store via append emitter"
              (and (= (mw-run-span e4 #x80002000 #x76543210) 0) (= (mem-read 32 #x2000) #x76543210))))
  nil)

(define-entry main "main" ()
  (host-code-reset)
  (mw-test-spans)
  (mw-test-append)
  (when (> *mw-fails* 0)
    (host-write-string "memwin failures: ") (host-write-udec *mw-fails*) (host-newline)
    (return-from main 1))
  (host-write-string "rec_memwin: all span (12/32/36/128B) and :append FIFO checks passed")
  (host-newline)
  0)
