;;;; frame.lisp - the register stack and register rotation: the current frame's view of the physical registers, the RSE's backing store.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The register stack ([ITANIUM] Vol. 1, 4.1; Vol. 2, 6). GR32-GR127 are
;;;; the current frame: SOF registers, of which the first SOL are its
;;;; locals and inputs, and the first SOR (a multiple of 8) rotate. The
;;;; frame lives in the physical stacked registers (stk), from the physical
;;;; register BOF up, modulo the model's :stacked-regs. Below BOF lie the
;;;; callers' frames: the NDIRTY registers below BOF that the RSE has not
;;;; written to the backing store, and under those what it has (the
;;;; model keeps no clean partition: a register the RSE stores leaves the
;;;; register file, and a return to it loads it back).
;;;;
;;;; The state's gr and nat 32-127 are the frame as the instructions name
;;;; it. A change of the frame (IA64-SET-FRAME) writes that view back into
;;;; stk, moves BOF, stores (spills) or loads (fills) what the RSE must,
;;;; and reads the new view: so an instruction reads GRn as a plain
;;;; register, and only a branch, alloc, cover, clrrrb or a loop branch
;;;; pays for the frame.
;;;;
;;;; Rotation (Vol. 1, 4.5.1): the stacked register GR32+i, i < SOR, is the
;;;; physical register BOF + (i + CFM.rrb.gr) mod SOR; FR32+i is the
;;;; physical FR32 + (i + rrb.fr) mod 96 and PR16+i the physical PR16 +
;;;; (i + rrb.pr) mod 48. A loop branch decrements the rrbs, so the value
;;;; of GR32 is next seen as GR33 (Vol. 1, Figure 4-5). The FRs and PRs are
;;;; not stacked: a change of their rrb rotates their view in place, by the
;;;; difference of the rrbs.
;;;;
;;;; The backing store (Vol. 2, 6.5 and 6.6): AR.BSPSTORE is where the
;;;; next register is stored; AR.BSP the address the current frame's GR32
;;;; would take, NDIRTY registers above BSPSTORE with a NaT collection slot
;;;; skipped wherever the address's bits 8:3 are all ones. The RSE stores
;;;; the NaT bit of each register it stores in AR.RNAT, bit BSPSTORE{8:3},
;;;; and stores AR.RNAT itself in a collection slot when BSPSTORE reaches
;;;; one (Vol. 2, 6.4). A load from the backing store is the reverse.
;;;;
;;;; This model's RSE is the enforced lazy mode's (RSC.mode 0, Vol. 2,
;;;; 6.3): it stores only when a new frame does not fit (a mandatory spill)
;;;; and loads only when a return needs a caller's registers (a mandatory
;;;; fill); the eager modes may store and load sooner, which no
;;;; application can tell apart except through flushrs and the ARs it
;;;; reads after it. The backing store is little-endian (RSC.be 1 is
;;;; refused).

(in-package :isa.ia64)

;;; CFM's fields (Vol. 1, Figure 3-11)
(defmacro cfm-sof (c) `(bit-field ,c 0 7))
(defmacro cfm-sol (c) `(bit-field ,c 7 7))
(defmacro cfm-sor (c) `(* 8 (bit-field ,c 14 4)))
(defmacro cfm-rrbgr (c) `(bit-field ,c 18 7))
(defmacro cfm-rrbfr (c) `(bit-field ,c 25 7))
(defmacro cfm-rrbpr (c) `(bit-field ,c 32 6))

(defmacro make-cfm (sof sol sor8 rrbgr rrbfr rrbpr)
  "a CFM of the fields; SOR8 in units of 8"
  `(logior ,sof (ash ,sol 7) (ash ,sor8 14) (ash ,rrbgr 18) (ash ,rrbfr 25) (ash ,rrbpr 32)))

(defun ia64-frame-cfm (sof sol sor)
  "the CFM of a frame of SOF registers, SOL locals, SOR rotating (a multiple of 8), no rotation"
  (declare (type (unsigned-byte 8) sof sol sor))
  (make-cfm sof sol (ash sor -3) 0 0 0))

;; the stacked register GR32+I's index from BOF in the frame CFM (rotation applied)
(defmacro gr-phys (i c)
  (let ((g (gensym "I")) (k (gensym "C")))
    `(let ((,g ,i) (,k ,c))
       (if (< ,g (cfm-sor ,k)) (mod (+ ,g (cfm-rrbgr ,k)) (cfm-sor ,k)) ,g))))

;;; ---- the backing store ----------------------------------------------------------

(defun ia64-bs-skip (addr n)
  "the backing store address N registers above ADDR (N >= 0), a NaT collection slot skipped where bits 8:3 are
   all ones (Vol. 2, 6.5.2)"
  (declare (type (unsigned-byte 64) addr) (type (unsigned-byte 32) n))
  (wrap 64 (+ addr (* 8 (+ n (floor (+ (bit-field addr 3 6) n) 63))))))

(defun ia64-bsp (cpu)
  "AR.BSP: BSPSTORE advanced by the dirty registers"
  (declare (type ia64 cpu))
  (ia64-bs-skip (aref (ia64-ar cpu) +ar-bspstore+) (ia64-ndirty cpu)))

(defun ia64-rse-spill (cpu)
  "the RSE stores the oldest dirty register (a mandatory spill); 0"
  (declare (type ia64 cpu))
  (with-isa (ia64)
    (let* ((n (model-value :stacked-regs))
           (p (mod (- (+ (ia64-bof cpu) n) (ia64-ndirty cpu)) n))
           (a (aref (ia64-ar cpu) +ar-bspstore+)))
      (when (= (bit-field a 3 6) 63)
        (set-mem 64 a (aref (ia64-ar cpu) +ar-rnat+))
        (setf (aref (ia64-ar cpu) +ar-rnat+) 0)
        (setq a (wrap 64 (+ a 8))))
      (set-mem 64 a (aref (ia64-stk cpu) p))
      (setf (aref (ia64-ar cpu) +ar-rnat+)
            (dpb (aref (ia64-stk-nat cpu) p) (byte 1 (bit-field a 3 6)) (aref (ia64-ar cpu) +ar-rnat+)))
      (setf (aref (ia64-ar cpu) +ar-bspstore+) (wrap 64 (+ a 8))
            (ia64-ndirty cpu) (- (ia64-ndirty cpu) 1))
      0)))

(defun ia64-rse-fill (cpu)
  "the RSE loads the register below the dirty ones (a mandatory fill); 0"
  (declare (type ia64 cpu))
  (with-isa (ia64)
    (let* ((n (model-value :stacked-regs))
           (p (mod (- (+ (ia64-bof cpu) n n) (ia64-ndirty cpu) 1) n))
           (a (wrap 64 (- (aref (ia64-ar cpu) +ar-bspstore+) 8))))
      (when (= (bit-field a 3 6) 63)
        (setf (aref (ia64-ar cpu) +ar-rnat+) (mem 64 a))
        (setq a (wrap 64 (- a 8))))
      (setf (aref (ia64-stk cpu) p) (mem 64 a)
            (aref (ia64-stk-nat cpu) p) (bit-at (aref (ia64-ar cpu) +ar-rnat+) (bit-field a 3 6))
            (aref (ia64-ar cpu) +ar-bspstore+) a
            (ia64-ndirty cpu) (+ (ia64-ndirty cpu) 1))
      0)))

;;; ---- the frame ------------------------------------------------------------------

(defun ia64-fr-reverse (cpu from to)
  "FR FROM .. TO-1 in the reverse order; 0"
  (declare (type ia64 cpu) (type (unsigned-byte 8) from to))
  (let ((f (ia64-fr cpu)) (a from) (b (1- to)))
    (declare (type (signed-byte 16) a b))
    (loop while (< a b)
          do (let ((x (aref f a)))
               (setf (aref f a) (aref f b) (aref f b) x))
             (setq a (1+ a) b (1- b)))
    0))

(defun ia64-rotate-view (cpu dfr dpr)
  "the rotating FRs' view rotated by DFR (FR32+i <- FR32 + (i + DFR) mod 96) and the rotating PRs' by DPR; 0"
  (declare (type ia64 cpu) (type (signed-byte 16) dfr dpr))
  (let ((k (mod dfr 96)))
    ;; a rotation left by k as three reversals
    (unless (= k 0)
      (ia64-fr-reverse cpu 32 (+ 32 k))
      (ia64-fr-reverse cpu (+ 32 k) 128)
      (ia64-fr-reverse cpu 32 128)))
  (unless (= (mod dpr 48) 0)
    (let* ((p (ia64-pr cpu)) (rot (bit-field p 16 48)) (r 0) (k (mod dpr 48)))
      ;; new bit i = old bit (i + k) mod 48: a rotation right by k
      (setq r (logior (ash rot (- k)) (wrap 48 (ash rot (- 48 k)))))
      (setf (ia64-pr cpu) (logior (bit-field p 0 16) (ash (wrap 48 r) 16)))))
  0)

(defun ia64-set-frame (cpu new delta)
  "the frame becomes the CFM NEW, its base moved by DELTA registers (a call's SOL, a return's minus the
   caller's SOL, 0): the view written back, the RSE's spills and fills, the new view read; AR.BSP after it; 0"
  (declare (type ia64 cpu) (type (unsigned-byte 64) new) (type (signed-byte 16) delta))
  (with-isa (ia64)
    (let* ((n (model-value :stacked-regs)) (old (ia64-cfm cpu))
           (gr (ia64-gr cpu)) (nat (ia64-nat cpu)) (stk (ia64-stk cpu)) (stn (ia64-stk-nat cpu)))
      ;; the view written back
      (dotimes (i (cfm-sof old))
        (let ((p (mod (+ (ia64-bof cpu) (gr-phys i old)) n)))
          (setf (aref stk p) (aref gr (+ 32 i)) (aref stn p) (aref nat (+ 32 i)))))
      ;; the base moved; a return loads the caller's registers the RSE stored
      (cond ((> delta 0)
             (setf (ia64-bof cpu) (mod (+ (ia64-bof cpu) delta) n)
                   (ia64-ndirty cpu) (+ (ia64-ndirty cpu) delta)))
            ((< delta 0)
             (loop while (< (ia64-ndirty cpu) (- delta)) do (ia64-rse-fill cpu))
             (setf (ia64-bof cpu) (mod (+ (ia64-bof cpu) n delta) n)
                   (ia64-ndirty cpu) (+ (ia64-ndirty cpu) delta))))
      ;; the new frame fits: the oldest dirty registers stored
      (loop while (> (+ (ia64-ndirty cpu) (cfm-sof new)) n) do (ia64-rse-spill cpu))
      ;; the new view
      (dotimes (i (cfm-sof new))
        (let ((p (mod (+ (ia64-bof cpu) (gr-phys i new)) n)))
          (setf (aref gr (+ 32 i)) (aref stk p) (aref nat (+ 32 i)) (aref stn p))))
      (ia64-rotate-view cpu (- (cfm-rrbfr new) (cfm-rrbfr old)) (- (cfm-rrbpr new) (cfm-rrbpr old)))
      (setf (ia64-cfm cpu) new
            (aref (ia64-ar cpu) +ar-bsp+) (ia64-bsp cpu))
      0)))

(defun ia64-gr-out-of-frame (cpu n nat)
  "the stacked register GRn past the frame (n >= 32 + CFM.sof) as the option :out-of-frame-read :physical
   reads it: the physical register BOF + n - 32 (no rotation past SOR), its value (NAT 0) or its NaT (NAT 1);
   a register the RSE stored keeps the value it had, as the architecture's undefined result allows"
  (declare (type ia64 cpu) (type (unsigned-byte 7) n) (type bit nat))
  (with-isa (ia64)
    (let ((p (mod (+ (ia64-bof cpu) (- n 32)) (model-value :stacked-regs))))
      (if (= nat 1) (aref (ia64-stk-nat cpu) p) (aref (ia64-stk cpu) p)))))

(defun ia64-flushrs (cpu)
  "flushrs: every dirty register stored, BSPSTORE = BSP (Vol. 3, flushrs); 0"
  (declare (type ia64 cpu))
  (loop while (> (ia64-ndirty cpu) 0) do (ia64-rse-spill cpu))
  0)

(defun ia64-rotate (cpu)
  "the rrbs decremented, as the loop branches rotate (Vol. 3, br: rotate_regs): each modulo its size; 0"
  (declare (type ia64 cpu))
  (let* ((c (ia64-cfm cpu))
         (sor (cfm-sor c))
         (gr (if (= sor 0) 0 (mod (+ (cfm-rrbgr c) sor -1) sor)))
         (fr (mod (+ (cfm-rrbfr c) 95) 96))
         (pr (mod (+ (cfm-rrbpr c) 47) 48)))
    (ia64-set-frame cpu (make-cfm (cfm-sof c) (cfm-sol c) (bit-field c 14 4) gr fr pr) 0)))
