;;;; state.lisp - architectural state of the PSP Graphics Engine (GE) and command hooks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Holds the 256-word GE command register file (read back by sceGeGetCmd [PSPSDK]
;;;; pspge.h and verified by [PSPAUTOTESTS] tests/gpu/ge/get.cpp), display-list
;;;; address/control state (PC, BASE, OFFSET_ADDR, VADDR, IADDR, call stack,
;;;; SIGNAL/FINISH/END flags, bounding-box result), and the five matrix upload
;;;; banks (8x12 bone, 12 world, 12 view, 16 projection, 12 texgen).
;;;;
;;;; Matrix upload wrap/clamp behavior matches [PSPAUTOTESTS] tests/gpu/ge/get.expected:
;;;;   - BONE (96 entries), WORLD (12), VIEW (12), TGEN (12): writes past the end stop
;;;;     without wrapping back over index 0.
;;;;   - PROJ (16 entries): wraps modulo 16.
;;;;
;;;; Float24 values in GE commands are the upper 24 bits of IEEE-754 binary32
;;;; ([PSPSDK] src/gu/guInternal.h sendCommandf: t.i >> 8).

(in-package :isa.ge)

(defconstant +ge-call-depth+ 2)
(defconstant +ge-bone-floats+ 96)
(defconstant +ge-world-floats+ 12)
(defconstant +ge-view-floats+ 12)
(defconstant +ge-proj-floats+ 16)
(defconstant +ge-tgen-floats+ 12)

(defstruct (ge (:conc-name ge-))
  ;; Raw 32-bit command register file indexed by the 8-bit command opcode (0..255).
  (cmds (make-array 256 :element-type 'u32 :initial-element 0) :type (simple-array u32 (256)))
  ;; Display-list execution and addressing state.
  ;; PC convention: GE-PC holds the 32-bit address of the CURRENT command being executed by
  ;; GE-EXECUTE. ORIGIN latches GE-PC directly; CALL pushes (GE-PC + 4) as the return PC;
  ;; taken control-flow commands (JUMP, taken BJUMP, non-overflow CALL, non-underflow RET)
  ;; update GE-PC and set JUMP-PENDING to 1 so a display-list runner advances GE-PC by 4 iff
  ;; JUMP-PENDING is 0.
  (pc 0 :type u32)
  (stall 0 :type u32)
  (base 0 :type u32)
  (offset-addr 0 :type u32)
  (vaddr 0 :type u32)
  (iaddr 0 :type u32)
  (call-pc (make-array 2 :element-type 'u32 :initial-element 0) :type (simple-array u32 (2)))
  (call-offset (make-array 2 :element-type 'u32 :initial-element 0) :type (simple-array u32 (2)))
  (call-sp 0 :type u8)
  (jump-pending 0 :type u8)
  (bbox-result 1 :type u8)
  (halted 0 :type u8)
  ;; Signal and finish latches.
  (signal-behavior 0 :type u8)
  (signal-arg 0 :type u16)
  (signal-pending 0 :type u8)
  (finish-arg 0 :type u16)
  (finish-pending 0 :type u8)
  ;; Matrix upload banks (stored as raw 24-bit float payloads, matching sceGeGetMtx).
  (bone-mtx (make-array 96 :element-type 'u32 :initial-element 0) :type (simple-array u32 (96)))
  (bone-idx 0 :type u8)
  (world-mtx (make-array 12 :element-type 'u32 :initial-element 0) :type (simple-array u32 (12)))
  (world-idx 0 :type u8)
  (view-mtx (make-array 12 :element-type 'u32 :initial-element 0) :type (simple-array u32 (12)))
  (view-idx 0 :type u8)
  (proj-mtx (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (proj-idx 0 :type u8)
  (tgen-mtx (make-array 12 :element-type 'u32 :initial-element 0) :type (simple-array u32 (12)))
  (tgen-idx 0 :type u8)
  ;; Execution and fault/edge-case counters.
  (commands 0 :type u64)
  (draws 0 :type u32)
  (transfers 0 :type u32)
  (unknowns 0 :type u32)
  (last-unknown 0 :type u32)
  (call-overflows 0 :type u32)
  (ret-underflows 0 :type u32))

(defun ge-reset (g)
  "Reset all GE command registers, matrices, call stack, and latches to power-on zero state."
  (declare (type ge g))
  (dotimes (i 256) (setf (aref (ge-cmds g) i) 0))
  (dotimes (i +ge-call-depth+) (setf (aref (ge-call-pc g) i) 0 (aref (ge-call-offset g) i) 0))
  (dotimes (i +ge-bone-floats+) (setf (aref (ge-bone-mtx g) i) 0))
  (dotimes (i +ge-world-floats+) (setf (aref (ge-world-mtx g) i) 0))
  (dotimes (i +ge-view-floats+) (setf (aref (ge-view-mtx g) i) 0))
  (dotimes (i +ge-proj-floats+) (setf (aref (ge-proj-mtx g) i) 0))
  (dotimes (i +ge-tgen-floats+) (setf (aref (ge-tgen-mtx g) i) 0))
  (setf (ge-pc g) 0 (ge-stall g) 0 (ge-base g) 0 (ge-offset-addr g) 0
        (ge-vaddr g) 0 (ge-iaddr g) 0 (ge-call-sp g) 0
        (ge-jump-pending g) 0 (ge-bbox-result g) 1 (ge-halted g) 0
        (ge-signal-behavior g) 0 (ge-signal-arg g) 0 (ge-signal-pending g) 0
        (ge-finish-arg g) 0 (ge-finish-pending g) 0
        (ge-bone-idx g) 0 (ge-world-idx g) 0 (ge-view-idx g) 0
        (ge-proj-idx g) 0 (ge-tgen-idx g) 0
        (ge-commands g) 0 (ge-draws g) 0 (ge-transfers g) 0
        (ge-unknowns g) 0 (ge-last-unknown g) 0
        (ge-call-overflows g) 0 (ge-ret-underflows g) 0)
  nil)

;;; ---- float24 and address helpers --------------------------------------------------------

(defun ge-float24->u32 (val24)
  "Expand a 24-bit GE float payload into its 32-bit IEEE-754 binary32 bit pattern."
  (declare (type u32 val24))
  (wrap 32 (ash (logand val24 #xFFFFFF) 8)))

(defun ge-u32->float24 (bits32)
  "Truncate a 32-bit IEEE-754 binary32 bit pattern to a 24-bit GE float payload ([PSPSDK] sendCommandf)."
  (declare (type u32 bits32))
  (ldb (byte 24 8) bits32))

(defun ge-resolve-addr (g addr24)
  "Resolve a 24-bit GE command address operand using BASE and OFFSET_ADDR:
   ((base | addr24) + offset_addr) mod 2^32."
  (declare (type ge g) (type u32 addr24))
  (wrap 32 (+ (logior (ge-base g) (logand addr24 #xFFFFFF)) (ge-offset-addr g))))

(defun ge-addr24-hi (lo-word hi-word)
  "Combine a 24-bit low address word and a width/upper word whose bits 16..23 hold address bits 24..31."
  (declare (type u32 lo-word hi-word))
  (logior (ldb (byte 24 0) lo-word) (wrap 32 (ash (ldb (byte 8 16) hi-word) 24))))

(defun ge-fb-addr (g)
  "32-bit framebuffer address from FRAME_BUF_PTR and FRAME_BUF_WIDTH."
  (declare (type ge g))
  (ge-addr24-hi (aref (ge-cmds g) +ge-cmd-frame-buf-ptr+)
                (aref (ge-cmds g) +ge-cmd-frame-buf-width+)))

(defun ge-zb-addr (g)
  "32-bit depth buffer address from Z_BUF_PTR and Z_BUF_WIDTH."
  (declare (type ge g))
  (ge-addr24-hi (aref (ge-cmds g) +ge-cmd-z-buf-ptr+)
                (aref (ge-cmds g) +ge-cmd-z-buf-width+)))

(defun ge-tex-addr (g level)
  "32-bit texture address for mipmap LEVEL (0..7) from TEX_ADDRn and TEX_BUF_WIDTHn."
  (declare (type ge g) (type (unsigned-byte 3) level))
  (ge-addr24-hi (aref (ge-cmds g) (+ +ge-cmd-tex-addr0+ level))
                (aref (ge-cmds g) (+ +ge-cmd-tex-buf-width0+ level))))

(defun ge-clut-addr (g)
  "32-bit CLUT address from CLUT_BUF_PTR and CLUT_BUF_WIDTH."
  (declare (type ge g))
  (ge-addr24-hi (aref (ge-cmds g) +ge-cmd-clut-buf-ptr+)
                (aref (ge-cmds g) +ge-cmd-clut-buf-width+)))

(defun ge-xfer-src-addr (g)
  "32-bit block-transfer source address from TRANSFER_SRC and TRANSFER_SRC_W."
  (declare (type ge g))
  (ge-addr24-hi (aref (ge-cmds g) +ge-cmd-transfer-src+)
                (aref (ge-cmds g) +ge-cmd-transfer-src-w+)))

(defun ge-xfer-dst-addr (g)
  "32-bit block-transfer destination address from TRANSFER_DST and TRANSFER_DST_W."
  (declare (type ge g))
  (ge-addr24-hi (aref (ge-cmds g) +ge-cmd-transfer-dst+)
                (aref (ge-cmds g) +ge-cmd-transfer-dst-w+)))

;;; ---- action hooks (redefinable by list runner / renderer / transfer engine) -------------

(declaim (notinline ge-on-prim ge-on-bezier ge-on-spline ge-on-bbox
                    ge-on-jump ge-on-bjump ge-on-call ge-on-ret ge-on-end
                    ge-on-signal ge-on-finish ge-on-origin
                    ge-on-clut-load ge-on-tex-flush ge-on-tex-sync ge-on-transfer-start))

(defun ge-on-prim (g prim count)
  "Hook invoked by DEFINSN PRIM (04h)."
  (declare (type ge g) (type (unsigned-byte 3) prim) (type u16 count) (ignore prim count))
  (setf (ge-draws g) (wrap 32 (+ (ge-draws g) 1)))
  nil)

(defun ge-on-bezier (g ucount vcount)
  "Hook invoked by DEFINSN BEZIER (05h)."
  (declare (type ge g) (type u8 ucount vcount) (ignore ucount vcount))
  (setf (ge-draws g) (wrap 32 (+ (ge-draws g) 1)))
  nil)

(defun ge-on-spline (g ucount vcount uedge vedge)
  "Hook invoked by DEFINSN SPLINE (06h)."
  (declare (type ge g) (type u8 ucount vcount) (type (unsigned-byte 2) uedge vedge)
           (ignore ucount vcount uedge vedge))
  (setf (ge-draws g) (wrap 32 (+ (ge-draws g) 1)))
  nil)

(defun ge-on-bbox (g count)
  "Hook invoked by DEFINSN BOUNDING_BOX (07h).
   COUNT = 0 tests outside (bbox-result = 0, so a following BJUMP is taken;
   [PSPAUTOTESTS] tests/gpu/bounding/count.expected and displaylist/alignment.cpp).
   Non-zero COUNT defaults to visible (1) until a vertex frustum tester overrides this hook."
  (declare (type ge g) (type u16 count))
  (setf (ge-bbox-result g) (if (= count 0) 0 1))
  nil)

(defun ge-on-jump (g addr)
  "Hook invoked by DEFINSN JUMP (08h): jump PC to 4-byte-aligned resolved address."
  (declare (type ge g) (type u32 addr))
  (setf (ge-pc g) (logand (ge-resolve-addr g addr) #xFFFFFFFC)
        (ge-jump-pending g) 1)
  nil)

(defun ge-on-bjump (g addr)
  "Hook invoked by DEFINSN BJUMP (09h): jump PC when last BOUNDING_BOX tested outside."
  (declare (type ge g) (type u32 addr))
  (when (= (ge-bbox-result g) 0)
    (setf (ge-pc g) (logand (ge-resolve-addr g addr) #xFFFFFFFC)
          (ge-jump-pending g) 1))
  nil)

(defun ge-on-call (g addr)
  "Hook invoked by DEFINSN CALL (0Ah): push return PC (GE-PC + 4) and OFFSET_ADDR onto the
   2-entry hardware call stack, then jump to the 4-byte-aligned resolved address.
   When the 2-entry stack is already full, hardware continues past CALL without jumping
   ([PSPAUTOTESTS] tests/gpu/callstack/depth.expected); count the overflow."
  (declare (type ge g) (type u32 addr))
  (let ((sp (ge-call-sp g)))
    (if (< sp +ge-call-depth+)
        (setf (aref (ge-call-pc g) sp) (wrap 32 (+ (logand (ge-pc g) #xFFFFFFFC) 4))
              (aref (ge-call-offset g) sp) (ge-offset-addr g)
              (ge-call-sp g) (+ sp 1)
              (ge-pc g) (logand (ge-resolve-addr g addr) #xFFFFFFFC)
              (ge-jump-pending g) 1)
        (setf (ge-call-overflows g) (wrap 32 (+ (ge-call-overflows g) 1)))))
  nil)

(defun ge-on-ret (g)
  "Hook invoked by DEFINSN RET (0Bh): pop PC and OFFSET_ADDR from the 2-entry hardware
   call stack. On empty stack, do not jump and count the underflow."
  (declare (type ge g))
  (let ((sp (ge-call-sp g)))
    (if (> sp 0)
        (let ((prev (- sp 1)))
          (setf (ge-call-sp g) prev
                (ge-pc g) (aref (ge-call-pc g) prev)
                (ge-offset-addr g) (aref (ge-call-offset g) prev)
                (ge-jump-pending g) 1))
        (setf (ge-ret-underflows g) (wrap 32 (+ (ge-ret-underflows g) 1)))))
  nil)

(defun ge-on-end (g arg)
  "Hook invoked by DEFINSN END (0Ch)."
  (declare (type ge g) (type u16 arg) (ignore arg))
  (setf (ge-halted g) 1)
  nil)

(defun ge-on-signal (g behavior arg)
  "Hook invoked by DEFINSN SIGNAL (0Eh)."
  (declare (type ge g) (type u8 behavior) (type u16 arg))
  (setf (ge-signal-behavior g) behavior
        (ge-signal-arg g) arg
        (ge-signal-pending g) 1)
  nil)

(defun ge-on-finish (g arg)
  "Hook invoked by DEFINSN FINISH (0Fh)."
  (declare (type ge g) (type u16 arg))
  (setf (ge-finish-arg g) arg
        (ge-finish-pending g) 1)
  nil)

(defun ge-on-origin (g)
  "Hook invoked by DEFINSN ORIGIN (14h): latch current PC into OFFSET_ADDR."
  (declare (type ge g))
  (setf (ge-offset-addr g) (logand (ge-pc g) #xFFFFFFFC))
  nil)

(defun ge-on-clut-load (g blocks)
  "Hook invoked by DEFINSN CLUT_LOAD (C4h)."
  (declare (type ge g) (type (unsigned-byte 6) blocks) (ignore g blocks))
  nil)

(defun ge-on-tex-flush (g)
  "Hook invoked by DEFINSN TEX_FLUSH (CBh)."
  (declare (type ge g) (ignore g))
  nil)

(defun ge-on-tex-sync (g)
  "Hook invoked by DEFINSN TEX_SYNC (CCh)."
  (declare (type ge g) (ignore g))
  nil)

(defun ge-on-transfer-start (g bpp32)
  "Hook invoked by DEFINSN TRANSFER_START (EAh)."
  (declare (type ge g) (type (unsigned-byte 1) bpp32) (ignore bpp32))
  (setf (ge-transfers g) (wrap 32 (+ (ge-transfers g) 1)))
  nil)
