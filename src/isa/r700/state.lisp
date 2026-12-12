;;;; state.lisp - AMD R700 (TeraScale) shader execution state: GPRs, PV/PS, constants, stack, exports, memory.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Data-Oriented state of one R700 shader thread [R700ISA] chapters 2-4:
;;;;   - GPRs R0..R127 x 4 channels (XYZW), where R124..R127 are clause temporaries T0..T3 by convention
;;;;     (Section 4.6); PV.xyzw and PS hold the previous VLIW5 instruction group's outputs (Section 4.6.2);
;;;;   - Address register AR.xyzw (loaded by MOVA*, Section 4.9.5) and loop index aL (Section 3.7.3);
;;;;   - DX9 constant file C0..C255 (4 channels each) and DX10 constant cache banks KC0/KC1 (16 banks of
;;;;     64 vec4s, locked per ALU clause in 16-vec4 cache lines, Section 4.6.4);
;;;;   - Boolean constants (32 bits for CF_COND_BOOL/NOT_BOOL) and 32 DX9 loop constants (count, init, step);
;;;;   - 1-bit valid mask, 2-bit per-pixel active state (active / inactive-branch / inactive-continue /
;;;;     inactive-break, Section 3.6.1), 1-bit ALU clause predicate register, and 64-entry CF stack for
;;;;     PUSH/POP/ELSE/LOOP_*/CALL/RETURN;
;;;;   - Export buffers (POS0..3, PARAM0..31, PIX MRT0..7, Z), scratch buffer, local data share (LDS),
;;;;     program store, vertex/resource buffer descriptors, texture descriptors, and general dword memory;
;;;;   - Explicit status and refusal fields (+R700-STATUS-REFUSED+, bad-op, bad-w0, bad-w1) so any
;;;;     undescribed or unsupported opcode halts cleanly instead of silently producing wrong values.

(in-package :isa.r700)

(defisa r700 :width 64 :endian :little :state r700
  :doc "AMD R700 (TeraScale) shader ISA: microcode formats, decoders, semantics, and CF/ALU/fetch executor")

;;; ---- execution status codes (0 = running) -------------------------------------------------------

(defconstant +r700-status-running+ 0)
(defconstant +r700-status-ended+ 1)
(defconstant +r700-status-refused+ 2)
(defconstant +r700-status-limit+ 3)
(defconstant +r700-status-fault+ 4)

;;; ---- per-pixel 2-bit active state ([R700ISA] Section 3.6.1) -------------------------------------

(defconstant +r700-active+ 0)
(defconstant +r700-inactive-branch+ 1)
(defconstant +r700-inactive-continue+ 2)
(defconstant +r700-inactive-break+ 3)

;;; ---- CF stack entry kinds (0 = empty) -----------------------------------------------------------

(defconstant +r700-stk-empty+ 0)
(defconstant +r700-stk-branch+ 1)
(defconstant +r700-stk-loop+ 2)
(defconstant +r700-stk-call+ 3)

;;; ---- shader stage kinds -------------------------------------------------------------------------

(defconstant +r700-stage-vs+ 0)
(defconstant +r700-stage-ps+ 1)
(defconstant +r700-stage-gs+ 2)

;;; ---- explicit upper bounds ----------------------------------------------------------------------

(defconstant +r700-gprs+ 128)
(defconstant +r700-gpr-words+ 512)            ; 128 * 4
(defconstant +r700-cfile-vecs+ 256)
(defconstant +r700-cfile-words+ 1024)         ; 256 * 4
(defconstant +r700-kcache-banks+ 16)
(defconstant +r700-kcache-bank-vecs+ 64)      ; 4 cache lines (16 vec4s each) per bank
(defconstant +r700-kcache-words+ 4096)        ; 16 * 64 * 4
(defconstant +r700-loop-consts+ 32)
(defconstant +r700-stack-max+ 64)
(defconstant +r700-max-call-depth+ 32)        ; [R700ISA] Section 3.7.6
(defconstant +r700-prog-max+ 16384)           ; 16384 dwords = 8192 qwords (64 KiB)
(defconstant +r700-mem-words+ 16384)          ; 64 KiB general shader memory (VTX, MEM_EXPORT, TEX)
(defconstant +r700-scratch-words+ 1024)       ; 256 vec4 scratch slots
(defconstant +r700-lds-words+ 1024)           ; 4 KiB local data share
(defconstant +r700-vbuf-max+ 32)              ; vertex/resource buffer descriptors
(defconstant +r700-sem-max+ 32)               ; semantic_id -> GPR table
(defconstant +r700-tex-max+ 16)               ; texture descriptors
(defconstant +r700-exp-pos-max+ 4)            ; POS0..POS3
(defconstant +r700-exp-param-max+ 32)         ; PARAM0..PARAM31
(defconstant +r700-exp-pix-max+ 8)            ; MRT0..MRT7

;;; ---- ALU source operand codes ([R700ISA] Section 4.7.1 & 10.2) ----------------------------------

(defconstant +r700-src-gpr-base+ 0)           ; 0..127: GPR[0..127]
(defconstant +r700-src-kc0-base+ 128)         ; 128..159: kcache bank 0 [0..31]
(defconstant +r700-src-kc1-base+ 160)         ; 160..191: kcache bank 1 [0..31]
(defconstant +r700-src-1-dbl-l+ 244)
(defconstant +r700-src-1-dbl-m+ 245)
(defconstant +r700-src-0-5-dbl-l+ 246)
(defconstant +r700-src-0-5-dbl-m+ 247)
(defconstant +r700-src-0+ 248)                ; 0.0f (#x00000000)
(defconstant +r700-src-1+ 249)                ; 1.0f (#x3F800000)
(defconstant +r700-src-1-int+ 250)            ; 1
(defconstant +r700-src-m-1-int+ 251)          ; -1 (#xFFFFFFFF)
(defconstant +r700-src-0-5+ 252)              ; 0.5f (#x3F000000)
(defconstant +r700-src-literal+ 253)          ; literal constant at tail of ALU group
(defconstant +r700-src-pv+ 254)               ; previous vector result PV.[x,y,z,w]
(defconstant +r700-src-ps+ 255)               ; previous scalar (Trans) result PS
(defconstant +r700-src-cfile-base+ 256)       ; 256..511: C[0..255]

;;; ---- state struct -------------------------------------------------------------------------------

(defstruct (r700 (:conc-name r700-))
  ;; register file & ALU temporaries
  (gpr (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (512)))
  (pv (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (4)))
  (ps 0 :type (unsigned-byte 32))
  (ar (make-array 4 :element-type '(signed-byte 32) :initial-element 0)
   :type (simple-array (signed-byte 32) (4)))
  ;; constant file (DX9) and constant cache banks (DX10)
  (cfile (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (1024)))
  (kcache (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (4096)))
  ;; current ALU clause kcache window locks
  (kc-bank0 0 :type (unsigned-byte 8))
  (kc-mode0 0 :type (unsigned-byte 8))
  (kc-addr0 0 :type (unsigned-byte 16))
  (kc-bank1 0 :type (unsigned-byte 8))
  (kc-mode1 0 :type (unsigned-byte 8))
  (kc-addr1 0 :type (unsigned-byte 16))
  ;; CF boolean and DX9 loop constants
  (bool-const 0 :type (unsigned-byte 32))
  (loop-count (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (loop-init (make-array 32 :element-type '(signed-byte 32) :initial-element 0)
   :type (simple-array (signed-byte 32) (32)))
  (loop-step (make-array 32 :element-type '(signed-byte 32) :initial-element 0)
   :type (simple-array (signed-byte 32) (32)))
  ;; control flow, active/valid/predicate, loop & call state
  (pc 0 :type (unsigned-byte 32))             ; current CF instruction index (in 64-bit qwords)
  (valid 1 :type (unsigned-byte 8))           ; 1 = valid, 0 = killed
  (active 0 :type (unsigned-byte 8))          ; +r700-active+ .. +r700-inactive-break+
  (pred 0 :type (unsigned-byte 8))            ; 0 or 1 (ALU clause predicate)
  (al 0 :type (signed-byte 32))               ; current loop index aL
  (cur-loop-rem 0 :type (unsigned-byte 32))
  (cur-loop-step 0 :type (signed-byte 32))
  (cur-loop-dx10 0 :type (unsigned-byte 8))
  (cur-loop-has-al 0 :type (unsigned-byte 8))
  (call-depth 0 :type (unsigned-byte 32))
  (fs-addr 0 :type (unsigned-byte 32))        ; fetch subroutine qword address (CALL_FS)
  (in-fs 0 :type (unsigned-byte 8))
  (stage 1 :type (unsigned-byte 8))           ; default PS (+r700-stage-ps+)
  (gpr-count 124 :type (unsigned-byte 8))     ; declared thread GPRs [0..gpr-count-1]
  (temp-count 4 :type (unsigned-byte 8))      ; clause temporaries [128-temp-count..127]
  (prefer-vector 1 :type (unsigned-byte 8))   ; CONFIG.ALU_INST_PREFER_VECTOR (1 = vector)
  ;; CF stack (parallel data-oriented arrays, sp = 0 is empty)
  (sp 0 :type (unsigned-byte 32))
  (stk-kind (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (64)))
  (stk-active (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (64)))
  (stk-ret-pc (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (64)))
  (stk-call-depth (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (64)))
  (stk-al (make-array 64 :element-type '(signed-byte 32) :initial-element 0)
   :type (simple-array (signed-byte 32) (64)))
  (stk-loop-rem (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (64)))
  (stk-loop-step (make-array 64 :element-type '(signed-byte 32) :initial-element 0)
   :type (simple-array (signed-byte 32) (64)))
  (stk-flags (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (64)))
  ;; exports: POS0..3, PARAM0..31, PIX MRT0..7, Z, GS emit/cut counts
  (exp-pos (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16)))
  (exp-pos-mask 0 :type (unsigned-byte 8))
  (exp-param (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (128)))
  (exp-param-mask 0 :type (unsigned-byte 32))
  (exp-pix (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (exp-pix-mask 0 :type (unsigned-byte 8))
  (exp-z 0 :type (unsigned-byte 32))
  (exp-z-written 0 :type (unsigned-byte 8))
  (emit-count 0 :type (unsigned-byte 32))
  (cut-count 0 :type (unsigned-byte 32))
  ;; texture/gradient temporary state
  (grad-h (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (4)))
  (grad-v (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (4)))
  (tex-out (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (4)))
  ;; VLIW5 ALU group scratch buffers (reused per group, zero allocation)
  (grp-w0 (make-array 5 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (5)))
  (grp-w1 (make-array 5 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (5)))
  (grp-slot (make-array 5 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (5)))
  (grp-s0 (make-array 5 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (5)))
  (grp-s1 (make-array 5 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (5)))
  (grp-s2 (make-array 5 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (5)))
  (grp-out (make-array 5 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (5)))
  (grp-aux (make-array 5 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (5)))
  (grp-used (make-array 5 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (5)))
  (grp-done (make-array 5 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (5)))
  (grp-new-pv (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (4)))
  (grp-pv-keep (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (4)))
  ;; program buffer (32-bit little-endian dwords)
  (prog (make-array 16384 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16384)))
  (prog-len 0 :type (unsigned-byte 32))       ; length in dwords
  ;; shader memory stores (general dword memory, scratch, LDS)
  (mem (make-array 16384 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16384)))
  (scratch (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (1024)))
  (lds (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (1024)))
  ;; vertex buffer descriptors (32 buffers)
  (vbuf-base (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (vbuf-size (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (vbuf-stride (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (vbuf-fmt (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (32)))
  (vbuf-num (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (32)))
  (vbuf-comp (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (32)))
  ;; semantic_id -> GPR mapping (for VTX_INST_SEMANTIC)
  (sem-gpr (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (32)))
  ;; texture descriptors (16 resources, backed by mem as RGBA32F texels)
  (tex-base (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16)))
  (tex-w (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16)))
  (tex-h (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16)))
  (tex-d (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16)))
  (tex-mips (make-array 16 :element-type '(unsigned-byte 32) :initial-element 1)
   :type (simple-array (unsigned-byte 32) (16)))
  (tex-samples (make-array 16 :element-type '(unsigned-byte 32) :initial-element 1)
   :type (simple-array (unsigned-byte 32) (16)))
  (tex-lod-bias 0 :type (unsigned-byte 8))
  ;; execution status, step counter, and refusal diagnostics
  (status 0 :type (unsigned-byte 8))
  (steps 0 :type (unsigned-byte 32))
  (bad-op -1 :type (signed-byte 32))
  (bad-w0 0 :type (unsigned-byte 32))
  (bad-w1 0 :type (unsigned-byte 32)))

;;; ---- reset and accessors ------------------------------------------------------------------------

(defun r700-reset (st)
  "Reset ST to a clean initial state (GPRs, constants, stack, exports, buffers, status)."
  (declare (type r700 st))
  (let ((gpr (r700-gpr st))
        (pv (r700-pv st))
        (ar (r700-ar st))
        (cf (r700-cfile st))
        (kc (r700-kcache st))
        (lc (r700-loop-count st))
        (li (r700-loop-init st))
        (ls (r700-loop-step st))
        (sk (r700-stk-kind st))
        (sa (r700-stk-active st))
        (sr (r700-stk-ret-pc st))
        (sc (r700-stk-call-depth st))
        (sal (r700-stk-al st))
        (slr (r700-stk-loop-rem st))
        (sls (r700-stk-loop-step st))
        (sf (r700-stk-flags st))
        (epos (r700-exp-pos st))
        (epar (r700-exp-param st))
        (epix (r700-exp-pix st))
        (gh (r700-grad-h st))
        (gv (r700-grad-v st))
        (to (r700-tex-out st))
        (vb (r700-vbuf-base st))
        (vs (r700-vbuf-size st))
        (vst (r700-vbuf-stride st))
        (vf (r700-vbuf-fmt st))
        (vn (r700-vbuf-num st))
        (vc (r700-vbuf-comp st))
        (sg (r700-sem-gpr st))
        (tb (r700-tex-base st))
        (tw (r700-tex-w st))
        (th (r700-tex-h st))
        (td (r700-tex-d st))
        (tm (r700-tex-mips st))
        (ts (r700-tex-samples st))
        (scr (r700-scratch st))
        (lds (r700-lds st)))
    (dotimes (i +r700-gpr-words+) (setf (aref gpr i) 0))
    (dotimes (i 4)
      (setf (aref pv i) 0 (aref ar i) 0 (aref gh i) 0 (aref gv i) 0 (aref to i) 0))
    (dotimes (i +r700-cfile-words+) (setf (aref cf i) 0))
    (dotimes (i +r700-kcache-words+) (setf (aref kc i) 0))
    (dotimes (i +r700-loop-consts+) (setf (aref lc i) 0 (aref li i) 0 (aref ls i) 0))
    (dotimes (i +r700-stack-max+)
      (setf (aref sk i) 0 (aref sa i) 0 (aref sr i) 0 (aref sc i) 0
            (aref sal i) 0 (aref slr i) 0 (aref sls i) 0 (aref sf i) 0))
    (dotimes (i 16) (setf (aref epos i) 0))
    (dotimes (i 128) (setf (aref epar i) 0))
    (dotimes (i 32) (setf (aref epix i) 0))
    (dotimes (i +r700-vbuf-max+)
      (setf (aref vb i) 0 (aref vs i) 0 (aref vst i) 0 (aref vf i) 0 (aref vn i) 0 (aref vc i) 0))
    (dotimes (i +r700-sem-max+) (setf (aref sg i) i))
    (dotimes (i +r700-tex-max+)
      (setf (aref tb i) 0 (aref tw i) 0 (aref th i) 0 (aref td i) 0 (aref tm i) 1 (aref ts i) 1))
    (dotimes (i +r700-scratch-words+) (setf (aref scr i) 0))
    (dotimes (i +r700-lds-words+) (setf (aref lds i) 0)))
  (setf (r700-ps st) 0
        (r700-kc-bank0 st) 0 (r700-kc-mode0 st) 0 (r700-kc-addr0 st) 0
        (r700-kc-bank1 st) 0 (r700-kc-mode1 st) 0 (r700-kc-addr1 st) 0
        (r700-bool-const st) 0
        (r700-pc st) 0
        (r700-valid st) 1
        (r700-active st) +r700-active+
        (r700-pred st) 0
        (r700-al st) 0
        (r700-cur-loop-rem st) 0
        (r700-cur-loop-step st) 0
        (r700-cur-loop-dx10 st) 0
        (r700-cur-loop-has-al st) 0
        (r700-call-depth st) 0
        (r700-fs-addr st) 0
        (r700-in-fs st) 0
        (r700-stage st) +r700-stage-ps+
        (r700-gpr-count st) 124
        (r700-temp-count st) 4
        (r700-prefer-vector st) 1
        (r700-sp st) 0
        (r700-exp-pos-mask st) 0
        (r700-exp-param-mask st) 0
        (r700-exp-pix-mask st) 0
        (r700-exp-z st) 0
        (r700-exp-z-written st) 0
        (r700-emit-count st) 0
        (r700-cut-count st) 0
        (r700-tex-lod-bias st) 0
        (r700-prog-len st) 0
        (r700-status st) +r700-status-running+
        (r700-steps st) 0
        (r700-bad-op st) -1
        (r700-bad-w0 st) 0
        (r700-bad-w1 st) 0)
  nil)

(defun r700-refuse (st op w0 w1)
  "Halt ST with +R700-STATUS-REFUSED+ and record the undescribed/unsupported opcode and instruction words."
  (declare (type r700 st) (type s32 op) (type u32 w0 w1))
  (setf (r700-status st) +r700-status-refused+
        (r700-bad-op st) op
        (r700-bad-w0 st) w0
        (r700-bad-w1 st) w1)
  nil)

(defun r700-fault (st w0 w1)
  "Halt ST with +R700-STATUS-FAULT+ on an illegal execution state (stack/PC fault)."
  (declare (type r700 st) (type u32 w0 w1))
  (setf (r700-status st) +r700-status-fault+
        (r700-bad-w0 st) w0
        (r700-bad-w1 st) w1)
  nil)

(defun r700-gpr-get (st reg chan)
  (declare (type r700 st) (type u32 reg chan))
  (if (and (< reg +r700-gprs+) (< chan 4))
      (aref (r700-gpr st) (+ (* reg 4) chan))
      0))

(defun r700-gpr-set (st reg chan val)
  (declare (type r700 st) (type u32 reg chan val))
  (when (and (< reg +r700-gprs+) (< chan 4))
    (setf (aref (r700-gpr st) (+ (* reg 4) chan)) (wrap 32 val)))
  nil)

(defun r700-gpr-set4 (st reg x y z w)
  (declare (type r700 st) (type u32 reg x y z w))
  (when (< reg +r700-gprs+)
    (let ((g (r700-gpr st)) (b (* reg 4)))
      (declare (type u32 b))
      (setf (aref g b) (wrap 32 x)
            (aref g (+ b 1)) (wrap 32 y)
            (aref g (+ b 2)) (wrap 32 z)
            (aref g (+ b 3)) (wrap 32 w))))
  nil)

(defun r700-cfile-get (st idx chan)
  (declare (type r700 st) (type u32 idx chan))
  (if (and (< idx +r700-cfile-vecs+) (< chan 4))
      (aref (r700-cfile st) (+ (* idx 4) chan))
      #x7FFFFFFF))

(defun r700-cfile-set (st idx chan val)
  (declare (type r700 st) (type u32 idx chan val))
  (when (and (< idx +r700-cfile-vecs+) (< chan 4))
    (setf (aref (r700-cfile st) (+ (* idx 4) chan)) (wrap 32 val)))
  nil)

(defun r700-cfile-set4 (st idx x y z w)
  (declare (type r700 st) (type u32 idx x y z w))
  (when (< idx +r700-cfile-vecs+)
    (let ((cf (r700-cfile st)) (b (* idx 4)))
      (declare (type u32 b))
      (setf (aref cf b) (wrap 32 x)
            (aref cf (+ b 1)) (wrap 32 y)
            (aref cf (+ b 2)) (wrap 32 z)
            (aref cf (+ b 3)) (wrap 32 w))))
  nil)

(defun r700-kcache-get (st bank vec chan)
  (declare (type r700 st) (type u32 bank vec chan))
  (if (and (< bank +r700-kcache-banks+) (< vec +r700-kcache-bank-vecs+) (< chan 4))
      (aref (r700-kcache st) (+ (* (+ (* bank +r700-kcache-bank-vecs+) vec) 4) chan))
      #x7FFFFFFF))

(defun r700-kcache-set (st bank vec chan val)
  (declare (type r700 st) (type u32 bank vec chan val))
  (when (and (< bank +r700-kcache-banks+) (< vec +r700-kcache-bank-vecs+) (< chan 4))
    (setf (aref (r700-kcache st) (+ (* (+ (* bank +r700-kcache-bank-vecs+) vec) 4) chan))
          (wrap 32 val)))
  nil)

(defun r700-kcache-set4 (st bank vec x y z w)
  (declare (type r700 st) (type u32 bank vec x y z w))
  (when (and (< bank +r700-kcache-banks+) (< vec +r700-kcache-bank-vecs+))
    (let ((kc (r700-kcache st))
          (b (* (+ (* bank +r700-kcache-bank-vecs+) vec) 4)))
      (declare (type u32 b))
      (setf (aref kc b) (wrap 32 x)
            (aref kc (+ b 1)) (wrap 32 y)
            (aref kc (+ b 2)) (wrap 32 z)
            (aref kc (+ b 3)) (wrap 32 w))))
  nil)

(defun r700-set-bool-const (st idx val)
  (declare (type r700 st) (type u32 idx val))
  (when (< idx 32)
    (let ((bit (ash 1 idx)))
      (declare (type u32 bit))
      (setf (r700-bool-const st)
            (if (/= val 0)
                (logior (r700-bool-const st) bit)
                (logand (r700-bool-const st) (wrap 32 (lognot bit)))))))
  nil)

(defun r700-set-loop-const (st idx count init step)
  (declare (type r700 st) (type u32 idx count) (type s32 init step))
  (when (< idx +r700-loop-consts+)
    (setf (aref (r700-loop-count st) idx) count
          (aref (r700-loop-init st) idx) init
          (aref (r700-loop-step st) idx) step))
  nil)

(defun r700-prog-put (st idx word)
  (declare (type r700 st) (type u32 idx word))
  (when (< idx +r700-prog-max+)
    (setf (aref (r700-prog st) idx) (wrap 32 word))
    (when (>= idx (r700-prog-len st))
      (setf (r700-prog-len st) (+ idx 1))))
  nil)

(defun r700-prog-put64 (st qidx w0 w1)
  "Write a 64-bit instruction/literal pair (W0, W1) at quadword index QIDX."
  (declare (type r700 st) (type u32 qidx w0 w1))
  (let ((idx (* qidx 2)))
    (declare (type u32 idx))
    (r700-prog-put st idx w0)
    (r700-prog-put st (+ idx 1) w1))
  nil)

(defun r700-prog-put128 (st qidx w0 w1 w2 w3)
  "Write a 128-bit fetch instruction (W0..W3) starting at quadword index QIDX."
  (declare (type r700 st) (type u32 qidx w0 w1 w2 w3))
  (let ((idx (* qidx 2)))
    (declare (type u32 idx))
    (r700-prog-put st idx w0)
    (r700-prog-put st (+ idx 1) w1)
    (r700-prog-put st (+ idx 2) w2)
    (r700-prog-put st (+ idx 3) w3))
  nil)

(defun r700-mem-read32 (st byte-addr)
  "Read a 32-bit little-endian word from ST's general shader memory at BYTE-ADDR."
  (declare (type r700 st) (type u32 byte-addr))
  (let ((widx (ash byte-addr -2))
        (boff (logand byte-addr 3)))
    (declare (type u32 widx boff))
    (cond ((>= widx +r700-mem-words+) 0)
          ((= boff 0) (aref (r700-mem st) widx))
          ((< (+ widx 1) +r700-mem-words+)
           (let ((lo (aref (r700-mem st) widx))
                 (hi (aref (r700-mem st) (+ widx 1)))
                 (sh (* boff 8)))
             (declare (type u32 lo hi sh))
             (wrap 32 (logior (ash lo (- sh)) (ash hi (- 32 sh))))))
          (t 0))))

(defun r700-mem-write32 (st byte-addr val)
  "Write a 32-bit little-endian word to ST's general shader memory at BYTE-ADDR (4-byte aligned)."
  (declare (type r700 st) (type u32 byte-addr val))
  (let ((widx (ash byte-addr -2)))
    (declare (type u32 widx))
    (when (< widx +r700-mem-words+)
      (setf (aref (r700-mem st) widx) (wrap 32 val))))
  nil)

(defun r700-mem-read8 (st byte-addr)
  (declare (type r700 st) (type u32 byte-addr))
  (let ((widx (ash byte-addr -2))
        (boff (logand byte-addr 3)))
    (declare (type u32 widx boff))
    (if (< widx +r700-mem-words+)
        (logand (ash (aref (r700-mem st) widx) (- (* boff 8))) #xFF)
        0)))

(defun r700-mem-read16 (st byte-addr)
  (declare (type r700 st) (type u32 byte-addr))
  (logior (r700-mem-read8 st byte-addr)
          (ash (r700-mem-read8 st (+ byte-addr 1)) 8)))

(defun r700-vbuf-set (st id base-byte size-bytes stride-bytes data-format num-format format-comp)
  (declare (type r700 st) (type u32 id base-byte size-bytes stride-bytes)
           (type u8 data-format num-format format-comp))
  (when (< id +r700-vbuf-max+)
    (setf (aref (r700-vbuf-base st) id) base-byte
          (aref (r700-vbuf-size st) id) size-bytes
          (aref (r700-vbuf-stride st) id) stride-bytes
          (aref (r700-vbuf-fmt st) id) data-format
          (aref (r700-vbuf-num st) id) num-format
          (aref (r700-vbuf-comp st) id) format-comp))
  nil)

(defun r700-tex-set (st id base-byte w h d mips)
  (declare (type r700 st) (type u32 id base-byte w h d mips))
  (when (< id +r700-tex-max+)
    (setf (aref (r700-tex-base st) id) base-byte
          (aref (r700-tex-w st) id) w
          (aref (r700-tex-h st) id) h
          (aref (r700-tex-d st) id) d
          (aref (r700-tex-mips st) id) mips
          (aref (r700-tex-samples st) id) 1))
  nil)

(defun r700-tex-samples-set (st id samples)
  (declare (type r700 st) (type u32 id samples))
  (when (< id +r700-tex-max+)
    (setf (aref (r700-tex-samples st) id) samples))
  nil)

(defun r700-exp-pos-get (st idx chan)
  (declare (type r700 st) (type u32 idx chan))
  (if (and (< idx +r700-exp-pos-max+) (< chan 4))
      (aref (r700-exp-pos st) (+ (* idx 4) chan))
      0))

(defun r700-exp-param-get (st idx chan)
  (declare (type r700 st) (type u32 idx chan))
  (if (and (< idx +r700-exp-param-max+) (< chan 4))
      (aref (r700-exp-param st) (+ (* idx 4) chan))
      0))

(defun r700-exp-pix-get (st idx chan)
  (declare (type r700 st) (type u32 idx chan))
  (if (and (< idx +r700-exp-pix-max+) (< chan 4))
      (aref (r700-exp-pix st) (+ (* idx 4) chan))
      0))
