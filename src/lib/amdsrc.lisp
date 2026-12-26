;;;; amdsrc.lisp - AMD's shaders: a source operand's code, the constants it names and how wide it is; and a result's width.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The one copy for GCN's and RDNA's readers: the wave executor (src/isa/rdna/rdnaexec.lisp) and the shader translator's
;;;; scalar walk and lanes (src/isel/amdgrv.lisp). They read the registers themselves and ask here for the rest.
;;;; Package LIB.AMDSRC. Loaded by src/lib/files.cmake, so every build has it, and by the test lists that load one of its
;;;; users without XSPE_LIB (tests/isa/rdna/tests.cmake, tests/isel/tests.cmake).
;;;;
;;;; The codes are the same in both ISAs ([AMDCI] 6.2 Table 6.1, [RDNA2ISA] 6.2.1): 0-127 scalar registers, 128-208 the
;;;; integers 0 to 64 and -1 to -16, 240-247 floats, 248 1/(2*pi) (reserved in gfx7), 251-253 VCCZ, EXECZ and SCC, 255 the
;;;; literal after the instruction, 256-511 vector registers. Which bits a constant is depends on what reads it, its KIND:
;;;;   0   a 64-bit operand of bits or an unsigned integer: a literal gets zeros above
;;;;   1   a binary64 operand: a literal is the upper half
;;;;   2   a signed 64-bit integer operand: a literal is sign extended
;;;;   3   a 32-bit operand: a float is a binary32
;;;;   4   a binary16 operand: a float is a binary16
;;;; ([RDNA2ISA] 6.2.1, "Literal Expansion to 64 bits"). A float is a binary64 in every 64-bit operand, an integer's too:
;;;; that is how LLVM encodes S_MOV_B64 of the double 1.0.
;;;;
;;;; Not described, so the readers refuse them by name (AMD-SRC-KNOWN-P, AMD-SRC-NAME): the memory apertures, the pixel
;;;; wave's id, a dword of the LDS, and what an SDWA or DPP dword picks. The translator reads SDWA before it asks here.

(defpackage :lib.amdsrc
  (:use :cl :core)
  (:export #:amd-src-const-p #:amd-src-const #:amd-src-known-p #:amd-src-name #:amd-src64-p #:amd-src-kind #:amd-src-kinds
           #:amd-src-fwidth #:amd-dst-fwidth #:amd-dst16-p #:amd-dst-mods
           #:+amd-src-32+ #:+amd-src-16+
           #:+aop-smem-load+ #:+aop-endpgm+ #:+aop-barrier+ #:+aop-branch+ #:+aop-cbranch-scc+ #:+aop-cbranch-lane+
           #:+aop-getpc+ #:+aop-setpc+ #:+aop-swappc+ #:+aop-wqm64+ #:+aop-interp+ #:+aop-buf+
           #:+aop-img-resinfo+ #:+aop-img-sto+ #:+aop-img-sample+ #:+aop-ds+ #:+aop-compare+ #:+aop-valu-sdst+
           #:amd-classify-op))

(in-package :lib.amdsrc)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +amd-src-32+ 3)
  (defconstant +amd-src-16+ 4)

  (defun amd-op-types (name)
    "the types that NAME ends in, as widths, a float's positive and an integer's 0: v_cvt_f16_f32 -> (16 32)"
    (let ((s (string-downcase (string name))) (out nil) (at 0))
      (loop
        (let* ((end (or (position #\_ s :start at) (length s))) (tok (subseq s at end)))
          (when (and (> (length tok) 1) (find (char tok 0) "fiub")
                     (or (digit-char-p (char tok 1)) (eql 0 (search "ubyte" tok))))
            (push (if (char= (char tok 0) #\f) (parse-integer tok :start 1) 0) out))
          (when (= end (length s)) (return (nreverse out)))
          (setq at (+ end 1))))))

  (defun amd-moves-float-p (name)
    "does NAME move bits, on which a float's modifiers are valid all the same? \"Floating-point modifiers are valid for this
     instruction if S0.u is a 32-bit floating point value\" ([RDNA1ISA] 12.7, 12.8; gfx7's guide is silent, LLVM does so)"
    (and (member (string-downcase (string name)) '("v_mov_b32" "v_cndmask_b32") :test #'string=) t))

  (defun amd-src-fwidth (name i)
    "the width of the float that instruction NAME reads as its source I, ABS and NEG applying to it; 0 for bits or an
     integer: a conversion's source is its last type; an exponent, a class mask, a segment and V_CVT_PK_U8_F32's byte and
     dword are integers; V_FMA_MIX's sources, V_DOT2_F32_F16's addend, and the coordinate and addend of a binary16
     interpolation are binary32"
    (let ((s (string-downcase (string name))))
      (cond ((amd-moves-float-p name) (if (= i 2) 0 32))
            ((or (and (= i 1) (or (search "ldexp" s) (search "_class_" s) (search "trig_preop" s)))
                 (and (> i 0) (or (search "cvt_pk_u8_" s) (search "cvt_pkaccum_" s))))
             0)
            ((or (search "v_fma_mix" s) (and (= i 1) (search "v_interp_p" s))
                 (and (= i 2) (or (search "v_dot2_f32_f16" s) (search "v_interp_p2_f16" s))))
             32)
            (t (or (car (last (amd-op-types name))) 0)))))

  (defun amd-dst-fwidth (name)
    "the width of the float that instruction NAME writes, OMOD and CLAMP applying to it; 0 for bits, an integer or two
     packed halves: a conversion's result is its first type"
    (cond ((amd-moves-float-p name) 32) ((search "_pk" (string-downcase (string name))) 0) (t (or (first (amd-op-types name)) 0))))

  (defun amd-dst16-p (name)
    "is the result of vector instruction NAME one of 16 bits, the lower half of its register? RDNA keeps the upper half
     then: \"hi 16 bits are preserved\", the RDNA 1 and 2 guides say of V_MAD_U16, V_MAD_I16, V_FMA_F16, V_DIV_FIXUP_F16 and
     V_INTERP_P2_F16; of the others they write the lower half (D.f16, D.u16) alone. LLVM says it of all
     (GCNSubtarget::zeroesHigh16BitsOfDest), and an RDNA 2 card did it for 55 opcodes. gfx7 and gfx9 write 0 there, by LLVM"
    (let* ((s (string-downcase (string name)))
           (types (remove-if-not (lambda (x) (search x s)) '("_f16" "_i16" "_u16" "_b16")))
           (first16 (loop for x in types minimize (search x s)))
           (first (loop for x in '("_f32" "_i32" "_u32" "_b32" "_f64" "_i64" "_u64" "_b64" "_u8" "_i8") when (search x s) minimize (search x s))))
      (and types (or (null first) (< first16 first))
           (not (eql 0 (search "v_cmp" s)))
           ;; two halves, the upper one, or a sum and a coordinate of 32 bits
           (notany (lambda (x) (search x s)) '("_pk" "v_pack_" "v_fma_mixhi" "v_sad_" "v_interp_p1")))))

  (defun amd-dst-mods (name gfx7 clamped)
    "(what keeps-high refused) of vector opcode NAME's result, nil for a scalar's or a compare's: :f16, :f32 and :f64, which
     OMOD and CLAMP act on, or :int; does it keep the upper half of its register; and the modifiers it is refused with, 1
     CLAMP and 2 OMOD. \"Output modifiers apply only to floating point results and are ignored for integer or bit results\"
     ([RDNA1ISA] 6.2.2); two packed binary16s are neither, and refused with it. CLAMP on an integer needs CLAMPED, a body
     that saturates (src/isa/rdna/sem.lisp), but where it does nothing: on a conversion to one, an exception aside (12.8;
     gfx7's guide does not say), and on V_MUL_LO_U16, by a card"
    (let ((s (string-downcase (string name))))
      (when (and (eql 0 (search "v_" s)) (not (eql 0 (search "v_cmp" s))))
        (let ((what (case (amd-dst-fwidth name) (32 :f32) (16 :f16) (64 :f64) (t :int)))
              (idle (member s '("v_mul_lo_u16" "v_cvt_i32_f32" "v_cvt_u32_f32" "v_cvt_rpi_i32_f32" "v_cvt_flr_i32_f32" "v_cvt_i32_f64"
                                "v_cvt_u32_f64" "v_cvt_i16_f16" "v_cvt_u16_f16")
                            :test #'string=)))
          (list what (and (= gfx7 0) (amd-dst16-p name) t)
                (logior (if (or (not (eq what :int)) clamped idle) 0 1)
                        (if (and (eq what :int) (or (search "_pk" s) (search "v_pack_" s)) (search "_f16" s) (not (search "norm" s))) 2 0)))))))

  (defun amd-src64-p (name i)
    "is source I (0 to 2) of the 64-bit opcode NAME 64 bits wide? A count, a bit's place, a class mask and what a
     conversion to binary64 or a product of 32-bit integers reads are 32"
    (let ((s (string-downcase (string name))))
      (flet ((starts (&rest names) (some (lambda (n) (eql 0 (search n s))) names)))
        (not (or (starts "s_bfm_b64" "s_bitreplicate_b64")
                 (and (< i 2) (starts "v_mad_u64_u32" "v_mad_i64_i32"))
                 (case i
                   (0 (starts "s_bitset" "v_cvt_f64_" "v_lshlrev_b64" "v_lshrrev_b64" "v_ashrrev_i64"))
                   (1 (or (starts "s_lshl_b64" "s_lshr_b64" "s_ashr_i64" "s_bfe_" "s_bitcmp"
                                  "v_lshl_b64" "v_lshr_b64" "v_ashr_i64" "v_ldexp_f64" "v_trig_preop_f64" "v_qsad" "v_mqsad")
                          (search "_class_f64" s)))))))))

  (defun amd-src-kind (name width i gfx7)
    "the KIND of source I of opcode NAME, whose operation is WIDTH bits wide. GFX7: 1 for GCN's gfx7, whose inline floats
     are single or double alone ([AMDCI] Table 6.1)"
    (let ((float (amd-src-fwidth name i)))
      (cond ((and (>= width 64) (amd-src64-p name i))
             (cond ((= float 64) 1) ((search "_i64" (string-downcase (string name))) 2) (t 0)))
            ;; AMD's files give a class mask and an exponent of 16 bits a binary16's constants too, though not its sign
            ((and (= gfx7 0) (or (= float 16)
                                 (and (= i 1) (member (string-downcase (string name))
                                                      '("v_ldexp_f16" "v_cmp_class_f16" "v_cmpx_class_f16")
                                                      :test #'string=))))
             +amd-src-16+)
            (t +amd-src-32+))))

  (defun amd-src-kinds (name width gfx7)
    "(kind float) of each source of opcode NAME: what it reads its operand as, and AMD-SRC-FWIDTH"
    (loop for i below 3 collect (list (amd-src-kind name width i gfx7) (amd-src-fwidth name i))))

  ;; Packed u32 non-ALU & VALU metadata derived at build time from GCN/RDNA declarative semantics bodies.
  (defconstant +aop-smem-load+ 1)       ; [15:8] dwords (1..16)
  (defconstant +aop-endpgm+ 2)
  (defconstant +aop-barrier+ 3)
  (defconstant +aop-branch+ 4)
  (defconstant +aop-cbranch-scc+ 5)     ; [8] want (0: scc=0, 1: scc/=0)
  (defconstant +aop-cbranch-lane+ 6)    ; [8] inv (1: =0), [9] exec (0: vcc, 1: exec)
  (defconstant +aop-getpc+ 7)
  (defconstant +aop-setpc+ 8)
  (defconstant +aop-swappc+ 9)
  (defconstant +aop-wqm64+ 10)
  (defconstant +aop-interp+ 11)         ; [9:8] 0 p1, 1 p2, 2 mov
  (defconstant +aop-buf+ 12)            ; [8] store, [9] raw, [10] supported, [15:12] ncomp
  (defconstant +aop-img-resinfo+ 13)
  (defconstant +aop-img-sto+ 14)        ; [8] store, [9] supported
  (defconstant +aop-img-sample+ 15)     ; [8] shadow, [9] supported, [11:10] lod (0 impl, 1 bias, 2 expl, 3 lz)
  (defconstant +aop-ds+ 16)             ; [8] write, [9] two-addr, [12:10] dw, [22:13] unit
  (defconstant +aop-compare+ 17)        ; VOPC / VOP3 compare
  (defconstant +aop-valu-sdst+ 18)      ; [8] 1: VOP2 writes VCC, 0: VOP1/VOP3A writes vdst SGPR

  (defun amd-classify-op (fmt name width body vopc-names)
    "derive packed u32 descriptor for opcode NAME in format FMT from its declarative semantics BODY, or 0"
    (labels ((op-name (form)
               (and (consp form) (symbolp (car form))
                    (let ((n (symbol-name (car form))))
                      (if (eql (search "RDNA-" n) 0) (concatenate 'string "GCN-" (subseq n 5)) n))))
             (head (form want)
               (cond ((atom form) nil)
                     ((equal (op-name form) want) form)
                     (t (or (head (car form) want) (head (cdr form) want)))))
             (has-lit (form lit)
               (cond ((eql form lit) t)
                     ((atom form) nil)
                     (t (or (has-lit (car form) lit) (has-lit (cdr form) lit))))))
      (let* ((mem-ld (head body "GCN-MEM-LOAD")) (mem-st (head body "GCN-MEM-STORE"))
             (img (head body "GCN-IMG-OP")) (ds-ld (head body "GCN-DS-LOAD")) (ds-st (head body "GCN-DS-STORE"))
             (interp (head body "GCN-INTERP")) (wlane (head body "GCN-WAVE-LANE"))
             (endp (head body "GCN-ENDPGM")) (wait (head body "GCN-WAIT"))
             (setpc (head body "GCN-SET-PC")) (getpc (head body "GCN-PC")) (sys (head body "GCN-SYS")))
        (cond
          ((and mem-ld (member (second mem-ld) '(:smem :smem-buf)))
           (logior +aop-smem-load+ (ash (fifth mem-ld) 8)))
          ((and (string= fmt "sopp") endp) +aop-endpgm+)
          ((and (string= fmt "sopp") wait (eq (second wait) :barrier)) +aop-barrier+)
          ((and (string= fmt "sopp") setpc)
           (let ((s (first body)))
             (cond ((equal (op-name s) "GCN-SET-PC") +aop-branch+)
                   ((and (equal (op-name s) "WHEN") (consp (second s)))
                    (let* ((c (second s)) (eqp (eq (first c) '=)) (arg (op-name (second c))))
                      (cond ((equal arg "GCN-SCC") (logior +aop-cbranch-scc+ (if eqp 0 (ash 1 8))))
                            ((equal arg "GCN-VCC") (logior +aop-cbranch-lane+ (if eqp (ash 1 8) 0)))
                            ((equal arg "GCN-EXEC") (logior +aop-cbranch-lane+ (ash 1 9) (if eqp (ash 1 8) 0)))
                            (t 0))))
                   (t 0))))
          ((and (string= fmt "sop1") (not sys) getpc setpc) +aop-swappc+)
          ((and (string= fmt "sop1") (not sys) getpc) +aop-getpc+)
          ((and (string= fmt "sop1") (not sys) setpc) +aop-setpc+)
          ((and (string= fmt "sop1") (= width 64) (has-lit body #x1111111111111111)) +aop-wqm64+)
          ((and (string= fmt "vintrp") interp)
           (let ((m (position (second interp) '(:p1-f32 :p2-f32 :mov-f32))))
             (if m (logior +aop-interp+ (ash m 8)) 0)))
          ((and (member fmt '("mubuf" "mtbuf") :test #'string=) (or mem-ld mem-st))
           (let* ((st (if mem-st 1 0)) (f (or mem-st mem-ld)) (raw (if (eq (third f) :raw) 1 0))
                  (bits (fourth f)) (ncomp (fifth f)) (ext (if (= st 0) (sixth f) :none))
                  (d16 (if (= st 0) (seventh f) (sixth f)))
                  (ok (if (and (null d16) (or (null ext) (eq ext :none)) (= bits (* 32 ncomp))) 1 0)))
             (logior +aop-buf+ (ash st 8) (ash raw 9) (ash ok 10) (ash ncomp 12))))
          ((and (string= fmt "mimg") img)
           (let ((k (second img)) (m (third img)))
             (when (and (consp m) (eq (car m) 'quote)) (setq m (second m)))
             (case k
               (:get-resinfo +aop-img-resinfo+)
               ((:load :store)
                (logior +aop-img-sto+ (if (eq k :store) (ash 1 8) 0)
                        (if (member m '((:none) (:mip)) :test #'equal) (ash 1 9) 0)))
               (:sample
                (let ((sh (if (member :c m) 1 0))
                      (ok (if (every (lambda (x) (member x '(:none :c :cl :b :l :lz))) m) 1 0))
                      (lm (cond ((member :b m) 1) ((member :l m) 2) ((member :lz m) 3) (t 0))))
                  (logior +aop-img-sample+ (ash sh 8) (ash ok 9) (ash lm 10))))
               (otherwise 0))))
          ((and (string= fmt "ds") (or ds-ld ds-st))
           (let* ((wr (if ds-st 1 0)) (f (or ds-st ds-ld)) (k (second f)) (bits (third f)) (ncomp (fourth f))
                  (ext (if (= wr 0) (fifth f) :none)) (d16 (if (= wr 0) (sixth f) (fifth f)))
                  (stride (if (= wr 0) (seventh f) (sixth f))))
             (if (and (null d16) (or (null ext) (eq ext :none)) (member k '(:b32 :b64 :b96 :b128 :2addr)))
                 (let* ((two (if (eq k :2addr) 1 0)) (dw (if (= two 1) (floor bits 32) ncomp))
                        (unit (if (= two 1) (* (floor bits 8) stride) 4)))
                   (logior +aop-ds+ (ash wr 8) (ash two 9) (ash dw 10) (ash unit 13)))
                 0)))
          ((and (member fmt '("vopc" "vop3a" "vop3b") :test #'string=)
                (or (string= fmt "vopc") (member name vopc-names :test #'string=)))
           +aop-compare+)
          ((and (member fmt '("vop1" "vop3a") :test #'string=) wlane
                (member (second wlane) '(:readfirstlane :readlane)))
           +aop-valu-sdst+)
          ((and (string= fmt "vop2") (head body "GCN-SET-VCC")) (logior +aop-valu-sdst+ (ash 1 8)))
          (t 0))))))

(defun amd-src-const-p (code)
  "1 when a source operand's CODE names a constant or the literal, else 0"
  (declare (type u32 code))
  (b2i (or (and (>= code 128) (<= code 208)) (and (>= code 240) (<= code 248)) (= code 255))))

(defun amd-src-const (code lit kind)
  "the value of the constant that CODE names (AMD-SRC-CONST-P), LIT the literal's dword, as an operand of KIND reads it"
  (declare (type u32 code lit) (type u8 kind))
  (cond ((<= code 192) (- code 128))
        ((<= code 208) (if (< kind +amd-src-32+) (wrap 64 (- 192 code)) (wrap 32 (- 192 code))))
        ((= code 255) (case kind (1 (ash lit 32)) (2 (wrap 64 (sext 32 lit))) (t lit)))
        ;; 0.5, 1, 2 and 4, each followed by its negative, and 1/(2*pi)
        ((< kind +amd-src-32+)
         (case code
           (240 #x3FE0000000000000) (241 #xBFE0000000000000) (242 #x3FF0000000000000) (243 #xBFF0000000000000)
           (244 #x4000000000000000) (245 #xC000000000000000) (246 #x4010000000000000) (247 #xC010000000000000)
           (t #x3FC45F306DC9C882)))
        ((= kind +amd-src-16+)
         (case code (240 #x3800) (241 #xB800) (242 #x3C00) (243 #xBC00) (244 #x4000) (245 #xC000) (246 #x4400) (247 #xC400)
           (t #x3118)))
        (t (case code (240 #x3F000000) (241 #xBF000000) (242 #x3F800000) (243 #xBF800000) (244 #x40000000) (245 #xC0000000)
             (246 #x40800000) (247 #xC0800000) (t #x3E22F983)))))

(defun amd-src-known-p (code gfx7)
  "1 when a source operand's CODE names a register, a flag or a constant, else 0. GFX7: 1 for GCN's gfx7"
  (declare (type u32 code) (type u8 gfx7))
  (b2i (or (< code 128) (>= code 256) (and (>= code 251) (<= code 253))
           (and (= (amd-src-const-p code) 1) (or (= gfx7 0) (/= code 248))))))

(defun amd-src-name (code gfx7)
  "the name of a source operand's CODE that AMD-SRC-KNOWN-P has no value for"
  (declare (type u32 code) (type u8 gfx7))
  (if (= code 254)
      "LDS_DIRECT"
      (if (= gfx7 1)
          "reserved"
          (case code
            (233 "DPP8") (234 "DPP8FI") (235 "SHARED_BASE") (236 "SHARED_LIMIT") (237 "PRIVATE_BASE") (238 "PRIVATE_LIMIT")
            (239 "POPS_EXITING_WAVE_ID") (249 "SDWA") (250 "DPP16") (t "reserved")))))
