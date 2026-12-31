;;;; cmd.lisp - the PSP Graphics Engine (GE) command set declared via DEFINSN.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each GE command is one 32-bit little-endian word:
;;;;   bits 31..24  8-bit command opcode (from [PSPSDK] src/gu/guInternal.h enum GECommand,
;;;;                generated into gen/opcodes.lisp by tools/isagen/ge.lisp)
;;;;   bits 23..0   24-bit command operand (bitfields or IEEE-754 top-24-bit float24,
;;;;                from [PSPSDK] src/gu/pspgu.h and src/gu/sceGu*.c)
;;;;
;;;; DEFGE wraps DEFINSN so every opcode byte comes directly from gen/opcodes.lisp and
;;;; every field layout is declared once:
;;;;
;;;;   (defge alpha-test +ge-cmd-alpha-test+ ((func 0 3) (ref 8 8) (mask 16 8))
;;;;     "DBh ALPHA_TEST: alpha comparison function, reference value, and mask")
;;;;
;;;; Executing any declared command stores its full 32-bit word into (GE-CMDS cpu) at
;;;; its opcode index, increments (GE-COMMANDS cpu), and runs any command-specific body.
;;;; GE-DECODE and GE-EXECUTE are generated decision trees (DEFINE-DECODER / DEFINE-EXECUTOR).
;;;; GE-FIELD, GE-GET, and GE-WORD derive bit positions directly from the DEFINSN table
;;;; via CORE:INSN-FIELD-BYTE and CORE:FIND-INSN.
;;;;
;;;; Unassigned opcodes (03h, 0Dh, 11h, 29h, 34h-35h, 39h, 4Eh-4Fh, 52h, 59h-5Ah,
;;;; B6h-B7h, D1h, EDh, EFh-FFh) are not declared as architectural instructions:
;;;; GE-DECODE returns -1 and GE-EXECUTE dispatches to GE-UNKNOWN, which still stores
;;;; the raw word in (GE-CMDS cpu) (matching [PSPAUTOTESTS] tests/gpu/ge/get.cpp where
;;;; undocumented context slots F0h-F6h and F8h-F9h retain written values) and counts it.

(in-package :isa.ge)

(defisa ge :width 32 :endian :little :state ge :insn-bytes 4
  :doc "PSP Graphics Engine (GE) 32-bit display-list commands ([PSPSDK] guInternal.h, pspgu.h, pspge.h)")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ge-eval-opcode (form)
    "Resolve OPCODE-FORM (an integer or defconstant name from gen/opcodes.lisp) to its 8-bit integer."
    (let ((v (cond ((integerp form) form)
                   ((and (symbolp form) (boundp form)) (symbol-value form))
                   (t (error "DEFGE: opcode ~S is not a known constant" form)))))
      (unless (and (integerp v) (<= 0 v #xFF))
        (error "DEFGE: opcode ~S resolved to ~S, outside 0..255" form v))
      v))

  (defun ge-opcode-of (name)
    "Return the 8-bit opcode of declared GE command NAME."
    (ash (insn-match (find-insn 'ge name)) -24)))

(defmacro defge (name opcode fields doc &body body)
  "Declare GE command NAME at 8-bit OPCODE with 24-bit FIELDS ((fname lsb width) ...)."
  (let* ((op (ge-eval-opcode opcode))
         (enc (format nil "~8,'0B ~A" op (fields-encoding 24 fields))))
    `(definsn ge ,name ,enc
       (:doc ,doc)
       (setf (aref (ge-cmds cpu) ,op) insn
             (ge-jump-pending cpu) 0
             (ge-commands cpu) (wrap 64 (+ (ge-commands cpu) 1)))
       ,@body)))

(defmacro ge-cmd (g name)
  "The raw 32-bit word stored in G's command register for GE command NAME."
  `(aref (ge-cmds ,g) ,(ge-opcode-of name)))

(defmacro ge-field (name field word)
  "Extract FIELD from 32-bit GE command WORD using NAME's DEFINSN bit layout."
  `(ldb ,(insn-field-byte 'ge name field) ,word))

(defmacro ge-get (g name field)
  "Extract FIELD from G's stored command register for GE command NAME."
  `(ge-field ,name ,field (ge-cmd ,g ,name)))

(defmacro ge-word (name &rest kvs)
  "Build a 32-bit GE command word for NAME at run time from (:field form ...) pairs using its DEFINSN layout."
  (let* ((i (find-insn 'ge name))
         (word (insn-match i))
         (parts nil))
    (loop for (k v) on kvs by #'cddr
          do (let ((f (find (symbol-name k) (insn-fields i)
                            :key (lambda (x) (symbol-name (first x))) :test #'string=)))
               (unless f (error "GE-WORD: command ~S has no field ~S" name k))
               (push `(ash (ldb (byte ,(third f) 0) ,v) ,(second f)) parts)))
    (if parts
        `(logior ,word ,@(nreverse parts))
        word)))

;;; ---- Control, addresses, and draw triggers (00h - 16h) ----------------------------------

(defge nop +ge-cmd-nop+ ()
  "00h NOP: no operation ([PSPSDK] guInternal.h)")

(defge vaddr +ge-cmd-vaddr+ ((addr 0 24))
  "01h VADDR: vertex buffer address low 24 bits; resolves with BASE and OFFSET_ADDR ([PSPSDK] sceGuDrawArray.c)"
  (setf (ge-vaddr cpu) (ge-resolve-addr cpu addr)))

(defge iaddr +ge-cmd-iaddr+ ((addr 0 24))
  "02h IADDR: index buffer address low 24 bits; resolves with BASE and OFFSET_ADDR ([PSPSDK] sceGuDrawArray.c)"
  (setf (ge-iaddr cpu) (ge-resolve-addr cpu addr)))

(defge prim +ge-cmd-prim+ ((count 0 16) (prim 16 3))
  "04h PRIM: draw COUNT vertices of primitive type PRIM (0..6: points..sprites, [PSPSDK] sceGuDrawArray.c)"
  (ge-on-prim cpu prim count))

(defge bezier +ge-cmd-bezier+ ((ucount 0 8) (vcount 8 8))
  "05h BEZIER: draw Bezier surface patch with UCOUNT x VCOUNT control points ([PSPSDK] sceGuDrawBezier.c)"
  (ge-on-bezier cpu ucount vcount))

(defge spline +ge-cmd-spline+ ((ucount 0 8) (vcount 8 8) (uedge 16 2) (vedge 18 2))
  "06h SPLINE: draw B-spline surface with UCOUNT x VCOUNT control points and edge modes ([PSPSDK] sceGuDrawSpline.c)"
  (ge-on-spline cpu ucount vcount uedge vedge))

(defge bounding-box +ge-cmd-bounding-box+ ((count 0 16))
  "07h BOUNDING_BOX: test COUNT vertices against view frustum for subsequent BJUMP ([PSPSDK] sceGuBeginObject.c)"
  (ge-on-bbox cpu count))

(defge jump +ge-cmd-jump+ ((addr 0 24))
  "08h JUMP: unconditional display-list jump to resolved 4-byte-aligned address ([PSPSDK] guInternal.h)"
  (ge-on-jump cpu addr))

(defge bjump +ge-cmd-bjump+ ((addr 0 24))
  "09h BJUMP: conditional display-list jump taken when last BOUNDING_BOX was outside ([PSPSDK] sceGuEndObject.c)"
  (ge-on-bjump cpu addr))

(defge call +ge-cmd-call+ ((addr 0 24))
  "0Ah CALL: push return PC and OFFSET_ADDR and call display list at resolved address ([PSPSDK] sceGuCallList.c)"
  (ge-on-call cpu addr))

(defge ret +ge-cmd-ret+ ()
  "0Bh RET: return from display-list CALL ([PSPSDK] sceGuFinishId.c)"
  (ge-on-ret cpu))

(defge end +ge-cmd-end+ ((arg 0 16))
  "0Ch END: end display-list execution; low 16 bits also carry SIGNAL call/jump address low half ([PSPSDK] sceGuCallList.c)"
  (ge-on-end cpu arg))

(defge signal +ge-cmd-signal+ ((arg 0 16) (behavior 16 8))
  "0Eh SIGNAL: raise signal interrupt or signal-based call/jump with 8-bit BEHAVIOR and 16-bit ARG ([PSPSDK] sceGuSignal.c)"
  (ge-on-signal cpu behavior arg))

(defge finish +ge-cmd-finish+ ((arg 0 16))
  "0Fh FINISH: signal drawing completion with 16-bit callback argument ([PSPSDK] sceGuFinishId.c)"
  (ge-on-finish cpu arg))

(defge base +ge-cmd-base+ ((base 16 8))
  "10h BASE: upper 8 bits (bits 31..24) for subsequent 24-bit addresses ([PSPSDK] sceGuDrawArray.c)"
  (setf (ge-base cpu) (wrap 32 (ash base 24))))

(defge vertex-type +ge-cmd-vertex-type+
    ((tex 0 2) (color 2 3) (normal 5 2) (pos 7 2) (weight 9 2) (index 11 2)
     (weights 14 3) (morphs 18 3) (through 23 1))
  "12h VERTEX_TYPE: vertex format and transform-through mode ([PSPSDK] pspgu.h GU_*_SHIFT)")

(defge offset-addr +ge-cmd-offset-addr+ ((offset 0 24))
  "13h OFFSET_ADDR: address offset shifted left by 8 bits ([PSPSDK] guInternal.h, [PSPAUTOTESTS] get.cpp)"
  (setf (ge-offset-addr cpu) (wrap 32 (ash offset 8))))

(defge origin +ge-cmd-origin+ ()
  "14h ORIGIN: set OFFSET_ADDR to current display-list PC ([PSPSDK] guInternal.h, [PSPAUTOTESTS] alignment.cpp)"
  (ge-on-origin cpu))

(defge region1 +ge-cmd-region1+ ((x 0 10) (y 10 10))
  "15h REGION1: drawing region top-left (X, Y) ([PSPSDK] sceGuEnable.c)")

(defge region2 +ge-cmd-region2+ ((x 0 10) (y 10 10))
  "16h REGION2: drawing region bottom-right (X, Y) inclusive ([PSPSDK] sceGuEnable.c)")

;;; ---- Pipeline enable flags (17h - 28h) --------------------------------------------------

(defge lighting-enable +ge-cmd-lighting-enable+ ((enable 0 1))
  "17h LIGHTING_ENABLE: enable hardware vertex lighting ([PSPSDK] sceGuEnable.c)")
(defge light-enable0 +ge-cmd-light-enable0+ ((enable 0 1))
  "18h LIGHT_ENABLE0: enable light 0 ([PSPSDK] sceGuEnable.c)")
(defge light-enable1 +ge-cmd-light-enable1+ ((enable 0 1))
  "19h LIGHT_ENABLE1: enable light 1 ([PSPSDK] sceGuEnable.c)")
(defge light-enable2 +ge-cmd-light-enable2+ ((enable 0 1))
  "1Ah LIGHT_ENABLE2: enable light 2 ([PSPSDK] sceGuEnable.c)")
(defge light-enable3 +ge-cmd-light-enable3+ ((enable 0 1))
  "1Bh LIGHT_ENABLE3: enable light 3 ([PSPSDK] sceGuEnable.c)")
(defge depth-clip-enable +ge-cmd-depth-clip-enable+ ((enable 0 1))
  "1Ch DEPTH_CLIP_ENABLE: enable near/far depth clipping ([PSPSDK] sceGuEnable.c)")
(defge cull-face-enable +ge-cmd-cull-face-enable+ ((enable 0 1))
  "1Dh CULL_FACE_ENABLE: enable back-face culling ([PSPSDK] sceGuEnable.c)")
(defge texture-enable +ge-cmd-texture-enable+ ((enable 0 1))
  "1Eh TEXTURE_ENABLE: enable 2D texture mapping ([PSPSDK] sceGuEnable.c)")
(defge fog-enable +ge-cmd-fog-enable+ ((enable 0 1))
  "1Fh FOG_ENABLE: enable depth fog ([PSPSDK] sceGuEnable.c)")
(defge dither-enable +ge-cmd-dither-enable+ ((enable 0 1))
  "20h DITHER_ENABLE: enable 4x4 ordered dithering ([PSPSDK] sceGuEnable.c)")
(defge alpha-blend-enable +ge-cmd-alpha-blend-enable+ ((enable 0 1))
  "21h ALPHA_BLEND_ENABLE: enable framebuffer color blending ([PSPSDK] sceGuEnable.c)")
(defge alpha-test-enable +ge-cmd-alpha-test-enable+ ((enable 0 1))
  "22h ALPHA_TEST_ENABLE: enable alpha test ([PSPSDK] sceGuEnable.c)")
(defge z-test-enable +ge-cmd-z-test-enable+ ((enable 0 1))
  "23h Z_TEST_ENABLE: enable depth test ([PSPSDK] sceGuEnable.c)")
(defge stencil-test-enable +ge-cmd-stencil-test-enable+ ((enable 0 1))
  "24h STENCIL_TEST_ENABLE: enable stencil test ([PSPSDK] sceGuEnable.c)")
(defge anti-alias-enable +ge-cmd-anti-alias-enable+ ((enable 0 1))
  "25h ANTI_ALIAS_ENABLE: enable line/edge anti-aliasing ([PSPSDK] sceGuEnable.c)")
(defge patch-cull-enable +ge-cmd-patch-cull-enable+ ((enable 0 1))
  "26h PATCH_CULL_ENABLE: enable patch back-face culling ([PSPSDK] sceGuEnable.c)")
(defge color-test-enable +ge-cmd-color-test-enable+ ((enable 0 1))
  "27h COLOR_TEST_ENABLE: enable RGB color test ([PSPSDK] sceGuEnable.c)")
(defge logic-op-enable +ge-cmd-logic-op-enable+ ((enable 0 1))
  "28h LOGIC_OP_ENABLE: enable color logical operation ([PSPSDK] sceGuEnable.c)")

;;; ---- Skinning, morphing, patches, and transform matrices (2Ah - 41h) --------------------

(defge bone-matrix-number +ge-cmd-bone-matrix-number+ ((index 0 7))
  "2Ah BONE_MATRIX_NUMBER: bone matrix write index (0..95, [PSPSDK] sceGuBoneMatrix.c)"
  (setf (ge-bone-idx cpu) index))

(defge bone-matrix-data +ge-cmd-bone-matrix-data+ ((data 0 24))
  "2Bh BONE_MATRIX_DATA: float24 bone matrix element; stops at 96 ([PSPSDK] sceGuBoneMatrix.c, [PSPAUTOTESTS] get.expected)"
  (let ((idx (ge-bone-idx cpu)))
    (when (< idx +ge-bone-floats+)
      (setf (aref (ge-bone-mtx cpu) idx) data
            (ge-bone-idx cpu) (+ idx 1)))))

(defge morph-weight0 +ge-cmd-morph-weight0+ ((weight 0 24))
  "2Ch MORPH_WEIGHT0: float24 morph target 0 weight ([PSPSDK] sceGuMorphWeight.c)")
(defge morph-weight1 +ge-cmd-morph-weight1+ ((weight 0 24))
  "2Dh MORPH_WEIGHT1: float24 morph target 1 weight ([PSPSDK] sceGuMorphWeight.c)")
(defge morph-weight2 +ge-cmd-morph-weight2+ ((weight 0 24))
  "2Eh MORPH_WEIGHT2: float24 morph target 2 weight ([PSPSDK] sceGuMorphWeight.c)")
(defge morph-weight3 +ge-cmd-morph-weight3+ ((weight 0 24))
  "2Fh MORPH_WEIGHT3: float24 morph target 3 weight ([PSPSDK] sceGuMorphWeight.c)")
(defge morph-weight4 +ge-cmd-morph-weight4+ ((weight 0 24))
  "30h MORPH_WEIGHT4: float24 morph target 4 weight ([PSPSDK] sceGuMorphWeight.c)")
(defge morph-weight5 +ge-cmd-morph-weight5+ ((weight 0 24))
  "31h MORPH_WEIGHT5: float24 morph target 5 weight ([PSPSDK] sceGuMorphWeight.c)")
(defge morph-weight6 +ge-cmd-morph-weight6+ ((weight 0 24))
  "32h MORPH_WEIGHT6: float24 morph target 6 weight ([PSPSDK] sceGuMorphWeight.c)")
(defge morph-weight7 +ge-cmd-morph-weight7+ ((weight 0 24))
  "33h MORPH_WEIGHT7: float24 morph target 7 weight ([PSPSDK] sceGuMorphWeight.c)")

(defge patch-division +ge-cmd-patch-division+ ((u 0 8) (v 8 8))
  "36h PATCH_DIVISION: Bezier/spline tessellation divisions U and V ([PSPSDK] sceGuPatchDivide.c)")
(defge patch-primitive +ge-cmd-patch-primitive+ ((prim 0 2))
  "37h PATCH_PRIMITIVE: patch output primitive (0 triangles, 1 lines, 2 points, [PSPSDK] sceGuPatchPrim.c)")
(defge patch-facing +ge-cmd-patch-facing+ ((facing 0 1))
  "38h PATCH_FACING: patch front-face winding (0 CW, 1 CCW, [PSPSDK] sceGuPatchFrontFace.c)")

(defge world-matrix-number +ge-cmd-world-matrix-number+ ((index 0 4))
  "3Ah WORLD_MATRIX_NUMBER: world matrix write index (0..11, [PSPSDK] sceGuSetMatrix.c)"
  (setf (ge-world-idx cpu) index))

(defge world-matrix-data +ge-cmd-world-matrix-data+ ((data 0 24))
  "3Bh WORLD_MATRIX_DATA: float24 world 3x4 matrix element; stops at 12 ([PSPSDK] sceGuSetMatrix.c, [PSPAUTOTESTS] get.expected)"
  (let ((idx (ge-world-idx cpu)))
    (when (< idx +ge-world-floats+)
      (setf (aref (ge-world-mtx cpu) idx) data
            (ge-world-idx cpu) (+ idx 1)))))

(defge view-matrix-number +ge-cmd-view-matrix-number+ ((index 0 4))
  "3Ch VIEW_MATRIX_NUMBER: view matrix write index (0..11, [PSPSDK] sceGuSetMatrix.c)"
  (setf (ge-view-idx cpu) index))

(defge view-matrix-data +ge-cmd-view-matrix-data+ ((data 0 24))
  "3Dh VIEW_MATRIX_DATA: float24 view 3x4 matrix element; stops at 12 ([PSPSDK] sceGuSetMatrix.c, [PSPAUTOTESTS] get.expected)"
  (let ((idx (ge-view-idx cpu)))
    (when (< idx +ge-view-floats+)
      (setf (aref (ge-view-mtx cpu) idx) data
            (ge-view-idx cpu) (+ idx 1)))))

(defge proj-matrix-number +ge-cmd-proj-matrix-number+ ((index 0 4))
  "3Eh PROJ_MATRIX_NUMBER: projection matrix write index (0..15, [PSPSDK] sceGuSetMatrix.c)"
  (setf (ge-proj-idx cpu) index))

(defge proj-matrix-data +ge-cmd-proj-matrix-data+ ((data 0 24))
  "3Fh PROJ_MATRIX_DATA: float24 projection 4x4 matrix element; wraps mod 16 ([PSPSDK] sceGuSetMatrix.c, [PSPAUTOTESTS] get.expected)"
  (let ((idx (logand (ge-proj-idx cpu) 15)))
    (setf (aref (ge-proj-mtx cpu) idx) data
          (ge-proj-idx cpu) (logand (+ idx 1) 15))))

(defge tgen-matrix-number +ge-cmd-tgen-matrix-number+ ((index 0 4))
  "40h TGEN_MATRIX_NUMBER: texture matrix write index (0..11, [PSPSDK] sceGuSetMatrix.c)"
  (setf (ge-tgen-idx cpu) index))

(defge tgen-matrix-data +ge-cmd-tgen-matrix-data+ ((data 0 24))
  "41h TGEN_MATRIX_DATA: float24 texture 3x4 matrix element; stops at 12 ([PSPSDK] sceGuSetMatrix.c, [PSPAUTOTESTS] get.expected)"
  (let ((idx (ge-tgen-idx cpu)))
    (when (< idx +ge-tgen-floats+)
      (setf (aref (ge-tgen-mtx cpu) idx) data
            (ge-tgen-idx cpu) (+ idx 1)))))

;;; ---- Viewport, texture coordinate transform, and screen offset (42h - 4Dh) --------------

(defge viewport-x-scale +ge-cmd-viewport-x-scale+ ((val 0 24))
  "42h VIEWPORT_X_SCALE: float24 viewport X scale ([PSPSDK] sceGuViewport.c)")
(defge viewport-y-scale +ge-cmd-viewport-y-scale+ ((val 0 24))
  "43h VIEWPORT_Y_SCALE: float24 viewport Y scale ([PSPSDK] sceGuViewport.c)")
(defge viewport-z-scale +ge-cmd-viewport-z-scale+ ((val 0 24))
  "44h VIEWPORT_Z_SCALE: float24 viewport Z scale ([PSPSDK] sceGuDepthRange.c)")
(defge viewport-x-center +ge-cmd-viewport-x-center+ ((val 0 24))
  "45h VIEWPORT_X_CENTER: float24 viewport X center ([PSPSDK] sceGuViewport.c)")
(defge viewport-y-center +ge-cmd-viewport-y-center+ ((val 0 24))
  "46h VIEWPORT_Y_CENTER: float24 viewport Y center ([PSPSDK] sceGuViewport.c)")
(defge viewport-z-center +ge-cmd-viewport-z-center+ ((val 0 24))
  "47h VIEWPORT_Z_CENTER: float24 viewport Z center ([PSPSDK] sceGuDepthRange.c)")

(defge tex-scale-u +ge-cmd-tex-scale-u+ ((val 0 24))
  "48h TEX_SCALE_U: float24 U texture coordinate scale ([PSPSDK] sceGuTexScale.c)")
(defge tex-scale-v +ge-cmd-tex-scale-v+ ((val 0 24))
  "49h TEX_SCALE_V: float24 V texture coordinate scale ([PSPSDK] sceGuTexScale.c)")
(defge tex-offset-u +ge-cmd-tex-offset-u+ ((val 0 24))
  "4Ah TEX_OFFSET_U: float24 U texture coordinate offset ([PSPSDK] sceGuTexOffset.c)")
(defge tex-offset-v +ge-cmd-tex-offset-v+ ((val 0 24))
  "4Bh TEX_OFFSET_V: float24 V texture coordinate offset ([PSPSDK] sceGuTexOffset.c)")

(defge offset-x +ge-cmd-offset-x+ ((offset 0 16))
  "4Ch OFFSET_X: virtual-coordinate screen X offset in 12.4 fixed point ([PSPSDK] sceGuOffset.c)")
(defge offset-y +ge-cmd-offset-y+ ((offset 0 16))
  "4Dh OFFSET_Y: virtual-coordinate screen Y offset in 12.4 fixed point ([PSPSDK] sceGuOffset.c)")

;;; ---- Shading, materials, and lighting (50h - 9Bh) ---------------------------------------

(defge shade-mode +ge-cmd-shade-mode+ ((mode 0 1))
  "50h SHADE_MODE: shading model (0 flat, 1 smooth/Gouraud, [PSPSDK] sceGuShadeModel.c)")
(defge normal-reverse +ge-cmd-normal-reverse+ ((enable 0 1))
  "51h NORMAL_REVERSE: reverse vertex normals when 1 ([PSPSDK] sceGuEnable.c)")

(defge material-color +ge-cmd-material-color+ ((ambient 0 1) (diffuse 1 1) (specular 2 1))
  "53h MATERIAL_COLOR: material components driven by vertex color ([PSPSDK] sceGuColorMaterial.c)")
(defge material-emissive +ge-cmd-material-emissive+ ((r 0 8) (g 8 8) (b 16 8))
  "54h MATERIAL_EMISSIVE: material emissive RGB ([PSPSDK] sceGuModelColor.c)")
(defge ambient-color +ge-cmd-ambient-color+ ((r 0 8) (g 8 8) (b 16 8))
  "55h AMBIENT_COLOR: material ambient RGB ([PSPSDK] sceGuAmbientColor.c)")
(defge material-diffuse +ge-cmd-material-diffuse+ ((r 0 8) (g 8 8) (b 16 8))
  "56h MATERIAL_DIFFUSE: material diffuse RGB ([PSPSDK] sceGuMaterial.c)")
(defge material-specular +ge-cmd-material-specular+ ((r 0 8) (g 8 8) (b 16 8))
  "57h MATERIAL_SPECULAR: material specular RGB ([PSPSDK] sceGuMaterial.c)")
(defge ambient-alpha +ge-cmd-ambient-alpha+ ((alpha 0 8))
  "58h AMBIENT_ALPHA: material ambient alpha ([PSPSDK] sceGuAmbientColor.c)")

(defge material-specular-coef +ge-cmd-material-specular-coef+ ((power 0 24))
  "5Bh MATERIAL_SPECULAR_COEF: float24 material specular exponent ([PSPSDK] sceGuSpecular.c)")
(defge ambient-light-color +ge-cmd-ambient-light-color+ ((r 0 8) (g 8 8) (b 16 8))
  "5Ch AMBIENT_LIGHT_COLOR: global ambient light RGB ([PSPSDK] sceGuAmbient.c)")
(defge ambient-light-alpha +ge-cmd-ambient-light-alpha+ ((alpha 0 8))
  "5Dh AMBIENT_LIGHT_ALPHA: global ambient light alpha ([PSPSDK] sceGuAmbient.c)")
(defge light-mode +ge-cmd-light-mode+ ((mode 0 1))
  "5Eh LIGHT_MODE: 0 single color, 1 separate specular color ([PSPSDK] sceGuLightMode.c)")

(defge light-type0 +ge-cmd-light-type0+ ((comp 0 2) (kind 8 2))
  "5Fh LIGHT_TYPE0: light 0 components (0..2) and kind (0 dir, 1 point, 2 spot, [PSPSDK] sceGuLight.c)")
(defge light-type1 +ge-cmd-light-type1+ ((comp 0 2) (kind 8 2))
  "60h LIGHT_TYPE1: light 1 components and kind ([PSPSDK] sceGuLight.c)")
(defge light-type2 +ge-cmd-light-type2+ ((comp 0 2) (kind 8 2))
  "61h LIGHT_TYPE2: light 2 components and kind ([PSPSDK] sceGuLight.c)")
(defge light-type3 +ge-cmd-light-type3+ ((comp 0 2) (kind 8 2))
  "62h LIGHT_TYPE3: light 3 components and kind ([PSPSDK] sceGuLight.c)")

(defge light0-x +ge-cmd-light0-x+ ((val 0 24)) "63h LIGHT0_X: float24 light 0 position X ([PSPSDK] sceGuLight.c)")
(defge light0-y +ge-cmd-light0-y+ ((val 0 24)) "64h LIGHT0_Y: float24 light 0 position Y ([PSPSDK] sceGuLight.c)")
(defge light0-z +ge-cmd-light0-z+ ((val 0 24)) "65h LIGHT0_Z: float24 light 0 position Z ([PSPSDK] sceGuLight.c)")
(defge light1-x +ge-cmd-light1-x+ ((val 0 24)) "66h LIGHT1_X: float24 light 1 position X ([PSPSDK] sceGuLight.c)")
(defge light1-y +ge-cmd-light1-y+ ((val 0 24)) "67h LIGHT1_Y: float24 light 1 position Y ([PSPSDK] sceGuLight.c)")
(defge light1-z +ge-cmd-light1-z+ ((val 0 24)) "68h LIGHT1_Z: float24 light 1 position Z ([PSPSDK] sceGuLight.c)")
(defge light2-x +ge-cmd-light2-x+ ((val 0 24)) "69h LIGHT2_X: float24 light 2 position X ([PSPSDK] sceGuLight.c)")
(defge light2-y +ge-cmd-light2-y+ ((val 0 24)) "6Ah LIGHT2_Y: float24 light 2 position Y ([PSPSDK] sceGuLight.c)")
(defge light2-z +ge-cmd-light2-z+ ((val 0 24)) "6Bh LIGHT2_Z: float24 light 2 position Z ([PSPSDK] sceGuLight.c)")
(defge light3-x +ge-cmd-light3-x+ ((val 0 24)) "6Ch LIGHT3_X: float24 light 3 position X ([PSPSDK] sceGuLight.c)")
(defge light3-y +ge-cmd-light3-y+ ((val 0 24)) "6Dh LIGHT3_Y: float24 light 3 position Y ([PSPSDK] sceGuLight.c)")
(defge light3-z +ge-cmd-light3-z+ ((val 0 24)) "6Eh LIGHT3_Z: float24 light 3 position Z ([PSPSDK] sceGuLight.c)")

(defge light0-direction-x +ge-cmd-light0-direction-x+ ((val 0 24)) "6Fh LIGHT0_DIRECTION_X: float24 spotlight 0 dir X ([PSPSDK] sceGuLightSpot.c)")
(defge light0-direction-y +ge-cmd-light0-direction-y+ ((val 0 24)) "70h LIGHT0_DIRECTION_Y: float24 spotlight 0 dir Y ([PSPSDK] sceGuLightSpot.c)")
(defge light0-direction-z +ge-cmd-light0-direction-z+ ((val 0 24)) "71h LIGHT0_DIRECTION_Z: float24 spotlight 0 dir Z ([PSPSDK] sceGuLightSpot.c)")
(defge light1-direction-x +ge-cmd-light1-direction-x+ ((val 0 24)) "72h LIGHT1_DIRECTION_X: float24 spotlight 1 dir X ([PSPSDK] sceGuLightSpot.c)")
(defge light1-direction-y +ge-cmd-light1-direction-y+ ((val 0 24)) "73h LIGHT1_DIRECTION_Y: float24 spotlight 1 dir Y ([PSPSDK] sceGuLightSpot.c)")
(defge light1-direction-z +ge-cmd-light1-direction-z+ ((val 0 24)) "74h LIGHT1_DIRECTION_Z: float24 spotlight 1 dir Z ([PSPSDK] sceGuLightSpot.c)")
(defge light2-direction-x +ge-cmd-light2-direction-x+ ((val 0 24)) "75h LIGHT2_DIRECTION_X: float24 spotlight 2 dir X ([PSPSDK] sceGuLightSpot.c)")
(defge light2-direction-y +ge-cmd-light2-direction-y+ ((val 0 24)) "76h LIGHT2_DIRECTION_Y: float24 spotlight 2 dir Y ([PSPSDK] sceGuLightSpot.c)")
(defge light2-direction-z +ge-cmd-light2-direction-z+ ((val 0 24)) "77h LIGHT2_DIRECTION_Z: float24 spotlight 2 dir Z ([PSPSDK] sceGuLightSpot.c)")
(defge light3-direction-x +ge-cmd-light3-direction-x+ ((val 0 24)) "78h LIGHT3_DIRECTION_X: float24 spotlight 3 dir X ([PSPSDK] sceGuLightSpot.c)")
(defge light3-direction-y +ge-cmd-light3-direction-y+ ((val 0 24)) "79h LIGHT3_DIRECTION_Y: float24 spotlight 3 dir Y ([PSPSDK] sceGuLightSpot.c)")
(defge light3-direction-z +ge-cmd-light3-direction-z+ ((val 0 24)) "7Ah LIGHT3_DIRECTION_Z: float24 spotlight 3 dir Z ([PSPSDK] sceGuLightSpot.c)")

(defge light0-constant-atten +ge-cmd-light0-constant-atten+ ((val 0 24)) "7Bh LIGHT0_CONSTANT_ATTEN: float24 light 0 constant attenuation ([PSPSDK] sceGuLightAtt.c)")
(defge light0-linear-atten +ge-cmd-light0-linear-atten+ ((val 0 24)) "7Ch LIGHT0_LINEAR_ATTEN: float24 light 0 linear attenuation ([PSPSDK] sceGuLightAtt.c)")
(defge light0-quadratic-atten +ge-cmd-light0-quadratic-atten+ ((val 0 24)) "7Dh LIGHT0_QUADRATIC_ATTEN: float24 light 0 quadratic attenuation ([PSPSDK] sceGuLightAtt.c)")
(defge light1-constant-atten +ge-cmd-light1-constant-atten+ ((val 0 24)) "7Eh LIGHT1_CONSTANT_ATTEN: float24 light 1 constant attenuation ([PSPSDK] sceGuLightAtt.c)")
(defge light1-linear-atten +ge-cmd-light1-linear-atten+ ((val 0 24)) "7Fh LIGHT1_LINEAR_ATTEN: float24 light 1 linear attenuation ([PSPSDK] sceGuLightAtt.c)")
(defge light1-quadratic-atten +ge-cmd-light1-quadratic-atten+ ((val 0 24)) "80h LIGHT1_QUADRATIC_ATTEN: float24 light 1 quadratic attenuation ([PSPSDK] sceGuLightAtt.c)")
(defge light2-constant-atten +ge-cmd-light2-constant-atten+ ((val 0 24)) "81h LIGHT2_CONSTANT_ATTEN: float24 light 2 constant attenuation ([PSPSDK] sceGuLightAtt.c)")
(defge light2-linear-atten +ge-cmd-light2-linear-atten+ ((val 0 24)) "82h LIGHT2_LINEAR_ATTEN: float24 light 2 linear attenuation ([PSPSDK] sceGuLightAtt.c)")
(defge light2-quadratic-atten +ge-cmd-light2-quadratic-atten+ ((val 0 24)) "83h LIGHT2_QUADRATIC_ATTEN: float24 light 2 quadratic attenuation ([PSPSDK] sceGuLightAtt.c)")
(defge light3-constant-atten +ge-cmd-light3-constant-atten+ ((val 0 24)) "84h LIGHT3_CONSTANT_ATTEN: float24 light 3 constant attenuation ([PSPSDK] sceGuLightAtt.c)")
(defge light3-linear-atten +ge-cmd-light3-linear-atten+ ((val 0 24)) "85h LIGHT3_LINEAR_ATTEN: float24 light 3 linear attenuation ([PSPSDK] sceGuLightAtt.c)")
(defge light3-quadratic-atten +ge-cmd-light3-quadratic-atten+ ((val 0 24)) "86h LIGHT3_QUADRATIC_ATTEN: float24 light 3 quadratic attenuation ([PSPSDK] sceGuLightAtt.c)")

(defge light0-exponent-atten +ge-cmd-light0-exponent-atten+ ((val 0 24)) "87h LIGHT0_EXPONENT_ATTEN: float24 spotlight 0 exponent ([PSPSDK] sceGuLightSpot.c)")
(defge light1-exponent-atten +ge-cmd-light1-exponent-atten+ ((val 0 24)) "88h LIGHT1_EXPONENT_ATTEN: float24 spotlight 1 exponent ([PSPSDK] sceGuLightSpot.c)")
(defge light2-exponent-atten +ge-cmd-light2-exponent-atten+ ((val 0 24)) "89h LIGHT2_EXPONENT_ATTEN: float24 spotlight 2 exponent ([PSPSDK] sceGuLightSpot.c)")
(defge light3-exponent-atten +ge-cmd-light3-exponent-atten+ ((val 0 24)) "8Ah LIGHT3_EXPONENT_ATTEN: float24 spotlight 3 exponent ([PSPSDK] sceGuLightSpot.c)")

(defge light0-cutoff-atten +ge-cmd-light0-cutoff-atten+ ((val 0 24)) "8Bh LIGHT0_CUTOFF_ATTEN: float24 spotlight 0 cutoff ([PSPSDK] sceGuLightSpot.c)")
(defge light1-cutoff-atten +ge-cmd-light1-cutoff-atten+ ((val 0 24)) "8Ch LIGHT1_CUTOFF_ATTEN: float24 spotlight 1 cutoff ([PSPSDK] sceGuLightSpot.c)")
(defge light2-cutoff-atten +ge-cmd-light2-cutoff-atten+ ((val 0 24)) "8Dh LIGHT2_CUTOFF_ATTEN: float24 spotlight 2 cutoff ([PSPSDK] sceGuLightSpot.c)")
(defge light3-cutoff-atten +ge-cmd-light3-cutoff-atten+ ((val 0 24)) "8Eh LIGHT3_CUTOFF_ATTEN: float24 spotlight 3 cutoff ([PSPSDK] sceGuLightSpot.c)")

(defge light0-ambient +ge-cmd-light0-ambient+ ((r 0 8) (g 8 8) (b 16 8)) "8Fh LIGHT0_AMBIENT: light 0 ambient RGB ([PSPSDK] sceGuLightColor.c)")
(defge light0-diffuse +ge-cmd-light0-diffuse+ ((r 0 8) (g 8 8) (b 16 8)) "90h LIGHT0_DIFFUSE: light 0 diffuse RGB ([PSPSDK] sceGuLightColor.c)")
(defge light0-specular +ge-cmd-light0-specular+ ((r 0 8) (g 8 8) (b 16 8)) "91h LIGHT0_SPECULAR: light 0 specular RGB ([PSPSDK] sceGuLightColor.c)")
(defge light1-ambient +ge-cmd-light1-ambient+ ((r 0 8) (g 8 8) (b 16 8)) "92h LIGHT1_AMBIENT: light 1 ambient RGB ([PSPSDK] sceGuLightColor.c)")
(defge light1-diffuse +ge-cmd-light1-diffuse+ ((r 0 8) (g 8 8) (b 16 8)) "93h LIGHT1_DIFFUSE: light 1 diffuse RGB ([PSPSDK] sceGuLightColor.c)")
(defge light1-specular +ge-cmd-light1-specular+ ((r 0 8) (g 8 8) (b 16 8)) "94h LIGHT1_SPECULAR: light 1 specular RGB ([PSPSDK] sceGuLightColor.c)")
(defge light2-ambient +ge-cmd-light2-ambient+ ((r 0 8) (g 8 8) (b 16 8)) "95h LIGHT2_AMBIENT: light 2 ambient RGB ([PSPSDK] sceGuLightColor.c)")
(defge light2-diffuse +ge-cmd-light2-diffuse+ ((r 0 8) (g 8 8) (b 16 8)) "96h LIGHT2_DIFFUSE: light 2 diffuse RGB ([PSPSDK] sceGuLightColor.c)")
(defge light2-specular +ge-cmd-light2-specular+ ((r 0 8) (g 8 8) (b 16 8)) "97h LIGHT2_SPECULAR: light 2 specular RGB ([PSPSDK] sceGuLightColor.c)")
(defge light3-ambient +ge-cmd-light3-ambient+ ((r 0 8) (g 8 8) (b 16 8)) "98h LIGHT3_AMBIENT: light 3 ambient RGB ([PSPSDK] sceGuLightColor.c)")
(defge light3-diffuse +ge-cmd-light3-diffuse+ ((r 0 8) (g 8 8) (b 16 8)) "99h LIGHT3_DIFFUSE: light 3 diffuse RGB ([PSPSDK] sceGuLightColor.c)")
(defge light3-specular +ge-cmd-light3-specular+ ((r 0 8) (g 8 8) (b 16 8)) "9Ah LIGHT3_SPECULAR: light 3 specular RGB ([PSPSDK] sceGuLightColor.c)")

(defge cull +ge-cmd-cull+ ((mode 0 1))
  "9Bh CULL: face culling mode (0 cull CW / front CCW, 1 cull CCW / front CW, [PSPSDK] sceGuFrontFace.c)")

;;; ---- Buffers, textures, CLUT, and block-transfer addresses (9Ch - D0h) ------------------

(defge frame-buf-ptr +ge-cmd-frame-buf-ptr+ ((addr 0 24))
  "9Ch FRAME_BUF_PTR: framebuffer address bits 23..0 ([PSPSDK] sceGuDrawBuffer.c)")
(defge frame-buf-width +ge-cmd-frame-buf-width+ ((stride 0 16) (addr-hi 16 8))
  "9Dh FRAME_BUF_WIDTH: framebuffer stride (pixels) and address bits 31..24 ([PSPSDK] sceGuDrawBuffer.c)")
(defge z-buf-ptr +ge-cmd-z-buf-ptr+ ((addr 0 24))
  "9Eh Z_BUF_PTR: depth buffer address bits 23..0 ([PSPSDK] sceGuDepthBuffer.c)")
(defge z-buf-width +ge-cmd-z-buf-width+ ((stride 0 16) (addr-hi 16 8))
  "9Fh Z_BUF_WIDTH: depth buffer stride (pixels) and address bits 31..24 ([PSPSDK] sceGuDepthBuffer.c)")

(defge tex-addr0 +ge-cmd-tex-addr0+ ((addr 0 24)) "A0h TEX_ADDR0: mip 0 texture address bits 23..0 ([PSPSDK] sceGuTexImage.c)")
(defge tex-addr1 +ge-cmd-tex-addr1+ ((addr 0 24)) "A1h TEX_ADDR1: mip 1 texture address bits 23..0 ([PSPSDK] sceGuTexImage.c)")
(defge tex-addr2 +ge-cmd-tex-addr2+ ((addr 0 24)) "A2h TEX_ADDR2: mip 2 texture address bits 23..0 ([PSPSDK] sceGuTexImage.c)")
(defge tex-addr3 +ge-cmd-tex-addr3+ ((addr 0 24)) "A3h TEX_ADDR3: mip 3 texture address bits 23..0 ([PSPSDK] sceGuTexImage.c)")
(defge tex-addr4 +ge-cmd-tex-addr4+ ((addr 0 24)) "A4h TEX_ADDR4: mip 4 texture address bits 23..0 ([PSPSDK] sceGuTexImage.c)")
(defge tex-addr5 +ge-cmd-tex-addr5+ ((addr 0 24)) "A5h TEX_ADDR5: mip 5 texture address bits 23..0 ([PSPSDK] sceGuTexImage.c)")
(defge tex-addr6 +ge-cmd-tex-addr6+ ((addr 0 24)) "A6h TEX_ADDR6: mip 6 texture address bits 23..0 ([PSPSDK] sceGuTexImage.c)")
(defge tex-addr7 +ge-cmd-tex-addr7+ ((addr 0 24)) "A7h TEX_ADDR7: mip 7 texture address bits 23..0 ([PSPSDK] sceGuTexImage.c)")

(defge tex-buf-width0 +ge-cmd-tex-buf-width0+ ((stride 0 16) (addr-hi 16 8)) "A8h TEX_BUF_WIDTH0: mip 0 stride and address bits 31..24 ([PSPSDK] sceGuTexImage.c)")
(defge tex-buf-width1 +ge-cmd-tex-buf-width1+ ((stride 0 16) (addr-hi 16 8)) "A9h TEX_BUF_WIDTH1: mip 1 stride and address bits 31..24 ([PSPSDK] sceGuTexImage.c)")
(defge tex-buf-width2 +ge-cmd-tex-buf-width2+ ((stride 0 16) (addr-hi 16 8)) "AAh TEX_BUF_WIDTH2: mip 2 stride and address bits 31..24 ([PSPSDK] sceGuTexImage.c)")
(defge tex-buf-width3 +ge-cmd-tex-buf-width3+ ((stride 0 16) (addr-hi 16 8)) "ABh TEX_BUF_WIDTH3: mip 3 stride and address bits 31..24 ([PSPSDK] sceGuTexImage.c)")
(defge tex-buf-width4 +ge-cmd-tex-buf-width4+ ((stride 0 16) (addr-hi 16 8)) "ACh TEX_BUF_WIDTH4: mip 4 stride and address bits 31..24 ([PSPSDK] sceGuTexImage.c)")
(defge tex-buf-width5 +ge-cmd-tex-buf-width5+ ((stride 0 16) (addr-hi 16 8)) "ADh TEX_BUF_WIDTH5: mip 5 stride and address bits 31..24 ([PSPSDK] sceGuTexImage.c)")
(defge tex-buf-width6 +ge-cmd-tex-buf-width6+ ((stride 0 16) (addr-hi 16 8)) "AEh TEX_BUF_WIDTH6: mip 6 stride and address bits 31..24 ([PSPSDK] sceGuTexImage.c)")
(defge tex-buf-width7 +ge-cmd-tex-buf-width7+ ((stride 0 16) (addr-hi 16 8)) "AFh TEX_BUF_WIDTH7: mip 7 stride and address bits 31..24 ([PSPSDK] sceGuTexImage.c)")

(defge clut-buf-ptr +ge-cmd-clut-buf-ptr+ ((addr 0 24))
  "B0h CLUT_BUF_PTR: CLUT source address bits 23..0 ([PSPSDK] sceGuClutLoad.c)")
(defge clut-buf-width +ge-cmd-clut-buf-width+ ((addr-hi 16 8))
  "B1h CLUT_BUF_WIDTH: CLUT source address bits 31..24 ([PSPSDK] sceGuClutLoad.c)")

(defge transfer-src +ge-cmd-transfer-src+ ((addr 0 24))
  "B2h TRANSFER_SRC: block-transfer source address bits 23..0 ([PSPSDK] sceGuCopyImage.c)")
(defge transfer-src-w +ge-cmd-transfer-src-w+ ((stride 0 16) (addr-hi 16 8))
  "B3h TRANSFER_SRC_W: block-transfer source stride and address bits 31..24 ([PSPSDK] sceGuCopyImage.c)")
(defge transfer-dst +ge-cmd-transfer-dst+ ((addr 0 24))
  "B4h TRANSFER_DST: block-transfer destination address bits 23..0 ([PSPSDK] sceGuCopyImage.c)")
(defge transfer-dst-w +ge-cmd-transfer-dst-w+ ((stride 0 16) (addr-hi 16 8))
  "B5h TRANSFER_DST_W: block-transfer destination stride and address bits 31..24 ([PSPSDK] sceGuCopyImage.c)")

(defge tex-size0 +ge-cmd-tex-size0+ ((width-exp 0 4) (height-exp 8 4)) "B8h TEX_SIZE0: mip 0 log2(width) and log2(height) ([PSPSDK] sceGuTexImage.c)")
(defge tex-size1 +ge-cmd-tex-size1+ ((width-exp 0 4) (height-exp 8 4)) "B9h TEX_SIZE1: mip 1 log2(width) and log2(height) ([PSPSDK] sceGuTexImage.c)")
(defge tex-size2 +ge-cmd-tex-size2+ ((width-exp 0 4) (height-exp 8 4)) "BAh TEX_SIZE2: mip 2 log2(width) and log2(height) ([PSPSDK] sceGuTexImage.c)")
(defge tex-size3 +ge-cmd-tex-size3+ ((width-exp 0 4) (height-exp 8 4)) "BBh TEX_SIZE3: mip 3 log2(width) and log2(height) ([PSPSDK] sceGuTexImage.c)")
(defge tex-size4 +ge-cmd-tex-size4+ ((width-exp 0 4) (height-exp 8 4)) "BCh TEX_SIZE4: mip 4 log2(width) and log2(height) ([PSPSDK] sceGuTexImage.c)")
(defge tex-size5 +ge-cmd-tex-size5+ ((width-exp 0 4) (height-exp 8 4)) "BDh TEX_SIZE5: mip 5 log2(width) and log2(height) ([PSPSDK] sceGuTexImage.c)")
(defge tex-size6 +ge-cmd-tex-size6+ ((width-exp 0 4) (height-exp 8 4)) "BEh TEX_SIZE6: mip 6 log2(width) and log2(height) ([PSPSDK] sceGuTexImage.c)")
(defge tex-size7 +ge-cmd-tex-size7+ ((width-exp 0 4) (height-exp 8 4)) "BFh TEX_SIZE7: mip 7 log2(width) and log2(height) ([PSPSDK] sceGuTexImage.c)")

(defge tex-map-mode +ge-cmd-tex-map-mode+ ((mode 0 2) (proj 8 2))
  "C0h TEX_MAP_MODE: UV source mode (0 coords, 1 matrix, 2 envmap) and projection mode ([PSPSDK] sceGuTexMapMode.c)")
(defge tex-shade-mapping +ge-cmd-tex-shade-mapping+ ((lv 0 2) (lu 8 2))
  "C1h TEX_SHADE_MAPPING: environment-map light indices LV (bits 0..1) and LU (bits 8..9) ([PSPSDK] sceGuTexMapMode.c)")
(defge tex-mode +ge-cmd-tex-mode+ ((swizzle 0 1) (multi-clut 8 1) (max-level 16 3))
  "C2h TEX_MODE: swizzle enable, multi-CLUT enable (1 = CLUT per mip level), and max mip level (0..7) ([PSPSDK] sceGuTexMode.c)")
(defge tex-format +ge-cmd-tex-format+ ((format 0 4))
  "C3h TEX_FORMAT: texture pixel storage mode (0..10: 5650..DXT5, [PSPSDK] sceGuTexMode.c)")
(defge clut-load +ge-cmd-clut-load+ ((blocks 0 6))
  "C4h CLUT_LOAD: upload BLOCKS (0..63) 16-byte blocks into CLUT memory ([PSPSDK] sceGuClutLoad.c, [PSPAUTOTESTS] clut/address.cpp)"
  (ge-on-clut-load cpu blocks))
(defge clut-format +ge-cmd-clut-format+ ((format 0 2) (shift 2 5) (mask 8 8) (offset 16 5))
  "C5h CLUT_FORMAT: palette format, index shift (0..31), mask (0..255), and 16-entry offset (0..31) ([PSPSDK] sceGuClutMode.c)")
(defge tex-filter +ge-cmd-tex-filter+ ((min 0 3) (mag 8 1))
  "C6h TEX_FILTER: minification filter (0..7) and magnification filter (0..1) ([PSPSDK] sceGuTexFilter.c)")
(defge tex-wrap +ge-cmd-tex-wrap+ ((u 0 1) (v 8 1))
  "C7h TEX_WRAP: U and V wrap modes (0 repeat, 1 clamp, [PSPSDK] sceGuTexWrap.c)")
(defge tex-level +ge-cmd-tex-level+ ((mode 0 2) (bias 16 8))
  "C8h TEX_LEVEL: mipmap level mode (0 auto, 1 const, 2 slope) and signed 4.4 bias ([PSPSDK] sceGuTexLevelMode.c)")
(defge tex-func +ge-cmd-tex-func+ ((func 0 3) (rgba 8 1) (color-double 16 1))
  "C9h TEX_FUNC: texture apply function (0..4), TCC (0 RGB, 1 RGBA), and 2x fragment color ([PSPSDK] sceGuTexFunc.c)")
(defge tex-env-color +ge-cmd-tex-env-color+ ((r 0 8) (g 8 8) (b 16 8))
  "CAh TEX_ENV_COLOR: constant blend color for GU_TFX_BLEND ([PSPSDK] sceGuTexEnvColor.c)")
(defge tex-flush +ge-cmd-tex-flush+ ()
  "CBh TEX_FLUSH: invalidate texture cache ([PSPSDK] sceGuTexFlush.c)"
  (ge-on-tex-flush cpu))
(defge tex-sync +ge-cmd-tex-sync+ ()
  "CCh TEX_SYNC: wait for texture/image transfer completion ([PSPSDK] sceGuTexSync.c)"
  (ge-on-tex-sync cpu))

(defge fog1 +ge-cmd-fog1+ ((val 0 24))
  "CDh FOG1: float24 fog far distance ([PSPSDK] sceGuFog.c)")
(defge fog2 +ge-cmd-fog2+ ((val 0 24))
  "CEh FOG2: float24 fog inverse range 1/(far-near) ([PSPSDK] sceGuFog.c)")
(defge fog-color +ge-cmd-fog-color+ ((r 0 8) (g 8 8) (b 16 8))
  "CFh FOG_COLOR: fog RGB color ([PSPSDK] sceGuFog.c)")
(defge tex-lod-slope +ge-cmd-tex-lod-slope+ ((val 0 24))
  "D0h TEX_LOD_SLOPE: float24 mipmap slope factor ([PSPSDK] sceGuTexSlope.c)")

;;; ---- Pixel pipeline, tests, blending, dithering, masks, and block transfer (D2h - EEh) --

(defge framebuf-pix-format +ge-cmd-framebuf-pix-format+ ((format 0 2))
  "D2h FRAMEBUF_PIX_FORMAT: draw buffer pixel format (0..3: 5650..8888, [PSPSDK] sceGuDrawBuffer.c)")
(defge clear-mode +ge-cmd-clear-mode+ ((enable 0 1) (color 8 1) (stencil 9 1) (depth 10 1))
  "D3h CLEAR_MODE: clear-mode enable and color/stencil/depth buffer clear flags ([PSPSDK] sceGuClear.c)")
(defge scissor1 +ge-cmd-scissor1+ ((x 0 10) (y 10 10))
  "D4h SCISSOR1: scissor rectangle top-left (X, Y) ([PSPSDK] sceGuScissor.c)")
(defge scissor2 +ge-cmd-scissor2+ ((x 0 10) (y 10 10))
  "D5h SCISSOR2: scissor rectangle bottom-right (X, Y) inclusive ([PSPSDK] sceGuScissor.c)")
(defge min-z +ge-cmd-min-z+ ((z 0 16))
  "D6h MIN_Z: minimum clamped 16-bit Z value ([PSPSDK] sceGuDepthRange.c)")
(defge max-z +ge-cmd-max-z+ ((z 0 16))
  "D7h MAX_Z: maximum clamped 16-bit Z value ([PSPSDK] sceGuDepthRange.c)")

(defge color-test +ge-cmd-color-test+ ((func 0 2))
  "D8h COLOR_TEST: color test function (0 never, 1 always, 2 equal, 3 notequal, [PSPSDK] sceGuColorFunc.c)")
(defge color-ref +ge-cmd-color-ref+ ((r 0 8) (g 8 8) (b 16 8))
  "D9h COLOR_REF: color test reference RGB ([PSPSDK] sceGuColorFunc.c)")
(defge color-testmask +ge-cmd-color-testmask+ ((r 0 8) (g 8 8) (b 16 8))
  "DAh COLOR_TESTMASK: color test RGB bitmask ([PSPSDK] sceGuColorFunc.c)")

(defge alpha-test +ge-cmd-alpha-test+ ((func 0 3) (ref 8 8) (mask 16 8))
  "DBh ALPHA_TEST: alpha comparison function (0..7), reference value, and mask ([PSPSDK] sceGuAlphaFunc.c)")
(defge stencil-test +ge-cmd-stencil-test+ ((func 0 3) (ref 8 8) (mask 16 8))
  "DCh STENCIL_TEST: stencil comparison function (0..7), reference value, and mask ([PSPSDK] sceGuStencilFunc.c)")
(defge stencil-op +ge-cmd-stencil-op+ ((sfail 0 3) (zfail 8 3) (zpass 16 3))
  "DDh STENCIL_OP: stencil actions on stencil fail, depth fail, and depth pass ([PSPSDK] sceGuStencilOp.c)")
(defge z-test +ge-cmd-z-test+ ((func 0 3))
  "DEh Z_TEST: depth comparison function (0..7, [PSPSDK] sceGuDepthFunc.c)")

(defge blend-mode +ge-cmd-blend-mode+ ((src 0 4) (dst 4 4) (op 8 3))
  "DFh BLEND_MODE: source factor, destination factor, and blend operation ([PSPSDK] sceGuBlendFunc.c)")
(defge blend-fixed-a +ge-cmd-blend-fixed-a+ ((r 0 8) (g 8 8) (b 16 8))
  "E0h BLEND_FIXED_A: fixed blend color A for GU_FIX source factor ([PSPSDK] sceGuBlendFunc.c)")
(defge blend-fixed-b +ge-cmd-blend-fixed-b+ ((r 0 8) (g 8 8) (b 16 8))
  "E1h BLEND_FIXED_B: fixed blend color B for GU_FIX destination factor ([PSPSDK] sceGuBlendFunc.c)")

(defge dith0 +ge-cmd-dith0+ ((c0 0 4) (c1 4 4) (c2 8 4) (c3 12 4))
  "E2h DITH0: 4x4 dither matrix row 0, four signed 4-bit offsets ([PSPSDK] sceGuSetDither.c)")
(defge dith1 +ge-cmd-dith1+ ((c0 0 4) (c1 4 4) (c2 8 4) (c3 12 4))
  "E3h DITH1: 4x4 dither matrix row 1, four signed 4-bit offsets ([PSPSDK] sceGuSetDither.c)")
(defge dith2 +ge-cmd-dith2+ ((c0 0 4) (c1 4 4) (c2 8 4) (c3 12 4))
  "E4h DITH2: 4x4 dither matrix row 2, four signed 4-bit offsets ([PSPSDK] sceGuSetDither.c)")
(defge dith3 +ge-cmd-dith3+ ((c0 0 4) (c1 4 4) (c2 8 4) (c3 12 4))
  "E5h DITH3: 4x4 dither matrix row 3, four signed 4-bit offsets ([PSPSDK] sceGuSetDither.c)")

(defge logic-op +ge-cmd-logic-op+ ((op 0 4))
  "E6h LOGIC_OP: framebuffer bitwise logical operation (0..15, [PSPSDK] sceGuLogicalOp.c)")
(defge z-mask +ge-cmd-z-mask+ ((mask 0 1))
  "E7h Z_MASK: depth write disable mask (1 prevents Z writes, [PSPSDK] sceGuDepthMask.c)")
(defge mask-color +ge-cmd-mask-color+ ((r 0 8) (g 8 8) (b 16 8))
  "E8h MASK_COLOR: framebuffer RGB write-disable bitmask (1 prevents writes, [PSPSDK] sceGuPixelMask.c)")
(defge mask-alpha +ge-cmd-mask-alpha+ ((alpha 0 8))
  "E9h MASK_ALPHA: framebuffer alpha/stencil write-disable bitmask (1 prevents writes, [PSPSDK] sceGuPixelMask.c)")

(defge transfer-start +ge-cmd-transfer-start+ ((bpp32 0 1))
  "EAh TRANSFER_START: kick DMA block transfer (0 16-bit pixels, 1 32-bit pixels, [PSPSDK] sceGuCopyImage.c)"
  (ge-on-transfer-start cpu bpp32))
(defge transfer-src-offset +ge-cmd-transfer-src-offset+ ((x 0 10) (y 10 10))
  "EBh TRANSFER_SRC_OFFSET: block-transfer source (X, Y) pixel origin ([PSPSDK] sceGuCopyImage.c)")
(defge transfer-dst-offset +ge-cmd-transfer-dst-offset+ ((x 0 10) (y 10 10))
  "ECh TRANSFER_DST_OFFSET: block-transfer destination (X, Y) pixel origin ([PSPSDK] sceGuCopyImage.c)")
(defge transfer-size +ge-cmd-transfer-size+ ((width-m1 0 10) (height-m1 10 10))
  "EEh TRANSFER_SIZE: block-transfer (width - 1, height - 1) in pixels ([PSPSDK] sceGuCopyImage.c)")

;;; ---- Unknown command handler, decoder, and executor -------------------------------------

(defun ge-unknown (cpu insn)
  "Handle an unassigned/undocumented GE opcode: retain the word in GE-CMDS and count it."
  (declare (type ge cpu) (type u32 insn))
  (let ((op (ldb (byte 8 24) insn)))
    (setf (aref (ge-cmds cpu) op) insn
          (ge-jump-pending cpu) 0
          (ge-commands cpu) (wrap 64 (+ (ge-commands cpu) 1))
          (ge-unknowns cpu) (wrap 32 (+ (ge-unknowns cpu) 1))
          (ge-last-unknown cpu) insn))
  nil)

(define-decoder ge-decode ge)
(define-executor ge-execute ge :illegal ge-unknown)
