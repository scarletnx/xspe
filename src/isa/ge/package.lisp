;;;; package.lisp - the ISA.GE package: the PSP Graphics Engine (GE) command set as an ISA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.ge
  (:use :cl :core)
  (:export
    ;; the GE ISA and architectural state (state.lisp)
    #:ge #:make-ge #:ge-p #:ge-reset
    #:ge-cmds #:ge-pc #:ge-stall #:ge-base #:ge-offset-addr #:ge-vaddr #:ge-iaddr
    #:ge-call-pc #:ge-call-offset #:ge-call-sp #:+ge-call-depth+
    #:ge-jump-pending #:ge-bbox-result #:ge-halted
    #:ge-signal-behavior #:ge-signal-arg #:ge-signal-pending
    #:ge-finish-arg #:ge-finish-pending
    #:ge-bone-mtx #:ge-bone-idx
    #:ge-world-mtx #:ge-world-idx
    #:ge-view-mtx #:ge-view-idx
    #:ge-proj-mtx #:ge-proj-idx
    #:ge-tgen-mtx #:ge-tgen-idx
    #:ge-commands #:ge-draws #:ge-transfers #:ge-unknowns #:ge-last-unknown
    #:ge-call-overflows #:ge-ret-underflows
    ;; address and float24 helpers (state.lisp)
    #:ge-resolve-addr #:ge-addr24-hi
    #:ge-fb-addr #:ge-zb-addr #:ge-tex-addr #:ge-clut-addr #:ge-xfer-src-addr #:ge-xfer-dst-addr
    #:ge-float24->u32 #:ge-u32->float24
    ;; declarative command hooks (state.lisp; machines may redefine for list/draw/transfer)
    #:ge-on-prim #:ge-on-bezier #:ge-on-spline #:ge-on-bbox
    #:ge-on-jump #:ge-on-bjump #:ge-on-call #:ge-on-ret #:ge-on-end
    #:ge-on-signal #:ge-on-finish #:ge-on-origin
    #:ge-on-clut-load #:ge-on-tex-flush #:ge-on-tex-sync #:ge-on-transfer-start
    ;; declarative command accessors, decoder, executor (cmd.lisp)
    #:defge #:ge-cmd #:ge-field #:ge-get #:ge-word #:ge-opcode-of
    #:ge-decode #:ge-execute #:ge-unknown
    ;; generated pspsdk opcode constants (gen/opcodes.lisp)
    #:+ge-cmd-nop+ #:+ge-cmd-vaddr+ #:+ge-cmd-iaddr+ #:+ge-cmd-prim+
    #:+ge-cmd-bezier+ #:+ge-cmd-spline+ #:+ge-cmd-bounding-box+
    #:+ge-cmd-jump+ #:+ge-cmd-bjump+ #:+ge-cmd-call+ #:+ge-cmd-ret+ #:+ge-cmd-end+
    #:+ge-cmd-signal+ #:+ge-cmd-finish+ #:+ge-cmd-base+ #:+ge-cmd-vertex-type+
    #:+ge-cmd-offset-addr+ #:+ge-cmd-origin+ #:+ge-cmd-region1+ #:+ge-cmd-region2+
    #:+ge-cmd-lighting-enable+ #:+ge-cmd-light-enable0+ #:+ge-cmd-light-enable1+
    #:+ge-cmd-light-enable2+ #:+ge-cmd-light-enable3+
    #:+ge-cmd-depth-clip-enable+ #:+ge-cmd-cull-face-enable+ #:+ge-cmd-texture-enable+
    #:+ge-cmd-fog-enable+ #:+ge-cmd-dither-enable+ #:+ge-cmd-alpha-blend-enable+
    #:+ge-cmd-alpha-test-enable+ #:+ge-cmd-z-test-enable+ #:+ge-cmd-stencil-test-enable+
    #:+ge-cmd-anti-alias-enable+ #:+ge-cmd-patch-cull-enable+ #:+ge-cmd-color-test-enable+
    #:+ge-cmd-logic-op-enable+
    #:+ge-cmd-bone-matrix-number+ #:+ge-cmd-bone-matrix-data+
    #:+ge-cmd-morph-weight0+ #:+ge-cmd-morph-weight1+ #:+ge-cmd-morph-weight2+ #:+ge-cmd-morph-weight3+
    #:+ge-cmd-morph-weight4+ #:+ge-cmd-morph-weight5+ #:+ge-cmd-morph-weight6+ #:+ge-cmd-morph-weight7+
    #:+ge-cmd-patch-division+ #:+ge-cmd-patch-primitive+ #:+ge-cmd-patch-facing+
    #:+ge-cmd-world-matrix-number+ #:+ge-cmd-world-matrix-data+
    #:+ge-cmd-view-matrix-number+ #:+ge-cmd-view-matrix-data+
    #:+ge-cmd-proj-matrix-number+ #:+ge-cmd-proj-matrix-data+
    #:+ge-cmd-tgen-matrix-number+ #:+ge-cmd-tgen-matrix-data+
    #:+ge-cmd-viewport-x-scale+ #:+ge-cmd-viewport-y-scale+ #:+ge-cmd-viewport-z-scale+
    #:+ge-cmd-viewport-x-center+ #:+ge-cmd-viewport-y-center+ #:+ge-cmd-viewport-z-center+
    #:+ge-cmd-tex-scale-u+ #:+ge-cmd-tex-scale-v+ #:+ge-cmd-tex-offset-u+ #:+ge-cmd-tex-offset-v+
    #:+ge-cmd-offset-x+ #:+ge-cmd-offset-y+
    #:+ge-cmd-shade-mode+ #:+ge-cmd-normal-reverse+
    #:+ge-cmd-material-color+ #:+ge-cmd-material-emissive+ #:+ge-cmd-ambient-color+
    #:+ge-cmd-material-diffuse+ #:+ge-cmd-material-specular+ #:+ge-cmd-ambient-alpha+
    #:+ge-cmd-material-specular-coef+ #:+ge-cmd-ambient-light-color+ #:+ge-cmd-ambient-light-alpha+
    #:+ge-cmd-light-mode+
    #:+ge-cmd-light-type0+ #:+ge-cmd-light-type1+ #:+ge-cmd-light-type2+ #:+ge-cmd-light-type3+
    #:+ge-cmd-cull+
    #:+ge-cmd-frame-buf-ptr+ #:+ge-cmd-frame-buf-width+ #:+ge-cmd-z-buf-ptr+ #:+ge-cmd-z-buf-width+
    #:+ge-cmd-tex-addr0+ #:+ge-cmd-tex-buf-width0+ #:+ge-cmd-tex-size0+
    #:+ge-cmd-clut-buf-ptr+ #:+ge-cmd-clut-buf-width+ #:+ge-cmd-clut-load+ #:+ge-cmd-clut-format+
    #:+ge-cmd-transfer-src+ #:+ge-cmd-transfer-src-w+ #:+ge-cmd-transfer-dst+ #:+ge-cmd-transfer-dst-w+
    #:+ge-cmd-transfer-start+ #:+ge-cmd-transfer-src-offset+ #:+ge-cmd-transfer-dst-offset+ #:+ge-cmd-transfer-size+
    #:+ge-cmd-tex-map-mode+ #:+ge-cmd-tex-shade-mapping+ #:+ge-cmd-tex-mode+ #:+ge-cmd-tex-format+
    #:+ge-cmd-tex-filter+ #:+ge-cmd-tex-wrap+ #:+ge-cmd-tex-level+ #:+ge-cmd-tex-func+
    #:+ge-cmd-tex-env-color+ #:+ge-cmd-tex-flush+ #:+ge-cmd-tex-sync+
    #:+ge-cmd-fog1+ #:+ge-cmd-fog2+ #:+ge-cmd-fog-color+ #:+ge-cmd-tex-lod-slope+
    #:+ge-cmd-framebuf-pix-format+ #:+ge-cmd-clear-mode+ #:+ge-cmd-scissor1+ #:+ge-cmd-scissor2+
    #:+ge-cmd-min-z+ #:+ge-cmd-max-z+
    #:+ge-cmd-color-test+ #:+ge-cmd-color-ref+ #:+ge-cmd-color-testmask+
    #:+ge-cmd-alpha-test+ #:+ge-cmd-stencil-test+ #:+ge-cmd-stencil-op+ #:+ge-cmd-z-test+
    #:+ge-cmd-blend-mode+ #:+ge-cmd-blend-fixed-a+ #:+ge-cmd-blend-fixed-b+
    #:+ge-cmd-dith0+ #:+ge-cmd-dith1+ #:+ge-cmd-dith2+ #:+ge-cmd-dith3+
    #:+ge-cmd-logic-op+ #:+ge-cmd-z-mask+ #:+ge-cmd-mask-color+ #:+ge-cmd-mask-alpha+
    ;; generated pspsdk matrix, list-state, and GU enum constants (gen/opcodes.lisp)
    #:+ge-matrix-bone0+ #:+ge-matrix-world+ #:+ge-matrix-view+ #:+ge-matrix-projection+ #:+ge-matrix-texgen+
    #:+ge-list-done+ #:+ge-list-queued+ #:+ge-list-drawing-done+ #:+ge-list-stall-reached+ #:+ge-list-cancel-done+
    #:+gu-points+ #:+gu-lines+ #:+gu-line-strip+ #:+gu-triangles+ #:+gu-triangle-strip+ #:+gu-triangle-fan+ #:+gu-sprites+
    #:+gu-psm-5650+ #:+gu-psm-5551+ #:+gu-psm-4444+ #:+gu-psm-8888+
    #:+gu-psm-t4+ #:+gu-psm-t8+ #:+gu-psm-t16+ #:+gu-psm-t32+
    #:+gu-psm-dxt1+ #:+gu-psm-dxt3+ #:+gu-psm-dxt5+
    #:+gu-texture-8bit+ #:+gu-texture-16bit+ #:+gu-texture-32bitf+
    #:+gu-color-5650+ #:+gu-color-5551+ #:+gu-color-4444+ #:+gu-color-8888+
    #:+gu-normal-8bit+ #:+gu-normal-16bit+ #:+gu-normal-32bitf+
    #:+gu-vertex-8bit+ #:+gu-vertex-16bit+ #:+gu-vertex-32bitf+
    #:+gu-weight-8bit+ #:+gu-weight-16bit+ #:+gu-weight-32bitf+
    #:+gu-index-8bit+ #:+gu-index-16bit+
    #:+gu-transform-3d+ #:+gu-transform-2d+
    #:+gu-never+ #:+gu-always+ #:+gu-equal+ #:+gu-notequal+
    #:+gu-less+ #:+gu-lequal+ #:+gu-greater+ #:+gu-gequal+
    #:+gu-tfx-modulate+ #:+gu-tfx-decal+ #:+gu-tfx-blend+ #:+gu-tfx-replace+ #:+gu-tfx-add+
    #:+gu-tcc-rgb+ #:+gu-tcc-rgba+
    #:+gu-add+ #:+gu-subtract+ #:+gu-reverse-subtract+ #:+gu-min+ #:+gu-max+ #:+gu-abs+
    #:+gu-keep+ #:+gu-zero+ #:+gu-replace+ #:+gu-invert+ #:+gu-incr+ #:+gu-decr+))
