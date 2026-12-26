;;;; vdp2.lisp - the Saturn's VDP2: back colour, NBG0/1 bitmaps (256/32768/16M), NBG0..3 cell tilemaps, and VDP1 frame buffer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative VDP2 pixel layers ([YMIR], [MEDNAFEN-SS], [MAME], [LIBYAUL]):
;;;;   - Back screen colour (BKTAU/BKTAL)
;;;;   - NBG0 bitmap: 256-colour (N0CHCN=1), 32,768-colour BGR555 (N0CHCN=3), 16.77M-colour XBGR8888 (N0CHCN=4),
;;;;     with N0BMSZ (512/1024 x 256/512), N0TPON transparency override, and SCXIN0/SCYIN0 scroll
;;;;   - NBG1 bitmap: 256-colour (N1CHCN=1) and 32,768-colour BGR555 (N1CHCN=3), with N1BMSZ, N1TPON, SCXIN1/SCYIN1
;;;;   - NBG0..NBG3 cell tilemaps: 1x1 (8x8) and 2x2 (16x16) cells, 16-col 4bpp / 256-col 8bpp / 2048-col 16bpp /
;;;;     32768-col RGB555, 1-word (PNCN supplemental + CNSM) and 2-word pattern names, PLSZ 1x1/2x1/2x2 pages,
;;;;     MPOFN + MPABN/MPCDN planes, scroll registers, CRAOFA CRAM offsets, RAMCTL CRMD (15-bit / 24-bit CRAM),
;;;;     and PRINA/PRINB/PRISA layer priority ordering
;;;;   - VDP1 frame buffer overlay (direct RGB555 and CRAM-indexed sprites)

(in-package :isa.satvdp)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun satvdp-cram-form (idx-form crmd-form)
    "Decode CRAM colour at IDX-FORM under RAMCTL.CRMD (0: 1024x15b, 1: 2048x15b, 2/3: 1024x24b -> BGR555)."
    `(if (logbitp 1 ,crmd-form)
         (logior (ash (logand (ash (cram (ash (logand ,idx-form #x3FF) 1)) -3) 31) 10)
                 (ash (logand (ash (cram (+ (ash (logand ,idx-form #x3FF) 1) 1)) -11) 31) 5)
                 (logand (ash (cram (+ (ash (logand ,idx-form #x3FF) 1) 1)) -3) 31))
         (logand (cram (logand ,idx-form (if (logbitp 0 ,crmd-form) #x7FF #x3FF))) #x7FFF)))

  (defun satvdp-layer-win-int (wc-sym shift)
    "Emit 0/1 integer visibility expression for VDP2 Window 0/1 + OR/AND logic on control register WC-SYM."
    (let ((w0a shift) (w0e (+ shift 1)) (w1a (+ shift 2)) (w1e (+ shift 3)) (wlog (+ shift 7)))
      `(if (and (logbitp ,w0e ,wc-sym) (logbitp ,w1e ,wc-sym))
           (if (logbitp ,wlog ,wc-sym)
               (logand (logxor w0-in-b (if (logbitp ,w0a ,wc-sym) 0 1))
                       (logxor w1-in-b (if (logbitp ,w1a ,wc-sym) 0 1)))
               (logior (logxor w0-in-b (if (logbitp ,w0a ,wc-sym) 0 1))
                       (logxor w1-in-b (if (logbitp ,w1a ,wc-sym) 0 1))))
           (if (logbitp ,w0e ,wc-sym)
               (logxor w0-in-b (if (logbitp ,w0a ,wc-sym) 0 1))
               (if (logbitp ,w1e ,wc-sym)
                   (logxor w1-in-b (if (logbitp ,w1a ,wc-sym) 0 1))
                   1)))))

  (defun satvdp-nbg-cell-layer (name bgon-bit tpon-bit ch-reg chsz-bit chcn-shift chcn-bits
                                bmen-test pncn-reg plsz-shift mpofn-shift mpab-reg mpcd-reg
                                scx-reg scy-reg craof-shift prio-reg prio-shift win-sym)
    "Emit a DEFLAYERS (:layer ...) specification for one VDP2 NBG0..3 cell tilemap."
    `(:layer ,name
       (:when ,(if bmen-test
                   `(and on (logbitp ,bgon-bit (r #x10)) (not ,bmen-test))
                   `(and on (logbitp ,bgon-bit (r #x10)))))
       (:let (chsz (if (logbitp ,chsz-bit (r ,ch-reg)) 1 0))
             (chcn (bit-field (r ,ch-reg) ,chcn-shift ,chcn-bits))
             (tpon (logbitp ,tpon-bit (r #x10)))
             (pncn (r ,pncn-reg))
             (pnb (logbitp 15 pncn))
             (cnsm (logbitp 14 pncn))
             (plsz (bit-field (r #x1C) ,plsz-shift 2))
             (pl-h (logand plsz 1))
             (pl-v (ash plsz -1))
             (pw-bits (+ 9 pl-h))
             (ph-bits (+ 9 pl-v))
             (pg-shift (+ (if (= chsz 1) 10 12) (if pnb 0 1)))
             (mp-mask (logand (if (= chsz 1) (if pnb #x1FF #xFF) (if pnb #x7F #x3F))
                              (case plsz (0 #x1FF) (3 #x1FC) (t #x1FE))))
             (mp-hi (ash (bit-field (r #x1E) ,mpofn-shift 3) 6))
             (mp-a (logior mp-hi (logand (r ,mpab-reg) #x3F)))
             (mp-b (logior mp-hi (logand (ash (r ,mpab-reg) -8) #x3F)))
             (mp-c (logior mp-hi (logand (r ,mpcd-reg) #x3F)))
             (mp-d (logior mp-hi (logand (ash (r ,mpcd-reg) -8) #x3F)))
             (craof (ash (bit-field (r #x72) ,craof-shift 3) 8))
             (prio (bit-field (r ,prio-reg) ,prio-shift 3))
             ,@(when scx-reg
                 `((scx (logand (r ,scx-reg) #x7FF))
                   (scy (logand (r ,scy-reg) #x7FF)))))
       (:at ,(if scx-reg '(logand (+ x scx) #x7FF) '(logand (+ x scx0) #x7FF))
            ,(if scy-reg '(logand (+ y scy) #x7FF) 'scy0))
       (:let (pl-x (logand (ash px (- pw-bits)) 1))
             (pl-y (logand (ash py (- ph-bits)) 1))
             (map-idx (if (= pl-y 0) (if (= pl-x 0) mp-a mp-b) (if (= pl-x 0) mp-c mp-d)))
             (pg-x (if (= pl-h 1) (logand (ash px -9) 1) 0))
             (pg-y (if (= pl-v 1) (logand (ash py -9) 1) 0))
             (pg-off (+ pg-x (if (= pl-h 1) (ash pg-y 1) pg-y)))
             (pg-base (ash (+ (logand map-idx mp-mask) pg-off) pg-shift))
             (char-x (logand (ash px (if (= chsz 1) -4 -3)) (if (= chsz 1) 31 63)))
             (char-y (logand (ash py (if (= chsz 1) -4 -3)) (if (= chsz 1) 31 63)))
             (pnd-idx (+ char-x (ash char-y (if (= chsz 1) 5 6))))
             (pnd-at (+ pg-base (if pnb pnd-idx (ash pnd-idx 1))))
             (pw0 (vram pnd-at))
             (pw1 (vram (+ pnd-at 1)))
             (vf (if pnb (if cnsm 0 (logand (ash pw0 -11) 1)) (logand (ash pw0 -15) 1)))
             (hf (if pnb (if cnsm 0 (logand (ash pw0 -10) 1)) (logand (ash pw0 -14) 1)))
             (pal (if pnb
                      (if (= chcn 0)
                          (logior (ash (bit-field pncn 5 3) 4) (ash pw0 -12))
                          (ash (bit-field pw0 12 3) 4))
                      (logand pw0 #x7F)))
             (cnum (if pnb
                       (if (= chsz 0)
                           (if cnsm
                               (logior (ash (bit-field pncn 2 3) 12) (logand pw0 #xFFF))
                               (logior (ash (logand pncn #x1F) 10) (logand pw0 #x3FF)))
                           (if cnsm
                               (logior (ash (bit-field pncn 4 1) 14) (ash (logand pw0 #xFFF) 2) (logand pncn 3))
                               (logior (ash (bit-field pncn 2 3) 12) (ash (logand pw0 #x3FF) 2) (logand pncn 3))))
                       (logand pw1 #x7FFF)))
             (cx (logxor (logand px 7) (if (= hf 1) 7 0)))
             (cy (logxor (logand py 7) (if (= vf 1) 7 0)))
             (sub-x (if (= chsz 1) (logxor (logand (ash px -3) 1) hf) 0))
             (sub-y (if (= chsz 1) (logxor (logand (ash py -3) 1) vf) 0))
             (cell-idx (+ sub-x (ash sub-y 1)))
             (cell-step (case chcn (0 1) (1 2) (t 4)))
             (cell-word (ash (+ cnum (* cell-idx cell-step)) 4))
             (w4 (vram (+ cell-word (ash cy 1) (ash cx -2))))
             (d4 (logand (case (logand cx 3)
                           (0 (ash w4 -12))
                           (1 (ash w4 -8))
                           (2 (ash w4 -4))
                           (t w4))
                         15))
             (w8 (vram (+ cell-word (ash cy 2) (ash cx -1))))
             (d8 (if (logbitp 0 cx) (logand w8 255) (ash w8 -8)))
             (d16 (vram (+ cell-word (ash cy 3) cx)))
             (cidx (case chcn
                     (0 (logior craof (ash pal 4) d4))
                     (1 (logior craof (logand (ash pal 4) #x700) d8))
                     (t (logior craof (logand d16 #x7FF)))))
             (cram-col ,(satvdp-cram-form 'cidx 'crmd)))
       (:shows (and (= ,win-sym 1)
                    (or tpon
                        (case chcn
                          (0 (/= d4 0))
                          (1 (/= d8 0))
                          (2 (/= (logand d16 #x7FF) 0))
                          (t (logbitp 15 d16))))))
       (:colour (if (= chcn 3) (logand d16 #x7FFF) cram-col))
       (:rank (if (= prio 0) 8 (- 8 prio))))))

(defmacro define-satvdp-vdp2 ()
  `(deflayers vdp2
     "the picture of the Saturn's VDP2: back colour, NBG0/1 bitmaps, NBG0..3 cell tilemaps, and VDP1 frame buffer"
     (:size 704 240)
     (:memory vram 262144 16)
     (:memory cram 2048 16)
     (:memory frame 131072 16)
     (:chip r 256 16)
     (:colours 32768)
     (:let (on (logbitp 15 (r #x00)))                                 ; TVMD: DISP
           (crmd (bit-field (r #x07) 12 2))                           ; RAMCTL: CRMD
           (chctla (r #x14))
           (bm0 (and on (logbitp 0 (r #x10)) (logbitp 1 chctla)))     ; BGON.N0ON & N0BMEN
           (depth0 (bit-field chctla 4 3))                            ; N0CHCN (0..4)
           (tpon0 (logbitp 8 (r #x10)))                               ; BGON.N0TPON
           (bank0 (ash (logand (r #x1E) 7) 16))                       ; MPOFN.N0MP
           (bm0-w-shift (if (logbitp 3 chctla) 10 9))                 ; N0BMSZ width: 512 or 1024
           (bm0-h-mask (if (logbitp 2 chctla) 511 255))               ; N0BMSZ height: 256 or 512
           ;; NBG0 Line Scroll (SCRCTL 09Ah, LSTA0 0A0h/0A2h) & Vertical Cell Scroll (N0VCSC, VCSTA0 09Ch/09Eh)
           (scrctl (r #x4D))
           (vc0-en (if (logbitp 0 scrctl) 1 0))
           (ls0-x (if (logbitp 1 scrctl) 1 0))
           (ls0-y (if (logbitp 2 scrctl) 1 0))
           (ls0-z (if (logbitp 3 scrctl) 1 0))
           (ls0-s (bit-field scrctl 4 2))
           (ls0-stride (ash (+ ls0-x ls0-y ls0-z) 1))
           (ls0-base (logior (ash (logand (r #x50) 3) 16) (r #x51)))
           (ls0-at (logand (+ ls0-base (* (ash y (- ls0-s)) ls0-stride)) #x3FFFF))
           (ls0-y-at (logand (+ ls0-at (ash ls0-x 1)) #x3FFFF))
           (vc0-base (logior (ash (logand (r #x4E) 3) 16) (r #x4F)))
           (vc0-at (logand (+ vc0-base (ash (ash x -3) 1)) #x3FFFF))
           (scx0 (logand (+ (logand (r #x38) #x7FF) (if (= ls0-x 1) (logand (vram ls0-at) #x7FF) 0)) #x7FF))
           ;; 16.16 fixed-point Y: SCY0 + (LSTA0_Y or y) + VCSTA0[x>>3]
           (scy0-frac (+ (r #x3B)
                         (if (= ls0-y 1) (vram (logand (+ ls0-y-at 1) #x3FFFF)) 0)
                         (if (= vc0-en 1) (vram (logand (+ vc0-at 1) #x3FFFF)) 0)))
           (scy0 (logand (+ (logand (r #x3A) #x7FF)
                            (if (= ls0-y 1) (logand (vram ls0-y-at) #x7FF) y)
                            (if (= vc0-en 1) (logand (vram vc0-at) #x7FF) 0)
                            (ash scy0-frac -16))
                         #x7FF))
           ;; Windows 0 & 1 (WPSX0..WPEY1 at C0h..CEh, WCTLA/B at D0h/D2h, Line Windows LWTA0/1 at D8h/DCh)
           (wx (if (logbitp 1 (r #x00)) x (ash x 1)))
           (lw0-en (logbitp 15 (r #x6C)))
           (lw0-at (logand (+ (logior (ash (logand (r #x6C) 3) 16) (r #x6D)) (ash y 1)) #x3FFFF))
           (w0-sx (logand (if lw0-en (vram lw0-at) (r #x60)) #x3FF))
           (w0-ex (logand (if lw0-en (vram (logand (+ lw0-at 1) #x3FFFF)) (r #x62)) #x3FF))
           (w0-y-ok (or lw0-en (and (>= y (logand (r #x61) #x1FF)) (<= y (logand (r #x63) #x1FF)))))
           (w0-valid (or (not lw0-en) (/= (logior w0-sx w0-ex) 0)))
           (w0-in-b (if (and w0-y-ok w0-valid (<= w0-sx w0-ex) (>= wx w0-sx) (<= wx w0-ex)) 1 0))
           (lw1-en (logbitp 15 (r #x6E)))
           (lw1-at (logand (+ (logior (ash (logand (r #x6E) 3) 16) (r #x6F)) (ash y 1)) #x3FFFF))
           (w1-sx (logand (if lw1-en (vram lw1-at) (r #x64)) #x3FF))
           (w1-ex (logand (if lw1-en (vram (logand (+ lw1-at 1) #x3FFFF)) (r #x66)) #x3FF))
           (w1-y-ok (or lw1-en (and (>= y (logand (r #x65) #x1FF)) (<= y (logand (r #x67) #x1FF)))))
           (w1-valid (or (not lw1-en) (/= (logior w1-sx w1-ex) 0)))
           (w1-in-b (if (and w1-y-ok w1-valid (<= w1-sx w1-ex) (>= wx w1-sx) (<= wx w1-ex)) 1 0))
           (wctla (r #x68))
           (wctlb (r #x69))
           (n0-w-ok ,(satvdp-layer-win-int 'wctla 0))
           (n1-w-ok ,(satvdp-layer-win-int 'wctla 8))
           (n2-w-ok ,(satvdp-layer-win-int 'wctlb 0))
           (n3-w-ok ,(satvdp-layer-win-int 'wctlb 8))
           (bm0-x (logand (+ x scx0) (- (ash 1 bm0-w-shift) 1)))
           (bm0-y (logand scy0 bm0-h-mask))
           (bm0-dot (+ bm0-x (ash bm0-y bm0-w-shift)))
           (prio0 (bit-field (r #x7C) 0 3))
           (bm1 (and on (logbitp 1 (r #x10)) (logbitp 9 chctla)))     ; BGON.N1ON & N1BMEN
           (depth1 (bit-field chctla 12 2))                           ; N1CHCN (0..3)
           (tpon1 (logbitp 9 (r #x10)))                               ; BGON.N1TPON
           (bank1 (ash (bit-field (r #x1E) 4 3) 16))                  ; MPOFN.N1MP
           (bm1-w-shift (if (logbitp 11 chctla) 10 9))
           (bm1-h-mask (if (logbitp 10 chctla) 511 255))
           (bm1-x (logand (+ x (logand (r #x40) #x7FF)) (- (ash 1 bm1-w-shift) 1)))
           (bm1-y (logand (+ y (logand (r #x42) #x7FF)) bm1-h-mask))
           (bm1-dot (+ bm1-x (ash bm1-y bm1-w-shift)))
           (prio1 (bit-field (r #x7C) 8 3))
           (sp-prio (bit-field (r #x78) 0 3))                         ; PRISA: sprite priority 0
           (fb-x (if (logbitp 1 (r #x00)) (ash x -1) x))              ; VDP1 16bpp FB stretches 2x in 640/704 HRESO
           (fb-dot (+ fb-x (* 512 y))))
     (:backdrop (if on (logand (vram (logior (ash (logand (r #x56) 3) 16) (r #x57))) #x7FFF) 0))
     ;; VDP1 frame buffer overlay
     (:layer frame-buffer
       (:when on)
       (:let (drawn (frame fb-dot))
             (sp-cidx (logand drawn #x7FF))
             (sp-cram ,(satvdp-cram-form 'sp-cidx 'crmd)))
       (:shows (/= drawn 0))
       (:colour (if (logbitp 15 drawn) (logand drawn #x7FFF) sp-cram))
       (:rank (if (= sp-prio 0) 0 (- 8 sp-prio))))
     ;; NBG0 bitmaps (256-col, 32768-col RGB555, 16.77M-col XBGR8888)
     (:layer nbg0-256
       (:when (and bm0 (= depth0 1)))
       (:let (pair (vram (+ bank0 (ash bm0-dot -1))))
             (entry (if (logbitp 0 bm0-dot) (logand pair 255) (ash pair -8)))
             (bm0-cidx (logior (ash (bit-field (r #x72) 0 3) 8) (ash (bit-field (r #x16) 0 3) 8) entry))
             (col ,(satvdp-cram-form 'bm0-cidx 'crmd)))
       (:shows (and (= n0-w-ok 1) (or tpon0 (/= entry 0))))
       (:colour col)
       (:rank (if (= prio0 0) 8 (- 8 prio0))))
     (:layer nbg0-32768
       (:when (and bm0 (= depth0 3)))
       (:let (word (vram (+ bank0 bm0-dot))))
       (:shows (and (= n0-w-ok 1) (or tpon0 (/= word 0))))
       (:colour (logand word #x7FFF))
       (:rank (if (= prio0 0) 8 (- 8 prio0))))
     (:layer nbg0-16m
       (:when (and bm0 (= depth0 4)))
       (:let (w0 (vram (+ bank0 (ash bm0-dot 1))))
             (w1 (vram (+ bank0 (ash bm0-dot 1) 1))))
       (:shows (and (= n0-w-ok 1) (or tpon0 (logbitp 15 w0))))
       (:colour (logior (ash (logand (ash w0 -3) 31) 10)
                        (ash (logand (ash w1 -11) 31) 5)
                        (logand (ash w1 -3) 31)))
       (:rank (if (= prio0 0) 8 (- 8 prio0))))
     ;; NBG1 bitmaps (256-col, 32768-col RGB555)
     (:layer nbg1-256
       (:when (and bm1 (= depth1 1)))
       (:let (pair (vram (+ bank1 (ash bm1-dot -1))))
             (entry (if (logbitp 0 bm1-dot) (logand pair 255) (ash pair -8)))
             (bm1-cidx (logior (ash (bit-field (r #x72) 4 3) 8) (ash (bit-field (r #x16) 8 3) 8) entry))
             (col ,(satvdp-cram-form 'bm1-cidx 'crmd)))
       (:shows (and (= n1-w-ok 1) (or tpon1 (/= entry 0))))
       (:colour col)
       (:rank (if (= prio1 0) 8 (- 8 prio1))))
     (:layer nbg1-32768
       (:when (and bm1 (= depth1 3)))
       (:let (word (vram (+ bank1 bm1-dot))))
       (:shows (and (= n1-w-ok 1) (or tpon1 (/= word 0))))
       (:colour (logand word #x7FFF))
       (:rank (if (= prio1 0) 8 (- 8 prio1))))
     ;; NBG0..3 cell tilemaps (nbg0-cell shares scx0/scy0 line & vertical-cell scroll)
     ,(satvdp-nbg-cell-layer 'nbg0-cell 0 8  #x14 0 4 3  '(logbitp 1 (r #x14)) #x18 0 0  #x20 #x21 nil  nil  0  #x7C 0 'n0-w-ok)
     ,(satvdp-nbg-cell-layer 'nbg1-cell 1 9  #x14 8 12 2 '(logbitp 9 (r #x14)) #x19 2 4  #x22 #x23 #x40 #x42 4  #x7C 8 'n1-w-ok)
     ,(satvdp-nbg-cell-layer 'nbg2-cell 2 10 #x15 0 1 1  nil                  #x1A 4 8  #x24 #x25 #x48 #x49 8  #x7D 0 'n2-w-ok)
     ,(satvdp-nbg-cell-layer 'nbg3-cell 3 11 #x15 4 5 1  nil                  #x1B 6 12 #x26 #x27 #x4A #x4B 12 #x7D 8 'n3-w-ok)))

(define-satvdp-vdp2)
