;;;; compact.lisp - TI C64x+ compact instructions and fetch packets with a header.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Rows of (half word) by header: GNU objdump 2.44 disassembled the half in a fetch packet
;;;; with that header, and GNU as 2.44 assembled the text to the 32-bit word. A sample of two
;;;; operand sets for each form; #xFFFFFFFF is what objdump calls undefined. The packets below
;;;; follow [TIC6X-CPU] (SPRUFE8B) 3.10.

(in-package :isa.c6x)

(defun chk-compact (header rows)
  (loop for (half word) in rows
        do (chk (format nil "half ~4,'0X header ~8,'0X" half header) (c6x-expand half header) word)))

;; RS 0, DSZ 0, BR 0, SAT 0
(chk-compact #xe0000000
  '((#x0e3c #x01903614) (#x1407 #x00201fda) (#x1428 #x00001ff8) (#x17ec #x031c0a16)
   (#x262d #x01102a94) (#x2c67 #x00070000) (#x2d2d #x011856e4) (#x36f7 #x06bc54f6)
   (#x39a7 #x008c2ada) (#x3de7 #x001f2000) (#x3f74 #x03985636) (#x3fcc #x021c5616)
   (#x4e05 #x001030b4) (#x5ff8 #x009c59f8) (#x60b5 #x019462f4) (#x629f #x00146c82)
   (#x6ee7 #x006f0000) (#x6f8c #x001c5014) (#x70c8 #xffffffff) (#x7562 #x010869e0)
   (#x784c #x02116266) (#x7977 #x010829c2) (#x7c66 #x00432000) (#x7ee6 #x006b2000)
   (#x7fad #x011c5096) (#x7ffe #x031c7480) (#x8e25 #x013e02f4) (#x909a #x008491e0)
   (#x9fa4 #xffffffff) (#xa4f4 #x0394aa74) (#xab76 #x23002040) (#xb777 #x073c55c6)
   (#xb877 #x00002942) (#xba4d #x0211a296) (#xbac8 #xffffffff) (#xbb23 #x031bbd8a)
   (#xbdfb #x038cbda2) (#xc047 #x03000fda) (#xccdb #x0284cda2) (#xda5e #x0210d880)
   (#xdbef #x069c03a2) (#xdc8c #xffffffff) (#xdda7 #x01f8a35a) (#xe4e6 #xffffffff)
   (#xe8be #x0204e080) (#xea0c #x0011e214) (#xece7 #x00cf0000) (#xee67 #x00e70000)
   (#xeece #x0f9406a0) (#xef66 #x00f30000) (#xf42a #x01011ca0) (#xfb72 #x03003fa8)
   (#xfce7 #x00cf2000)))
;; RS 0, DSZ 2, BR 0, SAT 1
(chk-compact #xe0024000
  '((#x072d #x01180a84) (#x08bb #x018405e2) (#x0a7d #x03910284) (#x0fcd #x021c3684)
   (#x19b9 #xffffffff) (#x1e05 #x001036d6) (#x1fad #x011c3686) (#x2027 #x00002a5a)
   (#x2e62 #x02102de0) (#x2ee7 #x002f0000) (#x4eed #x03143084) (#x589e #x02045d00)
   (#x5b6f #x031805a2) (#x5b95 #x009d42d6) (#x5db8 #x008c58f8) (#x5ed5 #x029430d6)
   (#x5eed #x03143086) (#x67f6 #xffffffff) (#x6d78 #x008869f8) (#x6d95 #x009c50f4)
   (#x6de7 #x005f0000) (#x6f2f #x030005d2) (#x6f66 #x00730000) (#x6fe6 #x007b0000)
   (#x7559 #x00887dfa) (#x7877 #x000029c2) (#x79ef #x018fe1a2) (#x7b0b #x001875e2)
   (#x7c67 #x00472000) (#x7fda #x029c7da0) (#x8377 #x033c35c4) (#x8b6e #x23000028)
   (#x8f83 #x039d8ca2) (#x9127 #x00080bda) (#x9ee2 #x029488e0) (#xa0da #x0284a820)
   (#xa439 #x0080affa) (#xabca #x021ca5e0) (#xad29 #x0008a8fa) (#xad67 #x00970000)
   (#xade6 #x009b0000) (#xb180 #x000cb278) (#xb5ed #x031caae6) (#xb9f6 #x018c2940)
   (#xbadc #x0295a206) (#xc69d #x0094ca84) (#xcc6e #x0000c000) (#xd077 #x003c33e6)
   (#xd087 #x03041fda) (#xd2d0 #x0294d278) (#xe0aa #x0104e820) (#xe242 #x0210e7c8)
   (#xed66 #x00d30000) (#xf077 #x003c53e6)))
;; RS 0, DSZ 4, BR 1, SAT 0
(chk-compact #xe0048000
  '((#x0fe6 #x03838000) (#x11f4 #x031c0376) (#x12a9 #xffffffff) (#x1340 #x02181078)
   (#x2ce7 #x000f0000) (#x2d67 #x00170000) (#x2f66 #x00330000) (#x2fe7 #x003f0000)
   (#x3862 #x00831808) (#x3f66 #x00332000) (#x3f67 #x00372000) (#x3fc8 #x001c3bf8)
   (#x4169 #xffffffff) (#x4669 #x00104a7a) (#x4cf5 #x039431f4) (#x4d24 #x01183144)
   (#x4d34 #x01983174) (#x5504 #x00184b46) (#x5c4d #x021031e6) (#x64fc #x03146b24)
   (#x6b40 #x021860f8) (#x6bbf #x021c6082) (#x6e58 #x00906bf8) (#x7d67 #x00572000)
   (#x7f67 #x00772000) (#x7ffc #x039c5066) (#x82e0 #x03148078) (#x8543 #x010889a2)
   (#x8805 #x001183c4) (#x8ca1 #x0107805a) (#x961f #x01109c82) (#x9705 #x00188af6)
   (#xa0a6 #x0004aa58) (#xaf66 #x00b30000) (#xbc43 #x0003a9a2) (#xbde7 #x009f2000)
   (#xc571 #x0388c05a) (#xc589 #x000ccf7a) (#xe40c #x0010eb64) (#xed5f #x0308e882)
   (#xede7 #x00df0000) (#xefe7 #x00ff0000) (#xf0f6 #xffffffff) (#xf84c #x0211e366)
   (#xffe6 #x00fb2000)))
;; RS 0, DSZ 6, BR 1, SAT 1
(chk-compact #xe006c000
  '((#x030e #x001806a0) (#x0d5d #x029837a4) (#x0ed7 #x0c1408f2) (#x13d7 #x001c18f2)
   (#x1514 #x00180b76) (#x18df #x02041902) (#x1964 #x03190346) (#x1c94 #x00943776)
   (#x1d8c #x001c3766) (#x1de5 #x031c37c6) (#x1e3d #x019037b6) (#x1f2d #x011837b6)
   (#x1fa5 #x011c37d6) (#x213c #x01182324) (#x2796 #x00bc08f0) (#x2c67 #x00070000)
   (#x2f75 #x039857d4) (#x339d #x009c23b6) (#x34bf #x01043102) (#x3c66 #x00032000)
   (#x3ce6 #x000b2000) (#x3ce7 #x000f2000) (#x4ba0 #x011c41f8) (#x4c09 #x00004afa)
   (#x4c0c #x00103164) (#x4edd #x029431b4) (#x4f89 #x001c4afa) (#x50b7 #x01045ab2)
   (#x53b7 #x011c5ab2) (#x58e7 #x008400da) (#x5e1c #x00903136) (#x67cc #x021c6b34)
   (#x6c66 #x00430000) (#x6ce7 #x004f0000) (#x6dc9 #x000c6bfa) (#x6e66 #x00630000)
   (#x6f85 #x001c51d4) (#x7057 #x018018f2) (#x7b74 #x03996356) (#x7c25 #x011051c6)
   (#x7c66 #x00432000) (#x7e75 #x039051d6) (#x7f66 #x00732000) (#x867e #x01108500)
   (#x97bc #x019c8b36) (#x9bb1 #x019c91fa) (#xa628 #x0010aff8) (#xa8d1 #x0284a1fa)
   (#xab3f #x0218a102) (#xac66 #x00830000) (#xb1b4 #x011ca376) (#xb3a6 #x001c2bd8)
   (#xb642 #x0212a8a0) (#xbce7 #x008f2000) (#xbebd #x01bea2e6) (#xbfe7 #x00bf2000)
   (#xc725 #x0118cbd4) (#xcd7e #x0308c500) (#xdb5c #x0299c336) (#xe335 #x0198e3d4)
   (#xec63 #x0000ede2) (#xec66 #x00c30000) (#xef66 #x00f30000) (#xf282 #x0016ff08)
   (#xf536 #x110017fc) (#xf7a5 #x011cebd6) (#xfc66 #x00c32000) (#xfce7 #x00cf2000)
   (#xfd66 #x00d32000) (#xff67 #x00f72000) (#xffe7 #x00ff2000)))
;; RS 1, DSZ 1, BR 0, SAT 0
(chk-compact #xe0090000
  '((#x0063 #x0842104a) (#x0762 #x0b5a0ce0) (#x0c44 #x0a103674) (#x109e #x08461c80)
   (#x1671 #x0bd1105a) (#x2291 #x08d6207a) (#x2c66 #x00030000) (#x2d66 #x00130000)
   (#x2e6c #x0b105624) (#x3468 #x00423a78) (#x3a00 #x085230f8) (#x3af7 #x0a802042)
   (#x3bf6 #x0b802040) (#x3dd5 #x0a9c56f6) (#x3e66 #x00232000) (#x3fe6 #x003b2000)
   (#x4265 #x0b1042b4) (#x4c6e #x00004000) (#x558b #x084c5ca2) (#x5f0c #x08183026)
   (#x67f9 #x00de6a7a) (#x68e6 #xd884a358) (#x6ce6 #x004b0000) (#x6d14 #x08985074)
   (#x6e66 #x00630000) (#x72a1 #x0956707a) (#x73ae #x09de71e0) (#x7f0c #x08185026)
   (#x804a #x0a4281e0) (#x805f #x08428882) (#x83e3 #x0a5e104a) (#x964d #x0a128aa6)
   (#x97d9 #x00de9dfa) (#x9b8d #x081d82a6) (#xa342 #x0b58a5c8) (#xa4a7 #x0894a35a)
   (#xa9ef #x298000aa) (#xb439 #x00c2bffa) (#xbc38 #x00c2b8f8) (#xbc67 #x00872000)
   (#xca6e #x3a000028) (#xd96a #x0b4ad5e0) (#xdb34 #x0999c236) (#xe2af #x0bd6e1e2)
   (#xe5cb #x0a4d0ca2) (#xe6a5 #x0916eab4) (#xece6 #x00cb0000) (#xece7 #x00cf0000)
   (#xee67 #x00e70000) (#xef67 #x00f70000) (#xfc67 #x00c72000) (#xfd67 #x00d72000)
   (#xff66 #x00f32000) (#xffe7 #x00ff2000)))
;; RS 1, DSZ 3, BR 0, SAT 1
(chk-compact #xe00b4000
  '((#x0e9b #x08d60da2) (#x1177 #x013c34f6) (#x11fb #x0bce1822) (#x12cb #x0a561822)
   (#x14be #x09461100) (#x1590 #x08cd1058) (#x162c #x09120a46) (#x1edc #x0a943646)
   (#x2f66 #x00330000) (#x2fe7 #x003f0000) (#x38ff #x0a463502) (#x3c66 #x00032000)
   (#x3ce6 #x000b2000) (#x3dcc #x0a1c5666) (#x3e66 #x00232000) (#x3f66 #x00332000)
   (#x3fe7 #x003f2000) (#x451f #x094a4d02) (#x4a77 #xda000042) (#x4a8d #x081542c4)
   (#x4ee5 #x0b1430d4) (#x5679 #x00d25a7a) (#x5699 #x00d65f7a) (#x58e7 #x08c400da)
   (#x5d68 #x004a59f8) (#x5ead #x091430c6) (#x6e31 #x09d3605a) (#x799f #x0a4e7d02)
   (#x7cec #x0b145066) (#x7d66 #x00532000) (#x7e66 #x00632000) (#x7ee7 #x006f2000)
   (#x7f1d #x089850c6) (#x885f #x0a428902) (#x88a3 #x08c58c8a) (#x8a72 #x0a003628)
   (#x94ec #x0b168a66) (#x9e14 #xffffffff) (#xace7 #x008f0000) (#xae69 #x0052a9fa)
   (#xaef7 #x07bebdc2) (#xbf66 #x00b32000) (#xc664 #x0b12ca54) (#xc867 #x3800a35a)
   (#xca6e #x3a000028) (#xe730 #x09d8e058) (#xed66 #x00d30000) (#xefe6 #x00fb0000)
   (#xfc66 #x00c32000) (#xfde7 #x00df2000) (#xfe66 #x00e32000) (#xfee7 #x00ef2000)))
;; RS 1, DSZ 5, BR 1, SAT 0
(chk-compact #xe00d8000
  '((#x0505 #x081a0bc4) (#x066c #x0b120a24) (#x1850 #x0ac210f8) (#x1d7c #x0b983726)
   (#x261e #x09522c80) (#x2c66 #x00030000) (#x2ce4 #x0b145744) (#x2ce7 #x000f0000)
   (#x2d2c #x09185764) (#x2e66 #x00230000) (#x2ee6 #x002b0000) (#x2f14 #x08985634)
   (#x2f67 #x00370000) (#x33be #x085e3080) (#x38be #x0a463080) (#x3a7e #x0a523480)
   (#x3ce7 #x000f2000) (#x3e67 #x00272000) (#x3efc #x0b945626) (#x3fe7 #x003f2000)
   (#x4555 #x0a1a4bf4) (#x5f84 #x081c3036) (#x62f7 #x02bc52e4) (#x65ff #x094e6482)
   (#x6c3c #x09905124) (#x6ce6 #x004b0000) (#x6fe7 #x007f0000) (#x72f7 #x02bc52e6)
   (#x73bd #x099c62a6) (#x745d #x0a126ba6) (#x7a6f #x0a53e1a2) (#x7c26 #x086ca358)
   (#x7cae #x08800dd0) (#x7f59 #x00da7bfa) (#x7f67 #x00772000) (#x8758 #x00da8df8)
   (#x8a10 #x08d280f8) (#x8ae7 #x2a80a35a) (#xb6e6 #xffffffff) (#xc735 #x099acab4)
   (#xd662 #x0a52c9e0) (#xd8ef #x06c403a2) (#xda37 #x0b52db32) (#xdd5e #x0b4ad880)
   (#xe50c #x081aeb64) (#xec7f #x0b42e482) (#xefe7 #x00ff0000) (#xfd67 #x00d72000)
   (#xffb6 #x1b801ffc)))
;; RS 1, DSZ 7, BR 1, SAT 1
(chk-compact #xe00fc000
  '((#x0e5c #x0a903644) (#x0e64 #x0b103654) (#x1588 #x004e1f78) (#x166d #x0b120ac6)
   (#x21f0 #x0bce2278) (#x2a66 #xca04a358) (#x2c94 #x08945774) (#x2db9 #x00ce28fa)
   (#x2dbe #x0b4e2100) (#x2ee7 #x002f0000) (#x2fe6 #x003b0000) (#x3866 #x0804a358)
   (#x3ee6 #x002b2000) (#x3ee7 #x002f2000) (#x3ffe #x0b5e3500) (#x45e2 #x09ce4ce0)
   (#x4f5f #x0b5a4902) (#x51fc #x0b1c4326) (#x5aee #x0ad405a0) (#x699f #x0a4e6d02)
   (#x6fe6 #x007b0000) (#x705f #x08427902) (#x7c7c #x0b905126) (#x7e90 #x08d77058)
   (#x9ab7 #x0a569b32) (#xa04d #x0a10a3e4) (#xaa77 #x2a002042) (#xadc2 #x09cda8a0)
   (#xafe7 #x00bf0000) (#xb2ec #x0b14a246) (#xbce7 #x008f2000) (#xbd62 #x094aa8e0)
   (#xbd99 #x00cebafa) (#xbf89 #x005ebafa) (#xbfe7 #x00bf2000) (#xc877 #x38000042)
   (#xd604 #x0812ca56) (#xdde0 #x0b4fd058) (#xe0b1 #x09c6e27a) (#xe2d5 #x0a94e2d4)
   (#xe519 #x00caef7a) (#xe658 #x00d2edf8) (#xec66 #x00c30000) (#xec67 #x00c70000)
   (#xede7 #x00df0000) (#xfa91 #x08d6f1fa) (#xfc67 #x00c72000) (#xff66 #x00f32000)))

;;; ---- Branches (figures F-17 to F-22, F-32), by hand: BR is 1 ----

(chk-compact #xe0008000
  (list (list #xa10a (c6x-encode :c674x 'bnop.s :src2 4 :src1 5))              ; BNOP .S1 4,5
        (list #x1fcb (c6x-encode :c674x 'bnop.s :src2 #xfff :src1 0 :s 1))     ; BNOP .S2 -1,0
        (list #xffca (c6x-encode :c674x 'bnop.s :src2 255 :src1 5))            ; BNOP .S1 255,5
        (list #x012a (c6x-encode :c674x 'bnop.s :creg 6 :src2 4 :src1 0))      ; [A0] BNOP .S1 4,0
        (list #x013b (c6x-encode :c674x 'bnop.s :creg 1 :z 1 :src2 4 :src1 0 :s 1)) ; [!B0] BNOP .S2 4,0
        (list #xffdb (c6x-encode :c674x 'callp.s :cst #x1fffff :s 1))          ; CALLP .S2 -1,B3
        (list #xa1ef (c6x-encode :c674x 'bnop.s.2 :src2 3 :src1 5))       ; BNOP .S2 B3,5
        (list #xa1ee #xFFFFFFFF)))                                            ; only .S2 has it

;;; ---- Fetch packets: header = 1110 layout PROT RS DSZ BR SAT p-bits ----

(defun half-cpu (header words &rest keys)
  "A machine at #x400 whose first fetch packet is WORDS, padded with 0, and the header."
  (apply #'new-cpu (append words (loop repeat (- 7 (length words)) collect 0) (list header)) keys))

;; MVK 1,A1 (.L1, then .D1) and ADD .L1 A1,A1,A2 in word 0.
(chk "p-bit 0: in turn"
     (let ((c (half-cpu #xe0200000 '(#x20a038e6) :regs '((1 10))))) (list (packets c 3) (regs c 1 2)))
     '((#x400 #x402 #x404) (1 2)))
(chk "p-bit 1: together"
     (let ((c (half-cpu #xe0200001 '(#x20a038f6) :regs '((1 10))))) (list (packets c 2) (regs c 1 2)))
     '((#x400 #x404) (1 20)))
;; A 32-bit instruction keeps its own p-bit: MV A1,A3 || MVK .L2 1,B1 (the low half of word 1).
(chk "32 bits beside 16"
     (let ((c (half-cpu #xe0400000 '(#x018406a1 #x20a038e7) :regs '((1 10)))))
       (list (packets c 2) (regs c 3 33)))
     '((#x400 #x406) (10 1)))
;; LDW *A4[0],A1; ADD A1,A1,A2: PROT puts four NOPs after the load.
(loop for (label header . want)
      in '(("PROT 1" #xe0300000 (#x400 nil nil nil nil #x402) (#x1234 #x2468))
           ("PROT 0" #xe0200000 (#x400 #x402 #x404 #x408 #x40c #x410) (#x1234 20)))
      do (chk label
              (let ((c (half-cpu header '(#x20a0001c) :regs '((1 10) (4 #x100)) :mem '((#x100 #x1234)))))
                (list (packets c 6) (regs c 1 2)))
              want))
;; The displacement counts halfwords from the fetch packet, in a 32-bit BNOP beside the header too.
(chk "BNOP .S1 4,5 in 16 bits"
     (packets (half-cpu #xe0208000 '(#x0000a10a)) 7) '(#x400 nil nil nil nil nil #x408))
(chk "BNOP .S1 6,5 in 32 bits"
     (packets (half-cpu #xe0400000 (list (c6x-encode :c674x 'bnop.s :src2 6 :src1 5))) 7)
     '(#x400 nil nil nil nil nil #x40c))
(chk "the header is stepped over" (packets (half-cpu #xe0000000 '()) 9)
     '(#x400 #x404 #x408 #x40c #x410 #x414 #x418 #x420 #x424))
(chk "a branch to the header stops"
     (let ((c (half-cpu #xe0000000 (list (c6x-encode :c674x 'bnop.s :src2 14 :src1 5)))))
       (packets c 8) (c6x-stop c))
     2)

(summary "c6x_compact")
