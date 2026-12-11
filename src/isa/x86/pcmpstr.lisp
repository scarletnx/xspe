;;;; pcmpstr.lisp - x86-64 PCMPESTRI, PCMPESTRM, PCMPISTRI, PCMPISTRM and their VEX forms (SSE4.2)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Their pages have no Operation section (sdmgen leaves them unread, the
;;;; legacy rows unread too); the operation is [SDM]'s (325383-093US, Vol. 2B)
;;;; section 4.1, "Imm8 Control Byte Operation for PCMPESTRI / PCMPESTRM /
;;;; PCMPISTRI / PCMPISTRM", in words:
;;;;
;;;;   imm8 [1:0] the elements: unsigned bytes, unsigned words, signed bytes,
;;;;   signed words (16 or 8 of them). [3:2] the aggregation of BoolRes[i,j],
;;;;   xmm1's element i against xmm2/m128's element j: equal any (IntRes1[j]
;;;;   = OR over i of xmm2[j] = xmm1[i]), ranges (OR over the pairs i, i+1 of
;;;;   xmm1[i] <= xmm2[j] <= xmm1[i+1]), equal each (xmm1[j] = xmm2[j]),
;;;;   equal ordered (IntRes1[j] = AND over k of xmm1[k] = xmm2[j+k]); where
;;;;   an element is past its string's length, BoolRes is forced (Table 4-7):
;;;;   both past, true for equal each and ordered; xmm1's only, true for equal
;;;;   ordered; xmm2's only, false. [5:4] the polarity: IntRes2 = IntRes1,
;;;;   its complement, or (11) its complement at xmm2's valid elements only.
;;;;   [6] the index's end (0 the least significant set bit, 1 the most;
;;;;   none set: the element count) into ECX, or the mask's form in XMM0 (0
;;;;   the bits, zero-extended; 1 each bit made its element's all ones).
;;;;
;;;; The lengths: implicit (I) the index of the first zero element, explicit
;;;; (E) the absolute value of the length register, saturated to the count:
;;;; "The input length register is EAX/RAX (for xmm1) or EDX/RDX (for
;;;; xmm2/m128) ... The length of each input is interpreted as being the
;;;; absolute-value of the value in the length register. The absolute-value
;;;; computation saturates to 16 (for bytes) and 8 (for words) ... when the
;;;; value in the length register is greater than 16 (8) or less than -16
;;;; (-8)" (the PCMPESTRI and PCMPESTRM pages, Description; the page says
;;;; "based on the value of imm8[bit3]", section 4.1.2 puts the element size
;;;; in imm8 [0], which this follows). Their "Effective Operand Size" tables
;;;; name the length registers EAX and EDX in 16, 32 and 64-bit modes, RAX and
;;;; RDX in "64 bit + REX.W": the REX.W forms below (66 REX.W 0F 3A 61/60) read
;;;; all 64 bits. The VEX forms' rows name no W; VEX.W1 reads 64-bit RAX and RDX
;;;; like REX.W, while VEX.W0 reads 32-bit EAX and EDX (verified on x86-64
;;;; hardware for both VPCMPESTRI and VPCMPESTRM). The flags: CF IntRes2
;;;; /= 0, ZF xmm2's length short of the count, SF xmm1's, OF IntRes2 bit 0,
;;;; AF and PF 0.

(in-package :isa.x86)

;; helper functions x86-pcmpstr-* live in pcmpstr-ops.lisp (loaded before gen/avx.lisp)
;; the forms: I or E (the lengths), I or M (the result); A xmm1, B xmm2/m128, IMM the control byte
(macrolet ((defpcmpstr (name opcode asm page cpuid explicit index &optional (wide 0))
             `(defx86 ,name ,opcode
                ((dest :reg vec 128 :r) (src1 :rm vec 128 :r :mem 128) (src2 :imm imm 8 :r)
                 ,@(unless index '((res :fixed vec 128 :w :fixed 0))))
                (:asm ,asm) (:page ,page) (:vlen 128) (:cpuid ,@cpuid)
                (let ((la 0) (lb 0) (r 0))
                  (setq la ,(if explicit (list 'x86-pcmpstr-explicit 'rax 'src2 wide) '(x86-pcmpstr-implicit dest src2))
                        lb ,(if explicit (list 'x86-pcmpstr-explicit 'rdx 'src2 wide) '(x86-pcmpstr-implicit src1 src2)))
                  (setq r (x86-pcmpstr dest src1 la lb src2))
                  ,(if index
                       '(setq rcx (x86-pcmpstr-index r src2))
                       '(setq res (x86-pcmpstr-mask r src2)))
                  (setq cf (if (= r 0) 0 1)
                        zf (if (< lb (if (logbitp 0 src2) 8 16)) 1 0)
                        sf (if (< la (if (logbitp 0 src2) 8 16)) 1 0)
                        of (logand r 1) af 0 pf 0)))))
  (defpcmpstr pcmpestri.xmm.xmm/m128.imm8 "66 0F 3A 61 /r ib" "PCMPESTRI xmm1, xmm2/m128, imm8" "PCMPESTRI" (:sse4-2) t t)
  (defpcmpstr pcmpestrm.xmm.xmm/m128.imm8 "66 0F 3A 60 /r ib" "PCMPESTRM xmm1, xmm2/m128, imm8" "PCMPESTRM" (:sse4-2) t nil)
  (defpcmpstr pcmpistri.xmm.xmm/m128.imm8 "66 0F 3A 63 /r ib" "PCMPISTRI xmm1, xmm2/m128, imm8" "PCMPISTRI" (:sse4-2) nil t)
  (defpcmpstr pcmpistrm.xmm.xmm/m128.imm8 "66 0F 3A 62 /r ib" "PCMPISTRM xmm1, xmm2/m128, imm8" "PCMPISTRM" (:sse4-2) nil nil)
  (defpcmpstr vpcmpestri.xmm.xmm/m128.imm8 "VEX.128.66.0F3A 61 /r ib" "VPCMPESTRI xmm1, xmm2/m128, imm8" "PCMPESTRI" (:avx) t t)
  (defpcmpstr vpcmpestrm.xmm.xmm/m128.imm8 "VEX.128.66.0F3A 60 /r ib" "VPCMPESTRM xmm1, xmm2/m128, imm8" "PCMPESTRM" (:avx) t nil)
  (defpcmpstr vpcmpistri.xmm.xmm/m128.imm8 "VEX.128.66.0F3A.WIG 63 /r ib" "VPCMPISTRI xmm1, xmm2/m128, imm8" "PCMPISTRI" (:avx) nil t)
  (defpcmpstr vpcmpistrm.xmm.xmm/m128.imm8 "VEX.128.66.0F3A.WIG 62 /r ib" "VPCMPISTRM xmm1, xmm2/m128, imm8" "PCMPISTRM" (:avx) nil nil)
  ;; "64 bit + REX.W": the lengths in RAX and RDX
  (defpcmpstr pcmpestri.xmm.xmm/m128.imm8~2 "66 REX.W 0F 3A 61 /r ib" "PCMPESTRI xmm1, xmm2/m128, imm8" "PCMPESTRI" (:sse4-2) t t 1)
  (defpcmpstr pcmpestrm.xmm.xmm/m128.imm8~2 "66 REX.W 0F 3A 60 /r ib" "PCMPESTRM xmm1, xmm2/m128, imm8" "PCMPESTRM" (:sse4-2) t nil 1)
  (defpcmpstr vpcmpestri.xmm.xmm/m128.imm8~2 "VEX.128.66.0F3A.W1 61 /r ib" "VPCMPESTRI xmm1, xmm2/m128, imm8" "PCMPESTRI" (:avx) t t 1)
  (defpcmpstr vpcmpestrm.xmm.xmm/m128.imm8~2 "VEX.128.66.0F3A.W1 60 /r ib" "VPCMPESTRM xmm1, xmm2/m128, imm8" "PCMPESTRM" (:avx) t nil 1))
