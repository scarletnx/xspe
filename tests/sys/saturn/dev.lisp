;;;; dev.lisp - unit tests for Saturn dual SH-2, SH7604 DIVU/FRT, SCU DMA/IRQ, SMPC and VDP1/VDP2.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.saturn)

(defparameter *fail* 0)
(defun chk (name got want)
  (when (/= got want)
    (setq *fail* (+ *fail* 1))
    (format t "FAIL ~A: got ~8,'0X want ~8,'0X~%" name got want)))

(defun run-dev-tests ()
  (saturn-reset)
  ;; 1. WRAM-H, WRAM-L and cache-through mirror (0x2600xxxx <-> 0x0600xxxx)
  (sat-write32 #x26005000 #xCAFEBABE)
  (chk "wramh-mirror" (sat-read32 #x06005000) #xCAFEBABE)
  (sat-write32 #x20201000 #x12345678)
  (chk "wraml-mirror" (sat-read32 #x00201000) #x12345678)

  ;; 2. SH7604 Hardware Divider (100 / 7 = 14 rem 2)
  (sat-write32 #xFFFFFF00 7)
  (sat-write32 #xFFFFFF04 100)
  (chk "divu-quot" (sat-read32 #xFFFFFF14) 14)
  (chk "divu-rem"  (sat-read32 #xFFFFFF10) 2)

  ;; 3. SMPC SSHON / SSHOFF / INTBACK and MINIT/SINIT FRT doorbells
  (chk "ssh2-off-init" *ssh2-on* 0)
  (sat-write32 #x00000000 #x06006000)
  (sat-write32 #x00000004 #x060FC000)
  (sat-write8 #x2010001F #x02)          ; SSHON
  (chk "ssh2-on" *ssh2-on* 1)
  (chk "ssh2-pc" (sh-pc *ssh2*) #x06006000)
  (sat-write16 #x21000000 #x1234)       ; MINIT -> Slave FRT FTCSR bit 7
  (setq *active-sh2* 1)
  (chk "slave-frt-flag" (logand (sat-read8 #xFFFFFE11) #x80) #x80)
  (setq *active-sh2* 0)
  (sat-write8 #x2010001F #x03)          ; SSHOFF
  (chk "ssh2-off" *ssh2-on* 0)
  (setq *smpc-pad1* #xBEEF)
  (sat-write8 #x2010001F #x10)          ; INTBACK
  (chk "smpc-pad-hi" (sat-read8 #x20100035) #xBE) ; OREG10
  (chk "smpc-pad-lo" (sat-read8 #x20100037) #xEF) ; OREG11

  ;; 4. SCU DMA Channel 0 synchronous transfer + SCU VER
  (chk "scu-ver" (sat-read32 #x25FE00C8) 4)
  (sat-write32 #x06010000 #x11223344)
  (sat-write32 #x06010004 #x55667788)
  (sat-write32 #x25FE0000 #x06010000)   ; D0R
  (sat-write32 #x25FE0004 #x05C00000)   ; D0W (VDP1 VRAM)
  (sat-write32 #x25FE0008 8)            ; D0C
  (sat-write32 #x25FE000C #x00000102)   ; D0AD (+4/+4)
  (sat-write32 #x25FE0010 #x00000101)   ; D0EN: enable + start
  (chk "dma-w0" (sat-read32 #x05C00000) #x11223344)
  (chk "dma-w1" (sat-read32 #x05C00004) #x55667788)
  (chk "dma-cnt" *scu-dma-count* 1)

  ;; 5. VDP2 Back Screen + VDP1 Polygon compositing
  (sat-write16 #x05E00000 #xFC00)       ; pure blue BGR555 at VDP2 VRAM 0
  (sat-write16 #x25F800AC 0)            ; BKTAU
  (sat-write16 #x25F800AE 0)            ; BKTAL
  (sat-write16 #x25F80000 #x8000)       ; TVMD: DISP=1, 320x224
  ;; VDP1 command 0: System Clip (0,0)-(319,223)
  (sat-write16 #x05C00000 #x0009)
  (sat-write16 #x05C00014 319)
  (sat-write16 #x05C00016 223)
  ;; VDP1 command 1: Red Polygon (#x801F) at (10,10)-(30,30)
  (sat-write16 #x05C00020 #x0004)
  (sat-write16 #x05C00026 #x801F)
  (sat-write16 #x05C0002C 10) (sat-write16 #x05C0002E 10)
  (sat-write16 #x05C00030 30) (sat-write16 #x05C00032 10)
  (sat-write16 #x05C00034 30) (sat-write16 #x05C00036 30)
  (sat-write16 #x05C00038 10) (sat-write16 #x05C0003A 30)
  ;; VDP1 command 2: End of Command List
  (sat-write16 #x05C00040 #x8000)
  (sat-write16 #x25D00004 1)            ; PTMR=1 trigger
  (vdp2-render-frame)
  (chk "vdp2-bg-blue" (screen-pixel 0 0) #x0000FF)
  (chk "vdp1-poly-red" (screen-pixel 20 20) #xFF0000)
  (chk "vdp1-edsr" (logand (sat-read16 #x25D00010) 2) 2)

  ;; 6. The same sprite is an end marker with bit 15 set. Only the second list draws it.
  (sat-write16 #x05C00000 #x8000)
  (sat-write16 #x05C00004 #x0028)       ; 16-bit dots
  (sat-write16 #x05C00008 #x0020)       ; texture at byte 0x100
  (sat-write16 #x05C0000A #x0101)       ; eight dots, one row
  (sat-write16 #x05C0000C 0)
  (sat-write16 #x05C0000E 0)
  (sat-write16 #x05C00020 #x8000)
  (sat-write16 #x05C00100 #x83E0)
  (sat-write16 #x25D00006 #x801F)
  (sat-write16 #x25D00004 1)
  (chk "end-skips-sprite" (sat-read16 #x05C80000) #x801F)
  (chk "end-count" *vdp1-cmds-run* 2)
  (sat-write16 #x05C00000 0)
  (sat-write16 #x25D00004 1)
  (chk "normal-sprite" (sat-read16 #x05C80000) #x83E0)
  (chk "sprite-count" *vdp1-cmds-run* 3)
  (chk "unmapped-zero" (wrap 32 *sat-unmapped*) 0)

  (format t "saturn_dev: ~D failures~%" *fail*))

(run-dev-tests)
