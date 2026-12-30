;;;; package.lisp - the SYS.SATURN package: dual SH-2, SCU, SMPC, CD Block, BIOS HLE, VDP1/VDP2 and loader.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.saturn
  (:use :cl :core :lib :isa.sh :isa.m68k :isa.satvdp)
  (:export
    ;; CPUs and clock (sched.lisp, loop.lisp)
    #:*msh2* #:*ssh2* #:*active-sh2* #:*ssh2-on*
    #:*now* #:*insns* #:*frames* #:*scanline* #:*frame-limit* #:*insn-limit* #:*saturn-stop*
    #:+cpu-hz+ #:+line-cycles+ #:+lines-per-frame+
    #:saturn-clock-usec #:saturn-reset #:saturn-step #:saturn-run-frame #:saturn-run
    ;; memory backing addresses (sched.lisp, bus.lisp)
    #:+bios-base+ #:+wraml-base+ #:+wramh-base+ #:+vdp1-vram+ #:+vdp1-fb+ #:+vdp1-fb-disp+
    #:+vdp2-vram+ #:+vdp2-cram+ #:+scsp-ram+ #:+bup-ram+ #:+cdb-buf+
    #:sat-read8 #:sat-read16 #:sat-read32 #:sat-write8 #:sat-write16 #:sat-write32
    #:sat-peek32 #:*sat-unmapped* #:*sh-dmac-count*
    ;; SCU, SCU DSP & SMPC (scu.lisp, scudsp.lisp)
    #:*scu-ist* #:*scu-ims* #:*scu-dma-count* #:*smpc-pad1* #:*smpc-pad1-analog*
    #:scu-raise-irq #:scu-read32 #:scu-write32 #:smpc-read8 #:smpc-write8
    #:*dsp-insns* #:*dsp-ex* #:*dsp-ep* #:*dsp-ac* #:*dsp-p* #:*dsp-alu*
    #:scudsp-reset #:scudsp-step #:scudsp-run
    ;; SCSP & M68EC000 (scsp.lisp)
    #:*m68k* #:*m68k-insns* #:*scsp-scieb* #:*scsp-scipd* #:*scsp-mcieb* #:*scsp-mcipd*
    #:*scsp-dma-cnt* #:*scsp-sample-cnt* #:*scsp-last-l* #:*scsp-last-r* #:*audio-on*
    #:scsp-reset #:scsp-read8 #:scsp-read16 #:scsp-write8 #:scsp-write16
    #:scsp-snd-on #:scsp-snd-off #:scsp-scanline #:scsp-tick-sample
    #:scsp-cdda-push #:scsp-cdda-clear
    ;; CD Block (cdblock.lisp)
    #:*cdb-hirq* #:*cdb-hirqmask* #:*cdb-cr1* #:*cdb-cr2* #:*cdb-cr3* #:*cdb-cr4*
    #:*cdb-cmds-run* #:*cdb-free-blocks* #:*cdb-status*
    #:cdb-reset #:cdb-disc-inserted #:cdb-read16 #:cdb-write16 #:cdb-tick
    ;; HLE BIOS (bios.lisp)
    #:*bios-loaded* #:*bios-calls* #:bios-install-hle #:saturn-bios-call
    ;; VDP1 / VDP2 & picture (vdp.lisp, present.lisp)
    #:*screen-w* #:*screen-h* #:*vdp1-cmds-run* #:*vdp1-swaps* #:*vdp2-tvmd*
    #:vdp1-vblank-in #:vdp1-vblank-out
    #:saturn-size #:screen-pixel #:saturn-frame-hash #:saturn-show #:saturn-frame #:*hash-every*
    ;; concplan stream units (units.lisp, runs.lisp)
    #:saturn-units-start #:saturn-units-sync #:saturn-units-reset
    #:saturn-vdp-sync-all #:saturn-scsp-sync-all
    ;; loader (loader.lisp)
    #:*sat-entry* #:*sat-load-addr* #:*sat-image-kind*
    #:saturn-load-bytes #:saturn-load-bios #:saturn-load-file #:saturn-boot))
