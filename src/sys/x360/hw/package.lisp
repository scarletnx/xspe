;;;; package.lisp - the SYS.X360.HW package: Xbox 360 full-system hardware (LLE).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Full-system hardware description of the Xbox 360 for XSPE_MODE=lle:
;;;;   - Motherboard revision models (model/*.lisp, :family x360hw :role :machine):
;;;;     Xenon, Zephyr, Falcon, Jasper, Trinity and Corona
;;;;   - Tri-core / 6-thread Xenon CPU over PowerISA 2.02 Book III :oea64 (cpu.lisp)
;;;;   - Xenon Interrupt Controller (iic.lisp)
;;;;   - On-die 1BL ROM, 64 KiB secure SRAM, eFuses, Security Engine & BIU/POST (sec.lisp)
;;;;   - PCIe root complex, host bridge, PCI config space & IRQ routing (pci.lisp)
;;;;   - System Management Controller (SMC) FIFO, UART, RTC & ANA/HANA I2C (smc.lisp)
;;;;   - Secure Flash Controller (SFCX) & NAND flash (sfcx.lisp)
;;;;   - SATA-I ODD (ATAPI) and HDD (ATA) controllers (sata.lisp)
;;;;   - Dual OHCI + EHCI USB host controllers via src/dev/usb/{ohci,ehci} (usb.lisp)
;;;;   - Xenon Fast Ethernet adapter (enet.lisp)
;;;;   - Audio controller & XMA hardware decoder (audio.lisp)
;;;;   - Xenos (ATI R500) GPU MMIO, PM4 CP ring buffer, eDRAM & ANA/HANA scan-out (xgpu.lisp)
;;;;   - 64-bit physical address map (mem.lisp) and boot chain / payload loader (boot.lisp)

(defpackage :sys.x360.hw
  (:use :cl :core :lib :isa.ppc)
  (:export
    ;; params.lisp
    #:+cpu-hz+ #:+tb-hz+ #:+ram-size+ #:+edram-size+ #:+edram-pa+ #:+threads+
    #:*ticks* #:*insns* #:*pc-now* #:*hw-stop* #:*exit-code*
    #:hw-rev-board-id #:hw-rev-smc-major #:hw-rev-smc-minor #:hw-rev-has-hdmi
    #:hw-rev-nand-mb #:hw-rev-big-block #:hw-rev-has-emmc #:hw-rev-integrated-hana
    #:hw-rev-sb-rev #:hw-rev-xenos-rev #:hw-rev-cb-ver #:hw-rev-select
    ;; sec.lisp
    #:+rom-base+ #:+rom-size+ #:+sram-base+ #:+sram-size+
    #:*rom-loaded* #:*post-code* #:*post-count*
    #:sec-reset #:sec-load-1bl #:sec-load-fuses #:sec-set-cpukey
    #:rom-read #:rom-write #:sram-read #:sram-write
    #:sec-read #:sec-write #:biu-read #:biu-write #:say-sec
    ;; iic.lisp
    #:+prio-ipi-4+ #:+prio-ipi-3+ #:+prio-smm+ #:+prio-sfcx+
    #:+prio-sata-hdd+ #:+prio-sata-cdrom+ #:+prio-ohci-0+ #:+prio-ehci-0+
    #:+prio-ohci-1+ #:+prio-ehci-1+ #:+prio-xma+ #:+prio-audio+
    #:+prio-enet+ #:+prio-xps+ #:+prio-graphics+ #:+prio-profiler+
    #:+prio-biu+ #:+prio-ioc+ #:+prio-fsb+ #:+prio-ipi-2+
    #:+prio-clock+ #:+prio-ipi-1+ #:+prio-none+
    #:iic-reset #:iic-raise #:iic-clear #:iic-signal #:iic-read #:iic-write #:say-iic
    ;; pci.lisp
    #:pci-reset #:pci-cfg-read #:pci-cfg-write #:pci-root-read #:pci-root-write
    #:pci-bridge-read #:pci-bridge-write #:pci-raise-irq #:pci-lower-irq #:say-pci
    ;; smc.lisp
    #:*smc-power-off* #:*smc-reset-req*
    #:smc-reset #:smc-tick #:smc-read #:smc-write #:smc-uart-flush #:say-smc
    ;; sfcx.lisp
    #:*nand-loaded* #:*nand-bytes* #:*nand-cb-off* #:*nand-cb-ver*
    #:sfcx-reset #:sfcx-load-nand #:sfcx-mmio-read #:sfcx-mmio-write
    #:sfcx-flash-read #:sfcx-flash-write #:say-sfcx
    ;; sata.lisp
    #:sata-reset #:sata-attach-hdd #:sata-attach-odd
    #:sata-odd-read #:sata-odd-write #:sata-hdd-read #:sata-hdd-write #:say-sata
    ;; usb.lisp
    #:usb-reset #:usb-tick
    #:usb-ohci0-read #:usb-ohci0-write #:usb-ehci0-read #:usb-ehci0-write
    #:usb-ohci1-read #:usb-ohci1-write #:usb-ehci1-read #:usb-ehci1-write #:say-usb
    ;; enet.lisp
    #:enet-reset #:enet-read #:enet-write #:say-enet
    ;; audio.lisp
    #:audio-reset #:audio-read #:audio-write #:xma-read #:xma-write #:say-audio
    ;; xgpu.lisp
    #:*xgpu-fb-addr* #:*xgpu-fb-w* #:*xgpu-fb-h* #:*xgpu-fb-pitch* #:*xgpu-fb-enabled*
    #:*xgpu-vbl-count* #:*xgpu-cp-packets*
    #:xgpu-reset #:xgpu-vsync #:xgpu-read #:xgpu-write
    #:ana-read-reg #:ana-write-reg
    #:xgpu-size #:xgpu-pixel #:xgpu-frame-hash #:say-xgpu
    ;; mem.lisp
    #:*unassigned* #:phys-read #:phys-write #:mem-reset #:say-unassigned
    ;; cpu.lisp
    #:+cpu-go+ #:+cpu-stop+ #:+cpu-exit+
    #:*threads* #:*running* #:*faults* #:*intrs*
    #:cpu-reset #:cpu-run #:say-cpu
    ;; boot.lisp
    #:*opt-1bl* #:*opt-nand* #:*opt-fuses* #:*opt-hdd* #:*opt-odd* #:*opt-elf*
    #:*boot-mode* #:boot-system #:say-boot))

(in-package :sys.x360.hw)

(define-model-family x360hw :role :machine)
