;;;; package.lisp - the DEV.SOC.SPG290 package: Sunplus SPG290 (S+core7) SoC peripheral blocks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.soc.spg290
  (:use :cl :core :lib :dev)
  (:export
    ;; System clock / PLL / MIU / Watchdog (sysclk.lisp)
    #:+spg-cpu-hz+ #:+spg-ntsc-hz+ #:+spg-pal-hz+
    #:spg-clk #:make-spg-clk #:sclk-reset #:sclk-tick #:sclk-read #:sclk-write
    #:sclk-pll-ctrl #:sclk-wdt-irq-p
    #:spg-miu #:make-spg-miu #:smiu-reset #:smiu-read #:smiu-write
    ;; 64-source Interrupt Controller (intc.lisp)
    #:+spg-irq-none+ #:+spg-irq-ppu-vblank+ #:+spg-irq-ppu-hblank+
    #:+spg-irq-spu-ch+ #:+spg-irq-timer0+ #:+spg-irq-dma+
    #:+spg-irq-uart+ #:+spg-irq-spi+ #:+spg-irq-i2c+
    #:+spg-irq-gpio+ #:+spg-irq-cdide+ #:+spg-irq-wdt+ #:+spg-irq-spu-fifo+
    #:spg-intc #:make-spg-intc #:sintc-reset #:sintc-read #:sintc-write
    #:sintc-raise #:sintc-lower #:sintc-set-line #:sintc-pending-vec #:sintc-irq-active-p
    ;; Timers (timer.lisp)
    #:+spg-timer-count+
    #:spg-timer #:make-spg-timer #:stmr-reset #:stmr-tick #:stmr-read #:stmr-write
    ;; GPIO & HyperScan dual serial controllers (gpio.lisp)
    #:+spg-gpio-ports+
    #:+hs-btn-up+ #:+hs-btn-down+ #:+hs-btn-left+ #:+hs-btn-right+
    #:+hs-btn-green+ #:+hs-btn-yellow+ #:+hs-btn-red+ #:+hs-btn-blue+
    #:+hs-btn-l1+ #:+hs-btn-l2+ #:+hs-btn-r1+ #:+hs-btn-r2+
    #:+hs-btn-start+ #:+hs-btn-select+
    #:spg-gpio #:make-spg-gpio #:sgpio-reset #:sgpio-read #:sgpio-write
    #:sgpio-set-pad #:sgpio-set-input-pin #:sgpio-pad-buttons #:sgpio-pad-axes
    ;; UART, SPI & I2C serial controllers (serial.lisp)
    #:spg-uart #:make-spg-uart #:suart-reset #:suart-read #:suart-write
    #:suart-rx-push #:suart-tx-count
    #:spg-spi #:make-spg-spi #:sspi-reset #:sspi-read #:sspi-write #:sspi-set-rx-byte
    #:spg-i2c #:make-spg-i2c #:si2c-reset #:si2c-read #:si2c-write
    #:si2c-slave-addr #:si2c-tx-byte #:si2c-tx-ready #:si2c-rx-byte #:si2c-cmd-event
    #:si2c-clear-event #:si2c-push-rx #:si2c-ack
    ;; APBDMA / Buffer Controller (dma.lisp)
    #:+spg-dma-channels+
    #:spg-dma #:make-spg-dma #:sdma-reset #:sdma-read #:sdma-write
    #:sdma-take-pending #:sdma-ch-src #:sdma-ch-dst #:sdma-ch-len #:sdma-ch-ctrl
    #:sdma-complete
    ;; CD-ROM / IDE / ATAPI Controller (cdide.lisp)
    #:spg-cdide #:make-spg-cdide #:scd-reset #:scd-read #:scd-write
    #:scd-attach-iso #:scd-attached-p #:scd-sector-buf #:scd-sector-lba
    #:scd-dma-pending-p #:scd-dma-dst #:scd-dma-len #:scd-dma-done
    ;; PPU / TV Encoder / Display Controller (ppu.lisp)
    #:+spg-max-w+ #:+spg-max-h+ #:+spg-max-sprites+
    #:+spg-fmt-rgb555+ #:+spg-fmt-rgb565+ #:+spg-fmt-yuv422+
    #:spg-ppu #:make-spg-ppu #:sppu-reset
    #:sppu-read #:sppu-write #:stve-read #:stve-write #:slcd-read #:slcd-write
    #:sppu-width #:sppu-height #:sppu-fb-addr #:sppu-fb-stride #:sppu-fb-fmt #:sppu-fb-enable
    #:sppu-pal-mode-p #:sppu-scanline #:sppu-set-scanline #:sppu-vblank-pulse
    #:sppu-frame-buf #:sppu-pixel #:sppu-begin-frame #:sppu-put-pixel
    #:sppu-rgb555-to-rgb888 #:sppu-rgb565-to-rgb888 #:sppu-yuv-to-rgb888
    #:sppu-bg-en #:sppu-bg-base #:sppu-bg-tbase #:sppu-bg-scroll-x #:sppu-bg-scroll-y #:sppu-bg-ctrl
    #:sppu-spr-en #:sppu-spr-ctrl #:sppu-spr-attr #:sppu-palette
    ;; SPU 16-channel PCM/ADPCM + DAC FIFO (spu.lisp)
    #:+spg-spu-channels+ #:+spg-spu-fifo-size+ #:+spg-spu-rate+
    #:spg-spu #:make-spg-spu #:sspu-reset #:sspu-read #:sspu-write
    #:sspu-fifo-push #:sspu-ch-en #:sspu-ch-enable-mask #:sspu-ch-addr #:sspu-ch-mode
    #:sspu-ch-phase #:sspu-ch-step #:sspu-ch-loop #:sspu-ch-end
    #:sspu-ch-vol-l #:sspu-ch-vol-r #:sspu-ch-adpcm-pred #:sspu-ch-adpcm-idx
    #:sspu-adpcm-step #:sspu-mix-sample-l #:sspu-mix-sample-r
    ;; Composed SPG290 SoC container (soc.lisp)
    #:spg290-soc #:make-spg290-soc
    #:spg-clk-dev #:spg-miu-dev #:spg-intc-dev #:spg-timer-dev
    #:spg-gpio-dev #:spg-uart-dev #:spg-spi-dev #:spg-i2c-dev
    #:spg-dma-dev #:spg-cdide-dev #:spg-ppu-dev #:spg-spu-dev
    #:spg290-reset #:spg290-tick #:spg290-sync-irqs))
