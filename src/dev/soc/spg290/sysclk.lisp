;;;; sysclk.lisp - Sunplus SPG290 System Control / PLL / Clock Gating, Watchdog, and MIU.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from MAME (`spg29x.cpp` [MAME]) and Sunplus SPG290 / SPCE3200
;;;; memory map documentation:
;;;;   - Clock Controller (`0x88210000` / phys `0x08210000`): 27 MHz XTAL -> 108 MHz
;;;;     S+core7 CPU PLL, bus/peripheral clock dividers, clock-gating enables, soft reset,
;;;;     and Watchdog Timer (WDT). Exact internal register offsets *(unverified)*.
;;;;   - Memory Interface Unit / MIU (`0x88070000` / phys `0x08070000`): SDRAM and NOR
;;;;     Flash timing/config, plus MIU status at `+005Ch` (`0x07005C` in [MAME]).

(in-package :dev.soc.spg290)

(defconstant +spg-cpu-hz+  108000000)        ; 108 MHz S+core7 CPU clock [MAME]
(defconstant +spg-ntsc-hz+ 60)               ; NTSC nominal frame rate
(defconstant +spg-pal-hz+  50)               ; PAL nominal frame rate

;;; ---- Clock / PLL / System Control & Watchdog (0x08210000, 64 KiB) ----------

(defstruct (spg-clk (:include dev) (:conc-name sclk-))
  (pll-ctrl   #x00000401 :type u32)          ; bit 0 = PLL lock/enable, mult = 4x 27 MHz = 108 MHz
  (sys-div    #x00000000 :type u32)          ; CPU / AHB / APB clock dividers
  (clk-en0    #xFFFFFFFF :type u32)          ; peripheral clock gate mask 0 (all enabled)
  (clk-en1    #xFFFFFFFF :type u32)          ; peripheral clock gate mask 1 (all enabled)
  (reset-ctrl #x00000000 :type u32)          ; peripheral soft-reset bits
  (reset-sts  #x00000001 :type u32)          ; bit 0 = power-on reset flag
  (sys-cfg    #x00290001 :type u32)          ; chip/boot strap ID (SPG290 rev 1 *(unverified)*)
  (wdt-ctrl   #x00000000 :type u32)          ; bit 0 = enable, bit 1 = irq-en, bit 2 = reset-en
  (wdt-reload #x00FFFFFF :type u32)
  (wdt-count  #x00FFFFFF :type u32)
  (wdt-sts    #x00000000 :type u32))         ; bit 0 = timeout expired (W1C)

(defun sclk-reset (c)
  (declare (type spg-clk c))
  (dev-reset c)
  (setf (sclk-pll-ctrl c)   #x00000401
        (sclk-sys-div c)    #x00000000
        (sclk-clk-en0 c)    #xFFFFFFFF
        (sclk-clk-en1 c)    #xFFFFFFFF
        (sclk-reset-ctrl c) #x00000000
        (sclk-reset-sts c)  #x00000001
        (sclk-sys-cfg c)    #x00290001
        (sclk-wdt-ctrl c)   #x00000000
        (sclk-wdt-reload c) #x00FFFFFF
        (sclk-wdt-count c)  #x00FFFFFF
        (sclk-wdt-sts c)    #x00000000)
  nil)

(defun sclk-wdt-irq-p (c)
  (declare (type spg-clk c))
  (if (and (logbitp 0 (sclk-wdt-sts c)) (logbitp 1 (sclk-wdt-ctrl c))) 1 0))

(defun spg-reloaded-count (period elapsed)
  "Count after expiry and ELAPSED further ticks, including any full periods."
  (declare (type u32 period elapsed))
  (- period (mod elapsed period)))

(defun sclk-tick (c cycles)
  "Advance the SPG290 Watchdog Timer by CYCLES CPU clocks."
  (declare (type spg-clk c) (type u32 cycles))
  (when (logbitp 0 (sclk-wdt-ctrl c))
    (let ((cnt (sclk-wdt-count c)))
      (declare (type u32 cnt))
      (if (<= cnt cycles)
          (progn
            (setf (sclk-wdt-count c)
                  (spg-reloaded-count (if (= (sclk-wdt-reload c) 0) #x00FFFFFF (sclk-wdt-reload c))
                                      (- cycles cnt))
                  (sclk-wdt-sts c) (logior (sclk-wdt-sts c) 1))
            (when (logbitp 1 (sclk-wdt-ctrl c))
              (setf (dev-irq c) 1)))
          (setf (sclk-wdt-count c) (- cnt cycles)))))
  nil)

(defdevice spg-clk-regs :size #x10000 :width 32 :lanes t :state (spg-clk c :declared t)
  :rest (dev-read c off)
  :rest-write ((dev-store c off v mask)))

;; Clock / PLL / Reset registers *(unverified offsets)*
(defdevreg spg-clk-regs pll-ctrl   #x0000 :place (sclk-pll-ctrl c) :reset #x00000401
  :read (logior (sclk-pll-ctrl c) #x80000000)) ; bit 31 = PLL locked
(defdevreg spg-clk-regs sys-div    #x0004 :place (sclk-sys-div c) :reset 0)
(defdevreg spg-clk-regs clk-en0    #x0008 :place (sclk-clk-en0 c) :reset #xFFFFFFFF)
(defdevreg spg-clk-regs clk-en1    #x000C :place (sclk-clk-en1 c) :reset #xFFFFFFFF)
(defdevreg spg-clk-regs reset-ctrl #x0010 :place (sclk-reset-ctrl c) :reset 0)
(defdevreg spg-clk-regs reset-sts  #x0014 :place (sclk-reset-sts c) :reset 1
  :fields ((sts 0 32 :w1c)))
(defdevreg spg-clk-regs sys-cfg    #x0018 :access :ro :read (sclk-sys-cfg c))
;; Watchdog registers at +0100h *(unverified offsets)*
(defdevreg spg-clk-regs wdt-ctrl   #x0100 :place (sclk-wdt-ctrl c) :reset 0)
(defdevreg spg-clk-regs wdt-reload #x0104 :place (sclk-wdt-reload c) :reset #x00FFFFFF)
(defdevreg spg-clk-regs wdt-count  #x0108 :place (sclk-wdt-count c) :reset #x00FFFFFF :moves t)
(defdevreg spg-clk-regs wdt-kick   #x010C :keep 0 :read 0
  :write ((when (/= written 0)
            (setf (sclk-wdt-count c) (if (= (sclk-wdt-reload c) 0) #x00FFFFFF (sclk-wdt-reload c))))))
(defdevreg spg-clk-regs wdt-sts    #x0110 :place (sclk-wdt-sts c) :reset 0
  :fields ((sts 0 32 :w1c))
  :write ((when (= (sclk-wdt-sts c) 0) (setf (dev-irq c) 0))))

(define-device-access spg-clk-regs :read sclk-read :write sclk-write :reset sclk-reg-reset)

;;; ---- Memory Interface Unit / MIU (0x08070000, 64 KiB) ----------------------

(defstruct (spg-miu (:include dev) (:conc-name smiu-))
  (sdram-cfg #x00000010 :type u32)           ; 16 MiB SDRAM geometry
  (flash-cfg #x00000008 :type u32)           ; 8 MiB NOR Flash geometry
  (timing0   #x00002222 :type u32)
  (timing1   #x00001111 :type u32)
  (status    #x00000001 :type u32)           ; +005Ch MIU status (ready) [MAME]
  (arb-cfg   #x00000000 :type u32))

(defun smiu-reset (m)
  (declare (type spg-miu m))
  (dev-reset m)
  (setf (smiu-sdram-cfg m) #x00000010
        (smiu-flash-cfg m) #x00000008
        (smiu-timing0 m)   #x00002222
        (smiu-timing1 m)   #x00001111
        (smiu-status m)    #x00000001
        (smiu-arb-cfg m)   #x00000000)
  nil)

(defdevice spg-miu-regs :size #x10000 :width 32 :lanes t :state (spg-miu m :declared t)
  :rest (dev-read m off)
  :rest-write ((dev-store m off v mask)))

(defdevreg spg-miu-regs sdram-cfg #x0000 :place (smiu-sdram-cfg m) :reset #x00000010)
(defdevreg spg-miu-regs flash-cfg #x0004 :place (smiu-flash-cfg m) :reset #x00000008)
(defdevreg spg-miu-regs timing0   #x0008 :place (smiu-timing0 m) :reset #x00002222)
(defdevreg spg-miu-regs timing1   #x000C :place (smiu-timing1 m) :reset #x00001111)
(defdevreg spg-miu-regs arb-cfg   #x0010 :place (smiu-arb-cfg m) :reset 0)
;; MIU Status register at +005Ch (0x07005C in MAME spg29x.cpp [MAME]): bit 0 = SDRAM/MIU ready
(defdevreg spg-miu-regs status    #x005C :place (smiu-status m) :reset 1
  :read (logior (smiu-status m) 1))

(define-device-access spg-miu-regs :read smiu-read :write smiu-write :reset smiu-reg-reset)
