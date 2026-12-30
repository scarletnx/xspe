;;;; gm20b.lisp - Tegra X1's GPU, the GM20B: its register window (BAR0): its identity and its GPC PLL.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The GPU's MMIO is 5700_0000h-5FFF_FFFFh ([T210TRM] 2.1, the GART
;;;; region and its note 1); Horizon's nvservices maps two 16 MiB windows of
;;;; it, 5700_0000h (the registers, BAR0) and 5800_0000h (BAR1), seen as
;;;; its QueryIoMapping SVCs. The TRM does not describe the GPU's registers.
;;;; Every register of BAR0 holds what is written to it (kept in the wide
;;;; space at its physical address, as a block of the SoC that is not
;;;; described, sys/nx/soc), except these, by byte offset in BAR0:
;;;;
;;;;   0h       NV_PMC_BOOT_0, read only: 12B000A1h, the GM20B's identity
;;;;            as a Switch's reports itself to Linux's nouveau ([NXDMESG]:
;;;;            "57000000.gpu: NVIDIA GM20B (12b000a1)"). Horizon's
;;;;            nvservices reads it first, and with 0 there finds no GPU.
;;;;   13_7000h GPCPLL_CFG: LOCK (17) reads 1 while ENABLE (0) is set, IDDQ
;;;;            (1) clear and lock detection on (LOCK_DET_OFF, 4, clear)
;;;;   13_7014h GPCPLL_DVFS1: DFS_CAL_DONE (31) reads as EN_DFS_CAL (30)
;;;;   13_28A0h GPC_BCAST_NDIV_SLOWDOWN_DEBUG: PLL_DYNRAMP_DONE_SYNCED (24)
;;;;            reads as GPCPLL_NDIV_SLOWDOWN's (13_701Ch) EN_DYNRAMP (31)
;;;;   7_0000h  FB_FLUSH, 7_0004h L2_SYSTEM_INVALIDATE, 7_000Ch
;;;;            L2_CLEAN_COMPTAGS, 7_0010h L2_FLUSH_DIRTY: PENDING (0) and
;;;;            OUTSTANDING (1) read 0, the flush done at once (no cache
;;;;            or memory interface is modelled to flush)
;;;;   10_0CD0h MMU_VPR_INFO: FETCH (2) reads 0, the fetch done at once
;;;;            (the fields it fetches read as written)
;;;;   10_0C80h MMU_CTRL: PRI_FIFO_EMPTY (15) reads 1 and PRI_FIFO_SPACE
;;;;            (23:16) 8, the MMU's request FIFO always empty; 8 is a
;;;;            model's value *(unverified: the FIFO's depth is not known;
;;;;            a driver waits only for a non-zero space)*
;;;;
;;;; The flush and VPR registers and fields are [NVGPU]'s
;;;; hw/gm20b/hw_flush_gm20b.h and hw_fb_gm20b.h.
;;;;
;;;; PTOP, the GPU's topology, read only (writes dropped). Its values were
;;;; not read from a GM20B: they are built from the drivers *(unverified,
;;;; the maintainer's choice until a dump of a real GM20B is had)*:
;;;;
;;;;   2_2430h NUM_GPCS 1, 2_2434h TPC_PER_GPC 2 (256 CUDA cores, [T210TRM]
;;;;           1, as two Maxwell SMs of 128), 2_2438h NUM_FBPS 1, 2_2450h
;;;;           LTC_PER_FBP 1, 2_2454h NUM_LTCS 1, 2_245Ch SLICES_PER_LTC 2
;;;;           *(the FB and L2 counts unverified)*
;;;;   2_2700h DEVICE_INFO, 64 words: two engines, as [NOUVEAU]'s GM20B
;;;;           (nv12b_chipset) has them, GR and CE2, each an ENUM word
;;;;           chained to an ENGINE_TYPE word (the format of [NOUVEAU]
;;;;           top/gk104.c gk104_top_parse and [NVGPU] hw_top_gm20b.h), the
;;;;           rest NOT_VALID:
;;;;           GR:  engine 0, runlist 0, intr 12, reset 12; type 0
;;;;           CE2: engine 1, runlist 0, reset 21, no intr given; type 3
;;;;           One runlist ([NVGPU] hw_fifo_gm20b.h, ENG_RUNLIST's size 1);
;;;;           the reset bits are MC_ENABLE's PGRAPH (12) and CE2 (21)
;;;;           ([NVGPU] hw_mc_gm20b.h); GR's intr is PGRAPH's pending bit
;;;;           (12) of the GK20A and the GF100 ([NVGPU] hw_mc_gk20a.h,
;;;;           [NOUVEAU] mc/gf100.c) *(unverified on the GM20B)*; the engine
;;;;           numbers *(unverified)*. No DATA word: [NVGPU]
;;;;           (gk20a_fifo_init_engine_info) then takes fault id 0 for GR
;;;;           and 1Bh for CE2 (the copy engine on GR's runlist), and pri
;;;;           base 0. CE2's intr left out rather than guessed (nvgpu keeps
;;;;           the previous engine's)
;;;;   2390h   PBDMA_MAP(0): 1, the one PBDMA ([NVGPU] PBDMA_MAP's size 1)
;;;;   2004h   PFIFO_CFG0: 1, the number of PBDMAs (7:0, as [NOUVEAU]
;;;;           fifo/gm200.c gm200_fifo_runq_nr reads it); its other bits
;;;;           read 0 *(unverified)*
;;;;   204h    PMC's PBDMA enable, a bit for each: only bit 0 is kept, for
;;;;           the one PBDMA. A driver counts them by writing FFFF_FFFFh
;;;;           and reading back what stays ([NOUVEAU] fifo/gf100.c
;;;;           gf100_fifo_runq_nr)
;;;;   40_9604h, 50_2608h, 50_0C30h  FECS's count of GPCs (4:0) and of FBPs
;;;;           (20:16), GPC 0's of its TPCs (4:0), and the mask of the TPCs
;;;;           on its one PES (7:0): PTOP's 1, 1, 2 and so 3 ([NOUVEAU]
;;;;           gr/gf100.c gf100_gr_oneinit reads all of them; one PES is
;;;;           *(unverified)*, the other bits read 0 *(unverified)*)
;;;;
;;;;   40_0100h, 40_0108h, 40_0118h, 40_011Ch  PGRAPH's INTR, EXCEPTION,
;;;;           EXCEPTION1 and EXCEPTION2: a write of 1 clears a bit
;;;;           ([NOUVEAU] gr/gf100.c gf100_gr_init and gm200_gr_init write
;;;;           FFFF_FFFFh to acknowledge them all). The model raises none,
;;;;           so they read 0
;;;;
;;;; The PRI ring master ([NVGPU] hw_pri_ringmaster_gm20b.h), its stations
;;;; counted as PTOP has them *(unverified, as PTOP's)*:
;;;;
;;;;   12_004Ch COMMAND: the command (5:0) done at once (reads NO_CMD)
;;;;   12_0050h START_RESULTS: CONNECTIVITY (0) PASS
;;;;   12_006Ch ENUM_LTC 1, 12_0074h ENUM_FBP 1, 12_0078h ENUM_GPC 1 (4:0)
;;;;           serves runlist 0
;;;;
;;;; The GPC PLL's registers and bits are as [NOUVEAU] drives them
;;;; (nvkm/subdev/clk/gk20a.h, gk20a.c gk20a_pllg_enable, gm20b.c
;;;; gm20b_clk_init_dvfs and gm20b_pllg_slide), which wait up to 300 us for
;;;; the lock, 10 us for the calibration ("spec < 2us") and 500 us for the
;;;; ramp: here each is done at once, a model's choice. The VCO, its
;;;; coefficients and the calibration's ADC reading (GPCPLL_CFG3's
;;;; DFS_TESTOUT) are not described: they read as written. Pcv (the
;;;; process that serves clkrst) drives this PLL to set the GPU's clock.
;;;;
;;;; BAR1 (5800_0000h, 16 MiB): an access at offset O goes to the GPU's
;;;; virtual address O of the address space that BUS_BAR1_BLOCK (1704h)
;;;; names: MODE (31) virtual, TARGET (29:28), PTR (27:0) the instance
;;;; block's address >> 12 ([NVGPU] hw_bus_gm20b.h). The instance block's
;;;; word 128 holds the page directory's target (1:0), the big page size
;;;; (11: 0 128 KiB, 1 64 KiB) and its address 31:12, word 129 its bits
;;;; 39:32 ([NVGPU] hw_ram_gm20b.h). The walk is the GM20B GMMU's two
;;;; levels, the big page's entry first (their format:
;;;; src/dev/gpu/nvgpu/gmmufmt.lisp). Every address the
;;;; GPU reads or makes is a device address of the SMMU's GPU client
;;;; (GPUB, src/dev/soc/tegra/mc.lisp). An access to an unmapped page reads 0
;;;; and drops a write (said once). The apertures (video or system memory,
;;;; coherent or not) are one memory here, as on the T210, which has no
;;;; video memory. A BAR1 block not virtual (MODE 0) is refused (said
;;;; once) and reads 0.
;;;;
;;;; The PMU Falcon (10_A000h; [NVGPU] hw_falcon_gm20b.h, falcon_gk20a.c,
;;;; acr_gm20b.c): the host loads its code through IMEMC/IMEMD (180h/184h),
;;;; sets BOOTVEC (104h) and writes CPUCTL (100h) STARTCPU (bit 1); for the
;;;; ACR's high-secure code it then waits for CPUCTL HALT_INTR (bit 4) and
;;;; reads MAILBOX0 (40h, 0 when the ACR succeeded) and MAILBOX1 (44h, its
;;;; capabilities). The firmware is not run: it is answered in HLE (the
;;;; maintainer's decision, 2026-12-07): STARTCPU leaves the Falcon halted
;;;; at once (CPUCTL 10h) with MAILBOX0 0 and MAILBOX1 as the host left it.
;;;; What the ACR would do besides (the WPR region, the light-secure Falcons'
;;;; images) is not done.
;;;;
;;;; FECS (40_9000h; [NVGPU] hw_gr_gm20b.h, gr_gk20a.c): its firmware is
;;;; answered in HLE too. Started (CPUCTL 100h or CPUCTL_ALIAS 130h
;;;; STARTCPU), it says InitComplete (1) in its ctxsw MAILBOX(0) (800h);
;;;; MAILBOX_CLEAR(i) (840h + 4i) and MAILBOX_SET(i) (8C0h + 4i) clear and
;;;; set bits of MAILBOX(i). A method (METHOD_PUSH 504h, its number 11:0;
;;;; METHOD_DATA 500h) is answered at once as nvgpu waits for it: the
;;;; discover methods (10h golden, 16h zcull, 25h pm, 30h reglist image
;;;; sizes) put a size in MAILBOX(0) (the sizes are *unverified*, the
;;;; model's choice), bind_pointer (3) sets its bit 4, halt_pipeline (4),
;;;; stop_ctxsw (38h) and start_ctxsw (39h) put pass (1) in MAILBOX(1),
;;;; set_watchdog_timeout (21h) answers nothing, any other puts pass in
;;;; MAILBOX(0). ARB_CTX_CMD (A10h) reads its command (4:0) done (0).
;;;; GPCCS (41_A000h) is started and left: nothing of it is observed.
;;;; bind_pointer puts its data, the instance block's address >> 12 (27:0)
;;;; and VALID (31), in CURRENT_CTX (B00h). A driver that captures the golden
;;;; context itself clears NEW_CTX's (B04h) VALID and raises the context
;;;; switch, bit 8 of IRQSSET (0h): FECS saves the context, and CURRENT_CTX
;;;; is no longer valid ([NOUVEAU] gr/ctxgf100.c gf100_grctx_generate). The
;;;; image is at the GPU virtual address of the instance block's words 132
;;;; (31:12) and 133. Its layout is the firmware's own: here its first 100h
;;;; bytes, the header, stay as the host left them, and then come the words
;;;; of PGRAPH's registers 40_4000h-40_7FFFh and 41_8000h-41_BFFFh as the
;;;; host set them *(unverified, the model's choice)*. Nothing restores
;;;; from it, and golden_image_save (9) writes nothing: a channel's state is
;;;; the puller's.
;;;;
;;;; The interrupts ([NVGPU] hw_mc_gm20b.h, hw_fifo_gm20b.h). MC_INTR(i) (100h
;;;; + 4i, read only) are the pending units, i 0 for the stalling line and 1
;;;; for the nonstalling one (SPI 157 and 158, [FREEBSDDT] tegra210.dtsi);
;;;; MC_INTR_MASK_0/1 (640h, 644h) let a unit through and MC_INTR_EN_0/1
;;;; (140h, 144h) bit 0 the line. PFIFO (bit 8) is the one unit that
;;;; interrupts here, and the runlist event (bit 30 of FIFO_INTR_0, 2100h) its
;;;; one cause: FIFO_INTR_EN_0 (2140h) lets it through to the stalling line,
;;;; FIFO_INTR_EN_1 (2528h) to the other. It is pending while
;;;; FIFO_INTR_RUNLIST (2A00h, a bit for each runlist, written 1 to clear)
;;;; has a bit, which is set when a runlist's submission (RUNLIST, 2274h) or
;;;; its preemption (RUNLIST_PREEMPT, 2638h: [NVGPU] hw_fifo_gv11b.h has it,
;;;; the GM20B's header does not) is done: at once, as no channel runs
;;;; *(unverified in a source: that a preemption raises it. Horizon's driver
;;;; turns the scheduler off, writes 2638h, waits for the nonstalling
;;;; interrupt, clears 2A00h and turns the scheduler on)*.
;;;;
;;;; The channels ([NVGPU] hw_ccsr_gm20b.h, hw_fifo_gm20b.h, hw_ram_gm20b.h): CCSR has two words for each of the
;;;; 512, CCSR_CHANNEL_INST (80_0000h + 8n: the instance block's address >> 12 27:0, BIND 31) and CCSR_CHANNEL
;;;; (80_0004h + 8n), where ENABLE_SET (10) and ENABLE_CLR (11) set and clear ENABLE (0), all it reads as: a
;;;; channel is never seen busy *(a model's choice: the GPU's work takes no time here)*. RUNLIST_BASE (2270h: the
;;;; list's address >> 12 27:0) and RUNLIST (2274h: its entries 15:0) name the channels that may run, taken when
;;;; RUNLIST is written; SCHED_DISABLE (2630h) bit 0 holds runlist 0. A channel's USERD is in BAR1 at BAR1_BASE's
;;;; (2254h: VALID 28) address >> 12 27:0 + 200h n, and the write of its word 35, GP_PUT, is the doorbell.
;;;; MMU_INVALIDATE (10_0CBCh) TRIGGER (31) drops what the GMMU keeps of the page tables. The machine runs the
;;;; channels (sys/nx/gpuchan): *GM20B-CHAN-EVENT* tells it that one of these was written.
;;;;
;;;; Not described: every engine, the memory interface.

(in-package :dev.soc.tegra)

(defconstant +gm20b-bar0+ #x57000000)
(defconstant +gm20b-boot0+ #x12B000A1)

(defmacro tgm20b-word (off) `(dev-dma-read32 (+ +gm20b-bar0+ ,off)))
(defmacro tgm20b-set (off v) `(dev-dma-write32 (+ +gm20b-bar0+ ,off) ,v))
(defsetf tgm20b-word tgm20b-set)        ; a register is its word of guest memory

(defun tgm20b-ccsr (n w)
  "channel N's CCSR_CHANNEL_INST (W 0) or CCSR_CHANNEL (W 1)"
  (declare (type u32 n w))
  (tgm20b-word (+ #x800000 (* 8 n) (* 4 w))))

(defun tgm20b-store (off v mask)
  "the lanes MASK selects of V written to the word at byte offset OFF"
  (declare (type u32 off v mask))
  (tgm20b-set off (dev-merge (tgm20b-word off) v mask))
  nil)

(defun tgm20b-ptop-p (off)
  (declare (type u32 off))
  (or (and (>= off #x22400) (< off #x22800)) (= off #x2390)))

;; the PRI ring's stations (12_006Ch, 12_0074h, 12_0078h): one LTC, one FBP, one GPC, as PTOP's counts
(defconstant +gm20b-ring-ltcs+ 1)
(defconstant +gm20b-ring-fbps+ 1)
(defconstant +gm20b-ring-gpcs+ 1)

;; PFIFO's bit in MC_INTR and MC_INTR_MASK, and FIFO_INTR_0's runlist event
(defconstant +gm20b-mc-pfifo+ #x100)
(defconstant +gm20b-runlist-event+ #x40000000)

(declaim (type u8 *gm20b-irq*))
(defparameter *gm20b-irq* 0)

;; what was written since the machine last looked: bit 0 a doorbell, a channel's or the runlist's registers; bit 1
;; an invalidate of the GMMU
(declaim (type u8 *gm20b-chan-event*) (type u64 *gm20b-runlist*) (type u32 *gm20b-runlist-n*))
(defparameter *gm20b-chan-event* 0)
(defparameter *gm20b-runlist* 0)        ; the runlist submitted last: its device address and its entries
(defparameter *gm20b-runlist-n* 0)
(defconstant +gm20b-channels+ 512)

;; 1: a context's save was asked for, and the machine does it at once (TGM20B-CTX-SAVE)
(declaim (type u8 *gm20b-ctx-save*))
(defparameter *gm20b-ctx-save* 0)

(declaim (type u64 *gm20b-timer*))
(defparameter *gm20b-timer* 0)

;;; ---- BAR0's registers ----------------------------------------------------------------------------
;; The rest of BAR0 is memory; PTOP's words that are not listed read 0 and drop writes.
(defdevice tgm20b :size #x1000000 :width 32 :lanes t :aligned t
  :rest (if (tgm20b-ptop-p off) 0 (tgm20b-word off))
  :rest-write ((unless (tgm20b-ptop-p off) (tgm20b-store off v mask))))

;; NV_PMC_BOOT_0 (0h; A8h reads the same): read only
(defdevreg tgm20b pmc-boot-0 #x0 :access :ro :read +gm20b-boot0+)
(defdevreg tgm20b pmc-boot-0-a8 #xA8 :access :ro :read +gm20b-boot0+)
;; the interrupts (the header): MC_INTR(i), i 0 the stalling line and 1 the nonstalling one, has PFIFO's bit
(defmacro tgm20b-fifo-intr () `(if (/= (tgm20b-word #x2A00) 0) +gm20b-runlist-event+ 0))
(defmacro tgm20b-mc-intr (i)
  "MC_INTR(I): PFIFO's bit while an interrupt of it that FIFO_INTR_EN_0 or _1 lets through is pending"
  `(if (/= (logand (tgm20b-fifo-intr) (tgm20b-word (if (= ,i 0) #x2140 #x2528))) 0) +gm20b-mc-pfifo+ 0))

(defun tgm20b-irq-sync ()
  "*GM20B-IRQ* as the registers have it: bit 0 the stalling line's level, bit 1 the nonstalling one's"
  (let ((l 0))
    (declare (type u32 l))
    (dotimes (i 2)
      (when (and (logbitp 0 (tgm20b-word (+ #x140 (* 4 i))))
                 (/= (logand (tgm20b-mc-intr i) (tgm20b-word (+ #x640 (* 4 i)))) 0))
        (setq l (logior l (ash 1 i)))))
    (setq *gm20b-irq* l))
  nil)

(defun tgm20b-runlist-event (runlist)
  "RUNLIST's submission or preemption is done: its bit of INTR_RUNLIST"
  (declare (type u32 runlist))
  (when (< runlist 32)
    (tgm20b-set #x2A00 (logior (tgm20b-word #x2A00) (ash 1 runlist)))
    (tgm20b-irq-sync))
  nil)

(defdevreg tgm20b mc-intr (#x100 :count 2) :access :ro :read (tgm20b-mc-intr i))
(defdevreg tgm20b mc-intr-en (#x140 :count 2) :place (tgm20b-word (+ #x140 (* 4 i))) :write ((tgm20b-irq-sync)))
(defdevreg tgm20b mc-intr-mask (#x640 :count 2) :place (tgm20b-word (+ #x640 (* 4 i))) :write ((tgm20b-irq-sync)))
(defdevreg tgm20b fifo-intr-0 #x2100 :access :ro :read (tgm20b-fifo-intr))
(defdevreg tgm20b fifo-intr-en-0 #x2140 :place (tgm20b-word #x2140) :write ((tgm20b-irq-sync)))
(defdevreg tgm20b fifo-intr-en-1 #x2528 :place (tgm20b-word #x2528) :write ((tgm20b-irq-sync)))
(defdevreg tgm20b fifo-intr-runlist #x2A00 :access :ro :read (tgm20b-word #x2A00)
  :write ((tgm20b-set #x2A00 (logand (tgm20b-word #x2A00) (lognot (logand v mask)))) (tgm20b-irq-sync)))
;; RUNLIST (2274h): the runlist (23:20) submitted; RUNLIST_PREEMPT (2638h): a bit for each runlist, 1 while pending
(defdevreg tgm20b fifo-runlist #x2274 :place (tgm20b-word #x2274)
  :write ((when (= (ldb (byte 4 20) written) 0)
            (setq *gm20b-runlist* (ash (ldb (byte 28 0) (tgm20b-word #x2270)) 12)
                  *gm20b-runlist-n* (ldb (byte 16 0) written)
                  *gm20b-chan-event* (logior *gm20b-chan-event* 1)))
          (tgm20b-runlist-event (ldb (byte 4 20) written))))
(defdevreg tgm20b fifo-runlist-preempt #x2638 :access :ro :read 0
  :write ((when (logbitp 0 (logand v mask)) (tgm20b-runlist-event 0))))
;; the scheduler's hold on a runlist (bit 0 runlist 0's), the channels' registers, the GMMU's invalidate
(defdevreg tgm20b fifo-sched-disable #x2630 :place (tgm20b-word #x2630)
  :write ((setq *gm20b-chan-event* (logior *gm20b-chan-event* 1))))
(defdevreg tgm20b ccsr-channel-inst (#x800000 :count 512 :stride 8) :place (tgm20b-word (+ #x800000 (* 8 i)))
  :write ((setq *gm20b-chan-event* (logior *gm20b-chan-event* 1))))
(defdevreg tgm20b ccsr-channel (#x800004 :count 512 :stride 8) :access :ro
  :read (logand (tgm20b-word (+ #x800004 (* 8 i))) 1)
  :write ((let ((w (logand v mask)))
            (declare (type u32 w))
            (when (logbitp 10 w) (tgm20b-set (+ #x800004 (* 8 i)) 1))
            (when (logbitp 11 w) (tgm20b-set (+ #x800004 (* 8 i)) 0))
            (setq *gm20b-chan-event* (logior *gm20b-chan-event* 1)))))
(defdevreg tgm20b mmu-invalidate #x100CBC :place (tgm20b-word #x100CBC)
  :write ((when (logbitp 31 written) (setq *gm20b-chan-event* (logior *gm20b-chan-event* 2)))))
;; the timer: a read of TIME_0 advances it, TIME_1 is its high word
(defdevreg tgm20b ptimer-time-0 #x9400 :access :ro :read-acts t
  :read (progn (setq *gm20b-timer* (wrap 64 (+ *gm20b-timer* 1000))) (ldb (byte 32 0) *gm20b-timer*))
  :write ((tgm20b-store off v mask)))
(defdevreg tgm20b ptimer-time-1 #x9410 :access :ro :read (ldb (byte 32 32) *gm20b-timer*)
  :write ((tgm20b-store off v mask)))

;; PTOP (read only) and PBDMA_MAP(0)
(defdevreg tgm20b ptop-num-gpcs       #x22430 :access :ro :read 1)
(defdevreg tgm20b ptop-tpc-per-gpc    #x22434 :access :ro :read 2)
(defdevreg tgm20b ptop-num-fbps       #x22438 :access :ro :read 1)
(defdevreg tgm20b ptop-ltc-per-fbp    #x22450 :access :ro :read 1)
(defdevreg tgm20b ptop-num-ltcs       #x22454 :access :ro :read 1)
(defdevreg tgm20b ptop-slices-per-ltc #x2245C :access :ro :read 2)
;; DEVICE_INFO: GR: ENUM (chained) engine 0 runlist 0 intr 12 reset 12; ENGINE_TYPE 0.
;; CE2: ENUM (chained) engine 1 runlist 0 reset 21 (no intr); ENGINE_TYPE 3
(defdevreg tgm20b ptop-gr-enum #x22700 :access :ro :read (logior #x80000000 (ash 0 26) (ash 0 21) (ash 12 15) (ash 12 9) #x3C 2))
(defdevreg tgm20b ptop-gr-type #x22704 :access :ro :read 3)
(defdevreg tgm20b ptop-ce2-enum #x22708 :access :ro :read (logior #x80000000 (ash 1 26) (ash 0 21) (ash 21 9) #x34 2))
(defdevreg tgm20b ptop-ce2-type #x2270C :access :ro :read (logior (ash 3 2) 3))
(defdevreg tgm20b pbdma-map-0 #x2390 :access :ro :read 1)
(defdevreg tgm20b pfifo-cfg0 #x2004 :access :ro :read 1)
(defdevreg tgm20b fecs-fs #x409604 :access :ro :read (logior (ash 1 16) 1))
(defdevreg tgm20b gpc0-fs #x502608 :access :ro :read 2)
(defdevreg tgm20b gpc0-pes-tpcs #x500C30 :access :ro :read 3)
(defdevreg tgm20b pmc-pbdma-enable #x204 :place (tgm20b-word #x204) :read (logand (tgm20b-word #x204) 1))

;; PGRAPH's interrupts: written ones clear bits, and none is ever raised here
(defdevreg tgm20b gr-intr       #x400100 :access :ro :read 0)
(defdevreg tgm20b gr-exception  #x400108 :access :ro :read 0)
(defdevreg tgm20b gr-exception1 #x400118 :access :ro :read 0)
(defdevreg tgm20b gr-exception2 #x40011C :access :ro :read 0)

;; the flushes: PENDING (0) and OUTSTANDING (1) read 0
(defdevreg tgm20b flush-fb-flush             #x70000 :place (tgm20b-word #x70000)
  :read (logand (devreg tgm20b flush-fb-flush) (lognot 3)))
(defdevreg tgm20b flush-l2-system-invalidate #x70004 :place (tgm20b-word #x70004)
  :read (logand (devreg tgm20b flush-l2-system-invalidate) (lognot 3)))
(defdevreg tgm20b flush-l2-clean-comptags    #x7000C :place (tgm20b-word #x7000C)
  :read (logand (devreg tgm20b flush-l2-clean-comptags) (lognot 3)))
(defdevreg tgm20b flush-l2-flush-dirty       #x70010 :place (tgm20b-word #x70010)
  :read (logand (devreg tgm20b flush-l2-flush-dirty) (lognot 3)))
;; MMU_CTRL: PRI_FIFO_EMPTY (15) 1, PRI_FIFO_SPACE (23:16) 8. MMU_VPR_INFO: FETCH (2) 0
(defdevreg tgm20b mmu-ctrl #x100C80 :place (tgm20b-word #x100C80)
  :read (logior (logand (devreg tgm20b mmu-ctrl) (lognot #xFF8000)) #x88000))
(defdevreg tgm20b mmu-vpr-info #x100CD0 :place (tgm20b-word #x100CD0)
  :read (logand (devreg tgm20b mmu-vpr-info) (lognot 4)))

;; the PRI ring master: a command done at once, the ring connected, the stations PTOP counts
(defdevreg tgm20b ringmaster-command #x12004C :place (tgm20b-word #x12004C)
  :read (logand (devreg tgm20b ringmaster-command) (lognot #x3F)))
(defdevreg tgm20b ringmaster-start-results #x120050 :place (tgm20b-word #x120050)
  :read (logior (devreg tgm20b ringmaster-start-results) 1))
(defdevreg tgm20b ringmaster-enum-ltc #x12006C :access :ro :read +gm20b-ring-ltcs+ :write ((tgm20b-store off v mask)))
(defdevreg tgm20b ringmaster-enum-fbp #x120074 :access :ro :read +gm20b-ring-fbps+ :write ((tgm20b-store off v mask)))
(defdevreg tgm20b ringmaster-enum-gpc #x120078 :access :ro :read +gm20b-ring-gpcs+ :write ((tgm20b-store off v mask)))

;; the GPC PLL: LOCK (17) while ENABLE (0) is set, IDDQ (1) clear and LOCK_DET_OFF (4) clear
(defdevreg tgm20b gpcpll-cfg #x137000 :place (tgm20b-word #x137000)
  :read (let* ((cfg (devreg tgm20b gpcpll-cfg))
               (lock (and (logbitp 0 cfg) (not (logbitp 1 cfg)) (not (logbitp 4 cfg)))))
          (logior (logand cfg (lognot (ash 1 17))) (if lock (ash 1 17) 0))))
;; GPCPLL_DVFS1: DFS_CAL_DONE (31) reads as EN_DFS_CAL (30)
(defdevreg tgm20b gpcpll-dvfs1 #x137014 :place (tgm20b-word #x137014)
  :read (let ((dvfs (devreg tgm20b gpcpll-dvfs1)))
          (logior (logand dvfs #x7FFFFFFF) (ash (ldb (byte 1 30) dvfs) 31))))
;; PLL_DYNRAMP_DONE_SYNCED (24) reads as GPCPLL_NDIV_SLOWDOWN's (13_701Ch) EN_DYNRAMP (31)
(defdevreg tgm20b gpc-bcast-ndiv-slowdown-debug #x1328A0 :place (tgm20b-word #x1328A0)
  :read (logior (logand (devreg tgm20b gpc-bcast-ndiv-slowdown-debug) (lognot (ash 1 24)))
                (ash (ldb (byte 1 31) (tgm20b-word #x13701C)) 24)))

;; the PMU Falcon's CPUCTL: STARTCPU (1), its firmware in HLE (the header): halted at once, MAILBOX0 0 (success)
(defdevreg tgm20b pmu-falcon-cpuctl #x10A100 :place (tgm20b-word #x10A100)
  :write ((when (logbitp 1 written)
            (say 2 "tegra gm20b: the PMU Falcon started at " (hex (tgm20b-word #x10A104) 5)
                 ": its firmware answered in HLE (halted, MAILBOX0 0)")
            (tgm20b-set #x10A100 #x10)
            (tgm20b-set #x10A040 0))))

;; FECS: MAILBOX_CLEAR(i), MAILBOX_SET(i) clear and set bits of MAILBOX(i) (800h + 4i)
(defdevreg tgm20b fecs-mailbox-clear (#x409840 :count 16) :place (tgm20b-word (+ #x409840 (* 4 i)))
  :write ((tgm20b-set (+ #x409800 (* 4 i)) (logand (tgm20b-word (+ #x409800 (* 4 i))) (lognot written)))))
(defdevreg tgm20b fecs-mailbox-set (#x4098C0 :count 16) :place (tgm20b-word (+ #x4098C0 (* 4 i)))
  :write ((tgm20b-set (+ #x409800 (* 4 i)) (logior (tgm20b-word (+ #x409800 (* 4 i))) written))))
;; FECS started (CPUCTL or CPUCTL_ALIAS STARTCPU): its firmware's handshake, InitComplete in MAILBOX(0)
(defun tgm20b-fecs-start ()
  (say 2 "tegra gm20b: FECS started: its firmware answered in HLE")
  (tgm20b-set #x409100 #x10)
  (tgm20b-set #x409130 #x10)
  (tgm20b-set #x409800 1))
(defdevreg tgm20b fecs-cpuctl #x409100 :place (tgm20b-word #x409100)
  :write ((when (logbitp 1 written) (tgm20b-fecs-start))))
(defdevreg tgm20b fecs-cpuctl-alias #x409130 :place (tgm20b-word #x409130)
  :write ((when (logbitp 1 written) (tgm20b-fecs-start))))
;; METHOD_PUSH: the method (11:0) is answered at once
(defdevreg tgm20b fecs-method-push #x409504 :place (tgm20b-word #x409504)
  :write ((tgm20b-fecs-method (logand (tgm20b-word #x409504) #xFFF))))
;; ARB_CTX_CMD: the arbiter's command (4:0) done at once
(defdevreg tgm20b fecs-arb-ctx-cmd #x409A10 :place (tgm20b-word #x409A10)
  :read (logand (devreg tgm20b fecs-arb-ctx-cmd) (lognot #x1F)))

;; IRQSSET's context switch (8) with NEW_CTX not valid: the bound context is to be saved (TGM20B-CTX-SAVE)
(defdevreg tgm20b fecs-irqsset #x409000 :place (tgm20b-word #x409000)
  :write ((when (and (logbitp 8 written) (not (logbitp 31 (tgm20b-word #x409B04))) (logbitp 31 (tgm20b-word #x409B00)))
            (setq *gm20b-ctx-save* 1))))

(define-device-access tgm20b)           ; TGM20B-READ (off), TGM20B-WRITE (off word mask)

;;; ---- FECS's firmware (HLE) ----------------------------------------------------------------------
;; the sizes of the context images FECS's discover methods answer: *unverified*, the model's choice (no
;; source gives the GM20B firmware's); each is a whole number of pages
(defconstant +gm20b-golden-size+ #x20000)
(defconstant +gm20b-zcull-size+ #x1000)
(defconstant +gm20b-pm-size+ #x10000)
(defconstant +gm20b-reglist-size+ #x1000)

;;; ---- BAR1 ----------------------------------------------------------------------------------------

(defconstant +gm20b-bar1-none+ #xFFFFFFFFFFFFFFFF)
(declaim (type u32 *gm20b-bar1-said*))
(defparameter *gm20b-bar1-said* 0)

(defun tgm20b-reset ()
  "reset the GM20B model's timer, its interrupt lines, its runlist and one-shot BAR1 diagnostics"
  (setq *gm20b-timer* 0 *gm20b-bar1-said* 0 *gm20b-irq* 0
        *gm20b-ctx-save* 0 *gm20b-chan-event* 0 *gm20b-runlist* 0 *gm20b-runlist-n* 0)
  nil)

;; The GPU's own addresses are device addresses: the machine translates them (the T210's SMMU, src/sys/nx/soc).
;; TGM20B-IOVA is declared notinline so a machine defines it again: here an address is physical.
(declaim (notinline tgm20b-iova))
(defun tgm20b-iova (a)
  "the physical address of the GPU's device address A, +TMC-FAULT+ when it has none"
  (declare (type u64 a))
  a)

(defun tgm20b-pa (a)
  "the physical address of the GPU's device address A, and A itself on a fault, as TMC-TRANSLATE"
  (declare (type u64 a))
  (let ((pa (tgm20b-iova a)))
    (declare (type u64 pa))
    (if (= pa +tmc-fault+) a pa)))
(defmacro tgm20b-dev-read32 (a) `(dev-dma-read32 (tgm20b-pa ,a)))

(defun tgm20b-pt-read64 (pa) (declare (type u64 pa)) (wmem-read 64 pa :le))
(defun tgm20b-no-page (va access level reason)
  "the fault hook of a guest's GMMU tables: no fault is raised"
  (declare (type u64 va) (type u8 access level reason) (ignore va access level reason))
  +gm20b-bar1-none+)

;; the guest's tables of the address space that TGM20B-GMMU-PA was given, its directory's device address in
;; *TGM20B-DIR*. The layouts by index: 0 big pages of 64 KiB, 1 of 128 KiB
(declaim (type u64 *tgm20b-dir*))
(defparameter *tgm20b-dir* 0)
(defpt tgm20b-gmmu :format (dev.gpu.nvgpu:gm20b-gmmu-64k dev.gpu.nvgpu:gm20b-gmmu-128k) :storage (:bus tgm20b-pt)
  :via (tgm20b-pa 12) :root *tgm20b-dir* :form :fine :fault tgm20b-no-page)
(define-run-variables *tgm20b-dir*)     ; set for each walk, as the layout is

(defun tgm20b-gmmu-pa (inst off)
  "the physical address of the GPU virtual address OFF, in the address space of the instance block at the device
   address INST, through the GMMU and the SMMU, or +GM20B-BAR1-NONE+. The permissions of a page are not checked"
  (declare (type u64 inst off))
  (let ((w128 (tgm20b-dev-read32 (+ inst #x200)))
        (w129 (tgm20b-dev-read32 (+ inst #x204))))
    (declare (type u32 w128 w129))
    (setq *tgm20b-dir* (logior (ash (the u64 (ldb (byte 8 0) w129)) 32) (logand w128 #xFFFFF000)))
    (pt-set-layout tgm20b-gmmu (if (logbitp 11 w128) 0 1))
    (let ((pa (pt-translate tgm20b-gmmu off 0)))
      (declare (type u64 pa))
      (if (= pa +gm20b-bar1-none+) pa (tgm20b-pa pa)))))

(defun tgm20b-bar1-pa (off)
  "the physical address of BAR1's byte offset OFF through the GMMU and the SMMU, or +GM20B-BAR1-NONE+"
  (declare (type u64 off))
  (let ((blk (tgm20b-word #x1704)))
    (if (not (logbitp 31 blk))
        (progn (when (= *gm20b-bar1-said* 0)
                 (setq *gm20b-bar1-said* 1)
                 (say 1 "tegra gm20b: BAR1 in physical mode is not described: reads 0"))
               +gm20b-bar1-none+)
        (let ((pa (tgm20b-gmmu-pa (ash (the u64 (ldb (byte 28 0) blk)) 12) off)))
          (when (and (= pa +gm20b-bar1-none+) (= (logand *gm20b-bar1-said* 2) 0))
            (setq *gm20b-bar1-said* (logior *gm20b-bar1-said* 2))
            (say 1 "tegra gm20b: BAR1 offset " (hex off 6) " is not mapped: reads 0 (said once)"))
          pa))))

(defun tgm20b-ctx-save ()
  "FECS (HLE) switches the bound context out: PGRAPH's registers saved in its image (the header), CURRENT_CTX no
   longer valid"
  (let* ((inst (ash (ldb (byte 28 0) (tgm20b-word #x409B00)) 12))
         (va (logior (ash (ldb (byte 8 0) (tgm20b-dev-read32 (+ inst #x214))) 32)
                     (logand (tgm20b-dev-read32 (+ inst #x210)) #xFFFFF000)))
         (at #x100) (page +gm20b-bar1-none+) (missing 0))
    (declare (type u64 inst va page) (type u32 at missing))
    (setq *gm20b-ctx-save* 0)
    (dotimes (bank 2)
      (dotimes (i #x1000)
        (when (or (= at #x100) (= (logand at #xFFF) 0))
          (setq page (tgm20b-gmmu-pa inst (logand (+ va at) #xFFFFFFF000)))
          (when (= page +gm20b-bar1-none+) (setq missing 1)))
        (unless (= page +gm20b-bar1-none+)
          (dev-dma-write32 (+ page (logand at #xFFF)) (tgm20b-word (+ (if (= bank 0) #x404000 #x418000) (* 4 i)))))
        (setq at (+ at 4))))
    (when (= missing 1)
      (say 1 "tegra gm20b: the context image at " (hex va 10) " is not mapped: what of it is not is not saved"))
    (say 2 "tegra gm20b: FECS saved the context of the instance block " (hex inst 10) " (HLE)")
    (tgm20b-set #x409B00 (logand (tgm20b-word #x409B00) #x7FFFFFFF)))
  nil)

(defun tgm20b-bar1-read (off)
  "the word at BAR1's byte offset OFF (aligned)"
  (declare (type u64 off))
  (let ((pa (tgm20b-bar1-pa off)))
    (if (= pa +gm20b-bar1-none+) 0 (dev-dma-read32 pa))))

(defun tgm20b-bar1-write (off v mask)
  (declare (type u64 off) (type u32 v mask))
  (let ((pa (tgm20b-bar1-pa off)))
    (unless (= pa +gm20b-bar1-none+) (dev-dma-write32 pa (dev-merge (dev-dma-read32 pa) v mask))))
  ;; the doorbell: GP_PUT, word 35 of a channel's USERD
  (let ((base (tgm20b-word #x2254)))
    (declare (type u32 base))
    (when (and (logbitp 28 base) (= (logand off #x1FF) (* 4 35))
               (>= off (ash (ldb (byte 28 0) base) 12))
               (< off (+ (ash (ldb (byte 28 0) base) 12) (* #x200 +gm20b-channels+))))
      (setq *gm20b-chan-event* (logior *gm20b-chan-event* 1))))
  nil)

(defun tgm20b-fecs-method (adr)
  "FECS's firmware's answer (HLE) to the method ADR pushed (METHOD_PUSH, its data in METHOD_DATA)"
  (declare (type u32 adr))
  (cond ((= adr #x03) (tgm20b-set #x409B00 (tgm20b-word #x409500))                  ; bind_pointer: CURRENT_CTX,
         (tgm20b-set #x409800 (logior (tgm20b-word #x409800) #x10)))                 ;   bit 4
        ((= adr #x10) (tgm20b-set #x409800 +gm20b-golden-size+))                    ; discover_image_size
        ((= adr #x16) (tgm20b-set #x409800 +gm20b-zcull-size+))                     ; discover_zcull_image_size
        ((= adr #x25) (tgm20b-set #x409800 +gm20b-pm-size+))                        ; discover_pm_image_size
        ((= adr #x30) (tgm20b-set #x409800 +gm20b-reglist-size+))                   ; discover_reglist_image_size
        ((= adr #x21) nil)                                                          ; set_watchdog_timeout
        ((or (= adr #x04) (= adr #x38) (= adr #x39)) (tgm20b-set #x409804 1))       ; halt, stop, start: pass
        (t (unless (or (= adr #x09) (= adr #x15) (= adr #x31) (= adr #x32))   ; golden save/restore, reglist
             (say 2 "tegra gm20b: FECS method " (hex adr 3) " answered pass in MAILBOX(0) (HLE)"))
           (tgm20b-set #x409800 1))))
