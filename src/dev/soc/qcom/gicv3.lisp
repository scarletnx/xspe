;;;; gicv3.lisp - Qualcomm SM8975 GICv3.1 distributor + 8-core redistributor with Extended SPI (ESPI) support.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Composes DEV.IRQ.GIC:GIC for standard SGI/PPI/SPI state and layers Arm GICv3.1
;;;; architecture registers ([ARMGICV3], *(unverified)* register reset details) as used on
;;;; SM8975 ("hawi", [MOTMSM-SM8975]):
;;;;   - Distributor (GICD, 64 KiB): GICD_CTLR (ARE_S/ARE_NS), GICD_TYPER (ESPI=1, ESPI_range),
;;;;     GICD_IIDR (ARM GIC-600/700 style), GICD_IROUTER<n>, and ESPI enable/pending banks
;;;;     (GICD_ISENABLERnE / ICENABLERnE / ISPENDRnE / ICPENDRnE, INTIDs 4096..4607).
;;;;   - Redistributors (GICR, 8 x 128 KiB = 1 MiB stride per Oryon 3 core):
;;;;     RD_base (+0x00000): GICR_CTLR, GICR_IIDR, GICR_TYPER (affinity + Last bit on core 7),
;;;;     GICR_WAKER (ProcessorSleep / ChildrenAsleep handshake).
;;;;     SGI_base (+0x10000): GICR_IGROUPR0, ISENABLER0, ICENABLER0, ISPENDR0, ICPENDR0.

(in-package :dev.soc.qcom)

(defconstant +qcom-gic-cpus+ 8)
(defconstant +qcom-gic-espi-base+ 4096)
(defconstant +qcom-gic-espi-max+ 512)        ; 16 words x 32 ESPIs (INTID 4096..4607)
(defconstant +qcom-gic-espi-words+ 16)
(defconstant +qcom-gic-gicr-stride+ #x20000) ; 128 KiB per core (64 KiB RD + 64 KiB SGI)

(defstruct (qcom-gic (:include dev) (:conc-name qgic-))
  (core (make-gic) :type gic)
  (dctlr #x00000030 :type u32)               ; ARE_S (bit 4) | ARE_NS (bit 5)
  (iidr #x0400043B :type u32)                ; ARM implementer 0x43B *(unverified)*
  ;; High-SPI state for SPIs 192..511 (INTIDs 224..543, above dev.irq.gic's +gic-ids+)
  (hspi-en (make-array 10 :element-type 'u32 :initial-element 0) :type (simple-array u32 (10)))
  (hspi-pend (make-array 10 :element-type 'u32 :initial-element 0) :type (simple-array u32 (10)))
  (hspi-line (make-array 10 :element-type 'u32 :initial-element 0) :type (simple-array u32 (10)))
  ;; ESPI state (16 x 32-bit masks = 512 extended SPIs)
  (espi-en (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (espi-pend (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (espi-line (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (espi-grp (make-array 16 :element-type 'u32 :initial-element #xFFFFFFFF) :type (simple-array u32 (16)))
  ;; Per-core GICR state (8 Oryon 3 cores)
  (waker (make-array 8 :element-type 'u32 :initial-element 6) :type (simple-array u32 (8)))
  (sgi-en (make-array 8 :element-type 'u32 :initial-element 0) :type (simple-array u32 (8)))
  (sgi-pend (make-array 8 :element-type 'u32 :initial-element 0) :type (simple-array u32 (8)))
  (sgi-grp (make-array 8 :element-type 'u32 :initial-element #xFFFFFFFF) :type (simple-array u32 (8)))
  ;; GICD_IROUTER low words (first 256 SPIs)
  (irouter (make-array 256 :element-type 'u32 :initial-element 0) :type (simple-array u32 (256)))
  (espi-irq 0 :type u8))

(defun qgic-update-espi (g)
  (declare (type qcom-gic g))
  (let ((any 0))
    (declare (type u8 any))
    (when (/= (logand (qgic-dctlr g) 3) 0)
      (dotimes (w 10)
        (let ((pend (logior (aref (qgic-hspi-pend g) w) (aref (qgic-hspi-line g) w))))
          (declare (type u32 pend))
          (when (/= (logand (aref (qgic-hspi-en g) w) pend) 0)
            (setq any 1))))
      (dotimes (w +qcom-gic-espi-words+)
        (let ((pend (logior (aref (qgic-espi-pend g) w) (aref (qgic-espi-line g) w))))
          (declare (type u32 pend))
          (when (/= (logand (aref (qgic-espi-en g) w) pend) 0)
            (setq any 1)))))
    (setf (qgic-espi-irq g) any
          (dev-irq g) (logior any (gic-irq (qgic-core g) 0))))
  nil)

(defun qgic-reset (g)
  (declare (type qcom-gic g))
  (dev-reset g)
  (gic-reset (qgic-core g))
  (setf (qgic-dctlr g) #x00000030
        (qgic-espi-irq g) 0)
  (dotimes (w 10)
    (setf (aref (qgic-hspi-en g) w) 0
          (aref (qgic-hspi-pend g) w) 0
          (aref (qgic-hspi-line g) w) 0))
  (dotimes (w +qcom-gic-espi-words+)
    (setf (aref (qgic-espi-en g) w) 0
          (aref (qgic-espi-pend g) w) 0
          (aref (qgic-espi-line g) w) 0
          (aref (qgic-espi-grp g) w) #xFFFFFFFF))
  (dotimes (c +qcom-gic-cpus+)
    (setf (aref (qgic-waker g) c) 6
          (aref (qgic-sgi-en g) c) 0
          (aref (qgic-sgi-pend g) c) 0
          (aref (qgic-sgi-grp g) c) #xFFFFFFFF))
  (dotimes (i 256)
    (setf (aref (qgic-irouter g) i) 0))
  nil)

(defun qgic-typer ()
  ;; ITLinesNumber=15 (512 SPIs), CPUNumber=7 (8 CPUs), SecurityExtn=1,
  ;; ESPI=1 (bit 8), ESPI_range=15 (bits 31:27 => 512 ESPIs), IDbits=15 (bits 23:19)
  (logior (ash 15 27) (ash 15 19) (ash 1 10) (ash 1 8) (ash 7 5) 15))

(defun qgic-rd-typer-lo (cpu)
  (declare (type u32 cpu))
  ;; Processor_Number (bits 23:8), Last (bit 4) on core 7, DirectLPI/PLPIS=0
  (logior (ash (logand cpu 7) 8) (if (= cpu (- +qcom-gic-cpus+ 1)) #x10 0)))

(defun qgic-rd-typer-hi (cpu)
  (declare (type u32 cpu))
  ;; Affinity encoding matching 3-cluster Oryon 3 topology:
  ;; CPU 0-2 -> Aff2=0, Aff1=cpu; CPU 3-5 -> Aff2=1, Aff1=cpu-3; CPU 6-7 -> Aff2=2, Aff1=cpu-6
  (let ((cl (cond ((< cpu 3) 0) ((< cpu 6) 1) (t 2)))
        (sub (cond ((< cpu 3) cpu) ((< cpu 6) (- cpu 3)) (t (- cpu 6)))))
    (declare (type u32 cl sub))
    (logior (ash cl 16) (ash sub 8))))

;;; ---- Distributor MMIO (64 KiB) ---------------------------------------------------------------

(defdevice qgic-dist :size #x10000 :width 32 :lanes t :state (qcom-gic g :declared t)
  :rest (if (< off #x1000) (gic-dist-read (qgic-core g) 0 1 off) 0)
  :rest-write ((when (< off #x1000) (gic-dist-write (qgic-core g) 0 1 off v mask))))

(defdevreg qgic-dist ctlr #x0000 :place (qgic-dctlr g) :reset #x00000030
  :write ((setf (qgic-dctlr g) (logior (logand (qgic-dctlr g) #x37) #x30))
          (gic-dist-write (qgic-core g) 0 1 0 (logand (qgic-dctlr g) 3) #xFFFFFFFF)
          (qgic-update-espi g)))
(defdevreg qgic-dist typer #x0004 :access :ro :read (qgic-typer))
(defdevreg qgic-dist iidr  #x0008 :access :ro :read (qgic-iidr g))
(defdevreg qgic-dist pidr2 #xFFE8 :access :ro :read #x3B) ; ArchRev = 3 (GICv3)

;; High-SPI enable/pending banks (INTIDs 224..543 = words 7..16 of ISENABLER/ICENABLER/ISPENDR/ICPENDR)
(defdevreg qgic-dist isenabler-hi (#x011C :count 10 :stride 4) :keep 0 :read (aref (qgic-hspi-en g) i)
  :write ((setf (aref (qgic-hspi-en g) i) (logior (aref (qgic-hspi-en g) i) written))
          (qgic-update-espi g)))
(defdevreg qgic-dist icenabler-hi (#x019C :count 10 :stride 4) :keep 0 :read (aref (qgic-hspi-en g) i)
  :write ((setf (aref (qgic-hspi-en g) i) (logand (aref (qgic-hspi-en g) i) (wrap 32 (lognot written))))
          (qgic-update-espi g)))
(defdevreg qgic-dist ispendr-hi (#x021C :count 10 :stride 4) :keep 0
  :read (logior (aref (qgic-hspi-pend g) i) (aref (qgic-hspi-line g) i))
  :write ((setf (aref (qgic-hspi-pend g) i) (logior (aref (qgic-hspi-pend g) i) written))
          (qgic-update-espi g)))
(defdevreg qgic-dist icpendr-hi (#x029C :count 10 :stride 4) :keep 0
  :read (logior (aref (qgic-hspi-pend g) i) (aref (qgic-hspi-line g) i))
  :write ((setf (aref (qgic-hspi-pend g) i) (logand (aref (qgic-hspi-pend g) i) (wrap 32 (lognot written))))
          (qgic-update-espi g)))

;; ESPI group/enable/pending banks (GICv3.1 offsets: IGROUPRnE +1000h, ISENABLERnE +1200h,
;; ICENABLERnE +1400h, ISPENDRnE +1600h, ICPENDRnE +1800h)
(defdevreg qgic-dist igroupr-e (#x1000 :count 16 :stride 4) :place (aref (qgic-espi-grp g) i))
(defdevreg qgic-dist isenabler-e (#x1200 :count 16 :stride 4) :keep 0 :read (aref (qgic-espi-en g) i)
  :write ((setf (aref (qgic-espi-en g) i) (logior (aref (qgic-espi-en g) i) written))
          (qgic-update-espi g)))
(defdevreg qgic-dist icenabler-e (#x1400 :count 16 :stride 4) :keep 0 :read (aref (qgic-espi-en g) i)
  :write ((setf (aref (qgic-espi-en g) i) (logand (aref (qgic-espi-en g) i) (wrap 32 (lognot written))))
          (qgic-update-espi g)))
(defdevreg qgic-dist ispendr-e (#x1600 :count 16 :stride 4) :keep 0
  :read (logior (aref (qgic-espi-pend g) i) (aref (qgic-espi-line g) i))
  :write ((setf (aref (qgic-espi-pend g) i) (logior (aref (qgic-espi-pend g) i) written))
          (qgic-update-espi g)))
(defdevreg qgic-dist icpendr-e (#x1800 :count 16 :stride 4) :keep 0
  :read (logior (aref (qgic-espi-pend g) i) (aref (qgic-espi-line g) i))
  :write ((setf (aref (qgic-espi-pend g) i) (logand (aref (qgic-espi-pend g) i) (wrap 32 (lognot written))))
          (qgic-update-espi g)))
(defdevreg qgic-dist irouter (#x6100 :count 256 :stride 8) :place (aref (qgic-irouter g) i))

(define-device-access qgic-dist :read qgic-dist-read :write qgic-dist-write :reset qgic-dist-reg-reset)

;;; ---- Redistributor MMIO (8 cores x 128 KiB = 1 MiB) ------------------------------------------

(defdevice qgic-rd :size #x20000 :width 32 :lanes t :with ((cpu u32)) :state (qcom-gic g :declared t)
  :rest 0)

(defdevreg qgic-rd ctlr  #x00000 :access :ro :read 0)
(defdevreg qgic-rd iidr  #x00004 :access :ro :read (qgic-iidr g))
(defdevreg qgic-rd typer-lo #x00008 :access :ro :read (qgic-rd-typer-lo cpu))
(defdevreg qgic-rd typer-hi #x0000C :access :ro :read (qgic-rd-typer-hi cpu))
(defdevreg qgic-rd waker #x00014 :keep 0 :read (aref (qgic-waker g) (logand cpu 7))
  :write ((let* ((c (logand cpu 7))
                 (ps (logand (dev-merge (aref (qgic-waker g) c) v mask) 2)))
            (declare (type u32 c ps))
            ;; ChildrenAsleep (bit 2) mirrors ProcessorSleep (bit 1) immediately
            (setf (aref (qgic-waker g) c) (logior ps (ash ps 1))))))
(defdevreg qgic-rd pidr2 #x0FFE8 :access :ro :read #x3B)

;; SGI_base (+0x10000)
(defdevreg qgic-rd igroupr0   #x10080 :place (aref (qgic-sgi-grp g) (logand cpu 7)))
(defdevreg qgic-rd isenabler0 #x10100 :keep 0 :read (aref (qgic-sgi-en g) (logand cpu 7))
  :write ((let ((c (logand cpu 7)))
            (declare (type u32 c))
            (setf (aref (qgic-sgi-en g) c) (logior (aref (qgic-sgi-en g) c) written))
            (when (< c +gic-cpus+) (gic-dist-write (qgic-core g) c 1 #x100 written #xFFFFFFFF)))))
(defdevreg qgic-rd icenabler0 #x10180 :keep 0 :read (aref (qgic-sgi-en g) (logand cpu 7))
  :write ((let ((c (logand cpu 7)))
            (declare (type u32 c))
            (setf (aref (qgic-sgi-en g) c) (logand (aref (qgic-sgi-en g) c) (wrap 32 (lognot written))))
            (when (< c +gic-cpus+) (gic-dist-write (qgic-core g) c 1 #x180 written #xFFFFFFFF)))))
(defdevreg qgic-rd ispendr0   #x10200 :keep 0 :read (aref (qgic-sgi-pend g) (logand cpu 7))
  :write ((let ((c (logand cpu 7)))
            (declare (type u32 c))
            (setf (aref (qgic-sgi-pend g) c) (logior (aref (qgic-sgi-pend g) c) written))
            (when (< c +gic-cpus+) (gic-dist-write (qgic-core g) c 1 #x200 written #xFFFFFFFF)))))
(defdevreg qgic-rd icpendr0   #x10280 :keep 0 :read (aref (qgic-sgi-pend g) (logand cpu 7))
  :write ((let ((c (logand cpu 7)))
            (declare (type u32 c))
            (setf (aref (qgic-sgi-pend g) c) (logand (aref (qgic-sgi-pend g) c) (wrap 32 (lognot written))))
            (when (< c +gic-cpus+) (gic-dist-write (qgic-core g) c 1 #x280 written #xFFFFFFFF)))))

(define-device-access qgic-rd :read qgic-rd-one-read :write qgic-rd-one-write :reset qgic-rd-reg-reset)

(defun qgic-redist-read (g off)
  (declare (type qcom-gic g) (type u32 off))
  (let ((cpu (ash off -17))
        (sub (logand off #x1FFFF)))
    (declare (type u32 cpu sub))
    (if (< cpu +qcom-gic-cpus+)
        (qgic-rd-one-read g cpu sub)
        0)))

(defun qgic-redist-write (g off v mask)
  (declare (type qcom-gic g) (type u32 off v mask))
  (let ((cpu (ash off -17))
        (sub (logand off #x1FFFF)))
    (declare (type u32 cpu sub))
    (when (< cpu +qcom-gic-cpus+)
      (qgic-rd-one-write g cpu sub v mask)))
  nil)

;;; ---- Interrupt line inputs and CPU outputs ---------------------------------------------------

(defun qgic-ppi (g cpu id level)
  (declare (type qcom-gic g) (type u32 cpu id level))
  (when (< cpu +gic-cpus+)
    (gic-ppi (qgic-core g) cpu id level))
  nil)

(defun qgic-spi (g spi level)
  "Drive standard GIC SPI number SPI (0-based; INTID = 32 + SPI, up to SPI 511)."
  (declare (type qcom-gic g) (type u32 spi level))
  (let ((intid (+ 32 spi)))
    (declare (type u32 intid))
    (cond ((< intid +gic-ids+)
           (gic-spi (qgic-core g) intid level))
          ((< intid (+ +gic-ids+ 320))
           (let* ((rel (- intid +gic-ids+))
                  (w (ash rel -5))
                  (b (ash 1 (logand rel 31))))
             (declare (type u32 rel w b))
             (if (/= level 0)
                 (setf (aref (qgic-hspi-line g) w) (logior (aref (qgic-hspi-line g) w) b))
                 (setf (aref (qgic-hspi-line g) w) (logand (aref (qgic-hspi-line g) w) (wrap 32 (lognot b)))))
             (qgic-update-espi g)))))
  nil)

(defun qgic-espi (g espi level)
  "Drive GICv3.1 Extended SPI number ESPI (0-based; INTID = 4096 + ESPI)."
  (declare (type qcom-gic g) (type u32 espi level))
  (when (< espi +qcom-gic-espi-max+)
    (let ((w (ash espi -5))
          (b (ash 1 (logand espi 31))))
      (declare (type u32 w b))
      (if (/= level 0)
          (setf (aref (qgic-espi-line g) w) (logior (aref (qgic-espi-line g) w) b))
          (setf (aref (qgic-espi-line g) w) (logand (aref (qgic-espi-line g) w) (wrap 32 (lognot b)))))
      (qgic-update-espi g)))
  nil)

(defun qgic-irq (g cpu)
  (declare (type qcom-gic g) (type u32 cpu))
  (let ((base (if (< cpu +gic-cpus+) (gic-irq (qgic-core g) cpu) 0)))
    (declare (type u32 base))
    (if (or (/= base 0) (/= (qgic-espi-irq g) 0)) 1 0)))

(defun qgic-fiq (g cpu)
  (declare (type qcom-gic g) (type u32 cpu))
  (if (< cpu +gic-cpus+) (gic-fiq (qgic-core g) cpu) 0))
