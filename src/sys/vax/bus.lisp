;;;; bus.lisp - DEC VAX I/O space (SBI/CQBIC/UBA/MBA nexus + Q-bus/UNIBUS I/O page, DEFBUSMAP).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Maps VAX physical I/O space (#x20000000..#x20FFFFFF) across all OpenSIMH VAX models:
;;;; Q22/CQBIC I/O page (#x20000000), SBI/CMI/VAXBI/XMI nexus (#x20002000), ICCS/TODR
;;;; clock (#x20004000), DW780 UBA0 (#x20006000), CQBIC bridge (#x20008000), SGEC/DEBNA/
;;;; DEBNI NI (#x20008080), NCR 53C9x SCSI (#x2000C000), RH780 MBA0 (#x20010000),
;;;; QVSS/QDSS video (#x20014000), Console Boot ROM (#x20040000), and UBA0 UNIBUS I/O
;;;; page (#x2013E000) [VAXHB] [SIMH].

(in-package :sys.vax)

(defun vax-unmapped-read16 (a)
  (declare (type u32 a) (ignore a))
  (setq *unmapped* (wrap 64 (+ *unmapped* 1)))
  0)

(defun vax-unmapped-write16 (a v)
  (declare (type u32 a) (type u16 v) (ignore a v))
  (setq *unmapped* (wrap 64 (+ *unmapped* 1)))
  nil)

(defun vax-unmapped-read32 (a)
  (declare (type u32 a) (ignore a))
  (setq *unmapped* (wrap 64 (+ *unmapped* 1)))
  0)

(defun vax-unmapped-write32 (a v)
  (declare (type u32 a v) (ignore a v))
  (setq *unmapped* (wrap 64 (+ *unmapped* 1)))
  nil)

;;; ---- 8 KiB UNIBUS / Q-bus I/O page behind UBA0 or CQBIC ---------------------------

(defbusmap vax-iopage (:bits 13 :sizes (16) :order :le :lanes t :aligned :even
                       :default (:read (vax-unmapped-read16 a)
                                 :write (vax-unmapped-write16 a v)
                                 :peek 0))
  (dh11   #o00020 16 :read (dev.io.dh11:dh11-read *dh11* off)
                     :write (dev.io.dh11:dh11-write *dh11* off v mask))
  (dmc11  #o00070  8 :read (dev.net.dmc11:dmc11-read *dmc11* off)
                     :write (dev.net.dmc11:dmc11-write *dmc11* off v mask))
  (dz11   #o00100  8 :read (dev.io.dz11:dz11-read *dz11* off)
                     :write (dev.io.dz11:dz11-write *dz11* off v mask))
  (imp    #o07000 16 :read (dev.net.imp:imp-read *imp* off)
                     :write (dev.net.imp:imp-write *imp* off v mask))
  (vt11   #o12000 16 :when (= (vax-has-video-p) 1)
                     :read (dev.video.vt11:vt11-read *vt11* off)
                     :write (dev.video.vt11:vt11-write *vt11* off v mask))
  (mscp   #o12150  4 :read (dev.storage.mscp:mscp-read *mscp* off)
                     :write (dev.storage.mscp:mscp-write *mscp* off v mask))
  (ht11   #o12440 32 :read (dev.storage.ht11:ht11-read *ht11* off)
                     :write (dev.storage.ht11:ht11-write *ht11* off v mask))
  (tm11   #o12520 16 :read (dev.storage.tm11:tm11-read *tm11* off)
                     :write (dev.storage.tm11:tm11-write *tm11* off v mask))
  (kw11-p #o12540  6 :read (dev.timer.kw11:kw11-read *kw11* (+ off 4))
                     :write (dev.timer.kw11:kw11-write *kw11* (+ off 4) v mask))
  (rl11   #o14400 16 :read (dev.storage.rl11:rl11-read *rl11* off)
                     :write (dev.storage.rl11:rl11-write *rl11* off v mask))
  (deqna  #o14440 16 :when (= (vax-has-qbus-p) 1)
                     :read (dev.net.deqna:deqna-read *deqna* off)
                     :write (dev.net.deqna:deqna-write *deqna* off v mask))
  (tmscp  #o14500  4 :read (dev.storage.tmscp:tmscp-read *tmscp* off)
                     :write (dev.storage.tmscp:tmscp-write *tmscp* off v mask))
  (deuna  #o14510  8 :when (= (vax-has-uba-p) 1)
                     :read (dev.net.deuna:deuna-read *deuna* off)
                     :write (dev.net.deuna:deuna-write *deuna* off v mask))
  (tu58   #o16500  8 :read (dev.storage.tu58:tu58-read *tu58* off)
                     :write (dev.storage.tu58:tu58-write *tu58* off v mask))
  (rp11   #o16700 64 :read (dev.storage.rp11:rp11-read *rp11* off)
                     :write (dev.storage.rp11:rp11-write *rp11* off v mask))
  (cr11   #o17160  8 :read (dev.io.cr11:cr11-read *cr11* off)
                     :write (dev.io.cr11:cr11-write *cr11* off v mask))
  (rx11   #o17170  4 :read (dev.storage.rx11:rx11-read *rx11* off)
                     :write (dev.storage.rx11:rx11-write *rx11* off v mask))
  (rk11   #o17400 16 :read (dev.storage.rk11:rk11-read *rk11* off)
                     :write (dev.storage.rk11:rk11-write *rk11* off v mask))
  (hk11   #o17440 32 :read (dev.storage.rk11:rk611-read *rk611* off)
                     :write (dev.storage.rk11:rk611-write *rk611* off v mask))
  (lp11   #o17514  4 :read (dev.io.cr11:lp11-read *lp11* off)
                     :write (dev.io.cr11:lp11-write *lp11* off v mask))
  (kw11-l #o17546  2 :read (dev.timer.kw11:kw11-read *kw11* 0)
                     :write (dev.timer.kw11:kw11-write *kw11* 0 v mask))
  (pc11   #o17550  8 :read (dev.io.pc11:pc11-read *pc11* off)
                     :write (dev.io.pc11:pc11-write *pc11* off v mask))
  (dl11   #o17560  8 :read (dev.io.dl11:dl11-read *dl11* off)
                     :write (dev.io.dl11:dl11-write *dl11* off v mask)))

(defun vax-iopage-read32 (off)
  "Bridge a 32-bit VAX I/O space read at OFF into two 16-bit Q-bus/UNIBUS I/O page reads."
  (declare (type u32 off))
  (let* ((a0 (logand off #x1FFE))
         (a1 (logand (+ a0 2) #x1FFE))
         (lo (vax-iopage-read16 a0))
         (hi (vax-iopage-read16 a1)))
    (declare (type u32 a0 a1) (type u16 lo hi))
    (logior lo (ash hi 16))))

(defun vax-iopage-write32 (off v mask)
  "Bridge a 32-bit VAX I/O space write at OFF into 16-bit Q-bus/UNIBUS I/O page writes."
  (declare (type u32 off v mask))
  (let ((a0 (logand off #x1FFE))
        (a1 (logand (+ (logand off #x1FFE) 2) #x1FFE))
        (mlo (wrap 16 mask))
        (mhi (wrap 16 (ash mask -16))))
    (declare (type u32 a0 a1) (type u16 mlo mhi))
    (when (/= mlo 0)
      (vax-iopage-write16 a0 (wrap 16 v) mlo))
    (when (/= mhi 0)
      (vax-iopage-write16 a1 (wrap 16 (ash v -16)) mhi)))
  nil)

(defun vax-scsi-read32 (off)
  "Read NCR 53C9x SCSI register on VAXstation 3100/4000."
  (declare (type u32 off))
  (dev.storage.scsi:esp53c9x-read *esp* (logand (ash off -2) 15)))

(defun vax-scsi-write32 (off v mask)
  "Write NCR 53C9x SCSI register on VAXstation 3100/4000."
  (declare (type u32 off v mask) (ignore mask))
  (dev.storage.scsi:esp53c9x-write *esp* (logand (ash off -2) 15) (wrap 8 v))
  nil)

(defun vax-qvss-read32 (off)
  "Read QVSS (VCB01) VAXstation workstation graphics register."
  (declare (type u32 off))
  (dev.video.vt11:qvss-read *qvss* (logand off #x3E)))

(defun vax-qvss-write32 (off v mask)
  "Write QVSS (VCB01) VAXstation workstation graphics register."
  (declare (type u32 off v mask))
  (dev.video.vt11:qvss-write *qvss* (logand off #x3E) (wrap 16 v) (wrap 16 mask))
  nil)

(defun vax-qdss-read32 (off)
  "Read QDSS (VCB02) VAXstation workstation graphics register."
  (declare (type u32 off))
  (dev.video.vt11:qdss-read *qdss* (logand off #x1FE)))

(defun vax-qdss-write32 (off v mask)
  "Write QDSS (VCB02) VAXstation workstation graphics register."
  (declare (type u32 off v mask))
  (dev.video.vt11:qdss-write *qdss* (logand off #x1FE) (wrap 16 v) (wrap 16 mask))
  nil)

;;; ---- VAX #x20000000..#x20FFFFFF system I/O space (24-bit offset) ------------------

(defbusmap vax-nexus (:bits 24 :sizes (32) :order :le :lanes t :aligned t
                      :default (:read (vax-unmapped-read32 a)
                                :write (vax-unmapped-write32 a v)
                                :peek 0))
  ;; MicroVAX / VAXstation Q22 8 KiB I/O page (#x20000000)
  (qbus-io #x000000 #x002000 :when (= (vax-has-qbus-p) 1)
                             :read (vax-iopage-read32 off)
                             :write (vax-iopage-write32 off v mask))
  ;; SBI / CMI / VAXBI / XMI system bus nexus registers (#x20002000)
  (sbi     #x002000 #x001000 :when (= (vax-has-sbi-p) 1)
                             :read (dev.bus.sbi:sbi-read *sbi* off)
                             :write (dev.bus.sbi:sbi-write *sbi* off v mask))
  ;; VAX ICCS / NICR / ICR / TODR interval clock aperture (#x20004000)
  (clock   #x004000 #x000010 :read (dev.timer.kw11:kw11-vax-read *kw11* off)
                             :write (dev.timer.kw11:kw11-vax-write *kw11* off v mask))
  ;; DW780 / DW750 UNIBUS adapter registers (#x20006000)
  (uba0    #x006000 #x001000 :when (= (vax-has-uba-p) 1)
                             :read (dev.bus.unibus:unibus-read *unibus* off)
                             :write (dev.bus.unibus:unibus-write *unibus* off v mask))
  ;; CQBIC MicroVAX Q-bus interconnect bridge (#x20008000)
  (cqbic   #x008000 #x000020 :when (= (vax-has-qbus-p) 1)
                             :read (dev.bus.sbi:sbi-cqbic-read *sbi* off)
                             :write (dev.bus.sbi:sbi-cqbic-write *sbi* off v mask))
  ;; SGEC / DEBNA / DEBNI network controller (#x20008080)
  (ni      #x008080 #x000040 :when (= (vax-has-ni-p) 1)
                             :read (dev.net.ni:ni-read *ni* off)
                             :write (dev.net.ni:ni-write *ni* off v mask))
  ;; VAXstation 3100/4000 NCR 53C9x SCSI controller (#x2000C000)
  (scsi    #x00C000 #x000100 :when (= (vax-has-scsi-p) 1)
                             :read (vax-scsi-read32 off)
                             :write (vax-scsi-write32 off v mask))
  ;; RH780 MASSBUS adapter MBA0 (#x20010000)
  (mba0    #x010000 #x001000 :when (= (vax-has-mba-p) 1)
                             :read (dev.bus.massbus:massbus-rh780-read *massbus* off)
                             :write (dev.bus.massbus:massbus-rh780-write *massbus* off v mask))
  ;; QVSS (VCB01) and QDSS (VCB02) VAXstation graphics apertures (#x20014000, #x20014200)
  (qvss    #x014000 #x000040 :when (= (vax-has-video-p) 1)
                             :read (vax-qvss-read32 off)
                             :write (vax-qvss-write32 off v mask))
  (qdss    #x014200 #x000200 :when (= (vax-has-video-p) 1)
                             :read (vax-qdss-read32 off)
                             :write (vax-qdss-write32 off v mask))
  ;; Console Boot ROM (#x20040000..#x200BFFFF)
  (rom     #x040000 #x080000 :rom +rom-mem+)
  ;; UBA0 UNIBUS 8 KiB I/O page (#x2013E000..#x2013FFFF)
  (uba-io  #x13E000 #x002000 :when (= (vax-has-uba-p) 1)
                             :read (vax-iopage-read32 off)
                             :write (vax-iopage-write32 off v mask)))

;;; ---- Physical read/write entrypoints ----------------------------------------------

(defun vax-io-read32 (pa)
  "Read 32-bit longword from VAX I/O space address PA (#x20000000..#x20FFFFFF)."
  (declare (type u32 pa))
  (vax-nexus-read32 (logand pa #x00FFFFFC)))

(defun vax-io-write32 (pa v mask)
  "Write 32-bit longword V under lane mask MASK to VAX I/O space address PA."
  (declare (type u32 pa v mask))
  (vax-nexus-write32 (logand pa #x00FFFFFC) v mask)
  nil)

(defun vax-phys-read (pa size)
  "Read SIZE bytes (1/2/4) little-endian from VAX physical address PA."
  (declare (type u32 pa size))
  (cond
    ((< pa *ram-bytes*)
     (case size
       (1 (mem-read 8 pa))
       (2 (mem-read 16 pa :le))
       (t (mem-read 32 pa :le))))
    ((and (>= pa #x20000000) (< pa #x21000000))
     (let* ((w (vax-io-read32 pa))
            (shift (* 8 (logand pa 3))))
       (declare (type u32 w shift))
       (case size
         (1 (ldb (byte 8 shift) w))
         (2 (ldb (byte 16 shift) w))
         (t w))))
    (t
     (setq *unmapped* (wrap 64 (+ *unmapped* 1)))
     0)))

(defun vax-phys-write (pa size v)
  "Write SIZE bytes (1/2/4) little-endian V to VAX physical address PA."
  (declare (type u32 pa size v))
  (cond
    ((< pa *ram-bytes*)
     (case size
       (1 (mem-write 8 pa (wrap 8 v)))
       (2 (mem-write 16 pa (wrap 16 v) :le))
       (t (mem-write 32 pa v :le))))
    ((and (>= pa #x20000000) (< pa #x21000000))
     (let* ((shift (* 8 (logand pa 3)))
            (mask (case size
                    (1 (ash #xFF shift))
                    (2 (ash #xFFFF shift))
                    (t #xFFFFFFFF))))
       (declare (type u32 shift mask))
       (vax-io-write32 pa (wrap 32 (ash v shift)) mask)))
    (t
     (setq *unmapped* (wrap 64 (+ *unmapped* 1)))))
  nil)
