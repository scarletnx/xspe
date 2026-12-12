;;;; sys.lisp - C-SKY ABIv1 and ABIv2 system, control register, trap, barrier and halt instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.csky)

(defun csky-v1-psr-mask (bits)
  "Map ABIv1 psrset/psrclr 3-bit mask (ie=1, fe=2, ee=4; 0=af) to PSR bit positions."
  (declare (type (unsigned-byte 32) bits))
  (if (= bits 0)
      #x00000002
      (logior (if (/= (logand bits 1) 0) #x40 0)
              (if (/= (logand bits 2) 0) #x10 0)
              (if (/= (logand bits 4) 0) #x100 0))))

(defun csky-v2-psr-mask (bits)
  "Map ABIv2 psrset/psrclr 5-bit mask (ee=8, ie=4, fe=2, af=1) to PSR bit positions."
  (declare (type (unsigned-byte 32) bits))
  (logior (if (/= (logand bits 8) 0) #x100 0)
          (if (/= (logand bits 4) 0) #x40 0)
          (if (/= (logand bits 2) 0) #x10 0)
          (if (/= (logand bits 1) 0) #x02 0)))

;;; ====================================================================
;;; ABIv1 (CK610) system instructions
;;; ====================================================================

(defcsky v1.nop (:doc "nop") nil)
(defcsky v1.sync (:doc "sync") nil)
(defcsky v1.idly4 (:doc "idly4") nil)
(defcsky v1.bkpt (:doc "bkpt") (raise :bkpt))

(defcsky v1.stop (:doc "stop") (setf (csky-stop cpu) 1))
(defcsky v1.wait (:doc "wait") (setf (csky-stop cpu) 1))
(defcsky v1.doze (:doc "doze") (setf (csky-stop cpu) 1))

(defcsky v1.trap (:doc "trap imm2")
  (case o0
    (0 (raise :trap0))
    (1 (raise :trap1))
    (2 (raise :trap2))
    (t (raise :trap3))))

(defcsky v1.rte (:doc "rte (return from exception)")
  (set-reg cr +cr-psr+ (reg cr +cr-epsr+))
  (branch-now (reg cr +cr-epc+)))

(defcsky v1.rfi (:doc "rfi (return from fast interrupt)")
  (set-reg cr +cr-psr+ (reg cr +cr-fpsr+))
  (branch-now (reg cr +cr-fpc+)))

(defcsky v1.mfcr (:doc "mfcr rx, crN")
  (set-reg r o0 (reg cr (cr-flat-idx 0 o1))))

(defcsky v1.mtcr (:doc "mtcr rx, crN")
  (set-reg cr (cr-flat-idx 0 o1) (reg r o0)))

(defcsky v1.psrset (:doc "psrset bits")
  (set-reg cr +cr-psr+ (logior (reg cr +cr-psr+) (csky-v1-psr-mask o0))))

(defcsky v1.psrclr (:doc "psrclr bits")
  (set-reg cr +cr-psr+ (logand (reg cr +cr-psr+) (logxor #xFFFFFFFF (csky-v1-psr-mask o0)))))

;;; ====================================================================
;;; ABIv2 (CK801..CK860) system instructions
;;; ====================================================================

(defcsky nop.16 (:doc "nop16") nil)
(defcsky nop.32 (:doc "nop32") nil)
(defcsky idly.32 (:doc "idly32 oimm5") nil)
(defcsky bkpt.16 (:doc "bkpt16") (raise :bkpt))

(defcsky stop.32 (:doc "stop32") (setf (csky-stop cpu) 1))
(defcsky wait.32 (:doc "wait32") (setf (csky-stop cpu) 1))
(defcsky doze.32 (:doc "doze32") (setf (csky-stop cpu) 1))
(defcsky we.32 (:doc "we32 (wait for event)") (setf (csky-stop cpu) 1))
(defcsky se.32 (:doc "se32 (send event)") nil)

(defcsky trap.32 (:doc "trap32 imm2")
  (case o0
    (0 (raise :trap0))
    (1 (raise :trap1))
    (2 (raise :trap2))
    (t (raise :trap3))))

(defcsky rte.32 (:doc "rte32 (return from exception)")
  (set-reg cr +cr-psr+ (reg cr +cr-epsr+))
  (branch-now (reg cr +cr-epc+)))

(defcsky rfi.32 (:doc "rfi32 (return from fast interrupt)")
  (set-reg cr +cr-psr+ (reg cr +cr-fpsr+))
  (branch-now (reg cr +cr-fpc+)))

(defcsky mfcr.32 (:doc "mfcr32 rz, cr<reg, bank>")
  (let ((bank (ash o1 -5)) (regno (logand o1 #x1f)))
    (set-reg r o0 (reg cr (cr-flat-idx bank regno)))))

(defcsky mtcr.32 (:doc "mtcr32 rx, cr<reg, bank>")
  (set-reg cr (cr-flat-idx o1a o1b) (reg r o0)))

(defcsky psrset.32 (:doc "psrset32 bits")
  (set-reg cr +cr-psr+ (logior (reg cr +cr-psr+) (csky-v2-psr-mask o0))))

(defcsky psrclr.32 (:doc "psrclr32 bits")
  (set-reg cr +cr-psr+ (logand (reg cr +cr-psr+) (logxor #xFFFFFFFF (csky-v2-psr-mask o0)))))

;; Barriers, prefetches and cache/TLB maintenance (architectural no-ops on flat RAM)
(defcsky sync.32 (:doc "sync imm5") nil)
(defcsky sync.i.32 (:doc "sync.i") nil)
(defcsky sync.s.32 (:doc "sync.s") nil)
(defcsky sync.is.32 (:doc "sync.is") nil)
(defcsky bar.brwarw.32 (:doc "bar.brwarw") nil)
(defcsky bar.brwarws.32 (:doc "bar.brwarws") nil)
(defcsky bar.brar.32 (:doc "bar.brar") nil)
(defcsky bar.brars.32 (:doc "bar.brars") nil)
(defcsky bar.bwaw.32 (:doc "bar.bwaw") nil)
(defcsky bar.bwaws.32 (:doc "bar.bwaws") nil)
(defcsky pldr.32 (:doc "pldr") nil)
(defcsky pldw.32 (:doc "pldw") nil)
(defcsky icache.iall.32 (:doc "icache.iall") nil)
(defcsky icache.ialls.32 (:doc "icache.ialls") nil)
(defcsky icache.iva.32 (:doc "icache.iva") nil)
(defcsky dcache.iall.32 (:doc "dcache.iall") nil)
(defcsky dcache.iva.32 (:doc "dcache.iva") nil)
(defcsky dcache.isw.32 (:doc "dcache.isw") nil)
(defcsky dcache.call.32 (:doc "dcache.call") nil)
(defcsky dcache.cva.32 (:doc "dcache.cva") nil)
(defcsky dcache.cval1.32 (:doc "dcache.cval1") nil)
(defcsky dcache.csw.32 (:doc "dcache.csw") nil)
(defcsky dcache.ciall.32 (:doc "dcache.ciall") nil)
(defcsky dcache.civa.32 (:doc "dcache.civa") nil)
(defcsky dcache.cisw.32 (:doc "dcache.cisw") nil)
(defcsky l2cache.iall.32 (:doc "l2cache.iall") nil)
(defcsky l2cache.call.32 (:doc "l2cache.call") nil)
(defcsky l2cache.ciall.32 (:doc "l2cache.ciall") nil)
(defcsky tlbi.all.32 (:doc "tlbi.all") nil)
(defcsky tlbi.alls.32 (:doc "tlbi.alls") nil)
(defcsky tlbi.va.32 (:doc "tlbi.va") nil)
(defcsky tlbi.vas.32 (:doc "tlbi.vas") nil)
(defcsky tlbi.vaa.32 (:doc "tlbi.vaa") nil)
(defcsky tlbi.vaas.32 (:doc "tlbi.vaas") nil)
(defcsky tlbi.asid.32 (:doc "tlbi.asid") nil)
(defcsky tlbi.asids.32 (:doc "tlbi.asids") nil)
