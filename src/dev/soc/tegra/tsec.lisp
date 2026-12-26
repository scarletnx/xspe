;;;; tsec.lisp - Tegra's TSEC: a Falcon microcontroller (falcon.lisp) and what its start answers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; As [HEKATE] bdk/sec/tsec.c and tsec_t210.h drive it (the T210 TRM "TSEC",
;;;; not read here: *unverified* beyond that use). Registers by byte:
;;;;
;;;;   1100h CPUCTL: STARTCPU (1) starts the Falcon at BOOTVEC; HALTED (4)
;;;;   the others: the host interface that every Falcon has (falcon.lisp)
;;;;
;;;; Its DMA is described there, and takes physical addresses here (CLIENT
;;;; 0): that the TSEC's own SMMU client (294h, [LINUXFALCON]) matters to a
;;;; driver is *unverified*. The Falcon itself is not described: its ISA is
;;;; not in src/isa, and the firmware it runs is signed and needs keys the
;;;; model does not have. STARTCPU is refused (said once): the Falcon halts
;;;; at once (CPUCTL HALTED) and leaves the mailboxes as they were, so a
;;;; driver that waits for a mailbox times out, as on a TSEC that fails.
;;;;
;;;; An HLE answer, for now (an open issue: whether the TSEC stays HLE is
;;;; not decided; src/sys/nx/README.md): with ANSWER set (the board sets it
;;;; when it has the keys a keygen firmware leaves, sys/nx --keys), STARTCPU
;;;; halts the Falcon with MAILBOX1 B0B0B0B0h, what Atmosphere's fusee
;;;; takes for its tsec_keygen's success ([AMS] libexosphere tsec_api.cpp),
;;;; and counts the answer in ANSWERED; the board puts the keys where the
;;;; firmware would. Nothing of the firmware is run or checked.

(in-package :dev.soc.tegra)

(defstruct (tegra-tsec (:include tegra-falcon) (:conc-name ttsec-))
  (answer 0 :type (unsigned-byte 32))      ; 1: STARTCPU answered as a keygen firmware succeeds (HLE)
  (answered 0 :type (unsigned-byte 32)))   ; the STARTCPUs so answered

(defmacro ttsec-r (t0 off) `(dev-reg ,t0 ,off))

(defun ttsec-reset (ts)
  (declare (type tegra-tsec ts))
  (tfalcon-reset ts)
  (setf (ttsec-answered ts) 0)
  nil)

;;; ---- the registers: by the exact offset, what is not listed reads back ----------------------------------

(defdevice ttsec :size #x100000000 :width 32 :lanes t :aligned t :state (tegra-tsec ts :declared t)
  :rest (dev-read ts off) :rest-write ((dev-store ts off v mask)))

(def-falcon-registers ttsec ts)

(defdevreg ttsec cpuctl #x1100 :place (dev-reg ts #x1100)
  :write ((cond ((and (logbitp 1 (ttsec-r ts off)) (= (ttsec-answer ts) 1))
                 (dev-refuse ts 1 "tegra tsec: HLE: STARTCPU answered as a keygen firmware succeeds (MAILBOX0 0h, MAILBOX1 B0B0B0B0h), "
                             "the firmware not run (an open issue)")
                 (setf (ttsec-r ts #x1040) 0 (ttsec-r ts #x1044) #xB0B0B0B0 (ttsec-r ts off) #x10
                       (ttsec-answered ts) (+ (ttsec-answered ts) 1)
                       (tfalcon-irqstat ts) (logior (tfalcon-irqstat ts) #x10))
                 (tfalcon-update-irq ts))
                ((logbitp 1 (ttsec-r ts off))
                 (dev-refuse ts 0 "tegra tsec: the Falcon is not described (no ISA, signed firmware): it halts at once")
                 (setf (ttsec-r ts off) #x10
                       (tfalcon-irqstat ts) (logior (tfalcon-irqstat ts) #x10))
                 (tfalcon-update-irq ts)))))
(define-device-access ttsec)
