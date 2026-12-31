;;;; recglue.lisp - the PS3 entry's uses of the recompiler (src/rec), with norec.lisp in their place in a
;;;; build whose guests run in their interpreters only (XSPE_MACHINE_INTERP).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.ps3.rec
  (:use :cl :core :lib)
  (:export #:ps3-rec-built #:ps3-rec-options #:ps3-spu-rec-on #:ps3-spu-lockstep-on #:ps3-rec-reset
           #:ps3-rec-status #:ps3-rec-summary #:ps3-rec-lockstep-summary #:ps3-pretranslate-boot))

(in-package :sys.ps3.rec)

;; a build may recompile the PPU and interpret the SPUs: its host has the PPU's pair and not the SPU's (A64's)
(defmacro with-spu-rec (form &optional else)
  "FORM where the build recompiles the SPUs (the SPU has a register map onto the host, src/rec/spu<host>m.lisp,
   which loads before this), else ELSE"
  (if (assoc :spu rec::*rec-regmaps*) form else))

(defun ps3-rec-options (ppu spu lockstep mode-check)
  "the PPU recompiled when PPU is 1, the SPUs when SPU is 1, each SPU block checked when LOCKSTEP is 1, each PPU block's
   mode against the thread's when MODE-CHECK is 1"
  (declare (type u8 ppu spu lockstep mode-check))
  (setq rec:*rec-enabled* ppu rec::*rec-mode-check* mode-check)
  (with-spu-rec (progn (setq rec::*spu-rec-enabled* spu)
                       (rec::spu-rec-set-lockstep lockstep)))
  nil)

;; 1 when the build has the recompiler
(defun ps3-rec-built () 1)
(defun ps3-spu-rec-on () (with-spu-rec (if (= rec::*spu-rec-enabled* 0) 0 1) 0))
(defun ps3-spu-lockstep-on () (with-spu-rec (if (= rec::*spu-rec-lockstep* 0) 0 1) 0))
(defun ps3-rec-reset ()
  (rec:rec-reset)
  (with-ppu-disc
    (setq *ps3-pretrans-rem* (rec::rec-pretrans-budget)
          sys.ps3.lv2:*prx-pretrans-runtime* (if (= rec:*rec-enabled* 0) 0 1)))
  nil)

(defun ps3-rec-status ()
  "the code cache's part of the control mode's status line: KiB in use (the PPU's blocks are found by address,
   the SPUs' by content), KiB made since the boot, blocks in the PPU's table, the SPUs' translations, resets,
   the SPUs' epochs"
  (say-on 0 " code KiB " (udec (floor (rec::host-code-used) 1024))
          " ppu " (udec (floor (aref rec::*rec-used-by* rec::+rec-by-address+) 1024))
          " spu " (udec (floor (aref rec::*rec-used-by* rec::+rec-by-content+) 1024))
          " made ppu " (udec (floor (aref rec::*rec-made-by* rec::+rec-by-address+) 1024))
          " spu " (udec (floor (aref rec::*rec-made-by* rec::+rec-by-content+) 1024))
          " ppu blocks " (udec rec::*rec-held*) " spu blocks " (udec (with-spu-rec rec::*lcode-blocks* 0))
          " resets " (udec rec:*rec-resets*) " spu epochs " (udec (rec::lcode-bumps))))

(defmacro ps3-rec-say-interp-top10 ()
  (let ((p (find-package :rec)))
    (when p
      `(progn
         ,@(loop for name in '("REC-SAY-INTERP-TOP10" "SPU-REC-SAY-INTERP-TOP10" "SPU-REC-SAY-LEAVES")
                 for fn = (find-symbol name p)
                 when (and fn (fboundp fn))
                 collect `(when (>= *fmt-verbose* 1) (,fn)))))))

(defun ps3-rec-summary ()
  "the run summary's lines of the recompiler"
  (say-on 1 "run: blocks " (udec rec:*rec-blocks*) ", entered " (udec (rec:rec-entered))
          ", went on through links " (udec (rec:rec-linked))
          ", native " (udec rec:*rec-native*) ", interpreted " (udec rec:*rec-fallback*)
          ", code cache full " (udec rec:*rec-resets*))
  (when (> rec::*rec-devirt-exits* 0)
    (say-on 1 ", devirt " (udec rec::*rec-devirt-exits*)))
  (when (> rec::*rec-modes-n* 1)    ; the first is the start's
    (say-on 1 ", modes beside the start's:")
    (loop for i from 1 below rec::*rec-modes-n*
          do (say-on 1 " " (hex (aref rec::*rec-modes* i) 8) " in " (udec (aref rec::*rec-mode-blocks* i)))))
  (when (>= *fmt-verbose* 1) (host-newline))
  (say 1 "run: instructions in blocks " (udec (rec:rec-ran)) ", native " (udec (rec:rec-ran-native)))
  (ps3-rec-say-interp-top10)
  (when (>= *fmt-verbose* 1) (rec::rec-say-cache))
  (unless (= rec::*rec-overruns* 0)
    (say 0 "run: instructions interpreted for want of scratch registers " (udec rec::*rec-overruns*)))
  (unless (= rec:*rec-lock-waits* 0)
    (say 1 "run: translations that waited for another thread's " (udec rec:*rec-lock-waits*)))
  (with-spu-rec
    (unless (= (rec::lcode-entered) 0)
      (say 1 "run: spu blocks " (udec rec::*lcode-blocks*) ", found by content " (udec (rec::lcode-found))
           ", new epochs " (udec (rec::lcode-bumps)) ", pages come back " (udec (rec::lcode-back))
           ", entered " (udec (rec::lcode-entered))
           ", instructions in them " (udec (rec::lcode-ran)) ", natively " (udec (rec::lcode-ran-native)))))
  nil)

(defun ps3-rec-lockstep-summary ()
  "the SPU lockstep's line, when it ran"
  (with-spu-rec
    (unless (= rec::*spu-rec-lockstep* 0)
      (say 0 "run: spu lockstep: blocks checked " (udec rec::*spu-rec-checked*)
           " (" (udec rec::*spu-rec-calls*) " up to a call into the machine)"
           ", mismatches " (udec rec::*spu-rec-mismatches*) ", stale " (udec (rec::lcode-stale-count)))))
  nil)

;;; ---- PPU ahead-of-time discovery, pre-translation, and persistent disk cache (#5404) --------------

(defmacro with-ppu-disc (form &optional else)
  "FORM when REC-PPU-DISC-PRETRANSLATE was generated for this build (PS3 HLE/MLE), else ELSE"
  (let* ((p (find-package :rec))
         (fn (and p (find-symbol "REC-PPU-DISC-PRETRANSLATE" p))))
    (if (and fn (fboundp fn)) form else)))

(declaim (type u32 *ps3-pretrans-rem*))
(defparameter *ps3-pretrans-rem* 0 "remaining derived pre-translation block budget across boot and runtime PRX loads")

(defun ps3-seed-opd (opd tlo thi)
  "Dereference a 32-bit PS3 PPC64-ELF OPD at OPD and seed its entry PC if inside [TLO, THI)."
  (declare (type u32 opd) (type u64 tlo thi) (ignorable opd tlo thi))
  (with-ppu-disc
    (when (and (/= opd 0) (= (logand opd 3) 0) (< opd #xFFFFFFFC))
      (let ((ep (the u64 (mem-read 32 opd))))
        (declare (type u64 ep))
        (when (and (>= ep tlo) (< ep thi) (= (logand ep 3) 0))
          (rec::rec-ppu-disc-seed ep tlo thi)))))
  nil)

(defun ps3-seed-libent (start end tlo thi)
  "Seed every exported function OPD in libent table [START, END) whose entry PC lies in [TLO, THI)."
  (declare (type u32 start end) (type u64 tlo thi) (ignorable start end tlo thi))
  (with-ppu-disc
    (when (and (/= start 0) (< start end))
      (let ((p start))
        (declare (type u32 p))
        (loop while (<= (+ (the u64 p) 28) (the u64 end)) do
          (let ((nfunc (guest-ref sys.ps3.lv2::prx-lib sys.ps3.lv2::num-func p))
                (addrs (guest-ref sys.ps3.lv2::prx-lib sys.ps3.lv2::addrs p))
                (next (sys.ps3.lv2:prx-libent-next p)))
            (declare (type u32 nfunc addrs next))
            (when (and (/= addrs 0) (= (logand addrs 3) 0) (> nfunc 0))
              (dotimes (i nfunc)
                (let ((a (+ (the u64 addrs) (* 4 (the u64 i)))))
                  (declare (type u64 a))
                  (when (>= a #xFFFFFFFC) (return))
                  (ps3-seed-opd (mem-read 32 (wrap 32 a)) tlo thi))))
            (when (<= next p) (return))
            (setq p next))))))
  nil)

(defun ps3-seed-opds-in-range (dlo dhi toc tlo thi)
  "Scan non-executable initialized segment [DLO, DHI) for 8-byte PS3 PPC64-ELF OPDs (entry, TOC)
   and seed every valid entry PC inside [TLO, THI)."
  (declare (type u64 dlo dhi tlo thi) (type u32 toc) (ignorable dlo dhi toc tlo thi))
  (with-ppu-disc
    (when (and (/= toc 0) (= (logand toc 3) 0) (< dlo dhi))
      (let ((p (logand (+ dlo 3) (lognot 3))))
        (declare (type u64 p))
        (loop while (and (< p dhi) (>= (- dhi p) 8)) do
          (if (= (mem-read 32 (wrap 32 (+ p 4))) toc)
              (let ((ep (the u64 (mem-read 32 (wrap 32 p)))))
                (declare (type u64 ep))
                (when (and (= (logand ep 3) 0) (>= ep tlo) (< ep thi)
                           (/= (rec::rec-ppu-disc-classify (rec::rec-fetch ep) ep) rec::+disc-kind-invalid+))
                  (rec::rec-ppu-disc-aux-seed ep tlo thi))
                (setq p (+ p 8)))
              (setq p (+ p 4)))))))
  nil)

(defun ps3-pretranslate-elf (budget)
  "Discover and pre-translate the main PPU executable's executable segments -> blocks translated/loaded."
  (declare (type u32 budget) (ignorable budget))
  (with-ppu-disc
    (let* ((rem budget)
           (total 0)
           (nseg (min sys.ps3.lv2:*prog-segments* 16))
           (entry sys.ps3.loader:*elf-entry*)
           (toc (if (and (/= entry 0) (= (logand entry 3) 0) (< entry #xFFFFFFF8))
                    (mem-read 32 (+ entry 4))
                    0)))
      (declare (type u32 rem total nseg entry toc))
      (dotimes (i nseg)
        (when (= rem 0) (return))
        (let ((from (aref sys.ps3.lv2:*prog-segment-from* i))
              (last (aref sys.ps3.lv2:*prog-segment-last* i))
              (fsz (aref sys.ps3.lv2:*prog-segment-filesz* i))
              (flags (aref sys.ps3.lv2:*prog-segment-flags* i)))
          (declare (type u32 from last fsz flags))
          (when (and (logbitp 0 flags) (> fsz 0))
            (let* ((tlo (the u64 from))
                   (seg-end (+ (the u64 last) 1))
                   (thi (min seg-end (+ tlo (the u64 fsz)))))
              (declare (type u64 tlo seg-end thi))
              (when (< tlo thi)
                (rec::rec-ppu-disc-begin)
                (ps3-seed-opd entry tlo thi)
                (ps3-seed-libent sys.ps3.loader:*elf-exports* sys.ps3.loader:*elf-exports-end* tlo thi)
                (dotimes (k sys.ps3.loader:ps3-rtti-nmethods)
                  (let ((a (sys.ps3.loader:ps3-rtti-method k)))
                    (declare (type u64 a))
                    (when (and (>= a tlo) (< a thi))
                      (rec::rec-ppu-disc-rtti-seed a tlo thi))))
                (dotimes (j nseg)
                  (let ((dfrom (aref sys.ps3.lv2:*prog-segment-from* j))
                        (dlast (aref sys.ps3.lv2:*prog-segment-last* j))
                        (dfsz (aref sys.ps3.lv2:*prog-segment-filesz* j))
                        (dflags (aref sys.ps3.lv2:*prog-segment-flags* j)))
                    (declare (type u32 dfrom dlast dfsz dflags))
                    (when (and (not (logbitp 0 dflags)) (>= dfsz 8))
                      (let* ((dlo (the u64 dfrom))
                             (dhi (min (+ (the u64 dlast) 1) (+ dlo (the u64 dfsz)))))
                        (declare (type u64 dlo dhi))
                        (ps3-seed-opds-in-range dlo dhi toc tlo thi)))))
                (let ((done (rec::rec-ppu-disc-pretranslate tlo thi rem)))
                  (declare (type u32 done))
                  (setq total (+ total done)
                        rem (if (>= done rem) 0 (- rem done)))))))))
      total)
    0))

(defun ps3-pretranslate-prx-slot (slot budget)
  "Discover and pre-translate PRX module SLOT's executable segments -> blocks translated/loaded."
  (declare (type u32 slot budget) (ignorable slot budget))
  (with-ppu-disc
    (let* ((rem budget)
           (total 0)
           (nseg (min (aref sys.ps3.lv2:*prx-seg-count* slot) sys.ps3.lv2:prx-seg-max))
           (toc (aref sys.ps3.lv2:*prx-toc* slot)))
      (declare (type u32 rem total nseg toc))
      (dotimes (i nseg)
        (when (= rem 0) (return))
        (let* ((k (+ (* slot sys.ps3.lv2:prx-seg-max) i))
               (base (aref sys.ps3.lv2:*prx-seg* k))
               (fsz (aref sys.ps3.lv2:*prx-seg-filesz* k))
               (flags (aref sys.ps3.lv2:*prx-seg-flags* k)))
          (declare (type u32 k base fsz flags))
          (when (and (/= base 0) (> fsz 0) (logbitp 0 flags))
            (let* ((tlo (the u64 base))
                   (thi (+ tlo (the u64 fsz))))
              (declare (type u64 tlo thi))
              (when (< tlo thi)
                (rec::rec-ppu-disc-begin)
                (ps3-seed-opd (aref sys.ps3.lv2:*prx-start* slot) tlo thi)
                (ps3-seed-opd (aref sys.ps3.lv2:*prx-stop* slot) tlo thi)
                (ps3-seed-opd (aref sys.ps3.lv2:*prx-prologue* slot) tlo thi)
                (ps3-seed-opd (aref sys.ps3.lv2:*prx-epilogue* slot) tlo thi)
                (ps3-seed-libent (aref sys.ps3.lv2:*prx-exports* slot)
                                 (aref sys.ps3.lv2:*prx-exports-end* slot) tlo thi)
                (dotimes (j nseg)
                  (let* ((dk (+ (* slot sys.ps3.lv2:prx-seg-max) j))
                         (dbase (aref sys.ps3.lv2:*prx-seg* dk))
                         (dfsz (aref sys.ps3.lv2:*prx-seg-filesz* dk))
                         (dflags (aref sys.ps3.lv2:*prx-seg-flags* dk)))
                    (declare (type u32 dk dbase dfsz dflags))
                    (when (and (/= dbase 0) (>= dfsz 8) (not (logbitp 0 dflags)))
                      (ps3-seed-opds-in-range (the u64 dbase) (+ (the u64 dbase) (the u64 dfsz)) toc tlo thi))))
                (let ((done (rec::rec-ppu-disc-pretranslate tlo thi rem)))
                  (declare (type u32 done))
                  (setq total (+ total done)
                        rem (if (>= done rem) 0 (- rem done)))))))))
      total)
    0))

(defun ps3-pretranslate-boot ()
  "Pre-translate the booted PS3 executable and any boot-loaded PRX modules (such as liblv2.sprx in MLE)
   using the derived code-cache headroom budget -> total blocks translated or restored from disk cache."
  (with-ppu-disc
    (if (= rec:*rec-enabled* 0)
        0
        (let ((rem (rec::rec-pretrans-budget))
              (total 0)
              (mods 1))
          (declare (type u32 rem total mods))
          (let ((done (ps3-pretranslate-elf rem)))
            (declare (type u32 done))
            (setq total (+ total done)
                  rem (if (>= done rem) 0 (- rem done))))
          (dotimes (slot sys.ps3.lv2:prx-max)
            (when (= rem 0) (return))
            (let ((st (aref sys.ps3.lv2:*prx-state* slot)))
              (declare (type u8 st))
              (when (or (= st sys.ps3.lv2:prx-loaded) (= st sys.ps3.lv2:prx-started))
                (let ((done (ps3-pretranslate-prx-slot slot rem)))
                  (declare (type u32 done))
                  (when (> done 0) (setq mods (+ mods 1)))
                  (setq total (+ total done)
                        rem (if (>= done rem) 0 (- rem done)))))))
          (setq *ps3-pretrans-rem* rem
                sys.ps3.lv2:*prx-pretrans-runtime* 1)
          (when (> total 0)
            (say 2 "ps3: pre-translated " (udec total) " blocks across " (udec mods) " modules ("
                 (udec rec::*rec-aot-cache-loaded*) " from disk cache, "
                 (udec rec::*rec-aot-cache-saved*) " saved)"))
          (when (> rec::*rec-aot-cache-omitted* 0)
            (say 2 "ps3: aot-cache omitted " (udec rec::*rec-aot-cache-omitted*) " blocks (cache cap reached)"))
          total))
    0))

(defun sys.ps3.lv2:prx-on-loaded (slot)
  "Quiesce other host threads under sched_lock, drain any pending stale-code drops without rec-stop-world
   re-entrancy, and pre-translate newly loaded PRX SLOT from disk cache or CFG."
  (declare (type u32 slot))
  (with-ppu-disc
    (when (and (/= rec:*rec-enabled* 0) (> *ps3-pretrans-rem* 0))
      (let ((held (sched:sched-quiesce-unlocked))
            (done 0))
        (declare (type u32 held done))
        (setq rec::*rec-world-stopped* 1)
        (unless (= rec::*rec-stale* 0)
          (rec::rec-drop-stale-quiesced))
        (setq done (ps3-pretranslate-prx-slot slot *ps3-pretrans-rem*)
              *ps3-pretrans-rem* (if (>= done *ps3-pretrans-rem*) 0 (- *ps3-pretrans-rem* done))
              rec::*rec-world-stopped* 0)
        (sched:sched-unquiesce-unlocked held)
        (when (> done 0)
          (say 2 "ps3: pre-translated PRX slot " (udec slot) ": " (udec done) " blocks ("
               (udec rec::*rec-aot-cache-loaded*) " from disk cache, "
               (udec rec::*rec-aot-cache-saved*) " saved)")))))
  nil)
