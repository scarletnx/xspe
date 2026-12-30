;;;; concrun.lisp - lowered C99 threaded, 2-core packing, 1-core inline, and deterministic parity test
;;;; for Saturn :STREAM units (saturn-vdp, saturn-scsp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.saturn)

(declaim (type u32 *scr-fails*)
         (type (simple-array u64 (3)) *scr-h-ref* *scr-h-cur*))
(defparameter *scr-fails* 0)
(defparameter *scr-h-ref* (make-array 3 :element-type 'u64 :initial-element 0))
(defparameter *scr-h-cur* (make-array 3 :element-type 'u64 :initial-element 0))

(defun scr-check (ok code)
  (declare (type u32 code))
  (unless ok
    (setq *scr-fails* (+ *scr-fails* 1))
    (host-write-string "FAIL ")
    (host-write-udec code)
    (host-newline))
  nil)

(defun scr-setup-scene ()
  "Reset Saturn and stage a deterministic VDP1 + VDP2 + SCSP workload (polygons + PCM voice + Timer A)."
  (saturn-reset)
  (setq *audio-on* 0)
  ;; VDP2 back-screen blue (#xFC00) and TVMD = #x8000 (320x224)
  (sat-write16 #x05E00000 #xFC00)
  (sat-write16 #x05F80000 #x8000)
  ;; VDP1 VRAM command table: SysClip + Red Polygon + Green Polygon + End
  (dotimes (i 64) (sat-write16 (+ #x05C00000 (* i 2)) 0))
  (sat-write16 #x05C00000 #x0009)
  (sat-write16 #x05C00014 319) (sat-write16 #x05C00016 223)
  (sat-write16 #x05C00020 #x0004) (sat-write16 #x05C00026 #x801F)
  (sat-write16 #x05C0002C 20)  (sat-write16 #x05C0002E 20)
  (sat-write16 #x05C00030 120) (sat-write16 #x05C00032 20)
  (sat-write16 #x05C00034 120) (sat-write16 #x05C00036 100)
  (sat-write16 #x05C00038 20)  (sat-write16 #x05C0003A 100)
  (sat-write16 #x05C00040 #x0004) (sat-write16 #x05C00046 #x83E0)
  (sat-write16 #x05C0004C 180) (sat-write16 #x05C0004E 60)
  (sat-write16 #x05C00050 280) (sat-write16 #x05C00052 60)
  (sat-write16 #x05C00054 280) (sat-write16 #x05C00056 180)
  (sat-write16 #x05C00058 180) (sat-write16 #x05C0005A 180)
  (sat-write16 #x05C00060 #x8000)
  ;; SCSP Sound RAM 16-bit PCM loop at offset 0 (4 samples) + slot 0 active + MVOL=15 + Timer A -> MCIEB
  (sat-write16 #x05A00000 #x4000)
  (sat-write16 #x05A00002 #x2000)
  (sat-write16 #x05A00004 #xE000)
  (sat-write16 #x05A00006 #xC000)
  (sat-write16 #x05B00400 #x000F) ; MVOL = 15
  (sat-write16 #x05B00002 #x0000) ; SA lo = 0
  (sat-write16 #x05B00004 #x0000) ; LSA = 0
  (sat-write16 #x05B00006 #x0004) ; LEA = 4
  (sat-write16 #x05B00008 #x001F) ; AR = 31 (instant attack)
  (sat-write16 #x05B0000C #x0000) ; TL = 0
  (sat-write16 #x05B00010 #x0000) ; OCT = 0, FNS = 0
  (sat-write16 #x05B00016 #xE000) ; DISDL = 7, DIPAN = 0
  (sat-write16 #x05B00000 #x1820) ; KYONEX | KYONB | LPCTL=1 (normal loop)
  (sat-write16 #x05B00418 #x00FE) ; Timer A ctl=0, cnt=0xFE (overflows after 2 samples)
  (sat-write16 #x05B0042A #x0040) ; MCIEB = Timer A (SCU bit 6 remains masked in IMS)
  ;; SH-2 code at 06004000h: SLEEP; BRA -2; NOP
  (sat-write16 #x06004000 #x001B)
  (sat-write16 #x06004002 #xAFFD)
  (sat-write16 #x06004004 #x0009)
  (setq *sat-entry* #x06004000)
  (saturn-boot)
  ;; PTMR = 2 (auto-plot on VBlank-out swap), EWDR = 0 (erase to transparent), 1-cycle auto FBCR = 0
  (sat-write16 #x05D00004 #x0002)
  (sat-write16 #x05D00006 #x0000)
  (sat-write16 #x05D00002 #x0000)
  ;; Initial immediate draw for frame 0 -> swapped into Display FB at VBlank-out of frame 0
  (sat-write16 #x05D00004 #x0001)
  (sat-write16 #x05D00004 #x0002)
  nil)

(defun scr-run-3-frames (out-hashes)
  "Run 3 frames, recording each frame's picture hash and verifying VDP/SCSP hazard syncs."
  (declare (type (simple-array u64 (3)) out-hashes))
  (dotimes (f 3)
    (setq *frame-limit* (+ *frames* 1) *insn-limit* 0 *saturn-stop* 0)
    (saturn-run-frame)
    (setf (aref out-hashes f) (saturn-frame-hash))
    ;; Exercise VDP1 VRAM write hazard between frames: shift green polygon X by 4 px after frame 0
    ;; so frame 1's VBlank-out auto-plot draws the shifted quad for display on frame 2.
    (when (= f 0)
      (sat-write16 #x05C0004C 184)
      (sat-write16 #x05C00050 284)
      (sat-write16 #x05C00054 284)
      (sat-write16 #x05C00058 184)))
  ;; Reading SCU IST (#xA4) must drain saturn-scsp and deliver the deferred Sound Request IRQ leaf (bit 6)
  (let ((ist (sat-read32 #x05FE00A4))
        (edsr (sat-read16 #x05D00010))
        (fb0 (sat-read16 #x05C80000)))
    (declare (type u32 ist) (type u16 edsr fb0) (ignore fb0))
    (scr-check (/= (logand ist +scu-irq-sound+) 0) 901)
    (scr-check (/= (logand edsr 3) 0) 902))
  (saturn-units-sync)
  nil)

(defun scr-config-host (cores det)
  (declare (type u32 cores) (type u8 det))
  (saturn-units-sync)
  (sched:sched-conc-set-deterministic det)
  (sched:sched-host-set (if (and (= det 0) (>= cores 2)) 1 0))
  (setf (ccrt-nclusters sched:*sched-conc-table*) 1
        (ccrt-total-cores sched:*sched-conc-table*) cores)
  (sched:sched-conc-set-cluster 0 0 cores 4000 (if (>= cores 4) 15 (if (= cores 2) 3 1)) 0)
  (saturn-units-start)
  nil)

(define-entry main "main" ()
  (setq *fmt-verbose* 0)
  (sched:sched-threads-reset)
  (sched:sched-reset)

  (let ((ref-cmds 0) (ref-swaps 0) (ref-scnt 0) (ref-l 0) (ref-r 0) (ref-ist 0))
    (declare (type u32 ref-cmds ref-swaps ref-scnt ref-ist) (type s32 ref-l ref-r))

    ;; 1. 1-core inline baseline
    (scr-config-host 1 0)
    (scr-check (= *saturn-vdp-thread* 0) 101)
    (scr-check (= *saturn-scsp-thread* 0) 102)
    (scr-setup-scene)
    (scr-run-3-frames *scr-h-ref*)
    (setq ref-cmds *vdp1-cmds-run*
          ref-swaps *vdp1-swaps*
          ref-scnt *scsp-sample-cnt*
          ref-l *scsp-last-l*
          ref-r *scsp-last-r*
          ref-ist *scu-ist*)
    (scr-check (> ref-cmds 0) 103)
    (scr-check (> ref-swaps 0) 104)
    (scr-check (> ref-scnt 1000) 105)
    (scr-check (/= (aref *scr-h-ref* 1) (aref *scr-h-ref* 0)) 106)
    (scr-check (/= (aref *scr-h-ref* 2) (aref *scr-h-ref* 1)) 107)

    ;; 2. 2-core shared-worker packing (both units on 1 worker)
    (scr-config-host 2 0)
    (scr-check (build-case (:threads-host (= *saturn-vdp-thread* 1)) (t (= *saturn-vdp-thread* 0))) 201)
    (scr-check (build-case (:threads-host (= *saturn-scsp-thread* 1)) (t (= *saturn-scsp-thread* 0))) 202)
    (build-case (:threads-host
                 (scr-check (= (aref sched:*unit-worker* 0) (aref sched:*unit-worker* 1)) 203)))
    (scr-setup-scene)
    (scr-run-3-frames *scr-h-cur*)
    (dotimes (f 3)
      (scr-check (= (aref *scr-h-cur* f) (aref *scr-h-ref* f)) (+ 210 f)))
    (scr-check (= *vdp1-cmds-run* ref-cmds) 220)
    (scr-check (= *vdp1-swaps* ref-swaps) 221)
    (scr-check (= *scsp-sample-cnt* ref-scnt) 222)
    (scr-check (= *scsp-last-l* ref-l) 223)
    (scr-check (= *scsp-last-r* ref-r) 224)
    (scr-check (= *scu-ist* ref-ist) 225)

    ;; 3. 4-core dedicated workers (saturn-vdp and saturn-scsp on 2 distinct workers)
    (scr-config-host 4 0)
    (scr-check (build-case (:threads-host (= *saturn-vdp-thread* 1)) (t (= *saturn-vdp-thread* 0))) 301)
    (scr-check (build-case (:threads-host (= *saturn-scsp-thread* 1)) (t (= *saturn-scsp-thread* 0))) 302)
    (scr-check (= (sched:os-unit-role 0) +cc-role-compute+) 303)
    (scr-check (= (sched:os-unit-role 1) +cc-role-io-wait+) 304)
    (build-case (:threads-host
                 (scr-check (/= (aref sched:*unit-worker* 0) (aref sched:*unit-worker* 1)) 305)))
    (scr-setup-scene)
    (scr-run-3-frames *scr-h-cur*)
    (dotimes (f 3)
      (scr-check (= (aref *scr-h-cur* f) (aref *scr-h-ref* f)) (+ 310 f)))
    (scr-check (= *vdp1-cmds-run* ref-cmds) 320)
    (scr-check (= *vdp1-swaps* ref-swaps) 321)
    (scr-check (= *scsp-sample-cnt* ref-scnt) 322)
    (scr-check (= *scsp-last-l* ref-l) 323)
    (scr-check (= *scsp-last-r* ref-r) 324)
    (scr-check (= *scu-ist* ref-ist) 325)
    (scr-check (> *saturn-vdp-submitted* 0) 326)
    (scr-check (= *saturn-vdp-submitted* *saturn-vdp-completed*) 327)
    (scr-check (> *saturn-scsp-submitted* 0) 328)
    (scr-check (= *saturn-scsp-submitted* *saturn-scsp-completed*) 329)

    ;; 3b. Unmasked SCU Sound Request IRQ runs SCSP synchronously for immediate cycle-exact delivery
    ;; (no saturn-units-sync needed: scsp-scanline detects scsp-mc-irq-armed-p and updates *scu-ist* inline)
    (scr-setup-scene)
    (sat-write32 #x05FE00A0 #x0000BFBF) ; unmask SCU bit 6 (Sound Request)
    (scsp-scanline)                    ; 2 samples -> Timer A overflows -> immediate SCU Sound IRQ
    (scr-check (/= (logand *scu-ist* +scu-irq-sound+) 0) 340)
    (scr-check (= (sh-irq *msh2*) 9) 341)
    (scr-check (= (sh-ivec *msh2*) #x46) 342)
    (saturn-units-sync)

    ;; 4. Deterministic mode on 4 cores folds both units inline and reproduces exact hashes
    (scr-config-host 4 1)
    (scr-check (= *saturn-vdp-thread* 0) 401)
    (scr-check (= *saturn-scsp-thread* 0) 402)
    (scr-setup-scene)
    (scr-run-3-frames *scr-h-cur*)
    (dotimes (f 3)
      (scr-check (= (aref *scr-h-cur* f) (aref *scr-h-ref* f)) (+ 410 f)))
    (scr-check (= *vdp1-cmds-run* ref-cmds) 420)
    (scr-check (= *vdp1-swaps* ref-swaps) 421)
    (scr-check (= *scsp-sample-cnt* ref-scnt) 422)
    (scr-check (= *scsp-last-l* ref-l) 423)
    (scr-check (= *scsp-last-r* ref-r) 424)
    (scr-check (= *scu-ist* ref-ist) 425))

  (when (= *scr-fails* 0)
    (host-write-string "ok")
    (host-newline))
  (if (= *scr-fails* 0) 0 1))
