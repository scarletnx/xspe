;;;; state.lisp - the board's part of a save state (lle): the card's image checked, the user's keys left out.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The registers of the SoC, the BPMP, the CCPLEX and the ADSP are globals of
;;;; their packages, and IRAM, DRAM and the cards' overlays are the wide
;;;; space's: DEFINE-STATE (src/sys/nx/main.lisp) names the first, and every
;;;; state holds the second. This file has what is left:
;;;;
;;;;   * The images' files are the run's (src/dev/storage/blk): a state made
;;;;     with another card or another eMMC is refused.
;;;;   * What --keys and --fuse gave is the user's and never in a state
;;;;     (docs/run.md, "Save states"): SOC-STATE-NOTE takes the fuses' private
;;;;     key out, and each of the SE's key slots 12 to 14 that still holds
;;;;     the file's key. SOC-STATE-RESUME puts this run's back, after a load
;;;;     and after a save. A slot that the guest wrote since is the
;;;;     machine's and stays in the state, as its memory does.
;;;;   * What the display controllers show follows from their registers: a
;;;;     load reads it from them again (TDC-SCANOUT).
;;;;   * The rails (rail.lisp): a state from before they were described is
;;;;     told from one that has them.

(in-package :sys.nx.soc)

;; FUSE_PRIVATE_KEY0..4, 1A4h..1B4h ([T210TRM], the fuses)
(defconstant +fuse-private+ #x1A4)
(defconstant +soc-user-fuse+ 8)

(declaim (type u32 *soc-user-out*)
         (type (simple-array (unsigned-byte 32) (5)) *soc-user-fuse*))
;; what is out, now or in the state: the keys of slots 12, 13 and 14 (1, 2, 4), the fuses' private key (8)
(defparameter *soc-user-out* 0)
(defparameter *soc-user-fuse* (make-array 5 :element-type '(unsigned-byte 32) :initial-element 0)) ; this run's own
;; the fuses' copy lives for a moment of a restart only (SOC-PMC-REBOOT), and has the private key in it
(define-run-variables *soc-user-fuse* *tsec-keys* *fuse-reboot-save*)

(defun soc-user-slot-p (k)
  "1 when the SE's key slot 12 + K holds the key that --keys gave it, and one was given"
  (declare (type u32 k))
  (let ((same 1) (any 0))
    (declare (type u32 same any))
    (dotimes (i 4)
      (let ((w (aref *tsec-keys* (+ (* 4 k) i))))
        (declare (type u32 w))
        (setq any (logior any w))
        (when (/= w (aref (tse-keys *se*) (+ (* 16 (+ 12 k)) i))) (setq same 0))))
    (if (= any 0) 0 same)))

(defun soc-user-keep ()
  "the fuses' private key of this run, for SOC-STATE-RESUME"
  (dotimes (i 5) (setf (aref *soc-user-fuse* i) (dev-reg *fuse* (+ +fuse-private+ (* 4 i)))))
  nil)

(defun soc-state-resume ()
  "the user's keys back where a save or a load left them out"
  (soc-rail-resume)
  (soc-ram-changed)
  (tdc-scanout *dc*)
  (tdc-scanout *dcb*)
  (when (/= *soc-user-out* 0)
    (dotimes (k 3)
      (when (/= (logand *soc-user-out* (ash 1 k)) 0)
        (dotimes (i 4) (setf (aref (tse-keys *se*) (+ (* 16 (+ 12 k)) i)) (aref *tsec-keys* (+ (* 4 k) i))))))
    (when (/= (logand *soc-user-out* +soc-user-fuse+) 0)
      (dotimes (i 5) (setf (dev-reg *fuse* (+ +fuse-private+ (* 4 i))) (aref *soc-user-fuse* i))))
    (setq *soc-user-out* 0))
  nil)

(defun soc-state-note ()
  "a state is about to be saved: the images it is made with, and the user's keys taken out"
  (soc-gpu-settle)
  (soc-state-resume)
  (blk-state-note)
  (soc-user-keep)
  (dotimes (k 3)
    (when (= (soc-user-slot-p k) 1)
      (setq *soc-user-out* (logior *soc-user-out* (ash 1 k)))
      (dotimes (i 4) (setf (aref (tse-keys *se*) (+ (* 16 (+ 12 k)) i)) 0))))
  (setq *soc-user-out* (logior *soc-user-out* +soc-user-fuse+))
  (dotimes (i 5) (setf (dev-reg *fuse* (+ +fuse-private+ (* 4 i))) 0))
  nil)

(defun soc-state-forget ()
  "a state is about to be loaded, over a run that has booted: its own fuses are kept"
  (soc-gpu-settle)
  (soc-state-resume)
  (soc-ram-replaced)
  (soc-marked-code-replaced)
  (soc-watch-drop)
  (tmc-tlb-drop)
  (blk-state-forget)
  (soc-user-keep)
  (soc-rail-forget)
  nil)

(defun soc-state-check (r)
  "host-state-load gave R -> R, or -4 (said) when the state's images are not this run's (BLK-STATE-CHECK)"
  (declare (type (signed-byte 32) r))
  (let ((c (blk-state-check r)))
    (declare (type (signed-byte 32) c))
    (when (/= c 0) (setq *rail-known* 1))   ; none loaded, or refused: the machine is as it was
    c))
