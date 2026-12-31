;;;; android_polish.lisp - tests for Android 16 polish items 1..9 and wave visibility/reduced motion.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :gui.xmb)

(defparameter *ap-ui* (make-xmb))

(defun ap-say-check (name ok)
  (declare (type string name) (type u32 ok))
  (host-write-string name) (host-write-char 32)
  (host-write-string (if (= ok 1) "ok" "FAIL"))
  (host-newline)
  nil)

(define-entry main "main" ()
  (let ((ui *ap-ui*) (root #x2000) (conf #x2400) (roms #x2800) (f #x2C00) (p #x3000))
    (declare (type xmb ui) (type u32 root conf roms f p))
    (host-file-mkdir root (put-literal root "ap-fixture"))
    (host-file-mkdir roms (put-literal roms "ap-fixture/roms"))
    (put-literal conf "ap-fixture/xspe.conf")
    ;; Empty config first -> first-start HOME state
    (let ((h (host-file-create conf 20)))
      (declare (type s32 h))
      (when (>= h 0) (host-file-close (wrap 32 h))))
    (xmb-init ui root 10 conf 20)
    (screen-open ui 0)
    (screen-size 1280 720)
    (look-step ui 1d0)
    (draw-look ui)

    ;; Item 1: First-start Systems (slot 1) and Settings (slot 2) tiles react on tap
    (let* ((s1x (truncate (* (+ *grid-x* (floor *grid-tile* 2)) 1000) *cv-w*))
           (s1y (truncate (* (+ *grid-y* *grid-tile* *grid-gap-y* (floor *grid-tile* 2)) 1000) *cv-h*))
           (s2x (truncate (* (+ *grid-x* *grid-tile* *grid-gap* (floor *grid-tile* 2)) 1000) *cv-w*))
           (s2y (truncate (* (+ *grid-y* (floor *grid-tile* 2)) 1000) *cv-h*)))
      (declare (type s32 s1x s1y s2x s2y))
      (tap ui (wrap 32 s1x) (wrap 32 s1y))
      (ap-say-check "first-start-systems" (if (= (ui-category ui) 2) 1 0))
      ;; Item 4: Esc from non-HOME tab returns to HOME (cat 1) without opening Quit dialog
      (xmb-event ui key-esc)
      (ap-say-check "esc-returns-home" (if (and (= (ui-category ui) 1) (= (ui-dialog ui) 0)) 1 0))
      ;; Second Esc on HOME opens Quit dialog
      (xmb-event ui key-esc)
      (ap-say-check "esc-home-quits" (if (= (ui-dialog ui) dialog-quit) 1 0))
      (xmb-event ui key-esc)
      ;; Tap Settings tile (slot 2)
      (tap ui (wrap 32 s2x) (wrap 32 s2y))
      (ap-say-check "first-start-settings" (if (= (ui-category ui) *bar-n*) 1 0))
      (xmb-event ui key-esc))

    ;; Item 2: parent-folder escapes "." cleanly to "/"
    (let ((dir (slot-address ui 2)))
      (declare (type u32 dir))
      (put-literal dir ".")
      (setf (ui-length ui) 1 (ui-root ui) 1)
      (copy-text (slot-address ui root-slot) dir 1)
      (parent-folder ui)
      (ap-say-check "parent-escapes-dot"
                    (if (and (= (ui-length ui) 1) (= 47 (mem-read 8 dir))) 1 0)))

    ;; Item 3 & 5: Finger touch sets sticky *touch-input*=1, persists after finger lift,
    ;; and keeps auto-mode virtual gamepad hidden over HOME/lists
    (setq *touch-input* 0)
    (touch-set-mode (ui-pad ui) 1)
    (xmb-pointer-kind ui 1 1 500 500)
    (xmb-pointer-kind ui 0 1 500 500)
    (ap-say-check "sticky-touch-no-overlay"
                  (if (and (= *touch-input* 1) (= (ui-touch ui) 0) (= (tp-visible (ui-pad ui)) 0)) 1 0))

    ;; Item 7: Safe bottom inset > 0 on upright Android/touch screens
    (setq *system* (system-number "android"))
    (screen-size 720 1600)
    (ap-say-check "android-safe-bot" (if (and (> *safe-bot* 0) (< (+ *foot-y* *foot* *bar-h*) *cv-h*)) 1 0))

    ;; Item 6: Non-builder Android package replaces "Not made" / "Open it to make it" with "Not installed"
    (setf (ui-category ui) 2 (ui-all ui) 1)
    (lists-make ui)
    (let ((has-not-inst 0) (has-not-made 0))
      (declare (type u32 has-not-inst has-not-made))
      (dotimes (i (tb-n *items*))
        (let ((v (aref (tb-value *items*) i)))
          (declare (type u32 v))
          (when (bytes= v "Not installed") (setq has-not-inst 1))
          (when (bytes= v "Not made") (setq has-not-made 1))))
      (ap-say-check "android-no-build-copy" (if (and (= has-not-inst 1) (= has-not-made 0)) 1 0)))
    (setq *system* (system-number "unix") *touch-input* 0)

    ;; Item 8 + Reduced Motion: smooth waves render without crash & screen-alive=0 under Reduced Motion
    (screen-size 640 360)
    (setq *os-prefs* 0)
    (setf (aref *set* set-ground) 3 (aref *set* set-motion) 0)
    (screen-draw ui 1.25d0)
    (let ((alive-on (screen-alive ui)))
      (declare (type u32 alive-on))
      (setf (aref *set* set-motion) 1)
      (screen-draw ui 1.25d0)
      (ap-say-check "waves-and-reduced-motion" (if (and (= alive-on 1) (= (screen-alive ui) 0)) 1 0))
      (setf (aref *set* set-motion) 0 (aref *set* set-ground) 0))

    ;; Item 9: .sms, .pce, and .prg files are recognized by the scanner
    (macrolet ((touch-rom (path)
                 `(let* ((n (put-literal f ,path)) (h (host-file-create f n)))
                    (declare (type u32 n) (type s32 h))
                    (when (>= h 0) (host-file-close (wrap 32 h))))))
      (touch-rom "ap-fixture/roms/alpha.sms")
      (touch-rom "ap-fixture/roms/beta.pce")
      (touch-rom "ap-fixture/roms/gamma.prg"))
    (let ((h (host-file-create conf 20)) (clen (put-literal p "games.0=ap-fixture/roms")))
      (declare (type s32 h) (type u32 clen))
      (when (>= h 0)
        (mem-write 8 (+ p clen) 10) (incf clen)
        (host-file-write (wrap 32 h) 0 p clen)
        (host-file-close (wrap 32 h))))
    (xmb-init ui root 10 conf 20)
    (ap-say-check "exts-sms-pce-prg" (if (= (ui-games ui) 3) 1 0))

    ;; Paused menuscr game survives run-poll, exposes "Back to <game>" (act-run-resume), and resumes *mscr-front* = 1
    (setq *running* 1 *mscr-on* 1 *mscr-front* 0)
    (run-poll ui)
    (setf (ui-category ui) 1)
    (lists-make ui)
    (let ((has-resume (if (and (= *running* 1) (> (tb-n *items*) 0) (= (aref (tb-act *items*) 0) act-run-resume)) 1 0)))
      (declare (type u32 has-resume))
      (setf (aref (ui-cursor ui) (+ cat-games 1)) 1)
      (xmb-event ui key-enter)
      (ap-say-check "mscr-resume-row" (if (and (= has-resume 1) (= *mscr-front* 1)) 1 0))
      (setq *running* 0 *mscr-on* 0 *mscr-front* 0))

    ;; Idle flat HOME rests with screen-alive = 0 (saves battery on mobile)
    (setf (aref *set* set-ground) 1 (aref *set* set-motion) 0 (ui-category ui) 1)
    (screen-draw ui 1.25d0)
    (ap-say-check "flat-home-rests" (if (= (screen-alive ui) 0) 1 0))
    (setf (aref *set* set-ground) 0)

    ;; Per-console silhouettes: distinct hardware icons assigned via *machine-icon*
    ;; and all 27 silhouette shapes draw cleanly at small and large sizes.
    (let ((uniq 0) (seen-bits 0) (ok-map 1))
      (declare (type u32 uniq seen-bits ok-map))
      (dotimes (m machine-total)
        (let ((ci (aref *machine-icon* m))
              (mi (machine-icon-of m)))
          (declare (type u32 ci mi))
          (if (> ci 0)
              (progn
                (when (/= mi (+ icon-con-switch (- ci 1))) (setq ok-map 0))
                (when (<= ci 30)
                  (let ((bit (ash 1 (- ci 1))))
                    (declare (type u32 bit))
                    (when (= 0 (logand seen-bits bit))
                      (setq seen-bits (logior seen-bits bit) uniq (+ uniq 1))))))
              (when (/= mi (group-icon-of m)) (setq ok-map 0)))))
      (dotimes (k 27)
        (draw-icon (+ icon-con-switch k) 20d0 20d0 14d0 255)
        (draw-icon (+ icon-con-switch k) 64d0 64d0 48d0 255))
      (ap-say-check "unique-console-icons" (if (and (= ok-map 1) (>= uniq 3)) 1 0))))
  0)
