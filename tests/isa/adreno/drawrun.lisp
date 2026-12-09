;;;; drawrun.lisp - draw.lisp on a device: a target-wide quad drawn through KGSL alone, our programs, every pixel read back and checked.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Not a ctest (no device here): built as computerun is (src/isa/adreno/README.md) and run on the phone. Two
;;;; triangles cover the W x H RGBA8 target (64 x 64 by default, its rows 64-byte aligned); each vertex a clip-space
;;;; position and a colour whose red is 0 on the left and 1 on the right, green 0 at the top and 1 at the bottom, blue
;;;; 0.25, alpha 1, so pixel (x, y) is red 255 (x + 1/2) / W and green 255 (y + 1/2) / H, rounded, within one. The
;;;; programs are drawprog.lisp's. "drawrun: every pixel ..." when all are right, else the count and the first.
;;;;   drawrun [W [H [COPY]]]   COPY 1: the target copied by the 2D engine into another buffer after the draw, and
;;;;                            that buffer checked (what a reader through the 2D engine sees); a fourth argument N
;;;;                            submits the stream's first N dwords alone (a packet boundary: to find a packet the CP
;;;;                            refuses)

(in-package :isa.adreno)

(defhost host-sleep-usec ((us u64)) nil (declare (ignore us)) nil)

(defvar *dev* (make-kmd))
(declaim (type kmd *dev*))

(defun drr-vertex (m i x y r g)
  "vertex I: the position (X, Y, 0, 1) and the colour (R, G, 1/4, 1), floats"
  (declare (type (unsigned-byte 32) m i) (type single-float x y r g))
  (let ((at (* 32 i)))
    (declare (type (unsigned-byte 32) at))
    (host-adreno-map-write32 m at (f32-bits x))
    (host-adreno-map-write32 m (+ at 4) (f32-bits y))
    (host-adreno-map-write32 m (+ at 8) 0)
    (host-adreno-map-write32 m (+ at 12) (f32-bits 1.0))
    (host-adreno-map-write32 m (+ at 16) (f32-bits r))
    (host-adreno-map-write32 m (+ at 20) (f32-bits g))
    (host-adreno-map-write32 m (+ at 24) (f32-bits 0.25))
    (host-adreno-map-write32 m (+ at 28) (f32-bits 1.0))))

(defun drr-near (got want)
  (declare (type (unsigned-byte 32) got want))
  (<= (if (> got want) (- got want) (- want got)) 1))

(define-entry main "main" ()
  (let* ((k *dev*) (w (if (= (arg-num 0) 0) 64 (arg-num 0))) (h (if (= (arg-num 1) 0) w (arg-num 1)))
         (pitch (logand (+ (* 4 w) 63) (lognot 63))))
    (declare (type (unsigned-byte 32) w h pitch))
    (when (and (= (kmd-open-kgsl k) 1) (= (kmd-check-chip k) 1) (= (kmd-context k) 1)
               (= (kmd-alloc k 16384) 0) (= (kmd-alloc k 4096) 1) (= (kmd-alloc k 4096) 2)
               (= (kmd-alloc k (* pitch h)) 3) (= (kmd-alloc k (* pitch h)) 4))
      (let* ((pm (aref (kmd-map k) 1)) (vm (aref (kmd-map k) 2))
             (tm (aref (kmd-map k) (if (= (arg-num 2) 1) 4 3)))
             (vs-n (drp-write pm 0 (drp-vs))) (fs-n (drp-write pm 1024 (drp-fs))))
        (declare (type (unsigned-byte 32) pm vm tm vs-n fs-n))
        (dotimes (i (* (floor pitch 4) h))
          (host-adreno-map-write32 (aref (kmd-map k) 3) (* 4 i) #xeeeeeeee)
          (host-adreno-map-write32 (aref (kmd-map k) 4) (* 4 i) #xeeeeeeee))
        ;; the quad's two triangles: (-1,-1) (1,-1) (-1,1), then (-1,1) (1,-1) (1,1)
        (drr-vertex vm 0 -1.0 -1.0 0.0 0.0) (drr-vertex vm 1 1.0 -1.0 1.0 0.0) (drr-vertex vm 2 -1.0 1.0 0.0 1.0)
        (drr-vertex vm 3 -1.0 1.0 0.0 1.0) (drr-vertex vm 4 1.0 -1.0 1.0 0.0) (drr-vertex vm 5 1.0 1.0 1.0 1.0)
        (let* ((scratch (+ (aref (kmd-iova k) 0) 16320)) (at (adreno-present-init k scratch))
               (drawn (if (= at 0) 0
                          (adreno-draw k at scratch (aref (kmd-iova k) 3) pitch w h (aref (kmd-iova k) 2) 6 1
                                       (aref (kmd-iova k) 1) vs-n (+ (aref (kmd-iova k) 1) 1024) fs-n 2 0 0 4 *adr-no-consts* 0 0 0 *adr-no-st*)))
               (end (if (or (= drawn 0) (/= (arg-num 2) 1)) drawn
                        (adreno-present-copy k drawn scratch (aref (kmd-iova k) 3) pitch w h (aref (kmd-iova k) 4)
                                             pitch +apr-linear+ 0 0))))
          (declare (type (unsigned-byte 32) at drawn end))
          (when (and (/= (arg-num 3) 0) (< (arg-num 3) end))
            (host-write-string "drawrun: the first ") (host-write-udec (arg-num 3)) (host-write-string " of ")
            (host-write-udec end) (host-write-string " dwords submitted") (host-newline)
            (setq end (arg-num 3)))
          (if (not (and (/= end 0) (= (kmd-submit k 0 end) 1) (= (kmd-wait k 2000) 1)))
              (progn (host-write-string "drawrun: the draw did not run") (host-newline))
              ;; read twice, the second 200 ms on: a count that falls is a write still landing after the wait
              (dotimes (pass 2)
               (when (= pass 1) (host-sleep-usec 200000))
               (let ((wrong 0) (first-x 0) (first-y 0) (first-v 0))
                (declare (type (unsigned-byte 32) wrong first-x first-y first-v))
                (dotimes (y h)
                  (dotimes (x w)
                    (let* ((v (host-adreno-map-read32 tm (+ (* y pitch) (* 4 x))))
                           (r (floor (+ (* 255 (+ (* 2 x) 1)) w) (* 2 w)))
                           (g (floor (+ (* 255 (+ (* 2 y) 1)) h) (* 2 h))))
                      (declare (type (unsigned-byte 32) v r g))
                      (unless (and (drr-near (ldb (byte 8 0) v) r) (drr-near (ldb (byte 8 8) v) g)
                                   (drr-near (ldb (byte 8 16) v) 64) (= (ldb (byte 8 24) v) 255))
                        (when (= wrong 0) (setq first-x x first-y y first-v v))
                        (setq wrong (+ wrong 1))))))
                ;; where the wrong pixels are: a 16 x 16 map of the target, # a cell with one, . none
                (when (> wrong 0)
                  (dotimes (cy 16)
                    (host-write-string "drawrun:   ")
                    (dotimes (cx 16)
                      (let ((bad 0))
                        (declare (type (unsigned-byte 32) bad))
                        (loop for y from (floor (* cy h) 16) below (floor (* (+ cy 1) h) 16)
                              do (loop for x from (floor (* cx w) 16) below (floor (* (+ cx 1) w) 16)
                                       do (when (= (host-adreno-map-read32 tm (+ (* y pitch) (* 4 x))) #xeeeeeeee)
                                            (setq bad 1))))
                        (host-write-string (if (= bad 1) "#" "."))))
                    (host-newline)))
                (host-write-string "drawrun: ")
                (if (= wrong 0)
                    (progn (host-write-string "every pixel of the ") (host-write-udec w) (host-write-string "x")
                           (host-write-udec h) (host-write-string " target the interpolated colour"))
                    (progn (host-write-udec wrong) (host-write-string " pixels wrong, the first (")
                           (host-write-udec first-x) (host-write-string ", ") (host-write-udec first-y)
                           (host-write-string ") reading ") (host-write-hex first-v 8)))
                (host-newline)))))))))

#-ctil (main)
