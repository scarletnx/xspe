;;;; hidkeys.lisp - the keyboard as a pad: the keys' places, and the build-time solve of which keys serve the pad's controls.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A back end with a keyboard (sdl3) lets it serve slot 0 as a pad. Which key serves which abstract control
;;;; (src/lib/hid.lisp *HID-CONTROLS*) is solved here at build time from costs, never written by hand; the
;;;; result is a table the back end reads (tools/isagen/keypad.lisp writes it as C: <build>/gen/hidkeypad.h).
;;;;
;;;; The keys: an ANSI keyboard's main block and its arrow keys, each key by its usage ([HID-UT] page 07h) and
;;;; the place of its centre in key units (19.05 mm), x to the right from the left edge of the number row, y
;;;; down by rows (the number row 1). The rows' offsets (Tab 1.5 units, Caps Lock 1.75, the left Shift 2.25)
;;;; are the common ANSI form *(unverified: from memory, no standard read)*. Not used: Escape, the function
;;;; keys, the modifiers and Caps Lock (a key that latches), which a machine's own keyboard needs more.
;;;;
;;;; The model: a player holds the keyboard as a pad, the pad's left half under the left hand (its index on F,
;;;; the home key) and its right half under the right hand (on J). A control's place on the pad (tenths of a cm,
;;;; the frame of *HID-CONTROLS*) less its half's centre (-25 0 or 25 0), at a key unit for every 2 cm, from
;;;; the hand's home key, is where the player looks for it. The pad's four-control clusters (the d-pad, the
;;;; face buttons, each stick's four directions) take blocks of four keys in an inverted T (a key, the keys
;;;; left and right of it, and the key above it: W A S D); the solve picks the disjoint blocks whose centres are
;;;; nearest their clusters' places (the least sum of squared distances, by an exhaustive search with bounds),
;;;; then the single controls the remaining keys by the assignment of hid.lisp (HID-ASSIGN), with the roles
;;;; (Enter :start, Backspace :select) above any distance on the keyboard.

(in-package :lib)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *hid-key-places*
    ;; usage  x       y   role
    '((#x35 0.5 1) (#x1E 1.5 1) (#x1F 2.5 1) (#x20 3.5 1) (#x21 4.5 1) (#x22 5.5 1) (#x23 6.5 1)
      (#x24 7.5 1) (#x25 8.5 1) (#x26 9.5 1) (#x27 10.5 1) (#x2D 11.5 1) (#x2E 12.5 1) (#x2A 14.0 1 :select)
      (#x2B 0.75 2) (#x14 2.0 2) (#x1A 3.0 2) (#x08 4.0 2) (#x15 5.0 2) (#x17 6.0 2) (#x1C 7.0 2)
      (#x18 8.0 2) (#x0C 9.0 2) (#x12 10.0 2) (#x13 11.0 2) (#x2F 12.0 2) (#x30 13.0 2) (#x31 14.25 2)
      (#x04 2.25 3) (#x16 3.25 3) (#x07 4.25 3) (#x09 5.25 3) (#x0A 6.25 3) (#x0B 7.25 3) (#x0D 8.25 3)
      (#x0E 9.25 3) (#x0F 10.25 3) (#x33 11.25 3) (#x34 12.25 3) (#x28 13.875 3 :start)
      (#x1D 2.75 4) (#x1B 3.75 4) (#x06 4.75 4) (#x19 5.75 4) (#x05 6.75 4) (#x11 7.75 4) (#x10 8.75 4)
      (#x36 9.75 4) (#x37 10.75 4) (#x38 11.75 4)
      (#x2C 6.25 5)
      (#x52 16.5 4) (#x50 15.5 5) (#x51 16.5 5) (#x4F 17.5 5)))

  ;; the hands' home keys (F, J) and the pad's halves' centres; a key unit for 20 tenths of a centimetre
  (defparameter *hid-hand-home* '((5.25 3) (8.25 3)))
  (defparameter *hid-half-centre* '((-25 0) (25 0)))

  (defun hid-key-target (place)
    "where a control at PLACE on the pad is looked for on the keyboard: (x y) in key units"
    (let* ((h (if (< (first place) 0) 0 1)) (home (nth h *hid-hand-home*)) (c (nth h *hid-half-centre*)))
      (list (+ (first home) (/ (- (first place) (first c)) 20.0)) (+ (second home) (/ (- (second place) (second c)) 20.0)))))

  (defun hid-key (usage) (find usage *hid-key-places* :key #'first))

  (defun hid-key-above (k)
    "the key above K in the row before: the one whose centre is within half a key (none where two are as near)"
    (let ((best nil) (bd 0))
      (dolist (o *hid-key-places*)
        (when (= (third o) (- (third k) 1))
          (let ((d (abs (- (second o) (second k)))))
            (when (and (< d 0.5) (or (null best) (< d bd))) (setq best o bd d)))))
      best))

  (defun hid-key-beside (k dx)
    "the key next to K in its row, DX -1 left or 1 right: the nearest within 1.25 units"
    (let ((best nil) (bd 0))
      (dolist (o *hid-key-places*)
        (when (and (= (third o) (third k)) (not (eq o k)) (> (* dx (- (second o) (second k))) 0))
          (let ((d (abs (- (second o) (second k)))))
            (when (and (<= d 1.25) (or (null best) (< d bd))) (setq best o bd d)))))
      best))

  (defun hid-key-blocks ()
    "every inverted T of four keys: (up left down right) usages, with its centre"
    (let ((r nil))
      (dolist (c *hid-key-places*)
        (let ((u (hid-key-above c)) (l (hid-key-beside c -1)) (rt (hid-key-beside c 1)))
          (when (and u l rt (not (fourth c)) (not (fourth u)) (not (fourth l)) (not (fourth rt)))
            (push (list (list (first u) (first l) (first c) (first rt))
                        (/ (+ (second u) (second l) (second c) (second rt)) 4.0)
                        (/ (+ (third u) (third l) (third c) (third rt)) 4.0))
                  r))))
      (nreverse r)))

  ;; the clusters: a name, its place on the pad, and what its up, left, down and right keys serve (an
  ;; abstract control's name: a button, or a stick's direction)
  (defparameter *hid-key-clusters*
    '((dpad (-30 0) (up left down right))
      (face (30 0) (north west south east))
      (lstick (-15 20) (ly- lx- ly+ lx+))
      (rstick (15 20) (ry- rx- ry+ rx+))))

  ;; the conventions players expect of a keyboard pad: a cluster on its block costs 0, whatever the distance (the
  ;; arrow keys the d-pad, W A S D the left stick); the other clusters take the blocks nearest their places
  (defparameter *hid-key-conventions*
    '((dpad (#x52 #x50 #x51 #x4F))
      (lstick (#x1A #x04 #x16 #x07))))

  (defun hid-dist2 (a b) (+ (expt (- (first a) (first b)) 2) (expt (- (second a) (second b)) 2)))

  (defun hid-solve-key-clusters ()
    "-> ((cluster block) ...): disjoint blocks, the least sum of squared distances of their centres from their
     clusters' targets, a cluster's conventional block (*HID-KEY-CONVENTIONS*) at 0"
    (let* ((blocks (hid-key-blocks))
           (cl (mapcar (lambda (c)
                         (let ((tg (hid-key-target (second c))))
                           (cons c (sort (mapcar (lambda (b)
                                                   (cons (if (equal (first b)
                                                                    (second (assoc (first c) *hid-key-conventions*)))
                                                             0
                                                             (hid-dist2 (cdr b) tg))
                                                         b))
                                                 blocks)
                                         #'< :key #'car))))
                       *hid-key-clusters*))
           (best nil) (best-sum nil))
      (labels ((walk (rest used sum chosen)
                 (cond ((and best-sum (>= sum best-sum)) nil)
                       ((null rest) (setq best (reverse chosen) best-sum sum))
                       (t (dolist (cb (cdr (car rest)))
                            (when (and best-sum (>= (+ sum (car cb)) best-sum)) (return))
                            (unless (intersection (first (cdr cb)) used)
                              (walk (cdr rest) (append (first (cdr cb)) used) (+ sum (car cb))
                                    (cons (list (car (car rest)) (cdr cb)) chosen))))))))
        (walk cl nil 0 nil))
      best))

  (defparameter *hid-key-singles* '(l1 r1 l2 r2 l3 r3 start select home misc1))

  (defun hid-solve-keypad ()
    "the keyboard as slot 0's pad -> ((usage . abstract-control-name) ...), the clusters' then the singles'"
    (let* ((cs (hid-solve-key-clusters))
           (pairs (loop for (c b) in cs
                        append (mapcar #'cons (first b) (third c))))
           (used (mapcar #'car pairs))
           (keys (remove-if (lambda (k) (member (first k) used)) *hid-key-places*))
           (n (length *hid-key-singles*)) (m (length keys))
           (cost (make-array (* n m))))
      (loop for s in *hid-key-singles* for i from 0 do
        (let* ((a (hid-control s)) (tg (hid-key-target (fifth a))))
          (loop for k in keys for j from 0 do
            (setf (aref cost (+ (* i m) j))
                  (+ (round (* 100 (hid-dist2 (list (second k) (third k)) tg)))
                     (if (eq (fourth k) (sixth a)) 0 100000))))))
      (let ((cols (hid-assign cost n m)))
        (append pairs
                (loop for s in *hid-key-singles* for i from 0
                      collect (cons (first (nth (aref cols i) keys)) s)))))))
