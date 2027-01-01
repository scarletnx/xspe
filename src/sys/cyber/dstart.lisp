;;;; dstart.lisp - the deadstart: every PP put to input on its channel, the panel's words into PP 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The deadstart ([C170HR] section 3, "Deadstart"; the sequence as
;;;; [DTCYBER] deadstart.c does it, facts, no code):
;;;;
;;;;  - every channel active and empty (0-13, and 20-33 where there are:
;;;;    with more than ten PPs; with ten, DtCyber has no channels past 17,
;;;;    and a PP program finds 20 inactive);
;;;;  - each PP n in an IAM from its own channel (n, or 20 + n - 12 past the
;;;;    tenth) to location 0, A = 10000, location 0 (where P is kept during
;;;;    a block transfer, src/isa/cdc12/sem.lisp) 0, so that the PP starts
;;;;    at 1 when its channel goes inactive;
;;;;  - channel 0 full with 0, then the panel's words (*PANEL*, up to 16)
;;;;    one by one; after the last the panel deactivates channel 0, and PP 0
;;;;    runs the panel's program from location 1.
;;;;
;;;; The panel's program reads the deadstart tape: the default is the
;;;; one of DtCyber's NOS 2.8.7 set (cyber.ini, deadstart.nos287): DCN 13,
;;;; FNC 0120 13 (the 679's warmstart of unit 0), ACN 13, IAM 13 to 7301,
;;;; then the word 0001 (level 0, display, CMR deck 01). With the 669
;;;; (mt669.lisp) it is the one of DtCyber's KRONOS 2.1 set (deadstart.kronos):
;;;; DCN 13 at location 0 (P is location 0's word plus 1 after the block, so
;;;; the PP runs up through the empty locations to it), AOD 15, SHN 14, PSN,
;;;; PSN, FNC 0260 13 (the 669's connect, rewind and read of unit 0), ACN 13,
;;;; IAM 13 to 6400, then 0001.

(in-package :sys.cyber)

(declaim (type (simple-array u32 (16)) *panel*) (type u32 *panel-count* *panel-at*))
(defparameter *panel*
  (make-array 16 :element-type 'u32 :initial-contents
              '(#o0000 #o0000 #o0000 #o7553 #o7713 #o0120 #o7413 #o7113
                #o7301 #o0000 #o0001 #o0000 #o0000 #o0000 #o0000 #o0000)))
(defparameter *panel-count* 12)
(defparameter *panel-at* 0)

(defun panel-set (i w)
  "panel word I to W (the --panel option's words)"
  (declare (type u32 i w))
  (when (< i 16)
    (setf (aref *panel* i) (logand w #o7777))
    (setq *panel-count* (max *panel-count* (+ i 1))))
  nil)

(declaim (type (simple-array u32 (16)) *panel-679* *panel-669*))
(defparameter *panel-679*
  (make-array 16 :element-type 'u32 :initial-contents
              '(#o0000 #o0000 #o0000 #o7553 #o7713 #o0120 #o7413 #o7113
                #o7301 #o0000 #o0001 #o0000 #o0000 #o0000 #o0000 #o0000)))
(defparameter *panel-669*
  (make-array 16 :element-type 'u32 :initial-contents
              '(#o7513 #o3615 #o1014 #o2400 #o2400 #o7713 #o0260 #o7413 #o7113
                #o6400 #o0001 #o0000 #o0000 #o0000 #o0000 #o0000)))

(defun panel-679 ()
  "the panel's words for a deadstart tape on the 679"
  (dotimes (i 16) (setf (aref *panel* i) (aref *panel-679* i)))
  (setq *panel-count* 12)
  nil)

(defun panel-669 ()
  "the panel's words for a deadstart tape on the 669"
  (dotimes (i 16) (setf (aref *panel* i) (aref *panel-669* i)))
  (setq *panel-count* 13)
  nil)

(defun panel-io (ch)
  (declare (type u32 ch))
  (when (= (aref *ch-full* ch) 0)
    (if (>= *panel-at* *panel-count*)
        (setf (aref *ch-active* ch) 0 (aref *ch-sel* ch) 0)
        (progn (setf (aref *ch-data* ch) (aref *panel* *panel-at*) (aref *ch-full* ch) 1)
               (setq *panel-at* (+ *panel-at* 1)))))
  nil)

(defun pp-channel (k)
  "PP K's own channel"
  (declare (type u32 k))
  (the u32 (if (< k #o12) k (+ #o20 (- k #o12)))))

(defun deadstart ()
  "the deadstart: the PPs to input, the panel on channel 0"
  (let ((npp (cyber-pp-count)))
    (declare (type u32 npp))
    (dotimes (ch +chan-count+)
      (setf (aref *ch-active* ch) (if (or (<= ch #o13) (and (> npp 10) (>= ch #o20) (<= ch #o33))) 1 0)
            (aref *ch-full* ch) 0 (aref *ch-sel* ch) 0 (aref *ch-disc* ch) 0 (aref *ch-fcode* ch) 0)))
  (do-pps (p k)
    (let ((ch (pp-channel k)))
      (setf (aref *ch-active* ch) 1
            (isa.cdc12:cdc12-pc p) 0 (isa.cdc12:cdc12-npc p) 0
            (aref (isa.cdc12:cdc12-r p) 0) #o10000
            (aref (isa.cdc12:cdc12-m p) 0) 0 (aref (isa.cdc12:cdc12-m p) 1) 0
            (isa.cdc12::cdc12-blk p) 1
            (isa.cdc12::cdc12-blkop p) (ash (logior (ash #o71 6) ch) 12)
            (isa.cdc12:cdc12-stop p) isa.cdc12:+stop-run+
            (isa.cdc12:cdc12-wait p) 0 (isa.cdc12:cdc12-exc p) 0
            (isa.cdc12:cdc12-id p) k)))
  (setq *panel-at* 0)
  (setf (aref *ch-eq* 0) +eq-panel+ (aref *ch-sel* 0) +eq-panel+
        (aref *ch-active* 0) 1 (aref *ch-full* 0) 1 (aref *ch-data* 0) 0)
  (scr-deadstart)
  nil)
