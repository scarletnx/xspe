;;;; draw.lisp - the raw draw (src/isa/adreno/draw.lisp) and its programs (drawprog.lisp) against turnip's own on the a830.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The reference is turnip's draw of tests/isa/adreno/bringup/tudraw.c (a 64 x 64 target, six vertices), captured
;;;; in sysmem with no UBWC on the POCO F8 Pro (a830: 282 register values, tudraw-a830.lisp) and on the Poco M3 (a610:
;;;; 236, tudraw-a610.lisp), decoded by Mesa's cffdump. Ours, given the capture's addresses, is compared register by register (the last value our
;;;; stream writes to each): a line for each that differs, ours and turnip's, then the count that is turnip's. The
;;;; differences are the design's: one varying where turnip's program has two (the VS outputs, the VPC's stride and
;;;; locations), a linear target where turnip's is tiled, no preamble and no texture prefetch, our programs'
;;;; registers. The bary.f encoding is checked against turnip's word on each chip.

(in-package :isa.adreno)

(setq *kmd-trace* nil)
(defvar *k* (make-kmd))
(setf (aref (kmd-map *k*) 0) (host-adreno-map 0 0 16384))

(if (= (adreno-chip) 8)
    (format t "(rpt3)bary.f (ei)r1.z, (r)0, (last)r0.x: ~:[MISMATCH ~16,'0X~;turnip's word~]~%"
            (= (drp-bary 6 1) #x47308b0604002000) (drp-bary 6 1))
    ;; the a610's turnip program has our fragment program's very instruction
    (format t "(rpt3)bary.f (ei)r1.x, (r)0, r0.x: ~:[MISMATCH ~16,'0X~;turnip's word~]~%"
            (= (drp-bary 4 0) #x47308b0400002000) (drp-bary 4 0)))

(defun stream-writes (from to)
  "the registers a stream writes: ((offset . value) ...) in order"
  (let ((m (aref (kmd-map *k*) 0)) (i from) (out nil))
    (loop while (< i to)
          do (let ((h (host-adreno-map-read32 m (* 4 i))))
               (cond ((= (ldb (byte 4 28) h) 4)
                      (let ((reg (ldb (byte 19 8) h)) (n (ldb (byte 7 0) h)))
                        (dotimes (j n) (push (cons (+ reg j) (host-adreno-map-read32 m (* 4 (+ i 1 j)))) out))
                        (setq i (+ i 1 n))))
                     ((= (ldb (byte 4 28) h) 7) (setq i (+ i 1 (ldb (byte 14 0) h))))
                     (t (format t "dword ~D: ~8,'0X is no packet~%" i h) (setq i to)))))
    (nreverse out)))

(defun reg-offset (name)
  "the offset of a register named as cffdump names it: NAME, or ARRAY[I].MEMBER"
  (let ((lb (position #\[ name)))
    (if lb
        (let* ((rb (position #\] name)) (a (adreno-array-spec (subseq name 0 lb)))
               (is (subseq name (1+ lb) rb))
               (idx (if (and (> (length is) 2) (string= (subseq is 0 2) "0x"))
                        (parse-integer is :start 2 :radix 16)
                        (parse-integer is)))
               (mem (adreno-member-spec (subseq name 0 lb) (subseq name (+ rb 2)))))
          (+ (third a) (* idx (fourth a)) (third mem)))
        (third (adreno-reg-spec name)))))

(progn
  ;; the capture's addresses (the a830's at 0x40_0000_0000, the a610's at 0x5_0000_0000): target 0x..5d000 (256 bytes a row),
  ;; vertices 0x..56000, VS 0x..35680, FS 0x..35d80, descriptors 0x..62000
  (let* ((hi (if (= (adreno-chip) 8) #x4000000000 #x500000000))
         (end (adreno-draw *k* 0 0 (+ hi #x5d000) 256 64 64 (+ hi #x56000) 6 1 (+ hi #x35680) 16 (+ hi #x35d80) 16 2 0 0 4 *adr-no-consts* 0 0
                           (+ hi #x62000))))
    (if (= end 0)
        (format t "draw: refused~%")
        (let* ((w (stream-writes 0 end)) (same 0) (differ 0) (lines *tudraw*))
          (dolist (l lines)
            (let* ((name (car l)) (v (cdr l)) (off (reg-offset name)) (wide (> v #xffffffff))
                   (lo (cdr (find off w :key #'car :from-end t)))
                   (hi (and wide (cdr (find (1+ off) w :key #'car :from-end t))))
                   (ours (and lo (if wide (logior lo (ash (or hi 0) 32)) lo))))
              (if (eql ours v)
                  (incf same)
                  (progn (incf differ)
                         (format t "~A: ours ~A, turnip's ~X~%" name (if ours (format nil "~X" ours) "unwritten") v)))))
          (format t "draw: ~D dwords; ~D of turnip's ~D registers the same, ~D differ~%" end same (length lines)
                  differ)))))
