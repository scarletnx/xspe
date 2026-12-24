;;;; picture.lisp - random states of the 3DO's picture (tests/grv/picstates.lisp): display lists of their own, in DRAM and
;;;; VRAM, with colour tables and backgrounds of their own that change from entry to entry, both line layouts, frame buffers
;;;; about the two memories' ends and past them, lists that end early or never, and the display off.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.threedo)

(defun picture-word (a v)
  "a word at A, where there is memory"
  (declare (type u32 a v))
  (when (< a #x300000) (mem-write 32 (+ +dram+ (logand a #x3FFFFC)) v :le))
  nil)
(defun picture-fill (a n) (declare (type u32 a n)) (dotimes (i n) (picture-word (+ a (* 4 i)) (random-bits))) nil)
(defun picture-buffer ()
  "where a frame buffer may lie: DRAM, VRAM, across from one to the other, at VRAM's end, past it"
  (random-of (random-below #x1F0000) (+ #x200000 (random-below #xF0000)) (- #x200000 (random-below 3000))
             (- #x300000 (random-below 3000)) (+ (random-below #x300000) 1) (+ #x300000 (random-below #x1000))))

(defun picture-node (at next)
  "an entry of the list at AT: its lines, its command words, its frame buffer, the one after it"
  (declare (type u32 at next))
  (let* ((lines (random-of (+ 1 (random-below 4)) (+ 1 (random-below 40)) (+ 20 (random-below 100)) 0))
         (extra (random-of 0 (random-below 4) (+ 30 (random-below 8))))
         (use-fb (if (= (random-below 5) 0) 0 1))
         (lrform (if (= (random-below 3) 0) 1 0))
         (fb (picture-buffer)))
    (declare (type u32 lines extra use-fb lrform fb))
    (picture-word at (logior lines (ash extra 9) (ash use-fb 17) (ash lrform 23) (logand (random-bits) #x7F7D8000)))
    (picture-word (+ at 4) fb)
    (picture-word (+ at 12) next)
    (dotimes (i extra)
      (picture-word (+ at 16 (* 4 i))
                    (random-of (logand (random-bits) #x7FFFFFFF) (logand (random-bits) #x7FFFFFFF)
                               (logior #xC0000000 (logand (random-bits) #x1FFFFFFF)) (random-bits))))
    ;; the bytes of its first lines, and of some further on
    (picture-fill (logand fb #xFFFFFFFC) 1700)
    (dotimes (i 12) (picture-fill (logand (+ fb (* 640 (random-below (+ lines 2)))) #xFFFFFFFC) 340)))
  nil)

(define-picture-states threedo-picture-state
  :size (320 240) :states 16
  :state ((k)
          (vdl-reset-clut)
          (setq *vdl-bg-rgb* (logand (random-bits) #xFFFFFF))
          (let* ((n (random-of 1 2 (+ 2 (random-below 6)) 70))
                 (vram (random-below 2))
                 (head (+ (if (= vram 1) #x2E0000 #x1E0000) (* 4 (random-below 256)))))
            (declare (type u32 n vram head))
            ;; the entries, one after the other in DRAM or in VRAM
            (dotimes (i (if (> n 24) 24 n))
              (let ((at (+ head (* i 256))))
                (declare (type u32 at))
                (picture-node at (cond ((< (+ i 1) n) (if (< (+ i 1) 24) (+ at 256) head))
                                       (t (random-of 0 0 head))))))
            (setq *clio-vdlptr* (if (= (random-below 2) 0) head 0)
                  *vdl-head* (if (= *clio-vdlptr* 0) head (random-below #x100000)))
            (let ((way (logand k 7)))
              (declare (type u32 way))
              (setq *clio-dispctl* (cond ((= way 5) (logand (random-bits) #xFFFFFFFE))
                                         ((= way 6) 1)
                                         (t (logior (logand (random-bits) #xFFFFFFFD) 3)))
                    *madam-mctl* (if (= way 6) (logand (random-bits) #xFFFFFFDF) (random-bits)))
              ;; no list: the frame buffer at HEAD, or VRAM's start
              (when (= way 6)
                (let ((fb (random-of 0 (picture-buffer))))
                  (declare (type u32 fb))
                  (setq *clio-vdlptr* fb *vdl-head* 0)
                  (picture-fill (logand (if (= fb 0) #x200000 fb) #xFFFFFFFC) 3000)))))
          nil)
  :line ((y)
         (when (= y 239) (vdl-render-frame)))
  :pixel ((x y) (screen-pixel x y)))
