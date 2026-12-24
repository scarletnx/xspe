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

;; given: (< (+ a 1) +dram-size+): a is even and the memory's size is, so a + 1 is never the size
;; given: (< (+ a 1) #x00300000): a is even, so a + 1 is never the end
;; given: (>= a #x00200000): in vdl-mem-read16 a is even, never one below VRAM's start
;; given: (< (+ a 3) +dram-size+): a is a multiple of 4, so a + 3 is never the size
;; given: (< (+ a 3) #x00300000): a is a multiple of 4, so a + 3 is never the end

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
;; a list may begin one line above the screen's end
            (when (= (logand k 7) 3) (picture-word head (logior 239 (ash 1 17))) (picture-word (+ head 4) (picture-buffer)))
            (setq *clio-vdlptr* (if (= (random-below 2) 0) head 0)
                  *vdl-head* (if (= *clio-vdlptr* 0) head (random-bits)))
            (let ((way (logand k 7)))
              (declare (type u32 way))
              ;; the display on by CLIO's bit, by MADAM's alone, or by neither
              (setq *clio-dispctl* (cond ((= way 5) (logand (random-bits) #xFFFFFFFE))
                                         ((= way 6) 1)
                                         ((= way 4) (logior (logand (random-bits) #xFFFFFFFD) 1))
                                         (t (logior (random-bits) 1)))
                    *madam-mctl* (cond ((= way 6) (logand (random-bits) #xFFFFFFDF))
                                       ((and (= way 4) (= k 12)) (logand (random-bits) #xFFFFFFDF))
                                       (t (logior (random-bits) #x20))))
              ;; no list: the frame buffer at HEAD, or VRAM's start; a buffer that lies anywhere at all
              (when (= way 6)
                (let ((fb (if (= k 6) (random-of (picture-buffer) (random-bits)) 0)))
                  (declare (type u32 fb))
                  (setq *clio-vdlptr* fb *vdl-head* 0)
                  (picture-fill (logand (if (= fb 0) #x200000 fb) #xFFFFFFFC) 3000)))
              ;; a list whose entry lies across DRAM's end and VRAM's start; one entry of one line that is its own next
              (when (= k 8)
                (setq *clio-vdlptr* #x1FFFFC *vdl-head* 0)
                (picture-word #x1FFFFC (logior 5 (ash 1 17)))
                (picture-word #x200000 (picture-buffer))
                (picture-word #x200008 0))
              (when (= k 9)
                (picture-word head 1)
                (picture-word (+ head 12) head))
              ;; addresses far above the memory, as the registers can hold them
              (when (= k 7) (setq *clio-vdlptr* 0 *vdl-head* #xFFC1FE93))
              (when (= k 14) (setq *clio-vdlptr* #xFFC1FE93))
              ;; no list and no buffer's address; a list with no address at all
              (when (= k 15) (setq *clio-vdlptr* 0 *vdl-head* 0))
              ;; rows that end at, and begin at, a memory's end
              (when (= way 2)
                (let ((fb (random-of #x1FF600 #x1FFB00 #x200000 #x2FF600)))
                  (declare (type u32 fb))
                  (picture-word head (logior 8 (ash 1 17) (ash 1 23)))
                  (picture-word (+ head 4) fb)
                  (picture-fill fb 2600)))))
          nil)
  :line ((y)
         (when (= y 239) (vdl-render-frame)))
  :pixel ((x y) (screen-pixel x y)))
