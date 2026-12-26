;;;; object.lisp - the Jaguar's object processor: its list's phrases and a pixel of its bitmaps, as instructions ([JAG-SRM], [VJJAG]).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The list is in DRAM, 64 bits a phrase. The low three bits are the object's type: 0 a bitmap, 1 a scaled one, 2 a GPU
;;;; object, 3 a branch, 4 a stop. A bitmap has a second phrase, and the object processor writes its first one back: the
;;;; data's address a line further, the height one less. Its pixels go into the line buffer, a word each: the low 24 bits
;;;; what was fetched (a 16-bit pixel, or the colour table's, or the 24 bits themselves), with bit 24 set where that is
;;;; the RGB itself. What is seen of the line buffer is the screen's matter (screen.lisp).
;;;;
;;;; A scaled bitmap is drawn at its size (no third phrase is read).

(in-package :isa.jagtom)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +op-dram-size+ #x00200000)
  (defconstant +op-width+ 320 "the line buffer's words")
  (defconstant +op-steps+ 4 "the instructions of a pixel's program"))

(defstruct (op (:conc-name op-))
  (clut (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0) :type (simple-array (unsigned-byte 16) (256)))
  (line (make-array 320 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (320)))
  ;; what a line's walk is given, and what a phrase says to the walk
  (vc 0 :type u32) (obf 0 :type u32)
  (at 0 :type u32) (next 0 :type u32) (done 0 :type u32) (draw 0 :type u32) (irq 0 :type u32)
  ;; a bitmap's two phrases
  (data 0 :type u32) (link 0 :type u32) (height 0 :type u32) (ypos 0 :type u32) (kind 0 :type u32)
  (xpos 0 :type u32) (depth 0 :type u32) (pitch 0 :type u32) (dwidth 0 :type u32) (iwidth 0 :type u32) (trans 0 :type u32)
  (stride 0 :type u32) (first 0 :type u32) (past 0 :type u32)
  ;; a pixel
  (i 0 :type u32) (x 0 :type u32) (rgb 0 :type u32) (value 0 :type u32) (direct 0 :type u32) (keep 0 :type u32)
  (program (make-array 4 :element-type '(unsigned-byte 16) :initial-element 0) :type (simple-array (unsigned-byte 16) (4))))

(defregs op
  (dram :count 2097152 :width 8 :memory 0 :order :be :doc "DRAM by bytes, at its place in guest memory")
  (clut :count 256 :width 16 :slot op-clut)
  (line :count 320 :width 32 :slot op-line)
  (vc :width 11 :storage 32 :slot op-vc :doc "the vertical count") (obf :width 16 :storage 32 :slot op-obf)
  (at :width 32 :slot op-at :doc "the phrase's address") (next :width 32 :slot op-next)
  (done :width 1 :storage 32 :slot op-done) (draw :width 1 :storage 32 :slot op-draw :doc "1: this phrase's bitmap has pixels")
  (irq :width 5 :storage 32 :slot op-irq :doc "the interrupts that the phrase raises")
  (data :width 21 :storage 32 :slot op-data) (link :width 19 :storage 32 :slot op-link) (height :width 10 :storage 32 :slot op-height)
  (ypos :width 11 :storage 32 :slot op-ypos) (kind :width 3 :storage 32 :slot op-kind)
  (xpos :width 32 :slot op-xpos) (depth :width 3 :storage 32 :slot op-depth) (pitch :width 3 :storage 32 :slot op-pitch)
  (dwidth :width 10 :storage 32 :slot op-dwidth) (iwidth :width 10 :storage 32 :slot op-iwidth) (trans :width 1 :storage 32 :slot op-trans)
  (stride :width 32 :slot op-stride :doc "bytes from a phrase of the data to the next")
  (first :width 32 :slot op-first) (past :width 32 :slot op-past)
  (i :width 32 :slot op-i :doc "the pixel's number in the bitmap's line")
  (x :width 32 :slot op-x) (rgb :width 24 :storage 32 :slot op-rgb)
  (value :width 32 :slot op-value) (direct :width 1 :storage 32 :slot op-direct) (keep :width 1 :storage 32 :slot op-keep))

;;; ---- the list's phrases ----------------------------------------------------------------------------

(defisa op-list :width 64 :endian :big :state op :doc "the object list's phrases")

(defmacro bitmap-phrase (type)
  "a bitmap's first phrase: it is drawn where it has lines left and the beam has reached it"
  `(progn
     (set-reg data data) (set-reg link link) (set-reg height height) (set-reg ypos ypos) (set-reg kind ,type)
     (set-reg draw (if (and (> height 0) (>= (reg vc) ypos)) 1 0))
     (set-reg next (logand (ash link 3) #x1FFFF8))
     (set-reg done (if (= link 0) 1 0))))

(definsn op-list bitmap "data:21 link:19 height:10 ypos:11 000" (:doc "a bitmap object")
  (bitmap-phrase 0))
(definsn op-list scaled "data:21 link:19 height:10 ypos:11 001" (:doc "a scaled bitmap object, drawn at its size")
  (bitmap-phrase 1))
(definsn op-list gpu "--------------------- ------------------- ---------- ----------- 010" (:doc "the GPU's interrupt")
  (set-reg irq 2)
  (set-reg next (logand (+ (reg at) 8) #x1FFFF8)))
(definsn op-list branch "--------------------- link:19 ------- cc:3 ypos:11 011"
  (:doc "go on at the link where the condition holds: 0 VC is YPOS (or YPOS all ones), 1 VC above it, 2 below, 3 OBF")
  (let* ((take (case cc
                 (0 (if (or (= ypos #x7FF) (= (reg vc) ypos)) 1 0))
                 (1 (if (> (reg vc) ypos) 1 0))
                 (2 (if (< (reg vc) ypos) 1 0))
                 (3 (if (/= (reg obf) 0) 1 0))
                 (t 0))))
    (set-reg next (logand (if (= take 1) (ash link 3) (+ (reg at) 8)) #x1FFFF8))))
(definsn op-list stop "--------------------- ------------------- ---------- ---------- int:1 100" (:doc "the list's end; INT raises it")
  (when (= int 1) (set-reg irq 4))
  (set-reg done 1))

(defun op-list-illegal (cpu insn)
  "types 5 to 7 end the list"
  (declare (type op cpu) (type (unsigned-byte 64) insn) (ignore insn))
  (setf (op-done cpu) 1)
  nil)
(define-executor op-step op-list :illegal op-list-illegal)

;;; ---- a bitmap's second phrase, and the first one written back ------------------------------------------

(defisa op-shape :width 64 :endian :big :state op :doc "a bitmap object's second phrase")

(definsn op-shape shape "---------------- trans:1 --------- iwidth:10 dwidth:10 pitch:3 depth:3 xpos:12"
  (:doc "the bitmap's width in phrases, where it lies, and which of its pixels are on the line")
  (let* ((x (sext 12 xpos))
         (n (* iwidth (case depth (3 8) (4 4) (5 2) (t 0)))))
    (set-reg trans trans) (set-reg iwidth iwidth) (set-reg dwidth dwidth) (set-reg pitch pitch) (set-reg depth depth)
    (set-reg xpos (wrap 32 x))
    (set-reg stride (* (if (= pitch 0) 1 pitch) 8))
    (set-reg first (if (< x 0) (- x) 0))
    (set-reg past (max 0 (min n (- 320 x))))))

(define-executor op-shape-step op-shape)

(defisa op-retire :width 16 :word 16 :endian :big :state op :doc "after a bitmap's line")

(defmacro put-word (a v)
  "the word V at the address A, its high byte first"
  `(let* ((word ,v))
     (set-reg dram ,a (logand (ash word -24) 255)) (set-reg dram (+ ,a 1) (logand (ash word -16) 255))
     (set-reg dram (+ ,a 2) (logand (ash word -8) 255)) (set-reg dram (+ ,a 3) (logand word 255))))

(definsn op-retire retire "0000000000000000" (:doc "DATA a line further, HEIGHT one less, in the first phrase in memory")
  (let* ((data (logand (+ (reg data) (reg dwidth)) #x1FFFFF))
         (height (logand (- (reg height) 1) #x3FF))
         (at (logand (reg at) #x1FFFF8)))
    (put-word at (logior (wrap 32 (ash data 11)) (ash (reg link) -8)))
    (put-word (+ at 4) (logior (wrap 32 (ash (reg link) 24)) (ash height 14) (ash (reg ypos) 3) (reg kind)))))

(define-executor op-retire-step op-retire)

;;; ---- a pixel: a stage's number, then the depth and the transparent bit ----------------------------------

(defisa opx :width 16 :word 16 :endian :big :state op :doc "a pixel of a bitmap: a stage's number, then DEPTH and TRANS")


(defmacro dram-half (a) "the halfword at the even address A, its high byte first" `(logior (ash (reg dram ,a) 8) (reg dram (+ ,a 1))))

(definsn opx fetch-16 "00000000 ---- 100 -" (:doc "4 pixels of 16 bits a phrase")
  (let* ((a (logand (+ (ash (reg data) 3) (* (ash (reg i) -2) (reg stride)) (* 2 (logand (reg i) 3))) #x1FFFFE)))
    (set-reg value (dram-half a)) (set-reg direct 0)))
(definsn opx fetch-8 "00000000 ---- 011 -" (:doc "8 indices into the colour table a phrase")
  (let* ((a (logand (+ (ash (reg data) 3) (* (ash (reg i) -3) (reg stride)) (logand (reg i) 7)) #x1FFFFF)))
    (set-reg value (reg dram a)) (set-reg direct 0)))
(definsn opx fetch-24 "00000000 ---- 101 -" (:doc "2 pixels of 32 bits a phrase, the low 24 the colour")
  (let* ((a (logand (+ (ash (reg data) 3) (* (ash (reg i) -1) (reg stride)) (* 4 (logand (reg i) 1))) #x1FFFFC)))
    (set-reg value (logior (ash (dram-half a) 16) (dram-half (+ a 2)))) (set-reg direct 1)))
(definsn opx keep "00000001 ---- --- trans:1" (:doc "with TRANS a pixel that is all zeroes is not written")
  (set-reg keep (if (or (= trans 0) (/= (reg value) 0)) 1 0)))
(definsn opx colour-table "00000010 ---- 011 -" (:doc "an index's colour")
  (set-reg value (reg clut (logand (reg value) 255))))
(definsn opx put "00000011 ---- --- -" (:doc "into the line buffer")
  (let ((p (logand (+ (reg xpos) (reg i)) #x1FF)))
    (when (and (= (reg keep) 1) (< p 320))
      (set-reg line p (logior (logand (reg value) #xFFFFFF) (ash (reg direct) 24))))))
(definsn opx idle "11111111 ---- --- -" (:doc "nothing: the depth has no such stage")
  (set-reg keep (reg keep)))

(defun opx-illegal (cpu insn)
  (declare (type op cpu) (type (unsigned-byte 16) insn) (ignore cpu))
  (host-write-string "jagtom: no instruction of a pixel has the word ") (host-write-hex insn 4) (host-newline)
  nil)
(define-executor op-pixel-step opx :illegal opx-illegal)

(defun op-assemble (op)
  "the program of a pixel of the bitmap that the registers describe"
  (declare (type op op))
  (let ((pins (logior (ash (op-depth op) 1) (op-trans op))))
    (declare (type u32 pins))
    (setf (aref (op-program op) 0) pins
          (aref (op-program op) 1) (logior #x0100 pins)
          (aref (op-program op) 2) (if (= (op-depth op) 3) (logior #x0200 pins) #xFF00)
          (aref (op-program op) 3) (logior #x0300 pins)))
  nil)
