;;;; dcrows.lisp - the DC's composed picture as rows of registers and a program, for a graphics chip to make.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; TDC-PREPARE (dc.lisp) resolves the windows of a frame. Here they become a program of src/isa/tegradc's instructions, its
;;;; registers, and the pages of the windows' surfaces, which LIB:DEFINE-PICTURE-ROWS keeps and PRESENT:DEFINE-PIXEL-PICTURE
;;;; (:rows TDC-ROWS) gives to the graphics chip. The picture is the panel turned a quarter clockwise, FB-HEIGHT pixels a
;;;; line and FB-WIDTH lines.
;;;;
;;;;   (tdc-rows-latch d m)   after TDC-PREPARE: the frame's windows taken -> 1, or 0 when the rules do not hold them (a
;;;;                          surface that needs more than 4 MiB, a place or an offset that no register here holds, a
;;;;                          pixel that does not lie at a multiple of its size): the caller composes with TDC-PIXEL
;;;;
;;;; Not in the area's files.cmake: it needs src/isa/tegradc, which a machine names among its XSPE_GUESTS. The machine
;;;; lists it in its XSPE_MACHINE_MAIN.

(in-package :dev.soc.tegra)

(declaim (type (simple-array u32 (26)) *tdc-r-program*) (type (simple-array u64 (4096)) *tdc-r-pages*)
         (type (simple-array u32 (4)) *tdc-r-need* *tdc-r-base*) (type u32 *tdc-r-wide* *tdc-r-high*))
(defvar *tdc-r-program* (make-array 26 :element-type 'u32 :initial-element isa.tegradc:+dcp-idle+) "the picture's program")
(defvar *tdc-r-pages* (make-array 4096 :element-type 'u64 :initial-element 0) "the physical address of each page of the four surfaces")
(defvar *tdc-r-need* (make-array 4 :element-type 'u32 :initial-element 0) "how many pages of a surface its window can read")
(defvar *tdc-r-base* (make-array 4 :element-type 'u32 :initial-element 0) "where a surface begins in its first page")
(defparameter *tdc-r-wide* 0)
(defparameter *tdc-r-high* 0)
(define-run-variables *tdc-r-program* *tdc-r-pages* *tdc-r-need* *tdc-r-base* *tdc-r-wide* *tdc-r-high*)

(declaim (notinline tdc-card-copies))
(defun tdc-card-copies (c at)
  "of the picture's copies, the first of which lies at AT in the upload space, how many from C on the graphics chip makes
   itself, as it has what is on those pages and memory has not. Here none: a machine whose GPU draws them defines it again"
  (declare (type u32 c at) (ignore c at))
  0)

(defmacro define-tdc-rows ()
  "the picture's rows: the registers of a window are the arrays of TDC-PREPARE's plan, whose places past *TDC-P-N* hold an older frame's"
  `(define-picture-rows tdc-rows
     :isa isa.tegradc:dcp :step isa.tegradc:dcp-step :state (isa.tegradc:make-dcp)
     :size (1280 720) :now (*tdc-r-wide* *tdc-r-high*)
     :x isa.tegradc::x :y isa.tegradc::y :colour isa.tegradc::rgb
     :program (26 k (aref *tdc-r-program* k)) :idle isa.tegradc:+dcp-idle+
     :values ((isa.tegradc::high *tdc-r-wide*) (isa.tegradc::bg *tdc-p-bg*)
              ,@(loop for (r a) in '((isa.tegradc::px0 *tdc-p-px0*) (isa.tegradc::py0 *tdc-p-py0*) (isa.tegradc::px1 *tdc-p-px1*)
                                     (isa.tegradc::py1 *tdc-p-py1*) (isa.tegradc::srcw *tdc-p-srcw*) (isa.tegradc::srch *tdc-p-srch*)
                                     (isa.tegradc::hinit *tdc-p-hinit*) (isa.tegradc::vinit *tdc-p-vinit*)
                                     (isa.tegradc::hinc *tdc-p-hinc*) (isa.tegradc::vinc *tdc-p-vinc*)
                                     (isa.tegradc::hoff *tdc-p-hoff*) (isa.tegradc::voff *tdc-p-voff*)
                                     (isa.tegradc::stride *tdc-p-stride*) (isa.tegradc::base *tdc-r-base*)
                                     (isa.tegradc::k1 *tdc-p-k1*) (isa.tegradc::k2 *tdc-p-k2*))
                      append (loop for n below 4 collect `((,r ,n) (if (< ,n *tdc-p-n*) (aref ,a ,n) 0)))))
     ;; taken once, as the picture begins: a surface that is shown is not drawn into
     :memories ((isa.tegradc::memory 4194304 i nil
                  :page 1024 :copies 4096 :from (p (aref *tdc-r-pages* p)) :seen (p (< (logand p 1023) (aref *tdc-r-need* (ash p -10))))
                  :card ((c at) (tdc-card-copies c at))))))
(define-tdc-rows)

(defun tdc-rows-reach (slot)
  "how many bytes from the start of its first page the window SLOT can read, or 0 when the rules do not hold it"
  (declare (type u32 slot))
  (let* ((flags (aref *tdc-p-flags* slot)) (bpp (aref *tdc-p-bpp* slot)) (stride (aref *tdc-p-stride* slot))
         (hoff (aref *tdc-p-hoff* slot)) (voff (aref *tdc-p-voff* slot))
         ;; the part on the panel, whose lines are the picture's columns
         (px0 (aref *tdc-p-px0* slot)) (wide (- (max (min (aref *tdc-p-px1* slot) *tdc-r-high*) (+ px0 1)) px0 1))
         (py0 (aref *tdc-p-py0* slot)) (high (- (max (min (aref *tdc-p-py1* slot) *tdc-r-wide*) (+ py0 1)) py0 1))
         (plain (/= (logand flags +dc-pf-unscaled+) 0))
         (u (if plain wide (min (aref *tdc-p-srcw* slot) (ash (+ (aref *tdc-p-hinit* slot) (* wide (aref *tdc-p-hinc* slot))) -12))))
         (v (if plain high (min (aref *tdc-p-srch* slot) (ash (+ (aref *tdc-p-vinit* slot) (* high (aref *tdc-p-vinc* slot))) -12))))
         (turned (/= (logand flags +dc-pf-scan-col+) 0))
         (base (wrap 32 (logand (aref *tdc-p-addr* slot) 4095))))
    (declare (type u32 flags bpp stride hoff voff px0 wide py0 high u v base))
    ;; a word of memory holds the pixel whole
    (when (or (/= (logand base 3) 0) (/= (logand hoff (- bpp 1)) 0) (> hoff #xFFFF) (> voff #x1FFF)
              (and (= (logand flags +dc-pf-block+) 0) (/= (logand stride (- bpp 1)) 0)))
      (return-from tdc-rows-reach 0))
    (let* ((column (if (/= (logand flags +dc-pf-h-dir+) 0) hoff (+ hoff (* bpp (if turned v u)))))
           (row (if (/= (logand flags +dc-pf-v-dir+) 0) voff (+ voff (if turned u v))))
           (last (if (= (logand flags +dc-pf-block+) 0)
                     (+ (* (the u64 row) stride) column bpp)
                     (let ((k (min (aref *tdc-p-bh* slot) 5)))
                       (declare (type (integer 0 5) k))
                       ;; to the end of the last block
                       (ash (+ (* (the u64 (ash row (- (+ k 3)))) (ash (+ stride 63) -6)) (ash column -6) 1) (+ k 9)))))
           (bytes (+ base last)))
      (declare (type u32 column row) (type u64 last bytes))
      (if (> bytes (* 4 isa.tegradc:+dcp-window-words+)) 0 (wrap 32 bytes)))))

(defun tdc-rows-latch (d m)
  "the frame that TDC-PREPARE resolved, as rows -> 1, or 0 when they do not hold it"
  (declare (type tegra-dc d) (type tegra-mc m))
  (setq *tdc-r-wide* (fb-height d) *tdc-r-high* (fb-width d))
  (when (or (> *tdc-r-wide* 1280) (> *tdc-r-high* 720)) (return-from tdc-rows-latch 0))
  (let ((at 1))
    (declare (type u32 at))
    (setf (aref *tdc-r-program* 0) isa.tegradc:+dcp-back+)
    (dotimes (s 4)
      (setf (aref *tdc-r-need* s) 0)
      (when (< s *tdc-p-n*)
        (let ((bytes (tdc-rows-reach s)) (page (logand (aref *tdc-p-addr* s) #xFFFFFFFFFFFFF000)))
          (declare (type u32 bytes) (type u64 page))
          (when (= bytes 0) (return-from tdc-rows-latch 0))
          (setf (aref *tdc-r-base* s) (wrap 32 (logand (aref *tdc-p-addr* s) 4095)) (aref *tdc-r-need* s) (ash (+ bytes 4095) -12))
          (dotimes (p (aref *tdc-r-need* s))
            (setf (aref *tdc-r-pages* (+ (* 1024 s) p)) (tmc-translate m +dc-asid-reg+ (wrap 64 (+ page (* 4096 (the u64 p))))))))
        (dotimes (k isa.tegradc:+dcp-window-steps+)
          (let ((w (isa.tegradc:dcp-window-insn k s (aref *tdc-p-flags* s) (aref *tdc-p-bh* s) (aref *tdc-p-fmt* s) (aref *tdc-p-bmode* s)
                                                (aref *tdc-p-sel* s))))
            (declare (type u32 w))
            (unless (= w isa.tegradc:+dcp-idle+) (setf (aref *tdc-r-program* at) w) (setq at (+ at 1)))))))
    (setf (aref *tdc-r-program* at) isa.tegradc:+dcp-show+)
    (loop for k from (+ at 1) below 26 do (setf (aref *tdc-r-program* k) isa.tegradc:+dcp-idle+)))
  (setq *tdc-rows-frozen* 1)
  (dotimes (y *tdc-r-high*) (tdc-rows-line y))
  1)
