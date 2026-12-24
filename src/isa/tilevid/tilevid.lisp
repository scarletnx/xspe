;;;; tilevid.lisp - arcade boards of 8 x 8 tile maps and one list of 16 x 16 sprites, without a video chip: one description.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each map is 64 x 64 cells, 16 KiB, two words a cell (the palette, then the code), and each dot of a cell 4 bits of
;;;; a packed pair. The maps lie one behind the other; the sprites lie in front of all but the last, and among them the
;;;; last is in front. Dot 0 lets through, except in the first map. BOARDS.LISP says each board's numbers.

(in-package :isa.tilevid)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun tilevid-layers (scroll pal-mask)
    "the maps of SCROLL, ((x y) ...) back to front, the registers that move them or NIL; the first is at the back"
    (let ((count (length scroll)))
      (loop for (sx sy) in scroll for i from 0
            collect
            `(:layer ,(intern (format nil "MAP~D" i) :isa.tilevid)
               (:at (logand ,(if sx `(+ x (r ,sx)) 'x) 511) (logand ,(if sy `(+ y (r ,sy)) 'y) 511))
               (:let (at (+ ,(ash i 14) (* 4 (+ (* 64 (ash py -3)) (ash px -3)))))
                     (code (logand (logior (ash (tmap (+ at 2)) 8) (tmap (+ at 3))) #x7FF))
                     (pal (logand (logior (ash (tmap at) 8) (tmap (+ at 1))) ,pal-mask)))
               (:cell tile code)
               ,@(when (= i 0) '((:shows t)))
               (:colour (+ (* 16 pal) dot))
               (:rank ,(if (= i (1- count)) 1 (- (1+ count) i))))))))

(defmacro deftileboard (name doc &key lines colours scroll registers pal-mask (sprite-base 0) entries stride code attr)
  "the picture NAME of 320 x LINES dots. SCROLL: the maps' registers, back to front, out of REGISTERS words. The sprites are
ENTRIES of STRIDE bytes, their code and attribute words at CODE and ATTR, their place at bytes 4 and 6"
  (let ((layers (tilevid-layers scroll pal-mask)))
    `(deflayers ,name ,doc
       (:size 320 ,lines)
       (:memory tmap 65536 8)
       (:memory tchr 65536 8)
       (:memory schr 65536 8)
       (:chip r ,registers 16)
       (:chip obj ,(ash 1 (integer-length (1- (* entries stride)))) 8)
       (:colours ,colours)
       (:cells tile tchr (8 8) 4 (+ (* 256 cell) (* 32 row) (* 8 (ash column -1)) (* 4 (logxor (logand column 1) 1)) plane))
       (:cells sprite schr (16 16) 4 (+ (* 1024 cell) (* 64 row) (* 8 (ash column -1)) (* 4 (logxor (logand column 1) 1)) plane))
       (:backdrop 0)
       ,@(butlast layers)
       (:sprites object (n ,entries :last)
         (:let (at (* ,stride n))
               (code (logior (ash (obj (+ at ,code)) 8) (obj (+ at ,(1+ code)))))
               (attr (logior (ash (obj (+ at ,attr)) 8) (obj (+ at ,(1+ attr)))))
               (left (logand (logior (ash (obj (+ at 4)) 8) (obj (+ at 5))) 511))
               (top (logand (logior (ash (obj (+ at 6)) 8) (obj (+ at 7))) 511)))
         (:skip (or (= code 0) (>= left 320) (>= top ,lines)))
         (:size 16 16)
         (:row (- y top))
         (:most ,entries)
         (:left left)
         (:cell sprite (logand code 511) :flip-x (logbitp 14 attr) :flip-y (logbitp 15 attr))
         (:colour (logior (* 16 (logior ,sprite-base (logand attr ,pal-mask))) dot))
         (:rank 2))
       ,@(last layers))))
