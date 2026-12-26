;;;; vdp2.lisp - the Saturn's VDP2: its picture out of the back colour, one bitmap and the VDP1's frame buffer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A colour is 15 bits: red in the lowest five, then green, then blue. A dot of the bitmap or of the frame buffer has its own, or
;;;; is an entry of the colour RAM. 0 is no dot: what lies behind is seen. The frame buffer is in front.
;;;;
;;;; What is not described: README.md.

(in-package :isa.satvdp)

(deflayers vdp2
  "the picture of the Saturn's VDP2: the back colour, NBG0 as a bitmap, and the VDP1's frame buffer"
  (:size 704 240)
  (:memory vram 262144 16)              ; a word is the two bytes of an even address and the next, the first one on top
  (:memory cram 2048 16)
  (:memory frame 131072 16)             ; the VDP1's
  (:chip r 256 16)                      ; the registers, by their address / 2
  (:colours 32768)
  (:let (on (logbitp 15 (r #x00)))                                 ; TVMD: DISP
        (chctla (r #x14)) (bitmap (and on (logbitp 0 (r #x10)) (logbitp 1 chctla))) (depth (bit-field chctla 4 3)) ; BGON: N0ON; N0BMEN, N0CHCN
        (bank (ash (logand (r #x1E) 7) 16))                        ; MPOFN: N0MP, 128 KiB each
        (dot (+ x (* 512 y))))                                     ; a row of a bitmap, or of the frame buffer, is 512 dots
  (:backdrop (if on (logand (vram (logior (ash (logand (r #x56) 7) 16) (r #x57))) #x7FFF) 0)) ; BKTAU, BKTAL
  (:layer frame-buffer
    (:when on)
    (:let (drawn (frame dot)))
    (:shows (/= drawn 0))
    (:colour (logand (if (logbitp 15 drawn) drawn (cram (logand drawn #x7FF))) #x7FFF))
    (:rank 0))
  (:layer nbg0-256                      ; 256 colours: a byte a dot
    (:when (and bitmap (= depth 1)))
    (:let (pair (vram (+ bank (ash dot -1)))) (entry (if (logbitp 0 dot) (logand pair 255) (ash pair -8))))
    (:shows (/= entry 0)) (:colour (logand (cram entry) #x7FFF)) (:rank 1))
  (:layer nbg0-32768                    ; 32768: a word a dot
    (:when (and bitmap (= depth 3)))
    (:let (word (vram (+ bank dot))))
    (:shows (/= word 0)) (:colour (logand word #x7FFF)) (:rank 1)))
