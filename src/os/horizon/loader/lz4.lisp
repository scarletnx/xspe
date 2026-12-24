;;;; lz4.lisp - the wide space's accesses for the loader, and LZ4 blocks decoded into it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A loader reads its file into the staging area of the flat space
;;;; (lib's stage-alloc, host-file-read) and writes the program into the wide
;;;; space (src/core/mem.lisp), where A64 code runs: WR8 ... WW64 are its
;;;; little-endian accesses at an address taken to +ASPACE-BITS+ bits.
;;;;
;;;; LZ4's block format ([LZ4BLOCK], lz4_Block_format.md): a sequence is a
;;;; token, its high nibble the count of literals and its low nibble the
;;;; match length less 4 (15 in either: more bytes follow, each added, until
;;;; one below 255), the literals, then a 2-byte little-endian offset back
;;;; into what is decoded; the match may overlap what it writes (RLE when
;;;; offset is 1, broadcast for offsets 2/4, doubling for 3/5/6/7, bulk 64-bit
;;;; or host-mem-move copy once offset >= 8). The last sequence has literals only.
;;;;
;;;; One text for every host (core/step.lisp). Away from the input's and the output's ends the copies are wild, 16 bytes
;;;; a time, and a match nearer than 8 bytes is written as 16 bytes of its pattern (BYTES-PICK, core/bytestep.lisp: a
;;;; byte shuffle where the host has one). The last 20 bytes of input and 32 of output are copied exactly.

(in-package :os.horizon)

(defmacro wa (a) `(ldb (byte +aspace-bits+ 0) ,a))
(defmacro wr8 (a) `(wmem-read 8 (wa ,a)))
(defmacro wr16 (a) `(wmem-read 16 (wa ,a)))
(defmacro wr32 (a) `(wmem-read 32 (wa ,a)))
(defmacro wr64 (a) `(wmem-read 64 (wa ,a)))
(defmacro ww8 (a v) `(wmem-write 8 (wa ,a) ,v))
(defmacro ww16 (a v) `(wmem-write 16 (wa ,a) ,v))
(defmacro ww32 (a v) `(wmem-write 32 (wa ,a) ,v))
(defmacro ww64 (a v) `(wmem-write 64 (wa ,a) ,v))

;; BYTES-PICK's indices for a match OFF back, 1 to 15: the pattern of OFF bytes over 16 (I mod OFF), and how far one such
;; 16 bytes brings the match on: the whole patterns in it. Three words for each OFF, the first OFF unused
(declaim (type (simple-array (unsigned-byte 64) (48)) *lz4-pattern*))
(defmacro lz4-pattern-table ()
  `(make-array 48 :element-type '(unsigned-byte 64)
                  :initial-contents
                  '(0 0 0 ,@(loop for off from 1 to 15
                                  append (flet ((word (from) (loop for k below 8 sum (ash (mod (+ from k) off) (* 8 k)))))
                                           (list (word 0) (word 8) (* off (floor 16 off))))))))
(defparameter *lz4-pattern* (lz4-pattern-table))

(defmacro define-lz4-decoder (name doc dst-type dst-bits flat-p rd8 rd16 rd32 rd64 wr8 wr16 wr32 wr64)
  (labels ((a+ (x y) `(wrap ,dst-bits (+ ,x ,y)))
           (a- (x y) `(wrap ,dst-bits (- ,x ,y)))
           (u+ (x y) `(wrap 32 (+ ,x ,y)))
           (u- (x y) `(wrap 32 (- ,x ,y)))
           (sr16 (x) (if flat-p `(mem-read 16 ,x) `(mem-read 16 ,x :le)))
           (sr32 (x) (if flat-p `(mem-read 32 ,x) `(mem-read 32 ,x :le)))
           (sr64 (x) (if flat-p `(mem-read 64 ,x) `(mem-read 64 ,x :le)))
           ;; the decoded bytes' 64 bits with the first one lowest, whatever the host's order
           (dr64 (x) (if flat-p `(mem-read 64 (wrap 32 ,x) :le) `(,rd64 ,x)))
           (dw64 (x v) (if flat-p `(mem-write 64 (wrap 32 ,x) ,v :le) `(,wr64 ,x ,v))))
    `(define-kernel ,name (src size dst max)
       ,doc
       (declare (type u32 src size) (type ,dst-type dst max))
       (let ((in 0) (out 0) (bad 0))
         (declare (type u32 in) (type ,dst-type out) (type u8 bad))
         (loop
           (when (or (>= in size) (= bad 1)) (return))
           (let* ((token (mem-read 8 ,(u+ 'src 'in)))
                  (lits (ash token -4))
                  (ml-nib (logand token 15)))
             (declare (type u8 token ml-nib) (type u32 lits))
             (setq in ,(u+ 'in 1))
             (when (= lits 15)
               (let ((b 255))
                 (declare (type u8 b))
                 (loop while (and (= b 255) (< in size))
                       do (setq b (mem-read 8 ,(u+ 'src 'in))
                                lits ,(u+ 'lits 'b)
                                in ,(u+ 'in 1)))
                 (when (= b 255) (setq bad 1))))
             (if (or (= bad 1) (> lits ,(u- 'size 'in)) (> lits ,(a- 'max 'out)))
                 (setq bad 1)
                 (progn
                   ;; Literal copy: flat SRC+IN -> DST+OUT (exact length, zero overrun)
                   (when (> lits 0)
                     (let ((s ,(u+ 'src 'in)) (d ,(a+ 'dst 'out)))
                       (declare (type u32 s) (type ,dst-type d))
                       (cond
                         ,@(when flat-p
                             `(((>= lits 32)
                                (host-mem-move d s lits))))
                         ;; the wild copy: 16 bytes a time, past the literals' end. At least 20 bytes of input are left
                         ;; after them, so it reads nothing past the input, and a block that is right has 19 more
                         ;; bytes of output after them, which write over what is too much; 32 of MAX are left for it
                         ((and (>= ,(u- (u- 'size 'in) 'lits) 20) (>= ,(a- (a- 'max 'out) 'lits) 32))
                          (let ((i 0))
                            (declare (type u32 i))
                            (loop while (< i lits) do
                              (,wr64 ,(a+ 'd 'i) ,(sr64 (u+ 's 'i)))
                              (,wr64 ,(a+ 'd (u+ 'i 8)) ,(sr64 (u+ 's (u+ 'i 8))))
                              (setq i ,(u+ 'i 16)))))
                         ((<= lits 15)
                          (cond
                            ((>= lits 8)
                             (let ((tail ,(u- 'lits 8)))
                               (declare (type u32 tail))
                               (,wr64 d ,(sr64 's))
                               (,wr64 ,(a+ 'd 'tail) ,(sr64 (u+ 's 'tail)))))
                            ((>= lits 4)
                             (let ((tail ,(u- 'lits 4)))
                               (declare (type u32 tail))
                               (,wr32 d ,(sr32 's))
                               (,wr32 ,(a+ 'd 'tail) ,(sr32 (u+ 's 'tail)))))
                            ((>= lits 2)
                             (,wr16 d ,(sr16 's))
                             (let ((tail ,(u- 'lits 1)))
                               (declare (type u32 tail))
                               (,wr8 ,(a+ 'd 'tail) (mem-read 8 ,(u+ 's 'tail)))))
                            (t
                             (,wr8 d (mem-read 8 s)))))
                         ((<= lits 31)
                          (let ((t16 ,(u- 'lits 16)) (t8 ,(u- 'lits 8)))
                            (declare (type u32 t16 t8))
                            (,wr64 d ,(sr64 's))
                            (,wr64 ,(a+ 'd 8) ,(sr64 (u+ 's 8)))
                            (,wr64 ,(a+ 'd 't16) ,(sr64 (u+ 's 't16)))
                            (,wr64 ,(a+ 'd 't8) ,(sr64 (u+ 's 't8)))))
                         (t
                          (let ((i 0))
                            (declare (type u32 i))
                            (loop while (<= ,(u+ 'i 32) lits) do
                              (,wr64 ,(a+ 'd 'i) ,(sr64 (u+ 's 'i)))
                              (,wr64 ,(a+ 'd (u+ 'i 8)) ,(sr64 (u+ 's (u+ 'i 8))))
                              (,wr64 ,(a+ 'd (u+ 'i 16)) ,(sr64 (u+ 's (u+ 'i 16))))
                              (,wr64 ,(a+ 'd (u+ 'i 24)) ,(sr64 (u+ 's (u+ 'i 24))))
                              (setq i ,(u+ 'i 32)))
                            (loop while (<= ,(u+ 'i 8) lits) do
                              (,wr64 ,(a+ 'd 'i) ,(sr64 (u+ 's 'i)))
                              (setq i ,(u+ 'i 8)))
                            (when (< i lits)
                              (let ((tail ,(u- 'lits 8)))
                                (declare (type u32 tail))
                                (,wr64 ,(a+ 'd 'tail) ,(sr64 (u+ 's 'tail))))))))))
                   (setq in ,(u+ 'in 'lits) out ,(a+ 'out 'lits))
                   (when (< in size)
                     (if (> 2 ,(u- 'size 'in))
                         (setq bad 1)
                         (let ((off (mem-read 16 ,(u+ 'src 'in) :le))
                               (len ,(u+ 'ml-nib 4)))
                           (declare (type u32 off len))
                           (setq in ,(u+ 'in 2))
                           (when (= ml-nib 15)
                             (let ((c 255))
                               (declare (type u8 c))
                               (loop while (and (= c 255) (< in size))
                                     do (setq c (mem-read 8 ,(u+ 'src 'in))
                                              len ,(u+ 'len 'c)
                                              in ,(u+ 'in 1)))
                               (when (= c 255) (setq bad 1))))
                           (if (or (= bad 1) (= off 0) (> off out) (> len ,(a- 'max 'out)))
                               (setq bad 1)
                               (progn
                                 ;; Match copy: DST+OUT-OFF -> DST+OUT (exact length, zero overrun)
                                 (let ((d ,(a+ 'dst 'out)))
                                   (declare (type ,dst-type d))
                                   (cond
                                     ,@(when flat-p
                                         `(((and (>= off len) (>= len 32))
                                            (host-mem-move d ,(a- 'd 'off) len))))
                                     ;; wild, as the literals. 8 bytes back or more, each 8 are there before they are
                                     ;; read (16 bytes are two reads and two writes); nearer, 16 bytes of the pattern again and again
                                     ((and (>= ,(u- 'size 'in) 20) (>= ,(a- (a- 'max 'out) 'len) 32))
                                      (if (>= off 8)
                                          (let ((i 0) (s ,(a- 'd 'off)))
                                            (declare (type u32 i) (type ,dst-type s))
                                            (loop while (< i len) do
                                              (,wr64 ,(a+ 'd 'i) (,rd64 ,(a+ 's 'i)))
                                              (,wr64 ,(a+ 'd (u+ 'i 8)) (,rd64 ,(a+ 's (u+ 'i 8))))
                                              (setq i ,(u+ 'i 16))))
                                          (let* ((x ,(dr64 (a- 'd 'off)))
                                                 (y ,(dr64 (a+ (a- 'd 'off) 8)))
                                                 (at (* 3 off))
                                                 (j (aref *lz4-pattern* at))
                                                 (k (aref *lz4-pattern* (+ at 1)))
                                                 (step (wrap 32 (aref *lz4-pattern* (+ at 2))))
                                                 (i 0))
                                            (declare (type u64 x y j k) (type u32 at step i))
                                            (multiple-value-bind (p0 p1 p2 p3 p4 p5 p6 p7 p8 p9 p10 p11 p12 p13 p14 p15)
                                                (bytes-pick ,@(loop for v in '(x y) append (loop for b below 8 collect `(ldb (byte 8 ,(* 8 b)) ,v)))
                                                            ,@(loop for v in '(j k) append (loop for b below 8 collect `(ldb (byte 8 ,(* 8 b)) ,v))))
                                              (let ((lo (logior ,@(loop for b below 8 collect `(ash (the u64 ,(intern (format nil "P~D" b) :os.horizon)) ,(* 8 b)))))
                                                    (hi (logior ,@(loop for b below 8 collect `(ash (the u64 ,(intern (format nil "P~D" (+ b 8)) :os.horizon)) ,(* 8 b))))))
                                                (declare (type u64 lo hi))
                                                (loop while (< i len) do
                                                  ,(dw64 (a+ 'd 'i) 'lo)
                                                  ,(dw64 (a+ 'd (u+ 'i 8)) 'hi)
                                                  (setq i ,(u+ 'i 'step)))))))) 
                                     ((>= off 8)
                                      (let ((s ,(a- 'd 'off)))
                                        (declare (type ,dst-type s))
                                        (cond
                                          ((<= len 15)
                                           (if (>= len 8)
                                               (let ((tail ,(u- 'len 8)))
                                                 (declare (type u32 tail))
                                                 (,wr64 d (,rd64 s))
                                                 (,wr64 ,(a+ 'd 'tail) (,rd64 ,(a+ 's 'tail))))
                                               (let ((tail ,(u- 'len 4)))
                                                 (declare (type u32 tail))
                                                 (,wr32 d (,rd32 s))
                                                 (,wr32 ,(a+ 'd 'tail) (,rd32 ,(a+ 's 'tail))))))
                                          ((and (>= off len) (<= len 31))
                                           (let ((t16 ,(u- 'len 16)) (t8 ,(u- 'len 8)))
                                             (declare (type u32 t16 t8))
                                             (,wr64 d (,rd64 s))
                                             (,wr64 ,(a+ 'd 8) (,rd64 ,(a+ 's 8)))
                                             (,wr64 ,(a+ 'd 't16) (,rd64 ,(a+ 's 't16)))
                                             (,wr64 ,(a+ 'd 't8) (,rd64 ,(a+ 's 't8)))))
                                          (t
                                           (let ((i 0))
                                             (declare (type u32 i))
                                             (when (>= off 32)
                                               (loop while (<= ,(u+ 'i 32) len) do
                                                 (,wr64 ,(a+ 'd 'i) (,rd64 ,(a+ 's 'i)))
                                                 (,wr64 ,(a+ 'd (u+ 'i 8)) (,rd64 ,(a+ 's (u+ 'i 8))))
                                                 (,wr64 ,(a+ 'd (u+ 'i 16)) (,rd64 ,(a+ 's (u+ 'i 16))))
                                                 (,wr64 ,(a+ 'd (u+ 'i 24)) (,rd64 ,(a+ 's (u+ 'i 24))))
                                                 (setq i ,(u+ 'i 32))))
                                             (loop while (<= ,(u+ 'i 8) len) do
                                               (,wr64 ,(a+ 'd 'i) (,rd64 ,(a+ 's 'i)))
                                               (setq i ,(u+ 'i 8)))
                                             ;; Safe overlapping-end 8-byte tail: len >= 16 and i > len - 8 >= len - off.
                                             (when (< i len)
                                               (let ((tail ,(u- 'len 8)))
                                                 (declare (type u32 tail))
                                                 (,wr64 ,(a+ 'd 'tail) (,rd64 ,(a+ 's 'tail))))))))))
                                     ((= off 1)
                                      (let* ((b (,rd8 ,(a- 'd 1)))
                                             (w (wrap 64 (* (the u64 b) #x0101010101010101))))
                                        (declare (type u8 b) (type u64 w))
                                        (if (>= len 8)
                                            (let ((i 0))
                                              (declare (type u32 i))
                                              (loop while (<= ,(u+ 'i 32) len) do
                                                (,wr64 ,(a+ 'd 'i) w)
                                                (,wr64 ,(a+ 'd (u+ 'i 8)) w)
                                                (,wr64 ,(a+ 'd (u+ 'i 16)) w)
                                                (,wr64 ,(a+ 'd (u+ 'i 24)) w)
                                                (setq i ,(u+ 'i 32)))
                                              (loop while (<= ,(u+ 'i 8) len) do
                                                (,wr64 ,(a+ 'd 'i) w)
                                                (setq i ,(u+ 'i 8)))
                                              (when (< i len)
                                                (,wr64 ,(a+ 'd (u- 'len 8)) w)))
                                            (let ((w32 (ldb (byte 32 0) w)))
                                              (declare (type u32 w32))
                                              (,wr32 d w32)
                                              (,wr32 ,(a+ 'd (u- 'len 4)) w32)))))
                                     ((= off 2)
                                      (let* ((h (,rd16 ,(a- 'd 2)))
                                             (w (wrap 64 (* (the u64 h) #x0001000100010001)))
                                             (i 0))
                                        (declare (type u16 h) (type u64 w) (type u32 i))
                                        (loop while (<= ,(u+ 'i 8) len) do
                                          (,wr64 ,(a+ 'd 'i) w)
                                          (setq i ,(u+ 'i 8)))
                                        (when (<= ,(u+ 'i 4) len)
                                          (,wr32 ,(a+ 'd 'i) (ldb (byte 32 0) w))
                                          (setq i ,(u+ 'i 4)))
                                        (when (<= ,(u+ 'i 2) len)
                                          (,wr16 ,(a+ 'd 'i) h)
                                          (setq i ,(u+ 'i 2)))
                                        (when (< i len)
                                          (,wr8 ,(a+ 'd 'i) (,rd8 ,(a- 'd 2))))))
                                     ((= off 4)
                                      (let* ((v (,rd32 ,(a- 'd 4)))
                                             (w (wrap 64 (* (the u64 v) #x0000000100000001)))
                                             (i 0))
                                        (declare (type u32 v i) (type u64 w))
                                        (loop while (<= ,(u+ 'i 8) len) do
                                          (,wr64 ,(a+ 'd 'i) w)
                                          (setq i ,(u+ 'i 8)))
                                        (when (<= ,(u+ 'i 4) len)
                                          (,wr32 ,(a+ 'd 'i) v)
                                          (setq i ,(u+ 'i 4)))
                                        (when (<= ,(u+ 'i 2) len)
                                          (let ((p ,(a+ 'd 'i)))
                                            (declare (type ,dst-type p))
                                            (,wr16 p (,rd16 ,(a- 'p 4))))
                                          (setq i ,(u+ 'i 2)))
                                        (when (< i len)
                                          (let ((p ,(a+ 'd 'i)))
                                            (declare (type ,dst-type p))
                                            (,wr8 p (,rd8 ,(a- 'p 4)))))))
                                     (t
                                      (let ((step off) (i 0))
                                        (declare (type u32 step i))
                                        (loop while (and (< i len) (< step 8)) do
                                          (let ((chunk (min step ,(u- 'len 'i))) (k 0))
                                            (declare (type u32 chunk k))
                                            (loop while (< k chunk) do
                                              (let ((p ,(a+ 'd (u+ 'i 'k))))
                                                (declare (type ,dst-type p))
                                                (,wr8 p (,rd8 ,(a- 'p 'step))))
                                              (setq k ,(u+ 'k 1)))
                                            (setq i ,(u+ 'i 'chunk) step (wrap 32 (ash step 1)))))
                                        (loop while (<= ,(u+ 'i 8) len) do
                                          (let ((p ,(a+ 'd 'i)))
                                            (declare (type ,dst-type p))
                                            (,wr64 p (,rd64 ,(a- 'p 'step))))
                                          (setq i ,(u+ 'i 8)))
                                        (when (<= ,(u+ 'i 4) len)
                                          (let ((p ,(a+ 'd 'i)))
                                            (declare (type ,dst-type p))
                                            (,wr32 p (,rd32 ,(a- 'p 'step))))
                                          (setq i ,(u+ 'i 4)))
                                        (when (<= ,(u+ 'i 2) len)
                                          (let ((p ,(a+ 'd 'i)))
                                            (declare (type ,dst-type p))
                                            (,wr16 p (,rd16 ,(a- 'p 'step))))
                                          (setq i ,(u+ 'i 2)))
                                        (when (< i len)
                                          (let ((p ,(a+ 'd 'i)))
                                            (declare (type ,dst-type p))
                                            (,wr8 p (,rd8 ,(a- 'p 'step)))))))))
                                 (setq out ,(a+ 'out 'len)))))))))))
         (if (= bad 1) -1 out)))))

(define-lz4-decoder lz4-decode
  "decode the LZ4 block of SIZE bytes at SRC (flat) to DST (wide), at most MAX
   bytes -> the bytes written, or -1 when the block is corrupt"
  u64 64 nil wr8 wr16 wr32 wr64 ww8 ww16 ww32 ww64)

(defmacro lz4-flat-r8 (a) `(mem-read 8 (wrap 32 ,a)))
(defmacro lz4-flat-r16 (a) `(mem-read 16 (wrap 32 ,a)))
(defmacro lz4-flat-r32 (a) `(mem-read 32 (wrap 32 ,a)))
(defmacro lz4-flat-r64 (a) `(mem-read 64 (wrap 32 ,a)))
(defmacro lz4-flat-w8 (a v) `(mem-write 8 (wrap 32 ,a) ,v))
(defmacro lz4-flat-w16 (a v) `(mem-write 16 (wrap 32 ,a) ,v))
(defmacro lz4-flat-w32 (a v) `(mem-write 32 (wrap 32 ,a) ,v))
(defmacro lz4-flat-w64 (a v) `(mem-write 64 (wrap 32 ,a) ,v))

(define-lz4-decoder lz4-decode-flat
  "decode the LZ4 block of SIZE bytes at SRC (flat) to DST (flat), at most MAX
   bytes -> the bytes written, or -1 when the block is corrupt"
  u32 32 t lz4-flat-r8 lz4-flat-r16 lz4-flat-r32 lz4-flat-r64
      lz4-flat-w8 lz4-flat-w16 lz4-flat-w32 lz4-flat-w64)
