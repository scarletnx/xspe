;;;; z3ds.lisp - a z3ds game, what Azahar's launcher keeps a game in to take less disk: read where it lies, a frame at a time.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Ported from ScarletNX's src/3ds/loader/z3ds.c [SCARLETNX], which unpacks
;;;; the game once into a file: here each read unpacks the frame that holds
;;;; it, and nothing is written. The layout is Azahar's Z3DSFileHeader
;;;; (common/file_derived.h [AZAHAR]): "Z3DS", the game's own magic, the
;;;; version (1) and a reserved byte (0), the header's size (16 bits, #x20 at
;;;; least), the metadata's (32), the stream's and the game's (64 each); the
;;;; metadata, then the game as a zstd seekable stream [ZSTDSEEK]: frames of
;;;; zstd (lib's zstd.lisp; Azahar's are 256 KiB of the game, a CIA's 32 MiB),
;;;; then the seek table as a skippable frame (magic 184D2A5Eh): each frame's
;;;; compressed and unpacked size, and its XXH64's low half when the
;;;; descriptor's bit 7 says so, then the frames' count, the descriptor and
;;;; the magic 8F92EAB1h. Each size is checked against the file: the header's
;;;; parts must make the file, the frames the stream and the game.
;;;;
;;;; A source is a host file the loader reads (the game, its update, its DLC:
;;;; cia.lisp, dlc.lisp); SRC-READ and SRC-SIZE read a z3ds one as its game,
;;;; any other as it is. Each z3ds source keeps the last frame it unpacked.

(in-package :sys.ctr)

(defconstant +z3-sources+ 3)
(defconstant +z3-frames-max+ 65536)    ; 16 GiB of a cartridge's 256 KiB frames: past it no game is one
(defconstant +z3-frame-max+ #x4000000) ; a frame unpacked, 64 MiB at most (Azahar's largest is 32)

(declaim (type (simple-array u32 (3)) *z3-fh* *z3-count* *z3-table* *z3-buf* *z3-raw* *z3-cur* *z3-check*)
         (type (simple-array u64 (3)) *z3-stream* *z3-size*))
(defparameter *z3-fh* (make-array 3 :element-type 'u32 :initial-element #xFFFFFFFF))  ; its host file
(defparameter *z3-stream* (make-array 3 :element-type 'u64 :initial-element 0))       ; where its frames start
(defparameter *z3-size* (make-array 3 :element-type 'u64 :initial-element 0))         ; the game's size
(defparameter *z3-count* (make-array 3 :element-type 'u32 :initial-element 0))        ; its frames
;; its frames, staged: 32 bytes each, the compressed offset (in the stream) and the unpacked one (64 bits each),
;; the compressed and the unpacked size, the checksum (32 bits each)
(defparameter *z3-table* (make-array 3 :element-type 'u32 :initial-element 0))
(defparameter *z3-check* (make-array 3 :element-type 'u32 :initial-element 0))        ; 1: the table has checksums
(defparameter *z3-buf* (make-array 3 :element-type 'u32 :initial-element 0))          ; the frame unpacked, staged
(defparameter *z3-raw* (make-array 3 :element-type 'u32 :initial-element 0))          ; the frame as it lies, staged
(defparameter *z3-cur* (make-array 3 :element-type 'u32 :initial-element #xFFFFFFFF)) ; the frame in *Z3-BUF*

(defun z3-reset ()
  (dotimes (k +z3-sources+) (setf (aref *z3-fh* k) #xFFFFFFFF (aref *z3-cur* k) #xFFFFFFFF (aref *z3-count* k) 0))
  nil)

(defun z3-source (fh)
  "the z3ds source of the host file FH -> its index, +Z3-SOURCES+ when FH is no z3ds one"
  (declare (type u32 fh))
  (let ((r +z3-sources+))
    (declare (type u32 r))
    (dotimes (k +z3-sources+) (when (and (= r +z3-sources+) (= (aref *z3-fh* k) fh)) (setq r k)))
    r))

(defmacro z3-entry (k i field)
  "frame I's FIELD of source K's table: 0 compressed offset, 8 unpacked offset (64 bits), 16 compressed size, 20
   unpacked size, 24 checksum (32 bits)"
  (if (< field 16)
      `(rd64 (+ (aref *z3-table* ,k) (* 32 ,i) ,field))
      `(rd32 (+ (aref *z3-table* ,k) (* 32 ,i) ,field))))

(defun z3-open (fh)
  "the host file FH, when it is a z3ds game: its seek table read and checked, a source made of it -> FMT-OK; a
   file that is no z3ds -> FMT-OK, read as it is; a malformed one -> an error (said)"
  (declare (type u32 fh))
  (let ((h (stage-alloc #x20)) (size (host-file-size fh)) (k (z3-source #xFFFFFFFF)))
    (declare (type u32 h k) (type s64 size))
    (if (or (= h 0) (< size #x20) (/= (host-file-read fh 0 h #x20) #x20) (not (bytes= h "Z3DS")))
        fmt-ok
        (let* ((hsize (rd16 (+ h #xA))) (msize (rd32 (+ h #xC))) (csize (rd64 (+ h #x10))) (usize (rd64 (+ h #x18)))
               (stream (+ hsize msize)))
          (declare (type u32 hsize msize) (type u64 csize usize stream))
          (cond ((or (/= (rd8 (+ h 8)) 1) (/= (rd8 (+ h 9)) 0))
                 (say 0 "ctr: the z3ds game's version is " (udec (rd8 (+ h 8))) "." (udec (rd8 (+ h 9)))
                      ": the kit reads version 1.0")
                 fmt-e-unsupported)
                ((or (< hsize #x20) (/= (+ stream csize) (wrap 64 size)) (= usize 0) (> usize #x200000000)
                     (< csize 17))
                 (say 0 "ctr: the z3ds game's header (" (udec hsize) " bytes), metadata (" (udec msize)
                      "), stream (" (udec csize) ") and game (" (udec usize) ") do not make its file of "
                      (udec (wrap 64 size)) " bytes")
                 fmt-e-format)
                ((= k +z3-sources+) (say 0 "ctr: the z3ds games given are more than " (udec +z3-sources+)) fmt-e-space)
                (t (z3-table k fh stream csize usize)))))))

(defun z3-table (k fh stream csize usize)
  "source K of the host file FH: the seek table at the end of its stream (CSIZE bytes from STREAM) read, each frame
   placed, the sums held to the stream and the game (USIZE bytes) -> FMT-OK or an error (said)"
  (declare (type u32 k fh) (type u64 stream csize usize))
  (let ((foot (stage-alloc 16)))
    (declare (type u32 foot))
    (if (/= (host-file-read fh (+ stream csize -9) foot 9) 9)
        fmt-e-io
        (let* ((count (rd32 foot)) (check (logand (ash (rd8 (+ foot 4)) -7) 1)) (each (if (= check 1) 12 8))
               (tsize (+ (* count each) 9)) (tat (- (+ stream csize) tsize 8)))
          (declare (type u32 count check each) (type u64 tsize tat))
          (cond ((/= (rd32 (+ foot 5)) #x8F92EAB1)
                 (say 0 "ctr: the z3ds game's stream does not end with a seek table (magic 8F92EAB1)") fmt-e-format)
                ((or (= count 0) (> count +z3-frames-max+) (> (+ tsize 8) csize)
                     (/= (logand (rd8 (+ foot 4)) #x7C) 0))
                 (say 0 "ctr: the z3ds game's seek table lists " (udec count) " frames, which its stream of "
                      (udec csize) " bytes does not hold") fmt-e-format)
                (t
                 (let ((raw (stage-alloc (wrap 32 (+ tsize 8)))) (table (stage-alloc (* 32 count))) (c 0) (u 0)
                       (cmax 0) (umax 0) (r fmt-ok))
                   (declare (type u32 raw table cmax umax) (type u64 c u) (type s32 r))
                   (if (or (= raw 0) (= table 0)
                           (/= (host-file-read fh tat raw (wrap 32 (+ tsize 8))) (+ tsize 8)))
                       (setq r fmt-e-io)
                       (dotimes (i count)
                         (let ((e (+ raw 8 (* i each))) (t2 (+ table (* 32 i))))
                           (declare (type u32 e t2))
                           (wr64 t2 c) (wr64 (+ t2 8) u) (wr32 (+ t2 16) (rd32 e)) (wr32 (+ t2 20) (rd32 (+ e 4)))
                           (wr32 (+ t2 24) (if (= check 1) (rd32 (+ e 8)) 0))
                           (setq c (+ c (rd32 e)) u (+ u (rd32 (+ e 4))) cmax (max cmax (rd32 e))
                                 umax (max umax (rd32 (+ e 4)))))))
                   (cond ((/= r fmt-ok) nil)
                         ((or (/= (rd32 raw) #x184D2A5E) (/= (rd32 (+ raw 4)) tsize))
                          (say 0 "ctr: the z3ds game's seek table is not in a skippable frame of its size")
                          (setq r fmt-e-format))
                         ((or (/= (+ c tsize 8) csize) (/= u usize))
                          (say 0 "ctr: the z3ds game's frames make " (udec c) " bytes of stream and " (udec u)
                               " of game; its header says " (udec (- csize tsize 8)) " and " (udec usize))
                          (setq r fmt-e-format))
                         ((> umax +z3-frame-max+)
                          (say 0 "ctr: a z3ds frame unpacks to " (udec umax) " bytes: the kit takes "
                               (udec +z3-frame-max+))
                          (setq r fmt-e-unsupported))
                         (t
                          (let ((buf (stage-alloc umax)) (cbuf (stage-alloc cmax)))
                            (declare (type u32 buf cbuf))
                            (if (or (= buf 0) (= cbuf 0))
                                (progn (say 0 "ctr: the z3ds game's frames (" (udec umax) " bytes unpacked) do not fit"
                                            " the staging area")
                                       (setq r fmt-e-space))
                                (progn
                                  (setf (aref *z3-fh* k) fh (aref *z3-stream* k) stream (aref *z3-size* k) usize
                                        (aref *z3-count* k) count (aref *z3-check* k) check (aref *z3-table* k) table
                                        (aref *z3-buf* k) buf (aref *z3-raw* k) cbuf (aref *z3-cur* k) #xFFFFFFFF)
                                  (say 1 "ctr: z3ds, " (udec usize) " bytes of game in " (udec count) " frames of "
                                       (udec umax) " bytes at most"))))))
                   r)))))))

;;; ---- reading ---------------------------------------------------------------------------------

(defun z3-frame (k off)
  "source K's frame that holds the game's byte OFF unpacked in its buffer -> its index, #xFFFFFFFF when it cannot
   be (said)"
  (declare (type u32 k) (type u64 off))
  (let ((lo 0) (hi (- (aref *z3-count* k) 1)))
    (declare (type u32 lo hi))
    ;; the last frame whose unpacked offset is at or before OFF
    (loop while (< lo hi) do
      (let ((mid (ash (+ lo hi 1) -1)))
        (declare (type u32 mid))
        (if (<= (z3-entry k mid 8) off) (setq lo mid) (setq hi (- mid 1)))))
    (if (= lo (aref *z3-cur* k))
        lo
        (let* ((cs (z3-entry k lo 16)) (us (z3-entry k lo 20)) (raw (aref *z3-raw* k)) (buf (aref *z3-buf* k))
               (got (host-file-read (aref *z3-fh* k) (+ (aref *z3-stream* k) (z3-entry k lo 0)) raw cs))
               (r (if (= got cs) (zstd-frame raw cs buf us) zstd-e-format)))
          (declare (type u32 cs us raw buf) (type s64 got) (type (signed-byte 32) r))
          (setf (aref *z3-cur* k) #xFFFFFFFF)
          (cond ((/= got cs)
                 (say 0 "ctr: the z3ds game's frame " (udec lo) " cannot be read whole") #xFFFFFFFF)
                ((or (/= r us) (/= *zstd-used* cs))
                 (say 0 "ctr: the z3ds game's frame " (udec lo) " unpacks to " (dec r) " (a negative: refused, "
                      "zstd.lisp's code) of its " (udec us) " bytes, taking " (udec *zstd-used*) " of its " (udec cs))
                 #xFFFFFFFF)
                ((and (= (aref *z3-check* k) 1) (/= (wrap 32 (xxh64 buf us)) (z3-entry k lo 24)))
                 (say 0 "ctr: the z3ds game's frame " (udec lo) " does not unpack to its checksum") #xFFFFFFFF)
                (t (setf (aref *z3-cur* k) lo) lo))))))

(defun src-read (fh off ea n)
  "N bytes of the source FH from OFF to EA: a z3ds source's game, unpacked, any other file as it is -> how many"
  (declare (type u32 fh ea n) (type u64 off))
  (let ((k (z3-source fh)) (r 0))
    (declare (type u32 k) (type s64 r))
    (if (= k +z3-sources+)
        (setq r (host-file-read fh off ea n))
        (let ((done 0))
          (declare (type u32 done))
          (loop while (and (< done n) (< (+ off done) (aref *z3-size* k))) do
            (let ((f (z3-frame k (+ off done))))
              (declare (type u32 f))
              (if (= f #xFFFFFFFF)
                  (setq n done)
                  (let* ((at (- (+ off done) (z3-entry k f 8)))
                         (take (wrap 32 (min (- n done) (- (z3-entry k f 20) at)))))
                    (declare (type u64 at) (type u32 take))
                    (guest-move (+ ea done) (+ (aref *z3-buf* k) (wrap 32 at)) take)
                    (setq done (+ done take))))))
          (setq r done)))
    r))

(defun src-size (fh)
  "the size of the source FH: a z3ds source's game's"
  (declare (type u32 fh))
  (let ((k (z3-source fh)) (r 0))
    (declare (type u32 k) (type s64 r))
    (setq r (if (= k +z3-sources+) (host-file-size fh) (wrap 63 (aref *z3-size* k))))
    r))
