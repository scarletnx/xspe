;;;; shared.lisp - the memory that the RSX's pictures lie in, and what the SPUs do there
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; On a console a colour surface is memory: the RSX draws there, and the SPUs read it and write it, in turn, as often
;;;; as the program likes. A presenter keeps the surface as an image of its own, so the two have to be brought together,
;;;; and for that somebody has to know what the SPUs did. It is noted here, by the pieces of 64 KiB that a surface lies
;;;; in:
;;;;
;;;;   - whether an SPU has read there what the RSX drew. What the RSX draws into such a surface is owed to memory, and
;;;;     is given before the RSX gives a notice (a label, a semaphore, its reference): that is what the reader waits for.
;;;;     Memory is used again: what a transfer or an SPU has written over the drawing is not the drawing any more, and
;;;;     who reads that needs nothing of the surface;
;;;;   - which lines of 128 bytes the SPUs have written. They go into the image before the RSX uses it again. By lines
;;;;     and not by pages: SPUs write a picture in bands and the RSX blends over what is done, so a page may hold a line
;;;;     that an SPU has just written beside one that the RSX has drawn over since.
;;;;
;;;; Any thread notes (an SPU's transfers, src/isa/spu/mfc.lisp); only the RSX's asks. A note is made after the bytes,
;;;; and a line's is taken away before they are read, so a line that is written meanwhile is found the next time. That
;;;; holds only while each side's accesses stay in that order for the other (ORDER-ACCESSES): the writer's bytes, their
;;;; line, the piece, *SHARED-NOTED*; and the asker's way back, each note gone before what it stands for is read.

(in-package :isa.rsx)

(defconstant +rsx-shared-pieces+ 8192)  ; 512 MiB, main memory and the RSX's own: no surface lies elsewhere
(defconstant +rsx-shared-lines+ 512)    ; in a piece

(declaim (type (simple-array (unsigned-byte 16) (65536)) *shared-slot*)
         (type (simple-array u8 (65536)) *shared-read* *shared-wrote* *shared-took* *shared-whole*)
         (type (simple-array u8 (4194304)) *shared-line* *shared-taken* *shared-drawn*)
         (type (simple-array u64 (256)) *shared-keys*) (type (simple-array u32 (256)) *shared-turns*)
         (type u8 *shared-noted*) (type u8 *shared-news*)
         (type u32 *shared-turn* *shared-count* *shared-full* *shared-used*))
(defvar *shared-slot* (make-array 65536 :element-type '(unsigned-byte 16) :initial-element 0)
  "for each piece of the address space: its place in the line tables + 1, 0 where no surface has been")
(defvar *shared-read* (make-array 65536 :element-type 'u8 :initial-element 0)
  "1: an SPU has read in the piece what the RSX drew")
(defvar *shared-wrote* (make-array 65536 :element-type 'u8 :initial-element 0) "1: some line of it is noted")
(defvar *shared-took* (make-array 65536 :element-type 'u8 :initial-element 0)
  "1: the last RSX-SHARED-TAKE took lines of it")
(defvar *shared-line* (make-array 4194304 :element-type 'u8 :initial-element 0) "1: an SPU wrote the line")
(defvar *shared-taken* (make-array 4194304 :element-type 'u8 :initial-element 0)
  "1: the last RSX-SHARED-TAKE took it, 2: and somebody asked for it")
(defvar *shared-drawn* (make-array 4194304 :element-type 'u8 :initial-element 0)
  "bit 0: the RSX's drawing is what the line holds, or is owed there; nobody has overwritten the whole line since.
   bit 1: an SPU has written into the line since the last RSX-SHARED-NOTE (survives RSX-SHARED-TAKE)")
(defvar *shared-whole* (make-array 65536 :element-type 'u8 :initial-element 0)
  "1: every line of the piece has *SHARED-DRAWN* equal to 1 (RSX drawing, no SPU write since)")
(defparameter *shared-used* 0 "how many are 2")
(defparameter *shared-count* 0)
(defparameter *shared-full* 0 "pieces that found no place: what an SPU does there is not seen")
(defparameter *shared-noted* 0 "1: a line was noted since RSX-SHARED-NEW-P last looked")
(defparameter *shared-turn* 1 "how often it was 1, + 1")
(defvar *shared-keys* (make-array 256 :element-type 'u64 :initial-element 0) "what RSX-SHARED-NEW-P was asked for")
(defvar *shared-turns* (make-array 256 :element-type 'u32 :initial-element 0) "and in which turn")
(defparameter *shared-news* 0 "1: an SPU has read a piece for the first time since RSX-SHARED-NEWS asked")

(defmacro do-shared-pieces ((i ea bytes) &body body)
  "BODY for each piece I of the BYTES (not 0) at EA"
  (let ((last (gensym "LAST")))
    `(let ((,i (ash ,ea -16)) (,last (ash (wrap 32 (+ ,ea (- ,bytes 1))) -16)))
       (declare (type u32 ,i ,last))
       (loop while (<= ,i ,last) do (progn ,@body) (setq ,i (+ ,i 1))))))

(defmacro shared-line-of (slot ea)
  "the place in the line tables of the line at EA, in the piece of SLOT (not 0)"
  `(logand #x3FFFFF (+ (* +rsx-shared-lines+ (- ,slot 1)) (logand (ash ,ea -7) (- +rsx-shared-lines+ 1)))))

(defun rsx-shared-note (ea bytes)
  "the RSX has drawn a surface that lies in the BYTES at EA"
  (declare (type u32 ea bytes))
  (unless (= bytes 0)
    (do-shared-pieces (i ea bytes)
      (when (= (aref *shared-slot* i) 0)
        (if (>= *shared-count* +rsx-shared-pieces+)
            (setq *shared-full* (wrap 32 (+ *shared-full* 1)))
            (progn (setq *shared-count* (+ *shared-count* 1))
                   (setf (aref *shared-slot* i) *shared-count*))))
      (let ((slot (aref *shared-slot* i)) (at (max ea (ash i 16)))
            (end (min (+ (ash i 16) 65535) (+ ea (- bytes 1)))))
        (declare (type u32 slot at end))
        (unless (or (= slot 0) (= (aref *shared-whole* i) 1))
          (when (= (- end at) 65535) (setf (aref *shared-whole* i) 1)) ; before the lines: who writes one now undoes it
          (loop for line of-type u32 from (ash at -7) to (ash end -7)
                do (setf (aref *shared-drawn* (shared-line-of slot (ash line 7))) 1))))))
  nil)

(defun rsx-shared-overwrote (ea stride row rows)
  "a transfer of the RSX's has written ROWS rows of ROW bytes, STRIDE bytes apart from EA on, as they lie in memory: the
   lines that it wrote whole are not the drawing any more"
  (declare (type u32 ea stride row rows))
  (dotimes (y rows)
    (let ((at (wrap 32 (+ ea (* y stride)))))
      (declare (type u32 at))
      (loop for line of-type u32 from (ash (wrap 32 (+ at 127)) -7) below (ash (wrap 32 (+ at row)) -7)
            do (let ((slot (aref *shared-slot* (ash line -9))))
                 (declare (type u32 slot))
                 (unless (= slot 0)
                   (setf (aref *shared-drawn* (shared-line-of slot (ash line 7))) 0
                         (aref *shared-whole* (ash line -9)) 0))))))
  nil)

(defun rsx-shared-moved (get ea bytes)
  "an SPU has read (GET) or written the BYTES at EA"
  (declare (type u32 ea bytes))
  (unless (= bytes 0)
    (do-shared-pieces (i ea bytes)
      (let ((slot (aref *shared-slot* i)))
        (declare (type u32 slot))
        (unless (= slot 0)
          (order-accesses :ss)
          (let ((at (max ea (ash i 16))) (end (min (+ (ash i 16) 65535) (+ ea (- bytes 1)))))
            (declare (type u32 at end))
            (if get
                (when (= (aref *shared-read* i) 0)
                  (loop for line of-type u32 from (ash at -7) to (ash end -7)
                        do (when (logbitp 0 (aref *shared-drawn* (shared-line-of slot (ash line 7))))
                             (setf (aref *shared-read* i) 1)
                             (order-accesses :ss)
                             (setq *shared-news* 1)
                             (return))))
                (progn
                  (loop for line of-type u32 from (ash at -7) to (ash end -7)
                        do (let* ((k (shared-line-of slot (ash line 7)))
                                  (whole (and (>= (ash line 7) at) (<= (+ (ash line 7) 127) end))))
                             (declare (type u32 k))
                             (setf (aref *shared-line* k) 1
                                   (aref *shared-drawn* k) (if whole 2 (logior (aref *shared-drawn* k) 2)))))
                  (order-accesses :ss)
                  (setf (aref *shared-whole* i) 0
                        (aref *shared-wrote* i) 1)
                  (order-accesses :ss)
                  (setq *shared-noted* 1))))))))
  nil)

(defun rsx-shared-new-p (key)
  "1 when a line, any, was noted since this was last asked with KEY, a surface's; a draw asks for each of its surfaces
   and textures, and nearly always nothing is new"
  (declare (type u64 key))
  (order-accesses :ll)                  ; after the label that says that the SPU is done
  (when (/= *shared-noted* 0)
    (setq *shared-noted* 0 *shared-turn* (wrap 32 (+ *shared-turn* 1)))
    (order-accesses :sl))
  (let ((i (logand 255 (logxor key (ash key -8) (ash key -19) (ash key -32)))))
    (declare (type u32 i))
    (if (and (= (aref *shared-keys* i) key) (= (aref *shared-turns* i) *shared-turn*))
        0
        (progn (setf (aref *shared-keys* i) key (aref *shared-turns* i) *shared-turn*) 1))))

(defun rsx-shared-news ()
  "1 when an SPU has read a piece for the first time since this was last asked"
  (if (= *shared-news* 0) 0 (progn (setq *shared-news* 0) (order-accesses :sl) 1)))

(defun rsx-shared-read-p (ea bytes)
  "1 when an SPU has read in some piece of the BYTES at EA what the RSX drew there"
  (declare (type u32 ea bytes))
  (unless (= bytes 0)
    (do-shared-pieces (i ea bytes)
      (unless (= (aref *shared-read* i) 0) (return-from rsx-shared-read-p 1))))
  0)

(defun rsx-shared-wrote-p (ea bytes)
  "1 when the SPUs have written some line of the BYTES at EA since the last RSX-SHARED-TAKE there"
  (declare (type u32 ea bytes))
  (unless (= bytes 0)
    (do-shared-pieces (i ea bytes)
      (unless (= (aref *shared-wrote* i) 0)
        (let ((slot (aref *shared-slot* i)) (at (max ea (ash i 16)))
              (end (min (+ (ash i 16) 65535) (+ ea (- bytes 1)))))
          (declare (type u32 slot at end))
          (loop for line of-type u32 from (ash at -7) to (ash end -7)
                do (unless (= (aref *shared-line* (shared-line-of slot (ash line 7))) 0)
                     (return-from rsx-shared-wrote-p 1)))))))
  0)

(defun rsx-shared-spu-written-p (ea bytes)
  "1 when an SPU has written any line in the BYTES at EA since the last RSX-SHARED-NOTE there (survives RSX-SHARED-TAKE)"
  (declare (type u32 ea bytes))
  (unless (= bytes 0)
    (order-accesses :ll)
    (do-shared-pieces (i ea bytes)
      (let ((slot (aref *shared-slot* i)))
        (declare (type u32 slot))
        (when (and (/= slot 0) (= (aref *shared-whole* i) 0))
          (let ((at (max ea (ash i 16))) (end (min (+ (ash i 16) 65535) (+ ea (- bytes 1)))))
            (declare (type u32 at end))
            (loop for line of-type u32 from (ash at -7) to (ash end -7)
                  do (when (logbitp 1 (aref *shared-drawn* (shared-line-of slot (ash line 7))))
                       (return-from rsx-shared-spu-written-p 1))))))))
  0)

(defun rsx-shared-line-spu-written-p (ea)
  "1 when an SPU has written into the 128-byte line containing EA since the last RSX-SHARED-NOTE there"
  (declare (type u32 ea))
  (let* ((i (ash ea -16)) (slot (aref *shared-slot* i)))
    (declare (type u32 i slot))
    (if (and (/= slot 0) (= (aref *shared-whole* i) 0)
             (logbitp 1 (aref *shared-drawn* (shared-line-of slot ea))))
        1 0)))

(defun rsx-shared-take (ea bytes)
  "the lines of the BYTES at EA that the SPUs have written since they were last taken: how many. RSX-SHARED-TAKEN-P
   tells which, and RSX-SHARED-RETURN ends it"
  (declare (type u32 ea bytes))
  (let ((n 0) (from (ash ea -7)) (to (ash (wrap 32 (+ ea (- (max bytes 1) 1))) -7)))
    (declare (type u32 n from to))
    (setq *shared-used* 0)
    (do-shared-pieces (i ea (max bytes 1))
      ;; read once: a line that is noted between two reads would be taken, and nobody told
      (let ((wrote (aref *shared-wrote* i)))
        (declare (type u8 wrote))
        (setf (aref *shared-took* i) wrote))
      (unless (= (aref *shared-took* i) 0)
        (setf (aref *shared-wrote* i) 0)
        (order-accesses :sl)
        (let ((slot (aref *shared-slot* i)) (line (ash i 9)) (left 0))
          (declare (type u32 slot line) (type u8 left))
          (dotimes (k +rsx-shared-lines+)
            (let* ((at (shared-line-of slot (ash k 7))) (new (aref *shared-line* at)))
              (declare (type u32 at) (type u8 new))
              (unless (= new 0)
                (if (and (>= (+ line k) from) (<= (+ line k) to))
                    (progn (setf (aref *shared-line* at) 0) (setq n (+ n 1)))
                    (setq new 0 left 1)))      ; another surface's, which shares the piece
              (setf (aref *shared-taken* at) new)))
          (unless (= left 0) (setf (aref *shared-wrote* i) 1)))))
    (unless (= n 0) (order-accesses :ll :sl)) ; and now the bytes
    n))

(defun rsx-shared-taken-p (ea)
  "1 when the last RSX-SHARED-TAKE took the line that EA lies in: it is the caller's then"
  (declare (type u32 ea))
  (let ((i (ash ea -16)))
    (declare (type u32 i))
    (if (= (aref *shared-took* i) 0)
        0
        (let* ((at (shared-line-of (aref *shared-slot* i) ea)) (v (aref *shared-taken* at)))
          (declare (type u32 at) (type u8 v))
          (when (= v 1)
            (setf (aref *shared-taken* at) 2)
            (setq *shared-used* (wrap 32 (+ *shared-used* 1))))
          (min v 1)))))

(defun rsx-shared-return (ea bytes n)
  "the end of what RSX-SHARED-TAKE began, with the same EA and BYTES and the N that it gave: the lines that nobody asked
   for are noted again. They lie between the rows of the surface that they were taken for, and are another's"
  (declare (type u32 ea bytes n))
  (when (/= n *shared-used*)
    (do-shared-pieces (i ea (max bytes 1))
      (unless (= (aref *shared-took* i) 0)
        (let ((slot (aref *shared-slot* i)) (left 0))
          (declare (type u32 slot) (type u8 left))
          (dotimes (k +rsx-shared-lines+)
            (let ((at (shared-line-of slot (ash k 7))))
              (declare (type u32 at))
              (when (= (aref *shared-taken* at) 1) (setf (aref *shared-line* at) 1) (setq left 1))))
          (unless (= left 0) (setf (aref *shared-wrote* i) 1))))))
  nil)

(defun rsx-shared-reset ()
  "no surface has been anywhere"
  (dotimes (i 65536)
    (setf (aref *shared-slot* i) 0 (aref *shared-read* i) 0 (aref *shared-wrote* i) 0 (aref *shared-took* i) 0
          (aref *shared-whole* i) 0))
  (dotimes (k (* +rsx-shared-lines+ *shared-count*))
    (setf (aref *shared-line* k) 0 (aref *shared-drawn* k) 0))
  (setq *shared-count* 0 *shared-full* 0 *shared-news* 0 *shared-noted* 0 *shared-turn* (wrap 32 (+ *shared-turn* 1)))
  nil)
