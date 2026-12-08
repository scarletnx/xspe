;;;; dlc.lisp - a game's add-on content (DLC): its CIA's contents read where they lie, each one's RomFS for fs:USER.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Ported from ScarletNX's src/3ds/loader/dlc.c and mapped.c [SCARLETNX]. A
;;;; DLC (--dlc) is a CIA (or a bundle's: tar.lisp) of title type #x0004008C whose TMD lists contents
;;;; that are NCCHs holding only a RomFS; its title ID's low 28 bits are the
;;;; game's (Azahar's game list finds a game's add-on content so [AZAHAR]).
;;;; Each content the CIA holds is read as an application's NCCH is, through
;;;; view 2 (crypt.lisp: the ticket's title key for its CBC layer, its own
;;;; NCCH keys), and its RomFS level 3 is kept; a content the TMD lists and
;;;; the CIA leaves out is kept as listed, as am:app lists it (owned, not
;;;; downloaded). The keys each content needs are made at the load, as the
;;;; game's are, and kept for the run (no save state's: main.lisp). fs:USER's
;;;; NCCH archive reads a content's RomFS by its place in the TMD
;;;; (DLC-ROMFS-READ); am:app answers from the TMD (service/am.lisp).

(in-package :sys.ctr)

(defconstant +dlc-max+ 512)            ; the contents a DLC's TMD lists that the kit takes

(declaim (type u64 *dlc-title*)
         (type u32 *dlc-file* *dlc-count* *dlc-version* *dlc-type* *dlc-cur* *dlc-cbc*)
         (type (simple-array u64 (512)) *dc-at* *dc-size* *dc-pid* *dc-romfs* *dc-romfs-size* *dc-lv3* *dc-lv3-size*)
         (type (simple-array u32 (512)) *dc-index* *dc-type* *dc-id* *dc-present* *dc-ver1* *dc-crypt*)
         (type (simple-array u8 (8192)) *dc-key*)
         (type (simple-array u8 (16)) *dlc-tkey*))
(defparameter *dlc-title* 0)          ; the DLC's title ID, 0: none
(defparameter *dlc-file* #xFFFFFFFF)  ; its host file
(defparameter *dlc-count* 0)          ; the contents its TMD lists
(defparameter *dlc-version* 0)        ; its title version
(defparameter *dlc-type* 0)           ; its TMD's title type
(defparameter *dlc-cur* #xFFFFFFFF)   ; the content view 2 holds
(defparameter *dlc-cbc* 0)            ; 1: its contents' CBC layer takes the ticket's title key
(defparameter *dlc-tkey* (make-array 16 :element-type 'u8 :initial-element 0))
;; content K: where it lies in the file, its size, index, type, ID, whether the CIA holds it; its NCCH's partition
;; ID, its counters' kind (1: version 1's), whether its NCCH layer is on (its secondary key at 16 K of *DC-KEY*),
;; its RomFS's place in the NCCH and its level 3's
(defparameter *dc-at* (make-array 512 :element-type 'u64 :initial-element 0))
(defparameter *dc-size* (make-array 512 :element-type 'u64 :initial-element 0))
(defparameter *dc-index* (make-array 512 :element-type 'u32 :initial-element 0))
(defparameter *dc-type* (make-array 512 :element-type 'u32 :initial-element 0))
(defparameter *dc-id* (make-array 512 :element-type 'u32 :initial-element 0))
(defparameter *dc-present* (make-array 512 :element-type 'u32 :initial-element 0))
(defparameter *dc-pid* (make-array 512 :element-type 'u64 :initial-element 0))
(defparameter *dc-ver1* (make-array 512 :element-type 'u32 :initial-element 0))
(defparameter *dc-crypt* (make-array 512 :element-type 'u32 :initial-element 0))
(defparameter *dc-key* (make-array 8192 :element-type 'u8 :initial-element 0))
(defparameter *dc-romfs* (make-array 512 :element-type 'u64 :initial-element 0))
(defparameter *dc-romfs-size* (make-array 512 :element-type 'u64 :initial-element 0))
(defparameter *dc-lv3* (make-array 512 :element-type 'u64 :initial-element 0))
(defparameter *dc-lv3-size* (make-array 512 :element-type 'u64 :initial-element 0))

(defun dlc-reset ()
  (setq *dlc-title* 0 *dlc-file* #xFFFFFFFF *dlc-count* 0 *dlc-cur* #xFFFFFFFF *dlc-cbc* 0)
  (dotimes (i 16) (setf (aref *dlc-tkey* i) 0))
  nil)

(defun dlc-title-of (game)
  "the title ID of GAME's add-on content: its low 28 bits under #x0004008C"
  (declare (type u64 game))
  (logior #x0004008C00000000 (logand game #x0FFFFFFF)))

(defun dlc-view (k)
  "content K's NCCH as view 2, its layers set from what the load kept"
  (declare (type u32 k))
  (unless (= *dlc-cur* k)
    (view-reset 2 *dlc-file* (aref *dc-at* k))
    (setf (aref *v-size* 2) (aref *dc-size* k))
    (when (logbitp 0 (aref *dc-type* k))
      (setf (aref *v-cbc* 2) 1 (aref *v-index* 2) (aref *dc-index* k))
      (dotimes (i 16) (setf (aref *v-tkey* (+ 32 i)) (aref *dlc-tkey* i))))
    (when (= (aref *dc-crypt* k) 1)
      (dotimes (i 16) (setf (aref *v-key* (+ 64 16 i)) (aref *dc-key* (+ (* 16 k) i))))
      ;; the RomFS's counter, as NCCH-COUNTER makes it from the header
      (dotimes (i 16) (setf (aref *v-exefs-ctr* (+ 32 i)) 0))
      (if (= (aref *dc-ver1* k) 1)
          (progn (dotimes (i 8) (setf (aref *v-exefs-ctr* (+ 32 i)) (ldb (byte 8 (* 8 i)) (aref *dc-pid* k))))
                 (dotimes (i 4) (setf (aref *v-exefs-ctr* (+ 32 12 i))
                                      (ldb (byte 8 (- 24 (* 8 i))) (aref *dc-romfs* k)))))
          (progn (dotimes (i 8) (setf (aref *v-exefs-ctr* (+ 32 i)) (ldb (byte 8 (- 56 (* 8 i))) (aref *dc-pid* k))))
                 (setf (aref *v-exefs-ctr* (+ 32 8)) 3)))
      (range-add 2 (aref *dc-romfs* k) (aref *dc-romfs-size* k) (aref *dc-romfs* k) 1))
    (setq *dlc-cur* k))
  nil)

(defun dlc-content-load (k)
  "content K, which the CIA holds: its NCCH read through view 2, its keys and its RomFS's place kept -> FMT-OK or
   an error (said)"
  (declare (type u32 k))
  (setq *dlc-cur* #xFFFFFFFF)
  (let ((r (cia-view *dlc-file* 2 k)))
    (declare (type s32 r))
    (when (= r fmt-ok)
      (when (= (aref *v-cbc* 2) 1)
        (setq *dlc-cbc* 1)
        (dotimes (i 16) (setf (aref *dlc-tkey* i) (aref *v-tkey* (+ 32 i)))))
      (let ((h (view-stage 2 0 #x200)))
        (cond ((or (= h 0) (not (bytes= (+ h #x100) "NCCH")))
               (if (= (aref *v-cbc* 2) 1)
                   (progn (say-on 0 "ctr: the DLC's content " (udec *cc-index*)
                                  " does not decrypt to an NCCH: are the 3DS keys ")
                          (say-keys-file) (say 0 " your console's?")
                          (setq r fmt-e-decrypt))
                   (progn (say 0 "ctr: the DLC's content " (udec *cc-index*) " is no NCCH") (setq r fmt-e-format))))
              ((/= (rd64 (+ h #x118)) *dlc-title*)
               (say 0 "ctr: the DLC's content " (udec *cc-index*) " is of the title " (hex (rd64 (+ h #x118)) 16)
                    ", not its CIA's (" (hex *dlc-title* 16) ")")
               (setq r fmt-e-format))
              ((and (not (logbitp 2 (rd8 (+ h #x18F)))) (/= (setq r (view-ncch 2 h)) fmt-ok)) nil)
              (t
               (setf (aref *dc-pid* k) (rd64 (+ h #x108)) (aref *dc-ver1* k) (if (= (rd16 (+ h #x112)) 1) 1 0)
                     (aref *dc-crypt* k) (if (logbitp 2 (rd8 (+ h #x18F))) 0 1)
                     (aref *dc-romfs* k) (* #x200 (rd32 (+ h #x1B0)))
                     (aref *dc-romfs-size* k) (* #x200 (rd32 (+ h #x1B4))))
               (dotimes (i 16) (setf (aref *dc-key* (+ (* 16 k) i)) (aref *v-key* (+ 64 16 i))))
               (setf (aref *v-lv3-size* 2) 0)
               (romfs-at 2 (aref *dc-romfs* k) (aref *dc-romfs-size* k))
               (setf (aref *dc-lv3* k) (aref *v-lv3* 2) (aref *dc-lv3-size* k) (aref *v-lv3-size* 2))))))
    (setq *dlc-cur* #xFFFFFFFF)
    r))

(defun dlc-load (path len)
  "the DLC at the host path PATH (LEN bytes; --dlc), of the game loaded: its contents laid out -> FMT-OK or an
   error (said)"
  (declare (type u32 path len))
  (let ((fh (host-file-open path len)) (r fmt-e-format))
    (declare (type s32 fh r))
    (if (< fh 0)
        (progn (say 0 "ctr: the DLC " (text path len) " (--dlc) cannot be opened") fmt-e-io)
        (let* ((z (z3-open (wrap 32 fh)))
               (b (if (= z fmt-ok) (bundle-find (wrap 32 fh) (wrap 64 (src-size (wrap 32 fh)))) z))
               (h (if (= b fmt-ok) (file-stage (wrap 32 fh) 0 #x20) 0)) (want (dlc-title-of *title-id*)))
          (declare (type s32 b) (type u32 h) (type u64 want))
          (setq *dlc-file* (wrap 32 fh))
          (cond ((/= b fmt-ok) (setq r b))
                ((or (= h 0) (/= (rd32 h) #x2020))
                 (say 0 "ctr: the DLC " (text path len) " (--dlc) is no CIA"))
                ((/= (setq r (cia-parse (wrap 32 fh))) fmt-ok) nil)
                ((/= (cia-title) want)
                 (say 0 "ctr: " (text path len) " (--dlc) is the title " (hex (cia-title) 16)
                      ", not this game's add-on content (" (hex want 16) ")")
                 (setq r fmt-e-format))
                ((> *cia-count* +dlc-max+)
                 (say 0 "ctr: the DLC " (text path len) " (--dlc) lists " (udec *cia-count*) " contents: the kit takes "
                      (udec +dlc-max+))
                 (setq r fmt-e-unsupported))
                (t
                 (setq *dlc-title* want *dlc-count* *cia-count* *dlc-version* (be16 (+ *cia-tmd* *cia-body* #x9C))
                       *dlc-type* (be32 (+ *cia-tmd* *cia-body* #x54)))
                 (dotimes (k *dlc-count*)
                   (let ((present (cia-content k)))
                     (declare (type u32 present))
                     (setf (aref *dc-at* k) (+ *ld-base* *cc-at*) (aref *dc-size* k) *cc-size* (aref *dc-index* k) *cc-index*
                           (aref *dc-type* k) *cc-type* (aref *dc-id* k) *cc-id* (aref *dc-present* k) present
                           (aref *dc-lv3-size* k) 0 (aref *dc-crypt* k) 0)
                     (when (and (= r fmt-ok) (= present 1)) (setq r (dlc-content-load k)))))
                 (when (= r fmt-ok)
                   (say 1 "ctr: the DLC " (hex *dlc-title* 16) ", " (udec *dlc-count*) " contents"))))
          (when (/= r fmt-ok) (setq *dlc-title* 0))
          r))))

(defun dlc-find (k-index)
  "the content whose place in the TMD is K-INDEX -> K-INDEX when the DLC lists it, else #xFFFFFFFF"
  (declare (type u32 k-index))
  (if (< k-index *dlc-count*) k-index #xFFFFFFFF))

(defun dlc-romfs-size (k) (declare (type u32 k)) (aref *dc-lv3-size* k))

(defun dlc-romfs-read (k off ea n)
  "N bytes of content K's RomFS level 3 from OFF to EA -> how many"
  (declare (type u32 k ea n) (type u64 off))
  (if (>= off (aref *dc-lv3-size* k))
      0
      (progn (dlc-view k)
             (view-read 2 (+ (aref *dc-lv3* k) off) ea (wrap 32 (min n (- (aref *dc-lv3-size* k) off)))))))
