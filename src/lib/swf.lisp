;;;; swf.lisp - SWF file container: header, zlib decompression, RECT, tag index.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A Shockwave Flash (SWF) file [SWF19] in guest memory, little-endian:
;;;;
;;;;   +0  signature: 'FWS' (uncompressed), 'CWS' (zlib), 'ZWS' (LZMA)
;;;;   +3  version (u8)
;;;;   +4  FileLength (u32 LE, total uncompressed size including 8-byte header)
;;;;   +8  SWF body (compressed if CWS): RECT, FrameRate (8.8), FrameCount, Tags
;;;;
;;;; (swf-parse ea size dst dst-room ix ix-room) reads the SIZE bytes at EA,
;;;; inflates CWS into DST (DST-ROOM bytes) if needed, and writes an index at
;;;; IX (IX-ROOM bytes). Returns FMT-OK, FMT-E-UNSUPPORTED for ZWS, or
;;;; FMT-E-FORMAT / FMT-E-SPACE / FMT-E-INFLATE. Leaves *SWF-END* at the first
;;;; free byte after the index.

(in-package :lib)

;;; 8-byte SWF file header [SWF19]
(defmem-struct swf-hdr (:order :le)
  (sig0 :type (unsigned-byte 8))        ; 'F', 'C', or 'Z'
  (sig1 :type (unsigned-byte 8))        ; 'W'
  (sig2 :type (unsigned-byte 8))        ; 'S'
  (ver  :type (unsigned-byte 8))        ; SWF version
  (flen :type (unsigned-byte 32)))      ; FileLength (total uncompressed size)

;;; parsed SWF index record in guest memory
(defmem-struct swf-ix (:order :le)
  (ver       :type (unsigned-byte 8))   ; SWF version
  (comp      :type (unsigned-byte 8))   ; 0 = FWS, 1 = CWS
  (has-bg    :type (unsigned-byte 8))   ; 1 if SetBackgroundColor was seen
  (:pad 1)                              ; explicit alignment to 4 bytes
  (flen      :type (unsigned-byte 32))  ; FileLength from header
  (body      :type (unsigned-byte 32))  ; guest address of uncompressed body (after 8-byte header)
  (blen      :type (unsigned-byte 32))  ; byte length of uncompressed body
  (xmin      :type (unsigned-byte 32))  ; stage rect (twips, signed 32 stored as u32)
  (xmax      :type (unsigned-byte 32))
  (ymin      :type (unsigned-byte 32))
  (ymax      :type (unsigned-byte 32))
  (fps       :type (unsigned-byte 16))  ; 8.8 fixed-point frame rate (u16)
  (frames    :type (unsigned-byte 16))  ; frame_count (u16)
  (attrs     :type (unsigned-byte 32))  ; FileAttributes flags (tag 69; bit 3 = AS3)
  (bg        :type (unsigned-byte 32))  ; SetBackgroundColor 0x00RRGGBB (tag 9)
  (avm1-ea   :type (unsigned-byte 32))  ; first DoAction (tag 12) payload addr, or 0
  (avm1-len  :type (unsigned-byte 32))  ; first DoAction (tag 12) payload len
  (avm1-cnt  :type (unsigned-byte 32))  ; count of DoAction (12) + DoInitAction (59)
  (abc-ea    :type (unsigned-byte 32))  ; first DoABC/DoABCDefine ABC payload addr, or 0
  (abc-len   :type (unsigned-byte 32))  ; first DoABC/DoABCDefine ABC payload len
  (abc-flags :type (unsigned-byte 32))  ; DoABCDefine flags (0 for tag 72)
  (abc-cnt   :type (unsigned-byte 32))  ; count of DoABC (72) + DoABCDefine (82)
  (sym-ea    :type (unsigned-byte 32))  ; SymbolClass (tag 76) payload addr, or 0
  (sym-len   :type (unsigned-byte 32))  ; SymbolClass (tag 76) payload len
  (shows     :type (unsigned-byte 32))  ; ShowFrame (tag 1) count
  (ntags     :type (unsigned-byte 32))  ; total tags scanned
  (tags      :type (unsigned-byte 32))) ; tag records table addr

(defconstant swf-ix-size +swf-ix-size+)

;;; tag record (12 bytes each)
(defmem-struct swf-tag (:order :le :conc-name swf-t-)
  (type :type (unsigned-byte 32))
  (ea   :type (unsigned-byte 32))
  (len  :type (unsigned-byte 32)))

(defconstant swf-tag-size +swf-tag-size+)

;;; SWF tag IDs [SWF19]
(defconstant swf-tag-end 0)
(defconstant swf-tag-show-frame 1)
(defconstant swf-tag-set-bg 9)
(defconstant swf-tag-do-action 12)
(defconstant swf-tag-do-init-action 59)
(defconstant swf-tag-file-attrs 69)
(defconstant swf-tag-do-abc-old 72)
(defconstant swf-tag-symbol-class 76)
(defconstant swf-tag-do-abc 82)

(declaim (type u32 *swf-end*))
(defparameter *swf-end* 0)

(defun swf-tag-at (ix k)
  "guest address of tag record K in index IX"
  (declare (type u32 ix k))
  (+ (swf-ix-tags ix) (* k +swf-tag-size+)))

(defun swf-read-sbits (buf bitpos nbits)
  "read NBITS signed MSB-first bits at BITPOS from byte address BUF -> u32"
  (declare (type u32 buf bitpos nbits))
  (if (zerop nbits)
      0
      (let ((acc 0) (i 0))
        (declare (type u32 acc i))
        (loop (when (>= i nbits) (return))
              (let* ((bp (+ bitpos i))
                     (byte (mem-read 8 (+ buf (ash bp -3))))
                     (bit (logand (ash byte (- (- 7 (logand bp 7)))) 1)))
                (setq acc (logior (ash acc 1) bit) i (+ i 1))))
        (if (and (< nbits 32) (/= (logand acc (ash 1 (- nbits 1))) 0))
            (wrap 32 (- acc (ash 1 nbits)))
            (wrap 32 acc)))))

(defun swf-parse (ea size dst dst-room ix ix-room)
  "parse the SWF of SIZE bytes at EA (decompressing CWS to DST of DST-ROOM) into IX (IX-ROOM): FMT-OK or error"
  (declare (type u32 ea size dst dst-room ix ix-room))
  (block parse
    (when (< size +swf-hdr-size+) (return-from parse fmt-e-format))
    (when (< ix-room +swf-ix-size+) (return-from parse fmt-e-space))
    (let ((b0 (swf-hdr-sig0 ea))
          (b1 (swf-hdr-sig1 ea))
          (b2 (swf-hdr-sig2 ea))
          (ver (swf-hdr-ver ea))
          (flen (swf-hdr-flen ea))
          (comp 0)
          (body 0)
          (blen 0))
      (declare (type u8 b0 b1 b2 ver comp) (type u32 flen body blen))
      (when (or (/= b1 87) (/= b2 83))                  ; 'W' 'S'
        (return-from parse fmt-e-format))
      (case b0
        (70                                             ; 'FWS'
         (setq comp 0 body (+ ea +swf-hdr-size+) blen (- size +swf-hdr-size+))
         (when (and (>= flen +swf-hdr-size+) (< (- flen +swf-hdr-size+) blen))
           (setq blen (- flen +swf-hdr-size+))))
        (67                                             ; 'CWS'
         (setq comp 1)
         (when (< flen +swf-hdr-size+) (return-from parse fmt-e-format))
         (let ((need (- flen +swf-hdr-size+)))
           (declare (type u32 need))
           (when (> need dst-room) (return-from parse fmt-e-space))
           (let ((r (zlib-inflate (+ ea +swf-hdr-size+) (- size +swf-hdr-size+) dst need)))
             (declare (type s64 r))
             (when (< r 0) (return-from parse (wrap 32 r)))
             (setq body dst blen (wrap 32 r)))))
        (90                                             ; 'ZWS' (LZMA)
         (return-from parse fmt-e-unsupported))
        (t (return-from parse fmt-e-format)))
      (when (< blen 5) (return-from parse fmt-e-format))
      ;; RECT (nbits + 4 * nbits) followed by FrameRate (2) + FrameCount (2)
      (let* ((nbits (ash (mem-read 8 body) -3))
             (rect-bytes (ash (+ 5 (* 4 nbits) 7) -3)))
        (declare (type u32 nbits rect-bytes))
        (when (> (+ rect-bytes 4) blen) (return-from parse fmt-e-format))
        (swf-ix-zero ix)
        (write-swf-ix ix
          :ver ver
          :comp comp
          :flen flen
          :body body
          :blen blen
          :xmin (swf-read-sbits body 5 nbits)
          :xmax (swf-read-sbits body (+ 5 nbits) nbits)
          :ymin (swf-read-sbits body (+ 5 (* 2 nbits)) nbits)
          :ymax (swf-read-sbits body (+ 5 (* 3 nbits)) nbits)
          :fps (le16 (+ body rect-bytes))
          :frames (le16 (+ body rect-bytes 2)))
        ;; Pass 1: count and validate tags
        (let ((start (+ rect-bytes 4)) (p 0) (ntags 0))
          (declare (type u32 start p ntags))
          (setq p start)
          (loop (when (> (+ p 2) blen) (return))
                (let* ((cl (le16 (+ body p)))
                       (ttype (ash cl -6))
                       (tlen (logand cl #x3F)))
                  (declare (type u32 cl ttype tlen))
                  (setq p (+ p 2))
                  (when (= tlen #x3F)
                    (when (> (+ p 4) blen) (return-from parse fmt-e-format))
                    (setq tlen (le32 (+ body p)) p (+ p 4)))
                  (when (> (+ p tlen) blen) (return-from parse fmt-e-format))
                  (setq ntags (+ ntags 1) p (+ p tlen))
                  (when (= ttype swf-tag-end) (return))))
          (let* ((top (+ ix +swf-ix-size+))
                 (need (* ntags +swf-tag-size+)))
            (declare (type u32 top need))
            (when (> (+ top need) (+ ix ix-room)) (return-from parse fmt-e-space))
            (write-swf-ix ix :ntags ntags :tags top)
            ;; Pass 2: record tags and metadata
            (setq p start)
            (dotimes (k ntags)
              (let* ((cl (le16 (+ body p)))
                     (ttype (ash cl -6))
                     (tlen (logand cl #x3F))
                     (rec (+ top (* k +swf-tag-size+))))
                (declare (type u32 cl ttype tlen rec))
                (setq p (+ p 2))
                (when (= tlen #x3F)
                  (setq tlen (le32 (+ body p)) p (+ p 4)))
                (let ((pay (+ body p)))
                  (declare (type u32 pay))
                  (write-swf-tag rec :type ttype :ea pay :len tlen)
                  (cond ((= ttype swf-tag-show-frame)
                         (incf (swf-ix-shows ix)))
                        ((and (= ttype swf-tag-set-bg) (>= tlen 3))
                         (write-swf-ix ix
                           :has-bg 1
                           :bg (logior (ash (mem-read 8 pay) 16)
                                       (ash (mem-read 8 (+ pay 1)) 8)
                                       (mem-read 8 (+ pay 2)))))
                        ((and (= ttype swf-tag-file-attrs) (>= tlen 4))
                         (setf (swf-ix-attrs ix) (le32 pay)))
                        ((= ttype swf-tag-do-action)
                         (incf (swf-ix-avm1-cnt ix))
                         (when (zerop (swf-ix-avm1-ea ix))
                           (write-swf-ix ix :avm1-ea pay :avm1-len tlen)))
                        ((= ttype swf-tag-do-init-action)
                         (incf (swf-ix-avm1-cnt ix)))
                        ((= ttype swf-tag-do-abc-old)
                         (incf (swf-ix-abc-cnt ix))
                         (when (zerop (swf-ix-abc-ea ix))
                           (write-swf-ix ix :abc-ea pay :abc-len tlen :abc-flags 0)))
                        ((and (= ttype swf-tag-do-abc) (>= tlen 5))
                         (incf (swf-ix-abc-cnt ix))
                         (let* ((flags (le32 pay))
                                (nlen (cstr-len (+ pay 4) (- tlen 4)))
                                (off (+ 4 nlen 1)))
                           (declare (type u32 flags nlen off))
                           (when (and (<= off tlen) (zerop (swf-ix-abc-ea ix)))
                             (write-swf-ix ix :abc-ea (+ pay off) :abc-len (- tlen off) :abc-flags flags))))
                        ((= ttype swf-tag-symbol-class)
                         (when (zerop (swf-ix-sym-ea ix))
                           (write-swf-ix ix :sym-ea pay :sym-len tlen))))
                  (setq p (+ p tlen)))))
            (setq *swf-end* (+ top need))
            fmt-ok))))))
