;;;; mii.lisp - mii:e and mii:u: a fixed database of eleven Miis and the console's six default Miis.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/misc.c (mii) and
;;;; src/common/utilities/mii_db.c ([SCARLETNX]), which are ported from Eden
;;;; (src/core/hle/service/mii/mii.cpp, mii_manager.cpp, mii_result.h,
;;;; types/char_info.h, types/raw_data.cpp: the six default Miis):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2023 yuzu Emulator Project (GPL-2.0-or-later)
;;;;
;;;; The interfaces are misc.swipc's (a copy of ScarletNX's, here;
;;;; src/sys/horizon/ipc/gen/ifaces.lisp). The Miis and their CharInfo are
;;;; lib's (src/lib/mii.lisp: the 3DS gives the same Miis in its form).
;;;;
;;;;   * GetDatabaseService: a database for each key code.
;;;;   * Source Database (flag 1): ScarletNX's eleven Miis, pre-baked and never
;;;;     changed, so IsUpdated and IsFullDatabase answer 0 (their stubs). The
;;;;     user's Mii comes first: ScarletNX's users.ini names it, and the kit's
;;;;     one user has the first (Baguette), so the order is the table's.
;;;;   * Source Default (flag 2): the six default Miis after them, each with a
;;;;     new create id (a version 4 UUID, its first byte never 0, from the
;;;;     services' sequence, rand.lisp) and the name "no name".
;;;;   * GetCount: the Miis of the sources asked. Get and Get1: each, in that
;;;;     order, as a CharInfo (0x58 bytes), Get's after it its source (0
;;;;     Database, 1 Default); a buffer with no room for the next one is
;;;;     BufferTooSmall, after the ones that fit.
;;;;   * BuildDefault: a default Mii by its index; past the sixth, Invalid.
;;;;   * UpdateLatest and GetIndex: a database Mii found by its create id
;;;;     (NotFound otherwise, or for another type); UpdateLatest answers
;;;;     NotUpdated when the program's copy is the database's.
;;;;
;;;; Not ported: BuildRandom (Eden's random tables, mii_random.inc), Get2
;;;; and Get3 (StoreData with its CRC-16s): answered with success and zeros,
;;;; counted and said once (*IPC-TODO*).
;;;;
;;;; Results: Switchbrew "Error codes", module 126.

(in-package :sys.horizon.service)

(defconstant rc-mii-invalid #x27E)                 ; 126-1 Invalid
(defconstant rc-mii-buffer-too-small #x47E)        ; 126-2 BufferTooSmall
(defconstant rc-mii-not-updated #x67E)             ; 126-3 NotUpdated
(defconstant rc-mii-not-found #x87E)               ; 126-4 NotFound

(defconstant mii-source-database 1)
(defconstant mii-source-default 2)
(defconstant mii-element 92)                       ; CharInfoElement: the CharInfo and its source

;; the database, CharInfo and MII-BUILD are lib's (src/lib/mii.lisp), which the 3DS shares

(defun mii-default (index)
  "*MII-CI*: default Mii INDEX (below 6) with a new create id"
  (declare (type (unsigned-byte 32) index))
  (let ((a (rand64)) (b (rand64)))
    (declare (type (unsigned-byte 64) a b))
    (dotimes (i 8)
      (setf (aref *mii-id* i) (ldb (byte 8 (* 8 i)) a) (aref *mii-id* (+ i 8)) (ldb (byte 8 (* 8 i)) b))))
  (when (= (aref *mii-id* 0) 0) (setf (aref *mii-id* 0) 1))
  (setf (aref *mii-id* 6) (logior #x40 (logand (aref *mii-id* 6) #x0F))
        (aref *mii-id* 8) (logior #x80 (logand (aref *mii-id* 8) #x3F)))
  (mii-build 0 (* index mii-fields) 0 0 0))

(defun mii-database (listed)
  "*MII-CI*: the database Mii at the place LISTED (the user's Mii, the first, is first)"
  (declare (type (unsigned-byte 32) listed))
  (dotimes (i 16) (setf (aref *mii-id* i) (aref *mii-db-ids* (+ (* listed 16) i))))
  (mii-build 1 (* listed mii-fields) (* listed 11) 1 (if (< listed mii-db-own) 1 0)))

(defun mii-find (a)
  "the place of the database Mii whose create id is the CharInfo's at A, or MII-DB-COUNT"
  (declare (type (unsigned-byte 64) a))
  (dotimes (d mii-db-count mii-db-count)
    (let ((same t))
      (dotimes (i 16) (when (/= (wr8 (+ a i)) (aref *mii-db-ids* (+ (* d 16) i))) (setq same nil)))
      (when same (return d)))))

(defun mii-give (flag a size element)
  "Get (ELEMENT 1) or Get1 of the sources FLAG into SIZE bytes at A -> (count << 32) | result"
  (declare (type (signed-byte 32) flag) (type (unsigned-byte 64) a size) (type (unsigned-byte 32) element))
  (let ((n 0) (r rc-ok) (stride (if (= element 1) mii-element mii-charinfo)))
    (declare (type (unsigned-byte 32) n r stride))
    (dotimes (i (+ mii-db-count mii-defaults))
      (let ((default (if (>= i mii-db-count) 1 0)))
        (declare (type (unsigned-byte 32) default))
        (when (and (= r rc-ok) (/= (logand flag (if (= default 1) mii-source-default mii-source-database)) 0))
          (if (< size (* (+ n 1) stride))
              (setq r rc-mii-buffer-too-small)
              (let ((at (+ a (* n stride))))
                (declare (type (unsigned-byte 64) at))
                (if (= default 1) (mii-default (- i mii-db-count)) (mii-database i))
                (dotimes (k mii-charinfo) (ww8 (+ at k) (aref *mii-ci* k)))
                (when (= element 1) (ww32 (+ at mii-charinfo) default))
                (setq n (+ n 1)))))))
    (logior (ash n 32) r)))

(defun mii-out (off)
  "*MII-CI* into the reply's raw data at OFF"
  (declare (type (unsigned-byte 32) off))
  (dotimes (k mii-charinfo) (out-put (+ off k) 1 (aref *mii-ci* k)))
  nil)

(defservice miistatic "nn::mii::detail::IStaticService"
  (get-database-service
   (let ((o (obj-new (iface-of "nn::mii::detail::IDatabaseService") (aref *obj-name* self))))
     (declare (type (unsigned-byte 32) o))
     (if (= o obj-max) rc-out-of-handles (progn (setq database (+ o 1)) rc-ok)))))

(defservice miidb "nn::mii::detail::IDatabaseService"
  (get-count
   (setq count (+ (if (/= (logand source-flag mii-source-database) 0) mii-db-count 0)
                  (if (/= (logand source-flag mii-source-default) 0) mii-defaults 0)))
   rc-ok)
  (get
   (let ((v (mii-give source-flag elements elements-size 1)))
     (declare (type (unsigned-byte 64) v))
     (setq count (ldb (byte 32 32) v))
     (ldb (byte 32 0) v)))
  (get1
   (let ((v (mii-give source-flag infos infos-size 0)))
     (declare (type (unsigned-byte 64) v))
     (setq count (ldb (byte 32 32) v))
     (ldb (byte 32 0) v)))
  (build-default
   (if (>= index mii-defaults)
       rc-mii-invalid
       (progn (mii-default index) (mii-out info) rc-ok)))
  (update-latest
   (let ((d (mii-find info)))
     (declare (type (unsigned-byte 32) d))
     (if (or (= (logand source-flag mii-source-database) 0) (= d mii-db-count))
         rc-mii-not-found
         (progn
           (mii-database d)
           (cond ((/= (aref *mii-ci* mii-type) (wr8 (+ info mii-type))) rc-mii-not-found)
                 ((let ((same t))
                    (dotimes (k mii-charinfo) (when (/= (aref *mii-ci* k) (wr8 (+ info k))) (setq same nil)))
                    same)
                  rc-mii-not-updated)
                 (t (mii-out latest) rc-ok))))))
  (get-index
   (let ((d (mii-find info)))
     (declare (type (unsigned-byte 32) d))
     (if (= d mii-db-count)
         (progn (setq index -1) rc-mii-not-found)
         (progn (setq index d) rc-ok)))))
