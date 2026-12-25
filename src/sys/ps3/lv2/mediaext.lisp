;;;; mediaext.lisp - cellMusicUtility, cellMusicDecodeUtility, cellMusicExportUtility, cellSearchUtility, cellPhoto*.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; System software media browser/playback/export/search utilities without an
;;;; XMB media library: each initializes cleanly, reports playback stopped and
;;;; zero matching items, and validates null out-parameters ([RPCS3]
;;;; Modules/cellMusic.cpp, cellMusicDecode.cpp, cellMusicExport.cpp,
;;;; cellSearch.cpp, cellPhoto*.cpp, [CHONKYPS3], facts only; exact error codes
;;;; marked *(unverified)* where from memory).

(in-package :sys.ps3.lv2)

;; Error codes *(unverified)* where noted; base ranges follow [RPCS3] cellSysutil bases.
(defconstant cell_music_error_not_initialized #x8002C102)
(defconstant cell_music_error_param #x8002C105)
(defconstant cell_music_pb_status_stop 1)

(defconstant cell_music_decode_error_not_initialized #x8002C102)
(defconstant cell_music_decode_error_param #x8002C105)
(defconstant cell_music_decode_status_stop 0)

(defconstant cell_search_error_param #x8002C801)
(defconstant cell_search_error_not_initialized #x8002C802)
(defconstant cell_search_error_not_found #x8002C80B)

(defconstant cell_photo_error_param #x8002C701)

(declaim (type (unsigned-byte 8) *music-init* *music-init2* *music-dec-init* *search-init* *mediaext-said*)
         (type (unsigned-byte 32) *music-vol* *music-vol2*))
(defparameter *music-init* 0)
(defparameter *music-init2* 0)
(defparameter *music-dec-init* 0)
(defparameter *search-init* 0)
(defparameter *mediaext-said* 0)       ; one-time notices per utility family
(defparameter *music-vol* #x3F800000)   ; 1.0f
(defparameter *music-vol2* #x3F800000)

(defun mediaext-reset ()
  (setq *music-init* 0 *music-init2* 0 *music-dec-init* 0 *search-init* 0 *mediaext-said* 0
        *music-vol* #x3F800000 *music-vol2* #x3F800000)
  nil)

(defun mediaext-say-music ()
  (unless (logbitp 0 *mediaext-said*)
    (setq *mediaext-said* (logior *mediaext-said* 1))
    (lib:say 0 "lv2: cellMusicUtility: XMB music playback is not modelled; callbacks are not invoked")))

(defun mediaext-say-music-decode ()
  (unless (logbitp 1 *mediaext-said*)
    (setq *mediaext-said* (logior *mediaext-said* 2))
    (lib:say 0 "lv2: cellMusicDecodeUtility: XMB music decode is not modelled; callbacks are not invoked")))

(defun mediaext-say-music-export ()
  (unless (logbitp 2 *mediaext-said*)
    (setq *mediaext-said* (logior *mediaext-said* 4))
    (lib:say 0 "lv2: cellMusicExportUtility: XMB music export is not modelled; callbacks are not invoked")))

(defun mediaext-say-search ()
  (unless (logbitp 3 *mediaext-said*)
    (setq *mediaext-said* (logior *mediaext-said* 8))
    (lib:say 0 "lv2: cellSearchUtility: XMB media search is not modelled; callbacks are not invoked")))

(defun mediaext-say-photo ()
  (unless (logbitp 4 *mediaext-said*)
    (setq *mediaext-said* (logior *mediaext-said* 16))
    (lib:say 0 "lv2: cellPhotoUtility: XMB photo utility is not modelled; callbacks are not invoked")))

;;; ---- cellMusicUtility (22 exports) ------------------------------------------------

(defhle "cellMusicUtility" "cellMusicInitialize" ((mode s32) (container u32) (spu-prio s32) (func u32) (arg u32))
  (declare (ignorable mode container spu-prio func arg))
  (mediaext-say-music)
  (setq *music-init* 1)
  cell_ok)

(defhle "cellMusicUtility" "cellMusicInitializeSystemWorkload"
    ((mode s32) (container u32) (func u32) (arg u32) (spurs u32) (prio u32) (param u32))
  (declare (ignorable mode container func arg spurs prio param))
  (mediaext-say-music)
  (setq *music-init* 1)
  cell_ok)

(defhle "cellMusicUtility" "cellMusicFinalize" ()
  (setq *music-init* 0)
  cell_ok)

(defhle "cellMusicUtility" "cellMusicInitialize2" ((mode s32) (spu-prio s32) (func u32) (arg u32))
  (declare (ignorable mode spu-prio func arg))
  (mediaext-say-music)
  (setq *music-init2* 1)
  cell_ok)

(defhle "cellMusicUtility" "cellMusicInitialize2SystemWorkload"
    ((mode s32) (func u32) (arg u32) (spurs u32) (prio u32) (param u32))
  (declare (ignorable mode func arg spurs prio param))
  (mediaext-say-music)
  (setq *music-init2* 1)
  cell_ok)

(defhle "cellMusicUtility" "cellMusicFinalize2" ()
  (setq *music-init2* 0)
  cell_ok)

(defhle "cellMusicUtility" "cellMusicGetPlaybackStatus" ((status u32))
  (cond ((= *music-init* 0) cell_music_error_not_initialized)
        ((= status 0) cell_music_error_param)
        (t (mem-write 32 status cell_music_pb_status_stop) cell_ok)))

(defhle "cellMusicUtility" "cellMusicGetPlaybackStatus2" ((status u32))
  (cond ((= *music-init2* 0) cell_music_error_not_initialized)
        ((= status 0) cell_music_error_param)
        (t (mem-write 32 status cell_music_pb_status_stop) cell_ok)))

(defhle "cellMusicUtility" "cellMusicGetVolume" ((level u32))
  (cond ((= *music-init* 0) cell_music_error_not_initialized)
        ((= level 0) cell_music_error_param)
        (t (mem-write 32 level *music-vol*) cell_ok)))

(defhle "cellMusicUtility" "cellMusicGetVolume2" ((level u32))
  (cond ((= *music-init2* 0) cell_music_error_not_initialized)
        ((= level 0) cell_music_error_param)
        (t (mem-write 32 level *music-vol2*) cell_ok)))

(defhle "cellMusicUtility" "cellMusicSetVolume" ((level f32))
  (if (= *music-init* 0)
      cell_music_error_not_initialized
      (progn (setq *music-vol* (f32-bits level)) cell_ok)))

(defhle "cellMusicUtility" "cellMusicSetVolume2" ((level f32))
  (if (= *music-init2* 0)
      cell_music_error_not_initialized
      (progn (setq *music-vol2* (f32-bits level)) cell_ok)))

(defhle "cellMusicUtility" "cellMusicSetPlaybackCommand" ((cmd s32) (param u32))
  (declare (ignorable cmd param))
  (if (= *music-init* 0) cell_music_error_not_initialized cell_ok))

(defhle "cellMusicUtility" "cellMusicSetPlaybackCommand2" ((cmd s32) (param u32))
  (declare (ignorable cmd param))
  (if (= *music-init2* 0) cell_music_error_not_initialized cell_ok))

(defhle "cellMusicUtility" "cellMusicGetSelectionContext" ((ctx u32))
  (cond ((= *music-init* 0) cell_music_error_not_initialized)
        ((= ctx 0) cell_music_error_param)
        (t (guest-fill ctx 2048 0) cell_ok)))

(defhle "cellMusicUtility" "cellMusicGetSelectionContext2" ((ctx u32))
  (cond ((= *music-init2* 0) cell_music_error_not_initialized)
        ((= ctx 0) cell_music_error_param)
        (t (guest-fill ctx 2048 0) cell_ok)))

(defhle "cellMusicUtility" "cellMusicSetSelectionContext" ((ctx u32))
  (cond ((= *music-init* 0) cell_music_error_not_initialized)
        ((= ctx 0) cell_music_error_param)
        (t cell_ok)))

(defhle "cellMusicUtility" "cellMusicSetSelectionContext2" ((ctx u32))
  (cond ((= *music-init2* 0) cell_music_error_not_initialized)
        ((= ctx 0) cell_music_error_param)
        (t cell_ok)))

(defhle "cellMusicUtility" "cellMusicSelectContents" ((container u32))
  (declare (ignorable container))
  (if (= *music-init* 0) cell_music_error_not_initialized cell_ok))

(defhle "cellMusicUtility" "cellMusicSelectContents2" ()
  (if (= *music-init2* 0) cell_music_error_not_initialized cell_ok))

(defhle "cellMusicUtility" "cellMusicGetContentsId" ((cid u32))
  (cond ((= *music-init* 0) cell_music_error_not_initialized)
        ((= cid 0) cell_music_error_param)
        (t (guest-fill cid 16 0) cell_ok)))

(defhle "cellMusicUtility" "cellMusicGetContentsId2" ((cid u32))
  (cond ((= *music-init2* 0) cell_music_error_not_initialized)
        ((= cid 0) cell_music_error_param)
        (t (guest-fill cid 16 0) cell_ok)))

;;; ---- cellMusicDecodeUtility (20 exports) & cellMusicExportUtility (5 exports) -----

(defhle "cellMusicDecodeUtility" "cellMusicDecodeInitialize" ((mode s32) (container u32) (spu-prio s32) (func u32) (arg u32))
  (declare (ignorable mode container spu-prio func arg))
  (mediaext-say-music-decode)
  (setq *music-dec-init* 1)
  cell_ok)
(defhle "cellMusicDecodeUtility" "cellMusicDecodeInitialize2" ((mode s32) (container u32) (spu-prio s32) (func u32) (arg u32) (speed s32) (buf-size s32))
  (declare (ignorable mode container spu-prio func arg speed buf-size))
  (mediaext-say-music-decode)
  (setq *music-dec-init* 1)
  cell_ok)
(defhle "cellMusicDecodeUtility" "cellMusicDecodeInitializeSystemWorkload"
    ((mode s32) (container u32) (func u32) (arg u32) (spurs u32) (prio u32) (param u32))
  (declare (ignorable mode container func arg spurs prio param))
  (mediaext-say-music-decode)
  (setq *music-dec-init* 1)
  cell_ok)
(defhle "cellMusicDecodeUtility" "cellMusicDecodeInitialize2SystemWorkload"
    ((mode s32) (container u32) (func u32) (arg u32) (spurs u32) (prio u32) (param u32) (speed s32) (buf-size s32))
  (declare (ignorable mode container func arg spurs prio param speed buf-size))
  (mediaext-say-music-decode)
  (setq *music-dec-init* 1)
  cell_ok)
(defhle "cellMusicDecodeUtility" "cellMusicDecodeFinalize" () (setq *music-dec-init* 0) cell_ok)
(defhle "cellMusicDecodeUtility" "cellMusicDecodeFinalize2" () (setq *music-dec-init* 0) cell_ok)
(defhle "cellMusicDecodeUtility" "cellMusicDecodeGetDecodeStatus" ((status u32))
  (cond ((= *music-dec-init* 0) cell_music_decode_error_not_initialized)
        ((= status 0) cell_music_decode_error_param)
        (t (mem-write 32 status cell_music_decode_status_stop) cell_ok)))
(defhle "cellMusicDecodeUtility" "cellMusicDecodeGetDecodeStatus2" ((status u32))
  (cond ((= *music-dec-init* 0) cell_music_decode_error_not_initialized)
        ((= status 0) cell_music_decode_error_param)
        (t (mem-write 32 status cell_music_decode_status_stop) cell_ok)))
(defhle "cellMusicDecodeUtility" "cellMusicDecodeRead"
    ((buf u32) (start-time u32) (req-size u64) (read-size u32) (position u32))
  (declare (ignorable start-time req-size))
  (cond ((= *music-dec-init* 0) cell_music_decode_error_not_initialized)
        ((or (= buf 0) (= read-size 0)) cell_music_decode_error_param)
        (t (mem-write 64 read-size 0)
           (when (/= position 0) (mem-write 32 position 0))
           cell_ok)))
(defhle "cellMusicDecodeUtility" "cellMusicDecodeRead2"
    ((buf u32) (start-time u32) (req-size u64) (read-size u32) (position u32))
  (declare (ignorable start-time req-size))
  (cond ((= *music-dec-init* 0) cell_music_decode_error_not_initialized)
        ((or (= buf 0) (= read-size 0)) cell_music_decode_error_param)
        (t (mem-write 64 read-size 0)
           (when (/= position 0) (mem-write 32 position 0))
           cell_ok)))
(defhle "cellMusicDecodeUtility" "cellMusicDecodeSelectContents" ()
  (if (= *music-dec-init* 0) cell_music_decode_error_not_initialized cell_ok))
(defhle "cellMusicDecodeUtility" "cellMusicDecodeSelectContents2" ()
  (if (= *music-dec-init* 0) cell_music_decode_error_not_initialized cell_ok))
(defhle "cellMusicDecodeUtility" "cellMusicDecodeSetDecodeCommand" ((cmd s32))
  (declare (ignorable cmd))
  (if (= *music-dec-init* 0) cell_music_decode_error_not_initialized cell_ok))
(defhle "cellMusicDecodeUtility" "cellMusicDecodeSetDecodeCommand2" ((cmd s32))
  (declare (ignorable cmd))
  (if (= *music-dec-init* 0) cell_music_decode_error_not_initialized cell_ok))
(defhle "cellMusicDecodeUtility" "cellMusicDecodeGetSelectionContext" ((ctx u32))
  (cond ((= *music-dec-init* 0) cell_music_decode_error_not_initialized)
        ((= ctx 0) cell_music_decode_error_param)
        (t (guest-fill ctx 2048 0) cell_ok)))
(defhle "cellMusicDecodeUtility" "cellMusicDecodeGetSelectionContext2" ((ctx u32))
  (cond ((= *music-dec-init* 0) cell_music_decode_error_not_initialized)
        ((= ctx 0) cell_music_decode_error_param)
        (t (guest-fill ctx 2048 0) cell_ok)))
(defhle "cellMusicDecodeUtility" "cellMusicDecodeSetSelectionContext" ((ctx u32))
  (cond ((= *music-dec-init* 0) cell_music_decode_error_not_initialized)
        ((= ctx 0) cell_music_decode_error_param)
        (t cell_ok)))
(defhle "cellMusicDecodeUtility" "cellMusicDecodeSetSelectionContext2" ((ctx u32))
  (cond ((= *music-dec-init* 0) cell_music_decode_error_not_initialized)
        ((= ctx 0) cell_music_decode_error_param)
        (t cell_ok)))
(defhle "cellMusicDecodeUtility" "cellMusicDecodeGetContentsId" ((cid u32))
  (cond ((= *music-dec-init* 0) cell_music_decode_error_not_initialized)
        ((= cid 0) cell_music_decode_error_param)
        (t (guest-fill cid 16 0) cell_ok)))
(defhle "cellMusicDecodeUtility" "cellMusicDecodeGetContentsId2" ((cid u32))
  (cond ((= *music-dec-init* 0) cell_music_decode_error_not_initialized)
        ((= cid 0) cell_music_decode_error_param)
        (t (guest-fill cid 16 0) cell_ok)))

(defhle "cellMusicExportUtility" "cellMusicExportInitialize" ((ver u32) (container u32) (func u32) (arg u32))
  (declare (ignorable ver container func arg))
  (mediaext-say-music-export)
  cell_ok)
(defhle "cellMusicExportUtility" "cellMusicExportInitialize2" ((ver u32) (func u32) (arg u32))
  (declare (ignorable ver func arg))
  (mediaext-say-music-export)
  cell_ok)
(defhle "cellMusicExportUtility" "cellMusicExportFinalize" ((func u32) (arg u32))
  (declare (ignorable func arg))
  (mediaext-say-music-export)
  cell_ok)
(defhle "cellMusicExportUtility" "cellMusicExportFromFile" ((src u32) (param u32) (func u32) (arg u32))
  (declare (ignorable param func arg))
  (mediaext-say-music-export)
  (if (= src 0) cell_music_error_param cell_ok))
(defhle "cellMusicExportUtility" "cellMusicExportProgress" ((func u32) (arg u32))
  (declare (ignorable func arg))
  (mediaext-say-music-export)
  cell_ok)

;;; ---- cellSearchUtility (21 exports) -----------------------------------------------

(defhle "cellSearchUtility" "cellSearchInitialize" ((mode s32) (container u32) (func u32) (arg u32))
  (declare (ignorable mode container func arg))
  (mediaext-say-search)
  (setq *search-init* 1)
  cell_ok)

(defhle "cellSearchUtility" "cellSearchFinalize" ()
  (setq *search-init* 0)
  cell_ok)

(defhle "cellSearchUtility" "cellSearchStartListSearch" ((type s32) (order s32) (out-id u32))
  (declare (ignorable type order))
  (cond ((= *search-init* 0) cell_search_error_not_initialized)
        ((= out-id 0) cell_search_error_param)
        (t (mem-write 32 out-id 1) cell_ok)))

(defhle "cellSearchUtility" "cellSearchStartContentSearchInList" ((list-id u32) (order s32) (out-id u32))
  (declare (ignorable list-id order))
  (cond ((= *search-init* 0) cell_search_error_not_initialized)
        ((= out-id 0) cell_search_error_param)
        (t (mem-write 32 out-id 1) cell_ok)))

(defhle "cellSearchUtility" "cellSearchStartContentSearch" ((type s32) (order s32) (out-id u32))
  (declare (ignorable type order))
  (cond ((= *search-init* 0) cell_search_error_not_initialized)
        ((= out-id 0) cell_search_error_param)
        (t (mem-write 32 out-id 1) cell_ok)))

(defhle "cellSearchUtility" "cellSearchStartSceneSearchInVideo" ((cid u32) (filter u32) (order s32) (out-id u32))
  (declare (ignorable cid filter order))
  (cond ((= *search-init* 0) cell_search_error_not_initialized)
        ((= out-id 0) cell_search_error_param)
        (t (mem-write 32 out-id 1) cell_ok)))

(defhle "cellSearchUtility" "cellSearchStartSceneSearch" ((filter u32) (order s32) (out-id u32))
  (declare (ignorable filter order))
  (cond ((= *search-init* 0) cell_search_error_not_initialized)
        ((= out-id 0) cell_search_error_param)
        (t (mem-write 32 out-id 1) cell_ok)))

(defhle "cellSearchUtility" "cellSearchCancel" ((search-id u32))
  (declare (ignorable search-id))
  (if (= *search-init* 0) cell_search_error_not_initialized cell_ok))

(defhle "cellSearchUtility" "cellSearchEnd" ((search-id u32))
  (declare (ignorable search-id))
  (if (= *search-init* 0) cell_search_error_not_initialized cell_ok))

(defhle "cellSearchUtility" "cellSearchGetContentInfoByOffset"
    ((search-id u32) (offset s32) (info-buf u32) (out-type u32) (out-cid u32))
  (declare (ignorable search-id offset info-buf out-type out-cid))
  (if (= *search-init* 0) cell_search_error_not_initialized cell_search_error_not_found))

(defhle "cellSearchUtility" "cellSearchGetContentInfoByContentId" ((cid u32) (info-buf u32) (out-type u32))
  (declare (ignorable cid info-buf out-type))
  (if (= *search-init* 0) cell_search_error_not_initialized cell_search_error_not_found))

(defhle "cellSearchUtility" "cellSearchGetOffsetByContentId" ((search-id u32) (cid u32) (out-offset u32))
  (declare (ignorable search-id cid out-offset))
  (if (= *search-init* 0) cell_search_error_not_initialized cell_search_error_not_found))

(defhle "cellSearchUtility" "cellSearchGetContentIdByOffset"
    ((search-id u32) (offset s32) (out-type u32) (out-cid u32) (out-thumb u32))
  (declare (ignorable search-id offset out-type out-cid out-thumb))
  (if (= *search-init* 0) cell_search_error_not_initialized cell_search_error_not_found))

(defhle "cellSearchUtility" "cellSearchGetContentInfoGameComment" ((cid u32) (comment u32))
  (declare (ignorable cid comment))
  (if (= *search-init* 0) cell_search_error_not_initialized cell_search_error_not_found))

(defhle "cellSearchUtility" "cellSearchGetMusicSelectionContext" ((search-id u32) (cid u32) (repeat s32) (option s32) (out-ctx u32))
  (declare (ignorable search-id cid repeat option out-ctx))
  (if (= *search-init* 0) cell_search_error_not_initialized cell_search_error_not_found))

(defhle "cellSearchUtility" "cellSearchGetMusicSelectionContextOfSingleTrack" ((cid u32) (out-ctx u32))
  (declare (ignorable cid out-ctx))
  (if (= *search-init* 0) cell_search_error_not_initialized cell_search_error_not_found))

(defhle "cellSearchUtility" "cellSearchGetContentInfoPath" ((cid u32) (out-path u32))
  (declare (ignorable cid out-path))
  (if (= *search-init* 0) cell_search_error_not_initialized cell_search_error_not_found))

(defhle "cellSearchUtility" "cellSearchGetContentInfoPathMovieThumb" ((cid u32) (out-path u32))
  (declare (ignorable cid out-path))
  (if (= *search-init* 0) cell_search_error_not_initialized cell_search_error_not_found))

(defhle "cellSearchUtility" "cellSearchPrepareFile" ((path u32))
  (declare (ignorable path))
  (if (= *search-init* 0) cell_search_error_not_initialized cell_search_error_not_found))

(defhle "cellSearchUtility" "cellSearchGetContentInfoDeveloperData" ((cid u32) (out-data u32))
  (declare (ignorable cid out-data))
  (if (= *search-init* 0) cell_search_error_not_initialized cell_search_error_not_found))

(defhle "cellSearchUtility" "cellSearchGetContentInfoSharable" ((cid u32) (out-sharable u32))
  (declare (ignorable cid out-sharable))
  (if (= *search-init* 0) cell_search_error_not_initialized cell_search_error_not_found))

;;; ---- cellPhotoUtility (9), cellPhotoImportUtil (2), cellPhotoDecodeUtil (4) -------

(defhle "cellPhotoUtility" "cellPhotoInitialize" ((ver u32) (container u32) (func u32) (arg u32))
  (declare (ignorable ver container func arg)) (mediaext-say-photo) cell_ok)
(defhle "cellPhotoUtility" "cellPhotoFinalize" ((func u32) (arg u32))
  (declare (ignorable func arg)) (mediaext-say-photo) cell_ok)
(defhle "cellPhotoUtility" "cellPhotoRegistFromFile" ((dir u32) (file u32) (param u32) (func u32) (arg u32))
  (declare (ignorable param func arg))
  (mediaext-say-photo)
  (if (or (= dir 0) (= file 0)) cell_photo_error_param cell_ok))
(defhle "cellPhotoUtility" "cellPhotoExportInitialize" ((ver u32) (container u32) (func u32) (arg u32))
  (declare (ignorable ver container func arg)) (mediaext-say-photo) cell_ok)
(defhle "cellPhotoUtility" "cellPhotoExportInitialize2" ((ver u32) (func u32) (arg u32))
  (declare (ignorable ver func arg)) (mediaext-say-photo) cell_ok)
(defhle "cellPhotoUtility" "cellPhotoExportFinalize" ((func u32) (arg u32))
  (declare (ignorable func arg)) (mediaext-say-photo) cell_ok)
(defhle "cellPhotoUtility" "cellPhotoExportFromFile" ((src u32) (param u32) (func u32) (arg u32))
  (declare (ignorable param func arg))
  (mediaext-say-photo)
  (if (= src 0) cell_photo_error_param cell_ok))
(defhle "cellPhotoUtility" "cellPhotoExportFromFileWithCopy" ((src u32) (param u32) (func u32) (arg u32))
  (declare (ignorable param func arg))
  (mediaext-say-photo)
  (if (= src 0) cell_photo_error_param cell_ok))
(defhle "cellPhotoUtility" "cellPhotoExportProgress" ((func u32) (arg u32))
  (declare (ignorable func arg)) (mediaext-say-photo) cell_ok)

(defhle "cellPhotoImportUtil" "cellPhotoImport" ((ver u32) (dst u32) (set-param u32) (container u32) (func u32) (arg u32))
  (declare (ignorable ver dst set-param container func arg)) (mediaext-say-photo) cell_ok)
(defhle "cellPhotoImportUtil" "cellPhotoImport2" ((ver u32) (dst u32) (set-param u32) (func u32) (arg u32))
  (declare (ignorable ver dst set-param func arg)) (mediaext-say-photo) cell_ok)

(defhle "cellPhotoDecodeUtil" "cellPhotoDecodeInitialize" ((ver u32) (container u32) (func u32) (arg u32))
  (declare (ignorable ver container func arg)) (mediaext-say-photo) cell_ok)
(defhle "cellPhotoDecodeUtil" "cellPhotoDecodeInitialize2" ((ver u32) (func u32) (arg u32))
  (declare (ignorable ver func arg)) (mediaext-say-photo) cell_ok)
(defhle "cellPhotoDecodeUtil" "cellPhotoDecodeFinalize" ((func u32) (arg u32))
  (declare (ignorable func arg)) (mediaext-say-photo) cell_ok)
(defhle "cellPhotoDecodeUtil" "cellPhotoDecodeFromFile" ((src u32) (dst u32) (param u32) (func u32) (arg u32))
  (declare (ignorable param func arg))
  (mediaext-say-photo)
  (if (or (= src 0) (= dst 0)) cell_photo_error_param cell_ok))
