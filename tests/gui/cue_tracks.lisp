;;;; cue_tracks.lisp - verify scan-games hides track files listed in sibling .cue sheets.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :gui.xmb)

(defparameter *cue-ui* (make-xmb))

(defun cue-write-file (path-ea plen data-ea dlen)
  (declare (type u32 path-ea plen data-ea dlen))
  (let ((h (host-file-create path-ea plen)))
    (declare (type s32 h))
    (when (>= h 0)
      (when (> dlen 0) (host-file-write (wrap 32 h) 0 data-ea dlen))
      (host-file-close (wrap 32 h))))
  nil)

(defmacro cue-touch (path)
  `(let ((p #x2000))
     (declare (type u32 p))
     (cue-write-file p (put-literal p ,path) #x2400 0)))

(defmacro cue-put (path text)
  `(let ((p #x2000) (d #x2400))
     (declare (type u32 p d))
     (cue-write-file p (put-literal p ,path) d (put-literal d ,text))))

(defmacro cue-mkdir (path)
  `(let ((p #x2000))
     (declare (type u32 p))
     (host-file-mkdir p (put-literal p ,path))))

(define-entry main "main" ()
  (let ((ui *cue-ui*))
    (declare (type xmb ui))
    (cue-mkdir "cue-fix")
    (cue-mkdir "cue-fix/g")
    ;; Multi-track .cue with arbitrary track names (t1..t8), unquoted .img, mixed case, subdir prefix, BOM + CRLF
    (cue-touch "cue-fix/g/t1.bin")
    (cue-touch "cue-fix/g/t2.bin")
    (cue-touch "cue-fix/g/t3.bin")
    (cue-touch "cue-fix/g/t8.bin")
    (cue-touch "cue-fix/g/track09.img")
    (cue-touch "cue-fix/g/mixed_case.bin")
    (cue-touch "cue-fix/g/sub_track.bin")
    (cue-touch "cue-fix/g/bom_track.bin")
    ;; Unreferenced sibling binary stays visible
    (cue-touch "cue-fix/g/standalone.bin")
    ;; Empty .cue fallback still hides matching stem and " (Track 1)"
    (cue-touch "cue-fix/g/empty.cue")
    (cue-touch "cue-fix/g/empty.bin")
    (cue-touch "cue-fix/g/empty (Track 1).bin")
    ;; Main .cue sheet referencing t1..t8, unquoted img, mixed case, and backslash path
    (cue-put "cue-fix/g/disc_one.cue"
             "FILE \"t1.bin\" BINARY
  TRACK 01 MODE2/2352
    INDEX 01 00:00:00
FILE \"t2.bin\" BINARY
  TRACK 02 AUDIO
FILE \"t3.bin\" BINARY
FILE \"t8.bin\" BINARY
FILE track09.img BINARY
  file \"MIXED_CASE.BIN\" binary
FILE \".\\tracks\\sub_track.bin\" BINARY
")
    ;; Second .cue with UTF-8 BOM and CRLF
    (let ((p #x2000) (d #x2400) (plen 0) (dlen 0))
      (declare (type u32 p d plen dlen))
      (setq plen (put-literal p "cue-fix/g/bom_disc.cue"))
      (mem-write 8 d #xEF)
      (mem-write 8 (+ d 1) #xBB)
      (mem-write 8 (+ d 2) #xBF)
      (setq dlen (+ 3 (put-literal (+ d 3) "FILE \"bom_track.bin\" BINARY")))
      (mem-write 8 (+ d dlen) 13)
      (mem-write 8 (+ d dlen 1) 10)
      (cue-write-file p plen d (+ dlen 2)))
    ;; Configure games folder and scan
    (let ((p #x2000) (d #x2400))
      (declare (type u32 p d))
      (cue-write-file p (put-literal p "cue-fix/x.conf")
                      d (put-literal d "games.0=cue-fix/g
")))
    (let ((p #x2000) (r #x2200))
      (declare (type u32 p r))
      (xmb-init ui r (put-literal r "cue-fix") p (put-literal p "cue-fix/x.conf")))
    (scan-games ui)
    ;; Expected surviving games (sorted): bom disc, disc one, empty, standalone (4 total)
    (host-write-string "games: ") (host-write-udec (ui-games ui)) (host-newline)
    (loop for g from 1 to (ui-games ui) do
      (let ((s (game-shown g)))
        (declare (type u32 s))
        (host-write-string "  ")
        (dotimes (i (cstr-len s slot-size))
          (host-write-char (mem-read 8 (+ s i))))
        (host-newline)))
    (unless (= (ui-games ui) 4)
      (host-write-string "FAIL expected 4 games") (host-newline)
      (return-from main 1)))
  0)

#-ctil (main)
