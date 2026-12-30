;;;; cdisc.lisp - tests for src/lib/cdisc.lisp: CUE/BIN, GDI, raw BIN, ISO, PREGAP, GD-ROM and sector reads.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :lib)

(declaim (type u32 *cd-fails* *cd-buf* *cd-path*))
(defparameter *cd-fails* 0)
(defparameter *cd-buf* 0)
(defparameter *cd-path* 0)

(defun cd-chk (what got want)
  (declare (type u64 got want))
  (unless (= got want)
    (setq *cd-fails* (+ *cd-fails* 1))
    (host-write-string "FAIL ") (host-write-string what)
    (host-write-string ": got ") (host-write-hex got 8)
    (host-write-string " want ") (host-write-hex want 8)
    (host-newline))
  nil)

(defmacro cd-put-str (dst s)
  (let ((n (length s)))
    `(progn
       ,@(loop for i below n collect `(mem-write 8 (+ ,dst ,i) ,(char-code (char s i))))
       ,n)))

(defmacro cd-write-file (name-str buf len)
  `(let* ((nlen (cd-put-str *cd-path* ,name-str))
          (h (host-file-create *cd-path* nlen)))
     (declare (type u32 nlen) (type s32 h))
     (when (>= h 0)
       (host-file-write h 0 ,buf ,len)
       (host-file-close h))
     nil))

(defmacro cd-rm-file (name-str)
  `(let ((nlen (cd-put-str *cd-path* ,name-str)))
     (declare (type u32 nlen))
     (host-file-remove *cd-path* nlen)
     nil))

(define-entry main "main" ()
  (setq *cd-fails* 0
        *cd-buf* (stage-alloc 16384)
        *cd-path* (stage-alloc 512))
  ;; 1. MSF / FAD / BCD conversions
  (cd-chk "bcd-59" (cdisc-bcd 59) #x59)
  (cd-chk "msf-150" (cdisc-msf-to-fad 0 2 0) 150)
  (cd-chk "fad-min" (cdisc-fad-min 4650) 1)
  (cd-chk "fad-sec" (cdisc-fad-sec 4650) 2)
  (cd-chk "fad-frm" (cdisc-fad-frame 4651) 1)

  ;; 2. Build a synthetic 2-track Redump CUE (Track 1 MODE1/2352 x 2 secs, Track 2 AUDIO x 2 secs with INDEX 00/01)
  (let ((t1 (stage-alloc (* 2 2352)))
        (t2 (stage-alloc (* 2 2352)))
        (cue (stage-alloc 1024))
        (out (stage-alloc 2352)))
    (declare (type u32 t1 t2 cue out))
    (guest-zero t1 (* 2 2352))
    (guest-zero t2 (* 2 2352))
    ;; Track 1 sector 0 (FAD 150): Mode 1 header + "SAT1" at user offset 16
    (cdisc-make-raw-header 150 t1 1)
    (mem-write 32 (+ t1 16) #x53415431)
    ;; Track 1 sector 1 (FAD 151): Mode 1 header + "SEC2" at user offset 16
    (cdisc-make-raw-header 151 (+ t1 2352) 1)
    (mem-write 32 (+ t1 2352 16) #x53454332)
    ;; Track 2 sector 0 (pregap FAD 152) = 0, sector 1 (INDEX 01 FAD 153) = #xBEEF at byte 0
    (mem-write 16 (+ t2 2352) #xBEEF :le)
    (cd-write-file "cdisc-t1.bin" t1 (* 2 2352))
    (cd-write-file "cdisc-t2.bin" t2 (* 2 2352))
    (let ((clen (cd-put-str cue
                  "FILE \"cdisc-t1.bin\" BINARY
  TRACK 01 MODE1/2352
    INDEX 01 00:00:00
FILE \"cdisc-t2.bin\" BINARY
  TRACK 02 AUDIO
    INDEX 00 00:00:00
    INDEX 01 00:00:01
")))
      (declare (type u32 clen))
      (cd-write-file "cdisc-t.cue" cue clen))
    (let ((nlen (cd-put-str *cd-path* "cdisc-t.cue")))
      (declare (type u32 nlen))
      (cd-chk "cue-open" (wrap 32 (cdisc-open-path *cd-path* nlen)) 0))
    (cd-chk "cue-tracks" *cdisc-tracks* 2)
    (cd-chk "cue-end" *cdisc-end* 154)
    (cd-chk "t1-present" (cdisc-track-present-p 1) 1)
    (cd-chk "t3-absent" (cdisc-track-present-p 3) 0)
    (cd-chk "t1-end" (cdisc-track-end 1) 152)
    (cd-chk "t2-end" (cdisc-track-end 2) 154)
    (cd-chk "t1-start" (cdisc-track-start 1) 150)
    (cd-chk "t1-ctrl" (cdisc-track-ctrl 1) 4)
    (cd-chk "t2-idx0" (cdisc-track-index0 2) 152)
    (cd-chk "t2-start" (cdisc-track-start 2) 153)
    (cd-chk "t2-ctrl" (cdisc-track-ctrl 2) 0)
    (cd-chk "tr-of-151" (cdisc-track-of 151) 1)
    (cd-chk "tr-of-152" (cdisc-track-of 152) 2)
    (cd-chk "tr-of-154" (cdisc-track-of 154) 0)
    ;; Read user data from Track 1
    (cd-chk "read-u150" (cdisc-read-user 150 out) 1)
    (cd-chk "u150-magic" (mem-read 32 out) #x53415431)
    (cd-chk "read-u151" (cdisc-read-user 151 out) 1)
    (cd-chk "u151-magic" (mem-read 32 out) #x53454332)
    ;; Read audio data from Track 2
    (cd-chk "read-a153" (cdisc-read-audio 153 out) 2)
    (cd-chk "a153-pcm" (mem-read 16 out :le) #xBEEF)
    ;; Audio read on data track returns 0 and zeroes output
    (cd-chk "read-a150-data" (cdisc-read-audio 150 out) 0)
    (cd-chk "a150-zero" (mem-read 32 out) 0)
    (cdisc-close)

    ;; 3. Cooked 2048-byte MODE1/2048 CUE synthesizes valid ECMA-130 raw header
    (let ((iso (stage-alloc 2048)))
      (declare (type u32 iso))
      (guest-zero iso 2048)
      (mem-write 32 iso #x49534F31)
      (cd-write-file "cdisc-iso.bin" iso 2048)
      (let ((clen (cd-put-str cue
                    "FILE \"cdisc-iso.bin\" BINARY
  TRACK 01 MODE1/2048
    PREGAP 00:02:02
    INDEX 01 00:00:00
")))
        (declare (type u32 clen))
        (cd-write-file "cdisc-iso.cue" cue clen))
      (let ((nlen (cd-put-str *cd-path* "cdisc-iso.cue")))
        (declare (type u32 nlen))
        (cd-chk "iso-cue-open" (wrap 32 (cdisc-open-path *cd-path* nlen)) 0))
      (cd-chk "iso-idx0" (cdisc-track-index0 1) 150)
      (cd-chk "iso-start" (cdisc-track-start 1) 152)
      ;; Silent unbacked PREGAP sector 150 has valid sync/header and zero user data
      (cd-chk "iso-pregap-raw" (cdisc-read-raw 150 out) 1)
      (cd-chk "iso-pregap-sync" (mem-read 8 (+ out 1)) #xFF)
      (cd-chk "iso-pregap-mode" (mem-read 8 (+ out 15)) 1)
      (cd-chk "iso-pregap-zero" (mem-read 32 (+ out 16)) 0)
      ;; Backed sector 152 carries user data at +16 in raw read and +0 in user read
      (cd-chk "iso-raw-152" (cdisc-read-raw 152 out) 1)
      (cd-chk "iso-raw-frm" (mem-read 8 (+ out 14)) #x02)
      (cd-chk "iso-raw-data" (mem-read 32 (+ out 16)) #x49534F31)
      (cd-chk "iso-usr-152" (cdisc-read-user 152 out) 1)
      (cd-chk "iso-usr-data" (mem-read 32 out) #x49534F31)
      (cdisc-close)

      ;; 4. SD-only .gdi sheet (no HD track >= 45000) sets *cdisc-end* and reads raw + audio
      (let ((glen (cd-put-str cue
                    "2
1 0 4 2352 cdisc-t1.bin 0
2 2 0 2352 cdisc-t2.bin 0
")))
        (declare (type u32 glen))
        (cd-write-file "cdisc-sd.gdi" cue glen))
      (let ((nlen (cd-put-str *cd-path* "cdisc-sd.gdi")))
        (declare (type u32 nlen))
        (cd-chk "gdi-open" (wrap 32 (cdisc-open-path *cd-path* nlen)) 0))
      (cd-chk "gdi-tracks" *cdisc-tracks* 2)
      (cd-chk "gdi-end" *cdisc-end* 154)
      (cd-chk "gdi-tr-150" (cdisc-track-of 150) 1)
      (cd-chk "gdi-u150" (cdisc-read-user 150 out) 1)
      (cd-chk "gdi-u150-magic" (mem-read 32 out) #x53415431)
      (cd-chk "gdi-a153" (cdisc-read-audio 153 out) 2)
      (cd-chk "gdi-a153-pcm" (mem-read 16 out :le) #xBEEF)
      (cdisc-close)

      ;; 5. Raw single-track 2352-byte .bin direct open
      (let ((nlen (cd-put-str *cd-path* "cdisc-t1.bin")))
        (declare (type u32 nlen))
        (cd-chk "bin-open" (wrap 32 (cdisc-open-path *cd-path* nlen)) 0))
      (cd-chk "bin-tracks" *cdisc-tracks* 1)
      (cd-chk "bin-end" *cdisc-end* 152)
      (cd-chk "bin-u151" (cdisc-read-user 151 out) 1)
      (cd-chk "bin-u151-magic" (mem-read 32 out) #x53454332)
      (cdisc-close)

      ;; 6. Cooked 2048-byte .iso direct open (17 sectors with ISO 9660 PVD at LBA 16)
      (let ((iso17 (stage-alloc (* 17 2048))))
        (declare (type u32 iso17))
        (guest-zero iso17 (* 17 2048))
        (mem-write 32 iso17 #x49534F30)
        (mem-write 8 (+ iso17 (* 16 2048)) 1)
        (cd-put-str (+ iso17 (* 16 2048) 1) "CD001")
        (cd-write-file "cdisc-d.iso" iso17 (* 17 2048)))
      (let ((nlen (cd-put-str *cd-path* "cdisc-d.iso")))
        (declare (type u32 nlen))
        (cd-chk "iso-open" (wrap 32 (cdisc-open-path *cd-path* nlen)) 0))
      (cd-chk "iso-tracks" *cdisc-tracks* 1)
      (cd-chk "iso-end" *cdisc-end* 167)
      (cd-chk "iso-direct-u150" (cdisc-read-user 150 out) 1)
      (cd-chk "iso-direct-magic" (mem-read 32 out) #x49534F30)
      (cd-chk "iso-direct-pvd" (cdisc-read-user 166 out) 1)
      (cd-chk "iso-pvd-type" (mem-read 8 out) 1)
      (cdisc-close)

      ;; 7. Default Mode 2 for .iso (PS1) synthesizes Mode 2 Form 1 header and user data at +24
      (setq *cdisc-default-type* +cdisc-tr-mode2+)
      (let ((nlen (cd-put-str *cd-path* "cdisc-d.iso")))
        (declare (type u32 nlen))
        (cd-chk "iso-m2-open" (wrap 32 (cdisc-open-path *cd-path* nlen)) 0))
      (cd-chk "iso-m2-type" (cdisc-track-type 1) +cdisc-tr-mode2+)
      (cd-chk "iso-m2-raw" (cdisc-read-raw 150 out) 1)
      (cd-chk "iso-m2-mode" (mem-read 8 (+ out 15)) 2)
      (cd-chk "iso-m2-data" (mem-read 32 (+ out 24)) #x49534F30)
      (setq *cdisc-default-type* +cdisc-tr-mode1+)
      (cdisc-close)

      ;; 8. Single-BIN 2-track CUE with PREGAP on Track 2 keeps Track 1 intact and zeroes Track 2 pregap
      (let ((sbin (stage-alloc (* 4 2352))))
        (declare (type u32 sbin))
        (guest-zero sbin (* 4 2352))
        (cdisc-make-raw-header 150 sbin 2)
        (mem-write 32 (+ sbin 24) #x50533131)
        (cdisc-make-raw-header 151 (+ sbin 2352) 2)
        (mem-write 32 (+ sbin 2352 24) #x50533132)
        (mem-write 16 (+ sbin (* 2 2352)) #xCAFE :le)
        (mem-write 16 (+ sbin (* 3 2352)) #xBABE :le)
        (cd-write-file "cdisc-sb.bin" sbin (* 4 2352))
        (let ((clen (cd-put-str cue
                      "FILE \"cdisc-sb.bin\" BINARY
  TRACK 01 MODE2/2352
    INDEX 01 00:00:00
  TRACK 02 AUDIO
    PREGAP 00:00:02
    INDEX 01 00:00:02
")))
          (declare (type u32 clen))
          (cd-write-file "cdisc-sb.cue" cue clen))
        (let ((nlen (cd-put-str *cd-path* "cdisc-sb.cue")))
          (declare (type u32 nlen))
          (cd-chk "sb-open" (wrap 32 (cdisc-open-path *cd-path* nlen)) 0))
        (cd-chk "sb-tracks" *cdisc-tracks* 2)
        (cd-chk "sb-end" *cdisc-end* 156)
        (cd-chk "sb-t1-end" (cdisc-track-end 1) 152)
        (cd-chk "sb-t2-idx0" (cdisc-track-index0 2) 152)
        (cd-chk "sb-t2-start" (cdisc-track-start 2) 154)
        (cd-chk "sb-tr-150" (cdisc-track-of 150) 1)
        (cd-chk "sb-tr-151" (cdisc-track-of 151) 1)
        (cd-chk "sb-tr-152" (cdisc-track-of 152) 2)
        (cd-chk "sb-tr-153" (cdisc-track-of 153) 2)
        (cd-chk "sb-tr-154" (cdisc-track-of 154) 2)
        (cd-chk "sb-u150" (cdisc-read-user 150 out) 1)
        (cd-chk "sb-u150-magic" (mem-read 32 out) #x50533131)
        (cd-chk "sb-u151" (cdisc-read-user 151 out) 1)
        (cd-chk "sb-u151-magic" (mem-read 32 out) #x50533132)
        ;; Silent unbacked PREGAP at FAD 152..153 reads as zero audio
        (mem-write 16 out #x1234 :le)
        (cd-chk "sb-pg152" (cdisc-read-audio 152 out) 2)
        (cd-chk "sb-pg152-zero" (mem-read 16 out :le) 0)
        (mem-write 16 out #x1234 :le)
        (cd-chk "sb-pg153" (cdisc-read-audio 153 out) 2)
        (cd-chk "sb-pg153-zero" (mem-read 16 out :le) 0)
        ;; Backed Track 2 audio starts at FAD 154 -> file sector 2 (#xCAFE) and 3 (#xBABE)
        (cd-chk "sb-a154" (cdisc-read-audio 154 out) 2)
        (cd-chk "sb-a154-pcm" (mem-read 16 out :le) #xCAFE)
        (cd-chk "sb-a155" (cdisc-read-audio 155 out) 2)
        (cd-chk "sb-a155-pcm" (mem-read 16 out :le) #xBABE)
        (cdisc-close))

      ;; 9. MODE2/2336 CUE track synthesizes 16-byte sync+header and reads user data at +8 (+24 raw)
      (let ((m2336 (stage-alloc 2336)))
        (declare (type u32 m2336))
        (guest-zero m2336 2336)
        (mem-write 32 (+ m2336 8) #x32333336)
        (cd-write-file "cdisc-m2336.bin" m2336 2336)
        (let ((clen (cd-put-str cue
                      "FILE \"cdisc-m2336.bin\" BINARY
  TRACK 01 MODE2/2336
    INDEX 01 00:00:00
")))
          (declare (type u32 clen))
          (cd-write-file "cdisc-m2336.cue" cue clen))
        (let ((nlen (cd-put-str *cd-path* "cdisc-m2336.cue")))
          (declare (type u32 nlen))
          (cd-chk "m2336-open" (wrap 32 (cdisc-open-path *cd-path* nlen)) 0))
        (cd-chk "m2336-type" (cdisc-track-type 1) +cdisc-tr-mode2+)
        (cd-chk "m2336-raw" (cdisc-read-raw 150 out) 1)
        (cd-chk "m2336-mode" (mem-read 8 (+ out 15)) 2)
        (cd-chk "m2336-raw-data" (mem-read 32 (+ out 24)) #x32333336)
        (cd-chk "m2336-usr" (cdisc-read-user 150 out) 1)
        (cd-chk "m2336-usr-data" (mem-read 32 out) #x32333336)
        (cdisc-close))

      ;; 10. .gdi inter-track gap returns cdisc-track-of == 0 and does not read past track 1
      (let ((glen (cd-put-str cue
                    "2
1 0 4 2352 cdisc-t1.bin 0
2 10 0 2352 cdisc-t2.bin 0
")))
        (declare (type u32 glen))
        (cd-write-file "cdisc-gap.gdi" cue glen))
      (let ((nlen (cd-put-str *cd-path* "cdisc-gap.gdi")))
        (declare (type u32 nlen))
        (cd-chk "gap-open" (wrap 32 (cdisc-open-path *cd-path* nlen)) 0))
      (cd-chk "gap-tracks" *cdisc-tracks* 2)
      (cd-chk "gap-end" *cdisc-end* 162)
      (cd-chk "gap-t1-end" (cdisc-track-end 1) 152)
      (cd-chk "gap-tr-151" (cdisc-track-of 151) 1)
      (cd-chk "gap-tr-152" (cdisc-track-of 152) 0)
      (cd-chk "gap-tr-155" (cdisc-track-of 155) 0)
      (cd-chk "gap-tr-159" (cdisc-track-of 159) 0)
      (cd-chk "gap-tr-160" (cdisc-track-of 160) 2)
      (mem-write 32 out #xDEADBEEF)
      (cd-chk "gap-u152" (cdisc-read-user 152 out) 0)
      (cd-chk "gap-u152-zero" (mem-read 32 out) 0)
      (mem-write 32 (+ out 16) #xDEADBEEF)
      (cd-chk "gap-r155" (cdisc-read-raw 155 out) 0)
      (cd-chk "gap-r155-zero" (mem-read 32 (+ out 16)) 0)
      (cd-chk "gap-a161" (cdisc-read-audio 161 out) 2)
      (cd-chk "gap-a161-pcm" (mem-read 16 out :le) #xBEEF)
      (cdisc-close)

      ;; 11. Non-GD-ROM CUE track crossing FAD 45150 does not trigger GD-ROM HD split
      (let ((clen (cd-put-str cue
                    "FILE \"cdisc-t1.bin\" BINARY
  TRACK 01 MODE1/2352
    INDEX 01 00:00:00
FILE \"cdisc-t2.bin\" BINARY
  TRACK 02 AUDIO
    PREGAP 10:00:00
    INDEX 01 00:00:00
")))
        (declare (type u32 clen))
        (cd-write-file "cdisc-cd45k.cue" cue clen))
      (let ((nlen (cd-put-str *cd-path* "cdisc-cd45k.cue")))
        (declare (type u32 nlen))
        (cd-chk "cd45k-open" (wrap 32 (cdisc-open-path *cd-path* nlen)) 0))
      (cd-chk "cd45k-hd-start" *cdisc-hd-start* 1)
      (cd-chk "cd45k-t2-idx0" (cdisc-track-index0 2) 152)
      (cd-chk "cd45k-t2-start" (cdisc-track-start 2) 45152)
      (cd-chk "cd45k-tr-45149" (cdisc-track-of 45149) 2)
      (cd-chk "cd45k-a45153" (cdisc-read-audio 45153 out) 2)
      (cd-chk "cd45k-a45153-pcm" (mem-read 16 out :le) #xBEEF)
      (cdisc-close)

      ;; 12. CHD crossing FAD 45150: CHT2 stays single-session CD-ROM; CHGD triggers GD-ROM HD split & clamping
      (let ((chd (stage-alloc 512)))
        (declare (type u32 chd))
        (guest-zero chd 512)
        (cd-put-str chd "MComprHD")
        (mem-write 32 (+ chd 8) 124)
        (mem-write 32 (+ chd 12) 5)
        (mem-write 64 (+ chd 32) 2448)
        (mem-write 64 (+ chd 40) 124)
        (mem-write 64 (+ chd 48) 128)
        (mem-write 32 (+ chd 56) 2448)
        (mem-write 32 (+ chd 60) 2448)
        (let* ((l1 (cd-put-str (+ chd 144)
                     "TRACK:1 TYPE:MODE1_RAW SUBTYPE:NONE FRAMES:1 PREGAP:0 PGTYPE:MODE1 PGSUB:NONE POSTGAP:44990"))
               (m2 (+ 144 l1))
               (l2 (cd-put-str (+ chd m2 16)
                     "TRACK:2 TYPE:AUDIO SUBTYPE:NONE FRAMES:1 PREGAP:10 PGTYPE:AUDIO PGSUB:NONE POSTGAP:0"))
               (tot (+ m2 16 l2)))
          (declare (type u32 l1 m2 l2 tot))
          (mem-write 32 (+ chd 128) #x43485432) ; "CHT2"
          (mem-write 32 (+ chd 132) (logior #x01000000 l1))
          (mem-write 64 (+ chd 136) m2)
          (mem-write 32 (+ chd m2) #x43485432)
          (mem-write 32 (+ chd m2 4) (logior #x01000000 l2))
          (mem-write 64 (+ chd m2 8) 0)
          (cd-write-file "cdisc-cd.chd" chd tot)
          (let ((nlen (cd-put-str *cd-path* "cdisc-cd.chd")))
            (declare (type u32 nlen))
            (cd-chk "chd-cd-open" (wrap 32 (cdisc-open-path *cd-path* nlen)) 0))
          (cd-chk "chd-cd-gdrom" *chd-is-gdrom* 0)
          (cd-chk "chd-cd-hd-start" *cdisc-hd-start* 1)
          (cd-chk "chd-cd-t1-end" (cdisc-track-end 1) 151)
          (cd-chk "chd-cd-postgap" (cdisc-track-of 200) 0)
          (cd-chk "chd-cd-t2-idx0" (cdisc-track-index0 2) 45141)
          (cd-chk "chd-cd-t2-start" (cdisc-track-start 2) 45151)
          (cd-chk "chd-cd-tr-45145" (cdisc-track-of 45145) 2)
          (mem-write 16 out #x1234 :le)
          (cd-chk "chd-cd-pg-audio" (cdisc-read-audio 45145 out) 2)
          (cd-chk "chd-cd-pg-zero" (mem-read 16 out :le) 0)
          (cdisc-close)

          (mem-write 32 (+ chd 128) #x43484744) ; "CHGD"
          (mem-write 32 (+ chd m2) #x43484744)
          (cd-write-file "cdisc-gd.chd" chd tot)
          (let ((nlen (cd-put-str *cd-path* "cdisc-gd.chd")))
            (declare (type u32 nlen))
            (cd-chk "chd-gd-open" (wrap 32 (cdisc-open-path *cd-path* nlen)) 0))
          (cd-chk "chd-gd-gdrom" *chd-is-gdrom* 1)
          (cd-chk "chd-gd-hd-start" *cdisc-hd-start* 2)
          (cd-chk "chd-gd-t2-idx0" (cdisc-track-index0 2) 45151)
          (cd-chk "chd-gd-t2-start" (cdisc-track-start 2) 45151)
          (cd-chk "chd-gd-tr-45145" (cdisc-track-of 45145) 0)
          (cd-chk "chd-gd-tr-45151" (cdisc-track-of 45151) 2)
          (cdisc-close)
          (cd-chk "chd-close-gdrom" *chd-is-gdrom* 0)))

      ;; 14. Track 1 PREGAP <= 00:02:00 (150 sectors) does not shift data or Track 2+
      (let ((pg17 (stage-alloc (* 17 2352))))
        (declare (type u32 pg17))
        (guest-zero pg17 (* 17 2352))
        (cdisc-make-raw-header 150 pg17 2)
        (mem-write 32 (+ pg17 24) #x50473030)
        (cdisc-make-raw-header 166 (+ pg17 (* 16 2352)) 2)
        (mem-write 8 (+ pg17 (* 16 2352) 24) 1)
        (cd-put-str (+ pg17 (* 16 2352) 25) "CD001")
        (cd-write-file "cdisc-pg17.bin" pg17 (* 17 2352))
        (let ((clen (cd-put-str cue
                      "FILE \"cdisc-pg17.bin\" BINARY
  TRACK 01 MODE2/2352
    PREGAP 00:02:00
    INDEX 01 00:00:00
FILE \"cdisc-t2.bin\" BINARY
  TRACK 02 AUDIO
    INDEX 00 00:00:00
    INDEX 01 00:00:01
")))
          (declare (type u32 clen))
          (cd-write-file "cdisc-pg2.cue" cue clen))
        (let ((nlen (cd-put-str *cd-path* "cdisc-pg2.cue")))
          (declare (type u32 nlen))
          (cd-chk "pg2-open" (wrap 32 (cdisc-open-path *cd-path* nlen)) 0))
        (cd-chk "pg2-t1-idx0" (cdisc-track-index0 1) 150)
        (cd-chk "pg2-t1-start" (cdisc-track-start 1) 150)
        (cd-chk "pg2-t1-end" (cdisc-track-end 1) 167)
        (cd-chk "pg2-t2-idx0" (cdisc-track-index0 2) 167)
        (cd-chk "pg2-t2-start" (cdisc-track-start 2) 168)
        (cd-chk "pg2-end" *cdisc-end* 169)
        (cd-chk "pg2-u150" (cdisc-read-user 150 out) 1)
        (cd-chk "pg2-u150-magic" (mem-read 32 out) #x50473030)
        (cd-chk "pg2-u166" (cdisc-read-user 166 out) 1)
        (cd-chk "pg2-pvd-type" (mem-read 8 out) 1)
        (cd-chk "pg2-pvd-id0" (mem-read 8 (+ out 1)) 67)
        (cd-chk "pg2-pvd-id4" (mem-read 8 (+ out 5)) 49)
        (cd-chk "pg2-a168" (cdisc-read-audio 168 out) 2)
        (cd-chk "pg2-a168-pcm" (mem-read 16 out :le) #xBEEF)
        (cdisc-close)

        ;; Single-BIN Track 1 PREGAP 00:02:00 keeps Track 1 at FAD 150 and Track 2 intact
        (let ((clen (cd-put-str cue
                      "FILE \"cdisc-sb.bin\" BINARY
  TRACK 01 MODE2/2352
    PREGAP 00:02:00
    INDEX 01 00:00:00
  TRACK 02 AUDIO
    INDEX 00 00:00:02
    INDEX 01 00:00:03
")))
          (declare (type u32 clen))
          (cd-write-file "cdisc-pgsb2.cue" cue clen))
        (let ((nlen (cd-put-str *cd-path* "cdisc-pgsb2.cue")))
          (declare (type u32 nlen))
          (cd-chk "pgsb2-open" (wrap 32 (cdisc-open-path *cd-path* nlen)) 0))
        (cd-chk "pgsb2-t1-start" (cdisc-track-start 1) 150)
        (cd-chk "pgsb2-t1-end" (cdisc-track-end 1) 152)
        (cd-chk "pgsb2-t2-idx0" (cdisc-track-index0 2) 152)
        (cd-chk "pgsb2-t2-start" (cdisc-track-start 2) 153)
        (cd-chk "pgsb2-end" *cdisc-end* 154)
        (cd-chk "pgsb2-u150" (cdisc-read-user 150 out) 1)
        (cd-chk "pgsb2-u150-magic" (mem-read 32 out) #x50533131)
        (cd-chk "pgsb2-a153" (cdisc-read-audio 153 out) 2)
        (cd-chk "pgsb2-a153-pcm" (mem-read 16 out :le) #xBABE)
        (cdisc-close)

        ;; Track 1 PREGAP < 150 sectors (00:01:00 = 75) also yields 0 extra sectors
        (let ((clen (cd-put-str cue
                      "FILE \"cdisc-t1.bin\" BINARY
  TRACK 01 MODE1/2352
    PREGAP 00:01:00
    INDEX 01 00:00:00
")))
          (declare (type u32 clen))
          (cd-write-file "cdisc-pg1.cue" cue clen))
        (let ((nlen (cd-put-str *cd-path* "cdisc-pg1.cue")))
          (declare (type u32 nlen))
          (cd-chk "pg1-open" (wrap 32 (cdisc-open-path *cd-path* nlen)) 0))
        (cd-chk "pg1-t1-idx0" (cdisc-track-index0 1) 150)
        (cd-chk "pg1-t1-start" (cdisc-track-start 1) 150)
        (cd-chk "pg1-t1-end" (cdisc-track-end 1) 152)
        (cd-chk "pg1-u150" (cdisc-read-user 150 out) 1)
        (cd-chk "pg1-u150-magic" (mem-read 32 out) #x53415431)
        (cdisc-close))

      ;; 15. Track 1 PREGAP > 00:02:00 (00:03:00 = 225 -> 75 excess sectors) in multi-BIN and single-BIN
      (let ((clen (cd-put-str cue
                    "FILE \"cdisc-t1.bin\" BINARY
  TRACK 01 MODE1/2352
    PREGAP 00:03:00
    INDEX 01 00:00:00
FILE \"cdisc-t2.bin\" BINARY
  TRACK 02 AUDIO
    INDEX 00 00:00:00
    INDEX 01 00:00:01
")))
        (declare (type u32 clen))
        (cd-write-file "cdisc-pg3.cue" cue clen))
      (let ((nlen (cd-put-str *cd-path* "cdisc-pg3.cue")))
        (declare (type u32 nlen))
        (cd-chk "pg3-open" (wrap 32 (cdisc-open-path *cd-path* nlen)) 0))
      (cd-chk "pg3-t1-idx0" (cdisc-track-index0 1) 150)
      (cd-chk "pg3-t1-start" (cdisc-track-start 1) 225)
      (cd-chk "pg3-t1-end" (cdisc-track-end 1) 227)
      (cd-chk "pg3-t2-idx0" (cdisc-track-index0 2) 227)
      (cd-chk "pg3-t2-start" (cdisc-track-start 2) 228)
      (cd-chk "pg3-end" *cdisc-end* 229)
      (cd-chk "pg3-tr-150" (cdisc-track-of 150) 1)
      (cd-chk "pg3-tr-224" (cdisc-track-of 224) 1)
      (cd-chk "pg3-tr-225" (cdisc-track-of 225) 1)
      (cd-chk "pg3-tr-227" (cdisc-track-of 227) 2)
      (mem-write 32 out #xDEADBEEF)
      (cd-chk "pg3-u150" (cdisc-read-user 150 out) 1)
      (cd-chk "pg3-u150-zero" (mem-read 32 out) 0)
      (cd-chk "pg3-r224" (cdisc-read-raw 224 out) 1)
      (cd-chk "pg3-r224-mode" (mem-read 8 (+ out 15)) 1)
      (cd-chk "pg3-r224-zero" (mem-read 32 (+ out 16)) 0)
      (cd-chk "pg3-u225" (cdisc-read-user 225 out) 1)
      (cd-chk "pg3-u225-magic" (mem-read 32 out) #x53415431)
      (cd-chk "pg3-u226" (cdisc-read-user 226 out) 1)
      (cd-chk "pg3-u226-magic" (mem-read 32 out) #x53454332)
      (cd-chk "pg3-a228" (cdisc-read-audio 228 out) 2)
      (cd-chk "pg3-a228-pcm" (mem-read 16 out :le) #xBEEF)
      (cdisc-close)

      (let ((clen (cd-put-str cue
                    "FILE \"cdisc-sb.bin\" BINARY
  TRACK 01 MODE2/2352
    PREGAP 00:03:00
    INDEX 01 00:00:00
  TRACK 02 AUDIO
    INDEX 00 00:00:02
    INDEX 01 00:00:03
")))
        (declare (type u32 clen))
        (cd-write-file "cdisc-pgsb3.cue" cue clen))
      (let ((nlen (cd-put-str *cd-path* "cdisc-pgsb3.cue")))
        (declare (type u32 nlen))
        (cd-chk "pgsb3-open" (wrap 32 (cdisc-open-path *cd-path* nlen)) 0))
      (cd-chk "pgsb3-t1-idx0" (cdisc-track-index0 1) 150)
      (cd-chk "pgsb3-t1-start" (cdisc-track-start 1) 225)
      (cd-chk "pgsb3-t1-end" (cdisc-track-end 1) 227)
      (cd-chk "pgsb3-t2-idx0" (cdisc-track-index0 2) 227)
      (cd-chk "pgsb3-t2-start" (cdisc-track-start 2) 228)
      (cd-chk "pgsb3-end" *cdisc-end* 229)
      (mem-write 32 out #xDEADBEEF)
      (cd-chk "pgsb3-u150" (cdisc-read-user 150 out) 1)
      (cd-chk "pgsb3-u150-zero" (mem-read 32 out) 0)
      (cd-chk "pgsb3-u225" (cdisc-read-user 225 out) 1)
      (cd-chk "pgsb3-u225-magic" (mem-read 32 out) #x50533131)
      (cd-chk "pgsb3-a228" (cdisc-read-audio 228 out) 2)
      (cd-chk "pgsb3-a228-pcm" (mem-read 16 out :le) #xBABE)
      (cdisc-close)

      ;; 13. cdisc-open-arg rewind and cdisc-sec-buf reallocation on failure / stage rewind
      (let ((saved-top *stage-top*))
        (declare (type u32 saved-top))
        (cd-chk "open-arg-miss" (if (/= (cdisc-open-arg 999) 0) 1 0) 1)
        (cd-chk "open-arg-top" *stage-top* saved-top)
        (setq *cdisc-sec-buf* 0)
        (let ((nlen (cd-put-str *cd-path* "cdisc-missing.cue")))
          (declare (type u32 nlen))
          (cd-chk "open-miss-err" (if (/= (cdisc-open-path *cd-path* nlen) 0) 1 0) 1))
        (cd-chk "open-miss-closed" *cdisc-open* 0)
        (setq *stage-top* saved-top)
        (let ((nlen (cd-put-str *cd-path* "cdisc-d.iso")))
          (declare (type u32 nlen))
          (cd-chk "open-after-rewind" (wrap 32 (cdisc-open-path *cd-path* nlen)) 0))
        (cd-chk "sec-buf-valid"
                (if (and (/= *cdisc-sec-buf* 0)
                         (<= (+ *cdisc-sec-buf* +cdisc-raw-sector+) *stage-top*))
                    1 0)
                1)
        (cd-chk "open-rewind-read" (cdisc-read-user 150 out) 1)
        (cd-chk "open-rewind-magic" (mem-read 32 out) #x49534F30)
        (cdisc-close)
        (setq *cdisc-sec-buf* 0 *stage-top* saved-top))))

  (cd-rm-file "cdisc-t1.bin")
  (cd-rm-file "cdisc-t2.bin")
  (cd-rm-file "cdisc-t.cue")
  (cd-rm-file "cdisc-iso.bin")
  (cd-rm-file "cdisc-iso.cue")
  (cd-rm-file "cdisc-sd.gdi")
  (cd-rm-file "cdisc-d.iso")
  (cd-rm-file "cdisc-sb.bin")
  (cd-rm-file "cdisc-sb.cue")
  (cd-rm-file "cdisc-m2336.bin")
  (cd-rm-file "cdisc-m2336.cue")
  (cd-rm-file "cdisc-gap.gdi")
  (cd-rm-file "cdisc-cd45k.cue")
  (cd-rm-file "cdisc-cd.chd")
  (cd-rm-file "cdisc-gd.chd")
  (cd-rm-file "cdisc-pg17.bin")
  (cd-rm-file "cdisc-pg2.cue")
  (cd-rm-file "cdisc-pgsb2.cue")
  (cd-rm-file "cdisc-pg1.cue")
  (cd-rm-file "cdisc-pg3.cue")
  (cd-rm-file "cdisc-pgsb3.cue")
  (host-write-string "lib_cdisc: ") (host-write-udec *cd-fails*) (host-write-string " failures") (host-newline)
  *cd-fails*)
