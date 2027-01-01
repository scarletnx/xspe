;;;; conf_fault.lisp - fault-injected tests for Lisp menu config read errors (#4382)
;;;; and LV2 full-disk two-write preservation (#4383).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :gui.xmb)

;;; ---- Minimal static in-memory filesystem with deterministic fault injection ----
(defconstant vfs-max 8)
(defconstant vfs-name-max 128)
(defconstant vfs-data-max 4096)

(declaim (type (simple-array u8 (1024)) *vfs-names*)
         (type (simple-array u32 (8)) *vfs-nlen* *vfs-used* *vfs-dlen*)
         (type (simple-array u8 (32768)) *vfs-data*)
         (type (simple-array u32 (8)) *vfs-fd-used* *vfs-fd-slot* *vfs-fd-wr*)
         (type u32 *fault-replace-lv2* *fault-read-fail* *fault-read-short*
               *fault-size-neg* *fault-write-fail* *fault-write-countdown*
               *fault-write-partial* *fault-write-calls* *fault-user-dir-long*))

(defparameter *vfs-names* (make-array 1024 :element-type 'u8 :initial-element 0))
(defparameter *vfs-nlen* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vfs-used* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vfs-dlen* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vfs-data* (make-array 32768 :element-type 'u8 :initial-element 0))
(defparameter *vfs-fd-used* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vfs-fd-slot* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vfs-fd-wr* (make-array 8 :element-type 'u32 :initial-element 0))

(defparameter *fault-replace-lv2* 0)
(defparameter *fault-read-fail* 0)
(defparameter *fault-read-short* 0)
(defparameter *fault-size-neg* 0)
(defparameter *fault-write-fail* 0)
(defparameter *fault-write-countdown* 0)
(defparameter *fault-write-partial* 0)
(defparameter *fault-write-calls* 0)
(defparameter *fault-user-dir-long* 0)

(defun vfs-reset ()
  (dotimes (i vfs-max)
    (setf (aref *vfs-used* i) 0 (aref *vfs-nlen* i) 0 (aref *vfs-dlen* i) 0
          (aref *vfs-fd-used* i) 0 (aref *vfs-fd-slot* i) 0 (aref *vfs-fd-wr* i) 0))
  (setq *fault-replace-lv2* 0 *fault-read-fail* 0 *fault-read-short* 0
        *fault-size-neg* 0 *fault-write-fail* 0 *fault-write-countdown* 0
        *fault-write-partial* 0 *fault-write-calls* 0 *fault-user-dir-long* 0)
  nil)

(defun vfs-find (path len)
  (declare (type u32 path len))
  (dotimes (i vfs-max vfs-max)
    (when (and (= 1 (aref *vfs-used* i)) (= len (aref *vfs-nlen* i)))
      (let ((eq 1))
        (declare (type u32 eq))
        (dotimes (k len)
          (when (/= (mem-read 8 (+ path k)) (aref *vfs-names* (+ (* i vfs-name-max) k)))
            (setq eq 0)
            (return)))
        (when (= eq 1) (return i))))))

(defun vfs-alloc (path len)
  (declare (type u32 path len))
  (let ((i (vfs-find path len)))
    (declare (type u32 i))
    (when (< i vfs-max) (return-from vfs-alloc i))
    (dotimes (s vfs-max vfs-max)
      (when (= 0 (aref *vfs-used* s))
        (setf (aref *vfs-used* s) 1 (aref *vfs-nlen* s) len (aref *vfs-dlen* s) 0)
        (dotimes (k len) (setf (aref *vfs-names* (+ (* s vfs-name-max) k)) (wrap 8 (mem-read 8 (+ path k)))))
        (return s)))))

(defun vfs-fd-alloc (slot wr)
  (declare (type u32 slot wr))
  (dotimes (h vfs-max host-file-emfile)
    (when (= 0 (aref *vfs-fd-used* h))
      (setf (aref *vfs-fd-used* h) 1 (aref *vfs-fd-slot* h) slot (aref *vfs-fd-wr* h) wr)
      (return (sext 32 (wrap 32 h))))))

(core:defhost-body lib:host-file-open (path len)
  (let ((s (vfs-find path len)))
    (declare (type u32 s))
    (if (= s vfs-max) host-file-enoent (vfs-fd-alloc s 0))))

(core:defhost-body lib:host-file-size (h)
  (if (or (>= h vfs-max) (= 0 (aref *vfs-fd-used* h)))
      host-file-ebadf
      (if (= *fault-size-neg* 1)
          -1
          (the s64 (aref *vfs-dlen* (aref *vfs-fd-slot* h))))))

(core:defhost-body lib:host-file-read (h off ea n)
  (if (or (>= h vfs-max) (= 0 (aref *vfs-fd-used* h)))
      host-file-ebadf
      (cond ((> *fault-read-fail* 0)
             (setq *fault-read-fail* (- *fault-read-fail* 1))
             host-file-eio)
            ((> *fault-read-short* 0)
             (let* ((s (aref *vfs-fd-slot* h)) (dlen (aref *vfs-dlen* s))
                    (avail (if (>= off dlen) 0 (min n (wrap 32 (- dlen off)))))
                    (k (min avail *fault-read-short*)))
               (declare (type u32 s dlen avail k))
               (setq *fault-read-short* 0)
               (dotimes (i k) (mem-write 8 (+ ea i) (aref *vfs-data* (+ (* s vfs-data-max) (wrap 32 off) i))))
               (the s64 k)))
            (t
             (let* ((s (aref *vfs-fd-slot* h)) (dlen (aref *vfs-dlen* s))
                    (k (if (>= off dlen) 0 (min n (wrap 32 (- dlen off))))))
               (declare (type u32 s dlen k))
               (dotimes (i k) (mem-write 8 (+ ea i) (aref *vfs-data* (+ (* s vfs-data-max) (wrap 32 off) i))))
               (the s64 k))))))

(core:defhost-body lib:host-file-close (h)
  (if (or (>= h vfs-max) (= 0 (aref *vfs-fd-used* h)))
      host-file-ebadf
      (progn (setf (aref *vfs-fd-used* h) 0) 0)))

(core:defhost-body lib:host-file-create (path len)
  (let ((s (vfs-alloc path len)))
    (declare (type u32 s))
    (if (= s vfs-max)
        host-file-enoent
        (progn (setf (aref *vfs-dlen* s) 0)
               (vfs-fd-alloc s 1)))))

(core:defhost-body lib:host-file-write (h off ea n)
  (if (or (>= h vfs-max) (= 0 (aref *vfs-fd-used* h)) (= 0 (aref *vfs-fd-wr* h)))
      host-file-ebadf
      (let ((s (aref *vfs-fd-slot* h)) (fail *fault-write-fail*))
        (declare (type u32 s fail))
        (setq *fault-write-calls* (+ *fault-write-calls* 1))
        (when (> *fault-write-countdown* 0)
          (setq *fault-write-countdown* (- *fault-write-countdown* 1))
          (when (= *fault-write-countdown* 0)
            (setq *fault-write-fail* 1)))
        (if (= fail 1)
            (let ((k (min n *fault-write-partial*)))
              (declare (type u32 k))
              (dotimes (i k) (setf (aref *vfs-data* (+ (* s vfs-data-max) (wrap 32 off) i)) (wrap 8 (mem-read 8 (+ ea i)))))
              (when (> (+ (wrap 32 off) k) (aref *vfs-dlen* s))
                (setf (aref *vfs-dlen* s) (+ (wrap 32 off) k)))
              host-file-eio)
            (let ((k (min n (- vfs-data-max (wrap 32 off)))))
              (declare (type u32 k))
              (dotimes (i k) (setf (aref *vfs-data* (+ (* s vfs-data-max) (wrap 32 off) i)) (wrap 8 (mem-read 8 (+ ea i)))))
              (when (> (+ (wrap 32 off) k) (aref *vfs-dlen* s))
                (setf (aref *vfs-dlen* s) (+ (wrap 32 off) k)))
              (the s64 k))))))

(core:defhost-body lib:host-file-replace (path len ea n)
  (if (= *fault-replace-lv2* 1)
      -3
      (let ((s (vfs-alloc path len)))
        (declare (type u32 s))
        (if (= s vfs-max)
            -1
            (progn (setf (aref *vfs-dlen* s) (min n vfs-data-max))
                   (dotimes (i (aref *vfs-dlen* s)) (setf (aref *vfs-data* (+ (* s vfs-data-max) i)) (wrap 8 (mem-read 8 (+ ea i)))))
                   0)))))

(core:defhost-body lib:host-user-dir (which ea max)
  (progn ea max
         (if (and (= which user-settings) (= *fault-user-dir-long* 1)) -2 -1)))

;;; ---- Test helpers ----
(defparameter *menu* (make-xmb))

(defun vfs-put-mem (p plen d dlen)
  (declare (type u32 p plen d dlen))
  (let ((s (vfs-alloc p plen)))
    (declare (type u32 s))
    (setf (aref *vfs-dlen* s) dlen)
    (dotimes (i dlen) (setf (aref *vfs-data* (+ (* s vfs-data-max) i)) (wrap 8 (mem-read 8 (+ d i))))))
  nil)

(defmacro vfs-put (path text)
  `(vfs-put-mem #x1000 (put-literal #x1000 ,path) #x1400 (put-literal #x1400 ,text)))

(defun vfs-size-of (p plen)
  (declare (type u32 p plen))
  (let ((s (vfs-find p plen)))
    (declare (type u32 s))
    (if (= s vfs-max) 99999 (aref *vfs-dlen* s))))

(defun vfs-show (label p plen)
  (declare (type string label) (type u32 p plen))
  (host-write-string label) (host-write-string ": ")
  (let ((s (vfs-find p plen)))
    (declare (type u32 s))
    (cond ((= s vfs-max) (host-write-string "<missing>"))
          ((= 0 (aref *vfs-dlen* s)) (host-write-string "<empty>"))
          (t (dotimes (i (aref *vfs-dlen* s))
               (let ((c (aref *vfs-data* (+ (* s vfs-data-max) i))))
                 (declare (type u8 c))
                 (if (= c 10) (host-write-string " | ") (host-write-char c)))))))
  (host-newline)
  nil)

(defun boot-menu (ui)
  (declare (type xmb ui))
  (stage-reset)
  (setq *save-end* save-fine *save-said* 0 *cut* 0 *cut-say* 0 *unsaved-say* 0 *beside-only* 0
        *start-err* start-ok *start-line* 0 *start-over* 0 *start-fallback* 0 *cnotes-n* 0 *cnotes-used* 0)
  (setq *log-at* 0 *names-at* 0 *games-at* 0)
  (setf (tb-at *items*) 0 (tb-at *rows*) 0 (ui-panel ui) 0 (ui-dialog ui) 0 (ui-ed-act ui) 0
        (ui-keys ui) 0 (ui-folders ui) 0 (ui-quit ui) 0 (ui-row ui) 1 (ui-status ui) 0)
  (dotimes (i 17) (setf (aref (ui-cursor ui) i) 1))
  (setq *line* (stage-alloc slot-size))
  (put-literal #x2000 "WORK")
  (put-literal #x3000 "WORK/case.cfg")
  (log-clear)
  (xmb-init ui #x2000 4 #x3000 13)
  nil)

(defun show-status (ui label)
  (declare (type xmb ui) (type string label))
  (host-write-string label) (host-write-string ": status=") (host-write-udec (ui-status ui))
  (when (= 30 (ui-status ui))
    (host-write-string " \"") (write-text (slot-address ui 30)) (host-write-string "\""))
  (when (> (log-kept) 0)
    (host-write-string " log=\"") (write-text (log-row (- (log-kept) 1))) (host-write-string "\""))
  (host-newline)
  nil)

(defun test-read-errors (ui)
  "Case A (#4382): transient read error during save and config-again, plus host-file-size < 0"
  (declare (type xmb ui))
  (host-write-string "== #4382 read errors") (host-newline)
  (vfs-reset)
  (vfs-put "WORK/case.cfg" "games.0=WORK/g1
jobs=4
ui.theme=Forest
opt.ps1.hle.--bios=/a/bios.bin
")
  (boot-menu ui)
  ;; 1. host-file-size returning -1 must give host-file-eio, NOT host-file-enoent (-1)
  (setq *fault-size-neg* 1)
  (let ((r (config-read ui (slot-address ui 1) 13)))
    (declare (type s32 r))
    (setq *fault-size-neg* 0)
    (when (/= r host-file-eio) (error "config-read returned ~D instead of host-file-eio when size=-1" r))
    (host-write-string "size_neg_err: eio") (host-newline))
  ;; 2. Another program edits ui.theme=Sunset, then a transient read error hits on save
  (vfs-put "WORK/case.cfg" "games.0=WORK/g1
jobs=4
ui.theme=Sunset
opt.ps1.hle.--bios=/a/bios.bin
")
  (setq *fault-read-fail* 1)
  (let ((kept (keep-as ui "jobs" "5")))
    (declare (type u32 kept))
    (lists-make ui)
    (when (/= kept 0) (error "keep-as must fail (0) on read error, got ~D" kept))
    (when (/= *cut* 0) (error "read error must not set *cut*"))
    (when (/= (vfs-size-of #x1000 (put-literal #x1000 "WORK/case.cfg.was")) 99999)
      (error "read error must not create .was"))
    (host-write-string "try1_kept: ") (host-write-udec kept)
    (host-write-string " save_end=") (host-write-udec *save-end*) (host-newline)
    (show-status ui "try1")
    (vfs-show "try1_disk" #x1000 (put-literal #x1000 "WORK/case.cfg")))
  ;; 3. Short read during config-again must also refuse without cutting or overwriting
  (setq *fault-read-short* 10)
  (setf (ui-status ui) 0)
  (config-again ui)
  (lists-make ui)
  (when (/= *cut* 0) (error "short read must not set *cut*"))
  (show-status ui "short_again")
  (vfs-show "short_disk" #x1000 (put-literal #x1000 "WORK/case.cfg"))
  ;; 4. Second try: read error is gone -> save succeeds and merges ui.theme=Sunset with jobs=5
  (setf (ui-status ui) 0)
  (let ((kept (keep-as ui "jobs" "5")))
    (declare (type u32 kept))
    (lists-make ui)
    (when (/= kept 1) (error "retry after transient read error must succeed, got ~D" kept))
    (host-write-string "try2_kept: ") (host-write-udec kept)
    (host-write-string " save_end=") (host-write-udec *save-end*) (host-newline)
    (vfs-show "try2_disk" #x1000 (put-literal #x1000 "WORK/case.cfg")))
  ;; 5. Startup read error: ui-writable=0, save refused, on-disk file stays intact
  (setq *fault-read-fail* 1)
  (boot-menu ui)
  (when (/= (ui-writable ui) 0) (error "startup read error must leave ui-writable=0"))
  (let ((kept (keep-as ui "jobs" "9")))
    (declare (type u32 kept))
    (when (/= kept 0) (error "save after startup read error must fail"))
    (show-status ui "startup_unread")
    (vfs-show "startup_disk" #x1000 (put-literal #x1000 "WORK/case.cfg")))
  nil)

(defun test-lv2-full-disk (ui)
  "Case B (#4383): LV2 host-file-replace=-3, disk fills between the two writes, stays full through
   config-again, another save attempt, and the next menu start (config-load), then recovers."
  (declare (type xmb ui))
  (host-write-string "== #4383 lv2 full disk") (host-newline)
  (vfs-reset)
  (setq *fault-replace-lv2* 1)
  (vfs-put "WORK/case.cfg" "games.0=WORK/g1
jobs=4
ui.theme=Forest
opt.ps1.hle.--bios=/a/bios.bin
")
  (boot-menu ui)
  ;; 1. Disk fills BETWEEN write #1 (.new succeeds whole) and write #2 (case.cfg cut at 6 bytes)
  (setq *fault-write-countdown* 1 *fault-write-partial* 6 *fault-write-fail* 0)
  (let ((kept (keep-as ui "jobs" "5")))
    (declare (type u32 kept))
    (lists-make ui)
    (when (/= kept 1) (error "first save should count as done because .new is whole"))
    (host-write-string "step1_kept: ") (host-write-udec kept) (host-newline)
    (vfs-show "step1_cfg" #x1000 (put-literal #x1000 "WORK/case.cfg"))
    (vfs-show "step1_new" #x1000 (put-literal #x1000 "WORK/case.cfg.new")))
  ;; 2. Disk STAYS full: menu stays open and calls config-again -> .new MUST stay whole and untouched!
  (setf (ui-status ui) 0)
  (config-again ui)
  (lists-make ui)
  (when (= 0 (vfs-size-of #x1000 (put-literal #x1000 "WORK/case.cfg.new")))
    (error ".new was emptied by config-again while disk was still full!"))
  (when (/= *cut* 0) (error "LV2 full disk must not blame another program (*cut*)"))
  (show-status ui "step2_again")
  (vfs-show "step2_new" #x1000 (put-literal #x1000 "WORK/case.cfg.new"))
  ;; 3. Disk STAYS full: user tries another change -> rejected, memory reverted, .new STILL whole!
  (setf (ui-status ui) 0)
  (let ((kept (keep-as ui "jobs" "6")))
    (declare (type u32 kept))
    (lists-make ui)
    (when (/= kept 0) (error "save while disk stays full must fail"))
    (when (= 0 (vfs-size-of #x1000 (put-literal #x1000 "WORK/case.cfg.new")))
      (error ".new was emptied by keep-as while disk was still full!"))
    (show-status ui "step3_keep")
    (vfs-show "step3_new" #x1000 (put-literal #x1000 "WORK/case.cfg.new")))
  ;; 4. Disk STAYS full through the NEXT MENU START (config-load):
  ;;    recovers all 4 settings + jobs=5 from .new, tries to rewrite case.cfg, fails, leaves .new WHOLE,
  ;;    and tells the user what happened!
  (boot-menu ui)
  (when (/= (ui-keys ui) 4) (error "next start must recover all 4 settings from .new, got ~D" (ui-keys ui)))
  (when (= 0 (vfs-size-of #x1000 (put-literal #x1000 "WORK/case.cfg.new")))
    (error ".new was emptied by config-load on next start while disk was still full!"))
  (host-write-string "step4_keys: ") (host-write-udec (ui-keys ui))
  (host-write-string " jobs=") (write-text (setting-of ui "jobs")) (host-newline)
  (show-status ui "step4_restart_full")
  (vfs-show "step4_new" #x1000 (put-literal #x1000 "WORK/case.cfg.new"))
  ;; 4b. Read error on .new at startup while case.cfg is cut ("games."):
  ;;     must NOT fall through to case.cfg with ui-writable=1 and overwrite .new!
  (setq *fault-read-fail* 1)
  (boot-menu ui)
  (when (/= (ui-writable ui) 0)
    (error "read error on .new must leave ui-writable=0 instead of falling through to cut case.cfg"))
  (let ((kept (keep-as ui "jobs" "8")))
    (declare (type u32 kept))
    (when (/= kept 0) (error "save after .new read error must fail"))
    (when (= 0 (vfs-size-of #x1000 (put-literal #x1000 "WORK/case.cfg.new")))
      (error ".new was lost after .new read error at startup!"))
    (show-status ui "step4b_new_eio")
    (vfs-show "step4b_new" #x1000 (put-literal #x1000 "WORK/case.cfg.new")))
  ;; 5. Disk finally has room again: next start writes case.cfg whole and clears .new!
  (setq *fault-write-fail* 0)
  (boot-menu ui)
  (when (/= (ui-keys ui) 4) (error "recovery start must keep all 4 settings"))
  (when (/= 0 (vfs-size-of #x1000 (put-literal #x1000 "WORK/case.cfg.new")))
    (error ".new should be cleared once case.cfg is whole again"))
  (host-write-string "step5_keys: ") (host-write-udec (ui-keys ui))
  (host-write-string " jobs=") (write-text (setting-of ui "jobs")) (host-newline)
  (vfs-show "step5_cfg" #x1000 (put-literal #x1000 "WORK/case.cfg"))
  (vfs-show "step5_new" #x1000 (put-literal #x1000 "WORK/case.cfg.new"))
  nil)

(defun test-4267 (ui)
  "Case C (#4267): named startup refusal reasons (line + limit), preserving lines without '=' across
   saves/merges, and reporting fallback to xspe.conf when the user settings folder exceeds 1008 bytes."
  (declare (type xmb ui))
  (host-write-string "== #4267 refusal reasons, notes, fallback") (host-newline)
  ;; 1. Refusal on line 2 starting with '='
  (vfs-reset)
  (vfs-put "WORK/case.cfg" "jobs=4
=bad
")
  (boot-menu ui)
  (when (/= (ui-writable ui) 0) (error "line starting with '=' must be refused"))
  (show-status ui "refuse_odd_start")
  (keep-as ui "jobs" "5")
  (show-status ui "refuse_odd_save")
  ;; 2. Refusal on line 2 with a 1050-byte value (limit 1023)
  (vfs-reset)
  (let ((s (vfs-alloc #x1000 (put-literal #x1000 "WORK/case.cfg"))) (pos 0))
    (declare (type u32 s pos))
    (let ((hdr (put-literal #x1400 "jobs=4
long=")))
      (declare (type u32 hdr))
      (dotimes (i hdr) (setf (aref *vfs-data* (+ (* s vfs-data-max) pos)) (wrap 8 (mem-read 8 (+ #x1400 i)))) (setq pos (+ pos 1))))
    (dotimes (i 1050) (setf (aref *vfs-data* (+ (* s vfs-data-max) pos)) 97) (setq pos (+ pos 1)))
    (setf (aref *vfs-data* (+ (* s vfs-data-max) pos)) 10)
    (setf (aref *vfs-dlen* s) (+ pos 1)))
  (boot-menu ui)
  (when (/= (ui-writable ui) 0) (error "1050-byte value must be refused"))
  (show-status ui "refuse_long_start")
  ;; 3. Refusal on line 257 (past 256 settings)
  (vfs-reset)
  (let ((s (vfs-alloc #x1000 (put-literal #x1000 "WORK/case.cfg"))) (pos 0))
    (declare (type u32 s pos))
    (dotimes (i 257)
      (setf (aref *vfs-data* (+ (* s vfs-data-max) pos)) 107) (setq pos (+ pos 1))
      (setf (aref *vfs-data* (+ (* s vfs-data-max) pos)) (+ 48 (mod (floor i 100) 10))) (setq pos (+ pos 1))
      (setf (aref *vfs-data* (+ (* s vfs-data-max) pos)) (+ 48 (mod (floor i 10) 10))) (setq pos (+ pos 1))
      (setf (aref *vfs-data* (+ (* s vfs-data-max) pos)) (+ 48 (mod i 10))) (setq pos (+ pos 1))
      (setf (aref *vfs-data* (+ (* s vfs-data-max) pos)) 61) (setq pos (+ pos 1))
      (setf (aref *vfs-data* (+ (* s vfs-data-max) pos)) 49) (setq pos (+ pos 1))
      (setf (aref *vfs-data* (+ (* s vfs-data-max) pos)) 10) (setq pos (+ pos 1)))
    (setf (aref *vfs-dlen* s) pos))
  (boot-menu ui)
  (when (/= (ui-writable ui) 0) (error "257 settings must be refused"))
  (show-status ui "refuse_many_start")
  ;; 4. Lines without '=' preserved across save (including comment above migrated games=, blank line, trailing note)
  (vfs-reset)
  (vfs-put "WORK/case.cfg" "# my folders
games=WORK/g1

# jobs comment
jobs=4
# trailing note
")
  (boot-menu ui)
  (when (/= (ui-keys ui) 2) (error "notes must not count as settings, got ~D" (ui-keys ui)))
  (let ((kept (keep-as ui "jobs" "7")))
    (declare (type u32 kept))
    (when (/= kept 1) (error "save with notes must succeed"))
    (vfs-show "notes_after_save" #x1000 (put-literal #x1000 "WORK/case.cfg")))
  ;; 4b. External edit adds a new comment and another setting; local key deletion keeps its note
  (vfs-put "WORK/case.cfg" "# my folders
games.0=WORK/g1

# jobs comment
jobs=7
# external note
ui.theme=Sunset
# trailing note
")
  (label-at ui 3 "jobs")
  (when (/= 1 (setting-keep ui 0)) (error "delete key with notes must succeed"))
  (vfs-show "notes_after_merge_drop" #x1000 (put-literal #x1000 "WORK/case.cfg"))
  ;; 4c. LV2 .new recovery keeps user notes and strips the internal #whole trailer
  (vfs-reset)
  (setq *fault-replace-lv2* 1)
  (vfs-put "WORK/case.cfg" "cut")
  (vfs-put "WORK/case.cfg.new" "# keep me
jobs=4
#whole
")
  (boot-menu ui)
  (when (/= (ui-keys ui) 1) (error "LV2 .new recovery with note must load 1 setting"))
  (vfs-show "notes_lv2_recovered" #x1000 (put-literal #x1000 "WORK/case.cfg"))
  ;; 5. Fallback to xspe.conf when user settings folder path > 1008 bytes is reported
  (vfs-reset)
  (setq *fault-user-dir-long* 1)
  (stage-reset)
  (setq *save-end* save-fine *save-said* 0 *cut* 0 *cut-say* 0 *unsaved-say* 0 *beside-only* 0
        *start-err* start-ok *start-line* 0 *start-over* 0 *start-fallback* 0 *cnotes-n* 0 *cnotes-used* 0)
  (setq *log-at* 0 *names-at* 0 *games-at* 0)
  (setf (tb-at *items*) 0 (tb-at *rows*) 0 (ui-panel ui) 0 (ui-dialog ui) 0 (ui-ed-act ui) 0
        (ui-keys ui) 0 (ui-folders ui) 0 (ui-quit ui) 0 (ui-row ui) 1 (ui-status ui) 0)
  (dotimes (i 17) (setf (aref (ui-cursor ui) i) 1))
  (setq *line* (stage-alloc slot-size))
  (put-literal #x2000 "WORK")
  (log-clear)
  (xmb-start ui #x2000 4 #x3000 -1)
  (host-write-string "fallback_conf: ") (write-text (slot-address ui 1)) (host-newline)
  (show-status ui "fallback_long_dir")
  nil)

(define-entry main "main" ()
  (setq *system* (system-number "unix"))
  (test-read-errors *menu*)
  (test-lv2-full-disk *menu*)
  (test-4267 *menu*)
  0)

#-ctil (main)
