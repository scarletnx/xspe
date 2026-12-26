;; Regression tests for the extended LV2 syscalls and PRX HLE modules:
;; avconf, userinfo, csync (barrier/rwm/queue), audio 6ch, mediaext, l10n,
;; rtc (RFC 2822 & 64-bit wrap), fs (IoBuffer/mapped_allocate), pad, prx4user
;; (mempool overflow & printf precision/sign), sysmodule internal IDs, game
;; boot info, np cmp, lwmutex unlock2, and mmapper unmapped attribute check.

(in-package :sys.ps3.lv2)

(hle-reset)
(defparameter *m* #x00400000)

(defun f32-arg (cpu i x)
  (setf (aref (ppu-fpr cpu) i) (f64-bits (float x 1d0))))

;;; ---- avconf: cellVideoOutConvertCursorColor (7-arg + float GPR skip) & DeviceInfo2 ----
(let ((cpu (make-cpu)) (av (hle-module "cellSysutilAvconfExt"))
      (src (+ *m* #x100)) (dst (+ *m* #x200)) (info2 (+ *m* #x300)))
  (mem-write 32 src #x11223344)
  (mem-write 32 (+ src 4) #x55667788)
  (mem-write 32 dst #xAAAAAAAA)
  (mem-write 32 (+ dst 4) #xBBBBBBBB)
  (mem-write 32 (+ dst 8) #xDEADBEEF) ; canary past 2 pixels (8 bytes)
  (f32-arg cpu 1 1.0)
  ;; PPC64 ELF ABI 3.2.3: gamma (f32, arg 3) uses f1 AND skips r5!
  ;; r3=video-out(0), r4=disp-fmt(0), r5=skipped(#xBAD00005), r6=src-fmt(0), r7=src, r8=dst, r9=num(2)
  (call cpu av (nid "cellVideoOutConvertCursorColor") 0 0 #xBAD00005 0 src dst 2)
  (check "cursor color 7-arg copy (float skips r5)"
         (list (r3 cpu) (mem-read 32 dst) (mem-read 32 (+ dst 4)) (mem-read 32 (+ dst 8)))
         (list cell_ok #x11223344 #x55667788 #xDEADBEEF))
  (call cpu av (nid "cellVideoOutConvertCursorColor") 0 0 #xBAD00005 0 0 dst 2)
  (check "cursor color null src" (r3 cpu) cell_video_out_error_illegal_parameter)
  (call cpu av (nid "cellVideoOutConvertCursorColor") 0 0 #xBAD00005 0 src dst #xFFFFFFFF)
  (check "cursor color negative num" (r3 cpu) cell_video_out_error_parameter_out_of_range)

  ;; CellAudioOutDeviceInfo2 is 224 bytes (modes at +96, SoundMode2 fs is u16 at +2)
  (guest-fill info2 228 #xEE)
  (call cpu av (nid "cellAudioOutGetDeviceInfo2") 0 0 info2)
  (check "audio out device info2"
         (list (r3 cpu)
               (guest-ref cell-audio-out-device-info2 port-type info2)
               (guest-ref cell-audio-out-device-info2 available-mode-count info2)
               (guest-ref cell-audio-out-device-info2 state info2)
               (mem-read 8 (+ info2 96 1))   ; first mode channel = 8
               (mem-read 16 (+ info2 96 2))  ; first mode fs (u16) = 4
               (mem-read 32 (+ info2 220))   ; zeroed tail inside 224B
               (mem-read 32 (+ info2 224)))  ; canary past 224B untouched
         (list cell_ok cell_audio_out_port_hdmi 3 cell_audio_out_device_state_available
               8 cell_audio_out_fs_48khz 0 #xEEEEEEEE)))

;;; ---- userinfo: 68-byte CellUserInfoUserStat & CheckCallback delivery (r3=0 direct) ----
(let ((cpu (make-cpu :lr #x55550 :sp #xD0010000))
      (ui (hle-module "cellUserInfo"))
      (su (hle-module "cellSysutil"))
      (stat (+ *m* #x500)) (set-list (+ *m* #x600)) (opd (+ *m* #x640)))
  (mem-write 32 opd #x60000)       ; callback entry
  (mem-write 32 (+ opd 4) #x70000) ; callback TOC
  (call cpu ui (nid "cellUserInfoGetStat") 1 stat)
  (check "userinfo get stat"
         (list (r3 cpu) (mem-read 32 stat) (peek-string (+ stat 4) 4) (mem-read 32 (+ stat 64)))
         (list cell_ok 1 "User" 0))
  (call cpu ui (nid "cellUserInfoSelectUser_SetList") set-list opd 0 #x1234)
  (check "userinfo select queues callback and returns CELL_OK"
         (list (r3 cpu) (ppu-npc cpu))
         (list cell_ok #x55550))
  (let ((cb-thunk (hle-thunk-address (hle-index "cellSysutil" "cellSysutilCheckCallback"))))
    (call cpu su (nid "cellSysutilCheckCallback"))
    (let ((res-val (ldb (byte 32 0) (aref (ppu-gpr cpu) 3)))
          (stat-ea (ldb (byte 32 0) (aref (ppu-gpr cpu) 4)))
          (udata (ldb (byte 32 0) (aref (ppu-gpr cpu) 5))))
      (check "userinfo CheckCallback delivers r3=0 direct + 68B stat"
             (list (ppu-npc cpu) (ppu-lr cpu) res-val
                   (mem-read 32 stat-ea) (peek-string (+ stat-ea 4) 4) (mem-read 32 (+ stat-ea 64))
                   udata)
             (list #x60000 cb-thunk 0 1 "User" 0 #x1234)))
    ;; callback returns to CheckCallback thunk: must unwind to caller LR and return CELL_OK
    (setf (ppu-lr cpu) cb-thunk (aref (ppu-gpr cpu) 3) 0 (aref (ppu-gpr cpu) 4) #xCAFE)
    (hle-call cpu su (nid "cellSysutilCheckCallback"))
    (check "userinfo CheckCallback returns CELL_OK to caller"
           (list (ppu-npc cpu) (ppu-lr cpu) (r3 cpu))
           (list #x55550 #x55550 cell_ok))))

;;; ---- csync: Barrier (#x8000 state machine), RWM (128B align/size), Queue (1-arg Size) ----
(let ((sy (hle-module "cellSync"))
      (bar (+ *m* #x800)) (rwm (+ *m* #x820))
      (rwm-buf16 (+ *m* #x850))  ; 16B-aligned, NOT 128B-aligned
      (rwm-buf128 (+ *m* #x880)) ; 128B-aligned
      (rwm-in (+ *m* #x900)) (rwm-out (+ *m* #x980))
      (q (+ *m* #xA00)) (qbuf (+ *m* #xA40)) (qin (+ *m* #xB00)) (qout (+ *m* #xB40)))
  (setq *thr-current* 0)
  (let ((cpu (thr-cpu 0)))
    (setf (aref *thr-state* 0) thread-ready (ppu-pc cpu) #x10000 (ppu-lr cpu) #x20000)
    ;; Barrier: 2 notifies -> #x8002, 2 waits -> #x8001 -> 0, then next cycle works
    (call cpu sy (nid "cellSyncBarrierInitialize") bar 2)
    (check "barrier init" (r3 cpu) cell_ok)
    (call cpu sy (nid "cellSyncBarrierTryWait") bar)
    (check "barrier wait before notify is BUSY" (r3 cpu) cell_sync_error_busy)
    (call cpu sy (nid "cellSyncBarrierTryNotify") bar)
    (let ((r1 (r3 cpu)))
      (call cpu sy (nid "cellSyncBarrierTryWait") bar)
      (let ((w0 (r3 cpu)))
        (call cpu sy (nid "cellSyncBarrierTryNotify") bar)
        (let ((r2 (r3 cpu)) (word-rel (mem-read 32 bar)))
          (call cpu sy (nid "cellSyncBarrierTryNotify") bar)
          (check "barrier 2-notify release state"
                 (list r1 w0 r2 word-rel (r3 cpu))
                 (list cell_ok cell_sync_error_busy cell_ok #x80020002 cell_sync_error_busy)))))
    (call cpu sy (nid "cellSyncBarrierTryWait") bar)
    (let ((wa (r3 cpu)) (word-mid (mem-read 32 bar)))
      (call cpu sy (nid "cellSyncBarrierTryNotify") bar)
      (let ((nmid (r3 cpu)))
        (call cpu sy (nid "cellSyncBarrierTryWait") bar)
        (let ((wb (r3 cpu)) (word-end (mem-read 32 bar)))
          (call cpu sy (nid "cellSyncBarrierTryWait") bar)
          (let ((wc (r3 cpu)))
            (call cpu sy (nid "cellSyncBarrierTryNotify") bar)
            (check "barrier 2-wait release + next cycle"
                   (list wa word-mid nmid wb word-end wc (r3 cpu))
                   (list cell_ok #x80010002 cell_sync_error_busy cell_ok #x00000002
                         cell_sync_error_busy cell_ok))))))

    ;; RWM: 128B buffer alignment & 128B size multiple required, 64-bit BE EA at +8
    (call cpu sy (nid "cellSyncRwmInitialize") rwm rwm-buf16 128)
    (check "rwm non-128B buffer -> ALIGN" (r3 cpu) cell_sync_error_align)
    (call cpu sy (nid "cellSyncRwmInitialize") rwm rwm-buf128 16)
    (check "rwm non-128B size -> INVAL" (r3 cpu) cell_sync_error_inval)
    (call cpu sy (nid "cellSyncRwmInitialize") rwm rwm-buf128 128)
    (check "rwm 128B-aligned init + 64-bit BE EA"
           (list (r3 cpu) (mem-read 32 (+ rwm 8)) (mem-read 32 (+ rwm 12)) (mem-read 64 (+ rwm 8)))
           (list cell_ok 0 rwm-buf128 rwm-buf128))
    (mem-write 64 rwm-in #x0123456789ABCDEF)
    (call cpu sy (nid "cellSyncRwmTryWrite") rwm rwm-in)
    (call cpu sy (nid "cellSyncRwmTryRead") rwm rwm-out)
    (check "rwm write/read round-trip"
           (list (r3 cpu) (mem-read 64 rwm-out))
           (list cell_ok #x0123456789ABCDEF))

    ;; Queue: 64-bit BE EA at +16, atomic 64-bit ctrl at +0, 1-arg cellSyncQueueSize
    (call cpu sy (nid "cellSyncQueueInitialize") q qbuf 16 4)
    (check "queue init + 64-bit BE EA"
           (list (r3 cpu) (mem-read 32 (+ q 16)) (mem-read 32 (+ q 20)) (mem-read 64 (+ q 16)))
           (list cell_ok 0 qbuf qbuf))
    (mem-write 64 qin #xFEDCBA9876543210)
    (call cpu sy (nid "cellSyncQueueTryPush") q qin)
    (check "queue push" (r3 cpu) cell_ok)
    ;; Pass poison in r4 to prove 1-arg cellSyncQueueSize does NOT dereference r4
    (call cpu sy (nid "cellSyncQueueSize") q #xBAD00004)
    (check "queue size 1-arg" (r3 cpu) 1)
    (call cpu sy (nid "cellSyncQueueTryPeek") q qout)
    (check "queue peek" (list (r3 cpu) (mem-read 64 qout)) (list cell_ok #xFEDCBA9876543210))
    (mem-write 64 qout 0)
    (call cpu sy (nid "cellSyncQueueTryPop") q qout)
    (call cpu sy (nid "cellSyncQueueSize") q #xBAD00004)
    (check "queue pop + size 0"
           (list (r3 cpu) (mem-read 64 qout))
           (list 0 #xFEDCBA9876543210))
    (call cpu sy (nid "cellSyncQueueTryPush") q qin)
    (call cpu sy (nid "cellSyncQueueClear") q)
    (call cpu sy (nid "cellSyncQueueSize") q #xBAD00004)
    (check "queue clear" (r3 cpu) 0)))

;;; ---- audio: cellAudioAdd6chData 3-arg ABI & (L,C,R,SL,SR,LFE) -> 8ch (0,2,1,4,5,3) ----
(let ((cpu (make-cpu)) (au (hle-module "cellAudio"))
      (param (+ *m* #xC00)) (portp (+ *m* #xC40)) (src (+ *m* #x1000)))
  (call cpu au (nid "cellAudioInit"))
  (mem-write 64 param 8)      ; 8ch port
  (mem-write 64 (+ param 8) 8) ; 8 blocks
  (mem-write 64 (+ param 16) 0)
  (mem-write 64 (+ param 24) (f64-bits 1.0d0))
  (call cpu au (nid "cellAudioPortOpen") param portp)
  (let ((port (mem-read 32 portp)))
    (call cpu au (nid "cellAudioPortStart") port)
    (guest-fill src (* 256 6 4) 0)
    ;; Frame 0: L=1, C=2, R=3, SL=4, SR=5, LFE=6
    (dotimes (c 6) (mem-write 32 (+ src (* 4 c)) (f32-bits (float (+ c 1) 1.0))))
    (f32-arg cpu 1 1.0)
    (call cpu au (nid "cellAudioAdd6chData") port src #xBADCAFE)
    (let ((dst (audio-block-addr port)))
      (check "audio add 6ch remap (0 2 1 4 5 3)"
             (list (r3 cpu)
                   (bits-f32 (mem-read 32 (+ dst 0)))   ; L = 1.0
                   (bits-f32 (mem-read 32 (+ dst 4)))   ; R = 3.0
                   (bits-f32 (mem-read 32 (+ dst 8)))   ; C = 2.0
                   (bits-f32 (mem-read 32 (+ dst 12)))  ; LFE = 6.0
                   (bits-f32 (mem-read 32 (+ dst 16)))  ; SL = 4.0
                   (bits-f32 (mem-read 32 (+ dst 20)))  ; SR = 5.0
                   (bits-f32 (mem-read 32 (+ dst 24)))  ; BL = 0.0
                   (bits-f32 (mem-read 32 (+ dst 28)))) ; BR = 0.0
             (list cell_ok 1.0 3.0 2.0 6.0 4.0 5.0 0.0 0.0)))))

;;; ---- mediaext: STOP=0, DecodeRead -> NO_LPCM_DATA, SearchStart 4/7-arg signatures ----
(let ((cpu (make-cpu))
      (mu (hle-module "cellMusicUtility"))
      (md (hle-module "cellMusicDecodeUtility"))
      (sr (hle-module "cellSearchUtility"))
      (buf (+ *m* #x3000)) (rsz (+ *m* #x3040)) (pos (+ *m* #x3048)) (st (+ *m* #x3050)))
  (call cpu mu (nid "cellMusicInitialize") 0 0 0 0 0)
  (mem-write 32 st 99)
  (call cpu mu (nid "cellMusicGetPlaybackStatus") st)
  (check "music playback status STOP=0" (list (r3 cpu) (mem-read 32 st)) (list cell_ok 0))
  (mem-write 64 rsz #x1122334455667788)
  (mem-write 32 pos #x99AABBCC)
  (call cpu md (nid "cellMusicDecodeRead") buf 0 1024 rsz pos)
  (check "music decode read uninit leaves outputs untouched"
         (list (r3 cpu) (mem-read 64 rsz) (mem-read 32 pos))
         (list cell_music_decode_error_not_initialized #x1122334455667788 #x99AABBCC))
  (call cpu md (nid "cellMusicDecodeInitialize") 0 0 0 0 0)
  (call cpu md (nid "cellMusicDecodeRead") buf 0 1024 rsz pos)
  (check "music decode read -> NO_LPCM_DATA + 64-bit 0"
         (list (r3 cpu) (mem-read 64 rsz) (mem-read 32 pos))
         (list cell_music_decode_error_no_lpcm_data 0 0))
  ;; Search: uninit error code, 4-arg ContentSearch (sortKey + sortOrder), 7-arg SceneSearch
  (call cpu sr (nid "cellSearchStartContentSearch") 0 0 1 pos)
  (check "search uninit error code" (r3 cpu) cell_search_error_not_initialized)
  (call cpu sr (nid "cellSearchInitialize") 0 0 0 0)
  (call cpu sr (nid "cellSearchStartContentSearch") 0 0 1 pos)
  (check "search content 4-arg does not deref sortOrder" (r3 cpu) cell_search_error_not_found)
  (call cpu sr (nid "cellSearchStartSceneSearch") 0 0 #xBAD00005 0 0 1 pos)
  (check "search scene 7-arg does not clobber tags" (r3 cpu) cell_search_error_not_found))

;;; ---- l10n: 6-arg L10nConvertStr, 0..3 codes, (src<<16)|dst, error remaining, UTF32->UCS2 ----
(let ((cpu (make-cpu)) (ln (hle-module "cellL10n"))
      (src (+ *m* #x3100)) (dst (+ *m* #x3140)) (slen (+ *m* #x3180)) (dlen (+ *m* #x3184)))
  ;; Overlong UTF-8 (C0 AF) rejected
  (mem-write 8 src #xC0) (mem-write 8 (+ src 1) #xAF)
  (call cpu ln (nid "UTF8toUTF32") src dst)
  (check "l10n overlong utf8 rejected" (r3 cpu) 0)
  ;; Unpaired high surrogate (D800 0041) rejected without underflow; remaining units written
  (mem-write 16 src #xD800) (mem-write 16 (+ src 2) #x0041)
  (call cpu ln (nid "UTF16toUTF32") src dst)
  (check "l10n unpaired high surrogate rejected" (r3 cpu) 0)
  (mem-write 32 slen 2) (mem-write 32 dlen 4)
  (call cpu ln (nid "UTF16stoUTF32s") src slen dst dlen)
  (check "l10n UTF16stoUTF32s unpaired high -> illegal (1) + remaining"
         (list (r3 cpu) (mem-read 32 slen) (mem-read 32 dlen))
         (list 1 2 0))
  ;; UTF32stoUCS2s rejects > 0xFFFF and writes remaining source units
  (mem-write 32 src #x0041) (mem-write 32 (+ src 4) #x1F600) (mem-write 32 (+ src 8) #x0042)
  (mem-write 32 slen 3) (mem-write 32 dlen 4)
  (call cpu ln (nid "UTF32stoUCS2s") src slen dst dlen)
  (check "l10n UTF32stoUCS2s > 0xFFFF -> illegal (1) + 2 remaining"
         (list (r3 cpu) (mem-read 32 slen) (mem-read 32 dlen) (mem-read 16 dst))
         (list 1 2 1 #x0041))
  ;; Valid surrogate pair U+1F600 (D83D DE00) -> 4-byte UTF-8 F0 9F 98 80
  (mem-write 16 src #xD83D) (mem-write 16 (+ src 2) #xDE00)
  (call cpu ln (nid "UTF16toUTF8") src dst dlen)
  (check "l10n surrogate pair UTF16->UTF8"
         (list (r3 cpu) (mem-read 32 dlen) (mem-read 32 dst))
         (list 2 4 #xF09F9880))
  ;; Converter handle packs (src << 16) | dst
  (call cpu ln (nid "l10n_get_converter") l10n-code-utf32 l10n-code-ucs2)
  (check "l10n handle (src<<16)|dst" (r3 cpu) #x00020003)
  (call cpu ln (nid "l10n_get_converter") l10n-code-utf8 l10n-code-utf16)
  (let ((cd (r3 cpu)))
    (mem-write 32 src #xF09F9880)
    (call cpu ln (nid "l10n_convert") cd src dst dlen)
    (check "l10n_convert 4-byte UTF-8 -> surrogate UTF-16"
           (list (r3 cpu) (mem-read 32 dlen) (mem-read 16 dst) (mem-read 16 (+ dst 2)))
           (list 4 2 #xD83D #xDE00)))
  ;; 6-arg L10nConvertStr(src_code, src, src_len*, dst_code, dst, dst_len*)
  (poke-string src "hello")
  (mem-write 32 slen 5) (mem-write 32 dlen 10)
  (guest-fill dst 16 0)
  (call cpu ln (nid "L10nConvertStr") l10n-code-utf8 src slen l10n-code-utf16 dst dlen)
  (check "l10n 6-arg L10nConvertStr UTF-8 -> UTF-16"
         (list (r3 cpu) (mem-read 32 slen) (mem-read 32 dlen)
               (mem-read 16 dst) (mem-read 16 (+ dst 8)))
         (list 0 5 5 (char-code #\h) (char-code #\o))))

;;; ---- rtc: RFC 2822, TickAdd wrap64, SetConf args 3/4, SystemTime 2000 epoch ----
(let ((cpu (make-cpu)) (rtc (hle-module "cellRtc"))
      (tick (+ *m* #x3200)) (out (+ *m* #x3210)) (dt (+ *m* #x3220)) (buf (+ *m* #x3240)))
  (mem-write 64 tick rtc-unix-epoch) ; 1970-01-01 00:00:00 UTC (Thursday)
  (call cpu rtc (nid "cellRtcFormatRfc2822") buf tick 0)
  (check "rtc rfc2822 UTC"
         (list (r3 cpu) (peek-string buf 31))
         (list cell_ok "Thu, 01 Jan 1970 00:00:00 +0000"))
  (call cpu rtc (nid "cellRtcFormatRfc2822") buf tick (ldb (byte 32 0) -300))
  (check "rtc rfc2822 -0500"
         (list (r3 cpu) (peek-string buf 31))
         (list cell_ok "Wed, 31 Dec 1969 19:00:00 -0500"))
  ;; Large multiply must wrap cleanly in 64-bit without trapping
  (call cpu rtc (nid "cellRtcTickAddSeconds") out tick #x4000000000000000)
  (check "rtc tick add large seconds wraps" (r3 cpu) cell_ok)
  ;; SetConf takes tz/st in args 3 & 4
  (call cpu rtc (nid "cellRtcSetConf") 1 2 540 60)
  (check "rtc SetConf args 3 & 4" (list (r3 cpu) *lv2-timezone* *lv2-summertime*) (list cell_ok 540 60))
  (call cpu rtc (nid "cellRtcSetConf") 0 0 0 0)
  ;; SystemTime uses 2000-01-01 epoch
  (call cpu rtc (nid "cellRtcSetSystemTime") dt 0)
  (call cpu rtc (nid "cellRtcGetSystemTime") dt out)
  (check "rtc SystemTime 2000-01-01 epoch"
         (list (r3 cpu) (guest-ref cell-rtc-date-time year dt)
               (guest-ref cell-rtc-date-time month dt)
               (guest-ref cell-rtc-date-time day dt)
               (mem-read 64 out))
         (list cell_ok 2000 1 1 0)))

;;; ---- fs: cellFsSetIoBuffer (64KB=2, 1MB=4), mapped_allocate/free & SEEK_CUR ----
(ref-fs-put "/dev_hdd0/lv2ext_iobuf.bin" "0123456789abcdef0123456789abcdef")
(let ((cpu (make-cpu)) (fs (hle-module "sys_fs"))
      (path (+ *m* #x3300)) (fdp (+ *m* #x3340)) (out (+ *m* #x3348)) (img (+ *m* #x3360)))
  (poke-string path "/dev_hdd0/lv2ext_iobuf.bin")
  (sc cpu 801 path cell_fs_o_rdonly fdp 0 0 0)
  (let ((fd (mem-read 32 fdp)))
    (call cpu fs (nid "cellFsSetIoBuffer") fd #x10000 1 0 0)
    (check "fs set io buffer rejects 1" (r3 cpu) cell_einval)
    (call cpu fs (nid "cellFsSetIoBuffer") fd #x10000 2 0 0)
    (check "fs set io buffer accepts 64KB (2)" (r3 cpu) cell_ok)
    (call cpu fs (nid "cellFsSetIoBuffer") fd #x100000 4 0 0)
    (check "fs set io buffer accepts 1MB (4)" (r3 cpu) cell_ok)
    ;; >4GiB must fail with ENOMEM (not wrap u64->u32!)
    (sc cpu 845 fd #x100000000 out)
    (check "fs mapped allocate >4GiB -> ENOMEM" (r3 cpu) cell_enomem)
    (let ((free0 (user-memory-free)))
      (sc cpu 845 fd #x10000 out)
      (let ((a (mem-read 32 out)))
        (check "fs mapped allocate updates user-memory-free"
               (list (r3 cpu) (- free0 (user-memory-free)))
               (list cell_ok #x10000))
        (sc cpu 846 fd a)
        (check "fs mapped free delegates to sys_memory_free"
               (list (r3 cpu) (user-memory-free))
               (list cell_ok free0))))
    ;; sys_spu_image_open_by_fd preserves SEEK_CUR even on error
    (call cpu fs (nid "cellFsLseek") fd 7 cell_fs_seek_set out)
    (sc cpu 260 img fd 0)
    (call cpu fs (nid "cellFsLseek") fd 0 cell_fs_seek_cur out)
    (check "spu image open by fd preserves SEEK_CUR" (mem-read 64 out) 7)
    (sc cpu 804 fd)))

;;; ---- pad: 180-byte CellPadPeriphInfo & 32-byte CellPadFilterIIRSos ----
(let ((cpu (make-cpu)) (io (hle-module "sys_io"))
      (info (+ *m* #x3400)) (sos (+ *m* #x3500)))
  (call cpu io (nid "cellPadInit") 1)
  (guest-fill info 184 #xCC)
  (call cpu io (nid "cellPadPeriphGetInfo") info)
  (check "pad periph info zeroes 180B"
         (list (r3 cpu) (mem-read 32 info) (mem-read 32 (+ info 176)) (mem-read 32 (+ info 180)))
         (list cell_ok 1 0 #xCCCCCCCC))
  (guest-fill sos 48 #xDD)
  (call cpu io (nid "cellPadFilterIIRInit") sos #xFFFFFFFF)
  (check "pad filter iir cutoff < 0" (r3 cpu) cell_pad_error_invalid_parameter)
  (call cpu io (nid "cellPadFilterIIRInit") sos 2)
  (check "pad filter iir zeroes 32B only"
         (list (r3 cpu) (mem-read 32 (+ sos 28)) (mem-read 32 (+ sos 32)))
         (list cell_ok 0 #xDDDDDDDD)))

;;; ---- prx4user: mempool (chunk_size/block_size/align + blocking) & printf * / %f ----
(let ((prx (hle-module "sysPrxForUser"))
      (poolp (+ *m* #x3600)) (chunk (+ *m* #x10000))
      (fmt (+ *m* #x3620)) (buf (+ *m* #x3660)) (raw (+ *m* #x36A0)) (tail (+ *m* #x36C0)))
  (setq *thr-current* 0)
  (let ((cpu (thr-cpu 0)))
    (setf (aref *thr-state* 0) thread-ready (ppu-pc cpu) #x10000 (ppu-lr cpu) #x20000)
    ;; u64 chunk-size > 32-bit rejected
    (call cpu prx (nid "sys_mempool_create") poolp 0 #x100000000 64 16)
    (check "mempool u64 wrap rejected" (r3 cpu) cell_einval)
    ;; non-power-of-two alignment rejected
    (call cpu prx (nid "sys_mempool_create") poolp chunk #x10000 64 24)
    (check "mempool bad alignment rejected" (r3 cpu) cell_einval)
    ;; chunk of 0x10000 with 64-byte blocks: second block is at chunk+64 (inside chunk!)
    (call cpu prx (nid "sys_mempool_create") poolp chunk #x10000 64 64)
    (let ((p1 (mem-read 32 poolp)))
      (call cpu prx (nid "sys_mempool_try_allocate_block") p1)
      (let ((b1 (r3 cpu)))
        (call cpu prx (nid "sys_mempool_try_allocate_block") p1)
        (let ((b2 (r3 cpu)))
          (check "mempool 64B blocks inside 0x10000 chunk"
                 (list b1 b2)
                 (list chunk (+ chunk 64)))))
      (call cpu prx (nid "sys_mempool_destroy") p1))
    ;; 1-block pool exhaustion blocks allocate_block and wakes on free_block
    (call cpu prx (nid "sys_mempool_create") poolp chunk 64 64 16)
    (let ((p2 (mem-read 32 poolp)))
      (call cpu prx (nid "sys_mempool_allocate_block") p2)
      (let ((b1 (r3 cpu)))
        (call cpu prx (nid "sys_mempool_try_allocate_block") p2)
        (let ((try-empty (r3 cpu)))
          (call cpu prx (nid "sys_mempool_allocate_block") p2)
          (let ((blocked (list (aref *thr-state* 0) (aref *thr-wait* 0) (aref *thr-wobj* 0) (ppu-npc cpu))))
            (call cpu prx (nid "sys_mempool_free_block") p2 b1)
            (let ((woken (aref *thr-state* 0)))
              (call cpu prx (nid "sys_mempool_allocate_block") p2)
              (check "mempool empty blocks and free wakes"
                     (list b1 try-empty blocked woken (r3 cpu))
                     (list chunk 0 (list thread-waiting wait-retry p2 #x10000) thread-ready chunk))))))
      (call cpu prx (nid "sys_mempool_destroy") p2))
    ;; printf: space padding before '-', zero padding after '-'
    (poke-string fmt "%5d|%05d")
    (call cpu prx (nid "_sys_snprintf") buf 32 fmt (ldb (byte 64 0) -1) (ldb (byte 64 0) -1))
    (check "snprintf sign padding" (peek-string buf 11) "   -1|-0001")
    ;; printf: %.3s does not over-read non-NUL-terminated buffer
    (mem-write 32 raw #x41424344) ; "ABCD" without NUL
    (mem-write 32 (+ raw 4) #x45464748)
    (poke-string fmt "%.3s")
    (call cpu prx (nid "_sys_snprintf") buf 32 fmt raw)
    (check "snprintf %.3s precision" (list (r3 cpu) (peek-string buf 3)) (list 3 "ABC"))
    ;; printf: * width and %f consume args without desyncing trailing %s
    (poke-string fmt "%*d|%.2f|%s")
    (poke-string tail "ok")
    (f32-arg cpu 1 1.5)
    ;; direct varargs: r3=buf, r4=64, r5=fmt, r6=width(5), r7=val(42), r8=skipped-for-f1, r9=tail
    (call cpu prx (nid "_sys_snprintf") buf 64 fmt 5 42 #xBAD00008 tail)
    (check "snprintf * width + %.2f + %s"
           (list (r3 cpu) (peek-string buf 13))
           (list 13 "   42|1.50|ok"))))

;;; ---- sysutil: internal sysmodule IDs disjoint from public IDs ----
(let ((cpu (make-cpu)) (sm (hle-module "cellSysmodule")))
  (call cpu sm (nid "cellSysmoduleLoadModuleInternal") #x80000001)
  (call cpu sm (nid "cellSysmoduleIsLoaded") #x0001)
  (check "sysmodule internal does not collide with public" (r3 cpu) cell_sysmodule_error_unloaded)
  (call cpu sm (nid "cellSysmoduleUnloadModuleInternal") #x80000001)
  (check "sysmodule unload internal" (r3 cpu) cell_ok))

;;; ---- game: cellGameGetBootGameInfo, 1-arg GetHomePath, DeleteGameData -> NOTSUPPORTED ----
(let ((cpu (make-cpu)) (ge (hle-module "cellGameExec")) (gm (hle-module "cellGame"))
      (typep (+ *m* #x3700)) (dirp (+ *m* #x3710)) (bdir (+ *m* #x3740)) (hp (+ *m* #x3760)))
  (call cpu ge (nid "cellGameGetBootGameInfo") typep dirp 0)
  (check "boot game info disc" (list (r3 cpu) (mem-read 32 typep) (mem-read 8 dirp))
         (list cell_ok cell_game_gametype_disc 0))
  (poke-string bdir "NPUB99999")
  (hle-set-game-dir bdir 9)
  (call cpu ge (nid "cellGameGetBootGameInfo") typep dirp 0)
  (check "boot game info hdd" (list (r3 cpu) (mem-read 32 typep) (peek-string dirp 9))
         (list cell_ok cell_game_gametype_hdd "NPUB99999"))
  ;; 1-arg cellGameGetHomePath must not dereference r4
  (call cpu ge (nid "cellGameGetHomePath") hp #xBAD00004)
  (check "game get home path 1-arg"
         (list (r3 cpu) (peek-string hp 23))
         (list cell_ok "/dev_hdd0/home/00000001"))
  (call cpu gm (nid "cellGameDeleteGameData") bdir)
  (check "game delete data refused NOTSUPPORTED" (r3 cpu) cell_game_error_notsupported))

;;; ---- np: NO_EVENT=#x8002A66A, BandwidthTestGetStatus 0-arg, CmpNpId ----
(let ((cpu (make-cpu)) (np (hle-module "sceNp")) (npu (hle-module "sceNpUtil"))
      (id1 (+ *m* #x3800)) (id2 (+ *m* #x3840)) (ord (+ *m* #x3880)) (pool (+ *m* #x38C0)))
  (call cpu np (nid "sceNpInit") sce_np_min_pool_size pool)
  (call cpu np (nid "sceNpBasicGetEvent") 0 0 0 0)
  (check "np basic no event is 0x8002A66A" (r3 cpu) #x8002A66A)
  (call cpu npu (nid "sceNpUtilBandwidthTestGetStatus") #xBAD00003 #xBAD00004)
  (check "np bandwidth get status 0-arg offline" (r3 cpu) sce_np_error_offline)
  (guest-fill id1 36 0) (guest-fill id2 36 0)
  (poke-string id1 "Alice") (poke-string id2 "alice")
  (call cpu np (nid "sceNpUtilCmpNpId") id1 id2)
  (check "np cmp case-insensitive match" (r3 cpu) cell_ok)
  (poke-string id2 "Bob")
  (call cpu np (nid "sceNpUtilCmpNpId") id1 id2)
  (check "np cmp mismatch -> NOT_MATCH" (r3 cpu) sce_np_util_error_not_match)
  (call cpu np (nid "sceNpUtilCmpNpIdInOrder") id1 id2 ord)
  (check "np cmp in order" (list (r3 cpu) (sext 32 (mem-read 32 ord))) (list cell_ok -1)))

;;; ---- sync: _sys_lwmutex_unlock2 empty queue returns EBUSY without signaling ----
(let ((cpu (make-cpu)) (idp (+ *m* #x3900)) (ctl (+ *m* #x3910)))
  (sc cpu 95 idp sys_sync_priority ctl 0 0) ; _sys_lwmutex_create
  (let ((id (mem-read 32 idp)))
    (sc cpu 117 id) ; _sys_lwmutex_unlock2
    (check "lwmutex unlock2 empty -> EBUSY" (r3 cpu) cell_ebusy)
    (sc cpu 99 id)  ; _sys_lwmutex_trylock must NOT observe a signaled token
    (check "lwmutex trylock after unlock2 -> EBUSY" (r3 cpu) cell_ebusy)))

;;; ---- thread: _sys_interrupt_thread_establish tag/thread uniqueness ----
(let ((cpu (make-cpu)) (t1p (+ *m* #x3940)) (t2p (+ *m* #x3948))
      (ih1p (+ *m* #x3950)) (ih2p (+ *m* #x3958))
      (th1p (+ *m* #x3960)) (th2p (+ *m* #x3968))
      (entry (+ *m* #x3970)) (tparam (+ *m* #x3980)))
  (mem-write 32 entry #x40000) (mem-write 32 (+ entry 4) #x50000)
  (mem-write 32 tparam entry) (mem-write 32 (+ tparam 4) 0)
  (sc cpu 80 t1p 1 0) (sc cpu 80 t2p 2 0)
  ;; create two interrupt PPU threads (flags = 2 = SYS_PPU_THREAD_CREATE_INTERRUPT)
  (sc cpu 52 th1p tparam 0 0 1000 #x4000 2 0)
  (sc cpu 52 th2p tparam 0 0 1000 #x4000 2 0)
  (let ((tag1 (mem-read 32 t1p)) (tag2 (mem-read 32 t2p))
        (th1 (mem-read 64 th1p)) (th2 (mem-read 64 th2p)))
    (sc cpu 84 ih1p tag1 th1 0 0)
    (let ((r1 (r3 cpu)))
      (sc cpu 84 ih2p tag1 th2 0 0) ; duplicate tag -> ESTAT
      (let ((r-tag (r3 cpu)))
        (sc cpu 84 ih2p tag2 th1 0 0) ; duplicate thread -> EAGAIN
        (check "interrupt thread establish unique tag/thread"
               (list r1 r-tag (r3 cpu))
               (list cell_ok cell_estat cell_eagain))))))

;;; ---- lv2: volatile board storage round-trip & mmapper attr unmapped ----
(let ((cpu (make-cpu)) (bsw (+ *m* #x39A0)) (bsr (+ *m* #x39C0)) (bst (+ *m* #x39E0))
      (addrp (+ *m* #x3A00)) (attr (+ *m* #x3A10)))
  (mem-write 64 bsw #x0123456789ABCDEF) (mem-write 64 (+ bsw 8) #xFEDCBA9876543210)
  (sc cpu 411 bsw bst)
  (sc cpu 410 bsr bst)
  (check "board storage write/read round-trip"
         (list (r3 cpu) (mem-read 64 bsr) (mem-read 64 (+ bsr 8)))
         (list cell_ok #x0123456789ABCDEF #xFEDCBA9876543210))
  (sc cpu 330 #x10000000 #x400 #x10000000 addrp) ; sys_mmapper_allocate_address (256 MiB)
  (let ((area (mem-read 32 addrp)))
    (sc cpu 338 area attr) ; unmapped inside area -> EINVAL
    (check "mmapper attr unmapped -> EINVAL" (r3 cpu) cell_einval)))
