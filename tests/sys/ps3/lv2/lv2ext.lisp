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

;;; ---- avconf: cellVideoOutConvertCursorColor (7-arg) & cellAudioOutGetDeviceInfo2 ----
(let ((cpu (make-cpu)) (av (hle-module "cellSysutilAvconfExt"))
      (src (+ *m* #x100)) (dst (+ *m* #x200)) (info2 (+ *m* #x300)))
  (mem-write 32 src #x11223344)
  (mem-write 32 (+ src 4) #x55667788)
  (mem-write 32 dst #xAAAAAAAA)
  (mem-write 32 (+ dst 4) #xBBBBBBBB)
  (mem-write 32 (+ dst 8) #xDEADBEEF) ; canary past 2 pixels (8 bytes)
  (f32-arg cpu 1 1.0)
  ;; video-out=0, disp-fmt=0, gamma=f1, src-fmt=0, src, dst, num=2
  (call cpu av (nid "cellVideoOutConvertCursorColor") 0 0 0 src dst 2)
  (check "cursor color 7-arg copy"
         (list (r3 cpu) (mem-read 32 dst) (mem-read 32 (+ dst 4)) (mem-read 32 (+ dst 8)))
         (list cell_ok #x11223344 #x55667788 #xDEADBEEF))
  (call cpu av (nid "cellVideoOutConvertCursorColor") 0 0 0 0 dst 2)
  (check "cursor color null src" (r3 cpu) cell_video_out_error_illegal_parameter)
  (call cpu av (nid "cellVideoOutConvertCursorColor") 0 0 0 src dst #xFFFFFFFF)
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

;;; ---- userinfo: 68-byte CellUserInfoUserStat & hle-frame-push/return CELL_OK ----
(let ((cpu (make-cpu :lr #x55550 :sp #xD0010000))
      (ui (hle-module "cellUserInfo"))
      (stat (+ *m* #x500)) (set-list (+ *m* #x600)) (opd (+ *m* #x640)))
  (mem-write 32 opd #x60000)       ; callback entry
  (mem-write 32 (+ opd 4) #x70000) ; callback TOC
  (call cpu ui (nid "cellUserInfoGetStat") 1 stat)
  (check "userinfo get stat"
         (list (r3 cpu) (mem-read 32 stat) (peek-string (+ stat 4) 4) (mem-read 32 (+ stat 64)))
         (list cell_ok 1 "User" 0))
  (let ((thunk (hle-thunk-address (hle-index "cellUserInfo" "cellUserInfoSelectUser_SetList"))))
    (call cpu ui (nid "cellUserInfoSelectUser_SetList") set-list opd 0 #x1234)
    (let ((res-ea (ldb (byte 32 0) (aref (ppu-gpr cpu) 3)))
          (stat-ea (ldb (byte 32 0) (aref (ppu-gpr cpu) 4)))
          (udata (ldb (byte 32 0) (aref (ppu-gpr cpu) 5))))
      (check "userinfo select invokes callback with full 68B stat"
             (list (ppu-npc cpu) (ppu-lr cpu) (mem-read 32 res-ea)
                   (mem-read 32 stat-ea) (peek-string (+ stat-ea 4) 4) (mem-read 32 (+ stat-ea 64))
                   udata)
             (list #x60000 thunk 0 1 "User" 0 #x1234)))
    ;; callback returns to thunk leaving garbage in r3 (including 0!): must unwind to caller LR and return CELL_OK
    (setf (ppu-lr cpu) thunk (aref (ppu-gpr cpu) 3) 0 (aref (ppu-gpr cpu) 4) #xCAFE)
    (hle-call cpu ui (nid "cellUserInfoSelectUser_SetList"))
    (check "userinfo select returns CELL_OK to caller"
           (list (ppu-npc cpu) (ppu-lr cpu) (r3 cpu))
           (list #x55550 #x55550 cell_ok))))

;;; ---- csync: Barrier, RWM (64-bit BE EA & 16B align), Queue (64-bit CAS & 2-arg Size) ----
(let ((sy (hle-module "cellSync"))
      (bar (+ *m* #x800)) (rwm (+ *m* #x820)) (rwm-buf (+ *m* #x850)) ; 16B-aligned, NOT 128B-aligned!
      (rwm-in (+ *m* #x900)) (rwm-out (+ *m* #x940))
      (q (+ *m* #xA00)) (qbuf (+ *m* #xA40)) (qin (+ *m* #xB00)) (qout (+ *m* #xB40)) (qsz (+ *m* #xB80)))
  (setq *thr-current* 0)
  (let ((cpu (thr-cpu 0)))
    (setf (aref *thr-state* 0) thread-ready (ppu-pc cpu) #x10000 (ppu-lr cpu) #x20000)
    ;; Barrier
    (call cpu sy (nid "cellSyncBarrierInitialize") bar 2)
    (check "barrier init" (r3 cpu) cell_ok)
    (call cpu sy (nid "cellSyncBarrierTryNotify") bar)
    (call cpu sy (nid "cellSyncBarrierTryNotify") bar)
    (call cpu sy (nid "cellSyncBarrierTryNotify") bar)
    (check "barrier notify full is BUSY" (r3 cpu) cell_sync_error_busy)
    (call cpu sy (nid "cellSyncBarrierTryWait") bar)
    (check "barrier wait ok" (r3 cpu) cell_ok)

    ;; RWM: 16B alignment accepted, unaligned rejected with ALIGN, 64-bit BE EA at +8
    (call cpu sy (nid "cellSyncRwmInitialize") rwm (+ rwm-buf 4) 16)
    (check "rwm unaligned buffer -> ALIGN" (r3 cpu) cell_sync_error_align)
    (call cpu sy (nid "cellSyncRwmInitialize") rwm rwm-buf 16)
    (check "rwm 16B-aligned init + 64-bit BE EA"
           (list (r3 cpu) (mem-read 32 (+ rwm 8)) (mem-read 32 (+ rwm 12)) (mem-read 64 (+ rwm 8)))
           (list cell_ok 0 rwm-buf rwm-buf))
    (mem-write 64 rwm-in #x0123456789ABCDEF)
    (call cpu sy (nid "cellSyncRwmTryWrite") rwm rwm-in)
    (call cpu sy (nid "cellSyncRwmTryRead") rwm rwm-out)
    (check "rwm write/read round-trip"
           (list (r3 cpu) (mem-read 64 rwm-out))
           (list cell_ok #x0123456789ABCDEF))

    ;; Queue: 64-bit BE EA at +16, atomic 64-bit ctrl at +0, 2-arg cellSyncQueueSize
    (call cpu sy (nid "cellSyncQueueInitialize") q qbuf 16 4)
    (check "queue init + 64-bit BE EA"
           (list (r3 cpu) (mem-read 32 (+ q 16)) (mem-read 32 (+ q 20)) (mem-read 64 (+ q 16)))
           (list cell_ok 0 qbuf qbuf))
    (mem-write 64 qin #xFEDCBA9876543210)
    (call cpu sy (nid "cellSyncQueueTryPush") q qin)
    (check "queue push" (r3 cpu) cell_ok)
    (call cpu sy (nid "cellSyncQueueSize") q 0)
    (check "queue size null ptr" (r3 cpu) cell_sync_error_null_pointer)
    (call cpu sy (nid "cellSyncQueueSize") q qsz)
    (check "queue size 2-arg" (list (r3 cpu) (mem-read 32 qsz)) (list cell_ok 1))
    (call cpu sy (nid "cellSyncQueueTryPeek") q qout)
    (check "queue peek" (list (r3 cpu) (mem-read 64 qout)) (list cell_ok #xFEDCBA9876543210))
    (mem-write 64 qout 0)
    (call cpu sy (nid "cellSyncQueueTryPop") q qout)
    (call cpu sy (nid "cellSyncQueueSize") q qsz)
    (check "queue pop + size 0"
           (list (r3 cpu) (mem-read 64 qout) (mem-read 32 qsz))
           (list cell_ok #xFEDCBA9876543210 0))
    (call cpu sy (nid "cellSyncQueueTryPush") q qin)
    (call cpu sy (nid "cellSyncQueueClear") q)
    (call cpu sy (nid "cellSyncQueueSize") q qsz)
    (check "queue clear" (list (r3 cpu) (mem-read 32 qsz)) (list cell_ok 0))))

;;; ---- audio: cellAudioAdd6chData 3-arg ABI ----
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
    (dotimes (i (* 256 6)) (mem-write 32 (+ src (* 4 i)) (f32-bits 0.25)))
    ;; Put garbage in r5 (3rd integer register) to prove Add6chData only reads (port, src, f1)!
    (f32-arg cpu 1 2.0)
    (call cpu au (nid "cellAudioAdd6chData") port src #xBADCAFE)
    (check "audio add 6ch 3-arg" (r3 cpu) cell_ok)))

;;; ---- mediaext: cellMusicDecodeRead 5-arg & uninit does not clobber ----
(let ((cpu (make-cpu)) (md (hle-module "cellMusicDecodeUtility"))
      (buf (+ *m* #x3000)) (rsz (+ *m* #x3040)) (pos (+ *m* #x3048)))
  (mem-write 64 rsz #x1122334455667788)
  (mem-write 32 pos #x99AABBCC)
  (call cpu md (nid "cellMusicDecodeRead") buf 0 1024 rsz pos)
  (check "music decode read uninit leaves outputs untouched"
         (list (r3 cpu) (mem-read 64 rsz) (mem-read 32 pos))
         (list cell_music_decode_error_not_initialized #x1122334455667788 #x99AABBCC))
  (call cpu md (nid "cellMusicDecodeInitialize") 0 0 0 0 0)
  (call cpu md (nid "cellMusicDecodeRead") buf 0 1024 rsz pos)
  (check "music decode read 5-arg writes 64-bit 0"
         (list (r3 cpu) (mem-read 64 rsz) (mem-read 32 pos))
         (list cell_ok 0 0)))

;;; ---- l10n: UTF-8/UTF-16 validation, UCS4, and l10n_convert multi-unit ----
(let ((cpu (make-cpu)) (ln (hle-module "cellL10n"))
      (src (+ *m* #x3100)) (dst (+ *m* #x3140)) (slen (+ *m* #x3180)) (dlen (+ *m* #x3184)))
  ;; Overlong UTF-8 (C0 AF) rejected
  (mem-write 8 src #xC0) (mem-write 8 (+ src 1) #xAF)
  (call cpu ln (nid "UTF8toUTF32") src dst)
  (check "l10n overlong utf8 rejected" (r3 cpu) 0)
  ;; Unpaired high surrogate (D800 0041) rejected without underflow
  (mem-write 16 src #xD800) (mem-write 16 (+ src 2) #x0041)
  (call cpu ln (nid "UTF16toUTF32") src dst)
  (check "l10n unpaired high surrogate rejected" (r3 cpu) 0)
  (mem-write 32 slen 2) (mem-write 32 dlen 4)
  (call cpu ln (nid "UTF16stoUTF32s") src slen dst dlen)
  (check "l10n UTF16stoUTF32s unpaired high -> illegal" (r3 cpu) l10n-conv-illegal)
  ;; Valid surrogate pair U+1F600 (D83D DE00) -> 4-byte UTF-8 F0 9F 98 80
  (mem-write 16 src #xD83D) (mem-write 16 (+ src 2) #xDE00)
  (call cpu ln (nid "UTF16toUTF8") src dst dlen)
  (check "l10n surrogate pair UTF16->UTF8"
         (list (r3 cpu) (mem-read 32 dlen) (mem-read 32 dst))
         (list 2 4 #xF09F9880))
  ;; l10n_get_converter accepts UCS4 (4) and l10n_convert handles 4-byte UTF-8 -> UTF-16 (2 units)
  (call cpu ln (nid "l10n_get_converter") l10n-code-utf8 l10n-code-ucs4)
  (let ((cd-ucs4 (r3 cpu)))
    (check "l10n converter utf8->ucs4 valid" (< cd-ucs4 #x80000000) t))
  (call cpu ln (nid "l10n_get_converter") l10n-code-utf8 l10n-code-utf16)
  (let ((cd (r3 cpu)))
    (mem-write 32 src #xF09F9880)
    (call cpu ln (nid "l10n_convert") cd src dst dlen)
    (check "l10n_convert 4-byte UTF-8 -> surrogate UTF-16"
           (list (r3 cpu) (mem-read 32 dlen) (mem-read 16 dst) (mem-read 16 (+ dst 2)))
           (list 4 2 #xD83D #xDE00))))

;;; ---- rtc: RFC 2822 formatting & TickAdd wrap64 ----
(let ((cpu (make-cpu)) (rtc (hle-module "cellRtc"))
      (tick (+ *m* #x3200)) (out (+ *m* #x3210)) (buf (+ *m* #x3240)))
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
  (check "rtc tick add large seconds wraps" (r3 cpu) cell_ok))

;;; ---- fs: cellFsSetIoBuffer (64KB=2, 1MB=4), mapped_allocate >4GiB & SEEK_CUR preservation ----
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
        (check "fs mapped free" (r3 cpu) cell_ok)))
    ;; sys_spu_image_open_by_fd preserves SEEK_CUR even on error
    (call cpu fs (nid "cellFsLseek") fd 7 cell_fs_seek_set out)
    (sc cpu 260 img fd 0)
    (call cpu fs (nid "cellFsLseek") fd 0 cell_fs_seek_cur out)
    (check "spu image open by fd preserves SEEK_CUR" (mem-read 64 out) 7)
    (sc cpu 804 fd)))

;;; ---- pad: 180-byte CellPadPeriphInfo & FilterIIRInit cutoff < 0 ----
(let ((cpu (make-cpu)) (io (hle-module "sys_io"))
      (info (+ *m* #x3400)) (sos (+ *m* #x3500)))
  (call cpu io (nid "cellPadInit") 1)
  (guest-fill info 184 #xCC)
  (call cpu io (nid "cellPadPeriphGetInfo") info)
  (check "pad periph info zeroes 180B"
         (list (r3 cpu) (mem-read 32 info) (mem-read 32 (+ info 176)) (mem-read 32 (+ info 180)))
         (list cell_ok 1 0 #xCCCCCCCC))
  (call cpu io (nid "cellPadFilterIIRInit") sos #xFFFFFFFF)
  (check "pad filter iir cutoff < 0" (r3 cpu) cell_pad_error_invalid_parameter)
  (call cpu io (nid "cellPadFilterIIRInit") sos 2)
  (check "pad filter iir cutoff 2" (r3 cpu) cell_ok))

;;; ---- prx4user: mempool overflow guard & printf sign/precision ----
(let ((cpu (make-cpu)) (prx (hle-module "sysPrxForUser"))
      (poolp (+ *m* #x3600)) (fmt (+ *m* #x3620)) (buf (+ *m* #x3660)) (raw (+ *m* #x36A0)))
  ;; u64 chunk-size multiple of 2^32 must be rejected, not wrapped to 0
  (call cpu prx (nid "sys_mempool_create") poolp 0 #x100000000 1 0)
  (check "mempool u64 wrap rejected" (r3 cpu) cell_einval)
  ;; bs * cnt > 32-bit must be rejected
  (call cpu prx (nid "sys_mempool_create") poolp 0 #x80000000 4 0)
  (check "mempool product overflow rejected" (r3 cpu) cell_einval)
  ;; printf: space padding before '-', zero padding after '-'
  (poke-string fmt "%5d|%05d")
  (call cpu prx (nid "_sys_snprintf") buf 32 fmt (ldb (byte 64 0) -1) (ldb (byte 64 0) -1))
  (check "snprintf sign padding" (peek-string buf 11) "   -1|-0001")
  ;; printf: %.3s does not over-read non-NUL-terminated buffer
  (mem-write 32 raw #x41424344) ; "ABCD" without NUL
  (mem-write 32 (+ raw 4) #x45464748)
  (poke-string fmt "%.3s")
  (call cpu prx (nid "_sys_snprintf") buf 32 fmt raw)
  (check "snprintf %.3s precision" (list (r3 cpu) (peek-string buf 3)) (list 3 "ABC")))

;;; ---- sysutil: internal sysmodule IDs disjoint from public IDs ----
(let ((cpu (make-cpu)) (sm (hle-module "cellSysmodule")))
  (call cpu sm (nid "cellSysmoduleLoadModuleInternal") #x80000001)
  (call cpu sm (nid "cellSysmoduleIsLoaded") #x0001)
  (check "sysmodule internal does not collide with public" (r3 cpu) cell_sysmodule_error_unloaded)
  (call cpu sm (nid "cellSysmoduleUnloadModuleInternal") #x80000001)
  (check "sysmodule unload internal" (r3 cpu) cell_ok))

;;; ---- game: cellGameGetBootGameInfo disc vs HDD ----
(let ((cpu (make-cpu)) (ge (hle-module "cellGameExec"))
      (typep (+ *m* #x3700)) (dirp (+ *m* #x3710)) (bdir (+ *m* #x3740)))
  (call cpu ge (nid "cellGameGetBootGameInfo") typep dirp 0)
  (check "boot game info disc" (list (r3 cpu) (mem-read 32 typep) (mem-read 8 dirp))
         (list cell_ok cell_game_gametype_disc 0))
  (poke-string bdir "NPUB99999")
  (hle-set-game-dir bdir 9)
  (call cpu ge (nid "cellGameGetBootGameInfo") typep dirp 0)
  (check "boot game info hdd" (list (r3 cpu) (mem-read 32 typep) (peek-string dirp 9))
         (list cell_ok cell_game_gametype_hdd "NPUB99999")))

;;; ---- np: sceNpUtilCmpNpId & sceNpUtilCmpNpIdInOrder ----
(let ((cpu (make-cpu)) (np (hle-module "sceNp"))
      (id1 (+ *m* #x3800)) (id2 (+ *m* #x3840)) (ord (+ *m* #x3880)))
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

;;; ---- mmapper: get_shared_memory_attribute rejects unmapped address ----
(let ((cpu (make-cpu)) (addrp (+ *m* #x3A00)) (attr (+ *m* #x3A10)))
  (sc cpu 330 #x10000000 #x400 #x10000000 addrp) ; sys_mmapper_allocate_address (256 MiB)
  (let ((area (mem-read 32 addrp)))
    (sc cpu 338 area attr) ; unmapped inside area -> EINVAL
    (check "mmapper attr unmapped -> EINVAL" (r3 cpu) cell_einval)))
