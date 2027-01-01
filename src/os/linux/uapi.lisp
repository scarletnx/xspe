;;;; uapi.lisp - the kernel's own interfaces that the hosts speak with no library between: what its C headers would say.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Facts of the binary interface only, names, numbers and layouts, in this project's own form, and only those that a
;;;; host of ours asks for [LINUX-INPUT] [EVDEV-CODES] [LINUX-GAMEPAD] [LINUX-KMS] [DRMSYNCOBJ]. chead.lisp writes each
;;;; as a C header of the Linux layer; tests/xcc/uapi.c compares them with the system's headers.
;;;;
;;;;   ("the/header.h" ("what it includes" ...)
;;;;    (:codes (START name ...) ...)          names of numbers from START on
;;;;    (:record name (type field ...) ...)    a struct; a type is a string of C, or u8 to u64 and s16 to s64;
;;;;                                           (:union (type field ...) ...) and (:struct ...) nest with no name
;;;;    (:requests ("NAME" "text") ...))       the numbers that C computes, an ioctl's with its record's size

(defpackage :os.linux.uapi (:use :cl) (:export #:*headers* #:uapi-text))
(in-package :os.linux.uapi)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *types*
    '((u8 . "uint8_t") (u16 . "uint16_t") (u32 . "uint32_t") (u64 . "uint64_t")
      (s16 . "int16_t") (s32 . "int32_t") (s64 . "int64_t")))

  (defparameter *headers*
    '(("linux/input.h" ("stdint.h" "sys/time.h" "sys/ioctl.h")
       (:codes
        (1 ev_key) (3 ev_abs) (31 ev_max)
        (6 input_prop_accelerometer)
        (30 key_a) (158 key_back) (172 key_homepage) (#x2ff key_max)
        (0 abs_x abs_y abs_z abs_rx abs_ry abs_rz) (9 abs_gas abs_brake)
        (16 abs_hat0x abs_hat0y) (#x2f abs_mt_slot) (#x35 abs_mt_position_x abs_mt_position_y)
        (#x39 abs_mt_tracking_id) (63 abs_max)
        (#x110 btn_left btn_right btn_middle) (#x120 btn_joystick) (#x120 btn_trigger) (#x130 btn_gamepad)
        (#x130 btn_south btn_east btn_c btn_north btn_west btn_z btn_tl btn_tr btn_tl2 btn_tr2
               btn_select btn_start btn_mode btn_thumbl btn_thumbr)
        (#x14a btn_touch) (#x220 btn_dpad_up btn_dpad_down btn_dpad_left btn_dpad_right))
       (:record input_event ("struct timeval" time) (u16 type code) (s32 value))
       (:record input_absinfo (s32 value minimum maximum fuzz flat resolution))
       ;; EVIOCGBIT's caller gives the size
       (:requests
        ("EVIOCGBIT(ev,len)" "_IOC(_IOC_READ,'E',0x20+(ev),(len))")
        ("EVIOCGABS(axis)" "_IOR('E',0x40+(axis),struct input_absinfo)")
        ("EVIOCGRAB" "_IOW('E',0x90,int)")
        ("EVIOCSCLOCKID" "_IOW('E',0xa0,int)")))

      ("linux/hidraw.h" ("stdint.h" "sys/ioctl.h")
       (:codes (4096 hid_max_descriptor_size) (64 hidraw_max_devices))
       (:record hidraw_report_descriptor (u32 size) (u8 "value[HID_MAX_DESCRIPTOR_SIZE]"))
       (:record hidraw_devinfo (u32 bustype) (s16 vendor product))
       (:requests
        ("HIDIOCGRDESCSIZE" "_IOR('H',1,int)")
        ("HIDIOCGRDESC" "_IOR('H',2,struct hidraw_report_descriptor)")
        ("HIDIOCGRAWINFO" "_IOR('H',3,struct hidraw_devinfo)")))

      ("linux/dma-buf.h" ("stdint.h" "sys/ioctl.h")
       (:codes (0 dma_buf_sync_start dma_buf_sync_read dma_buf_sync_write dma_buf_sync_rw dma_buf_sync_end))
       (:record dma_buf_sync (u64 flags))
       (:record dma_buf_export_sync_file (u32 flags) (s32 fd))
       (:record dma_buf_import_sync_file (u32 flags) (s32 fd))
       (:requests
        ("DMA_BUF_IOCTL_SYNC" "_IOW('b',0,struct dma_buf_sync)")
        ("DMA_BUF_IOCTL_EXPORT_SYNC_FILE" "_IOWR('b',2,struct dma_buf_export_sync_file)")
        ("DMA_BUF_IOCTL_IMPORT_SYNC_FILE" "_IOW('b',3,struct dma_buf_import_sync_file)")))

      ("linux/fb.h" ("stdint.h")
       (:codes (#x4600 fbioget_vscreeninfo fbioput_vscreeninfo fbioget_fscreeninfo) (#x4606 fbiopan_display)
               (0 fb_activate_now) (16 fb_activate_vbl))
       (:record fb_fix_screeninfo
        ("char" "id[16]") ("unsigned long" smem_start) (u32 smem_len type type_aux visual)
        (u16 xpanstep ypanstep ywrapstep) (u32 line_length) ("unsigned long" mmio_start) (u32 mmio_len accel)
        (u16 capabilities "reserved[2]"))
       (:record fb_bitfield (u32 offset length msb_right))
       (:record fb_var_screeninfo
        (u32 xres yres xres_virtual yres_virtual xoffset yoffset bits_per_pixel grayscale)
        ("struct fb_bitfield" red green blue transp)
        (u32 nonstd activate height width accel_flags pixclock left_margin right_margin upper_margin lower_margin
             hsync_len vsync_len sync vmode rotate colorspace "reserved[4]")))

      ("drm/drm_mode.h" ("stdint.h")
       (:codes (32 drm_display_mode_len) (32 drm_prop_name_len) (8 drm_mode_type_preferred) (2 drm_mode_fb_modifiers)
               (1 drm_mode_page_flip_event) (#x100 drm_mode_atomic_test_only) (#x200 drm_mode_atomic_nonblock)
               (#x400 drm_mode_atomic_allow_modeset)
               (#xcccccccc drm_mode_object_crtc) (#xc0c0c0c0 drm_mode_object_connector)
               (#xeeeeeeee drm_mode_object_plane))
       (:record drm_mode_modeinfo
        (u32 clock) (u16 hdisplay hsync_start hsync_end htotal hskew vdisplay vsync_start vsync_end vtotal vscan)
        (u32 vrefresh flags type) ("char" "name[DRM_DISPLAY_MODE_LEN]"))
       (:record drm_mode_card_res
        (u64 fb_id_ptr crtc_id_ptr connector_id_ptr encoder_id_ptr)
        (u32 count_fbs count_crtcs count_connectors count_encoders min_width max_width min_height max_height))
       (:record drm_mode_get_connector
        (u64 encoders_ptr modes_ptr props_ptr prop_values_ptr)
        (u32 count_modes count_props count_encoders encoder_id connector_id connector_type connector_type_id connection
             mm_width mm_height subpixel pad))
       (:record drm_mode_get_encoder (u32 encoder_id encoder_type crtc_id possible_crtcs possible_clones))
       (:record drm_mode_get_plane_res (u64 plane_id_ptr) (u32 count_planes))
       (:record drm_mode_get_plane
        (u32 plane_id crtc_id fb_id possible_crtcs gamma_size count_format_types) (u64 format_type_ptr))
       (:record drm_mode_get_property
        (u64 values_ptr enum_blob_ptr) (u32 prop_id flags) ("char" "name[DRM_PROP_NAME_LEN]")
        (u32 count_values count_enum_blobs))
       (:record drm_mode_obj_get_properties (u64 props_ptr prop_values_ptr) (u32 count_props obj_id obj_type))
       (:record drm_mode_fb_cmd2
        (u32 fb_id width height pixel_format flags "handles[4]" "pitches[4]" "offsets[4]") (u64 "modifier[4]"))
       (:record drm_mode_create_dumb (u32 height width bpp flags handle pitch) (u64 size))
       (:record drm_mode_map_dumb (u32 handle pad) (u64 offset))
       (:record drm_mode_destroy_dumb (u32 handle))
       (:record drm_mode_create_blob (u64 data) (u32 length blob_id))
       (:record drm_mode_destroy_blob (u32 blob_id))
       (:record drm_mode_atomic
        (u32 flags count_objs) (u64 objs_ptr count_props_ptr props_ptr prop_values_ptr reserved user_data)))

      ("drm/drm.h" ("stdint.h" "fcntl.h" "sys/ioctl.h" "drm/drm_mode.h")
       (:codes (#x10 drm_cap_addfb2_modifiers) (#x14 drm_cap_syncobj_timeline)
               (2 drm_client_cap_universal_planes drm_client_cap_atomic)
               (1 drm_event_vblank drm_event_flip_complete drm_event_crtc_sequence)
               (1 drm_crtc_sequence_relative) (1 drm_syncobj_create_signaled)
               (1 drm_syncobj_fd_to_handle_flags_import_sync_file)
               (1 drm_syncobj_handle_to_fd_flags_export_sync_file))
       (:record drm_get_cap (u64 capability value))
       (:record drm_set_client_cap (u64 capability value))
       (:record drm_gem_close (u32 handle pad))
       (:record drm_prime_handle (u32 handle flags) (s32 fd))
       (:record drm_crtc_queue_sequence (u32 crtc_id flags) (u64 sequence user_data))
       (:record drm_syncobj_create (u32 handle flags))
       (:record drm_syncobj_destroy (u32 handle pad))
       (:record drm_syncobj_handle (u32 handle flags) (s32 fd) (u32 pad) (u64 point))
       (:record drm_syncobj_timeline_array (u64 handles points) (u32 count_handles flags))
       (:record drm_syncobj_transfer (u32 src_handle dst_handle) (u64 src_point dst_point) (u32 flags pad))
       (:record drm_syncobj_eventfd (u32 handle flags) (u64 point) (s32 fd) (u32 pad))
       (:record drm_event (u32 type length))
       (:record drm_event_vblank ("struct drm_event" base) (u64 user_data) (u32 tv_sec tv_usec sequence crtc_id))
       (:record drm_event_crtc_sequence ("struct drm_event" base) (u64 user_data) (s64 time_ns) (u64 sequence))
       (:requests
        ("DRM_CLOEXEC" "O_CLOEXEC")
        ("DRM_RDWR" "O_RDWR")
        ("DRM_IOCTL_GEM_CLOSE" "_IOW('d',0x09,struct drm_gem_close)")
        ("DRM_IOCTL_GET_CAP" "_IOWR('d',0x0c,struct drm_get_cap)")
        ("DRM_IOCTL_SET_CLIENT_CAP" "_IOW('d',0x0d,struct drm_set_client_cap)")
        ("DRM_IOCTL_PRIME_HANDLE_TO_FD" "_IOWR('d',0x2d,struct drm_prime_handle)")
        ("DRM_IOCTL_PRIME_FD_TO_HANDLE" "_IOWR('d',0x2e,struct drm_prime_handle)")
        ("DRM_IOCTL_CRTC_QUEUE_SEQUENCE" "_IOWR('d',0x3c,struct drm_crtc_queue_sequence)")
        ("DRM_IOCTL_MODE_GETRESOURCES" "_IOWR('d',0xa0,struct drm_mode_card_res)")
        ("DRM_IOCTL_MODE_GETENCODER" "_IOWR('d',0xa6,struct drm_mode_get_encoder)")
        ("DRM_IOCTL_MODE_GETCONNECTOR" "_IOWR('d',0xa7,struct drm_mode_get_connector)")
        ("DRM_IOCTL_MODE_GETPROPERTY" "_IOWR('d',0xaa,struct drm_mode_get_property)")
        ("DRM_IOCTL_MODE_RMFB" "_IOWR('d',0xaf,unsigned int)")
        ("DRM_IOCTL_MODE_CREATE_DUMB" "_IOWR('d',0xb2,struct drm_mode_create_dumb)")
        ("DRM_IOCTL_MODE_MAP_DUMB" "_IOWR('d',0xb3,struct drm_mode_map_dumb)")
        ("DRM_IOCTL_MODE_DESTROY_DUMB" "_IOWR('d',0xb4,struct drm_mode_destroy_dumb)")
        ("DRM_IOCTL_MODE_GETPLANERESOURCES" "_IOWR('d',0xb5,struct drm_mode_get_plane_res)")
        ("DRM_IOCTL_MODE_GETPLANE" "_IOWR('d',0xb6,struct drm_mode_get_plane)")
        ("DRM_IOCTL_MODE_ADDFB2" "_IOWR('d',0xb8,struct drm_mode_fb_cmd2)")
        ("DRM_IOCTL_MODE_OBJ_GETPROPERTIES" "_IOWR('d',0xb9,struct drm_mode_obj_get_properties)")
        ("DRM_IOCTL_MODE_ATOMIC" "_IOWR('d',0xbc,struct drm_mode_atomic)")
        ("DRM_IOCTL_MODE_CREATEPROPBLOB" "_IOWR('d',0xbd,struct drm_mode_create_blob)")
        ("DRM_IOCTL_MODE_DESTROYPROPBLOB" "_IOWR('d',0xbe,struct drm_mode_destroy_blob)")
        ("DRM_IOCTL_SYNCOBJ_CREATE" "_IOWR('d',0xbf,struct drm_syncobj_create)")
        ("DRM_IOCTL_SYNCOBJ_DESTROY" "_IOWR('d',0xc0,struct drm_syncobj_destroy)")
        ("DRM_IOCTL_SYNCOBJ_HANDLE_TO_FD" "_IOWR('d',0xc1,struct drm_syncobj_handle)")
        ("DRM_IOCTL_SYNCOBJ_FD_TO_HANDLE" "_IOWR('d',0xc2,struct drm_syncobj_handle)")
        ("DRM_IOCTL_SYNCOBJ_QUERY" "_IOWR('d',0xcb,struct drm_syncobj_timeline_array)")
        ("DRM_IOCTL_SYNCOBJ_TRANSFER" "_IOWR('d',0xcc,struct drm_syncobj_transfer)")
        ("DRM_IOCTL_SYNCOBJ_TIMELINE_SIGNAL" "_IOWR('d',0xcd,struct drm_syncobj_timeline_array)")
        ("DRM_IOCTL_SYNCOBJ_EVENTFD" "_IOWR('d',0xcf,struct drm_syncobj_eventfd)")))

      ("linux/io_uring.h" ("stdint.h")
       (:codes
        (0 ioring_op_nop ioring_op_readv ioring_op_writev ioring_op_fsync ioring_op_read_fixed ioring_op_write_fixed
           ioring_op_poll_add ioring_op_poll_remove ioring_op_sync_file_range ioring_op_sendmsg ioring_op_recvmsg
           ioring_op_timeout ioring_op_timeout_remove ioring_op_accept ioring_op_async_cancel ioring_op_link_timeout
           ioring_op_connect ioring_op_fallocate ioring_op_openat ioring_op_close ioring_op_files_update
           ioring_op_statx ioring_op_read ioring_op_write ioring_op_fadvise ioring_op_madvise ioring_op_send
           ioring_op_recv)
        (4 iosqe_io_link) (1 ioring_timeout_abs) (1 ioring_enter_getevents) (32 ioring_feat_fast_poll)
        (#x100 ioring_setup_coop_taskrun) (#x1000 ioring_setup_single_issuer) (#x2000 ioring_setup_defer_taskrun)
        (0 ioring_off_sq_ring) (#x8000000 ioring_off_cq_ring) (#x10000000 ioring_off_sqes))
       (:record __kernel_timespec ("long long" tv_sec tv_nsec))
       (:record io_uring_sqe
        (u8 opcode flags) (u16 ioprio) (s32 fd)
        (:union (u64 off addr2))
        (:union (u64 addr splice_off_in))
        (u32 len)
        (:union (u32 rw_flags fsync_flags) (u16 poll_events)
                (u32 poll32_events sync_range_flags msg_flags timeout_flags accept_flags cancel_flags open_flags
                     statx_flags fadvise_advice splice_flags))
        (u64 user_data)
        (:union (u16 buf_index buf_group))
        (u16 personality)
        (:union (s32 splice_fd_in) (u32 file_index))
        (u64 addr3 "__pad2[1]"))
       (:record io_uring_cqe (u64 user_data) (s32 res) (u32 flags))
       (:record io_sqring_offsets (u32 head tail ring_mask ring_entries flags dropped array resv1) (u64 user_addr))
       (:record io_cqring_offsets (u32 head tail ring_mask ring_entries overflow cqes flags resv1) (u64 user_addr))
       (:record io_uring_params
        (u32 sq_entries cq_entries flags sq_thread_cpu sq_thread_idle features wq_fd "resv[3]")
        ("struct io_sqring_offsets" sq_off) ("struct io_cqring_offsets" cq_off)))))

  (defun uapi-fields (fields out)
    (dolist (group fields)
      (if (keywordp (car group))
          (progn (format out " ~(~A~) {" (car group))
                 (uapi-fields (cdr group) out)
                 (format out " };"))
          (dolist (field (cdr group))
            (format out (if (stringp field) " ~A ~A;" " ~A ~(~A~);")
                    (or (cdr (assoc (car group) *types*)) (car group)) field)))))

  (defun uapi-text (header)
    "the C header that HEADER, an entry of *HEADERS*, describes"
    (with-output-to-string (out)
      (format out "~{#include <~A>~%~}" (second header))
      (loop for (kind . body) in (cddr header)
            do (ecase kind
                 (:codes
                  (dolist (run body)
                    (loop for name in (cdr run) for n from (car run)
                          do (format out "#define ~A ~D~A~%" name n (if (> n #x7fffffff) "u" "")))))
                 (:record
                  (format out "struct ~(~A~) {" (car body))
                  (uapi-fields (cdr body) out)
                  (format out " };~%"))
                 (:requests
                  (format out "~:{#define ~A ~A~%~}" body)))))))
