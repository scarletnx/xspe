;;;; input.lisp - Linux event device ABI used by the input hosts [LINUX-INPUT] [EVDEV-CODES] [LINUX-GAMEPAD].
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :os.linux.input (:use :cl) (:export #:*codes* #:*records* #:*requests*))
(in-package :os.linux.input)

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; Each run starts at the given event code.
  (defparameter *codes*
    '((1 ev_key) (3 ev_abs) (31 ev_max)
      (30 key_a) (#x2ff key_max)
      (0 abs_x abs_y abs_z abs_rx abs_ry abs_rz) (9 abs_gas abs_brake)
      (16 abs_hat0x abs_hat0y) (#x35 abs_mt_position_x abs_mt_position_y) (63 abs_max)
      (#x130 btn_south btn_east btn_c btn_north btn_west btn_z btn_tl btn_tr btn_tl2 btn_tr2
             btn_select btn_start btn_mode btn_thumbl btn_thumbr)
      (#x14a btn_touch) (#x220 btn_dpad_up btn_dpad_down btn_dpad_left btn_dpad_right)))
  (defparameter *records*
    '((input_event ("struct timeval" time) ("uint16_t" type code) ("int32_t" value))
      (input_absinfo ("int32_t" value minimum maximum fuzz flat resolution))))
  ;; Request, direction, base number, payload. EVIOCGBIT's caller supplies the size.
  (defparameter *requests*
    '(("EVIOCGBIT(ev,len)" "_IOC(_IOC_READ,'E',0x20+(ev),(len))")
      ("EVIOCGABS(axis)" "_IOR('E',0x40+(axis),struct input_absinfo)")
      ("EVIOCGRAB" "_IOW('E',0x90,int)")
      ("EVIOCSCLOCKID" "_IOW('E',0xa0,int)"))))
