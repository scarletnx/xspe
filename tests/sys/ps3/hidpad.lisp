;; hidpad.lisp - the PS3 DualShock 3's solve onto the abstract HID state (src/sys/ps3/lv2/pad.lisp PS3-PAD),
;; and its button transform proved against its rule and against the mapping before the state: tests/lib/hidprove.lisp
(in-package :sys.ps3.lv2)

(lib::hid-check-pad 'ps3-pad '(logand b #xFFFF))
