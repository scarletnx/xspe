;; hidpad.lisp - the 3DS controls' solve onto the abstract HID state (src/sys/ctr/service/hid.lisp CTR-PAD),
;; and its button transform proved against its rule and against the mapping before the state: tests/lib/hidprove.lisp
(in-package :sys.ctr.hle)

(lib::hid-check-pad 'ctr-pad
  '(logior (if (= (logand (ash b -13) 1) 1) #x0001 0) (if (= (logand (ash b -14) 1) 1) #x0002 0)
           (if (= (logand b 1) 1) #x0004 0) (if (= (logand (ash b -3) 1) 1) #x0008 0)
           (if (= (logand (ash b -5) 1) 1) #x0010 0) (if (= (logand (ash b -7) 1) 1) #x0020 0)
           (if (= (logand (ash b -4) 1) 1) #x0040 0) (if (= (logand (ash b -6) 1) 1) #x0080 0)
           (if (= (logand (ash b -11) 1) 1) #x0100 0) (if (= (logand (ash b -10) 1) 1) #x0200 0)
           (if (= (logand (ash b -12) 1) 1) #x0400 0) (if (= (logand (ash b -15) 1) 1) #x0800 0)
           (if (= (logand (ash b -8) 1) 1) #x4000 0) (if (= (logand (ash b -9) 1) 1) #x8000 0)))
