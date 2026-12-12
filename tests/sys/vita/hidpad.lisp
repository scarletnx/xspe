;; hidpad.lisp - the Vita pad's solve onto the abstract HID state (src/sys/vita/hle/sys.lisp VITA-PAD),
;; and its button transform proved against its rule and against the mapping before the state: tests/lib/hidprove.lisp
(in-package :sys.vita)

(lib::hid-check-pad 'vita-pad
  '(logior (logand b #xF0FF) (if (= (logand (ash b -10) 1) 1) #x100 0) (if (= (logand (ash b -11) 1) 1) #x200 0)
           (if (= (logand (ash b -8) 1) 1) #x400 0) (if (= (logand (ash b -9) 1) 1) #x800 0)))
