;; hidpad.lisp - the Game Boy pad's solve onto the abstract HID state (src/sys/gb/joypad.lisp GB-PAD),
;; and its button transform proved against its rule and against the mapping before the state: tests/lib/hidprove.lisp
(in-package :sys.gb)

(lib::hid-check-pad 'gb-pad
  '(logior (if (= (logand (ash b -13) 1) 1) #x01 0) (if (= (logand (ash b -14) 1) 1) #x02 0)
           (if (= (logand b 1) 1) #x04 0) (if (= (logand (ash b -3) 1) 1) #x08 0)
           (if (= (logand (ash b -5) 1) 1) #x10 0) (if (= (logand (ash b -7) 1) 1) #x20 0)
           (if (= (logand (ash b -4) 1) 1) #x40 0) (if (= (logand (ash b -6) 1) 1) #x80 0)))
