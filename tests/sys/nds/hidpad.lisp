;; hidpad.lisp - the DS buttons' solve onto the abstract HID state (src/sys/nds/io.lisp NDS-PAD),
;; and its button transform proved against its rule and against the mapping before the state: tests/lib/hidprove.lisp
(in-package :sys.nds)

(lib::hid-check-pad 'nds-pad
  '(logxor (logior (if (= (logand (ash b -13) 1) 1) #x001 0) (if (= (logand (ash b -14) 1) 1) #x002 0)
                   (if (= (logand b 1) 1) #x004 0) (if (= (logand (ash b -3) 1) 1) #x008 0)
                   (if (= (logand (ash b -5) 1) 1) #x010 0) (if (= (logand (ash b -7) 1) 1) #x020 0)
                   (if (= (logand (ash b -4) 1) 1) #x040 0) (if (= (logand (ash b -6) 1) 1) #x080 0)
                   (if (= (logand (ash b -11) 1) 1) #x100 0) (if (= (logand (ash b -10) 1) 1) #x200 0)
                   (if (= (logand (ash b -12) 1) 1) #x400 0) (if (= (logand (ash b -15) 1) 1) #x800 0))
           #xFFF))
