;;;; decx.lisp - tests of PACK and UNPACK ASCII and Unicode and of TEST DECIMAL.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The values are worked by hand from [ZPOP] 7-356, 7-357, 7-483, 7-484 and 8-14.

(in-package :isa.s390)

;; "1234567" and an 'x' (78), whose digit is 8, in front of zeros
(t1 'pka '(pka :l 7 :b1 0 :d1 #x900 :b2 0 :d2 #x800) '((:m 64 #x800 #x3132333435363778)) '((:m 64 #x900 0) (:m 64 #x908 #x000000012345678C)))
(t1 'pka-32 '(pka :l 31 :b1 0 :d1 #x900 :b2 0 :d2 #x800)
    '((:m 128 #x800 #x39313131313131313131313131313131) (:m 128 #x810 #x32323232323232323232323232323233))
    '((:m 128 #x900 #x1111111111111112222222222222223C)))
(t1 'pka-33 '(pka :l 32 :b1 0 :d1 #x900 :b2 0 :d2 #x800) '() '((:exc #x06)))
(t1 'pku '(pku :l 5 :b1 0 :d1 #x900 :b2 0 :d2 #x800) '((:m 64 #x800 #x0039003800370036)) '((:m 128 #x900 #x987C)))
(t1 'pku-odd '(pku :l 4 :b1 0 :d1 #x900 :b2 0 :d2 #x800) '() '((:exc #x06)))
(t1 'pku-66 '(pku :l 65 :b1 0 :d1 #x900 :b2 0 :d2 #x800) '() '((:exc #x06)))
(t1 'unpka '(unpka :l 3 :b1 0 :d1 #x904 :b2 0 :d2 #x800)
    '((:m 64 #x900 #xAAAAAAAAAAAAAAAA) (:m 128 #x800 #x98765D)) '((:m 64 #x900 #xAAAAAAAA38373635) (:cc 1)))
(t1 'unpka-32 '(unpka :l 31 :b1 0 :d1 #x900 :b2 0 :d2 #x800) '((:m 128 #x800 #x9876543210987654321098765432109F))
    '((:m 128 #x900 #x30393837363534333231303938373635) (:m 128 #x910 #x34333231303938373635343332313039) (:cc 0)))
(t1 'unpka-sign '(unpka :l 0 :b1 0 :d1 #x900 :b2 0 :d2 #x800) '((:m 128 #x800 #x72)) '((:m 8 #x900 #x37) (:cc 3)))
(t1 'unpku '(unpku :l 7 :b1 0 :d1 #x900 :b2 0 :d2 #x800) '((:m 128 #x800 #x1234B)) '((:m 64 #x900 #x0031003200330034) (:cc 1)))
(t1 'unpku-even '(unpku :l 6 :b1 0 :d1 #x900 :b2 0 :d2 #x800) '() '((:exc #x06)))
(t1 'tp-0 '(tp :l1 2 :b1 0 :d1 #x800) '((:m 32 #x800 #x12345A00)) '((:cc 0)))
(t1 'tp-1 '(tp :l1 2 :b1 0 :d1 #x800) '((:m 32 #x800 #x12345900)) '((:cc 1)))
(t1 'tp-2 '(tp :l1 2 :b1 0 :d1 #x800) '((:m 32 #x800 #x1A345C00)) '((:cc 2)))
(t1 'tp-3 '(tp :l1 2 :b1 0 :d1 #x800) '((:m 32 #x800 #x1234A000)) '((:cc 3)))
(t1-end 's390_decx)
