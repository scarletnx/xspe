;;;; media_h264.lisp - pure-Lisp H.264 / AVC video decoder tests (src/lib/media/{mfmt,h264*}.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Evaluated (lib_media_h264) and lowered to C (lower_lib_media_h264); both print the same.
;;;; Verifies 0-LSB bit-exact Y/U/V pixel hashes against FFmpeg 9.0.2 on synthetic streams from
;;;; tests/media/data/mfx/ (zero game content):
;;;;   - odd_98 (4 AUs, 98x70 cropped, CABAC, I/P/B pyramid): display-order reordering + MEDIA-LISP-FLUSH
;;;;   - odd_98 NVDEC align=1 decode-order mode (immediate output per AU, flush returns 0)
;;;;   - p_cavlc (2 AUs, 176x144, CAVLC, IDR + P): MEDIA-LISP-IMAGE RGBA conversion + planar/NV12 sample readback
;;;;   - Malformed / truncated / draining refusals

(in-package :lib)

(declaim (type (simple-array (unsigned-byte 8) (3404)) *mh264-odd98*)
         (type (simple-array (unsigned-byte 8) (4253)) *mh264-pcavlc*)
         (type (simple-array (unsigned-byte 16) (8)) *mh264-odd98-idx*)
         (type (simple-array (unsigned-byte 16) (4)) *mh264-pcavlc-idx*)
         (type (simple-array (unsigned-byte 32) (4)) *mh264-odd98-hash*)
         (type (simple-array (unsigned-byte 32) (2)) *mh264-pcavlc-hash*)
         (type u32 *mh264-fails*))

(defparameter *mh264-odd98* (make-array 3404 :element-type '(unsigned-byte 8) :initial-contents '(
    #x00 #x00 #x00 #x01 #x67 #x64 #x00 #x0A #xAC #xD9 #x47 #x2F #x88 #x9B #x01 #x10
    #x00 #x00 #x03 #x00 #x10 #x00 #x00 #x03 #x03 #xC0 #xF1 #x22 #x59 #x60 #x00 #x00
    #x00 #x01 #x68 #xEB #xE3 #xCB #x22 #xC0 #x00 #x00 #x01 #x06 #x05 #xFF #xFF #xC9
    #xDC #x45 #xE9 #xBD #xE6 #xD9 #x48 #xB7 #x96 #x2C #xD8 #x20 #xD9 #x23 #xEE #xEF
    #x78 #x32 #x36 #x34 #x20 #x2D #x20 #x63 #x6F #x72 #x65 #x20 #x31 #x36 #x35 #x20
    #x72 #x33 #x32 #x32 #x33 #x20 #x30 #x30 #x38 #x35 #x32 #x66 #x35 #x39 #x39 #x35
    #x37 #x32 #x64 #x31 #x30 #x37 #x39 #x38 #x62 #x32 #x64 #x61 #x66 #x64 #x32 #x63
    #x35 #x32 #x38 #x36 #x32 #x31 #x33 #x64 #x30 #x63 #x65 #x37 #x39 #x35 #x20 #x2D
    #x20 #x48 #x2E #x32 #x36 #x34 #x2F #x4D #x50 #x45 #x47 #x2D #x34 #x20 #x41 #x56
    #x43 #x20 #x63 #x6F #x64 #x65 #x63 #x20 #x2D #x20 #x43 #x6F #x70 #x79 #x6C #x65
    #x66 #x74 #x20 #x32 #x30 #x30 #x33 #x2D #x32 #x30 #x32 #x35 #x20 #x2D #x20 #x68
    #x74 #x74 #x70 #x3A #x2F #x2F #x77 #x77 #x77 #x2E #x76 #x69 #x64 #x65 #x6F #x6C
    #x61 #x6E #x2E #x6F #x72 #x67 #x2F #x78 #x32 #x36 #x34 #x2E #x68 #x74 #x6D #x6C
    #x20 #x2D #x20 #x6F #x70 #x74 #x69 #x6F #x6E #x73 #x3A #x20 #x63 #x61 #x62 #x61
    #x63 #x3D #x31 #x20 #x72 #x65 #x66 #x3D #x33 #x20 #x64 #x65 #x62 #x6C #x6F #x63
    #x6B #x3D #x31 #x3A #x30 #x3A #x30 #x20 #x61 #x6E #x61 #x6C #x79 #x73 #x65 #x3D
    #x30 #x78 #x33 #x3A #x30 #x78 #x31 #x31 #x33 #x20 #x6D #x65 #x3D #x68 #x65 #x78
    #x20 #x73 #x75 #x62 #x6D #x65 #x3D #x37 #x20 #x70 #x73 #x79 #x3D #x31 #x20 #x70
    #x73 #x79 #x5F #x72 #x64 #x3D #x31 #x2E #x30 #x30 #x3A #x30 #x2E #x30 #x30 #x20
    #x6D #x69 #x78 #x65 #x64 #x5F #x72 #x65 #x66 #x3D #x31 #x20 #x6D #x65 #x5F #x72
    #x61 #x6E #x67 #x65 #x3D #x31 #x36 #x20 #x63 #x68 #x72 #x6F #x6D #x61 #x5F #x6D
    #x65 #x3D #x31 #x20 #x74 #x72 #x65 #x6C #x6C #x69 #x73 #x3D #x31 #x20 #x38 #x78
    #x38 #x64 #x63 #x74 #x3D #x31 #x20 #x63 #x71 #x6D #x3D #x30 #x20 #x64 #x65 #x61
    #x64 #x7A #x6F #x6E #x65 #x3D #x32 #x31 #x2C #x31 #x31 #x20 #x66 #x61 #x73 #x74
    #x5F #x70 #x73 #x6B #x69 #x70 #x3D #x31 #x20 #x63 #x68 #x72 #x6F #x6D #x61 #x5F
    #x71 #x70 #x5F #x6F #x66 #x66 #x73 #x65 #x74 #x3D #x2D #x32 #x20 #x74 #x68 #x72
    #x65 #x61 #x64 #x73 #x3D #x32 #x20 #x6C #x6F #x6F #x6B #x61 #x68 #x65 #x61 #x64
    #x5F #x74 #x68 #x72 #x65 #x61 #x64 #x73 #x3D #x31 #x20 #x73 #x6C #x69 #x63 #x65
    #x64 #x5F #x74 #x68 #x72 #x65 #x61 #x64 #x73 #x3D #x30 #x20 #x6E #x72 #x3D #x30
    #x20 #x64 #x65 #x63 #x69 #x6D #x61 #x74 #x65 #x3D #x31 #x20 #x69 #x6E #x74 #x65
    #x72 #x6C #x61 #x63 #x65 #x64 #x3D #x30 #x20 #x62 #x6C #x75 #x72 #x61 #x79 #x5F
    #x63 #x6F #x6D #x70 #x61 #x74 #x3D #x30 #x20 #x63 #x6F #x6E #x73 #x74 #x72 #x61
    #x69 #x6E #x65 #x64 #x5F #x69 #x6E #x74 #x72 #x61 #x3D #x30 #x20 #x62 #x66 #x72
    #x61 #x6D #x65 #x73 #x3D #x32 #x20 #x62 #x5F #x70 #x79 #x72 #x61 #x6D #x69 #x64
    #x3D #x32 #x20 #x62 #x5F #x61 #x64 #x61 #x70 #x74 #x3D #x31 #x20 #x62 #x5F #x62
    #x69 #x61 #x73 #x3D #x30 #x20 #x64 #x69 #x72 #x65 #x63 #x74 #x3D #x31 #x20 #x77
    #x65 #x69 #x67 #x68 #x74 #x62 #x3D #x31 #x20 #x6F #x70 #x65 #x6E #x5F #x67 #x6F
    #x70 #x3D #x30 #x20 #x77 #x65 #x69 #x67 #x68 #x74 #x70 #x3D #x32 #x20 #x6B #x65
    #x79 #x69 #x6E #x74 #x3D #x31 #x32 #x20 #x6B #x65 #x79 #x69 #x6E #x74 #x5F #x6D
    #x69 #x6E #x3D #x31 #x20 #x73 #x63 #x65 #x6E #x65 #x63 #x75 #x74 #x3D #x34 #x30
    #x20 #x69 #x6E #x74 #x72 #x61 #x5F #x72 #x65 #x66 #x72 #x65 #x73 #x68 #x3D #x30
    #x20 #x72 #x63 #x5F #x6C #x6F #x6F #x6B #x61 #x68 #x65 #x61 #x64 #x3D #x31 #x32
    #x20 #x72 #x63 #x3D #x63 #x72 #x66 #x20 #x6D #x62 #x74 #x72 #x65 #x65 #x3D #x31
    #x20 #x63 #x72 #x66 #x3D #x32 #x33 #x2E #x30 #x20 #x71 #x63 #x6F #x6D #x70 #x3D
    #x30 #x2E #x36 #x30 #x20 #x71 #x70 #x6D #x69 #x6E #x3D #x30 #x20 #x71 #x70 #x6D
    #x61 #x78 #x3D #x36 #x39 #x20 #x71 #x70 #x73 #x74 #x65 #x70 #x3D #x34 #x20 #x69
    #x70 #x5F #x72 #x61 #x74 #x69 #x6F #x3D #x31 #x2E #x34 #x30 #x20 #x61 #x71 #x3D
    #x31 #x3A #x31 #x2E #x30 #x30 #x00 #x80 #x00 #x00 #x01 #x65 #x88 #x84 #x00 #x57
    #xE9 #xD7 #xAD #x71 #x92 #xA6 #xBF #xEB #x51 #xF8 #xEA #x1A #x98 #x01 #x15 #x7B
    #xFC #x42 #x09 #x30 #x1B #xF5 #x53 #x69 #x4B #x3C #x1D #x1E #xB7 #xB3 #x1C #x6F
    #xC0 #x71 #x09 #x01 #xAD #x0F #x9E #xD1 #x4E #xE3 #x50 #x51 #xC1 #x04 #xFD #x46
    #x59 #x45 #xE6 #xD6 #x39 #x79 #x49 #x1F #x09 #x02 #x6D #x12 #xE1 #x7F #x92 #x59
    #x0C #x35 #x34 #x7E #x45 #xFD #x5A #x05 #x73 #x27 #x40 #xBC #x93 #x3E #xBC #x24
    #x05 #x21 #xC1 #xEF #x1A #x91 #xE9 #xBA #x32 #x64 #x97 #x57 #xC0 #x22 #x8E #xFB
    #xCE #x65 #x82 #x5D #x7F #x10 #x0F #x10 #x0D #x37 #x59 #xEB #xF3 #xE3 #x28 #xAC
    #xC2 #xB2 #x33 #x8A #xCE #x5C #x0D #x2D #x44 #x1D #x2A #xCA #xA0 #x40 #x5C #x72
    #x34 #x9C #x6F #x4F #x4F #x34 #x5E #x1F #xA9 #x1A #x7F #xBA #x83 #xAB #xD4 #xD8
    #x53 #x09 #x25 #x50 #x5F #xBA #x8A #xFB #x9E #x1A #x8D #xCF #x31 #xB6 #xFF #xE5
    #xAB #xA0 #x00 #x21 #xE8 #x35 #x13 #xB7 #x71 #x07 #xC0 #x2A #x21 #x32 #xAF #xE6
    #x18 #xCB #x32 #x57 #x79 #x43 #xAD #x2F #x5F #x07 #x31 #x9C #x51 #xBE #x4F #xE9
    #x68 #x6F #x4A #x5E #x97 #xD4 #x12 #x38 #x52 #x7B #xC5 #x4A #xA1 #xC3 #xA0 #x27
    #x6F #x72 #x8E #x56 #x5E #x84 #x89 #x7E #x28 #xA6 #x40 #xE5 #x1A #x20 #x10 #xEE
    #xF5 #x32 #x2E #x51 #x7A #xD7 #x19 #xE3 #x28 #x03 #x73 #xAC #x2A #x4B #x49 #x3D
    #x91 #xA9 #xD1 #xFB #x9C #x26 #x09 #x6B #xED #xDF #xF7 #xDA #x56 #xD2 #xF7 #xFC
    #xC1 #xFB #xE5 #x55 #x4A #x13 #x85 #x8C #xE5 #x40 #xC4 #xF2 #xDF #xC6 #x51 #x28
    #xC4 #xEF #xFA #x87 #x50 #xEF #xFB #x0B #x66 #x01 #x52 #x02 #x6E #xED #x19 #xF6
    #xF0 #x7D #xB4 #x28 #x83 #x13 #xA2 #xF9 #x2E #x46 #x61 #xC7 #x85 #x03 #xED #x5F
    #x83 #x4C #xCA #x0F #xE3 #xFB #x73 #x6B #xAA #xA8 #x7D #x19 #x44 #x2E #xD1 #xA3
    #xD8 #xAE #xDC #xDC #xB8 #x3E #x74 #xDB #x08 #xC0 #xDE #x85 #xEC #xCF #x33 #xFA
    #xD7 #xCB #x9F #xA0 #x94 #x16 #xC9 #x98 #x5A #xB1 #xF4 #x7D #xC0 #xFB #x02 #xD7
    #x03 #x4D #x94 #x56 #x1F #x98 #xB3 #xBB #x97 #xA5 #xDB #x6D #xB2 #x7D #x11 #x0B
    #x4E #x45 #x02 #x61 #xCA #x16 #x0F #x8F #x7D #xAF #xA5 #x38 #x72 #x0F #xE5 #xF1
    #xB2 #xF2 #xEA #x3B #x89 #xD8 #x1E #xA5 #x2F #xC2 #x7D #xCA #x24 #x48 #x0A #x48
    #x8A #x6D #x40 #x48 #x17 #xFA #x9F #x02 #x56 #xBB #x15 #xBD #xBB #x41 #x2D #xB6
    #x13 #x5E #x5C #xFD #x27 #x17 #x1A #x83 #x88 #xF2 #x13 #xEE #x51 #x2A #xC0 #x64
    #x48 #x39 #xC4 #x61 #x56 #xB7 #x56 #x91 #xE2 #xF4 #xAC #x66 #xBF #xE6 #x6D #x3D
    #x51 #x1E #xC8 #xA6 #x61 #xF9 #x6C #xB5 #xE5 #xF5 #x1D #x43 #x9D #xF9 #x1A #x10
    #x0F #x5A #xD9 #xC9 #x36 #xA6 #x65 #xD1 #xDD #x3F #xE4 #xC8 #x00 #x72 #x46 #x9B
    #x6D #x1C #xDD #x93 #xB4 #xBC #x89 #x92 #xE5 #x37 #x47 #x43 #x4B #xCD #xAB #x22
    #xDB #xF0 #x11 #xDE #xD9 #xFB #xBC #x27 #x04 #x5D #x28 #x21 #xA6 #x9A #xF9 #x68
    #x3A #xB3 #xE9 #x2A #x16 #x92 #xEC #xF5 #xE5 #x72 #xD6 #x26 #x01 #x8A #x51 #xB6
    #x5D #xCE #x94 #x42 #xEC #x65 #xF7 #x1F #x89 #x5C #x15 #xA2 #xFD #xAE #xD1 #x24
    #xFC #xDC #xB5 #xE5 #xAA #x00 #x88 #xD7 #xA0 #x77 #x9D #x5E #xFD #xDC #x14 #x81
    #xB1 #x4F #xCD #x38 #x80 #x65 #xA8 #xF7 #xF6 #x1D #xDA #x53 #x32 #xCE #xC1 #xAF
    #xD7 #xAB #x4D #x8C #x4B #x33 #x3D #x49 #xEE #x65 #x3A #xCC #x9C #x00 #xE9 #x5C
    #x5F #xFE #xB9 #xCF #x8B #x3A #x8A #x7E #x7A #x1F #xB9 #x28 #x42 #x1C #xDF #x79
    #x21 #x48 #x88 #x0C #xF4 #x13 #x33 #xBF #xCD #x05 #x2F #x1A #x45 #x5E #x66 #x1E
    #xD5 #x41 #x43 #xED #x6D #x6C #xEE #x27 #x1D #xE9 #x39 #x02 #x7D #x12 #xE5 #x79
    #xA9 #xC6 #x7F #x52 #x1F #x00 #xE4 #x32 #x64 #x97 #x59 #xA9 #x6A #x80 #x7D #x71
    #x7B #x0E #x01 #x90 #x8A #xBB #xED #x3A #x5A #xDC #x14 #x29 #x43 #xA0 #xD4 #xF3
    #x45 #x97 #x20 #x0B #xAB #xA1 #x59 #x22 #x5C #x56 #xF7 #x1F #x0E #x1C #x1A #xB6
    #xE1 #x5F #xDD #xD4 #x58 #x6C #x61 #x9B #x9D #x38 #x22 #x1B #xB1 #x81 #x18 #x9C
    #x38 #x54 #xB7 #xF8 #x4F #x89 #x9E #x90 #x60 #xD1 #x49 #xFC #x35 #xEF #x54 #x51
    #xB3 #x66 #xD9 #x95 #x30 #xE3 #x41 #xCD #x21 #xB7 #xAB #x7D #x1A #x32 #x6F #x3D
    #x1A #x76 #x31 #x17 #x73 #xC6 #x35 #x04 #xF0 #x08 #x29 #x41 #x3D #xAD #xD8 #xE4
    #xF4 #x3B #xC7 #x9A #x83 #xD1 #x6A #x61 #xDE #x22 #x34 #xDD #x19 #x0D #x1C #x75
    #x39 #xB5 #x65 #xFD #x0F #xCA #x78 #xDC #x3A #x16 #xDC #x03 #x00 #xA5 #xD4 #x8E
    #xD6 #xD0 #x3F #x72 #xDC #x0B #x5F #xA4 #x4E #x8D #xB1 #x56 #x0F #x28 #x5C #xB9
    #x57 #x3F #x7A #xF5 #x41 #x01 #x83 #x95 #x3A #xFB #x01 #x35 #xDF #x34 #x8A #x17
    #x74 #x14 #xE2 #xE8 #x4D #xA3 #x51 #x91 #x5F #x95 #x1D #x1B #x0A #xF1 #xFD #x4B
    #xDF #x0F #x96 #x1E #x99 #xB8 #x86 #x76 #x66 #x36 #xC4 #x7F #x98 #x94 #x3F #x80
    #x7E #x90 #x4A #x69 #x25 #xF4 #xD1 #xF2 #x07 #x98 #x42 #x3A #x68 #xF2 #xD5 #x84
    #xD7 #x11 #x65 #x06 #x71 #xE2 #x24 #x5A #xF1 #x89 #xB1 #x16 #xE6 #xF3 #xC3 #x12
    #x00 #xE8 #x94 #x86 #xEF #xC9 #xD0 #x58 #xDA #xCB #x11 #x96 #x34 #xB9 #x85 #xEE
    #xF9 #x73 #x96 #x24 #x02 #xE1 #xCA #x38 #x95 #xB8 #xC6 #xEC #x6C #xA6 #xF5 #x70
    #x42 #x56 #x08 #xF8 #x8D #x9F #x6B #x3D #x24 #xFF #xDA #xFE #x28 #x54 #xE7 #x31
    #x19 #x42 #x6B #xB9 #xF4 #xF1 #x48 #xC6 #xF4 #xD8 #xA2 #x3A #x2B #x2B #xA6 #xFE
    #x73 #x09 #xDA #xDC #x9B #xBA #x30 #x41 #x7B #x5A #x5B #xBD #xA0 #x3C #x03 #xCD
    #xDC #x10 #xEE #x41 #x55 #xF5 #xC6 #x39 #x06 #x8F #xF6 #x8E #xC3 #x51 #x7B #x5A
    #x99 #x37 #xB6 #x5A #x5A #xC8 #xEA #x0A #x62 #x24 #xFB #xBB #x71 #x10 #x4E #x49
    #x01 #x9A #x9F #xEB #xC8 #x9C #x53 #xFF #xA5 #xD7 #x4E #xA3 #x67 #x2B #xFD #x4E
    #xE1 #xEE #x5A #x11 #xFC #x23 #xC9 #xEA #x58 #x1C #x98 #x52 #x05 #x48 #xFF #x4D
    #x2C #x82 #x06 #x72 #x81 #x4F #x7B #xE1 #x31 #x42 #x42 #x9E #xF1 #xF1 #x9D #x08
    #xB5 #x9E #xE4 #x07 #x8D #x6A #x55 #xB9 #xA6 #xB5 #xE7 #x3C #x82 #x91 #xDB #x3D
    #x20 #x1A #xE3 #x67 #xB8 #x55 #x98 #x11 #xA9 #x5A #x92 #x96 #x47 #x1B #x58 #xE6
    #x58 #x17 #xE5 #x54 #xF8 #xEB #x0C #x54 #xE7 #xD1 #x2F #xF2 #xAD #xF4 #xB3 #xD7
    #x20 #xEE #xB5 #x26 #xE0 #xCC #x9D #xE8 #x13 #xA2 #x7F #x9D #x35 #x52 #x4B #x67
    #xAB #xE5 #xA9 #x7A #x5F #xB4 #x54 #x96 #x3D #xEB #x3C #xE4 #xC7 #x82 #xF0 #x07
    #x05 #x80 #x00 #x1F #xF8 #x9D #x08 #x45 #xC9 #x23 #x6A #x61 #x6B #x25 #xD6 #xAE
    #x31 #xD7 #x28 #xB7 #x02 #xB3 #x2C #x1D #xD8 #x65 #x8A #x4A #x49 #x48 #x9E #x68
    #x75 #x74 #x27 #x02 #x80 #x59 #x07 #x96 #xB7 #x80 #x9F #x6A #x7F #x63 #x81 #xE1
    #x1D #xA2 #x5C #x14 #x28 #x15 #x68 #xA8 #x5D #x7F #x7C #xF7 #xEA #xF1 #x8A #x70
    #x1C #xF8 #x15 #x9B #xEB #x60 #xA7 #x53 #x14 #x45 #x07 #x1B #x45 #xB7 #x50 #xE9
    #xDC #xAF #x5B #xC9 #x9F #x3D #x94 #x8F #x6C #x85 #x78 #xE4 #xB2 #x4B #x38 #x6C
    #xC8 #x29 #xE0 #x17 #x4C #xB3 #xC1 #x35 #x36 #x54 #x1A #x63 #x44 #xDF #x64 #x23
    #x29 #x38 #x10 #xC7 #xA0 #x2E #xF3 #x44 #xE6 #xBF #x38 #x00 #x83 #xAC #x28 #xD5
    #x51 #x23 #x8A #x21 #x63 #x64 #x9D #x23 #x3E #xE6 #xAA #x29 #xD8 #x50 #xBD #xDC
    #x6D #x75 #x0C #x92 #x8F #x9F #x49 #x93 #x70 #x24 #xDB #x60 #xA5 #x04 #xD7 #x51
    #x8F #x67 #xB8 #x9A #x26 #x51 #x6A #x64 #x3B #x6B #x4A #x75 #x82 #x43 #x9B #x37
    #x24 #x70 #xDF #xD7 #x9E #x7C #xD4 #xA6 #x52 #xB0 #x22 #x0A #x44 #x54 #x93 #x79
    #x1A #x4B #x1D #xC9 #x24 #x17 #x83 #xC9 #xBA #xE7 #xD4 #x0F #x76 #x6A #x8F #x80
    #xE3 #x8D #xB7 #xF6 #x3C #xBE #xDC #xCD #xD8 #xC0 #x36 #xEE #x9D #xBE #x5F #x9D
    #xAF #x6D #x29 #x53 #x62 #xC4 #xDD #x94 #xBC #x01 #x03 #x8F #x8C #x13 #x42 #x86
    #xD2 #x51 #xA7 #x43 #xED #x3B #x5B #x3B #x84 #xCA #x10 #x43 #x63 #xD6 #x96 #xF0
    #x8E #xD7 #x46 #xAE #x70 #x3B #xF4 #x5F #xCE #x82 #x3F #x5D #x49 #x2C #xBB #xCF
    #x00 #x98 #x12 #x7B #x4E #xA4 #x69 #xF4 #x7E #xAB #x0D #x32 #x75 #x14 #x1B #xB9
    #x53 #x2C #xE1 #xAE #x62 #x8F #xBC #xFA #x2C #x16 #x0E #x13 #xDA #x21 #x36 #x88
    #x3F #xEB #x7D #x7C #x8A #x85 #xBF #x45 #x94 #x49 #xBE #xC3 #xA5 #x6F #x8A #xED
    #xA0 #xFE #xDC #x88 #xF6 #x45 #x33 #xB9 #x9A #x38 #x96 #xA4 #x95 #xAC #xAC #xD2
    #xA5 #x6F #x6C #x3C #xF3 #xBD #xB1 #xBC #x51 #x3D #x28 #xBC #x8E #xEE #x7F #xC7
    #x8C #xE6 #x7B #xEF #x74 #xC5 #x54 #x7A #x7D #x18 #x37 #xE4 #xA9 #x69 #xDC #xAE
    #x37 #xA9 #xB5 #x93 #x57 #xFF #x48 #x68 #xE5 #xC8 #x62 #x5B #x2B #x53 #x03 #x32
    #x19 #xC3 #xC5 #x65 #x5B #x22 #x44 #xAA #xFA #x6E #x78 #xA4 #x38 #x17 #xC9 #x59
    #x5E #xD4 #x47 #x0A #x8C #x02 #xF8 #x07 #x5C #x52 #x8D #x1E #xFB #x5F #x47 #x85
    #x3B #xEB #x0D #x87 #x84 #x2A #xA1 #x00 #xDA #x8F #x4F #x76 #x4D #xFA #x58 #xB6
    #xEC #xE0 #xF4 #x42 #x37 #xFA #x4E #xB0 #xDE #x7F #x4D #x64 #xDA #xD2 #x3B #xC1
    #x8D #xE2 #xFB #x7E #xD4 #x59 #xAB #xA5 #x7C #x90 #xC1 #x90 #x0A #x68 #x64 #xFF
    #x22 #xA7 #x34 #x59 #xE6 #xD2 #xFE #x67 #x15 #x3E #xEB #x52 #x61 #xA3 #x20 #xCC
    #x02 #x26 #xCF #xA8 #xE9 #xD0 #x55 #x23 #xD1 #x00 #x00 #x00 #x01 #x41 #x9A #x23
    #x6C #x46 #x7F #xBC #xA6 #x36 #xFF #x57 #x63 #x40 #x71 #xEC #xBC #x7D #xEE #x45
    #x0E #x07 #xFE #x0A #xEA #xE5 #x48 #x42 #xA6 #x09 #x21 #x37 #xF3 #xEB #x29 #x28
    #xE6 #x68 #x99 #xE6 #xC3 #x25 #x38 #x50 #x76 #xA3 #xD7 #x39 #x3B #x8C #xDA #x7C
    #xD6 #x86 #x0A #x48 #xF7 #xC1 #x3B #x07 #x85 #xA8 #xD3 #xDB #x68 #x82 #xD7 #x37
    #x01 #x85 #x25 #x21 #xB1 #x3E #xC4 #xAF #x46 #xAC #x44 #x4B #x3D #xCA #x25 #x06
    #x03 #xB5 #x9D #x43 #xE5 #x0C #x28 #x6B #xFE #x16 #x6A #x54 #xAD #xB1 #x44 #xBC
    #x17 #x7C #x9E #xEA #x67 #xEC #x65 #x19 #x43 #x84 #xFA #x99 #x84 #xC3 #xCD #x31
    #x68 #xC5 #xF8 #x3A #x9E #xD8 #x11 #xCA #x3F #x92 #xBC #x35 #x3C #xC5 #xAD #xBE
    #x83 #xA4 #x34 #x9C #x4A #xED #xE1 #x5B #xFB #xC0 #xE1 #x75 #xDD #x8F #x5C #xDC
    #x6B #x92 #x8F #x99 #x58 #x9E #x42 #x0F #x52 #xEC #x27 #x61 #xAA #x8D #xD7 #x45
    #xE8 #x99 #xC5 #x6D #x29 #xBC #xB4 #x3F #x63 #xF0 #x43 #x33 #x34 #x66 #xEF #xF9
    #x2F #xFD #x76 #x08 #x63 #x52 #x9D #xFE #x44 #xBC #xDE #x77 #xBF #xFB #xE8 #x6A
    #xF1 #xA3 #xCA #x2B #x50 #x72 #x1D #xF3 #x93 #x7E #xC2 #x25 #x6B #xFB #xCD #x65
    #x48 #x6D #xE6 #xF4 #x35 #xBF #x32 #xF3 #x2D #xFC #x2C #x73 #x8F #xF9 #xBC #xEB
    #x08 #x2C #xDB #x43 #x97 #x9C #x79 #xD0 #x4C #x9C #x6E #xD7 #x07 #x2B #x5E #x04
    #x7F #xC3 #xE0 #xD2 #xD0 #x6A #xC4 #xDA #x9D #x90 #x44 #x4E #x29 #x74 #xBC #x81
    #x44 #x5A #x79 #x20 #xF1 #x24 #xD9 #xD4 #xF2 #x94 #x49 #x30 #x76 #x15 #x5E #x05
    #x06 #xA1 #xE9 #xED #xA3 #x6A #x30 #xE5 #x96 #xF7 #xF1 #x38 #x41 #x48 #x4F #xDE
    #xD7 #xF8 #xA2 #xA3 #x07 #x39 #xD6 #x30 #x10 #x29 #x3F #x17 #x76 #xE4 #x90 #xA5
    #x29 #xA2 #xC5 #x73 #x27 #xB7 #x63 #x78 #xE2 #x0B #x8A #x3C #x37 #x06 #x9E #xE2
    #x8F #x5E #x2F #xD6 #x1B #x79 #x7D #x62 #xA7 #xFD #xB9 #xE3 #x34 #x84 #x9C #xFE
    #xD5 #xFC #x8C #xCF #x99 #x4F #x8C #xB2 #xC3 #x24 #x7F #x2E #x31 #x95 #x89 #xB3
    #x24 #x20 #x08 #x54 #x34 #xF5 #x93 #x98 #x29 #x0D #xC0 #x6E #x0C #x12 #x9D #xEE
    #x94 #xAF #x40 #x57 #xB9 #x64 #xA4 #xC9 #x22 #x89 #x09 #x96 #x17 #xB1 #x10 #xE9
    #x77 #xE3 #x10 #xEC #x63 #x7A #xE0 #x47 #xF3 #x4F #x8E #xE9 #x79 #x13 #xC2 #xFB
    #xE1 #x95 #x47 #xC8 #xFB #x26 #x9F #x89 #x93 #xB7 #xC9 #xC6 #x76 #x25 #x08 #x03
    #x1D #x9D #xB7 #x69 #x66 #xD2 #xA6 #x45 #x4A #xD9 #xED #x43 #xE1 #x46 #x8F #xB8
    #xC2 #x48 #x76 #x20 #x21 #x70 #x14 #xBF #xAE #xD2 #xBD #x86 #x2D #xD7 #x42 #xAE
    #xD8 #x50 #xB0 #xE4 #x18 #xEC #x86 #x66 #xD8 #xE9 #x2E #xC4 #xA2 #xBE #xB8 #x2A
    #xB4 #xD9 #xFA #x19 #xC1 #x6D #x07 #xAF #x76 #x54 #x13 #x23 #xD7 #x4A #x74 #xFB
    #xAC #x7B #x03 #x1D #x86 #xE5 #x7C #x49 #xFA #xF8 #x09 #xB0 #xD8 #xA2 #x00 #x3A
    #xD5 #x31 #x56 #x55 #xA8 #x80 #x9D #x71 #x06 #xC3 #x94 #xE5 #x8D #x4D #xBC #x41
    #x49 #xB4 #xAE #x23 #xBB #x9C #xE7 #x6A #x8A #xF4 #xE0 #x20 #x5D #x97 #x23 #x42
    #x14 #x18 #x48 #x59 #x7B #xB5 #x25 #xD4 #xA7 #xD9 #x0B #xAE #xCF #x4C #x33 #xEF
    #x26 #xC1 #x22 #x57 #xE7 #xDC #x88 #x73 #xA7 #x8B #xE7 #x6B #xB0 #x75 #x19 #x59
    #xD9 #xC8 #x83 #xF5 #x8E #x7C #x28 #xEA #xB9 #x18 #xFC #x66 #x9C #xF6 #xF2 #xA9
    #xE9 #x40 #x00 #x00 #x00 #x01 #x41 #x9E #x41 #x78 #x84 #xBF #xF8 #x18 #x97 #x25
    #xE4 #x64 #xCE #xE4 #xFF #xA1 #x75 #x7D #x9C #xAC #xD9 #x77 #x16 #x32 #xFB #x7B
    #xD6 #xC7 #xCC #xAA #xC1 #x40 #x94 #xA7 #x95 #xE3 #x21 #x42 #x6C #xEF #x8F #x51
    #xC6 #x06 #x1E #x1A #x73 #xCA #x03 #xC2 #xDE #xDB #x91 #x98 #x72 #xD0 #x71 #x7C
    #xEF #xAB #x16 #x99 #xC1 #x37 #xE7 #x9D #x9C #xA8 #x0F #x76 #xBF #x76 #xD9 #x0A
    #xB4 #x89 #xB4 #x19 #x5A #xD6 #xD5 #xAC #xCB #x2D #xB6 #x6B #xFE #x01 #x5C #x7C
    #x1E #xAF #x59 #xB0 #x9C #x13 #x8A #x8E #xC9 #x98 #x45 #xA5 #x9E #x26 #x43 #x63
    #xFD #x70 #x07 #xFB #x0B #x16 #xDC #x3F #x2E #xA2 #xD3 #x57 #x20 #x52 #x2B #x71
    #x19 #x50 #xF7 #xC6 #x2C #xD4 #x24 #x92 #xB6 #x2A #x76 #x0C #x89 #xD7 #x62 #x20
    #x4F #x11 #x47 #x32 #x65 #x57 #xBB #x57 #xC0 #x42 #x38 #x31 #xD7 #x61 #xBE #xA9
    #x4F #xBC #x78 #x70 #xAB #xA8 #x81 #x0F #xE3 #x5F #x1D #xF3 #x06 #xC0 #x44 #xE9
    #xBA #x92 #x78 #xB7 #x6F #xF5 #x4D #x0C #xC6 #x57 #xF4 #x86 #x2A #x63 #xD4 #x1B
    #xC3 #x84 #x98 #x50 #x5B #x06 #xF8 #xE0 #xA3 #x34 #x10 #x9D #x2C #xCA #x4F #x69
    #xA6 #x25 #x89 #x2E #xB7 #xF0 #x05 #x74 #xF8 #x2D #xEF #xE9 #xC1 #xE0 #x51 #x8C
    #xF5 #x59 #xE4 #x94 #x7C #x8B #xD4 #x69 #xF6 #xD6 #xB5 #xF5 #x49 #x24 #x09 #xF7
    #xA3 #xCD #x51 #x3C #xC3 #x10 #x95 #xBE #x31 #x00 #x00 #x00 #x01 #x01 #x9E #x62
    #x6A #x42 #xDF #xFE #xED #x82 #xDF #x17 #x69 #x6D #xFF #xDF #x00 #xF5 #xEA #xA7
    #x91 #xF4 #xFF #xD3 #x34 #xFB #x0A #x51 #xA0 #xAC #xBA #xD6 #x64 #x7E #xE9 #x90
    #xAE #xA2 #x1E #x9C #xFC #x64 #xCE #x2C #xBB #x58 #x5F #xFF #xA1 #xD8 #x06 #x5F
    #xEF #xD4 #x12 #xFF #x4C #x43 #x06 #xD6 #xB3 #x91 #xE6 #x77 #xFA #xA9 #xE0 #xB9
    #xBF #xF0 #x2F #x74 #x21 #xC8 #x8B #xC9 #xB7 #xEB #xF0 #x63 #x39 #x55 #x97 #x3B
    #xAD #x84 #xA1 #xEA #x2B #xD9 #xB1 #x39 #x74 #x73 #x1C #xBD #x2C #xCD #x36 #x72
    #x46 #x06 #x7B #x10 #x7E #x6D #x06 #x70 #x7C #xFE #xEB #x1A #x6B #x1F #x06 #xFE
    #x59 #x5C #x68 #xF9 #xB7 #x0B #x06 #x17 #xE6 #x16 #x33 #x20 #x5B #xAD #x02 #xD3
    #x24 #x35 #x07 #x8D #xCA #x21 #xBD #xF9 #xE3 #x06 #x83 #xBD #xD8 #xF5 #xE8 #x9F
    #x2D #xEF #x3B #xAC #xA2 #x5B #x59 #x1C #xAD #x53 #xA0 #x17 #x6A #xAD #x39 #x99
    #x2F #xDA #xBA #x27 #xBE #x9D #xC3 #x11 #x88 #x01 #xCF #xC8 #x3E #xE6 #x70 #x47
    #x30 #x5F #x9B #xDB #xFA #xA7 #xBA #xF8 #x2C #x58 #xEB #x80
)))
(defparameter *mh264-pcavlc* (make-array 4253 :element-type '(unsigned-byte 8) :initial-contents '(
    #x00 #x00 #x00 #x01 #x67 #x4D #x40 #x0B #xD9 #x02 #xC4 #xEC #x04 #x40 #x00 #x00
    #x03 #x00 #x40 #x00 #x00 #x0F #x03 #xC5 #x0A #x92 #x00 #x00 #x00 #x01 #x68 #xCB
    #xC3 #xCB #x20 #x00 #x00 #x01 #x06 #x05 #xFF #xFF #x8C #xDC #x45 #xE9 #xBD #xE6
    #xD9 #x48 #xB7 #x96 #x2C #xD8 #x20 #xD9 #x23 #xEE #xEF #x78 #x32 #x36 #x34 #x20
    #x2D #x20 #x63 #x6F #x72 #x65 #x20 #x31 #x36 #x35 #x20 #x72 #x33 #x32 #x32 #x33
    #x20 #x30 #x30 #x38 #x35 #x32 #x66 #x35 #x39 #x39 #x35 #x37 #x32 #x64 #x31 #x30
    #x37 #x39 #x38 #x62 #x32 #x64 #x61 #x66 #x64 #x32 #x63 #x35 #x32 #x38 #x36 #x32
    #x31 #x33 #x64 #x30 #x63 #x65 #x37 #x39 #x35 #x20 #x2D #x20 #x48 #x2E #x32 #x36
    #x34 #x2F #x4D #x50 #x45 #x47 #x2D #x34 #x20 #x41 #x56 #x43 #x20 #x63 #x6F #x64
    #x65 #x63 #x20 #x2D #x20 #x43 #x6F #x70 #x79 #x6C #x65 #x66 #x74 #x20 #x32 #x30
    #x30 #x33 #x2D #x32 #x30 #x32 #x35 #x20 #x2D #x20 #x68 #x74 #x74 #x70 #x3A #x2F
    #x2F #x77 #x77 #x77 #x2E #x76 #x69 #x64 #x65 #x6F #x6C #x61 #x6E #x2E #x6F #x72
    #x67 #x2F #x78 #x32 #x36 #x34 #x2E #x68 #x74 #x6D #x6C #x20 #x2D #x20 #x6F #x70
    #x74 #x69 #x6F #x6E #x73 #x3A #x20 #x63 #x61 #x62 #x61 #x63 #x3D #x30 #x20 #x72
    #x65 #x66 #x3D #x33 #x20 #x64 #x65 #x62 #x6C #x6F #x63 #x6B #x3D #x31 #x3A #x30
    #x3A #x30 #x20 #x61 #x6E #x61 #x6C #x79 #x73 #x65 #x3D #x30 #x78 #x31 #x3A #x30
    #x78 #x31 #x31 #x31 #x20 #x6D #x65 #x3D #x68 #x65 #x78 #x20 #x73 #x75 #x62 #x6D
    #x65 #x3D #x37 #x20 #x70 #x73 #x79 #x3D #x31 #x20 #x70 #x73 #x79 #x5F #x72 #x64
    #x3D #x31 #x2E #x30 #x30 #x3A #x30 #x2E #x30 #x30 #x20 #x6D #x69 #x78 #x65 #x64
    #x5F #x72 #x65 #x66 #x3D #x31 #x20 #x6D #x65 #x5F #x72 #x61 #x6E #x67 #x65 #x3D
    #x31 #x36 #x20 #x63 #x68 #x72 #x6F #x6D #x61 #x5F #x6D #x65 #x3D #x31 #x20 #x74
    #x72 #x65 #x6C #x6C #x69 #x73 #x3D #x31 #x20 #x38 #x78 #x38 #x64 #x63 #x74 #x3D
    #x30 #x20 #x63 #x71 #x6D #x3D #x30 #x20 #x64 #x65 #x61 #x64 #x7A #x6F #x6E #x65
    #x3D #x32 #x31 #x2C #x31 #x31 #x20 #x66 #x61 #x73 #x74 #x5F #x70 #x73 #x6B #x69
    #x70 #x3D #x31 #x20 #x63 #x68 #x72 #x6F #x6D #x61 #x5F #x71 #x70 #x5F #x6F #x66
    #x66 #x73 #x65 #x74 #x3D #x2D #x32 #x20 #x74 #x68 #x72 #x65 #x61 #x64 #x73 #x3D
    #x34 #x20 #x6C #x6F #x6F #x6B #x61 #x68 #x65 #x61 #x64 #x5F #x74 #x68 #x72 #x65
    #x61 #x64 #x73 #x3D #x31 #x20 #x73 #x6C #x69 #x63 #x65 #x64 #x5F #x74 #x68 #x72
    #x65 #x61 #x64 #x73 #x3D #x30 #x20 #x6E #x72 #x3D #x30 #x20 #x64 #x65 #x63 #x69
    #x6D #x61 #x74 #x65 #x3D #x31 #x20 #x69 #x6E #x74 #x65 #x72 #x6C #x61 #x63 #x65
    #x64 #x3D #x30 #x20 #x62 #x6C #x75 #x72 #x61 #x79 #x5F #x63 #x6F #x6D #x70 #x61
    #x74 #x3D #x30 #x20 #x63 #x6F #x6E #x73 #x74 #x72 #x61 #x69 #x6E #x65 #x64 #x5F
    #x69 #x6E #x74 #x72 #x61 #x3D #x30 #x20 #x62 #x66 #x72 #x61 #x6D #x65 #x73 #x3D
    #x30 #x20 #x77 #x65 #x69 #x67 #x68 #x74 #x70 #x3D #x32 #x20 #x6B #x65 #x79 #x69
    #x6E #x74 #x3D #x31 #x36 #x20 #x6B #x65 #x79 #x69 #x6E #x74 #x5F #x6D #x69 #x6E
    #x3D #x31 #x20 #x73 #x63 #x65 #x6E #x65 #x63 #x75 #x74 #x3D #x34 #x30 #x20 #x69
    #x6E #x74 #x72 #x61 #x5F #x72 #x65 #x66 #x72 #x65 #x73 #x68 #x3D #x30 #x20 #x72
    #x63 #x5F #x6C #x6F #x6F #x6B #x61 #x68 #x65 #x61 #x64 #x3D #x31 #x36 #x20 #x72
    #x63 #x3D #x63 #x72 #x66 #x20 #x6D #x62 #x74 #x72 #x65 #x65 #x3D #x31 #x20 #x63
    #x72 #x66 #x3D #x32 #x33 #x2E #x30 #x20 #x71 #x63 #x6F #x6D #x70 #x3D #x30 #x2E
    #x36 #x30 #x20 #x71 #x70 #x6D #x69 #x6E #x3D #x30 #x20 #x71 #x70 #x6D #x61 #x78
    #x3D #x36 #x39 #x20 #x71 #x70 #x73 #x74 #x65 #x70 #x3D #x34 #x20 #x69 #x70 #x5F
    #x72 #x61 #x74 #x69 #x6F #x3D #x31 #x2E #x34 #x30 #x20 #x61 #x71 #x3D #x31 #x3A
    #x31 #x2E #x30 #x30 #x00 #x80 #x00 #x00 #x01 #x65 #x88 #x84 #x11 #xF1 #x08 #x8A
    #xB8 #x30 #x21 #x7E #x02 #x14 #xC8 #x80 #x00 #x40 #x1E #xB5 #x06 #x18 #x00 #x3C
    #x5E #x32 #xA3 #x12 #x3E #x1F #xC8 #xFF #xF0 #xBF #xB9 #x32 #x26 #x2A #xFE #xC2
    #x7F #xF7 #x2B #xCC #x68 #x8D #x1F #x05 #xF5 #x7F #xF8 #x5F #x12 #x47 #x24 #x1E
    #xCE #xC4 #xBF #xE8 #x2C #xF5 #xCF #xA0 #x96 #xEB #xFE #xDA #xE3 #xA3 #x02 #x67
    #x50 #xBC #x7A #xBD #x4A #xE3 #x03 #x66 #x50 #x9B #xAB #xD4 #x0E #xB3 #x26 #x8E
    #x0B #xF1 #xFD #xF2 #x83 #x8A #xCB #xAB #x86 #xCD #xFE #xF8 #x10 #x00 #x14 #x00
    #x41 #xCB #x84 #x00 #x25 #xE0 #x00 #x20 #x08 #x00 #x37 #xCC #xC4 #x8C #x74 #x08
    #xED #xE2 #xCF #x07 #x06 #xB9 #xD1 #xA4 #xFE #x40 #xE6 #xFF #xFD #xA6 #x02 #xB9
    #x89 #x28 #xDA #x98 #x01 #xBA #xE2 #x8A #xAC #x2A #x0D #x81 #x1D #x2A #x73 #xBD
    #x60 #x23 #x08 #xFF #xEF #xC6 #x05 #x66 #x3B #x06 #xD4 #xE2 #x2A #x02 #x20 #xD1
    #x60 #x16 #x1F #xF9 #xD4 #x64 #x46 #x17 #x7F #xF2 #x7F #xF0 #x3C #x04 #x24 #xC4
    #x52 #x56 #xA8 #x13 #x26 #x37 #xC8 #x4C #xB8 #xEE #x27 #x7F #xA9 #x74 #x60 #x91
    #xD4 #x2A #x35 #x78 #x1A #xBB #x12 #xB2 #xE7 #x1C #xF5 #x7A #xC6 #xE4 #x24 #x90
    #xFC #x59 #xFE #xF9 #xC9 #x8B #xB2 #xAA #x20 #xEA #x06 #xEB #xC5 #x99 #x30 #x9E
    #x7A #xBD #x69 #x4E #x81 #xB1 #x0B #x06 #xDB #xE7 #x13 #x1E #x45 #x6A #x83 #xAA
    #x83 #x8A #x8B #xAA #x84 #xCE #xFE #xF8 #x06 #x0C #x81 #x13 #x11 #xCC #xBD #x0E
    #xF1 #xB4 #x5E #x78 #x7D #x05 #xA8 #xAD #x35 #x20 #xA2 #xFF #xFB #xF2 #xF8 #x0E
    #xF8 #x39 #x13 #xFF #xDC #x12 #x19 #x46 #x74 #x6C #x01 #x63 #x85 #xDB #x63 #xB0
    #xAE #x56 #x38 #x0D #xF9 #xA7 #xE1 #xDB #x13 #xF7 #xD8 #x2F #x49 #x21 #x91 #x52
    #x5F #xDF #x44 #x55 #xC4 #x54 #x09 #xB2 #xEB #x05 #xFF #x26 #x49 #x8A #xAD #xBE
    #x27 #x2B #xCC #x79 #x1A #x3E #x17 #x55 #xFF #xEF #xB9 #x32 #x46 #x2A #xFF #xC6
    #xFF #xE0 #xE9 #x74 #x60 #x91 #xD4 #x2E #x6A #xF6 #x29 #x39 #x20 #xF6 #x56 #x4B
    #xFE #xA0 #xEA #x22 #x68 #xA1 #xE7 #xFF #xBE #xE8 #x38 #xA8 #xBA #xA8 #x6C #x4F
    #xF7 #xCA #x5D #x18 #x24 #x75 #x0B #xDA #xBC #x0E #xF6 #x4C #x86 #x8E #xDA #xBD
    #x20 #x35 #x11 #x34 #x50 #xFA #xFE #xFF #xD7 #x26 #x25 #x65 #x2A #x20 #xEA #x0E
    #x25 #x61 #x08 #x64 #x55 #x9F #x31 #xAE #x63 #x2B #x69 #x0E #x83 #xCC #x07 #xF6
    #x24 #x71 #xB5 #x3C #x2B #x4D #x0E #x62 #x47 #x5F #xFE #x33 #xCD #x19 #x0D #xA9
    #x86 #xB5 #xC6 #x19 #x30 #x3C #xC0 #x02 #xC8 #x71 #xE4 #x81 #xB5 #x3D #x1B #x46
    #x46 #x17 #x51 #xEE #x48 #x43 #xFF #xD1 #x1C #x45 #x41 #xDA #x84 #x3A #xF8 #x00
    #x52 #xF3 #x1E #x46 #x8B #x85 #xD6 #x7F #xFA #x07 #x41 #x02 #x32 #xEE #x4C #x91
    #x8A #xBF #xF1 #x3F #xFB #x55 #x99 #xA2 #x14 #x5C #x55 #x37 #x7F #x81 #x3D #xB2
    #x45 #x19 #xCD #xE6 #xD9 #xA7 #x24 #x1E #xCA #xCC #xFF #xE7 #x13 #x1E #x65 #x66
    #x41 #xD5 #x63 #x5A #x1A #x58 #x6E #x24 #xFF #x7D #x4B #xA3 #x04 #x8E #xA1 #x73
    #x57 #xA9 #x5C #x61 #xA2 #x28 #x97 #xAB #xD2 #x03 #x51 #x13 #x45 #x0F #xAF #xEF
    #xFD #xA0 #xE2 #xA2 #xEA #xA1 #x32 #xFF #xBE #x01 #xC8 #x42 #x83 #x80 #x01 #x30
    #x13 #x1E #xDB #xA1 #xF6 #xBD #x6B #xD3 #x89 #x38 #xE9 #xB6 #x5A #x0E #x54 #xA8
    #xE0 #x7B #x31 #x1A #xC4 #x69 #x57 #x17 #xC5 #x1B #x4F #xB7 #x54 #x66 #xC9 #x06
    #x68 #x3B #xF6 #x89 #xB2 #x22 #x1E #x51 #xAE #x3D #x2F #xFF #xA1 #x80 #xD4 #x39
    #x45 #x5D #xB8 #xEA #x51 #x15 #x01 #x1F #xEC #x69 #x93 #x80 #xD2 #xD2 #xCB #x7F
    #x2F #xFE #x0F #x80 #x08 #x22 #x72 #x29 #xC3 #xE4 #xEF #xF5 #x6A #xC5 #x97 #x9F
    #x6A #xF7 #xC8 #x3A #x4A #x98 #x1F #x7F #x7F #xE8 #x61 #xBD #x13 #x35 #xAB #xD0
    #xA6 #xE1 #xE4 #x76 #x6F #xAD #x03 #x17 #xEB #xFA #xA8 #x1B #x9A #x15 #x23 #xF9
    #xD6 #x32 #x84 #x16 #x94 #x1E #x03 #x3D #xD8 #x24 #x6C #x0C #xF3 #x61 #x81 #x91
    #x4D #xC7 #x5E #x47 #x59 #x1C #x9C #x75 #xE3 #x77 #xAA #x57 #x4B #xAE #xDB #x63
    #xED #x7E #xC7 #xE2 #x7F #xF9 #x8B #xE5 #x73 #x17 #xAB #xFF #xE4 #x45 #x5E #x26
    #xE5 #xFF #x15 #xB6 #x37 #xDF #xFC #x82 #x5E #x97 #x7D #x7D #x84 #x00 #x01 #x9C
    #xC1 #xB6 #xA6 #xB7 #xF9 #xDF #xEC #x0A #x22 #xE9 #x4E #x36 #x5D #xFE #x7B #xCF
    #x3A #x3C #xF2 #xCB #x2E #x3C #xFC #xD8 #xE9 #xD9 #xED #x8F #x36 #x29 #x51 #xBE
    #x8F #x48 #xB7 #xE5 #xA7 #xB8 #x94 #x7B #x72 #x7A #x7A #x45 #x25 #x4C #x1F #xED
    #xBE #x48 #xB4 #xED #x82 #xDD #xB7 #xC0 #x80 #x10 #x85 #xB8 #x0C #x03 #xA1 #x08
    #x6B #x2C #x0A #x86 #x58 #x30 #xDA #x9A #xDA #x15 #x90 #x80 #xF8 #xC4 #x94 #x6D
    #x4E #x91 #xE3 #x9C #xBC #x72 #xA6 #xA3 #x6C #xF1 #xA2 #xA1 #x2A #xD9 #xE3 #x45
    #x51 #xA8 #x7F #xC3 #x8F #xD4 #x1A #xD6 #xB7 #xF5 #x7F #x6F #xE2 #x91 #x6F #xCB
    #xA9 #xEF #x81 #xD2 #x53 #x07 #xDF #xCF #x6F #x8A #x00 #x06 #x3C #x20 #x13 #x14
    #x04 #x08 #x05 #x84 #x24 #x62 #x2D #x12 #x08 #xA7 #x81 #xDA #xB5 #xD2 #x81 #x40
    #xBF #xFF #xB5 #xF7 #xF4 #xBC #x66 #x6F #x6C #x4F #xFE #xFC #xFF #xFE #x21 #xF0
    #xD9 #x60 #x78 #x64 #x41 #xF0 #x72 #x03 #x22 #x01 #x44 #x6D #x62 #x19 #x05 #x00
    #x01 #x00 #x76 #x10 #x0C #x00 #x20 #x0A #x00 #xA0 #x62 #x57 #x30 #x04 #x6C #x9B
    #xB4 #x32 #x43 #xC0 #xE0 #x98 #x7B #x98 #x11 #x80 #x89 #x13 #x4F #x07 #xC9 #x04
    #xE2 #x80 #x01 #x6F #x87 #xFF #xC1 #x58 #x2A #x8A #x00 #x1E #x21 #x00 #x71 #x00
    #x00 #x40 #x10 #x00 #x04 #x0C #xE2 #x4B #x18 #x92 #xC4 #x1C #x01 #x00 #xCC #x60
    #xE0 #x08 #x06 #x62 #x48 #x29 #xC0 #x03 #x80 #x84 #x3E #xC3 #x41 #x8F #x16 #xFF
    #x39 #x8B #x40 #x48 #x00 #x80 #x10 #x09 #x80 #x19 #x38 #x3B #x84 #x00 #x6C #xC1
    #x58 #x3B #x85 #x80 #x48 #x58 #x60 #x40 #x36 #x60 #xF3 #x02 #xC1 #x20 #xC2 #x30
    #x2F #x25 #xBA #x30 #x22 #x8E #x1F #xFF #xFF #x1D #xEE #xA7 #xBD #xC4 #x9C #x0B
    #x21 #xF1 #xF1 #xC1 #xDB #x82 #x7C #x70 #x06 #xFB #x79 #x20 #x7A #x38 #x46 #x38
    #xFD #x0D #x13 #xFD #xF6 #x87 #xBF #xE2 #x64 #x62 #x76 #x06 #x01 #x42 #xFF #x8B
    #x62 #x97 #xCB #x63 #xB4 #x34 #x8E #x75 #x87 #x7C #xE4 #x41 #xC9 #x21 #x8C #x61
    #xF1 #xD0 #xEF #x7E #xFF #x3C #x06 #xF8 #x92 #x46 #xA0 #x9A #x08 #x45 #xF8 #x67
    #xF1 #xBF #x9F #xB4 #x95 #x90 #x3A #xCD #xB8 #x8C #x55 #xF4 #x44 #x3F #xC1 #x70
    #xA0 #x5A #x40 #xCB #xDF #x03 #xEC #x28 #xFB #x7F #x9B #x30 #x50 #x22 #x9A #xD8
    #x1F #x98 #x4F #x9D #x9D #x70 #xD6 #x3B #x6C #x7F #xFE #xD4 #x41 #xC1 #x47 #x80
    #x3F #x80 #x08 #x22 #x69 #x14 #xE0 #xFB #x77 #xFA #x0E #x57 #x0F #x23 #xC2 #x6F
    #x9D #x05 #xEB #x8D #x42 #xA4 #xBF #xDB #x04 #xA0 #x18 #x40 #xAF #xB1 #x9B #x6F
    #x48 #x1E #xC0 #xDD #x27 #xB9 #x06 #x92 #x93 #xFB #xB1 #x3E #xFB #x98 #x63 #xD6
    #x4E #x3F #xFE #xE7 #x58 #x0C #x4B #xC3 #x63 #x7F #x01 #xA5 #xA4 #xCB #x7B #x97
    #xFF #x07 #x07 #x20 #x35 #x30 #x21 #x8D #x9D #x0D #xCE #xB5 #x61 #x65 #xE7 #x4D
    #x5E #xF9 #x07 #x49 #x29 #x81 #xF7 #xF7 #xFE #xF8 #x41 #x80 #x38 #x20 #x0E #x80
    #x64 #xAE #x34 #x96 #x84 #x00 #x33 #xD6 #xDA #x1E #x9C #x96 #x49 #xAD #x48 #x11
    #xA4 #xFF #xFD #xA0 #xD7 #x7C #x7C #x22 #xF5 #xDD #x3E #x6F #x1B #xD7 #xFF #x7E
    #x07 #x80 #x8E #x0B #x0F #x01 #xCB #xFF #x80 #x2D #x7C #x09 #x15 #x0D #xCF #xF0
    #xDE #x19 #xFC #x05 #xD5 #x3A #xAE #xFC #x14 #x30 #x84 #x01 #x0C #x58 #x48 #x81
    #x09 #xEE #x0B #x6C #x8B #x86 #xCF #x77 #xD9 #x7F #x46 #x59 #xBE #xDF #x90 #x72
    #x53 #x0C #xE9 #xA1 #xEB #xFE #xB9 #x33 #x62 #x67 #x31 #x6C #x1D #xF8 #x06 #x65
    #x21 #x2A #xDC #xC2 #x91 #xA1 #x0C #xA5 #x99 #x8B #x2F #xFF #xFD #xF4 #xBF #xC6
    #xCC #xE4 #x05 #x44 #xCB #xDF #xFC #x3E #xC1 #x50 #x90 #x89 #x19 #x84 #x00 #x44
    #x6B #x7E #x21 #x6D #x04 #x42 #xF6 #xAF #x0E #x38 #x0B #xBB #x01 #x04 #x32 #x6D
    #xAB #xD3 #xD4 #x33 #x86 #x18 #x07 #xFC #x15 #x86 #xB0 #x13 #x24 #x64 #x55 #xAB
    #xC0 #xE0 #x07 #x03 #x84 #x40 #x00 #x40 #x24 #xA0 #x00 #x20 #x0C #x04 #x2B #xDA
    #x60 #x91 #x32 #x96 #x1E #x00 #x13 #x70 #xFE #x63 #x21 #x85 #x61 #x00 #x23 #x17
    #x2C #x3F #x80 #x60 #x1F #x0D #x07 #x09 #xC0 #x4D #x46 #x36 #xAD #x5E #xBC #x0A
    #xB0 #x81 #x60 #x43 #x70 #xF7 #xD0 #xF3 #x2B #x98 #x11 #x93 #x36 #x88 #x84 #x77
    #x56 #x1A #x40 #x00 #x10 #x01 #x42 #xAE #x0B #x46 #x26 #x0E #x9B #x53 #x5C #x38
    #xFF #x00 #xC0 #x3F #x82 #x05 #xC4 #x83 #x01 #x66 #x5C #x0F #x98 #x41 #x55 #x6F
    #x04 #xF9 #x75 #xFC #x00 #xDE #xD2 #x23 #x30 #x3F #xB5 #xC0 #x20 #x11 #x00 #x1C
    #x28 #x21 #xCD #x90 #x75 #xAB #xA7 #x01 #xED #x2E #xEA #x19 #x61 #x04 #xA7 #x02
    #x04 #x08 #x44 #x1A #xDD #x56 #xFA #x03 #xF2 #xF6 #x46 #xB5 #x8D #x56 #x86 #xB7
    #x79 #xBF #x0B #x16 #x12 #xEC #x4E #x87 #x5C #x0D #x92 #x2C #xC0 #x48 #x9F #x6B
    #x80 #x40 #x3F #xEA #x24 #xB9 #xAF #xC0 #xC5 #x3E #x2E #x97 #xE9 #xE0 #x70 #x11
    #x4C #x0C #xB1 #x4D #xE1 #xED #xA9 #x53 #xF0 #x3D #xD8 #x60 #x33 #xE9 #xCF #x1F
    #x42 #x3D #x31 #xE0 #xFE #x03 #xE0 #x31 #xFF #x9B #x14 #xE1 #xE1 #xE0 #x75 #x95
    #xBF #x88 #x78 #x4A #x63 #x41 #x06 #xB0 #x61 #x00 #x12 #x2E #xE3 #xED #x26 #x2E
    #xC5 #x28 #x6D #xD6 #x47 #x3C #x5C #x79 #x57 #xBD #x84 #x4B #x48 #xFB #xCA #xC0
    #x6D #xCB #xFC #x33 #xFB #x05 #x45 #x0A #xC0 #x31 #x82 #x00 #x94 #x07 #x08 #xE0
    #xE3 #x44 #xE5 #xED #x4D #x79 #x70 #x0D #x8E #x14 #x21 #x1B #x25 #x0C #x69 #xA9
    #xB7 #x64 #x00 #x68 #x01 #xEE #x70 #xFF #xFC #x15 #x09 #x08 #x89 #x10 #x20 #x00
    #x20 #x10 #x82 #x04 #x52 #x40 #xC5 #x6F #x6A #xFF #xB8 #x82 #x31 #x8C #x01 #x42
    #xC9 #x9B #x6A #xFF #xA7 #xA8 #x56 #x69 #x45 #x00 #x03 #x12 #x49 #x4C #x10 #x0B
    #x9A #x08 #xE1 #x80 #x24 #x90 #xD8 #x71 #x4C #x70 #x2B #x69 #x83 #x80 #x51 #x00
    #x1D #x96 #x07 #x14 #x0E #x58 #x14 #x62 #x0E #x05 #x18 #x3A #x0D #xC7 #x01 #xB1
    #x18 #xE4 #x1E #x50 #xC3 #x40 #xCC #x40 #x91 #x1E #xCF #xF0 #x10 #xC6 #xC5 #x02
    #xD6 #xAD #xF0 #x20 #x00 #x28 #x03 #x82 #xDE #x0A #x46 #x01 #x00 #x05 #x3B #x64
    #x95 #xA6 #x10 #x6D #xAC #xFF #xB2 #x0F #xBE #xF0 #xFC #x00 #x2B #x72 #x36 #xF9
    #xC1 #x87 #xAC #x57 #xAF #xEB #x20 #x3E #xFF #xC3 #xFF #xF8 #x0F #x80 #x42 #x02
    #xF0 #x5C #x1C #x40 #x22 #x3F #x01 #x65 #x35 #x54 #x2B #x82 #x58 #x0C #xB6 #x01
    #x29 #xD3 #x6B #xB5 #x64 #x06 #x69 #x01 #x96 #x30 #x06 #x65 #x64 #xCD #x7D #xA4
    #x88 #x76 #xE5 #x10 #xC7 #x0C #x7F #x1B #x2F #x14 #x78 #x3A #x02 #x23 #x51 #x7D
    #x4E #x58 #x80 #x86 #x85 #x00 #xC0 #x41 #xB6 #x17 #x47 #xAC #x2E #x45 #x60 #x16
    #xF0 #x4D #x2B #x01 #x16 #xDD #x22 #xD9 #xE3 #xE2 #x3F #x0C #x7C #x7F #x01 #x0D
    #xA3 #xEB #x52 #x6A #x75 #xCF #xB9 #xC5 #x62 #x1C #xC3 #xEE #x18 #x0E #x12 #x43
    #xB8 #x6C #xF9 #x50 #x55 #xA2 #xE7 #x89 #x4C #xFE #xE7 #x9E #x30 #x9A #x3E #x7F
    #xF8 #xE3 #x61 #xD1 #x5C #x1D #x08 #x8E #x04 #xF4 #x46 #x86 #xE7 #xF4 #x0E #x0C
    #x6C #x67 #xFE #x01 #x59 #x90 #xCB #x84 #x53 #x57 #xBB #x40 #x47 #x4C #x9B #x13
    #xE4 #x2A #x3B #x26 #x0C #x6B #xA7 #xA7 #xA7 #xA7 #x99 #x86 #x24 #x9E #xD0 #x7F
    #x1E #x38 #x7F #x90 #x34 #x0C #x30 #x3C #x0C #xC8 #x38 #xF0 #x64 #x78 #x4A #x04
    #x14 #x20 #x2E #x05 #x07 #x01 #xE6 #x57 #x0C #x03 #xD8 #x07 #x99 #x5C #xF0 #x38
    #x08 #xCF #xB8 #x03 #x08 #x0A #xD8 #xA1 #xF9 #xBA #x41 #xC0 #x46 #x7D #xC3 #xFE
    #x23 #xE2 #x38 #x0F #x06 #x05 #xC0 #x4C #xA6 #x8A #xB5 #x24 #x5A #x9A #x76 #xB3
    #x80 #x61 #xA8 #x8D #x14 #x1A #x79 #xE0 #xE2 #x67 #x70 #xD0 #xF3 #xDF #xA0 #x07
    #xE1 #x0B #x73 #xE0 #xBE #x1D #x6B #x7F #xEC #x01 #x22 #x8D #xED #xD6 #xBB #xA9
    #xE0 #x72 #x01 #x84 #x65 #x81 #x4B #x6C #x90 #xDD #x7C #x1C #x00 #x09 #x00 #x58
    #x41 #x09 #x70 #x5E #x29 #x80 #x8B #xE8 #xBB #xC3 #xFE #xF8 #x8C #x84 #x56 #x53
    #x1D #x0A #x32 #x56 #xA0 #x08 #x8C #x83 #x30 #x4D #x3D #xA2 #xBD #xBB #x5C #x44
    #x62 #x2B #x21 #xCC #xA5 #x12 #xDC #xD8 #x84 #x31 #x1F #x86 #x87 #x08 #xE1 #xF7
    #xC1 #xD0 #x22 #x20 #x4F #x21 #x3A #x1B #x9F #xBC #x20 #x44 #xC2 #xC2 #x00 #x02
    #x80 #x14 #xA1 #x61 #x5B #x48 #x06 #x4F #xF4 #xCB #x58 #xBC #xFE #x89 #x60 #x63
    #x2E #xF9 #x5E #x8D #xDA #x02 #x32 #x66 #xD0 #x9B #x29 #x40 #x09 #xDC #x18 #x6A
    #x09 #xE9 #xE9 #xE9 #xE9 #xE9 #xEB #xFF #xFF #xD8 #x2E #x04 #x50 #xDF #xB0 #x40
    #x22 #x12 #x89 #xF8 #x09 #xAF #x97 #x3D #xE0 #x01 #x95 #xBB #x44 #x1A #xCC #x4F
    #xF8 #x05 #x42 #x86 #x83 #xA4 #x54 #xC9 #xB8 #x40 #xCD #x7F #xAB #x11 #x42 #x1E
    #xF6 #x31 #x6F #xEC #x77 #x6A #x9B #x5B #x92 #xA1 #x51 #xD1 #x0E #xE4 #x80 #x60
    #xFD #x46 #x5F #xEF #x99 #x32 #xDD #x96 #xFD #x01 #xF4 #x48 #x9B #x4B #xC0 #xC7
    #xC1 #x61 #xFE #xC1 #x67 #xC0 #x4A #x6A #xA6 #xBF #xC0 #xA0 #x00 #x10 #x22 #x00
    #x01 #x00 #x7F #x7F #x7F #xE7 #x36 #x4D #x0D #x8C #x02 #x27 #x38 #xCF #x20 #x00
    #x83 #x0C #xB9 #x0C #x31 #x5F #x86 #x83 #x46 #xD4 #x97 #xC1 #xE1 #x91 #x04 #x2F
    #x2A #xEA #x11 #x0D #x0A #x10 #x00 #x11 #x01 #x09 #x10 #x0B #x34 #xA0 #x26 #xFA
    #x68 #x57 #xF4 #x7C #x08 #xE4 #xCA #x54 #x2E #xED #x01 #x0D #xA4 #xB3 #x36 #x84
    #x01 #xF7 #x7C #x35 #x05 #xB3 #x30 #xF6 #xA2 #x99 #x00 #x10 #xA6 #xD2 #x04 #x77
    #xE0 #x40 #x4A #x03 #x8E #x08 #x00 #x8A #x1E #x5A #x0E #x40 #x19 #x9E #x0E #x10
    #x73 #x3A #x7A #x60 #x96 #x9F #xFF #xFE #x90 #x5C #x09 #xA0 #x02 #x1D #xAB #x8B
    #x31 #xB7 #x7E #x81 #x6E #x9A #xD7 #xD3 #x2E #xF0 #x08 #x80 #x8F #x00 #x12 #xDC
    #xE4 #x7A #x84 #x6E #x04 #xB7 #x24 #x1D #x5F #xFC #x59 #x44 #x41 #x84 #x09 #xCE
    #x15 #x15 #x3E #x96 #xCE #xD8 #x24 #xBA #xF7 #x29 #xA1 #x8B #xFE #x98 #x77 #xE2
    #x98 #x63 #xDD #x69 #x14 #x59 #xBC #x47 #x2F #x72 #x2D #xC8 #xFB #xC0 #x50 #x25
    #x14 #x40 #x00 #x24 #x15 #x76 #xA8 #x6F #xB9 #x10 #x56 #x9F #x04 #x1A #x66 #x2D
    #xB1 #x6E #xC7 #xB3 #xEF #xD8 #x64 #x93 #x68 #x24 #x35 #x85 #x13 #x84 #xA7 #x1B
    #xB9 #x07 #xDE #x83 #x0D #x9B #x15 #x18 #xB6 #xB9 #x41 #x05 #xD1 #x04 #xA0 #x59
    #x0B #x7B #xB2 #x75 #xA7 #xEC #xBB #x56 #x12 #x0D #xFD #xA5 #xFE #x49 #x63 #x51
    #x09 #xCC #xE1 #xE7 #x7C #x8D #x4A #xCC #xD0 #x30 #x34 #xDD #xBA #xBE #xBD #xB5
    #x7B #xF5 #x84 #x59 #x7F #xB5 #xFA #xFB #x0C #x96 #x1C #x54 #x4D #x72 #xEA #xB6
    #xB4 #xD7 #xFF #xDF #x05 #x30 #x8B #x92 #x5F #x47 #xE8 #xFD #x1C #x1F #x46 #x86
    #x78 #x76 #x39 #x89 #xDA #xE6 #x61 #xEE #xBF #x08 #x07 #xFA #x05 #x46 #x08 #x01
    #x31 #xCC #x10 #x00 #x88 #xD6 #x41 #xC1 #x04 #x33 #xC1 #xC0 #x40 #xC6 #x74 #xC7
    #xD3 #x0A #xD3 #xFF #x6A #x7D #x36 #x1C #x04 #x50 #xBE #x64 #x9C #x68 #xFB #x88
    #xC7 #x9F #x1A #x1C #xAA #xD4 #x03 #x19 #xDA #x4B #xE5 #x20 #x13 #x83 #xE9 #xF5
    #xE0 #x52 #xF6 #x9A #x5B #x37 #xFD #x47 #xCB #xD5 #x08 #xBD #xFF #xDB #xE0 #x46
    #x36 #x67 #xC1 #xDC #x38 #x87 #x6E #xBB #x60 #x65 #x93 #x16 #xD7 #x1F #x7F #xF6
    #x52 #xE5 #xDA #x89 #x3B #xEA #xF7 #xD7 #x96 #x5F #x77 #xA0 #x50 #x74 #x30 #x24
    #x44 #xA9 #x6B #xA5 #x5B #x13 #x2B #xDF #xED #xFE #x3B #xAF #x7C #xF0 #x80 #x08
    #x2A #xC6 #x5F #x53 #xA9 #x55 #x9F #x92 #xF1 #xFB #x18 #x74 #x66 #x6A #xBA #x17
    #xDB #xA7 #xCE #xC6 #x98 #xB1 #x7B #xF9 #x5B #xDB #x0B #x41 #x4F #xDD #xDA #xB9
    #xCC #xC2 #xCA #xE7 #x95 #x7A #x59 #x8E #xCB #x84 #x41 #x4C #x1C #x8A #x19 #xCE
    #x9E #x9E #xBA #x79 #xB1 #x40 #x00 #xCC #x7D #x4F #x4F #x4F #x4B #x14 #xC3 #xC2
    #x8C #x7A #x3B #xD9 #x87 #xD8 #x19 #x83 #xD8 #x07 #xB4 #x26 #x82 #x61 #xFA #x7A
    #x7C #x00 #x00 #x00 #x01 #x41 #x9A #x3B #x02 #x3F #x85 #x64 #xC9 #xF9 #xF0 #x39
    #x77 #x41 #x00 #x02 #x2F #xE8 #x41 #x24 #xC0 #x70 #x01 #x07 #x1B #x2F #x00 #x88
    #xA2 #x21 #x23 #x31 #x11 #x3E #xF0 #x38 #x11 #x1D #x2F #x00 #x77 #xDB #x7B #x66
    #x6D #x3F #xC3 #x10 #xFB #xC2 #x82 #x65 #x91 #xE3 #x2D #xF6 #x0F #x73 #xEA #xAE
    #x7F #x4C #x03 #x5D #xC8 #xF7 #xE0 #x8F #x11 #x1A #x3B #x80 #x92 #xF6 #x8E #xCF
    #xCE #x0C #xA6 #x65 #x9A #xFD #x9F #xFF #xE1 #x3D #x4B #xF1 #x94 #xBF #xD0 #x72
    #x6B #xC7 #x16 #xFD #xF2 #xA2 #x6A #x7A #x78 #x12 #xDF #xE0 #x34 #xD2 #x31 #xFF
    #x94 #xE5 #x77 #x6C #xC6 #xA8 #x69 #x16 #x5F #xD1 #x4E #xCD #x9B #xA7 #x80 #xC3
    #x90 #x85 #xA9 #x44 #x80 #x49 #xD7 #xDF #x5E #x0A #xAF #x1C #xFA #xF3 #xF3 #x0E
    #x60 #x04 #xDF #x35 #x5D #xBC #x88 #x6E #x6D #x62 #x61 #x88 #x19 #xA9 #xCE #x0C
    #x78 #xA6 #x5F #xEF #xBD #x6C #x46 #xCC #xB1 #xB7 #x3F #x9F #xF2 #x11 #x6E #xE6
    #x5E #xCC #xF3 #xFD #x7D #xCF #x58 #xA2 #xD3 #xC3 #x91 #x12 #xE5 #x61 #x18 #x6F
    #x06 #x02 #xC8 #x23 #x6D #x74 #x02 #x5D #x61 #xAA #xE7 #x80 #x20 #xBC #x93 #x17
    #xF0 #xA7 #x90 #xBF #x86 #x3F #xC2 #x90 #xC0 #xB2 #x67 #xC3 #xBE #x64 #x91 #x51
    #xFE #x01 #x37 #xAF #xF2 #x82 #x56 #x11 #x39 #xDC #xF8 #x24 #x7B #x63 #x5C #x1E
    #xB0 #x9F #x82 #xA8 #x6F #x8F #xE3 #xEF #xE1 #xA9 #xE5 #xE6 #x1F #x87 #xE9 #xA0
    #xE0 #xC0 #x00 #x1F #xC0 #x08 #x8F #xC2 #x8E #xE8 #x7E #x68 #x3D #x70 #xFE #xD3
    #xB2 #xE6 #x87 #xDB #x23 #x46 #x8D #xA9 #x82 #x60 #x06 #x18 #xA7 #xC0 #xA2 #xF5
    #x5B #xE8 #xA4 #x1C #x2F #x57 #xB5 #xEB #xDB #x53 #xE3 #xF5 #x56 #x18 #x87 #x7C
    #x05 #xBD #xA7 #xA0 #xF3 #x7D #x3F #xFF #x83 #x83 #x6D #x05 #x13 #xC0 #x99 #xF8
    #x22 #xDD #xC8 #xD0 #x6C #xDB #xB6 #xFC #x20 #xB3 #xB8 #x43 #x68 #xBD #xD6 #xD4
    #x08 #x29 #xE0 #xFF #xFF #x00 #xDF #x18 #xBD #xC5 #x31 #xF3 #xF9 #x7F #x08 #x7C
    #x33 #xFC #x04 #xD1 #x3B #xB5 #x6A #x01 #xD4 #x09 #x8E #xFA #xF6 #xFF #x87 #xCD
    #x84 #x17 #xC6 #xA1 #x08 #x45 #x72 #xD0 #xFE #xA7 #x4C #xBE #x1D #x83 #x0E #x22
    #x1A #xFC #xD9 #x01 #xD2 #x08 #x29 #xE7 #x7F #xC3 #xF9 #xDF #xFA #x0C #xC4 #x84
    #x75 #xE8 #x5C #xA4 #xC3 #x14 #x3D #x82 #x3D #x6F #x7F #xE5 #x0B #x8E #xBA #xD6
    #xB9 #x38 #xC7 #x2C #x76 #xC3 #x16 #x9F #x5C #x81 #xEB #xDD #x2C #x92 #x89 #xBD
    #xF8 #x45 #x5C #xC7 #xB2 #xE5 #xFD #xE5 #xF5 #xD0 #xF2 #x4F #xE1 #x0F #xA0 #xA3
    #x56 #x11 #xF0 #x8C #x9E #xCF #x04 #x39 #x7F #xF4 #x83 #x80 #x8A #x1B #xF5 #xDC
    #xA8 #x0F #xBE #x11 #xD2 #x77 #x00 #x11 #x7C #xE4 #x7D #x09 #xB4 #x38 #x30 #x4E
    #x13 #xD8 #x7E #x84 #x89 #xE9 #xB4 #x58 #x87 #xBD #x79 #xBF #x6B #x32 #x89 #x56
    #x04 #x03 #xD6 #x9F #xD7 #x25 #xEC #xC3 #xCE #x12 #x21 #xCB #xF7 #xCD #xFF #xAA
    #x07 #xF0 #xFE #xA9 #x2E #x69 #xE2 #xB0 #x86 #x10 #x21 #x77 #x7B #x08 #xFB #xCC
    #x09 #x30 #xE2 #x7F #xB8 #x02 #x5A #xE6 #x6B #x24 #xFF #xFE #x54 #xDC #x66 #x18
    #x20 #x11 #x9B #xD6 #x7D #x72 #x2F #xA5 #x54 #xAB #xA9 #xFA #x76 #xDE #xEC #x87
    #x5D #x45 #xD5 #xFA #xED #x94 #xED #x4E #xAF #x63 #x75 #xC5 #x60 #x06 #xD6 #xEA
    #x10 #xE1 #xE8 #xD3 #x67 #x3D #xF3 #x0A #x9A #xD7 #x5E #x0B #xC7 #x10 #x4B #xA1
    #x54 #x59 #xF5 #xF2 #x5F #xBA #x11 #x50 #xED #x1C #xBA #x61 #xBF #x2C #xDC #x99
    #xB4 #xC1 #xE0 #x03 #x5A #xEF #x01 #xBF #x1C #x94 #x57 #xDE #xFE #x44 #x07 #xEA
    #x8F #x1D #x68 #x8C #xD4 #xCB #x17 #xAB #xBF #x22 #x79 #x77 #xBE #x5D #x5B #x75
    #xBA #xD4 #x91 #xBB #x5D #xDE #x68 #xFB #xB7 #xE0 #x72 #xC2 #x16 #xC2 #x10 #x87
    #x61 #x1F #x6A #x32 #x38 #x34 #x78 #x1D #xE5 #x47 #xAB #xE7 #xFF #x7A #x1E #xE4
    #xD2 #xF5 #xFE #xBE #xC7 #x99 #x5B #x7F #xB2 #x87 #x4D #x47 #xCE #x27 #xD1 #x3F
    #x7D #xA7 #xBA #xE9 #x1B #xFD #x50 #x7D #x3E #xCC #xDF #xDB #x9B #x55 #x2D #xD7
    #xD7 #x96 #xE1 #x24 #xF0 #xB5 #x3D #xA5 #xC6 #x08 #xA5 #x56 #xE9 #xC7 #xFF #x0D
    #x89 #x4B #x47 #xF8 #xD5 #x01 #x31 #x8A #xBD #x9F #xFE #xFD #xA1 #xA9 #xED #xA2
    #x5B #xAA #x3F #xB8 #x0D #x9C #xF2 #x65 #x99 #x47 #x24 #x7E #xF8 #x89 #x6F #x6F
    #xAB #xF7 #xFB #x7E #xED #x58 #x48 #x64 #x1C #x4B #x86 #x2B #xCF
)))

(defparameter *mh264-odd98-idx*
  (make-array 8 :element-type '(unsigned-byte 16)
              :initial-contents '(0 2377 2377 585 2962 247 3209 195)))
(defparameter *mh264-odd98-hash*
  (make-array 4 :element-type '(unsigned-byte 32)
              :initial-contents '(#xFFA28AE5 #x7C909D8C #x8B38D337 #x8A265F20)))

(defparameter *mh264-pcavlc-idx*
  (make-array 4 :element-type '(unsigned-byte 16)
              :initial-contents '(0 3489 3489 764)))
(defparameter *mh264-pcavlc-hash*
  (make-array 2 :element-type '(unsigned-byte 32)
              :initial-contents '(#x0917894B #xA7283E0A)))

(defparameter *mh264-fails* 0)

(defun mh264-check (name ok)
  (declare (type u32 ok))
  (host-write-string name)
  (host-write-string ": ")
  (if (/= ok 0)
      (host-write-string "PASS")
      (progn
        (setq *mh264-fails* (+ *mh264-fails* 1))
        (host-write-string "FAIL")))
  (host-newline)
  nil)

(defun mh264-fnv-step (h b)
  (declare (type u32 h b))
  (wrap 32 (* (logxor h (logand b #xFF)) 16777619)))

(defun mh264-hash-yuv420 (hu)
  (declare (type u32 hu))
  (let* ((w (media-lisp-width hu))
         (ht (media-lisp-height hu))
         (cw (ash (+ w 1) -1))
         (ch (ash (+ ht 1) -1))
         (h 2166136261))
    (declare (type u32 w ht cw ch h))
    (dotimes (i (* w ht))
      (setq h (mh264-fnv-step h (the u32 (media-lisp-sample hu 0 i)))))
    (dotimes (i (* cw ch))
      (setq h (mh264-fnv-step h (the u32 (media-lisp-sample hu 1 i)))))
    (dotimes (i (* cw ch))
      (setq h (mh264-fnv-step h (the u32 (media-lisp-sample hu 2 i)))))
    h))

(defun mh264-feed (hu arr off len)
  (declare (type u32 hu off len))
  (dotimes (i len)
    (media-lisp-put hu i (aref arr (+ off i))))
  nil)

(defun mh264-test-odd98-display-and-flush ()
  (let ((h (media-lisp-open media-h264)))
    (declare (type s32 h))
    (let ((hu (the u32 h))
          (ok (if (>= h 0) 1 0))
          (out 0))
      (declare (type u32 hu ok out))
      (when (= ok 1)
        (dotimes (a 4)
          (let* ((off (aref *mh264-odd98-idx* (* a 2)))
                 (len (aref *mh264-odd98-idx* (+ (* a 2) 1)))
                 (r (progn (mh264-feed hu *mh264-odd98* off len)
                           (media-lisp-decode hu len))))
            (declare (type u32 off len) (type s32 r))
            (when (< r 0) (setq ok 0))
            (when (> r 0)
              (when (or (>= out 4)
                        (/= (media-lisp-width hu) 98)
                        (/= (media-lisp-height hu) 70)
                        (/= (mh264-hash-yuv420 hu) (aref *mh264-odd98-hash* out)))
                (setq ok 0))
              (setq out (+ out 1)))))
        ;; Drain remaining reordered frames via MEDIA-LISP-FLUSH
        (loop
          (let ((r (media-lisp-flush hu)))
            (declare (type s32 r))
            (when (<= r 0) (return))
            ;; Decode while draining must be refused
            (when (= out 2)
              (mh264-feed hu *mh264-odd98* 0 16)
              (when (/= (media-lisp-decode hu 16) host-media-invalid)
                (setq ok 0)))
            (when (or (>= out 4)
                      (/= (media-lisp-width hu) 98)
                      (/= (media-lisp-height hu) 70)
                      (/= (mh264-hash-yuv420 hu) (aref *mh264-odd98-hash* out)))
              (setq ok 0))
            (setq out (+ out 1))))
        (when (/= out 4) (setq ok 0))
        (media-lisp-close hu))
      (mh264-check "h264 odd98 98x70 cabac i/p/b display-order + flush" ok)))
  nil)

(defun mh264-test-odd98-nvdec ()
  (let ((h (media-lisp-open-config media-h264 0 0 1 0 0)))
    (declare (type s32 h))
    (let ((hu (the u32 h))
          (ok (if (>= h 0) 1 0))
          (seen 0))
      (declare (type u32 hu ok seen))
      (when (= ok 1)
        (dotimes (a 4)
          (let* ((off (aref *mh264-odd98-idx* (* a 2)))
                 (len (aref *mh264-odd98-idx* (+ (* a 2) 1)))
                 (r (progn (mh264-feed hu *mh264-odd98* off len)
                           (media-lisp-decode hu len))))
            (declare (type u32 off len) (type s32 r))
            (if (/= r 1)
                (setq ok 0)
                (let ((hh (mh264-hash-yuv420 hu))
                      (hit 0))
                  (declare (type u32 hh hit))
                  (dotimes (k 4)
                    (when (= hh (aref *mh264-odd98-hash* k))
                      (setq hit (ash 1 k))))
                  (when (= hit 0) (setq ok 0))
                  (setq seen (logior seen hit))))))
        ;; Decode-order mode outputs every frame immediately, so flush returns 0
        (when (or (/= seen #xF) (/= (media-lisp-flush hu) 0))
          (setq ok 0))
        (media-lisp-close hu))
      (mh264-check "h264 odd98 nvdec align1 decode-order" ok)))
  nil)

(defun mh264-test-pcavlc-and-image ()
  (let ((h (media-lisp-open media-h264)))
    (declare (type s32 h))
    (let ((hu (the u32 h))
          (ok (if (>= h 0) 1 0))
          (out 0))
      (declare (type u32 hu ok out))
      (when (= ok 1)
        (let ((img-ok 0))
          (declare (type u32 img-ok))
          (dotimes (a 2)
            (let* ((off (aref *mh264-pcavlc-idx* (* a 2)))
                   (len (aref *mh264-pcavlc-idx* (+ (* a 2) 1)))
                   (r (progn (mh264-feed hu *mh264-pcavlc* off len)
                             (media-lisp-decode hu len))))
              (declare (type u32 off len) (type s32 r))
              (when (< r 0) (setq ok 0))
              (when (> r 0)
                (when (or (>= out 2)
                          (/= (media-lisp-width hu) 176)
                          (/= (media-lisp-height hu) 144)
                          (/= (mh264-hash-yuv420 hu) (aref *mh264-pcavlc-hash* out)))
                  (setq ok 0))
                (setq out (+ out 1))
                (when (= out 2)
                  (let ((ir (media-lisp-image hu #x00030000 (* 176 4) media-pixel-rgba))
                        (u0 (media-lisp-sample hu 1 0))
                        (v0 (media-lisp-sample hu 2 0))
                        (uv0 (media-lisp-sample hu 8 0)))
                    (declare (type s32 ir u0 v0 uv0))
                    (when (and (= ir 0) (= (mem-read 8 #x00030003) 255)
                               (= (logand (wrap 32 uv0) #xFF) (the u32 u0))
                               (= (logand (ash (wrap 32 uv0) -8) #xFF) (the u32 v0)))
                      (setq img-ok 1)))))))
          (loop
            (let ((r (media-lisp-flush hu)))
              (declare (type s32 r))
              (when (<= r 0) (return))
              (when (or (>= out 2)
                        (/= (mh264-hash-yuv420 hu) (aref *mh264-pcavlc-hash* out)))
                (setq ok 0))
              (setq out (+ out 1))
              (when (= out 2)
                (let ((ir (media-lisp-image hu #x00030000 (* 176 4) media-pixel-rgba))
                      (u0 (media-lisp-sample hu 1 0))
                      (v0 (media-lisp-sample hu 2 0))
                      (uv0 (media-lisp-sample hu 8 0)))
                  (declare (type s32 ir u0 v0 uv0))
                  (when (and (= ir 0) (= (mem-read 8 #x00030003) 255)
                             (= (logand (the u32 uv0) #xFF) (the u32 u0))
                             (= (logand (ash (the u32 uv0) -8) #xFF) (the u32 v0)))
                    (setq img-ok 1))))))
          (when (or (/= out 2) (= img-ok 0)) (setq ok 0)))
        (media-lisp-close hu))
      (mh264-check "h264 pcavlc 176x144 cavlc i/p + rgba + nv12" ok)))
  nil)

(defun mh264-test-errors ()
  (let ((h (media-lisp-open media-h264)))
    (declare (type s32 h))
    (let ((hu (the u32 h)) (ok 1))
      (declare (type u32 hu ok))
      ;; Empty packet refused
      (when (>= (media-lisp-decode hu 0) 0) (setq ok 0))
      ;; Non-zero forbidden_zero_bit refused
      (media-lisp-put hu 0 0) (media-lisp-put hu 1 0) (media-lisp-put hu 2 1) (media-lisp-put hu 3 #x87)
      (when (>= (media-lisp-decode hu 4) 0) (setq ok 0))
      ;; Slice before any SPS/PPS refused
      (media-lisp-put hu 0 0) (media-lisp-put hu 1 0) (media-lisp-put hu 2 1)
      (media-lisp-put hu 3 #x65) (media-lisp-put hu 4 #x88) (media-lisp-put hu 5 #x80)
      (when (>= (media-lisp-decode hu 6) 0) (setq ok 0))
      (media-lisp-close hu)
      (mh264-check "h264 err malformed/empty/missing-sps" ok)))
  nil)

(define-entry main "main" ()
  (setq *mh264-fails* 0)
  (mh264-test-odd98-display-and-flush)
  (mh264-test-odd98-nvdec)
  (mh264-test-pcavlc-and-image)
  (mh264-test-errors)
  (host-write-string "fails=")
  (host-write-udec *mh264-fails*)
  (host-newline)
  nil)
