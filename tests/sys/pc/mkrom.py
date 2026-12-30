#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""mkrom.py DIR: a ROM set of this project's own for the generic XT (DIR/machines/genxt/pcxt.rom, 8 KiB) and a floppy
images (DIR/boot360.img, DIR/boot1440.img).

The ROM asks the processor what tells the 8086 and the 80186 apart ([IAPX86] and the 8086's own manual): FLAGS 15:12
read as ones, a shift by 33 that shifts 33 places, PUSH SP that stores the decremented SP. It writes a letter for each
to the CGA's text, then "OK", and halts. The floppy's boot sector, for real firmware, writes a line with INT 10h."""
import os
import sys

out = sys.argv[1]


def rom():
    c = bytearray()
    c += b'\xFA\xFC\x31\xC0\x8E\xD0\xBC\x00\x04'            # cli; cld; ss:sp = 0:400h
    c += b'\xBA\xD8\x03\xB0\x29\xEE'                        # the CGA's mode: 80 columns, on
    c += b'\xB8\x00\xB8\x8E\xC0\x31\xFF\xB4\x07'            # es:di = B800:0, ah = 7

    def put(ch):
        return bytes([0xB4, 0x07, 0xB0, ord(ch), 0xAB])     # mov ah,7; mov al,ch; stosw

    def when(jump, ch):
        # the letter unless JUMP (a condition's opcode) skips it, then "-"
        return bytes([jump, 7]) + put(ch) + b'\xEB\x05' + put('-')

    c += b'\x9C\x58\x80\xE4\xF0\x80\xFC\xF0' + when(0x75, 'F')      # pushf; pop ax; and ah,F0h; cmp ah,F0h
    c += b'\xB1\x21\xB8\x01\x00\xD3\xE0\x09\xC0' + when(0x75, 'S')  # mov cl,33; mov ax,1; shl ax,cl; or ax,ax
    c += b'\x54\x58\x39\xE0' + when(0x74, 'P')                      # push sp; pop ax; cmp ax,sp
    for ch in 'OK':
        c += put(ch)
    c += b'\xF4\xEB\xFD'
    r = bytearray(c.ljust(0x1FF0, b'\xFF'))
    r += b'\xEA\x00\xE0\x00\xF0'                            # jmp F000:E000
    return bytes(r.ljust(0x2000, b'\xFF'))


def floppy():
    code = bytes([0x31, 0xC0, 0x8E, 0xD8, 0x8E, 0xD0, 0xBC, 0x00, 0x7C, 0xFC, 0xBE, 0x1E, 0x7C,   # ds:si = the text
                  0xAC, 0x08, 0xC0, 0x74, 0x09, 0xB4, 0x0E, 0xBB, 0x07, 0x00, 0xCD, 0x10, 0xEB, 0xF2,
                  0xF4, 0xEB, 0xFD])
    s = (code + b'\r\nXSPE BOOT SECTOR RAN\r\n\0').ljust(510, b'\0') + b'\x55\xAA'
    return s


if __name__ == '__main__':
    d = os.path.join(out, 'machines', 'genxt')
    os.makedirs(d, exist_ok=True)
    open(os.path.join(d, 'pcxt.rom'), 'wb').write(rom())
    for kib in (360, 1440):
        open(os.path.join(out, 'boot%d.img' % kib), 'wb').write(floppy().ljust(kib * 1024, b'\0'))
