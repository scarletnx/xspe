# SPDX-License-Identifier: GPL-3.0-or-later
# wii_rec's DOL (mkdol.cmake): assembled for 32-bit big-endian PowerPC (Broadway).
# Checks PVR (00087102h), HW_VERSION (00000021h), IOS /dev/es ES_GETDEVICEID (04000001h),
# IOS_CLOSE (0), a native loop of 100 addi by 3 (12Ch), and sentinel 600D600Dh in MEM2 at
# 90200000h (physical 10200000h, inspected via --peek 0x10200000), plus fills a small XFB in MEM2.
        .text
header:
        .long   code - header           # text section 0 offset
        .fill   6, 4, 0
        .fill   11, 4, 0                # data section offsets
        .long   0x80004000              # text section 0 address
        .fill   6, 4, 0
        .fill   11, 4, 0
        .long   end - code              # text section 0 size
        .fill   6, 4, 0
        .fill   11, 4, 0
        .long   0, 0                    # BSS: none
        .long   0x80004000              # entry
        .org    0x100
code:
        lis     31, 0x9020              # results in MEM2 (cached via DBAT4 -> phys 10200000h)
        # 00h: Broadway PVR (00087102h)
        mfspr   3, 287
        stw     3, 0(31)
        # 04h: Hollywood HW_VERSION at CD800214h (00000021h)
        lis     3, 0xCD80
        lwz     4, 0x214(3)
        stw     4, 4(31)
        # 08h/0Ch: IOS IPC /dev/es open -> ES_GETDEVICEID -> close
        lis     3, 0xCD00               # Hollywood IPC base
        lis     5, 0xD000
        ori     5, 5, 0x2000            # path string "/dev/es\0" in MEM2 uncached
        lis     6, 0x2F64
        ori     6, 6, 0x6576
        stw     6, 0(5)
        lis     6, 0x2F65
        ori     6, 6, 0x7300
        stw     6, 4(5)
        # IOS_OPEN at phys 10002100h
        lis     5, 0xD000
        ori     5, 5, 0x2100
        li      6, 1
        stw     6, 0(5)                 # cmd = IOS_OPEN
        li      6, -1
        stw     6, 4(5)
        li      6, 0
        stw     6, 8(5)
        lis     6, 0x1000
        ori     6, 6, 0x2000
        stw     6, 12(5)
        li      6, 0
        stw     6, 16(5)
        lis     6, 0x1000
        ori     6, 6, 0x2100
        stw     6, 0(3)                 # HW_IPC_PPCMSG
        li      6, 1
        stw     6, 4(3)                 # HW_IPC_PPCCTRL = X1
        lwz     10, 4(5)                # r10 = fd
        li      6, 6
        stw     6, 4(3)                 # clear Y1/Y2
        # IOS_IOCTLV ES_GETDEVICEID (#x07)
        lis     7, 0xD000
        ori     7, 7, 0x2180
        lis     6, 0x1000
        ori     6, 6, 0x2200
        stw     6, 0(7)                 # vec[0].ptr
        li      6, 4
        stw     6, 4(7)                 # vec[0].len
        li      6, 7
        stw     6, 0(5)                 # cmd = IOS_IOCTLV
        li      6, -1
        stw     6, 4(5)
        stw     10, 8(5)                # fd
        li      6, 7
        stw     6, 12(5)                # ES_GETDEVICEID
        li      6, 0
        stw     6, 16(5)
        li      6, 1
        stw     6, 20(5)
        lis     6, 0x1000
        ori     6, 6, 0x2180
        stw     6, 24(5)
        lis     6, 0x1000
        ori     6, 6, 0x2100
        stw     6, 0(3)
        li      6, 1
        stw     6, 4(3)
        li      6, 6
        stw     6, 4(3)
        lis     8, 0xD000
        ori     8, 8, 0x2200
        lwz     9, 0(8)
        stw     9, 8(31)                # 08h: 04000001h
        # IOS_CLOSE
        li      6, 2
        stw     6, 0(5)
        li      6, -1
        stw     6, 4(5)
        stw     10, 8(5)
        lis     6, 0x1000
        ori     6, 6, 0x2100
        stw     6, 0(3)
        li      6, 1
        stw     6, 4(3)
        lwz     9, 4(5)
        stw     9, 12(31)               # 0Ch: 00000000h
        li      6, 6
        stw     6, 4(3)
        # 10h: native loop of 100 addi by 3 -> 300 (12Ch)
        li      3, 0
        li      6, 100
        mtctr   6
1:      addi    3, 3, 3
        bdnz    1b
        stw     3, 16(31)
        # 14h: sentinel 600D600Dh
        lis     5, 0x600D
        ori     5, 5, 0x600D
        stw     5, 20(31)
2:      b       2b
end:
