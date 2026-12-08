@ ctrload.s - the loader tests' program, the code of mkctr.c's NCCHs: what the loader placed and what fs:USER and
@ am:app read of the game, its update and its DLC.
@ SPDX-License-Identifier: GPL-3.0-or-later
@
@ Raw code at 00100000h, one page at most (mkctr.c makes the ExHeader, the read-only segment after it and the
@ RomFSs). It says through OutputDebugString, each line its own:
@   - the read-only segment's text: which NCCH's code runs ("game" or "update");
@   - SelfNCCH's RomFS (file path type 0) and the update's (5): the bytes at 0 and at 1003h of level 3, where mkctr
@     writes what they are;
@   - am:app's GetDLCContentInfoCount and ListDLCContentInfos for the game's DLC title, and the NCCH archive's
@     read of the game's own RomFS and of the DLC's contents 1, 2 (which the CIA leaves out) and 0;
@   - the NCCH archive's Mii data archive (0004009B00010202): its RomFS's header and CFL_Res.dat's first word.
@ REPORT says "ctrload: <what> R0 R1 R2": the SVC's result, the reply's result and the word the line names.
        .syntax unified
        .arm
        .text
        .include "ctrtest.inc"

        .equ    TITLE_LO, 0x0F800100    @ mkctr.c's game: 000400000F800100
        .equ    APP_HI, 0x00040000
        .equ    DLC_HI, 0x0004008C

        .macro  word i, value
        ldr     r0, =\value
        str     r0, [r10, #(0x80+4*\i)]
        .endm
        .macro  wordr9 i, off
        add     r0, r9, #\off
        str     r0, [r10, #(0x80+4*\i)]
        .endm
        @ the request in the command buffer to the session in REG; r1 the reply's result, r2 its word 2
        .macro  request reg
        mov     r0, \reg
        svc     0x32
        ldr     r1, [r10, #0x84]
        ldr     r2, [r10, #0x88]
        .endm

code:   sub     sp, sp, #0x200
        mov     r9, sp                  @ r9: the work area, 200h bytes
        mrc     p15, 0, r10, c13, c0, 3 @ r10: the TLS, its command buffer at 80h
        ldr     r0, =0x00101000         @ the read-only segment's text
        mov     r1, #32
        svc     0x3D

        ldr     r1, fsname
        ldr     r2, fsname+4
        mov     r3, #7
        mov     lr, pc
        b       service
        mov     r11, r0                 @ r11: fs:USER
        word    0, 0x08010002           @ Initialize(the process)
        word    1, 0x20
        word    2, 0
        request r11

        mov     r4, #0
        mov     lr, pc
        b       selfread
        mov     r4, #5
        mov     lr, pc
        b       selfread

        ldr     r1, amname
        ldr     r2, amname+4
        mov     r3, #6
        mov     lr, pc
        b       service
        mov     r8, r0                  @ r8: am:app
        word    0, 0x100100C0           @ GetDLCContentInfoCount(media 1, the DLC title)
        word    1, 1
        word    2, TITLE_LO
        word    3, DLC_HI
        request r8
        report  "GetDLCContentInfoCount"
        word    0, 0x10030142           @ ListDLCContentInfos(4, media 1, the DLC title, from 0; 60h bytes)
        word    1, 4
        word    2, 1
        word    3, TITLE_LO
        word    4, DLC_HI
        word    5, 0
        word    6, (0x60<<4)|0xC
        wordr9  7, 0x140
        mov     r0, #0
        str     r0, [r9, #(0x140+24)]
        str     r0, [r9, #(0x140+24+16)]
        request r8
        report  "ListDLCContentInfos"
        ldr     r0, [r9, #(0x140+24)]   @ the second entry: its index and type, its state
        ldr     r1, [r9, #(0x140+24+16)]
        and     r1, r1, #0xFF
        ldr     r2, [r9, #(0x140+48+16)] @ the third's state
        and     r2, r2, #0xFF
        report  "the second entry, its state, the third's state"

        ldr     r5, =APP_HI             @ the NCCH archive: the game's own RomFS
        mov     r6, #0
        mov     lr, pc
        b       ncchread
        ldr     r5, =DLC_HI             @ the DLC's contents 1, 2 and 0
        mov     r6, #1
        mov     lr, pc
        b       ncchread
        mov     r6, #2
        mov     lr, pc
        b       ncchread
        mov     r6, #0
        mov     lr, pc
        b       ncchread
        mov     lr, pc
        b       miiread
        svc     0x03

@ SelfNCCH's file of type r4, opened; 32 bytes read at 0 and at 1003h and said
selfread:
        push    {r4-r7, lr}
        str     r4, [r9, #0x100]        @ its path: the type, 8 bytes of zeros
        mov     r0, #0
        str     r0, [r9, #0x104]
        str     r0, [r9, #0x108]
        str     r0, [r9, #0x110]        @ the archive's path: empty
        word    0, 0x08030204           @ OpenFileDirectly(0, SelfNCCH, empty, binary of 12, read, 0)
        word    1, 0
        word    2, 3
        word    3, 1
        word    4, 1
        word    5, 2
        word    6, 12
        word    7, 1
        word    8, 0
        word    9, (1<<14)|0x802
        wordr9  10, 0x110
        word    11, (12<<14)|2
        wordr9  12, 0x100
        request r11
        ldr     r5, [r10, #0x8C]
        mov     r2, r4
        report  "OpenFileDirectly SelfNCCH, the type"
        mov     r0, r5
        mov     r1, #0
        mov     lr, pc
        b       fileread
        mov     r0, r5
        ldr     r1, =0x1003
        mov     lr, pc
        b       fileread
        mov     r0, r5
        svc     0x23
        pop     {r4-r7, pc}

@ the NCCH archive's file of title r5:TITLE_LO, content r6, section 0 (the RomFS), opened; 32 bytes read at 0 and
@ at 1003h and said
ncchread:
        push    {r4-r7, lr}
        ldr     r0, =TITLE_LO           @ the archive's path: the title, media 1, a word
        str     r0, [r9, #0x100]
        str     r5, [r9, #0x104]
        mov     r0, #1
        str     r0, [r9, #0x108]
        mov     r0, #0
        str     r0, [r9, #0x10C]
        str     r0, [r9, #0x110]        @ the file's path: open type 0, the content, section 0, no name
        str     r6, [r9, #0x114]
        str     r0, [r9, #0x118]
        str     r0, [r9, #0x11C]
        str     r0, [r9, #0x120]
        word    0, 0x08030204           @ OpenFileDirectly(0, the NCCH archive, binary of 16, binary of 20, read, 0)
        word    1, 0
        word    2, 0x2345678A
        word    3, 2
        word    4, 16
        word    5, 2
        word    6, 0x14
        word    7, 1
        word    8, 0
        word    9, (16<<14)|0x802
        wordr9  10, 0x100
        word    11, (0x14<<14)|2
        wordr9  12, 0x110
        request r11
        ldr     r7, [r10, #0x8C]
        mov     r12, r1                 @ the result, past REPORT (which keeps r12)
        mov     r2, r6
        report  "OpenFileDirectly NCCH, the content"
        cmp     r12, #0
        popne   {r4-r7, pc}
        mov     r0, r7
        mov     r1, #0
        mov     lr, pc
        b       fileread
        mov     r0, r7
        ldr     r1, =0x1003
        mov     lr, pc
        b       fileread
        mov     r0, r7
        svc     0x23
        pop     {r4-r7, pc}

@ the Mii data archive (the NCCH archive's title 0004009B00010202 on the NAND, content 0, its RomFS) opened: its
@ RomFS header's size and its data's place, then the first word of CFL_Res.dat there (its sections and version)
miiread:
        push    {r4-r7, lr}
        ldr     r0, =0x00010202         @ the archive's path: the title, media 0 (the NAND), a word
        str     r0, [r9, #0x100]
        ldr     r0, =0x0004009B
        str     r0, [r9, #0x104]
        mov     r0, #0
        str     r0, [r9, #0x108]
        str     r0, [r9, #0x10C]
        str     r0, [r9, #0x110]        @ the file's path: open type 0, content 0, section 0, no name
        str     r0, [r9, #0x114]
        str     r0, [r9, #0x118]
        str     r0, [r9, #0x11C]
        str     r0, [r9, #0x120]
        word    0, 0x08030204           @ OpenFileDirectly(0, the NCCH archive, binary of 16, binary of 20, read, 0)
        word    1, 0
        word    2, 0x2345678A
        word    3, 2
        word    4, 16
        word    5, 2
        word    6, 0x14
        word    7, 1
        word    8, 0
        word    9, (16<<14)|0x802
        wordr9  10, 0x100
        word    11, (0x14<<14)|2
        wordr9  12, 0x110
        request r11
        ldr     r7, [r10, #0x8C]
        mov     r12, r1
        mov     r2, #0
        report  "OpenFileDirectly NCCH, the Mii data archive"
        cmp     r12, #0
        popne   {r4-r7, pc}
        mov     r0, r7
        mov     r1, #0
        mov     lr, pc
        b       binread
        ldr     r0, [r9, #0x1C0]        @ the RomFS header's size (28h), its data's place (in r5: REPORT takes r4)
        ldr     r5, [r9, #(0x1C0+36)]
        mov     r1, r5
        mov     r2, #0
        report  "the Mii data archive's RomFS: its header, its data"
        mov     r0, r7
        mov     r1, r5
        mov     lr, pc
        b       binread
        ldr     r0, [r9, #0x1C0]        @ CFL_Res.dat's sections (20) and version (509h)
        mov     r1, #0
        mov     r2, #0
        report  "CFL_Res.dat's sections and version"
        mov     r0, r7
        svc     0x23
        pop     {r4-r7, pc}

@ 64 bytes of the file session r0 at offset r1 read to r9 + 1C0h (a RomFS header's 28h whole)
binread:
        push    {r4-r6, lr}
        ldr     r2, =0x080200C2         @ Read(offset, 64; the buffer)
        str     r2, [r10, #0x80]
        str     r1, [r10, #0x84]
        mov     r2, #0
        str     r2, [r10, #0x88]
        mov     r2, #64
        str     r2, [r10, #0x8C]
        ldr     r2, =(64<<4)|0xC
        str     r2, [r10, #0x90]
        add     r2, r9, #0x1C0
        str     r2, [r10, #0x94]
        svc     0x32
        pop     {r4-r6, pc}

@ 32 bytes of the file session r0 at offset r1 read and said (to their first NUL)
fileread:
        push    {r4-r6, lr}
        mov     r6, r0
        mov     r5, r1
        mov     r0, #0
        str     r0, [r9, #0x1E0]        @ the bytes' end, whatever the read gives
        ldr     r0, =0x080200C2         @ Read(offset, 32; the buffer)
        str     r0, [r10, #0x80]
        str     r5, [r10, #0x84]
        mov     r0, #0
        str     r0, [r10, #0x88]
        mov     r0, #32
        str     r0, [r10, #0x8C]
        ldr     r0, =(32<<4)|0xC
        str     r0, [r10, #0x90]
        add     r0, r9, #0x1C0
        str     r0, [r10, #0x94]
        mov     r0, r6
        svc     0x32
        add     r0, r9, #0x1C0
        ldr     r1, [r10, #0x88]
        svc     0x3D
        pop     {r4-r6, pc}

fsname: .ascii  "fs:USER\0"
amname: .ascii  "am:app\0\0"
        ctr_service_routines
        ctr_report_routines ctrload
        .ltorg
code_end:
