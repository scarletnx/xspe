@ SPDX-License-Identifier: GPL-3.0-or-later
@ gx3d9.s - nds_raster_check's ARM9 program (mkcard.cmake), at 02000000h: our own code, no game content.
@ Enables Engine A (BG0=3D), Engine B (magenta backdrop), and both 3D engines, then submits one red triangle
@ each VBlank so --raster 1 --raster-check 1 exercises board-open -> gx-card-open -> gx-card-render alongside 2D GPU.
        .syntax unified
        .arm
        .text
start:
        ldr     r10, =0x04000000
        ldr     r0, =0x820F             @ POWCNT1: LCDs, 2D A, 3D render, 3D geom, 2D B, A on top
        ldr     r1, =0x304
        strh    r0, [r10, r1]
        ldr     r0, =0x00010108         @ DISPCNT A: mode 0, BG0 on, BG0 = 3D
        str     r0, [r10]
        ldr     r0, =0x00010000         @ DISPCNT B: mode 0, backdrop only
        ldr     r1, =0x1000
        str     r0, [r10, r1]
        ldr     r0, =0x05000400         @ palette B[0]: magenta
        ldr     r1, =0x7C1F
        strh    r1, [r0]
        mov     r0, #0                  @ DISP3DCNT: basic shading
        strh    r0, [r10, #0x60]
        ldr     r0, =0x001F7C00         @ CLEAR_COLOR: blue (0x7C00), alpha 31
        ldr     r1, =0x350
        str     r0, [r10, r1]
        ldr     r0, =0x7FFF             @ CLEAR_DEPTH
        ldr     r1, =0x354
        strh    r0, [r10, r1]
frame_loop:
        ldr     r0, =0xBF00FF00         @ VIEWPORT: (0,0)-(255,191)
        ldr     r1, =0x580
        str     r0, [r10, r1]
        mov     r0, #0                  @ MTX_MODE = PROJECTION
        ldr     r1, =0x440
        str     r0, [r10, r1]
        ldr     r1, =0x454              @ MTX_IDENTITY
        str     r0, [r10, r1]
        mov     r0, #1                  @ MTX_MODE = POSITION
        ldr     r1, =0x440
        str     r0, [r10, r1]
        mov     r0, #0                  @ MTX_IDENTITY
        ldr     r1, =0x454
        str     r0, [r10, r1]
        ldr     r0, =0x001F00C0         @ POLYGON_ATTR: front+back, alpha=31
        ldr     r1, =0x4A4
        str     r0, [r10, r1]
        mov     r0, #0                  @ BEGIN_VTXS: TRIANGLES
        ldr     r1, =0x500
        str     r0, [r10, r1]
        mov     r0, #0x1F               @ COLOR: red
        ldr     r1, =0x480
        str     r0, [r10, r1]
        ldr     r1, =0x48C              @ VTX_16
        ldr     r0, =0x0800F800         @ v0: (-0.5, 0.5, 0)
        str     r0, [r10, r1]
        mov     r0, #0
        str     r0, [r10, r1]
        ldr     r0, =0x08000800         @ v1: (0.5, 0.5, 0)
        str     r0, [r10, r1]
        mov     r0, #0
        str     r0, [r10, r1]
        ldr     r0, =0xF8000000         @ v2: (0.0, -0.5, 0)
        str     r0, [r10, r1]
        mov     r0, #0
        str     r0, [r10, r1]
        mov     r0, #0                  @ END_VTXS
        ldr     r1, =0x504
        str     r0, [r10, r1]
        ldr     r1, =0x540              @ SWAP_BUFFERS
        str     r0, [r10, r1]
wait_vbl:
        ldrh    r0, [r10, #6]           @ VCOUNT
        cmp     r0, #192
        blt     wait_vbl
wait_vis:
        ldrh    r0, [r10, #6]
        cmp     r0, #192
        bge     wait_vis
        b       frame_loop
        .ltorg
