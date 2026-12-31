<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# The PCs, board by board

[`src/sys/pc`](../../src/sys/pc/README.md) has a row for each machine of 86Box's table. The table of how far each one
gets is written by `tests/sys/pc/boards.py` from runs of the real firmware (86Box's ROM set, the user's).

| Board | Name | Processor | Reaches | |
|---|---|---|---|---|
| `ibmpc` | [8088] IBM PC (1981) | i8086 | boots |  |
| `ibmpc82` | [8088] IBM PC (1982) | i8086 | boots |  |
| `ibmpcjr` | [8088] IBM PCjr | i8086 | missing | pcjr, i8255, sn76489, fdc-pcjr, keyboard-controller |
| `ibmpcjx` | [8088] IBM PC JX | i8086 | missing | pcjx-video, fdc-pcjx, i8255, pcjx, on-board-video, keyboard-controller |
| `ibm5140` | [8088] IBM PC Convertible | i8086 | missing | fdc-ibm5140, ibm5140-power, ibm5140, on-board-video, keyboard-controller |
| `ibmxt` | [8088] IBM XT (1982) | i8086 | boots |  |
| `ibmxt86` | [8088] IBM XT (1986) | i8086 | screen | POST 03 |
| `ibm3270pc` | [8088] IBM 3270 PC | i8086 | missing | ibm3270pc-vid, kbc-3270pc |
| `americxt` | [8088] American XT Computer | i8086 | post | no POST code, the processor stopped at 000F6000 |
| `amixt` | [8088] AMI XT clone | i8086 | boots |  |
| `ataripc3` | [8088] Atari PC 3 | i8086 | no file |  |
| `bw230` | [8088] Bondwell BW230 | i8086 | boots |  |
| `mpc1600` | [8088] CDP MPC-1600 | i8086 | boots |  |
| `portable` | [8088] Compaq Portable | i8086 | missing | kbc-xt-compaq |
| `dtk` | [8088] DTK PIM-TB10-Z | i8086 | boots |  |
| `pcspirit` | [8088] Eagle PC Spirit | i8086 | boots |  |
| `ergodatawxt` | [8088] ERGODATA Wild XT | i8086 | boots |  |
| `genxt` | [8088] Generic XT clone | i8086 | post | no POST code |
| `glabios` | [8088] GLaBIOS | i8086 | boots |  |
| `top88` | [8088] Hyosung Topstar 88T | i8086 | boots |  |
| `super16t` | [8088] Hyundai SUPER-16T | i8086 | missing | kbc-xt-hyundai |
| `super16te` | [8088] Hyundai SUPER-16TE | i8086 | missing | kbc-xt-hyundai |
| `jukopc` | [8088] Juko ST | i8086 | missing | kbc-xt-jukost, jukopc |
| `kaypropc` | [8088] Kaypro PC | i8086 | boots |  |
| `pc500` | [8088] Multitech PC-500 | i8086 | missing | rtc58167 |
| `pc500plus` | [8088] Multitech PC-500+ | i8086 | missing | rtc58167 |
| `pc700` | [8088] Multitech PC-700 | i8086 | boots |  |
| `pc4i` | [8088] NCR PC4i | i8086 | boots |  |
| `cp1000` | [8088] Novotec CP-1000 | i8086 | boots |  |
| `m19` | [8088] Olivetti M19 | i8086 | missing | kbc-xt-olivetti, m19-vid |
| `openxt` | [8088] OpenXT | i8086 | screen | no POST code |
| `p3105` | [8088] Philips P3105/NMS9100 | i8086 | missing | xta-hd20 |
| `pxxt` | [8088] Phoenix XT clone | i8086 | boots |  |
| `pravetz16` | [8088] Pravetz 16 | i8086 | post | POST 05 |
| `mxl7t` | [8088] Pravetz-16ES | i8086 | boots |  |
| `pravetz16s` | [8088] Pravetz 16S | i8086 | boots |  |
| `pb8810` | [8088] Samsung SPC-3000V | i8086 | boots |  |
| `sansx16` | [8088] Sanyo SX-16 | i8086 | disk | no POST code |
| `europc` | [8088] Schneider EuroPC | i8086 | missing | europc |
| `pcxt` | [8088] Super PC | i8086 | boots | BASIC in ROM |
| `tandy1000sx` | [8088] Tandy 1000 SX | i8086 | missing | kbc-tandy, tandy-1000-video, fdc-xt-tandy |
| `tandy1000hx` | [8088] Tandy 1000 HX | i8086 | missing | kbc-tandy, tandy-1000hx-video, fdc-xt-tandy |
| `to16` | [8088] Thomson TO16 | i8086 | missing | rtc58167 |
| `t1000` | [8088] Toshiba T1000 | i8086 | missing | kbc-xt-t1x00, t1000-video |
| `vendex` | [8088] Vendex HeadStart Turbo 888-XT | i8086 | missing | vendex-xt-rtc-onboard |
| `ltxt` | [8088] VTech Laser Turbo XT | i8086 | missing | kbc-xt-lxt3 |
| `xi8088` | [8088] Xi8088 | i8086 | missing | xi8088, port-6x-xi8088, sst-flash-39sf010 |
| `znic` | [8088] Z-NIX PC-1600 | i8086 | boots |  |
| `zdsz151` | [8088] Zenith Data Systems Z-151 | i8086 | missing | kbc-xt-zenith, zenith-scratchpad |
| `zdsz159` | [8088] Zenith Data Systems Z-159 | i8086 | missing | kbc-xt-zenith, zenith-scratchpad, fdc-xt-tandy |
| `zdsupers` | [8088] Zenith Data Systems Z-184 | i8086 | missing | kbc-xt-zenith, v6355d, zenith-scratchpad, rp5c01a-zenith |
| `p3120` | [GC100A] Philips P3120 | i8086 | missing | xta-hd20 |
| `v20xt` | [V20] Peter Kohlmann PC-XT | i8086 | post | POST 03 |
| `tuliptc8` | [V20] Tulip PC Compact 2 | i8086 | missing | kbc-xt-fe2010 |
| `pc1512` | [8086] Amstrad PC1512 | i8086 | missing | vid-1512, keyboard-controller |
| `pc1640` | [8086] Amstrad PC1640 | i8086 | missing | vid-1640, keyboard-controller |
| `pc2086` | [8086] Amstrad PC2086 | i8086 | missing | vid-pc2086, keyboard-controller |
| `pc3086` | [8086] Amstrad PC3086 | i8086 | missing | vid-pc3086, keyboard-controller |
| `pc5086` | [8086] Amstrad PC5086 | i8086 | screen | POST 94 |
| `pc200` | [8086] Amstrad PC20(0) | i8086 | missing | vid-200, keyboard-controller |
| `ppc512` | [8086] Amstrad PPC512/640 | i8086 | missing | vid-ppc512, keyboard-controller |
| `deskpro` | [8086] Compaq Deskpro | i8086 | missing | kbc-xt-compaq |
| `elt` | [8086] Epson Equity LT | i8086 | missing | on-board-video |
| `ibm5550` | [8086] IBM Multistation 5550 | i8086 | missing | fdc-xt-5550, kbc-epoch, i8253, ibm5550, on-board-video, keyboard-controller |
| `ibmps2_m25` | [8086] IBM PS/2 model 25 | i8086 | missing | kbc-ps2-m25, mcga, fdc-ps2, ps2-m25-hdc, ibmps2m30-rtc |
| `ibmps2_m30` | [8086] IBM PS/2 model 30 | i8086 | missing | kbc-ps2-m25, mcga, fdc-ps2, ps2-m25-hdc, ibmps2m30-rtc |
| `ibm7690` | [8086] IBM 7690 Clinical Workstation | i8086 | missing | kbc-ps2-m25, ibm7690-video, fdc-ps2, ps2-m25-hdc, mouse-ibm7690-touch, ibmps2m30-rtc |
| `maz1016` | [8086] Mazovia 1016 | i8086 | boots |  |
| `m24` | [8086] Olivetti M24 | i8086 | missing | ogc-m24, m24-kbd, st506-xt-wd1002a-wx1-nobios, keyboard-controller |
| `m240` | [8086] Olivetti M240 | i8086 | missing | m24-kbd, st506-xt-wd1002a-wx1-nobios, keyboard-controller |
| `iskra3104` | [8086] Schetmash Iskra-3104 | i8086 | boots |  |
| `tandy1000sl2` | [8086] Tandy 1000 SL/2 | i8086 | missing | tandy-1000sl-video, pssj, kbc-tandy, fdc-xt-tandy, keyboard-controller |
| `t1200` | [8086] Toshiba T1200 | i8086 | missing | kbc-xt-t1x00, t1200-video, fdc-xt-t1x00, st506-xt-toshiba-t1200 |
| `v86p` | [8086] Victor V86P | i8086 | missing | f82c425-video, st506-xt-victor-v86p, on-board-video |
| `lxt3` | [8086] VTech Laser XT3 | i8086 | missing | kbc-xt-lxt3 |
| `ibm3477` | [80186] IBM Multistation 3477-S | i8086 | missing | fdc-xt-5550, i8253, ibm3477, on-board-video |
| `tandy2000` | [80186] Tandy 2000 | i8086 | missing | tandy-2000-video, fdc-tandy2k, st506-wd1010, tandy-clkmouse, i8253-ext-io, i8251, i8255, keyboard-controller |
