<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# Arduino (AVR) (`src/sys/avr/arduino`)

Package `SYS.AVR.ARDUINO`: Atmel/Microchip AVR Arduino boards described from
the ATmega328P ([ATMEGA328P]) and ATmega1280/2560 ([ATMEGA2560]) datasheets,
with QEMU board aliases (`arduino-uno`, `arduino-duemilanove`, `arduino-mega`,
`arduino-mega-2560`) *(unverified)* ([QEMU]).

## Board revisions (`XSPE_ARDUINO_MODELS`)

| Model | Alias | MCU | Flash | SRAM | EEPROM | USARTs | Timers |
| --- | --- | --- | --- | --- | --- | --- | --- |
| `uno` (default) | `arduino-uno` | ATmega328P | 32 KiB | 2 KiB | 1 KiB | USART0 | T0–T2 |
| `duemil` | `arduino-duemilanove` | ATmega328P | 32 KiB | 2 KiB | 1 KiB | USART0 | T0–T2 |
| `mega` | `arduino-mega` | ATmega1280 | 128 KiB | 8 KiB | 4 KiB | USART0–3 | T0–T5 |
| `mega2560` | `arduino-mega-2560` | ATmega2560 | 256 KiB | 8 KiB | 4 KiB | USART0–3 | T0–T5 |

A single model folds all board queries at macroexpansion time with zero runtime
checks. Multi-model builds (`-DXSPE_ARDUINO_MODELS="uno;duemil;mega;mega2560"`)
select the active board at run time via `--model N`.

## Files

* `machine.cmake`, `files.cmake`: machine declaration, revision subscription and file list.
* `package.lisp`: `:sys.avr.arduino` package and `arduino` machine model family.
* `model/{uno,duemil,mega,mega2560}.lisp`: per-board hardware descriptions.
* `dev.lisp`: USART0–3 (console TX/RX + IRQ), Timer0–5 (prescaler, OVF/COMPA/COMPB + IRQ),
  GPIO Ports A–L over `dev.io.gpio`.
* `mem.lisp`: AVR Flash, SRAM, EEPROM, standard I/O and extended I/O hook overrides.
* `load.lisp`: AVR ELF32 (`EM_AVR`), Intel HEX and raw flash binary loader.
* `main.lisp`: kit options, state registration and deterministic run loop.

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--model N` | none | select subscribed board revision index (default 0) |
| `--regs` | off | print R0..R31, SREG, SP and PC at exit |
