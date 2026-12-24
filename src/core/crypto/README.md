# src/core/crypto - cryptographic primitives and modes

Shared cryptographic tables, hashes, ciphers, and message authentication codes
used across guest ISAs, devices, loaders, and HLE services.

Two packages share this folder with zero symbol churn:

- **`CORE` (`XSPE_CORE`, loaded via `src/core/crypto/files.cmake`):** the
  FIPS-197 AES tables shared by both guest ISAs (`src/isa/x86/aes.lisp`,
  `src/isa/a64/crypto.lisp`, `src/isa/a32/crypto.lisp`) and `LIB`.
- **`LIB` (`XSPE_LIB`, loaded via `src/lib/files.cmake`):** guest-memory
  ciphers, MACs, and hashes (in the static subset of
  [docs/lisp.md](../../../docs/lisp.md)), plus compile-time SHA-1 for NID
  generation. Loaded from [src/lib](../../lib/README.md) in the exact load
  order after `src/lib/media.lisp` so `LIB` and its guest-memory primitives
  are already defined.

| File | Package | Contents |
|---|---|---|
| `aes.lisp` | `CORE` | AES ([FIPS197]) S-boxes (`*aes-sbox*`, `*aes-inv-sbox*`) and GF(2^8) multiplication tables (`*aes-mul2*`, `*aes-mul3*`, `*aes-mul9*`, `*aes-mul11*`, `*aes-mul13*`, `*aes-mul14*`) |
| `crc.lisp` | `CORE` | Carryless multiply (`clmul`), reflected CRC-32 (`crc32-le`), and compile-time GF(2) folding/Barrett/slicing-by-8 helpers |
| `crcplan.lisp` | `CORE` | Arch-neutral semantic discovery of CLMUL and CRC-32 `DEFINSN`s and cost-model loop planning (`crc-tiles`, `crc-plan`, `ghash-plan`) |
| `gcmplan.lisp` | `CORE` | Arch-neutral stitched AES-GCM planner pairing AES round and CLMUL `DEFINSN`s via `portcost` and `uarch` (`aes-gcm-plan`, `aes-gcm-stitched-kernel`) |
| `plan.lisp` | `CORE` | Arch-neutral AES round-tile discovery and counter-mode loop planner (`aes-round-tiles`, `aes-counter-plan`) |
| `shastep.lisp` | `CORE` | the steps of SHA-256 and SHA-1 (`define-step`: four rounds, four schedule words, four big-endian words), each a function of words; the build finds the host's instructions for them (`src/core/step.lisp`, below) |
| `sha1.lisp` | `LIB` | SHA-1 (FIPS 180-4) at compile time (`sha1-bytes`, `sha1-hex`) for NID derivation |
| `aes-modes.lisp` | `LIB` | AES-128/256 ECB, CBC, CTR, and XTS-AES-128 ([IEEE1619], little- and big-endian tweaks) in place over guest memory |
| `crc-modes.lisp` | `LIB` | Hardware-dispatched CRC-32, CRC-32C, and GHASH (NIST SP 800-38D) with slicing-by-8 and 4-bit Shoup software fallbacks |
| `aes-gcm.lisp` | `LIB` | Stitched single-pass AES-128/256-GCM (NIST SP 800-38D) with AAD, arbitrary IV, constant-time tag verification, and software fallback |
| `mac.lisp` | `LIB` | runtime SHA-1 (`sha1-start`, `sha1-guest`, `sha1-finish`), HMAC-SHA1 ([RFC2104]), and AES-128-CMAC ([RFC4493]) over guest memory |
| `sha256.lisp` | `LIB` | runtime SHA-256 (FIPS 180-4): the compression of whole blocks (`sha256-init`, `sha256-blocks`) and whole-message hashing (`sha256-message`) |
| `sha1blocks.lisp` | `LIB` | runtime SHA-1: the compression of whole blocks (`sha1-init`, `sha1-blocks`) and whole-message hashing (`sha1-message`) |

## A kernel is one text

`sha256.lisp` and `sha1blocks.lisp` hold one text each (`define-kernel`), for every host. What a host may have an
instruction for is a step with a name (`define-step`, in `shastep.lisp`): a function of words, written as the standard
writes it, and one step in terms of another where the hosts cut the work differently. The build host asks each step of its
ISA's `DEFINSN`s, by what they do alone (`src/core/stepplan.lisp`): SHA256RNDS2, SHA256MSG1, SHA256MSG2, SHA1RNDS4,
SHA1NEXTE and SHA1MSG2 on x86, SHA256H with SHA256H2, SHA256SU0, SHA256SU1, SHA1C, SHA1P, SHA1M, SHA1H, SHA1SU0, SHA1SU1
and REV32 on A64. A step that no instruction does is its text, whose own steps are asked in turn, so a new host needs no
file here. No file names an instruction for a step.

To put another kernel in this form:

1. Write its text with plain words and `define-kernel`, first without any step: that is what a host without instructions
   runs, and what the test compares with.
2. Give a name to each part that some host does at once (`define-step`): the words that lie side by side in one register
   stand in one list, `(define-step name 32 ((a b c d) (e f g h)) ...)`, and the body is a pure function of them.
3. Add the file with the steps to `XSPE_STEPS` (`src/files.cmake`), and look at what the build found:
   `<build>/gen/stepspl.lisp`, or `core_steps`, which prints it for x86 and A64 both, with planted faults.
4. Add the kernel to `core_steps` and to `lower_lib_steps`, with published vectors and random lengths and addresses.

Tests: `lib_cipher` and `lower_lib_cipher` (`tests/lib/cipher.lisp`),
`hle_nid` (SHA-1), and `dev_tegra_se` (Tegra SE AES/SHA-256).
