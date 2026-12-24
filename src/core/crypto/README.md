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
| `crc.lisp` | `CORE` | Carryless multiply (`clmul`), reflected CRC-32 (`crc32-le`), and what is made of a polynomial at compile time: the constants to fold by, the eight tables |
| `aesstep.lisp` | `CORE` | the steps of AES: a round on the four columns of a block, in x86's cut (key behind the round) and in A64's (key first, MixColumns alone), both directions, and `aes-rounds`, a cipher's rounds on several blocks at once |
| `shastep.lisp` | `CORE` | the steps of SHA-256 and SHA-1 (`define-step`: four rounds, four schedule words, four big-endian words), each a function of words; the build finds the host's instructions for them (`src/core/step.lisp`, below) |
| `crcstep.lisp` | `CORE` | the steps of the CRCs and of GHASH: a CRC of eight bytes, the carry-less products of two pairs of words |
| `dotstep.lisp` | `CORE` | the steps of Adler-32 (`src/lib/adler.lisp`): sixteen bytes times small weights, added up in four lanes, and what that is made of |
| `sha1.lisp` | `LIB` | SHA-1 (FIPS 180-4) at compile time (`sha1-bytes`, `sha1-hex`) for NID derivation |
| `aes-modes.lisp` | `LIB` | AES-128/256 ECB, CBC, CTR, and XTS ([IEEE1619], little- and big-endian tweaks) in place over guest memory, a kernel each in the steps of `aesstep.lisp`, eight blocks at once where the host has a round |
| `crc-modes.lisp` | `LIB` | CRC-32, CRC-32C, and GHASH (NIST SP 800-38D) in the steps of `crcstep.lisp`, by eight tables and by Shoup's 4-bit table where the host has no instruction |
| `aes-gcm.lisp` | `LIB` | AES-128/256-GCM (NIST SP 800-38D) with AAD, arbitrary IV and constant-time tag verification: counter mode and GHASH in one pass, eight blocks of the one, then of the other |
| `mac.lisp` | `LIB` | runtime SHA-1 (`sha1-start`, `sha1-guest`, `sha1-finish`), HMAC-SHA1 ([RFC2104]), and AES-128-CMAC ([RFC4493]) over guest memory |
| `sha256.lisp` | `LIB` | runtime SHA-256 (FIPS 180-4): the compression of whole blocks (`sha256-init`, `sha256-blocks`) and whole-message hashing (`sha256-message`) |
| `sha1blocks.lisp` | `LIB` | runtime SHA-1: the compression of whole blocks (`sha1-init`, `sha1-blocks`) and whole-message hashing (`sha1-message`) |

## A kernel is one text

`sha256.lisp`, `sha1blocks.lisp`, `aes-modes.lisp`, `aes-gcm.lisp`, `crc-modes.lisp` and `src/lib/adler.lisp` hold one text a kernel (`define-kernel`), for
every host. What a host may have an instruction for is a step with a name (`define-step`, in `aesstep.lisp`,
`shastep.lisp`, `crcstep.lisp`, `dotstep.lisp`): a function of words, written as the standard writes it, and one step in terms of another
where the hosts cut the work differently. The build host asks each step of its ISA's `DEFINSN`s, by what they do alone
(`src/core/stepplan.lisp`). What it finds, for x86 and for A64, stands in `tests/golden/core_steps.out`: SHA256RNDS2 and
SHA256MSG1 there, SHA256H with SHA256H2 and SHA256SU0 here; AESENC there, AESE and AESMC here. A step that no instruction does is its text, whose own steps
are asked in turn, so a new host needs no file here. No file names an instruction for a step.

A build for the CPU that it is made on takes what this CPU has. Every other one (for a level, `XSPE_CPU_MODEL=x86-64-v2`,
as the downloads are; for no CPU, `dynamic`; an Android kit made without its phone's features) has each kernel up to three
times and asks once, when it is first called: with all steps that can be asked for (`NAME/HOST`), with those that every CPU
of the build has (`NAME/FLOOR`), and its text (`NAME/TEXT`). It goes by features, never by a cost model's prices:
`core_steps` lists what the kernels run in some kits. The text is also what runs where the C compiler cannot take an instruction
(`tools/xcc`). `(NAME/WAY)` says which of the three a call runs, for a caller that has a faster way than the text
(`crc32c-kernel`).

To put another kernel in this form:

1. Write its text with plain words and `define-kernel`, first without any step: that is what a host without instructions
   runs, and what the test compares with.
2. Give a name to each part that some host does at once (`define-step`): the words that lie side by side in one register
   stand in one list, `(define-step name (32 (a b c d) (e f g h)) ...)`, and the body is a pure function of them. A list
   that begins with a number has words of that width, `(8 x0 ... x15)`; a width that no lane has says how large the words
   are, `(5 y0 ... y15)`. A step whose words all stand alone may be an instruction on general registers too. `(if-step
   name form other)` in a kernel is for work that goes another way without the instruction: a CRC folds or reads tables.
   What several kernels share is a `define-step-macro`: AES's rounds stand in five modes.
3. Add the file with the steps to `XSPE_STEPS` (`src/files.cmake`), and look at what the build found:
   `<build>/gen/stepspl.lisp`, or `core_steps`, which prints it for x86 and A64 both, with planted faults.
4. Add the kernel to `core_steps` and to `lower_lib_steps` (AES's to `lower_lib_aes`), with published vectors and random lengths and addresses.

Tests: `core_steps`, `lower_lib_steps`, `lower_lib_aes` (the kernels), `lib_cipher` and `lower_lib_cipher` (`tests/lib/cipher.lisp`),
`hle_nid` (SHA-1), and `dev_tegra_se` (Tegra SE AES/SHA-256).
