<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/core/sched: the thread machinery

Package `SCHED`. One machinery for the guest threads of the operating
systems the kit emulates at a high level: LV2 (`src/sys/ps3/lv2`) and
Horizon's kernel (`src/os/horizon/kernel`) run their threads on it. It is
not an area of `src/files.cmake`: each system that uses it includes
`files.cmake` before its own files.

| File | What |
|---|---|
| `package.lisp` | `SCHED` |
| `hosts.lisp` | the host interfaces of the host mode: host threads, the machine lock, waits, the monotonic clock |
| `table.lisp` | the thread table (state, priority, core and core mask, the wait record), the virtual clock |
| `hooks.lisp` | the `os-` hooks, a system's policy: the registers of a new thread, its calls (and those that need no machine lock), its guest code, the pick, the timeouts, the platform |
| `conc.lisp` | live `core:concplan` wiring: build-time/calibrated host table, per-wait-kind EWMA syncpoint observation & spin-before-futex budgets, adaptive weak-CAS vs strong-futex lock policy, execution-mode resolution, the running CPU's core tiers, and heterogeneous cluster affinity |
| `wait.lisp` | blocking and waking in the futex form; the waiter of an object in FIFO or priority order |
| `run.lisp` | the slice and the deterministic loop, `sched-loop` |
| `host.lisp` | the host mode: a host thread for each guest thread, the loop on the binary's main thread |

## What is shared and what is a system's

The operations every system has, and who does each:

| Operation | The machinery | The system (its hooks and calls) |
|---|---|---|
| create | a slot of the table, the state `thread-created` | its own arrays by slot (entry, arguments, stack, TLS), its ids or handles |
| start | the state `thread-ready`, fresh: the registers are set when it first runs | `os-setup`: the registers, the TLS register (LV2's r13, A64's TPIDRRO_EL0) |
| exit | the state `thread-zombie` or `thread-free`, waiters woken | what a join or a wait on the thread gets |
| yield | `*sched-switch*` ends the slice; the pick takes the least recently run | which yields there are (Horizon has three) |
| sleep | `sched-block` with a deadline from the clock rounded up to a whole microsecond (`clock-deadline`), so it never ends early; the clock jumps to it when all wait; on host threads the thread waits for its deadline itself and ends the wait there (`guest-timeout`, a weak wait: `src/core/wait.lisp`) | the call |
| wait on a sync object | `sched-block slot kind obj timeout` and the context words, after the check | the check, the kinds, the objects |
| wake | `sched-wake slot result`, `sched-waiter` (FIFO or priority order), `sched-waiters`, `sched-requeue`, `sched-resume` | `os-set-result`: where the result goes (r3, w0); the result codes |
| timeout | the deadlines (`sched-expire`) | `os-timeout`: what each kind returns |
| priority | lower runs first; a woken thread of higher priority ends the slice | the range, the checks |
| affinity | `*thr-core*`, `*thr-mask*` | `os-pick`: which thread runs (LV2: the best two ready; Horizon: each core's best whose mask has it) |
| the clock | microseconds, virtual (deterministic: counted in instructions' time, 1/`*clock-ipus*` us, so a jump to a deadline lands on it exactly) or the host's (host mode) | its units (LV2's system time, Horizon's nanoseconds) |

## The two modes

A build with the `threads-host` switch (`XSPE_THREADS_HOST`, on for the
PS3 and the Switch; docs/design.md "Build switches") carries both modes,
and each run picks one: `*sched-host*`, which the system's options set
before the boot (`--deterministic` picks the deterministic scheduler, host
threads otherwise) and nothing changes during the run. A build without the
switch has the deterministic scheduler alone.

* **deterministic**: the deterministic scheduler on one host thread,
  as LV2's was before the machinery: slices of `*sched-quantum*`
  instructions, the virtual clock, the same run each time. The Lisp tests
  (ctil `--eval`, the ECL oracle) and the lowered tests check this mode.
* **host threads**: each guest thread on a host thread, the guest code of all of
  them in parallel. One machine lock guards the kernel and HLE state: a
  thread takes it for each call and lets it go while it runs guest code.
  A call that must wait checks under the lock and blocks under it (the
  futex form, `wait.lisp`), then sleeps on its host thread. The guest's
  exclusives and reservations are host compare-and-swaps, a switch in each
  ISA (`a64-cas`, `ppc-cas`, core's `cas-mem`). The reservation stores of a
  128-byte line take its stripe (core's `line-locked`): the SPU's getllar,
  putllc and putlluc (`spu-cas`), and the A64's and the PowerPC's
  store-exclusives, so that they are atomic with each other. The limit: a
  plain store of another thread takes no stripe, and can still fall between
  a putllc's compare and its copy; the copy stores only the bytes the SPU
  changed, so it is lost only in a byte the putllc changes too. Priorities and core masks do not choose who runs: the
  host's scheduler does. The references have no threads, so only lowered
  programs check this mode (`lower_sched_host`, `lower_horizon_kernel_host`).

A run on host threads (`sched-loop`) that stops the machine ends once each
unit is parked; a thread may still be on its way out of its turn, in its code
or in the middle of a call. A driver that wants its turn without that cost
sets `*sched-run-on*`: a run that ends for a limit, the time or
`os-slice-stop-p` then leaves the threads and the units at work, and the next
run takes them as they are. After either, `sched-rest` gives the driver the
machine for itself: every unit parked and no thread in a turn (`*thr-turn*`),
so nothing runs guest code, draws or ends a call. A wait of the host's own
inside a call (a name looked up) stands outside the turn
(`sched-host-turn-out`), and holds no rest up. A thread's own stop (a fault, a
call with no body) between two runs, or on the way to the rest, is the next
run's, `*sched-end*` says why a run ended, and the instructions run between
two runs count in the next (`lower_sched_run_on`, `lower_sched_rest_in_turn`).
The PS3's main program drives it so (`src/sys/ps3/main.lisp`); Horizon still
stops the machine after every run.

On PS3, GETLLAR records the line under its stripe. A successful reservation
store clears matching monitors before it releases that stripe
(`line-committed`). This records a store of equal bytes even before the
SPU sleeps. Only after the stripe is free does `line-stored` check for
sleepers (`src/sys/ps3/lv2/spu.lisp`). A delayed wake checks the current
monitor so it cannot break a later reservation of the same line. Guest
code holds no machine lock and the HLE does, so the wake asks the host
which it is (`host-sched-held`) and takes the lock only when it has a
sleeper to wake and does not hold it.

A DMA put takes no stripe. It tells its bytes to `bytes-stored` once they are
written, which looks for a sleeper on one of their lines. The put's order is
bytes, barrier, look at the watch; the sleeper's is watch, barrier, look at the
line: one of the two sees the other. A guest thread's plain store tells nobody,
and the sleeper finds it at its next look by the clock.

### Calls without the machine lock

In an hle build (the `weak-locks` switch, docs/design.md "Build switches")
the machine lock is weakened, as ctil understands it (`src/core/lock.lisp`,
docs/ctil.md "Weak sections"). Before each unlocked turn, with the lock held,
the scheduler asks `(os-weak-allow-p slot)` whether the thread may take weak
calls during that turn (default `T`; Horizon returns `NIL` while
`SetThreadActivity` has paused the thread so its next SVC settles under the
lock). A guest thread that reaches a call then asks the system for it without
the lock (`os-call-weak`, in `sched-host-weak` / `sched-host-weak-one`): a call whose function on the
console does not enter the kernel when nothing contends (LV2's
`sys_lwmutex_lock` and other `(:lock :weak)` HLEs in `src/sys/ps3/lv2/abi.lisp`,
and Horizon's pure or per-thread A64 SVCs in `src/os/horizon/kernel/thread.lisp`)
runs there, changing guest memory by compare-and-swap or updating only its own
thread state, and the thread goes on in its guest code. Where the call needs
the kernel (to sleep, to hand a mutex over) its code says
`(strongly (machine) ...)`, which takes the lock (`sched-strengthen`); the
thread then holds it as after any call. ctil refuses a build in which the
code before a `strongly` touches what the lock guards. The calling thread
is `(sched-self)` there: `*thr-current*` is the lock holder's. A call that
has no such path, every call of an mle or lle build, and the deterministic
mode run as before.

`sched-host-weak-one (slot)` exposes one turn of `sched-host-weak` for the
call at `slot`'s pc so recompiled code running inside `os-step`
(`without-lock`) can take a weak HLE call in-chain without exiting to
`sched-host-run`. It checks `*thr-conc-weak*`, `os-fault-p`, `os-call-p`,
and (via `os-call-weak`) active watches itself, and returns `0` when nothing
ran (`pc`, `npc`, and counters unchanged), `1` when the call ran unlocked
(`pc` past the call, `*thr-weak*` back to `0`, caller counts it as one
instruction and may keep going), or `2` when the call took the lock via
`strongly` or returned a stop code (`*thr-weak*` is `2` and `*thr-weak-stop*`
is set; caller exits `os-step`, and `sched-host-run` immediately returns to
`sched-host-thread`). It never switches threads, takes the machine lock on
its own account, or runs a second call or guest code.

Not done: save states in the host mode (the threads are not stopped at an
instruction boundary for them).
