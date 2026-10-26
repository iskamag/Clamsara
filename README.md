Clamsara is a composable garbage collection framework for Common Lisp.

This branch contains the engine rewrite: direct Cheney copying and nonmoving
mark/sweep, region-age nursery minors with full collection when promotion
capacity requires it, and sticky
generations that retain survivors in place, authored as CLOS components.
GenImmix now composes a copying nursery with block/line mature allocation,
exact promotion planning, and opportunistic mature evacuation.
The current contracts and remaining
requirements are in [the paper source](paper-rewrite/clamsara-rewrite.tex).
The required broader families are Claimore, GenImmix, Iso and G1; their
acceptance cases and current gaps are explicit in the paper. Mezzano work is
deferred. The two-percent memory requirement is not yet met by every profile.

Register this checkout with ASDF, then load or test normally:

```lisp
(asdf:load-system :clamsara)
(asdf:test-system :clamsara)
```

The separate `clamsara/word-memory` system supplies two hosted object formats.
The engine does not depend on that example system.

The optional [`clamsara/maclina` client](docs/maclina.md) runs eight unchanged
Gabriel programs with guest payloads in a Clamsara word arena, using GenImmix
minor and major collection. Compiler, interpreter and root bookkeeping remain
host infrastructure. It uses shared Common Lisp macros and public client
protocols, requires the documented Maclina patch, and implements a limited
runtime library with immediate integer arithmetic.

The optional `clamsara/threst-hosted` system runs collection under an actual
Threst hosted-model stop and repairs its mutable root cells. It requires one
exclusive event-driving caller across the whole invocation, including release
qualifiers, and 16-bit model root values; it does not supply
native safepoints or refill-driven allocation. Register Threst with ASDF, then
run `(asdf:test-system :clamsara/threst-hosted)`.

The optional `clamsara/threst-hosted-allocation` system adds serialized hosted
refill with repaired input vectors and explicit publication into caller root
cells. See [its contract and example](docs/hosted-allocation.md), then run
`(asdf:test-system :clamsara/threst-hosted-allocation)`.

Pool work defaults to compact gray storage. Full generation marking uses a
bounded queue with explicit rescan on saturation. The optional
`clamsara/storage-audit` system measures retained data on SBCL;
`tools/engine-storage.lisp` reports auxiliary storage and reserve separately.
`tools/genimmix-bench.lisp` measures GenImmix storage and warmed hosted majors.
A heap-backed pending stack is not machine-stack allocation.

For the broader timing matrix, run `tools/genimmix-performance.lisp` after
registering this checkout. With Snowgrave registered,
`tools/genimmix-closed-performance.lisp` compares hosted CLOS with configured
`bind-entry` execution and rejects fallback to intermediate selectors.
Set `CLAMSARA_PERF_PROFILE=1` for statistical profiles of the configured entries,
separate from their latency and allocation samples.
`tools/shared-storage-performance.lisp` measures shared pending/remembered storage
and pool collectors; `tools/shared-storage-closed-performance.lisp` checks the
configured mark/sweep and sticky paths with selectors disabled.
`tools/genimmix-promotion-performance.lisp` measures live nursery promotion into
occupied mature space, including mixed-size objects and configured execution.
