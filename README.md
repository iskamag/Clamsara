Clamsara is a composable garbage collection framework for Common Lisp.

`master` hosts the v18 composable engine: direct Cheney copying and nonmoving
mark/sweep, region-age nursery minors with full collection when promotion
capacity requires it, sticky generations that retain survivors in place, and
GenImmix composing a copying nursery with block/line mature allocation, exact
promotion planning, and opportunistic mature evacuation — all authored as CLOS
components designed for Snowgrave closed-unit specialization.

A collection that fails before its first irreversible change restores the
collector's previous phase; the error is ordinary and the collector may be
retried or released. A failure after that point leaves the collector `:failed`
and the domain held; the host must discard the heap and call
`abandon-protection`, not resume it.

Required target capabilities still to be built on this engine include Claimore,
Iso, G1, weak references / ephemerons, concurrent collection, and Mezzano
supervisor integration. These are core requirements of Clamsara (not out of
scope); any place the current engine or protocols cannot yet host them is a gap
to be fixed. The two-percent memory-overhead requirement is also not yet met by
every profile.

Register this checkout with ASDF, then load or test normally:

`clamsara` depends on Capabara as a separate sibling checkout. Register
`../Capabara/` before loading this system.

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

Pool, Immix, generation, and GenImmix marking work default to compact gray storage
covering every possible start, so ordinary traces never overflow. An explicitly
smaller provider falls back to inventory rescans. GenImmix promotion and packed
marks enumerate set start bits rather than every dead allocation. The optional
`clamsara/storage-audit` system (`tools/storage-audit.lisp`) measures retained
data on SBCL; `tools/engine-storage.lisp` reports auxiliary storage and reserve
separately.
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
