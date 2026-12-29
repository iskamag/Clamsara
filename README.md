Clamsara is a composable, AMOP- and SICL-shaped garbage collection framework for Common Lisp with Mezzano supervisor execution as a primary target.

`master` hosts the **Clamsara v21** architecture ([`paper-v21/README.md`](paper-v21/README.md), [`docs/architecture.md`](docs/architecture.md)), organized around orthogonal, zero-allocation CLOS protocols designed for Snowgrave closed-unit specialization and Mezzano supervisor execution:

1. **Memory & VM Capabilities (`clamsara/memory-protocol`, `clamsara/memory-sim`)**:
   Raw 64-bit address spaces, hardware atomics, page protection, wiring, PTE
   dirty/accessed bits, virtual-address aliasing/remapping (`va-remap-capability`),
   and TLB shootdowns — validated at cold admission via `verify-capability-methods`
   so hollow marker classes are rejected.
2. **Metadata Strata & Indexers (`clamsara/strata-protocol`, `clamsara/strata`)**:
   Composable exact and relational bit/byte/u16/word/2-bit-RC/bitmatrix strata
   over shift, stride, and segmented indexers, plus radix/count summary towers
   and two-tier remembered sets.
3. **Reflective Lowering (`clamsara/lowering`)**:
   Cold compile-time IR, GVN/CSE/dead-op elision passes, and differential
   validation against Level-1 CLOS barrier semantics (kept out of runtime/supervisor
   cohorts).
4. **Unified Barrier, Geometry, Forwarding, Publication & Coordination (`clamsara`, `clamsara/concurrency`, `clamsara/publication`)**:
   - Downward dynamic-extent lexical closures for all traversals
     (`map-object-references`, `map-root-references`, `map-dirty-objects`,
     `flush-satb-buffer`) — zero `*-visitor` singletons.
   - Transactional pre/post-write and read/load-value barriers (`barrier-pipeline`),
     pluggable forwarding (`in-header-forwarding`, `off-heap-forwarding-table`),
     lock-free work-packet rings, epoch domains, scoped protection domains,
     and weak/ephemeron/finalizer registries (`L`/`S` semantics).
   - Shared `clamsara/publication` protocol (`Strong-DLG` eager publication and
     `DLG-r` lazy guarded publication) reused orthogonally across both
     `region-space` (`Iso+G1`, `Iso+DLG-r`) and `superblock-space` (`Claimore+DLG-r`).
5. **AMOP Family Metaclass & 10 Composable Collector Families (`clamsara/families`)**:
   Declared via `deffamily` on the `family-class` metaclass (rejecting invalid
   axis combinations at `finalize-inheritance`) and assembled via
   `build-collector-plan` over orthogonal `collector-plan` + `policy-*` CLOS
   double-dispatch (all runtime classes `<= 17` slots):
   - **Classic (`clamsara`)**: `:cheney` (semispace copying), `:mark-sweep`
     (segregated pool), `:genimmix` (generational bump nursery + Immix mature
     with direct promotion and opportunistic defragmentation).
   - **Region & Actor-Isolated (`clamsara/regions`, `clamsara/g1`, `clamsara/iso`)**:
     `:g1` (real canonical G1: lock-free deferred card-queue post-write barrier
     with zero eager RSet mutation, parallel concurrent refinement
     `g1-refine-step`, parallel SATB marking, Garbage-First cost-ordered CSet
     selection `g1-select-cset` within pause budgets across incremental mixed
     pauses, canonical `:eden`/`:survivor`/`:old`/`:humongous-*` roles, and
     eager humongous reclaim in young pauses), `:iso-g1` (lock-free parallel
     actor-local collections + Strong-DLG), and `:iso-dlg-r` (lock-free
     parallel actor-local collections + DLG-r lazy guarded publication).
   - **Real STW-Free Concurrent + Parallel Claimore (`clamsara/claimore`)**:
     `:claimore` and `:claimore-dlg-r` (ELS27 Mezzano target) — **zero
     spin-locks, zero global stop-the-world**, per-Superblock NUMA-sharded
     lock-free free-block pools, strictly source-local lock-free write barrier
     (0 old-value reads, 0 target writes, 0 target-RC slots, linearizable
     `blk-dirty-gen` self-healing + concurrent incremental-update enqueue +
     born-live blocks), parallel multi-threaded mature workers
     (`claimore-start-concurrent-mature` / `claimore-mature-worker-step` /
     `claimore-finish-concurrent-mature`) with private per-worker edge sinks,
     epoch-grace reclamation across live superblocks, Map PTE compaction (0 B
     copied via `va-remap-capability` with transparent Copy fallback) + rare
     Move compaction, and parallel lock-free thread-local MGC/OVC nurseries.
   - **Concurrent Relocating (`clamsara/c4`)**:
     `:c4` (3-state colored LVB with self-healing + incremental-update mark +
     cooperative concurrent relocation over off-heap forwarding).
   - **Hybrid Coalescing RC (`clamsara/lxr`)**:
     `:lxr` (2-bit saturating coalescing deferred RC over Immix + SATB
     cycle-reclaiming backup trace).

A collection that fails before its first irreversible change restores the
collector's previous phase; the error is ordinary and the collector may be
retried or released. A failure after `begin-collection-mutation` leaves the
collector `:failed` and the domain held; the host must discard the heap and call
`abandon-protection`, not resume it.

## Quick Start & Tests

Register this checkout with ASDF, then load or test normally:

```lisp
(asdf:load-system :clamsara)
(asdf:test-system :clamsara)
```

All modular substrate and collector suites run cleanly on both **SBCL** and
**Clozure CL (CCL 1.13)**:

```lisp
(dolist (sys '(:clamsara/memory-sim :clamsara/strata :clamsara/lowering
               :clamsara :clamsara/raw-word-model :clamsara/iso
               :clamsara/claimore :clamsara/c4 :clamsara/lxr
               :clamsara/guest-memory :clamsara/threst-hosted
               :clamsara/threst-hosted-allocation))
  (asdf:test-system sys))
```

Live multi-threaded stress and real-Lisp client suites:
- `:clamsara/mt-stress` — live OS-thread stress across hardware atomics,
  lock-free forwarding, work-packet rings, G1, Iso+G1, Iso+DLG-r, Claimore,
  Claimore+DLG-r, C4, and LXR.
- `:clamsara/maclina` and `:clamsara/maclina/gabriel` — runs **14 unchanged
  Gabriel benchmarks**, hostile cyclic-churn workloads, 2,000-entry hash-table
  rehashes, and multi-actor Strong-DLG / DLG-r / Claimore+DLG-r clusters across
  all **8 runtime collectors** (`:genimmix`, `:g1`, `:iso-g1`, `:iso-dlg-r`,
  `:claimore`, `:claimore-dlg-r`, `:c4`, `:lxr`); see [`docs/maclina.md`](docs/maclina.md)
  and [`docs/hosted-allocation.md`](docs/hosted-allocation.md).

## Snowgrave Closed-Unit & Trinity Verification

With [Snowgrave](../Snowgrave), [Threst](../Threst), and [Wonderworld](../Wonderworld) registered:
- `tools/engine-close.lisp` closes the core engine cohort and writes a
  standalone replay artifact (`/tmp/clamsara-current-replay.lisp`).
- `tools/closed-collectors-bench.lisp` closes minimal Mezzano-style cohorts for
  v21 collector families (G1, Iso+G1, Iso+DLG-r, Claimore MGC+OVC, Claimore+DLG-r,
  C4, LXR), binds entries via `snowgrave:bind-entry`, poisons all intermediate
  generic/slot selectors via `snowgrave:call-with-poisoned-selectors`, and
  verifies 0 selectors reached and 0 host bytes consed.
- `tools/trinity-close.lisp` closes the full **Trinity** cohort (Wonderworld +
  Threst + Clamsara Claimore+DLG-r) into one zero-consing closed supervisor unit
  verified against a bare replay without CLOS.
- `tools/storage-audit.lisp`, `tools/engine-storage.lisp`,
  `tools/genimmix-bench.lisp`, and `tools/genimmix-closed-performance.lisp`
  measure physical metadata overhead and closed vs. native throughput.
