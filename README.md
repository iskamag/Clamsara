Clamsara is a composable, SICL-shaped garbage collection framework for Common Lisp.

`master` hosts the v20 architecture ([`docs/architecture.md`](docs/architecture.md)),
organized around six independent, zero-allocation CLOS protocols designed for
Snowgrave closed-unit specialization and Mezzano supervisor execution:

1. **Memory & VM Capabilities (`clamsara/memory-protocol`, `clamsara/memory-sim`)**:
   Raw 64-bit address spaces, hardware atomics, page protection, wiring, PTE
   dirty/accessed bits, virtual-address aliasing/remapping, and TLB shootdowns.
2. **Metadata Strata & Indexers (`clamsara/strata-protocol`, `clamsara/strata`)**:
   Composable exact and relational bit/byte/word/card strata over shift,
   hierarchical-tree, and segmented-table indexers, plus lock-free bit/byte
   summaries and atomic word rows.
3. **Reflective Lowering (`clamsara/lowering`)**:
   Cold compile-time IR, specialization/fusion passes, and differential
   validation for inline fast-path barriers and stratum operations (kept out of
   runtime/supervisor cohorts).
4. **Unified Barrier, Geometry, Forwarding & Conditional Transactions (`clamsara`)**:
   Transactional pre/post-write and read/load-value barriers, forwarding storage
   (in-object and off-heap), work-packet pools and lock-free termination
   coordinators, reader epochs, scoped protection domains, and weak/ephemeron/
   finalizer registries (`L`/`S` semantics).
5. **Collector Families**:
   - **Core & Generational (`clamsara`)**: Cheney copying, mark/sweep,
     region-age nursery minors/majors, sticky generations, and GenImmix.
   - **Region & Actor-Isolated (`clamsara/regions`, `clamsara/g1`, `clamsara/iso`)**:
     G1 (split SATB + card-refinement barriers, concurrent marking via ABA-safe
     work-packet pools, reclaimable/effort CSet selection, eager humongous
     reclamation, evacuation failure recovery), Iso+G1 actor-local isolated
     collections with Strong DLG publication, and Iso+DLG-r read-guarded lazy
     publication with epoch-quiesced local relocation.
   - **Reference-Counting & Hybrid (`clamsara/claimore`, `clamsara/lxr`)**:
     Claimore v2 (3-level nursery/block/mature hierarchy, MGC peeling + OVC
     compaction, VM recycling) and LXR (2-bit saturating coalescing reference
     counting + Immix lines/blocks + SATB backup trace).
   - **Concurrent Relocating (`clamsara/c4`)**:
     C4 loaded-value barrier (LVB), incremental update (IU) concurrent mark,
     off-heap forwarding tables, concurrent relocation, and epoch/TLB grace
     periods.

A collection that fails before its first irreversible change restores the
collector's previous phase; the error is ordinary and the collector may be
retried or released. A failure after that point leaves the collector `:failed`
and the domain held; the host must discard the heap and call
`abandon-protection`, not resume it.

Register this checkout with ASDF, then load or test normally:

```lisp
(asdf:load-system :clamsara)
(asdf:test-system :clamsara)
```

Modular collector and substrate suites can be tested independently (and all 9
portable suites run cleanly on both SBCL and Clozure CL):

```lisp
(dolist (sys '(:clamsara/memory-sim :clamsara/strata :clamsara/lowering
               :clamsara :clamsara/raw-word-model :clamsara/iso
               :clamsara/claimore :clamsara/c4 :clamsara/lxr))
  (asdf:test-system sys))
```

SBCL-hosted stress and client suites: `:clamsara/mt-stress` (live OS-thread
stress across hardware atomics, work packets, epochs, strata, Claimore v2, G1,
Iso+G1, Iso+DLG-r, C4, and LXR), `:clamsara/guest-memory`,
`:clamsara/storage-audit`, `:clamsara/threst-hosted`,
`:clamsara/threst-hosted-allocation`, and `:clamsara/maclina` /
`:clamsara/maclina/gabriel` (runs 14 unchanged Gabriel benchmarks and real Lisp
workloads across all 7 collectors — GenImmix, G1, Iso+G1, Iso+DLG-r, Claimore v2,
C4, and LXR; see [`docs/maclina.md`](docs/maclina.md) and
[`docs/hosted-allocation.md`](docs/hosted-allocation.md)).

### Snowgrave Closed-Unit & `BIND-ENTRY` Verification

With [Snowgrave](../Snowgrave) registered:
- `tools/engine-close.lisp` closes the full engine cohort and writes a
  standalone replay artifact (`/tmp/clamsara-current-replay.lisp`).
- `tools/closed-collectors-bench.lisp` closes minimal Mezzano-style cohorts for
  all concurrent/region collector families (G1, Iso+G1, Iso+DLG-r, Claimore v2
  MGC + OVC, C4, and LXR), binds pauses via `snowgrave:bind-entry`, poisons all
  intermediate generic/slot selectors via `snowgrave:call-with-poisoned-selectors`,
  and verifies 0 selectors reached, 0 host bytes consed, and closed heap integrity.
- `tools/genimmix-closed-performance.lisp` and
  `tools/shared-storage-closed-performance.lisp` benchmark configured GenImmix,
  mark/sweep, and sticky paths against native CLOS with selectors disabled.
- `tools/storage-audit.lisp`, `tools/engine-storage.lisp`,
  `tools/genimmix-bench.lisp`, `tools/genimmix-performance.lisp`,
  `tools/shared-storage-performance.lisp`, and
  `tools/genimmix-promotion-performance.lisp` measure physical storage overhead
  and hosted latency.
