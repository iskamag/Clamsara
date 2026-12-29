# Clamsara Architecture Specification (v21)

Clamsara is a composable garbage collection framework for Common Lisp with
Mezzano supervisor execution as a primary target. See [`paper-v21/`](../paper-v21/README.md)
for the complete v21 design paper, Claimore v21 proof, AMOP family metaclass
specification, protocol reference, and acceptance gates.

It is organized as **small, acyclic, SICL-shaped protocol systems** paired with
zero-allocation, Snowgrave-closable realizations. Collectors are composed from
orthogonal, lawful concepts via `family-class` / `deffamily` and assembled into
a uniform `collector-plan` using pure CLOS policy double-dispatch (zero
`*-visitor` singletons, zero hot-path `typep`/`ecase` monoliths, and `<= 17`
effective slots per runtime class).

---

## 0. SICL-Shaped System Graph

Every protocol system is separately loadable, has explicit exports, and has
zero dependencies on concrete collectors, schedulers, pagers, or hosted models:

```text
  clamsara/memory-protocol     clamsara/strata-protocol
  (64-bit raw memory +         (1D/2D Stratum algebra, laws,
   VM capability mixins)        slicing, combine, project, phase)
            \                         /      \
             \                       /        \
              v                     v          v
                 clamsara/strata          clamsara/lowering
             (Mezzano-safe backings,     (effect-annotated IR,
              indexers, summary towers,   GVN/fusion/elision,
              adaptive 2-tier RSets)      differential validation)
                       \                 /
                        v               v
                             clamsara
         (Graph Substrate, Geometry, Forwarding, Barrier
          Transactions, Liveness/Participants, Classic GCs)
                      /       |        |       \
                     v        v        v        v
          clamsara/regions  raw-meta  concurrency -> clamsara/publication
                     |                  |               (Strong-DLG & DLG-r)
                     +--------+---------+--------------+
                              |                        |
                              v                        v
                  clamsara/g1 -> clamsara/iso     clamsara/claimore
                  clamsara/c4                     (v21 + Claimore+DLG-r)
                  clamsara/lxr
                              \                        /
                               v                      v
                                  clamsara/families
                       (AMOP family-class, deffamily, 10 families,
                        build-collector-plan)
```

Capabilities are proved directly on the **actual objects** (`memory-space`
capability mixins verified via `verify-capability-methods`, `protection-domain`
mixins, `stratum` precision/atomicity/destructiveness mixins, `object-model`
layout) — never on a detached boolean descriptor.

---

## 1. Concept 1: Graph Substrate (Objects, References, Locations, Participants)

A running program mutates **References** stored in **Locations** denoting
**Objects** in an address space.

### 1.1 Object Model & Downward Lexical Closures
`object-model` describes physical object layout only (`allocation-quantum`,
`model-covers-extent-p`, `reference-target`, `rebuild-reference`,
`reference-at`, `object-span`, `copy-object`, `map-object-references`).
Forwarding is **not** an intrinsic law of `object-model`; it is a
`forwarding-storage` Stratum.

All hot traversal protocols take downward `dynamic-extent` lexical closures
(zero `*-visitor` singletons, zero heap allocation under SBCL, CCL, and
Snowgrave `bind-entry`):
- `(map-object-references model ref fn)` calls `(funcall fn location)`
- `(map-root-references provider fn)` calls `(funcall fn owner location)`
- `(map-dirty-objects barrier fn)` calls `(funcall fn reference)`
- `(flush-satb-buffer buffer fn)` calls `(funcall fn word)`

### 1.2 References (Target + Offset + Edge State)
- `reference-target (model value)` -> `(values base-address interior-offset pointer-p)`.
- **Edge State (In-Pointer Metadata):** `reference-color (model value)` and
  `with-reference-color (model value color)` project collector-owned bits
  carried inside a reference word (C4 `marked0`/`marked1`/`remapped`; DLG-r
  `+dlg-r-guard-color+`).

### 1.3 Locations & Reference Participants
Every reference location `(owner, location)` supports `load-reference`,
`store-reference`, `load-reference-ordered`, `store-reference-ordered`,
`cas-reference`, `location-strength`, and `reference-location-address`.
External roots, weak/ephemeron/finalizer registries (`conditional-registry`),
and `dlg-r-published-roots` implement `reference-participant`
(`participant-seed-roots`, `participant-repair-forwarded`,
`participant-retire-dead`).

---

## 2. Concept 2: Strata (`clamsara/strata-protocol` + `clamsara/strata`)

A **Stratum** is a finite map `Domain -> Value` with default `⊥` (1D spatial
`Index -> Value`, or 2D relational `Row × Column -> Value`).

- **Mixin Laws:** `exact-stratum` vs. `conservative-stratum`;
  `nondestructive-stratum` vs. `destructive-stratum`; `private-stratum`,
  `monotone-shared-stratum`, `atomic-stratum`, `double-buffered-stratum`,
  `versioned-stratum`; `bit-stratum`, `byte-stratum`, `u16-stratum`,
  `word-stratum`, `saturating-rc-stratum` (`{0,1,2,3=⊤}`), `address-stratum`.
- **Algebra:** `stratum-ref`, `stratum-cas`, `stratum-atomic-or`,
  `stratum-atomic-add`, `stratum-clear`, `stratum-combine!`,
  `stratum-project!`, `stratum-edge-ref`, `stratum-slice`,
  `stratum-next-set-cell`, `stratum-map-set-cells`, `stratum-map-set-range`,
  and exact `stratum-charge`.
- **Realizations (Zero Hash Tables, Zero Adjustable Arrays):**
  `host-bit-stratum`, `host-byte-stratum`, `host-u16-stratum`,
  `host-word-stratum`, `host-saturating-rc-stratum`, `va-bit-stratum`,
  `va-byte-stratum`, `va-word-stratum`, `va-sparse-word-stratum`,
  `pte-dirty-stratum`, `bitmatrix-stratum`, `radix-summary-stratum`,
  `count-summary-stratum`, `bounded-active-stratum`, and `two-tier-rset-stratum`.

---

## 3. Concept 3: Geometry & Granules

Heap spaces compose nested granules via an open `granule-indexer` protocol
(`shift-indexer`, `stride-indexer`, `segmented-indexer`):
- `bump-allocator`, `pool-allocator`, `immix-allocator` (lines + blocks +
  `host-u16-stratum` live counts), `region-space` (uniform regions + cards +
  humongous spans + public/owner metadata), and `superblock-space` (Claimore
  3-level `Block` / `Metablock` / `Superblock` hierarchy).

---

## 4. Concept 4: Barrier Transactions & Staged Lowering (`clamsara/lowering`)

There is one unified `read-barrier` protocol (`mutator-load-reference`,
`barrier-cas-reference`) and one `write-barrier` / `barrier-pipeline` protocol:
- **Store / CAS Transaction:** `pre-admit` -> optional old-load (only when
  `barrier-needs-old-value-p` is true; Claimore's source-local barrier returns
  `NIL`) -> `pre-transform` -> `commit` -> `post-win` / `post-loss`.
- **Load Transaction:** `pre-load-admit` -> `raw-load` -> `post-load-validate`
  -> `post-load-heal` (C4 LVB or DLG-r lazy promotion trap) -> `post-load-release`.
- **Staged Lowering (`clamsara/lowering`):** Effect-annotated IR, dead-op
  elision, GVN/CSE fusion, stratum evaporation, and `verify-lowering-equivalence`
  against Level-1 CLOS semantics.

---

## 5. Concept 5: Liveness, Publication, Claimore v21 & AMOP Families

### 5.1 Orthogonal Publication (`clamsara/publication`)
`pub-owner-actor`, `pub-in-private-p`, `pub-object-public-p`, and
`pub-mark-public` decouple actor isolation from heap geometry. Both
`region-space` (`:iso-g1`, `:iso-dlg-r`) and `superblock-space`
(`:claimore-dlg-r`) plug directly into `strong-dlg-barrier` and
`dlg-r-guard-barrier` + `dlg-r-read-barrier` + `dlg-r-published-roots`.

### 5.2 Real STW-Free Concurrent + Parallel Claimore (`clamsara/claimore`)
- **Zero Spin-Locks & Zero Global STW:** All allocators, free pools, strata,
  work-packet pools, SATB buffers, RSets, and Claimore mature/nursery phases
  are lock-free (CAS bump cursors, ABA-tagged 64-bit Treiber stacks, and
  per-Superblock NUMA-sharded lock-free free-block pools).
- **Strictly Source-Local Concurrent Write Barrier:** Reads 0 old slot values,
  writes 0 target metadata words, maintains **zero** target-RC or pointed-by
  slots, atomically increments `blk-dirty-gen` for linearizable self-healing,
  and atomically enqueues into the lock-free `work-packet-pool` when a
  concurrent mature cycle is active (preventing Dijkstra/Steele lost-object
  races without STW). Blocks allocated mid-cycle are atomically born-live.
- **Parallel Multi-Threaded Mature Workers:** `claimore-start-concurrent-mature`,
  `claimore-mature-worker-step`, and `claimore-finish-concurrent-mature` let
  parallel OS-thread workers claim blocks atomically, close `blk-points-to` in
  DRAM with per-worker private edge sinks, self-heal stale foreign bits only
  when `blk-dirty-gen` is unchanged across the scan, and reclaim dead cycles
  across live superblocks after `epoch-domain` grace wait.
- **Triaged Compaction & Parallel Nurseries:** Sparse metablocks compact via
  **Map PTE compaction** (`va-remap-capability` + `tlb-shootdown-capability` ->
  0 B copied, transparent Copy fallback on flat spaces); fragmented blocks use
  rare **Move compaction** with epoch grace; multiple threads run pooled
  256×256 line-bitmatrix nursery MGC/OVC simultaneously with mature workers.

### 5.3 Real Canonical G1 (`clamsara/g1`) & Lock-Free Parallel Iso (`clamsara/iso`)
- **Deferred Refinement:** G1's post-write barrier NEVER eagerly updates
  destination RSets — it atomically marks the dirty card and pushes to a
  lock-free dirty-card queue drained by concurrent refinement threads
  (`g1-refine-step` / `g1-refine-dirty-cards`) into lock-free
  `shared-two-tier-rset-stratum`s.
- **Garbage-First Cost-Ordered CSet:** `g1-select-cset` ranks old candidates by
  `reclaimable-bytes / estimated-cost` descending within `pause-budget` across
  incremental mixed pauses (`g1-collect-mixed`), over canonical
  `:eden`/`:survivor`/`:old`/`:humongous-start`/`:humongous-cont` roles with
  eager humongous reclaim during young pauses.
- **Lock-Free Parallel Iso:** Per-actor `evac-work` and strict actor-owned
  evacuation let multiple actor threads run `iso-collect-actor` concurrently
  with zero locks.

### 5.4 Pluggable Forwarding & Conditionals
- `in-header-forwarding` (`destructive-stratum`) and `off-heap-forwarding-table`
  (`nondestructive-stratum`, required for C4 concurrent relocation).
- `conditional-registry` with `:weak-before-finalizer` (`L`) vs.
  `:weak-after-finalizer` (`S`), Hayes ephemerons, and forwarding repair.

### 5.5 AMOP Family Metaclass (`clamsara/families`)
`family-class` validates axis compatibility at `finalize-inheritance` for every
`deffamily` declaration (nursery, structure, reclaim, moving, barrier, scope,
and concurrency axes). `build-collector-plan` checks host `memory-space`
capabilities via `validate-component` and assembles any of the 10 built-in
families (`:cheney`, `:mark-sweep`, `:genimmix`, `:g1`, `:iso-g1`,
`:iso-dlg-r`, `:claimore`, `:claimore-dlg-r`, `:c4`, `:lxr`).

---

## 6. Concept 6: Coordination, Commitment `χ`, & Authority

- **Pre-`χ` vs. Post-`χ`:** Failure before `begin-collection-mutation` aborts
  cleanly (`abort-collection`); failure after poisons the collector to `:failed`
  until `abandon-protection`.
- **Concurrent Grace:** Physical reuse requires producer termination
  (`concurrent-mark-coordinator` / `work-packet-ring`), reader quiescence
  (`epoch-domain`), and hardware coherency (`mem-fence` + `shootdown-tlb`).
- **Collector-Mutator Protocol (`clamsara`):** Runtimes (`clamsara/maclina`,
  supervisors) interact with any collector through uniform CLOS methods:
  `collector-admits-size-p`, `collector-reserve`, `collector-reserve-shared`,
  `collector-format-reference`, `collector-refill`, `collector-publish-shared`,
  `collector-collect-minor`, `collector-collect-major`, `collector-live-count`,
  `collector-contains-start-p`, `collector-minor-count`, `collector-major-count`,
  and `collector-make-mutator-context`.
