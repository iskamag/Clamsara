# Clamsara Architecture Specification (SICL-Shaped v20)

Clamsara is a composable garbage collection framework for Common Lisp with
Mezzano supervisor execution as a primary target.

It is organized as **small, acyclic, SICL-shaped protocol systems** paired with
zero-allocation, Snowgrave-closable realizations. Collectors are not fixed
taxonomy labels wrapping monoliths; they are composed from six orthogonal,
lawful concepts whose Level-1 CLOS semantics lower into Level-0 raw machine
operations and are differentially validated against the Level-1 reference.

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
          clamsara/regions  raw-meta  concurrency  ...
                     |                  |
                     +--------+---------+
                              v
          clamsara/g1 -> clamsara/iso (+ DLG-r)
          clamsara/claimore
          clamsara/c4
          clamsara/lxr
```

Capabilities are proved directly on the **actual objects** (`memory-space`
capability mixins, `protection-domain` mixins, `stratum` precision /
atomicity / destructiveness mixins, `object-model` layout) — never on a
detached boolean host descriptor.

---

## 1. Concept 1: Graph Substrate (Objects, References, Locations, Participants)

A running program mutates **References** stored in **Locations** denoting
**Objects** in an address space.

### 1.1 Object Model (Pure Layout)
`object-model` describes physical object layout only (`allocation-quantum`,
`model-covers-extent-p`, `reference-target`, `rebuild-reference`,
`reference-at`, `object-span`, `copy-object`, `map-object-references`).
Forwarding is **not** an intrinsic law of `object-model`; it is a
`forwarding-storage` Stratum (Section 2 & 5).

### 1.2 References (Target + Offset + Edge State)
- `reference-target (model value)` -> `(values base-address interior-offset pointer-p)`.
  Ordinary object-start pointers return `interior-offset = 0`. Derived or
  interior pointers return their offset relative to `base-address` (or resolve
  enclosing start through Geometry's `containing-object-start`).
- **Edge State (In-Pointer Metadata):** `reference-color (model value)` and
  `with-reference-color (model value color)` project collector-owned bits
  carried inside a reference word itself (e.g. C4/ZGC `marked0`/`marked1`/
  `remapped` color bits). Models without colored pointers return `0` and
  passthrough. Edge state is distinct from node state: two references to the
  same object may carry different colors simultaneously.

### 1.3 Locations (Strength, Ordering, Pairing, Stable Handles)
Every reference location `(owner, location)` supports:
- `load-reference` / `store-reference`
- `load-reference-ordered (owner location order)` / `store-reference-ordered (owner location value order)`
- `cas-reference (owner location expected new &optional order)` -> `(values old-value won-p)`
- `location-strength (owner location)` -> `:strong | :weak | :ephemeron-key | :ephemeron-value | :finalizer`
- Optional `reference-location-address (model location)` for address-indexed
  barriers and `describe-reference-location (owner location)` for stable
  re-addressable handles (DLG-r published roots, Evha exact directories).

### 1.4 Reference Participants
External roots, weak/ephemeron/finalizer registries, DLG-r published-root
sets, and cross-heap directories implement one uniform protocol:
- `participant-seed-roots (participant scope visitor)`
- `participant-resolve-conditionals (participant collector live-p-fn mark-fn drain-fn)`
  (and zero-allocation `resolve-conditionals-for-collector` dispatching directly on
  `collector-word-live-p`, `collector-mark-word`, and `collector-drain-mark-work` with zero closures)
- `participant-repair-forwarded (participant model forwarding)`
- `participant-retire-dead (participant live-p-fn)`

---

## 2. Concept 2: Strata (`clamsara/strata-protocol` + `clamsara/strata`)

A **Stratum** is a finite map `Domain -> Value` with default `⊥` (1D spatial
`Index -> Value`, or 2D relational `Row × Column -> Value`).

### 2.1 Composable Mixin Laws
Every Stratum declares its contract via orthogonal CLOS mixins:
- **Precision:** `exact-stratum` vs. `conservative-stratum` (over-approximating:
  sound for remembered/dirty sets, never sound for direct reclamation without
  an exact filter).
- **Destructiveness:** `nondestructive-stratum` vs. `destructive-stratum`
  (in-header forwarding destroys the source header; concurrent relocation
  MUST require `nondestructive-stratum`).
- **Concurrency:** `private-stratum`, `monotone-shared-stratum` (`0 -> 1`
  idempotent writes), `atomic-stratum` (CAS / atomic-OR / fetch-add),
  `double-buffered-stratum` (generation swap), `versioned-stratum` (seal vs.
  dirty generation, e.g. Claimore Fine).
- **Value Algebra:** `bit-stratum`, `byte-stratum`, `word-stratum`,
  `saturating-rc-stratum` (`{0, 1, 2, 3=⊤}` where `⊤ ± 1 = ⊤`),
  `address-stratum`, `record-stratum`.

### 2.2 Algebraic Operations
- Cell ops: `stratum-ref`, `(setf stratum-ref)`, `stratum-cas`,
  `stratum-atomic-or`, `stratum-atomic-add`, `stratum-clear`,
  `stratum-clear-range`.
- Word/bulk ops: `stratum-word-count`, `stratum-word`, `(setf stratum-word)`,
  `stratum-combine! (dst src op)` (`:ior`, `:and`, `:andc2`, `:xor`, `:add`,
  `:sat-add`), `stratum-project! (source destination ratio op)` (`:ior`, `:sum`).
- 2D Slicing: `stratum-rows`, `stratum-columns`, `stratum-edge-ref`,
  `(setf stratum-edge-ref)`, `stratum-slice (matrix row &optional target-view)`
  returning a zero-allocation 1D slice view over row `row`.
- Sparse discovery: `stratum-next-set-cell (stratum start)` ->
  `(values index present-p)` and `stratum-map-set-cells (stratum visitor)`.
- Lifecycle & accounting: `stratum-phase` (`:open`, `:sealed`, `:in-use`,
  `:retired`, `:failed`), `seal-stratum`, `begin-stratum-use`,
  `retire-stratum`, `fail-stratum`, `flip-stratum`, `stratum-charge` (exact
  physical bytes across backing + summary/index storage).

### 2.3 Realizations (Zero Hash Tables, Zero Adjustable Arrays, Zero `etypecase`)
- Backings: `host-bit-stratum`, `host-byte-stratum`, `host-word-stratum`,
  `host-saturating-rc-stratum`, `va-bit-stratum`, `va-byte-stratum`,
  `va-word-stratum`, `va-sparse-word-stratum` (preallocated directory +
  demand-committed VA chunks), `pte-dirty-stratum` (0-byte hardware Tier 0),
  `bitmatrix-stratum`, `double-buffered-stratum-pair`.
- Coarsened summary views (towers of projected Strata):
  - `radix-summary-stratum`: recursive 32-ary / 64-ary OR-projected bit tower
    (generalizes `index-set`).
  - `count-summary-stratum`: recursive SUM-projected occupancy/tournament tree.
  - `bounded-active-stratum`: collector-private fixed-capacity active index
    (cold-rejected on shared strata!).
  - `two-tier-rset-stratum`: bounded sparse card list overflowing into a
    coarsened source-region bit-stratum.

---

## 3. Concept 3: Geometry & Granules

Heap spaces are hierarchical compositions of nested granules addressed by an
open **`granule-indexer`** protocol (never restricted to one contiguous
power-of-two range):
- `shift-indexer`: power-of-two stride over `[base, limit)` (evaporates to `ash`).
- `stride-indexer`: arbitrary exact stride (e.g. 24B/48B segregated pools).
- `segmented-indexer`: discontiguous multi-segment virtual address maps
  (Mezzano multi-area spaces, ZGC sparse VA).

Core Geometry operations:
- `indexer-address->index` / `indexer-index->address` / `indexer-contains-p`
- `same-granule-p (indexer a b)`
- `containing-object-start (space address)` (uses Start-Stratum / BOT / fixed
  stride; unifies interior root resolution, Iso source lookup, and G1 card scan).
- Four carving laws: contiguous bump (with TLAB sub-granule leasing +
  parseability/filler contract), free-run bump (Immix/Claimore/LXR),
  free-list/segregated pool, and multi-granule contiguous span (humongous).
- Per-granule metadata (`role`, `age`, `tams`, `owner-actor`, `public-count`,
  `in-cset`, `external-rc`, `dirty-gen`, `seal-gen`) are modeled as Strata at
  that granule level.

---

## 4. Concept 4: Barrier Transactions & Staged Lowering (`clamsara/lowering`)

Mutator graph events are `alloc/init-store`, `load`, `store`, `cas`, and
`bulk-copy`.

### 4.1 Unified Read & Write Transaction Pipelines
There is **one** `read-barrier` protocol (wired into `mutator-load-reference`
and `barrier-cas-reference`) and **one** `write-barrier` / `barrier-pipeline`
protocol:

- **Store / CAS Transaction:**
  1. `pre-admit` (reserve capacity / join epoch guard)
  2. `[raw old-load]` (emitted **only** when `barrier-needs-old-value-p` is true)
  3. `pre-transform` (may transform stored value, e.g. DLG-r stand-in, enforce
     Strong DLG publication, or request `:retry` before commitment `χ`)
  4. `commit` (sole raw `store-reference` or `cas-reference`)
  5. `post-win` (non-failing completion: SATB push, card dirty, RC/object-log,
     Evha install) OR `post-loss` (rollback reservations + read-barrier heal!)
- **Load Transaction:**
  1. `pre-load-admit`
  2. `raw-load`
  3. `post-load-validate` (may request `:retry` if target sealed, e.g. Evha)
  4. `post-load-heal` (C4 LVB color check -> off-heap forwarding heal ->
     writable-slot CAS heal -> incremental-update mark; DLG-r foreign read trap)
  5. `post-load-release` (in `unwind-protect`: leaves reader epoch cleanly on return or unwind)
- **Object-Level Coalescing Trigger:** `barrier-needs-source-object-p` requests
  `containing-object-start` without requiring `old` or `new` (LXR coalescing
  object snapshot, Steele barrier, object-cards).

### 4.2 Staged Lowering & Differential Validation (`clamsara/lowering`)
Barriers and Strata support two aligned execution levels:
- **Level 1:** Direct CLOS protocol execution (reference semantics).
- **Level 0:** Effect-annotated IR graph (`ir-node` with read/write resource
  footprints & `χ` barriers) -> CLOS optimization passes:
  - **Dead-op elision** (PTE writes evaporate to 0 ops; unused `old` loads and
    unreachable slow paths vanish),
  - **GVN / CSE fusion** (composed `Iso + SATB + Card` computes `src-addr`,
    `dst-addr`, `src-region`, `dst-region`, and immediate tests once),
  - **Stratum evaporation** (shifts, masks, direct raw-memory ops),
  -> `lower-barrier-fast-spec` compiles real collector `barrier-fast-spec`
  declarations directly through this pipeline into standard Common Lisp emission
  + **`verify-lowering-equivalence`** differential checking against Level 1!

---

## 5. Concept 5: Liveness, Forwarding, Conditionals & Reclamation

### 5.1 Partial Collection Scope
Every partial or full collection is defined by `(Scope C, Boundary Proof,
Exposure Proof)`:
- Full GC (`C = All`), GenImmix Minor (`C = Nursery`), G1 (`C = CSet`),
  Iso (`C = Actor Private`, Strong DLG empty boundary), DLG-r (`C = Actor
  Private`, published-root locations + sealed pub epoch), Claimore
  (`C = Block/MB/SB`, `external-rc` + 256×256 matrices), C4 (`C = Relocation
  Pages`, LVB + off-heap forwarding), LXR (`C = Immix Space`, 2-bit saturating
  RC + concurrent SATB cycle backup).

### 5.2 Pluggable Forwarding Storage
`forwarding-storage` decouples relocation tables from `object-model`:
- `in-header-forwarding` (`destructive-stratum`, STW moving collectors)
- `off-heap-forwarding-table` (`nondestructive-stratum`, atomic CAS over
  `va-word-stratum` or `host-word-stratum`, required for C4 concurrent relocation).

### 5.3 Unified Conditionals (`L` vs. `S`)
`conditional-registry` implements `reference-participant` with explicit
`:weak-before-finalizer` (clear against logical `L`) vs.
`:weak-after-finalizer` (clear against physical survivor `S`), Hayes ephemeron
least fixed point, callback support-root ownership, and forwarding repair.

### 5.4 Fallible Relocation
Every relocating collector treats movement as partial/fallible per object
(`Moved(dst)` vs. `Pinned-in-Place`), unifying pinning, humongous objects,
Iso stationary public objects, and evacuation failure.

---

## 6. Concept 6: Coordination, Commitment `χ`, & Authority

- **Pre-`χ` (Speculative / Staged):** Failure restores collector phase cleanly
  (`abort-collection`) and leaves the heap untouched.
- **Post-`χ` (`begin-collection-mutation`):** Failure poisons the collector to
  `:failed` and retains protection until `abandon-protection`.
- **Concurrent Grace before Erasure:** Physical storage reuse requires
  (1) producer termination (`termination-coordinator` over `work-packet-pool`
  and mutator logs), (2) reader quiescence (`epoch-domain`), and
  (3) hardware coherency (`mem-fence` + `shootdown-tlb` before VA reuse).
- **External Seams:** `clamsara/threst-hosted` remains an optional adapter;
  Clamsara core has zero dependency on Threst, Wonderworld, or Capabara.
- **AMOP Collector-Mutator Protocol (`clamsara`):** Runtimes (such as
  `clamsara/maclina` or native supervisors) interact with any collector through
  one uniform, open CLOS protocol without collector-specific `ecase`/`typep`
  branching: `domain-idle-p`, `call-with-protection` / `with-protection`,
  `collector-admits-size-p`, `collector-reserve`, `collector-reserve-shared`,
  `collector-format-reference`, `collector-refill`, `collector-publish-shared`,
  `collector-minor-count`, `collector-major-count`, and
  `collector-make-mutator-context`.
