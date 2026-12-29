# Managed Maclina client

`clamsara/maclina` runs Common Lisp programs with Clamsara-owned guest objects:
conses, strings, symbols (with traced property lists), packages, vectors,
records (`defstruct`), `:test` (`eq`/`eql`/`equal`) hash tables, boxed numbers
(bignums, IEEE-754 single/double floats, ratios, complex numbers), functions,
closures, lexical cells, control handles, and literal modules.

All objects live in an unsigned 64-bit word arena (`clamsara/guest-memory`)
supporting colored edge metadata (bits 61..63), atomic CAS, and unified
read/write barriers. Any of Clamsara v21's **8 runtime collectors** can back a
guest runtime through `build-collector-plan`, EQL-specialized
`make-guest-collector-heap`, and the uniform CLOS collector-mutator protocol
(`:genimmix`, `:g1`, `:iso-g1`, `:iso-dlg-r`, `:claimore`, `:claimore-dlg-r`,
`:c4`, `:lxr`).

The language layer (`clamsara/lisp-client`) follows SICL's client-protocol approach.

## Run

Apply [the Maclina patch](../tools/patches/maclina-execution-roots.patch) to a
checkout based on `9694a60`, and register it before other Maclina sources.
Register Common-macro-definitions, Extrinsicl, Clostrum, Trucler, and
Threst with ASDF.

```lisp
(asdf:load-system :clamsara/maclina)
(defparameter *runtime*
  (clamsara.maclina:make-runtime :collector :genimmix
                                 :nursery-bytes 32768 :mature-bytes 131072))
;; Also supports :g1, :iso-g1, :iso-dlg-r, :claimore, :claimore-dlg-r, :c4, :lxr:
;; (clamsara.maclina:make-runtime :collector :claimore-dlg-r :region-size 16384 :region-count 32)
(clamsara.maclina:load-program *runtime*
  (asdf:system-relative-pathname :clamsara "bench/gabriel/reference/div2.cl"))
(clamsara.maclina:evaluate *runtime* '(testdiv2))
(asdf:test-system :clamsara/maclina)
(asdf:test-system :clamsara/maclina/gabriel)
(asdf:test-system :clamsara/guest-memory)
```

When calling loaded definitions, read and evaluate forms in the same package.
The default constructor uses `:genimmix` under a serialized Threst stop.
Multi-actor clusters are constructed via `make-iso-maclina-cluster` in
`:strong-dlg` (Iso+G1 eager publication), `:dlg-r` (Iso+DLG-r lazy guarded
publication), or `:claimore-dlg-r` (Claimore v21 + DLG-r lazy guarded
publication) mode.

## Object model

- Guest values are tagged 64-bit words. Fixnums (`signed-byte 61`), characters,
  `NIL`, and `T` are immediate. Pointer words carry 3-bit edge color metadata in
  bits 61..63 (used by C4 LVB and DLG-r guarded stand-ins).
- Host code sees a guest reference as a preallocated `(memory, offset, color)`
  handle. It keeps the object alive only while stored in a visited root.
- Field reads execute through `mutator-load-reference` (activating C4 LVB and
  DLG-r read barriers with zero overhead when unbound) and field stores execute
  through `mutator-store-field` (passing the source object directly to
  Claimore and LXR barriers).
- Compiler, interpreter, and VM bookkeeping stay on the host.
- `APPLY` borrows argument locations. List code that allocates runs in the guest
  with repairable locals.

`clamsara/lisp-client` runs independently of the collector and Maclina. Its
portable list routines (`lisp/cons.lisp`) compile into the guest environment.
The adapter uses public Maclina, Clostrum, and Clamsara protocols.

The adapter runs on host CLOS, outside the Mezzano supervisor.

## What works

- **14 of the 19 bundled Gabriel programs** run unmodified (`tak`, `takr`,
  `takl`, `ctak`, `stak`, `div2`, `destru`, `deriv`, `dderiv`, `boyer`,
  `browse`, `triang`, `frpoly`, `traverse`).
- Full managed boxed numeric tower (bignums, portable IEEE-754 single/double
  floats, ratios, complex numbers, bitwise ops, `sin`/`cos`/`pi`).
- Strings, one-dimensional vectors (`:initial-element`, `:initial-contents`),
  symbols with traced property lists (`symbol-plist`/`get`/`(setf get)`),
  `gensym`/`gentemp`, packages, guest records & `defstruct`, `:test`
  (`eq`/`eql`/`equal`) hash tables with zero-allocation in-place GC rehashing,
  closures, captured lexical cells, and shared or cyclic literals.
- `defmacro`, `defconstant`, backquote/quasiquote, keyword arguments, `PROGV`,
  `UNWIND-PROTECT`, non-local exits, and expired control targets.
- Multi-actor Iso+G1, Iso+DLG-r, and Claimore+DLG-r clusters with independent
  actor-local / nursery GCs, foreign-actor isolation checks, and global pauses.
- Guest `PRINT`/`PRINC` through a diagnostic printer from managed fields.

## Limits

- Multidimensional/bit-specialized arrays, full `FORMAT`, file streams/I/O
  (`fprint`, `fread`, `tprint`, `puzzle`), and `fft` (whose 1988 source lacks a
  non-Excl/Lucid/KCL `:element-type` read-time branch on SBCL) are outside this
  minimal guest subset; unsupported operations signal errors.
- Arrays are one-dimensional general vectors (with CLHS-conformant element-type
  upgrading to `T`); strings have a compact 32-bit-codepoint managed layout.

## Caller rules

- `evaluate` keeps its results until the next evaluation or `release-results`.
- After a collection, reload references from guest variables or visited roots.
  A raw reference belongs to one runtime.
- Execution, collection, and result operations need one exclusive caller with
  custody of shared host controls.
- Heap and VM stack exhaustion signal errors.

## Root enumeration

`map-execution-roots` streams writable stack, argument, binding, activation, and
client roots directly through downward dynamic-extent lexical closures, with no
census or per-root objects. Each callback borrows one root location; its
designator expires when the callback returns.

- Locations may repeat; marking and forwarding must be idempotent on repaired
  values.
- Root storage and control topology stay stable while stopped.
- The callback must not retain a borrowed designator.
- Compiler trace maps can be enumerated directly.

Host modules, templates, closures, and lexical cells have two traversal slots.
A linked worklist walks shared and cyclic control graphs once without
allocating, then clears the slots on exit. Users of shared host controls must
be stopped; overlapping custody is rejected.

A provider or callback may fail after partial repair; the collector then keeps
protection and refuses execution.

## Verification

The `:clamsara/maclina/gabriel` runner loads unchanged files from
`bench/gabriel/reference` and calls the original `TEST*` entries across **14
Gabriel benchmarks**: **TAK, TAKR, TAKL, CTAK, STAK, DIV2, DESTRU, DERIV**
(differential-audited against native Lisp AND an independent host-backed Maclina
oracle matching exact cons construction and CAR/CDR event digests) plus
**DDERIV, BOYER, BROWSE, TRIANG, FRPOLY, TRAVERSE** (matched against native
Lisp). `:clamsara/maclina` additionally runs Gabriel benchmarks, hostile
cyclic-churn workloads, 2,000-entry hash-table GC-rehash regressions, deep
C4/LXR workloads, and Iso+G1 / Iso+DLG-r / Claimore+DLG-r multi-actor clusters
across **all 8 collectors** (`:genimmix`, `:g1`, `:iso-g1`, `:iso-dlg-r`,
`:claimore`, `:claimore-dlg-r`, `:c4`, `:lxr`).

Tests cover repeated locations, cycles, foreign custody, interrupted walks,
callback-failure recovery, and more than 131,072 roots. `test/stream-roots.lisp`
provides the bitmap root fixture, also run through Snowgrave closed execution.
