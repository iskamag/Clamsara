# Managed Maclina client

`clamsara/maclina` runs Lisp programs with Clamsara-owned guest objects: conses,
strings, symbols, packages, vectors, functions, captures, lexical cells, and
literal modules. The objects live in an unsigned 64-bit word arena; GenImmix
collects them under a serialized Threst stop.

The language layer follows SICL's client-protocol approach.

## Run

Apply [the Maclina patch](../tools/patches/maclina-execution-roots.patch) to a
checkout based on `9694a60`, and register it before other Maclina sources.
Register Common-macro-definitions, Extrinsicl, Clostrum, Trucler, and
Threst with ASDF.

```lisp
(asdf:load-system :clamsara/maclina)
(defparameter *runtime*
  (clamsara.maclina:make-runtime :nursery-bytes 32768 :mature-bytes 131072))
(clamsara.maclina:load-program *runtime*
  (asdf:system-relative-pathname :clamsara "bench/gabriel/reference/div2.cl"))
(clamsara.maclina:evaluate *runtime* '(testdiv2))
(asdf:test-system :clamsara/maclina)
(asdf:test-system :clamsara/maclina/gabriel)
(asdf:test-system :clamsara/guest-memory)
(asdf:test-system :maclina/execution-roots/test)
```

When calling loaded definitions, read and evaluate forms in the same package.
The default constructor uses GenImmix. The older cons-only systems are
`clamsara/maclina/cons-tests` and `clamsara/maclina/cons-gabriel`.

## Object model

- Guest values are tagged 64-bit words. Fixnums, characters, NIL, and T are
  immediate.
- Host code sees a guest reference as an arena and an offset. It keeps the
  object alive only while stored in a visited root.
- Compiler, interpreter, and VM bookkeeping stay on the host.
- APPLY borrows argument locations. List code that allocates runs in the guest
  with repairable locals.

`clamsara/lisp-client` runs independently of the collector and Maclina. Its
portable list routines compile into the guest environment. The adapter uses
public Maclina and Clostrum protocols.

The adapter runs on host CLOS, outside the Mezzano supervisor.

## What works

- Eight of the nineteen bundled Gabriel programs run.
- Strings, one-dimensional vectors, symbols, packages, captured cells, and
  shared or cyclic literals.
- Keyword arguments, PROGV, cleanup, non-local exits, and expired control
  targets.
- Guest PRINT through a diagnostic printer from managed fields.

## Limits

- Arithmetic uses immediate integers only.
- Boxed numbers, structures, specialized or multidimensional arrays, general
  sequence libraries, property lists, and guest macro definitions are
  unimplemented; unsupported operations signal errors.
- Strings have a managed representation; arrays are one-dimensional general
  vectors.

## Caller rules

- `evaluate` keeps its results until the next evaluation or `release-results`.
- After a collection, reload references from guest variables or visited roots.
  A raw reference belongs to one runtime.
- Execution, collection, and result operations need one exclusive caller with
  custody of shared host controls.
- Heap and VM stack exhaustion signal errors.

## Root enumeration

`map-execution-roots` streams writable stack, argument, binding, activation, and
client roots directly, with no census or per-root objects. Each callback borrows
one root location; its designator expires when the callback returns.

- Locations may repeat; marking and forwarding must be idempotent on repaired
  values.
- Root storage and control topology stay stable while stopped.
- The visitor must not keep a borrowed designator.
- Compiler trace maps can be enumerated directly.

Host modules, templates, closures, and lexical cells have two traversal slots.
A linked worklist walks shared and cyclic control graphs once without
allocating, then clears the slots on exit. Users of shared host controls must
be stopped; overlapping custody is rejected.

A provider or visitor may fail after partial repair; the collector then keeps
protection and refuses execution.

## Verification

The runner loads unchanged files from `bench/gabriel/reference` and calls the
original TEST* entries: **TAK, TAKR, TAKL, CTAK, STAK, DIV2, DESTRU, DERIV**.
Results must match native Lisp and an independent Maclina client backed by host
conses. Cons construction and CAR/CDR event counts and digests must also match;
that client is the differential oracle.

Tests cover repeated locations, cycles, foreign custody, interrupted walks,
visitor-failure recovery, and more than 131,072 roots. `test/stream-roots.lisp`
provides the bitmap root fixture, also run through Snowgrave and configured
execution.
