# Managed Maclina client

`clamsara/maclina` runs Lisp programs with Clamsara-owned guest objects: conses,
strings, symbols, packages, vectors, functions, captures, lexical cells, and
literal modules. They live in an unsigned 64-bit word arena; GenImmix collects
their payload and decides their lifetime under a serialized Threst hosted stop.

The language layer uses SICL-style portable facilities and small client
protocols. Standard macros come from Common-macro-definitions, environments from
Clostrum/Trucler, and SETF expansion from Extrinsicl's exported protocol.

## Run

Apply [the Maclina patch](../tools/patches/maclina-execution-roots.patch) to a
separate checkout based on `9694a60`, and register it before other Maclina
sources. Register Common-macro-definitions, Extrinsicl, Clostrum, Trucler, and
Threst with ASDF. Loading Clamsara leaves installed dependencies unchanged.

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

Call loaded definitions from forms read and evaluated in the same package. The
default constructor uses GenImmix; the older cons-only fixtures are
`clamsara/maclina/cons-tests` and `clamsara/maclina/cons-gabriel`.

## Ownership and protocols

The arena stores tagged integer words, never host pointers. Fixnums, characters,
NIL, and T are immediate. Host-held guest references are arena-plus-offset
handles with no payload; a visited root location keeps the object alive.

The compiler, bytecode interpreter, immutable code templates, argument/root
locations, and active control targets remain host infrastructure. Guest
functions hold managed literal modules and capture vectors; native constant
banks hold link descriptors. Compiler syntax enters through literal
materialization, preserving sharing and cycles. PRINT streams from managed
fields through a diagnostic printer.

[`clamsara/lisp-client`](../lisp/client.lisp) is collector- and
Maclina-independent. Its [portable list routines](../lisp/cons.lisp) compile
into the guest environment. The adapter relies on public compiler, execution,
root-location, closure, lexical-cell, and Clostrum cell protocols. APPLY
marshals borrowed argument locations, and allocation-capable list algorithms run
in Maclina with repairable locals. Native callees get owned argument copies
because an &REST list may escape. Scalar primitives accept only admitted
immediates and reject unsupported boxed results.

The adapter is host CLOS infrastructure, separate from Mezzano supervisor code.

## Verification

The runner loads unchanged files from `bench/gabriel/reference` and calls the
original TEST* entry points: **TAK, TAKR, TAKL, CTAK, STAK, DIV2, DESTRU,
DERIV**. Results must match native Lisp and an independent host-cons client.
Cons construction and CAR/CDR event counts and digests must also match. The
host-cons client supplies the differential oracle.

Runtime tests cover strings, arrays, symbols, captured cells, shared and cyclic
literals, keywords, PROGV, cleanup, non-local exits, expired targets,
host-payload rejection, and closure reclamation.

## Limits

Eight of nineteen bundled Gabriel programs work. Arithmetic is immediate-integer
only. Boxed numbers, structures, specialized and multidimensional arrays,
general sequence libraries, property lists, and guest macro-definition execution
are unimplemented; unsupported operations signal errors. Arrays are
one-dimensional general vectors; strings have their own managed representation.

`evaluate` keeps returned values until the next evaluation or
`release-results`. Reload references from guest variables or visited roots after
collection. Raw references stay within their runtime. Execution, collection, and
result operations need one exclusive caller with custody of shared host control
objects. Heap and VM stack exhaustion signal errors.

## Root enumeration

`map-execution-roots` streams writable stack, argument, binding, activation, and
client roots without a census, source index, or per-root objects. The Clamsara
bridge borrows one source/location per callback; the designator is invalid
afterwards.

Enumeration may repeat a location. Marking and forwarding must be idempotent on
repaired values, so aliases need no duplicate search. Root storage and topology
stay stable while stopped, and the visitor retains no borrowed designator. The
same contract supports compiler trace maps without Maclina.

Host modules, function templates, native closures, and native lexical cells have
two traversal slots each. An intrusive FIFO walks shared and cyclic control
graphs once, allocating nothing, and clears the slots on every exit. Users of
shared host control objects must be stopped; overlapping custody is rejected.

A provider or visitor may fail after partial repair. Failure is final: the
collector keeps its protection and refuses execution.

Tests cover repeated locations, cycles, foreign custody, interrupted walks,
visitor-failure recovery, and more than 131,072 roots, with a warmed
zero-allocation walk on SBCL. `test/stream-roots.lisp` supplies a bitmap
provider with stable and borrowed designators that also runs through Snowgrave
and configured execution.
