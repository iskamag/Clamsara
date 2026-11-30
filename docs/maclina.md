# Managed Maclina client

`clamsara/maclina` executes Lisp programs with supported guest objects owned by
Clamsara. Conses, strings, symbols, packages, vectors, functions, captures,
lexical cells and literal modules live in an unsigned 64-bit word arena.
GenImmix collects their payload and determines their lifetime. Collection runs
under a serialized Threst hosted stop.

The language layer follows the SICL approach: portable facilities and small
client protocols. It uses Common-macro-definitions for standard macros,
Clostrum/Trucler for environments, and Extrinsicl's exported SETF-expansion
protocol. This is not a SICL ABI or a complete Common Lisp implementation.

## Run

Apply [the Maclina patch](../tools/patches/maclina-execution-roots.patch) to a
separate checkout based on `9694a60`, then register it before other Maclina
sources. Register Common-macro-definitions, Extrinsicl, Clostrum, Trucler, and
Threst with ASDF. Loading Clamsara does not modify installed dependencies.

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

Read and evaluate forms in the same package when calling loaded definitions.
The default constructor selects GenImmix; the older cons-only fixtures are
separate `clamsara/maclina/cons-tests` and `clamsara/maclina/cons-gabriel` systems.

## Ownership and protocols

The arena contains tagged integer words, never host object pointers. Fixnums,
characters, NIL and T are immediate values. Guest references held by host code
are address handles containing only an arena and offset. They carry no payload
and do not keep an object alive unless published in a visited root location.

Maclina's compiler, bytecode interpreter, immutable code templates, source-name
identities, argument/root locations and active control targets remain host
infrastructure. Guest functions hold managed literal modules and capture
vectors; native constant banks hold link descriptors instead of guest literal
payloads. Compiler syntax enters through literal materialization, preserving
sharing and cycles. PROCLAIM and function names cross back as compiler syntax.
Guest computation does not export a graph for host-backed execution. PRINT
streams directly from managed fields through a diagnostic printer; it is not
a complete ANSI printer.

[`clamsara/lisp-client`](../lisp/client.lisp) has no collector or Maclina
dependency. Its [portable list routines](../lisp/cons.lisp) compile into the
guest environment. The adapter uses public compiler, execution, root-location,
closure, lexical-cell and Clostrum cell protocols. Neither VM-private storage
nor a particular Clostrum cell representation is part of the client contract.
APPLY marshals borrowed argument locations; allocation-capable list algorithms
run in Maclina with repairable locals. Scalar primitives accept only admitted
immediate values and reject unsupported boxed results.

The hosted word arena and adapter are not native Mezzano supervisor code.
Host infrastructure allocates and uses CLOS; this test does not demonstrate
allocation-free supervisor execution or the engine's memory-overhead target.

## Verification

The runner loads unchanged files in `bench/gabriel/reference` and invokes the
original TEST* entry points: **TAK, TAKR, TAKL, CTAK, STAK, DIV2, DESTRU, DERIV**.
Results must agree with native Lisp and an independent host-cons Maclina client.
Cons construction and CAR/CDR read/write event counts and rolling digests must
also agree, so returning NIL alone cannot pass the allocation-heavy programs.
The host-cons execution is an oracle, not backing for the managed execution.

The runtime tests additionally check mutable strings, arrays, symbol identity,
captured cells, shared/cyclic literals, keyword arguments, PROGV, cleanup,
nonlocal exits, expired control targets, host-payload rejection and reclamation
after dropping closure graphs.

## Limits

This is eight of nineteen bundled Gabriel programs. Arithmetic supports
immediate integers only. Boxed numbers, structures, specialized/multidimensional
arrays, general sequence libraries, property-list operations and guest macro
definition execution remain unimplemented. Unsupported operations fail; there
is no native list/array fallback. Arrays currently support one-dimensional
general vectors, and strings have their own managed representation.

`evaluate` retains returned values until the next evaluation or `release-results`.
A host caller must not reuse a raw reference copy after collection; keep values
in guest variables or visited root locations. Runtimes cannot exchange raw
references. Execution, collection and result operations require one exclusive
caller, including custody of shared host control objects. Heap and VM stack
capacity exhaustion signal errors; there is no root-census capacity.

## Hosted execution bounds

The VM borrows dynamically scoped argument/frame storage with the same writable
root protocol. Native callees receive owned argument copies because APPLY may
let an &REST list escape. Managed primitives use a named result validator with
transient MV storage, and CONS reuses the adapter's existing constructor roots.
Unsupported guest values are still checked. Dynamic-extent storage still
consumes host stack space; implementations may choose not to stack-allocate it.

Regression checks cover escaping native &REST lists, zero/multiple return
values, rejected boxed results, moving roots and all eight Gabriel programs.
Allocation tests reject per-call churn while allowing bounded runtime noise.

## Direct root enumeration

`map-execution-roots` streams writable stack, argument, binding, activation,
and client root locations. It builds no census, source index, or per-root
location objects. `root-capacity` has been removed from the execution/runtime
constructors. The Clamsara bridge borrows one source/location for each callback;
its designator is invalid after the callback returns.

Root enumeration may repeat a location. Collector marking/forwarding must be
idempotent on already-repaired values, so aliases require no duplicate search.
Physical root storage and the root/control topology stay stable while stopped.
The visitor consumes each location synchronously and must not retain a borrowed
owner/location designator. This contract also permits direct enumeration from
compiler trace maps without any Maclina dependency.

Host modules, function templates, native closures and native lexical cells
have two traversal slots each. An intrusive FIFO walks shared/cyclic control
graphs once and clears these slots on every exit. It allocates no queue nodes
and reserves no capacity-sized buffers. Every user of shared host control
objects must be stopped; overlapping control custody is rejected. These slots
belong to compiler/interpreter infrastructure, not managed guest payloads.

There is no preflight census or rollback promise. A provider or visitor may
fail after earlier locations have been repaired. The collector then retains
its protection and refuses execution; clearing temporary walk/bridge state
does not authorize resumption. Tests explicitly fail during the repair pass.

Tests cover repeated locations, distinct sources, cyclic/shared controls,
foreign control custody, interrupted walks, reuse after an isolated visitor
failure, and more than 131,072 roots. A warmed large walk asserts zero host
allocation on SBCL. The independent bitmap provider in `test/stream-roots.lisp`
checks moving repair with both stable addresses and borrowed designators;
scalar words resembling pointers are excluded by the map. The same provider
runs through Snowgrave closure and configured execution. This is a protocol
fixture, not a native SICL or Mezzano binding.

Measurement notes and recorded run data live in the untracked `agent-board/`
working area; this document describes behaviour, not a particular machine.
