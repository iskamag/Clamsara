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

Observed with a 32,768-byte nursery and 131,072-byte mature space:

| Program | Managed allocations during TEST* | Minors | Majors |
| --- | ---: | ---: | ---: |
| DIV2 | 240,003 | 232 | 3 |
| DESTRU | 44,828 | 41 | 3 |
| DERIV | 325,003 | 314 | 3 |

Allocation counts include three managed entry/module/literal-vector records.
Collection counts include setup and automatic refill collections, before a
separate final explicit major. The runtime tests additionally check mutable
strings, arrays, symbol identity, captured cells, shared/cyclic literals,
keyword arguments, PROGV, cleanup, nonlocal exits, expired control targets,
host-payload rejection and reclamation after dropping closure graphs.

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

## Hosted performance sample

Run `sbcl --no-sysinit --no-userinit --script tools/maclina-performance.lisp`
with the dependencies registered. This SBCL-specific harness uses three warmed
samples, disables audit observers, and invokes the original TEST* functions
directly, excluding source loading and compilation. Native samples average
100 calls; each VM sample measures one call. Collection-body timing includes
root traversal but excludes the surrounding hosted stop/release protocol.

Measured on a Ryzen 5 3600 with SBCL 2.6.9.254.build/mop-bitvector.7-21a2311d7,
using runtime commit `ba5a6f2`. Median milliseconds per TEST* call:

| Program | Native SBCL | Host-backed Maclina | Clamsara, 128 KiB mature | Clamsara, default 512 KiB mature | Default collection bodies |
| --- | ---: | ---: | ---: | ---: | ---: |
| DIV2 | 1.27 | 194 | 1,036 | 1,059 | 411 |
| DESTRU | 0.39 | 276 | 687 | 773 | 152 |
| DERIV | 0.92 | 502 | 1,773 | 1,857 | 502 |

Both managed configurations use a 32 KiB nursery. Default-heap samples ranged
1,055–1,121 ms, 709–779 ms, and 1,822–1,868 ms respectively. The larger mature
space did not improve these measurements. This compares complete hosted
execution paths, not isolated collector throughput or native compiled clients.

The default managed runs allocated approximately 116, 137 and 247 MiB of host
infrastructure per call, respectively; host GC consumed about 5, 6 and 10 ms.
These host allocations are separate from managed guest payloads. The harness
reports them explicitly: this adapter is not an allocation-free execution path.


## Allocation investigation

The initial host-allocation totals above were dominated by avoidable temporary
call bookkeeping. Every bytecode invocation allocated an activation vector and
root-list cells; VM calls built argument lists; the managed primitive adapter
built result-validation lists/closures; managed CONS built a separate host
root vector, closure and registration cell.

The VM now borrows dynamically scoped argument/frame storage, with the same
writable root protocol. Native callees receive owned argument copies because
APPLY may let an &REST list escape. Managed primitives use a named result
validator with transient MV storage, and CONS reuses the adapter's existing
constructor roots. Unsupported guest values are still checked.

Using the same warmed harness, default heap and machine, host MiB per TEST*:

| Program | Before | After | Reduction | After elapsed ms |
| --- | ---: | ---: | ---: | ---: |
| DIV2 | 116.28 | 11.40 | 90.2% | 1,075 |
| DESTRU | 136.66 | 12.96 | 90.5% | 724 |
| DERIV | 246.71 | 37.53 | 84.8% | 1,750 |

Elapsed time improved much less than allocation; DIV2 was effectively flat.
The remaining allocation profile is mainly VM return-value lists and native
argument marshaling, plus some temporary word boxing. These hosted numbers do
not establish an allocation-free runtime. Dynamic-extent storage still consumes
host stack space; implementations may choose not to stack-allocate it.

After warm-up, nine additional DERIV calls, with result release and full guest
and host collections between batches, left both host dynamic-space usage and
guest live-object count unchanged (57,884,016 bytes and 355 objects). Compiler
program/module/symbol table sizes also stayed fixed. This checks repeated
execution of already-loaded code, not unbounded compilation of new forms.

Regression checks cover escaping native &REST lists, zero/multiple return
values, rejected boxed results, moving roots and all eight Gabriel programs.
On this SBCL, a warmed 10,000-iteration immediate loop and 10,000 managed CONS
allocations each reported zero host bytes; the tests allow 128 KiB for runtime
noise while rejecting the former per-call churn.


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

For measurements, see the [isolated GC profile](maclina-gc-profile.md).
`CLAMSARA_PERF_PROFILE=cpu` adds separate sampled runs to the general workload
harness. Its `:roots-ms` is already included in `:collector-ms`.
