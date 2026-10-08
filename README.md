Clamsara (pre-alpha)

This is a composable framework for garbage collectors on Common Lisp. Similar to MMTK, but primarily targeting CL implementations.

The sequential hosted engine implements NoGC, the SemiSpace moving baseline,
MarkSweep, Immix, and generational compositions with MarkSweep, Immix or copying mature
storage.
The current specification is [v16](paper-v16/README.md), with
[v15](paper-v15/README.md) retained as the preceding version. Optional profiles
(Evha, Claimore, checkpoint persistence and concurrent tracing) and Mezzano
target admission still have implementation work remaining.

There is a paper documenting the specification, but it's not yet public.

Load it via asdf

Cold construction uses Closer MOP. The protocols and relation kernels are
portable Common Lisp; the supplied host memory accounting and concurrent atomics
currently require SBCL. Other targets supply those client capabilities. Mezzano
supervisor execution additionally requires Snowgrave closure and target admission.

```sh
(asdf:load-system :clamsara)
(asdf:test-system :clamsara)
```

A benchmark harness over the checked-in Gabriel workloads compares the
collectors (`bench/gabriel/README.md`).

Copying and marking spaces expose public role classes and readers. Metadata
consumers use the same logical component with packed, scalar or hosted inline
storage; `make-host-inline-marks` binds real physical header fields during
ordinary construction.

Address reconstruction and representation retirement dispatch through the bound
object model. The optional `clamsara/word-model` system supplies a separate fixed-word
ABI with its own descriptors, integer reference encodings, borrowed locations,
immutable generation handles and staging pools. It has no hosted object-model
inheritance. Real moving, marking, conditional, finalizer and generational tests
run through it while hosted compatibility entries are disabled. Its fixed-size,
sequential word profile remains separate from native target admission.

The collector checkpoint interface admits `:settled` for supported built-in
sequential owners. A cold lease freezes the supplied actor identities and closes
ordinary entries. Preparation retains an actual host stop and validates its
writable roots; these actors park. End drops the collector pin while the host
stop stays closed. Restore validates carried starts, allocator claims, metadata,
finalizer queues/history and model state without initialization; publication
uses a separate owner entry at the host's activation barrier, after restored
provider owners validate their selected roots under fresh coverage. Unsupported owners
and the unfinished resumable `:epoch` mode reject admission. This interface does
not serialize heap pages or provide a native image/continuation adapter.
The [checkpoint chapter](paper-v16/chapters/persistence.tex) specifies ownership,
abort and host binding rules.

Metadata traversal and mark retirement reuse construction-owned
state; their warmed hosted allocation checks run in the acceptance suite.
Packed ordinal marks also support finite owner-defined cell keys, with ordinary
construction, traversal, projection and explicit-key transfer. Address-bound
queries reject for that provider.

For isolated worktree testing without native startup files:

```sh
sbcl --no-sysinit --no-userinit --script tools/test-worktree.lisp clamsara
```

The SBCL allocation diagnostic recompiles into a separate cache, verifies its
profiler with an allocating control, and measures warmed ordinal traversal and
minor/major rounds with all three mature providers, plus collection/reclamation
through the independent word model:

```sh
sbcl --no-sysinit --no-userinit --script tools/collector-allocation-probe.lisp
```

This measures instrumented Clamsara code; target and uninstrumented native
callees require their own admission evidence.

The separate checkpoint diagnostic measures warmed stopped preparation, retained-root
validation, repeated/rejected calls, End, inactive restore and owner publication:

```sh
sbcl --no-sysinit --no-userinit --script tools/checkpoint-allocation-probe.lisp
```

Hosted generic establishment runs before measurement. Native supervisor
admission must supply prebound closed entries and validate their first invocation.

`CLAMSARA_TEST_DEPENDENCIES` adds colon-separated dependency source trees, for
example when running `clamsara/workload/test`. Compilation output stays in
the selected checkout's ignored `.asdf-cache/` directory.
The optional workload adapter needs Maclina's client rest-construction hook;
the [adapter documentation](src/workload/README.md) includes the dependency
patch and its independent test. Core Clamsara loading has no Maclina dependency.
