# v16 workload adapter

This directory is the only bridge from the upstream Maclina bytecode engine to
the Clamsara runtime. It is not a legacy `src/maclina/` facade.

## Maclina dependency

The adapter requires the public generic
`maclina.vm-cross:listify-rest-args (client nfixed stack argsi nargs)`.
Upstream Maclina at `d92e925` has only a process-wide host-list helper. Apply
the checked-in [dependency patch](../../tools/maclina-client-rest.patch) to that
checkout, or select a checkout already providing the hook. The patch adds the
client entry to both short and long bytecodes, preserves the ordinary default,
and includes `maclina/client-rest/test` (local dependency commit `9694a60`).
Loading the adapter with an unpatched
dependency fails explicitly before compiling its methods. Core `clamsara`
does not depend on Maclina.

For an isolated dependency worktree, put it first in
`CLAMSARA_TEST_DEPENDENCIES` when running `tools/test-worktree.lisp`.
An installed patched Maclina needs no special loading syntax. The adapter
specializes its own client; it never replaces a Maclina function definition.

## Argument and call ownership

Original VM argument words remain read-only during rest construction, since
keyword parsing still consumes them. Missing optional arguments produce an
empty rest list. Each builder borrows a disjoint fixed native-cell extent for
pending inputs and the partial managed tail. The provider enumerates those
actual cells while the extent is published; every exit clears only that extent.
Compiler macro bodies keep host syntax lists through the default client entry.

Guest `APPLY` validates a finite proper managed tail, resolves symbol designators
in the guest environment, reserves the VM/frame/root/native-cell capacity, and
spreads fixed and tail arguments into a registered native chain. It retains the
callee's known code/captures and every argument through allocation and nonlocal
exit, preserving all outgoing values. The chain is interpreter control storage,
not guest list payload. `LISTP` and `ENDP` recognize the managed representation,
including uses introduced by ordinary `POP`/`DOLIST` macro expansion.

`workload-eval` dynamically selects its environment's client and VM, so source
evaluation remains correct after another workload environment is constructed.
Arbitrary foreign native captures, general native execution and supervisor
admission remain separate requirements; these ordinary interpreter calls do
not claim allocation-free execution.

## Setup contract

`make-workload-environment` receives an already constructed v14 configuration,
execution record, allocation domain, root client, a registered root provider,
its registration token, fixed location tokens, and opaque object-kind offers.
It calls only `configuration-object-model`, `configuration-barrier`, and
`bind-mutator`. It does not construct an implicit heap, root vector, plan, or
host-GC fallback.

`kinds` is a property list of `workload-kind` values. At minimum the client
must provision `:cons`, `:array`, and `:struct` descriptions. Their strong
identities are supplied by the bound model. Allocation asks
`object-kind-descriptor` for the opaque descriptor and then calls the v14
`allocate-object` protocol.

A source CAR/CDR/AREF/SETF operation uses the private model helper
`%call-with-simulator-reference-location` with `:strong` and the declared
identity. It never scans all slots or computes an address offset. The public
`map-reference-locations` mapper remains the complete collector scanner.

The root provider must cover the preallocated Maclina stack, global variable
cells, dynamic binding cells and closure environments. Exhausting this bound
is an explicit failure. Root stores use `root-provider-store`; they never write
a host slot directly before the composed `:root-store` event commits.

## Workload acceptance

`run-canonical-gabriel` enumerates all 19 checked-in reference files and calls
each source file's own `TEST*` function. It has no skip ledger and no reduced
lookalikes. `run-unmodified-boehm-gcbench` requires an explicit upstream source
pathname and defaults to the original depth 18. It rejects
`test/fixtures/boehm-gc.lisp`, which is a Scheme-to-Common-Lisp translation,
not an unmodified upstream source.

The adapter lowers quoted source lists to managed CONS constructor calls at the
interpreter boundary. This changes no benchmark bytes and is required for
quoted benchmark data to reside in managed storage rather than in host literal
lists. Host symbols, code, and streams remain client-provided objects; any
managed references held by them must be covered by registered providers.
