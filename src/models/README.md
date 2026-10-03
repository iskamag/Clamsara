# Independent word model

Load `clamsara/word-model` and select
`clamsara.word-model:make-word-object-model` as the object-model offer. Construction
returns a separate bound model; the offer and its catalogue stay unchanged.

This concrete sequential ABI implements fixed-size kinds with sequential strong,
weak and ephemeron word locations. Negative fixnums encode references; the low
nibble distinguishes canonical, tagged and interior forms. Nonnegative fixnums,
symbols, characters and single floats are inert immediate values. Kind names
are non-nil inert identities or strings; description queries return defensive
copies of names and vectors. Unsupported layouts and names reject cold.

Each binding owns its byte payload and reference-word planes, representation
sizes/kinds/generations, immutable geometry, location pool, historical handle
pool, staging buffers and installation receipts. Construction enumerates that
complete storage graph. Current ownership comes from the installed layout and
liveness from its owner's authoritative start map. Representation headers do
not replace that map. Addresses must fit the fixnum encoding and all map cells
must be multiples of eight bytes.

Borrowed locations expire on callback exit. Handles do not root an object and
never recycle; exhausted history returns the protocol's retry result. A staged
handle requires its future object generation and the exact installation receipt.
Ordinary allocation at that address cannot publish it. Receipts survive scratch
reuse; retirement/reinitialization invalidates the previous object generation.

The tests run actual SemiSpace and MarkSweep graphs with tagged/interior roots,
sharing, cycles, weak references, ephemerons, finalizers and staged corrections.
Generational promotion and major reclamation also execute with MarkSweep, Immix
and copying mature storage. Hosted compatibility functions are poisoned during
these histories. The allocation diagnostic instruments both the model and
collector code and measures complete warmed allocate/collect/reclaim rounds.

This is a separate representation implementation, with no hosted object-model
inheritance. Its ordered operations require the sequential profile's exclusion
of competing writers. Concurrent correction, native header/stack/root layouts,
Snowgrave closure and Mezzano supervisor admission need their own target evidence.
