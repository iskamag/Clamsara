# Serialized hosted allocation

`clamsara/threst-hosted-allocation` combines the existing word formats and
Threst hosted model. One exclusive event-driving caller owns the entire
allocation, collection, release, formatting and root-publication interval.
It supplies no native safepoint, rootmap, residency or supervisor admission.

```lisp
(asdf:load-system :clamsara/threst-hosted-allocation)
(let* ((domain (clamsara.threst-hosted:make-hosted-domain
                :class 'clamsara.threst-hosted:allocation-domain))
       (memory (clamsara.word-memory:make-pair-memory domain 512))
       (a (clamsara:make-bump-allocator memory 0 128))
       (b (clamsara:make-bump-allocator memory 256 384))
       (family (clamsara:make-cheney a b))
       (context (clamsara.threst-hosted:make-hosted-allocation-context
                 family (vector nil nil)))
       (inputs (vector nil nil)))
  (clamsara.threst-hosted:allocate-hosted-pair context 0 inputs)
  (aref (clamsara:root-values
          (clamsara.threst-hosted:allocation-roots context)) 0))
```

Cold construction binds one context per `allocation-domain`, one family and a
persistent simple-vector caller root bank. `allocation-roots` returns its
canonical `vector-roots` owner; use `root-values` to read repaired caller roots.
Every domain collection enumerates that bank alongside the actual authenticated
Threst actor selection. Caller roots belong to this additional host provider;
Threst's selection is not changed to include them. Actual model actor roots
retain their unsigned 16-bit constraint; the caller bank uses word-format values.

Both constructors take an explicit output index in that bank. They publish the
completed object into the slot before returning reference,T. The old slot value
remains rooted until successful replacement. Clear an old value explicitly when
it is dead and should be reclaimable. An output slot may also be an input slot:
all object fields are initialized before that input is replaced.

`allocate-hosted-pair` consumes a mutable simple vector with two reference cells.
`allocate-hosted-node` consumes a mutable simple vector of references and an
optional separate stable simple vector of nonreference payload words. A nonempty
payload cannot be the input vector or caller bank. Keep input lengths/storage
stable and do not mutate them during the call. Moving collection repairs the
actual input cells in place, including when allocation finally returns OOM.
Reload every caller live reference from its actual root after possible
collection; old lexical scalar copies are not roots. The ordinary low-level
`allocate-pair` and `allocate-node` remain noncollecting formatters.

The ordinary fast path calls those formatters directly without publishing an
input provider. A capacity miss precedes reservation publication, so the host
can borrow the construction inputs, run the existing complete collection entry,
then retry with repaired values and the family's current allocator. Cheney uses
its source after exchange; region-age allocation uses Eden. Sticky collection
permits one normal attempt and, if its retry still misses, one full attempt.
Other supplied families permit one normal collection; the full region-age
family already chooses major internally when promotion capacity requires it.
All reservations and initialization use ordinary mutator authority and the
actual public write barrier. The exported `mutator-allocator` pure query selects
the current route; `allocation-refill-actions` is a cold extension returning
exactly `(:normal)` or `(:normal :major)`.

Core `allocation-request-valid-p` is a pure, exact T/NIL geometry query also
used by `reserve`. It does not test free capacity: a request larger than a plain
bump region can still have valid geometry and produce bounded OOM. Pool stride
and bounded-buffer object limits are request geometry. A normal false preflight
signals an invalid request with the domain still idle and no reservation; an
unknown receipt or provider exit under the interval quarantines it.

After these finite actions, NIL,NIL means live-capacity OOM. The domain remains
idle, the caller bank and input vector retain all repairs, and the output slot
still holds its previous object with any root repair applied. A provider error,
unknown collection receipt or nonlocal exit instead quarantines the domain,
retaining input custody and published
inventory. An output store that writes and then fails can leave the output slot
changed. There is no rollback or administrative recovery. An already released
Threst generation remains released after an outer failure. Serialized exclusion
must continue; this profile supplies no fence around arbitrary raw scheduler
calls.

Run `(asdf:test-system :clamsara/threst-hosted-allocation)`. Its hosted controls
cover moving arguments, aliases/cycles, input-bank/output aliases, repeated
semispace exchange, sticky minor/full fallback, generation major escalation,
bounded OOM and failures across formatting, publication and collection release.
The warmed pair fast-path allocation sample is an SBCL observation, not native
or first-call evidence. This optional system adds no dependency to core Clamsara.

For a sustained region-age workload, register this checkout and Threst with
ASDF, then run:

```sh
sbcl --no-sysinit --no-userinit --script tools/generation-workload.lisp
```

It allocates 20,001 objects in each of the pair and headered word formats,
maintaining a 24-element sliding list through a long-lived mutable anchor.
Allocation pressure drives all collections during the loop; the runner requires
both minors and automatic majors and checks every list value after each allocation.
The final explicit majors must retain exactly 25 objects, then reclaim everything
after the workload releases its roots. The reported heap bytes count the managed
address range, not host memory or collector metadata. This runs the hosted refill,
root repair, and write barrier paths; it is not a Maclina program. For source
program execution, use the separate [Maclina client](maclina.md).
