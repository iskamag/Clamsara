# Serialized hosted allocation

`clamsara/threst-hosted-allocation` adds refill and root publication to a Threst
hosted domain. It uses Clamsara's word formats. One caller at a time drives
allocation, collection, release, formatting, and publication.

With this checkout and Threst registered with ASDF:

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

## API

`make-hosted-allocation-context` connects a collector family to an idle
`allocation-domain`. Caller roots live in a simple-vector bank. Collections
visit the bank alongside Threst's actor roots; actor roots remain unsigned
16-bit, while the bank stores full word-format values.

- `allocation-roots` returns the bank as `vector-roots`; `root-values` reads the
  repaired caller roots.
- `allocate-hosted-pair` allocates from two reference cells.
- `allocate-hosted-node` allocates from a reference vector and an optional
  vector of non-reference payload words.
- `mutator-allocator` returns the current allocation route.
- `allocation-refill-actions` returns `(:normal)` or `(:normal :major)`.

## Allocation rules

- Both constructors take an output index in the bank and write the new object
  there, returning `reference, T`.
- The previous slot value stays rooted until the write succeeds. Clear a dead
  value to reclaim it.
- Inputs are mutable simple vectors. Keep their lengths and storage stable
  during the call.
- A non-empty payload must be separate storage from the inputs and bank.
- An output slot may also be an input slot. Object fields are initialized before
  the input is replaced.
- A moving collection repairs input cells in place, including on OOM. After any
  collection, reload live references from the bank or roots; lexical copies are
  not roots.

## Refill

The fast path calls `allocate-pair` or `allocate-node` directly. When capacity
runs out, the host registers the inputs as roots, runs one complete collection,
and retries with repaired values.

- Sticky: one normal attempt, then one full attempt.
- Other families: one normal collection. Region-age may escalate to a major when
  promotion capacity requires it.

Allocation and initialization use the normal mutator route and write barrier.
`allocation-request-valid-p` checks request geometry only, so a valid
request can still run out of live capacity.

## Failure

- `NIL, NIL`: live-capacity OOM. The domain stays idle, the bank and inputs keep
  their repairs, and the output slot keeps its old object.
- A provider error, unexpected collection result, or non-local exit fails the
  domain permanently and keeps its inputs and roots.
- A failed output write can leave the slot changed. There is no rollback, and a
  released Threst generation stays released.

Keep other scheduler and heap operations out of the call.

## Tests

Run `(asdf:test-system :clamsara/threst-hosted-allocation)`. Tests cover moving
roots, aliasing, refill, OOM, and injected failures, isolated cleanly via
`threst:with-isolated-model-state` without mutating caller scheduler state.

## Workload

For a sustained region-age workload, register this checkout and Threst, then
run:

```sh
sbcl --no-sysinit --no-userinit --script tools/generation-workload.lisp
```

The workload allocates 20,001 objects in each word format and keeps a 24-element
sliding list behind a long-lived anchor. Allocation pressure drives every
collection; the runner requires minors and automatic majors and checks each list
value. Final explicit majors retain 25 objects, then reclaim all after the roots
are released. Reported heap bytes measure the managed address range.

For source execution, see the [Maclina client](maclina.md).
