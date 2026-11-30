# Serialized hosted allocation

`clamsara/threst-hosted-allocation` adds allocation refill to the Threst hosted
model using Clamsara's word formats. One exclusive event-driven caller owns
allocation, collection, release, formatting, and root publication.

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

## Caller roots

Cold construction binds one context to an `allocation-domain`, a family, and a
persistent simple-vector caller root bank. `allocation-roots` returns its
canonical `vector-roots`; `root-values` reads the repaired roots. Each domain
collection enumerates the bank as an additional host provider alongside the
authenticated Threst actor selection. Actor roots stay unsigned 16-bit; the bank
uses word-format values.

## Allocation

Both constructors take an output index in the bank and publish the finished
object there before returning `reference, T`. The previous value stays rooted
until replacement succeeds; clear it explicitly once it is dead. An output slot
may also be an input slot, since fields are initialized before the input is
replaced.

`allocate-hosted-pair` takes a mutable simple vector of two references.
`allocate-hosted-node` takes a mutable reference vector and an optional stable
vector of non-reference payload words. A non-empty payload must use separate
storage from the inputs and bank, and input lengths and storage must stay stable
during the call.

Moving collection repairs the input cells in place, including on OOM. Reload
live references from their roots after any collection; only published roots keep
values alive. The low-level `allocate-pair` and `allocate-node` format without
collecting; the hosted constructors add refill and root publication.

## Refill and failure

The fast path calls the formatters directly. On a capacity miss, the host
borrows the inputs, runs one complete collection, and retries with repaired
values and the current allocator. Cheney uses its source after exchange;
region-age uses Eden. Sticky tries one normal collection, then one full
collection if needed. Other families get one normal collection; full region-age
chooses a major when promotion capacity requires it. Reservations and
initialization use ordinary mutator authority and the public write barrier.

`mutator-allocator` is a pure query for the current route.
`allocation-refill-actions` returns exactly `(:normal)` or `(:normal :major)`.

Core `allocation-request-valid-p` is a pure, exact `T`/`NIL` geometry query,
also used by `reserve`. It checks request geometry only; free-capacity
exhaustion appears later as bounded OOM. Pool stride and bounded-buffer limits
count as geometry. A false result leaves the domain idle and unreserved; an
unknown receipt or provider exit quarantines it.

`NIL, NIL` means live-capacity OOM. The domain stays idle; the bank and inputs
keep their repairs; the output slot keeps its previous object with any root
repair applied. A provider error, unknown collection receipt, or non-local exit
quarantines the domain and retains its inputs and published inventory.

A store that writes then fails can change the output slot. Failure is final: the
domain quarantines, and a released Threst generation stays released. The caller
must keep serialized exclusion around all scheduler calls.

## Tests and workload

Run `(asdf:test-system :clamsara/threst-hosted-allocation)`. Tests cover moving
arguments, aliasing, semispace exchange, sticky fallback, major escalation,
bounded OOM, and injected failures.

For a sustained region-age workload, register this checkout and Threst, then
run:

```sh
sbcl --no-sysinit --no-userinit --script tools/generation-workload.lisp
```

It allocates 20,001 objects in each word format, keeping a 24-element sliding
list behind a long-lived mutable anchor. Allocation pressure drives every
collection; the runner requires minors and automatic majors and checks each list
value after allocation. Final explicit majors retain 25 objects, then reclaim
all after the roots are released. Heap bytes measure the managed address range.
For source execution, see the [Maclina client](maclina.md).
