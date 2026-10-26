# Isolated hosted GC profile

The baseline below measured the original DIV2, DESTRU and DERIV entry points using runtime commit
`c9d9c87`, Ryzen 5 3600 and SBCL 2.6.9.254.build/mop-bitvector.7-21a2311d7.
Default geometry: 32 KiB nursery, 512 KiB mature space. Eight warmed calls per
measurement pass; no compilation or mutator execution is included in GC times.
This is the hosted CLOS collector and Maclina root integration, not native
Mezzano or Snowgrave-closed execution.

## Direct roots and line-barrier retest

The runtime uses `immix-line-barrier` and streams writable root locations.
The source-index experiment in `dec84ce` has been removed: there is no root
census, hash table, link array, control queue array, or bridge location array.
Guest payloads remain Clamsara-owned. Original programs, 32 KiB / 512 KiB heaps,
and eight warmed calls per separate measurement pass are unchanged.

| GC ms / TEST* | Original baseline | Indexed census (`dec84ce`) | Direct roots |
| --- | ---: | ---: | ---: |
| DIV2 | 167.84 | 117.35 | 92.40 |
| DESTRU | 131.37 | 39.84 | 36.50 |
| DERIV | 334.61 | 144.87 | 117.18 |

Direct roots reduce total GC time another 21% / 8% / 19% relative to the
indexed census. These are hosted collection pauses excluding compilation
and mutator execution. Small differences remain subject to timing variation.
Separate exclusive root-phase times fell from 51.46 / 6.97 / 63.74 ms to
32.34 / 4.03 / 37.65 ms. Remembered scanning remains 0.12 / 4.67 / 2.41 ms,
versus the original block-barrier baseline of 0.08 / 62.24 / 135.02 ms.

The untimed work pass checks that the cleanup did not omit roots or work:

| Workload | Mature stores | Remembered scans | Root visits | Collections |
| --- | ---: | ---: | ---: | ---: |
| DIV2 | 0 | 0 | 1,693,652 | 1,874 |
| DESTRU | 302,792 | 123,847 | 199,350 | 350 |
| DERIV | 9,376 | 43,264 | 1,899,209 | 2,539 |

All four counts match `dec84ce` exactly. The original block barrier made
1,276,128 / 2,740,848 remembered scans in DESTRU / DERIV. Line tracking keeps
its 512-byte dirty bit plane for the 512 KiB mature heap, with no per-store
scratch allocation. It covers current objects crossing into dirty lines and
clears evidence only after repair and nursery retirement.

Removing the census/index/bridge arrays removes approximately **8.03 MiB of
fixed buffers per execution** at the former 131,072-root capacity. This includes
the previously reported 3.03 MiB index and five older pointer arrays. The
remaining walker/bridge state has constant size. Shared/cyclic host control
objects have two traversal slots each, cleared on every exit. This metadata
scales with actual control objects; it does not hold guest payload copies.
The VM operand stack and other runtime registries still exist. A retained batch
of 1,000 executions with eight-word stacks charged about 0.3 KiB per execution
on this SBCL; that is a small-execution construction check, not total runtime
memory usage. Large and cyclic warmed root walks assert zero host allocation.

The root protocol permits repeated locations and requires synchronous use of
borrowed designators. Collector marking/forwarding handles already-repaired
values. Physical storage and root/control topology remain stable while stopped.
A callback may fail after partial repair, so collection retains protection and
refuses execution. The adapter clears temporary traversal state without
claiming rollback or permission to resume. See [the contract](maclina.md#direct-root-enumeration).

Minor mean / p95 pauses are now 0.384 / 0.478 ms (DIV2), 0.775 / 1.160 ms
(DESTRU), and 0.362 / 0.402 ms (DERIV). Major means were 4.182 / 4.904 / 3.889 ms,
with only five major samples per workload. Host allocation inside pauses stayed
near 0.36 / 0.36 / 0.46 MiB per call. The coarse timing pass recorded no host GC;
the detailed pass included 0.273 ms of host GC per DIV2 call. Detailed total
pauses were 94.21 / 36.55 / 118.89 ms per call.

Validation includes the collector suite, all eight original Gabriel comparisons,
managed ownership tests, partial-repair quarantine, repeated roots, cyclic
controls, foreign control custody, and traversal beyond the old fixed capacity.
The upstream cross suite passed 1,462 checks with five existing skips.

An independent bitmap-guided provider (`test/stream-roots.lisp`) models stopped
frame words and compiler trace maps. It excludes scalar words resembling
pointers and exercises moving collection with both direct and borrowed location
designators. It passed the 372-definition Snowgrave cohort, poisoned-original
execution, and fresh source replay. `tools/genimmix-closed-performance.lisp`
uses that provider with runtime generic/slot selectors poisoned: configured
major, evacuating major, and empty minor batches each asserted zero allocated
bytes. Their medians were 1.259 ms, 0.272 ms, and 2.259 us respectively, on the
script's separate fixture geometries. This establishes a closed, allocation-free
configured path for those cases; **it is not a native SICL or Mezzano binding**.

## Per-collection pauses and reclamation

Pause statistics from the direct-root timing run above, paired with a fresh,
separate untimed extent-accounting pass (same eight calls and heap geometry):

| Workload | Minor mean / p95 ms | Reclaimed KiB / minor | Promoted KiB / minor | Major mean ms | Reclaimed KiB / major |
| --- | ---: | ---: | ---: | ---: | ---: |
| DIV2 | 0.384 / 0.478 | 30.501 | 1.499 | 4.182 | 520.350 |
| DESTRU | 0.775 / 1.160 | 23.783 | 8.217 | 4.904 | 512.250 |
| DERIV | 0.362 / 0.402 | 30.840 | 1.160 | 3.889 | 526.450 |

There were 1,869 / 345 / 2,534 minors and five majors each. Major figures have
only five samples. Every measured collection started with 32 KiB allocated in
the nursery. Minor nursery survival was 4.69% / 25.68% / 3.62% by bytes. Minors
reclaim no mature objects; promotion consumes mature space until a major.

Major reclamation includes both generations in the 544 KiB combined heap:
29.85 / 21.33 / 31.51 KiB of nursery garbage plus 490.50 / 490.93 / 494.94 KiB
of mature garbage. Mature inventory after major collection averaged
22.56 / 23.80 / 16.64 KiB. DESTRU additionally evacuated 13.13 KiB of surviving
mature objects per major; moving those objects is not counted as reclamation.

The mature reclamation phase alone cost approximately 0.570 / 0.557 / 0.552 ms
per major in the detailed timing pass. These values include both mature sweeps,
obtained by dividing total phase time by five majors, not by ten sweep calls.
Tracing, placement proof, promotion, and root repair account for the rest of
the major pause. Minor nursery reset is separate from mature sweeping.

Accounting sums authoritative object extents before/after collection and
records actual nursery-promotion and mature-evacuation bytes at `copy-object`.
Nursery garbage = nursery-before minus promoted bytes; mature garbage =
mature-before plus promoted bytes minus mature-after. Extents include object
headers/alignment; this is memory recovered inside the arena, not RSS returned
to the OS. No inventory traversal is added to a timing pass.

The tool separately measures net reusable capacity as free mature lines plus
the active bump suffix, together with recovered nursery space. This agrees with
dead extents for these minors; DESTRU majors average 512.237 KiB rather than
512.250 KiB because retained-line slack is not usable capacity. Aggregate free
space does not guarantee that a particular contiguous allocation will fit.
`tools/check-gc-accounting.lisp` verifies known-size dead objects, promotions,
evacuation, and a fragmented case where 32 dead bytes recover only 16 usable
bytes. The accounting pass asserts inventory counts and minor invariants.

## Run

Register Clamsara and its patched dependencies as described in [maclina.md](maclina.md), then:

```sh
sbcl --no-sysinit --no-userinit --script tools/maclina-gc-profile.lisp
CLAMSARA_GC_COUNTS=1 CLAMSARA_GC_PROFILE=0 sbcl --no-sysinit --no-userinit --script tools/maclina-gc-profile.lisp
CLAMSARA_GC_RECLAMATION=1 sbcl --no-sysinit --no-userinit --script tools/maclina-gc-profile.lisp
sbcl --no-sysinit --no-userinit --script tools/check-gc-accounting.lisp
CLAMSARA_GC_PROGRAM=div2 CLAMSARA_GC_NURSERY=131072 CLAMSARA_GC_PROFILE=0 sbcl --no-sysinit --no-userinit --script tools/maclina-gc-profile.lisp
```

`CLAMSARA_GC_REPETITIONS` defaults to 8; `CLAMSARA_GC_MATURE` defaults to 524288
bytes. `CLAMSARA_GC_RECLAMATION=1` selects only the untimed accounting pass
and disables CPU profiling; `CLAMSARA_GC_LIBRARY=1` loads definitions without
running workloads. The script is SBCL/Linux-specific and uses experimental profiler trace
accessors. It restores interposed functions on exit. The diagnostic itself does not change production collection behavior.

## Pause timings

A monotonic nanosecond clock brackets the complete `collect-hosted` call.
Core time brackets the outer collection body, counting a minor-to-major fallback
once as a major. The difference includes hosted stop/release and collection
entry checks. Instrumentation uses preallocated records. Host SBCL GC time
inside these measured pauses was zero.

| Workload | Total GC ms / TEST* | Core ms / TEST* | Stop/protocol ms / TEST* | Minor mean / p95 ms | Major mean ms |
| --- | ---: | ---: | ---: | ---: | ---: |
| DIV2 | 167.84 | 167.06 | 0.78 | 0.706 / 1.052 | 4.709 |
| DESTRU | 131.37 | 131.11 | 0.26 | 2.960 / 4.555 | 5.920 |
| DERIV | 334.61 | 333.35 | 1.26 | 1.047 / 1.428 | 4.714 |

Across eight calls there were respectively 1,869 / 345 / 2,534 minors and five
majors each. Minor maxima were 1.36 / 5.59 / 2.20 ms. Five major samples per
program are too few to characterize major tail latency. Host allocation inside
GC was 0.360 / 0.356 / 0.454 MiB per TEST*, separate from the much larger
interpreter/adapter allocation outside GC.

## Where the core time goes

A separate pass times coarse phases. Nested phase time is subtracted, so the
rows below are exclusive and sum to the detailed pass's core time. Root work
includes census, duplicate detection, and root tracing/repair. Remembered work
includes scanning references in dirty mature objects; queued traversal is in
trace closure. Promotion includes inventory traversal, copying and forwarding.

| Exclusive phase, ms / TEST* | DIV2 | DESTRU | DERIV |
| --- | ---: | ---: | ---: |
| Roots | 98.51 | 12.55 | 126.67 |
| Remembered mature objects | 0.08 | 62.24 | 135.02 |
| Trace closure | 12.85 | 42.42 | 11.49 |
| Promotion placement proof | 21.00 | 4.99 | 29.07 |
| Nursery promotion | 24.53 | 8.91 | 32.86 |
| Reclamation | 0.35 | 0.33 | 0.32 |
| Reset, evacuation selection, other | 1.45 | 0.30 | 1.78 |
| Detailed core total | 158.77 | 131.75 | 337.19 |

Detailed whole-pause totals were 159.52 / 132.00 / 338.45 ms per call, versus
167.84 / 131.37 / 334.61 in the coarse pass. Treat small differences as run and
instrumentation variation, not as additional precision.

Continuous 1 ms CPU sampling was filtered afterward to traces containing the
named collection wrapper. This avoids pending-signal bias from repeatedly
starting sampling at short-pause entry. There were 1,288 / 1,049 / 2,692 GC-selected
samples. Their inclusive stacks corroborated the phase timings: root work
predominates in DIV2, remembered scans dominate DESTRU, and both dominate DERIV.
CLOS dispatch, metadata indexing and word decoding appear within those phases;
phase timings do not separate their costs from the algorithms. Some SBCL frames
were unresolved, so phase attribution primarily uses explicit timing boundaries.

## Causal checks

An untimed counting pass measured actual work over eight calls:

| Workload | Mature stores | Remembered object scans | Root-location visits |
| --- | ---: | ---: | ---: |
| DIV2 | 0 | 0 | 1,693,652 |
| DESTRU | 302,792 | 1,276,128 | 199,350 |
| DERIV | 9,376 | 2,740,848 | 1,899,209 |

The [block barrier](../engine/immix.lisp) dirties a whole 32 KiB block for a mature
store, then scans every current object in that block during marking and repair.
DERIV therefore performs about 292 remembered-object scans per mature store,
including repeated scans across collections/passes. Its portable MAPCAR also
mutates list cursors and result tails, so this workload does produce mature
stores. Remembered scanning accounts for about 40% of DERIV's core GC time and
47% of DESTRU's. This baseline identified scan amplification; the retest above measures the
replacement barrier.

For a controlled frequency experiment, only DIV2's nursery was increased from
32 to 128 KiB, leaving the program and 512 KiB mature space unchanged:

- Collections over eight calls fell from 1,874 to 468.
- Total GC time fell from 167.84 to 71.21 ms per call (58%).
- Root phase time fell from 98.51 to 24.38 ms per call.
- Placement proof stayed near 21.00 → 20.14 ms: it still traverses roughly the
  same total nursery inventory. Promotion was 24.53 → 20.87 ms.
- Mean minor pause increased from 0.706 to 1.207 ms; p95 rose from 1.052 to
  1.563 ms. The throughput improvement has a pause-length and memory tradeoff.

These measurements point to repeated root processing and coarse remembered
scans as the main costs in these workloads. Stop/release overhead and mature
reclamation are small here. They do not establish a general collector ranking
or behavior under larger live sets and different survival rates.
