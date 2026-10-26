# Isolated hosted GC profile

Measured the original DIV2, DESTRU and DERIV entry points using runtime commit
`c9d9c87`, Ryzen 5 3600 and SBCL 2.6.9.254.build/mop-bitvector.7-21a2311d7.
Default geometry: 32 KiB nursery, 512 KiB mature space. Eight warmed calls per
measurement pass; no compilation or mutator execution is included in GC times.
This is the hosted CLOS collector and Maclina root integration, not native
Mezzano or Snowgrave-closed execution.

## Run

Register Clamsara and its patched dependencies as described in [maclina.md](maclina.md), then:

```sh
sbcl --no-sysinit --no-userinit --script tools/maclina-gc-profile.lisp
CLAMSARA_GC_COUNTS=1 CLAMSARA_GC_PROFILE=0 sbcl --no-sysinit --no-userinit --script tools/maclina-gc-profile.lisp
CLAMSARA_GC_PROGRAM=div2 CLAMSARA_GC_NURSERY=131072 CLAMSARA_GC_PROFILE=0 sbcl --no-sysinit --no-userinit --script tools/maclina-gc-profile.lisp
```

`CLAMSARA_GC_REPETITIONS` defaults to 8; `CLAMSARA_GC_MATURE` defaults to 524288
bytes. The script is SBCL/Linux-specific and uses experimental profiler trace
accessors. It restores interposed functions on exit. The production engine,
client protocols and guest representations are unchanged.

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
47% of DESTRU's. This identifies scan amplification; it does not measure the
cost or benefit of a replacement barrier.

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
