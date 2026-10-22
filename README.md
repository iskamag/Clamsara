Clamsara is a composable garbage collection framework for Common Lisp.

This branch contains the engine rewrite: direct Cheney copying and nonmoving
mark/sweep, region-age nursery minors with full collection when promotion
capacity requires it, and sticky
generations that retain survivors in place, authored as CLOS components.
The current contracts and remaining
requirements are in [the paper source](paper-rewrite/clamsara-rewrite.tex).
Native refill, Mezzano execution and the other collector families remain unfinished.

Register this checkout with ASDF, then load or test normally:

```lisp
(asdf:load-system :clamsara)
(asdf:test-system :clamsara)
```

The separate `clamsara/word-memory` system supplies two hosted object formats.
The engine does not depend on that example system.

The optional `clamsara/threst-hosted` system runs collection under an actual
Threst hosted-model stop and repairs its mutable root cells. It requires one
exclusive event-driving caller across the whole invocation, including release
qualifiers, and 16-bit model root values; it does not supply
native safepoints or refill-driven allocation. Register Threst with ASDF, then
run `(asdf:test-system :clamsara/threst-hosted)`.

The optional `clamsara/threst-hosted-allocation` system adds serialized hosted
refill with repaired input vectors and explicit publication into caller root
cells. See [its contract and example](docs/hosted-allocation.md), then run
`(asdf:test-system :clamsara/threst-hosted-allocation)`.
