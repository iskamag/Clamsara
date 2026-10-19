Clamsara is a composable garbage collection framework for Common Lisp.

This branch contains the engine rewrite: direct Cheney copying and nonmoving
mark/sweep plus region-age nursery minors into nonmoving mature storage,
authored as CLOS components. The current contracts and remaining
requirements are in [the paper source](paper-rewrite/clamsara-rewrite.tex).
Major generational collection, Mezzano execution and the other collector
families remain unfinished.

Register this checkout with ASDF, then load or test normally:

```lisp
(asdf:load-system :clamsara)
(asdf:test-system :clamsara)
```

The separate `clamsara/word-memory` system supplies two hosted object formats.
The engine does not depend on that example system.
