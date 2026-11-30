# Gabriel reference programs

Original Gabriel workloads (`reference/*.cl`), run by
`(asdf:test-system :clamsara/maclina/gabriel)` and by the profiling tools in
`tools/`. There is no separate benchmark driver: each tool builds its own
runtime and reports its own measurements.
