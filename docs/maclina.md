# Hosted Maclina client

`clamsara/maclina` executes Lisp source using Maclina's compiler and cross VM.
Guest cons payload is allocated in the rewrite's managed heap. The optional
client uses public object-model, allocator, barrier, root and protection
protocols; the collector engine has no Maclina dependency. It runs under a
serialized Threst hosted-model stop, not native Mezzano supervision.

The client needs the public execution/root interface in
[`tools/patches/maclina-execution-roots.patch`](../tools/patches/maclina-execution-roots.patch).
Apply it to a separate Maclina checkout based on `9694a60` (which already has
the client rest-construction hook), and register that checkout before other
Maclina sources. The installed dependency is not patched by loading Clamsara.
The patch includes independent tests as `maclina/execution-roots/test`; it also
repairs CATCH's operand/value join and restores cross-VM frames on nonlocal exit.

With the selected Maclina, Clostrum, Trucler and Threst dependencies registered:

```lisp
(asdf:load-system :clamsara/maclina)
(defparameter *runtime*
  (clamsara.maclina:make-runtime :collector :generation
                               :nursery-pairs 128 :mature-pairs 1024))
(clamsara.maclina:evaluate *runtime*
  '(labels ((build (n)
              (if (= n 0) nil (cons n (build (1- n))))))
     (car (build 20))))
(asdf:test-system :clamsara/maclina)
```

`:genimmix` selects the other tested family. `load-program` reads and evaluates
source forms from a pathname. Heap sizes count guest pairs; they exclude host
VM/compiler state, metadata, and the client's cold canonical reference handles.
Those handles distinguish guest pointers from ordinary Lisp numbers without
changing Maclina's arithmetic. Collection creates no replacement handle objects.

The acceptance suite evaluates
[`test/programs/tree-turnover.lisp`](../test/programs/tree-turnover.lisp) unchanged
under native Lisp and Maclina. It recursively allocates 25,591 conses, retains a
long-lived tree through a closure, replaces a cached tree through an old pair,
and verifies contents and alias identity on every iteration. Both collectors
must perform minors and pressure-selected majors, return the native checksum
25,400, and reclaim all guest objects after result release and final collection.
Additional cases cover stack roots, mutable closure cells, managed rest lists,
global and dynamic variables, cleanup-preserved values and moved catch tags.

This is a cons/scalar workload client, not a complete Common Lisp implementation.
Its environment supplies the core control forms, LAMBDA, DEFUN, DEFVAR,
DEFPARAMETER, basic arithmetic/comparison, VALUES, FUNCALL, and cons access and
mutation. Other library operators are unbound. Guest arrays/structures and
compound quoted literals are not implemented. Pair fields accept this arena's
references, symbols, numbers and characters; host containers and functions are
rejected there. Maclina closures are supported as VM control values, with their
captures enumerated by Maclina. Arbitrary native closures capturing guest
references are not admitted. Reader/compiler syntax and diagnostic strings
remain host objects.

`evaluate` retains its returned values until the next evaluation or
`release-results`. After any possible collection, a host caller must not reuse
an old scalar reference copy. Use source variables while executing guest code;
do not import raw references between runtimes. Each runtime has its own VM,
environment and root storage. All execution, collection and result operations
require one exclusive caller. Root enumeration uses the public Maclina interface
and opaque borrowed locations; the adapter does not inspect VM or Clostrum
private fields. Fixed root/global capacities fail explicitly on exhaustion.
