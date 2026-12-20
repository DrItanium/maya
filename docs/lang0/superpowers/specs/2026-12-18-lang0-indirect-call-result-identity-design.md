# Lang0 indirect-call result identity — working design
Status: Agreed source-level direction for discussion, not a type vocabulary or declaration grammar.
This design extends the
[lang0 contracts](2026-12-03-lang0-contracts.md) and
[explicit function result design](2026-12-18-lang0-explicit-function-results-design.md).

## One result contract at an indirect call
At each indirect call site, every possible function retained when the target is evaluated must
declare the same source result type, or every one must declare `void`. They must also declare the
same fixed return-register footprint. A value result occupies the same prefix of `g0`–`g3` for
every possible callee; `void` requires zero return registers. The caller uses that one declared
source type (or `void`) and footprint without a runtime choice of result interpretation.

The footprint of an admissible source result type is fixed, not independently chosen by each
function; see the
[fixed result-footprint design](2026-12-18-lang0-fixed-result-footprint-design.md). The explicit
footprint still forms part of every function's checked declaration and the call-site contract.

Different declared result types do not form a usable call-site result contract merely because
their register counts or bit widths match. The call does not infer a common supertype, reinterpret
bits, convert a result, or install a callee-specific adapter. Ignoring the call's value does not
waive this requirement: a site with different possible result types, or both value-returning and
`void` callees, is a source error even when its result is unused or the call occurs within
`discard`. An explicit view or conversion after the call cannot repair a call site that lacks
one result type in the first place.

This check concerns possible retained callees on paths reaching the particular call site, not
every function ever bound to the target local. Binding a local to functions with different
signatures is not itself an error; another call site may prove a smaller set of possible callees.
Different declared **parameter restrictions** may be valid when every reachable invocation
passes each argument to a retained callee that accepts it. The proof may use correlations between
the retained callee and argument values; it need not accept impossible combinations. One argument
representation, transport contract, and result contract must still work at the call site, with no
callee-specific adapter or runtime result interpretation.

## Boundaries
The type vocabulary and mechanics for declaring aliases and resolving type names to canonical
source-type identities remain open. An alias denotes its resolved canonical type; different
spellings may denote the same type, but matching register footprints alone do not.
Cross-unit function declarations compare these identities, not textual names. Function types
are structurally equivalent when their resolved parameter types, transport, result type
(or `void`), and fixed return footprint match; function identity remains distinct.
The result declaration is `(result <source-type-or-void> <register-count>)`; other type
designators and remaining declaration details are open. Other compatibility and proof
mechanics, and cross-unit linkage, remain open.
No widening of the indirect-call result rule to distinct but compatible source types is
established here.
