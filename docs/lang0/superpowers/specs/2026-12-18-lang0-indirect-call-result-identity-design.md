# Lang0 indirect-call result identity — working design
Status: Agreed source-level direction for discussion, not a type vocabulary or declaration grammar.
This design extends the
[lang0 contracts](2026-12-03-lang0-contracts.md) and
[explicit function result design](2026-12-18-lang0-explicit-function-results-design.md).

## One result contract at an indirect call
At each indirect call site, every possible function retained when the target is evaluated must
declare the same source result type, or every one must declare `void`/`VOID`. Those spellings
are equivalent. Their result types must imply the same fixed return-register footprint,
whether or not the declarations write the count. A value result occupies the same prefix of
`g0`–`g3` for every possible callee; `void` requires zero return registers. The caller uses
that one declared source type (or `void`) and footprint without a runtime choice of
result interpretation.

The footprint of an admissible source result type is fixed, not independently chosen by each
function; see the
[fixed result-footprint design](2026-12-18-lang0-fixed-result-footprint-design.md). The derived
footprint still forms part of every function's checked result contract and the call-site contract,
even when its count is not written in the declaration.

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

## Worked call-site result checks
Each row checks one call site, not a complete function definition. Assume the possible callees
are distinct eligible first-class functions with zero parameters and the same default argument
transport. Their declarations and bodies are otherwise valid, except for the explicit declaration
error row. `?target` is an unannotated local holding the retained callee when the target is
evaluated; its earlier bindings need not have the same function signature. Angle-bracketed type
names are descriptive placeholders, not established type-designator syntax. "Accept" concerns
the result contract only; independent diagnostics and other call requirements still apply.

| Possible retained callee result declarations | Use at this site | Result-contract check |
| --- | --- | --- |
| One callee declares `(result <32-bit-ordinal-type>)`; the other `(result <32-bit-ordinal-type> 1)` | `(call ?target)` | Accept: either returns the same source type in `g0`; omitting the count changes nothing. |
| One declares `(result <64-bit-ordinal-type> 2)`; the other declares `(result <alias-of-64-bit-ordinal> 2)` | `(call ?target)` | Accept if the alias resolves to that same canonical type; both use `g0`–`g1`. |
| One callee declares `(result void)`; the other `(result VOID 0)` | Standalone `(call ?target)` | Accept: the spellings and footprints are equivalent; neither returns a value. |
| One declares `(result <32-bit-ordinal-type> 1)`; the other `(result <32-bit-integer-type> 1)` | Ignored `(call ?target)` | Call-site error: the shared `g0` footprint does not equate ordinal and integer. |
| One declares `(result <Boolean-type> 1)`; the other `(result <32-bit-ordinal-type> 1)` | `(discard (call ?target))` | Call-site error: discarding the value cannot supply a common result type. |
| One declares `(result <64-bit-ordinal-type> 2)`; the other `(result <binary64-type> 2)` | `(call ?target)` | Call-site error: equal widths and `g0`–`g1` do not permit result reinterpretation. |
| One declares `(result void 0)`; the other `(result <32-bit-ordinal-type> 1)` | Ignored `(call ?target)` | Call-site error: a `void` callee cannot alternate with a value-returning callee. |
| An earlier binding of `?target` held a function returning Boolean; only a function declaring `(result <32-bit-ordinal-type> 1)` can reach this site | `(call ?target)` | Accept: the earlier unreachable-at-this-site callee does not enter this site's result proof. |
| One possible callee declares `(result <64-bit-ordinal-type> 1)` | `(call ?target)` | Declaration error before the call-site check: that type requires two registers. |

In the first seven rows, both listed callees can reach the site when its target is evaluated.
The eighth row instead contrasts an earlier binding with the callee that can actually reach this
site; it does not claim that incompatible function signatures are forbidden in an unannotated
local. A view or conversion applied after a call cannot repair any of the call-site errors above.
The final row distinguishes a callee's invalid result declaration from an otherwise valid
declaration that fails a multi-callee call-site identity check.

## Boundaries
The type vocabulary and mechanics for declaring aliases and resolving type names to canonical
source-type identities remain open. An alias denotes its resolved canonical type; different
spellings may denote the same type, but matching register footprints alone do not.
Cross-unit function declarations compare these identities, not textual names. Function types
are structurally equivalent when their resolved fixed parameter types, optional final
wildcard element type, transport, result type (or `void`), and fixed return footprint
match; function identity remains distinct.
The result declaration is `(result <source-type-or-void> [<register-count>])`; other type
designators and remaining declaration details are open. Other compatibility and proof
mechanics, and cross-unit linkage, remain open.
No widening of the indirect-call result rule to distinct but compatible source types is
established here.
