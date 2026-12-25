# Lang0 exact body result types — working design
Status: Agreed source-level direction for discussion, not a type vocabulary or full literal-typing
rule.
This design extends the
[explicit function result design](2026-12-18-lang0-explicit-function-results-design.md) and
[fixed result-footprint design](2026-12-18-lang0-fixed-result-footprint-design.md).

## Normal completion matches the declaration
On every reachable normally completing path through a function, a value result must have the
function's declared source result type itself and its type-derived return-register footprint. A
different source type does not satisfy this check merely because it has the same bit width or
return-register count, or because its value might be assignable under another operation's rules.
No view, conversion, promotion, or reinterpretation is inserted at the function boundary.

An explicit view or conversion in the source may instead make the final value have the declared
type, subject to that operation's own legality and effects. For example, a final store supplies
the type of its input value; declaring a different source type does not silently retag it.
`bind` similarly yields its assigned value. Every value-producing normal completion is checked,
even if no caller consumes the result. A mismatch is a source error in the function body rather
than a request to infer or revise the declaration.

An `if` expression may produce different source result types on its reachable paths. A value use
of that `if` must accept every reachable result type; this does not require a single common type
for the `if` itself. If the `if` is a function's final value, each normally completing path must
still match the declared source result type and return-register footprint independently.

Normal completion as `void`, including an empty body or final `discard`, requires a declared
`void` result and zero return registers. A value declaration cannot be satisfied by a `void`
completion, nor can a declared `void` function normally return a value. Paths that transfer
without normally completing do not supply a result on that edge. This does not add an early return
or change the selected deferred body's explicit-exit requirement.

## Worked declaration and final-form checks
Each row gives a result declaration and one reachable final form, not a complete `routine`.
Type designators in angle brackets are descriptive placeholders, not settled source spellings.
Assume other header and operand requirements are satisfied. In the store rows, `?word` already
holds a 32-bit ordinal and `<EFA>` denotes a legal address operand; `st` is working instruction
notation. A body error below means a normal completion mismatches a valid declaration.

| Result declaration | Final form | Check |
| --- | --- | --- |
| `(result <64-bit-ordinal-type>)` | `7` | Accept: the count is inferred as two; the directly final bare ordinal can take the declared width and return in `g0`–`g1`. |
| `(result <64-bit-ordinal-type> 2)` | `7` | Accept: the directly final bare ordinal can take the declared width; return in `g0`–`g1`. |
| `(result <64-bit-ordinal-type> 2)` | `(bind ?x 7)` | Body error: `bind` yields a default 32-bit ordinal; the declaration does not type its nested literal. |
| `(result <32-bit-integer-type> 1)` | `7` | Body error: the directly final nonnegative bare literal remains ordinal, not integer. |
| `(result <32-bit-integer-type> 1)` | `(integral-literal <32-bit-integer-type> 7)` | Accept: explicit source typing yields the declared integer type in `g0`. |
| `(result <binary32-type> 1)` | `1.5` | Body error: even directly final, the bare floating literal is binary64. |
| `(result <binary32-type> 1)` | `(float-format binary32 1.5)` | Accept: explicit source-format selection yields binary32 in `g0`. |
| `(result <Boolean-type> 1)` | `FALSE` | Accept: Boolean result in `g0`; its 0 bits do not make it ordinal. |
| `(result <32-bit-ordinal-type> 1)` | `FALSE` | Body error: Boolean and ordinal share a register, not a source type. |
| `(result VOID)` | `(progn)` | Accept: `VOID` is `void`; the inferred count is zero. |
| `(result void 0)` | `(progn)` | Accept: an explicit zero count has the same meaning. |
| `(result VOID 1)` | `(progn)` | Declaration error: either spelling of `void` requires zero registers. |
| `(result void 0)` | `7` | Body error: the final form produces a value, not `void`. |
| `(result <32-bit-ordinal-type> 1)` | `(st ?word <EFA>)` | Accept: the store returns its 32-bit ordinal input, not a readback. |
| `(result void 0)` | `(discard (st ?word <EFA>))` | Accept: the store still executes, but the final `discard` completes as `void`. |
| `(result <32-bit-ordinal-type> 1)` | `(discard (st ?word <EFA>))` | Body error: the final form completes as `void`, not as the store's value. |
| `(result <64-bit-ordinal-type> 1)` | `7` | Declaration error: 64-bit ordinal requires two registers, regardless of the final form. |
| `(result <128-bit-ordinal-type> 4)` | `(wide-value (word 0 1) (word 1 2) (word 2 3) (word 3 4))` | Accept: four word fields construct a 128-bit ordinal returned in `g0`–`g3`. |

A final `if` can itself have mixed reachable results without being invalid at the `if`. If one
normal path produces a 32-bit ordinal `7` and another produces Boolean `FALSE` (including the
`if`-specific fallback), neither a declared 32-bit ordinal nor a declared Boolean result accepts
both paths. The shared one-register footprint does not repair the mismatched path; a transfer
path that does not normally complete instead supplies no result on that edge.

## Boundaries
Type aliases are transparent to canonical source-type identity: different spellings may match
when they resolve to the same type. Alias declaration and resolution mechanics remain open.

The fixed return footprints for address, Boolean, eligible first-class function values, and
admitted numeric types, including 64-, 96-, and 128-bit ordinals, are specified in the
[fixed result-footprint design](2026-12-18-lang0-fixed-result-footprint-design.md).
An eligible first-class function value may be returned in `g0` as an opaque one-register value;
a nested function needing parent-local captures is not eligible for this yet. Other accepted
result types, their footprint assignments, and other literal typing remain open.

A directly final bare integral literal may take a compatible type and width from the result
declaration instead of its ordinary word-width default, without changing its ordinal or integer
category. A final `bind` or store does not pass that context into its operand; see the
[integral literal design](2026-12-18-lang0-integral-literal-result-typing-design.md).
A directly final bare floating-point literal keeps its ordinary 64-bit type instead of
taking a different width, including Intel 80-bit extended real, from the result declaration.
Exact type matching still applies; an explicitly typed or converted source expression may
yield another declared type where supported.

An explicitly obtained mutable-global address may satisfy a function's address-typed result
declaration with its one-register footprint. The same register count as an ordinal does not
make either source type acceptable for the other; bitwise views between them are unsupported
for now.

This rule checks a function body's normal completions, not the separate proof that every
possible callee of an indirect call declares the same result type and footprint, and not
parameter restriction compatibility.
