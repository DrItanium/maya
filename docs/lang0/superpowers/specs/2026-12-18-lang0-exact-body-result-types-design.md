# Lang0 exact body result types — working design
Status: Agreed source-level direction for discussion, not a type vocabulary or full literal-typing
rule.
This design extends the
[explicit function result design](2026-12-18-lang0-explicit-function-results-design.md) and
[fixed result-footprint design](2026-12-18-lang0-fixed-result-footprint-design.md).

## Normal completion matches the declaration
On every reachable normally completing path through a function, a value result must have the
function's declared source result type itself and its declared return-register footprint. A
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
