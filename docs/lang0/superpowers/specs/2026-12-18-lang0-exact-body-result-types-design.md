# Lang0 exact body result types — working design
Status: Agreed source-level direction for discussion, not a type vocabulary or literal-typing rule.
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

Normal completion as `void`, including an empty body or final `discard`, requires a declared
`void` result and zero return registers. A value declaration cannot be satisfied by a `void`
completion, nor can a declared `void` function normally return a value. Paths that transfer
without normally completing do not supply a result on that edge. This does not add an early return
or change the selected deferred body's explicit-exit requirement.

## Boundaries
Matching source type identity need not require identical spelling if later alias rules establish
that two type names denote the same type; no such alias rules are fixed here. The accepted result
types, their individual footprint assignments, and literal typing—including whether context can
give a literal its type—remain open. This rule checks a function body's normal completions, not
the separate proof that every possible callee of an indirect call declares the same result type
and footprint, and not parameter restriction compatibility.
