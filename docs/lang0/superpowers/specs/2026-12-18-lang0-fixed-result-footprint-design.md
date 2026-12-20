# Lang0 fixed result footprints — working design
Status: Agreed source-level direction for discussion, not a mapping table or declaration grammar.
This design extends the
[explicit function result design](2026-12-18-lang0-explicit-function-results-design.md) and
[lang0 contracts](2026-12-03-lang0-contracts.md).

## Type determines return-register count
Every source type admitted as a function result determines exactly one return-register footprint
in the range of one through four registers. `void` uses zero. All functions declaring the same
source result type have the same required return-register count; they cannot select different
counts as alternative representations of that type. Distinct source types may still have the
same count without becoming interchangeable.

The distinct address source type produced by explicit address-of-global has a fixed
one-register, 32-bit return footprint, using `g0`. This does not make it an ordinal even
when an ordinal also fits one register; the type remains part of the function's declaration.

A declared Boolean result also has a fixed one-register, 32-bit return footprint in `g0`.
This makes Boolean admissible as a declared function result without equating it with an
ordinal or prescribing the bit encoding of `TRUE` and `FALSE`. Normal completions must
still yield a Boolean value, not merely a different one-register source type.

Every function must still explicitly declare both its source result type (or `void`) and its
fixed return-register footprint. The count is checked against the type's fixed mapping, not
inferred from the function body and not freely chosen by the function. A mismatch is a source
error at the function declaration, including an external declaration, even if no caller uses
the result. Every reachable normal completion still has to match both declared properties;
neither a compatible register count nor an ignored result excuses a type mismatch.

The existing `g0`–`g3` prefix rule governs each footprint. This decision does not introduce a
second return layout for a type or implicit conversion between types. At an indirect call, the
separate rule requiring the same source result type and footprint across possible retained
callees remains in force; it does not infer a common type from equal counts.

## Boundaries
Apart from the address and Boolean types' one-register assignments, the other accepted source
result types, their individual type-to-footprint assignments, how type names establish identity,
and the spelling of the explicit declaration remain open. A result type without a single
defined footprint cannot be admitted to this return contract until its representation
is specified. Ordinary unannotated locals may still hold values of different kinds or widths
at different points; this does not permit a variable-width declared function result. Every
reachable normal completion must yield its function's declared source result type (or `void`)
and footprint; see the
[exact body-result design](2026-12-18-lang0-exact-body-result-types-design.md). A directly final
bare integral literal may take a compatible concrete type and width from the result declaration
instead of its ordinary word-width default, within its sign-determined category; see the
[integral literal design](2026-12-18-lang0-integral-literal-result-typing-design.md).
Type-name identity, other literal typing, and cross-unit declaration matching remain open.
