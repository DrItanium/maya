# Lang0 integral literals and direct results — working design
Status: Agreed source-level direction for discussion, not a complete numeric type vocabulary.
This design extends the
[exact body-result design](2026-12-18-lang0-exact-body-result-types-design.md) and
[lang0 contracts](2026-12-03-lang0-contracts.md).

## Bare integral literal categories
A bare integral literal with a value of zero or greater has the ordinal category; one with a
negative value has the integer category. Classification depends on the literal's numeric value,
not on whether a minus sign appears in its spelling: if accepted as an integral literal, `-0`
has the value zero and is ordinal. This does not classify floating-point literals or the result
of an arithmetic expression by the sign of its computed value. It does not decide an integral
literal's fixed bit width or make every ordinal literal fit an i960 instruction's immediate field.

## Direct final result
If a function's final value-producing form is directly a bare integral literal, its explicit
result declaration may supply a concrete source type and width **within the literal's category**,
provided the value is representable. For example, a final `7` can satisfy a declared ordinal
result type with an appropriate width; a final `-7` can satisfy a declared integer result type.
The declaration cannot turn `7` into an integer or `-7` into an ordinal, and cannot make an
out-of-range literal valid. A category or range mismatch is a source error in the function body,
not a request to change the declared result contract.

The contextual type is assigned to that literal at its source position; this is not an implicit
conversion of an already typed result at the function boundary. The result declaration does not
reach through `bind`, a store, or another value-producing form to type a nested literal. A final
`bind` or store retains its existing result contract, and the value it yields must independently
have the function's declared source result type and fixed footprint. Explicit source views and
conversions remain available where their own rules permit them.

## Boundaries
The names and widths of admissible ordinal and integer types, default literal widths in other
contexts, overflow behavior beyond rejecting an unrepresentable direct final literal, and
typing of floating-point and other literals remain open. Encoded EFA fields still use their own
numeric range and constant rules; their names `offset` and `displacement` do not retag the
literal, and an i960 instruction's immediate range does not limit all lang0 ordinal literals.
No routine-header grammar or new literal suffix is established here.
