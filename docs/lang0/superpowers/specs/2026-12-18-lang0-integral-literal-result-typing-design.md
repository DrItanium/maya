# Lang0 numeric literals and direct results — working design
Status: Agreed source-level direction for discussion, not a complete numeric type vocabulary.
This design extends the
[exact body-result design](2026-12-18-lang0-exact-body-result-types-design.md) and
[lang0 contracts](2026-12-03-lang0-contracts.md).

## Numeric literal categories and ordinary defaults
A bare integral literal with a value of zero or greater has the ordinal category; one with a
negative value has the integer category. Classification depends on the literal's numeric value,
not on whether a minus sign appears in its spelling: if accepted as an integral literal, `-0`
has the value zero and is ordinal. This does not classify floating-point literals or the result
of an arithmetic expression by the sign of its computed value. The scanner distinguishes
floating-point literals from integral literals: a floating-point token has the floating-point
category, regardless of its sign, not an ordinal or integer category inferred from its value.

An ordinary bare floating-point literal defaults to a 64-bit floating-point source value.
This is a source type and width rule, not a claim that its spelling is an i960 floating-point
instruction immediate or an ordinal with the same bits. In ordinary non-final contexts, a
different floating-point width requires an explicit source choice where supported. Neither
a consuming operation nor a function boundary implicitly reinterprets an already typed value;
whether a direct-final float literal may instead be typed from the result declaration is open.

Outside the direct-final exception below, a bare integral literal used as an ordinary typed
value defaults to a word-width type in its category: a 32-bit ordinal for zero or a positive
value, or a 32-bit integer for a negative value. A literal that does not fit that default
cannot silently wrap or acquire a wider type from an ordinary consumer; a different concrete
type or width must be explicit where supported. This default describes the source value type,
not the 0–31 immediate field of a non-floating-point i960 instruction. Static EFA fields and
other positions with specified numeric ranges instead check the resolved constant value
against their own ranges, without requiring a word-width typed operand.

## Direct final result
If a function's final value-producing form is directly a bare integral literal, its explicit
result declaration may supply a concrete source type and width **within the literal's category**
instead of the ordinary word-width default, provided the value is representable. For example,
a final `7` can satisfy a declared ordinal result type with an appropriate width; a final `-7`
can satisfy a declared integer result type.
The declaration cannot turn `7` into an integer or `-7` into an ordinal, and cannot make an
out-of-range literal valid. A category or range mismatch is a source error in the function body,
not a request to change the declared result contract.

The contextual type is assigned to that literal at its source position; this is not an implicit
conversion of an already typed result at the function boundary. The result declaration does not
reach through `bind`, a store, or another value-producing form to type a nested literal. A final
`(bind ?x 7)` therefore yields the ordinary word-width ordinal, not a wider or narrower type
chosen by the function declaration. A final `bind` or store retains its existing result contract,
and the value it yields must independently have the function's declared source result type and
fixed footprint. Explicit source views and conversions remain available where their own rules
permit them.

## Boundaries
The names and other admissible widths of ordinal and integer types, source syntax for explicit
literal typing, and the treatment of unsupported wider values remain open. For floating-point
literals, the precise representation, rounding, exceptional values, alternate widths, and
whether a compatible direct-final function result declaration can supply a width instead of
the 64-bit default remain open. Encoded EFA fields still use their own numeric range and
constant rules; their names `offset` and `displacement` do not retag the literal, and an i960
instruction's immediate range does not limit all lang0 ordinal literals. No routine-header
grammar or new literal suffix is established here.
