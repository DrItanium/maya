# Lang0 fixed result footprints — working design
Status: Agreed source-level direction for discussion, not a complete type mapping or
declaration grammar.
This design extends the
[explicit function result design](2026-12-18-lang0-explicit-function-results-design.md) and
[lang0 contracts](2026-12-03-lang0-contracts.md).

## Type determines return-register count
Every source type admitted as a function result determines exactly one return-register footprint
in the range of one through four registers. `void` and `VOID` use zero and denote the same type.
All functions declaring the same source result type have the same fixed return-register count;
they cannot select different counts as alternative representations of that type. Distinct source
types may still have the same count without becoming interchangeable.

The distinct address source type produced by explicit address-of-global has a fixed
one-register, 32-bit return footprint, using `g0`. This does not make it an ordinal even
when an ordinal also fits one register; the type remains part of the function's declaration.

A declared Boolean result also has a fixed one-register, 32-bit return footprint in `g0`.
This makes Boolean admissible as a declared function result without equating it with an
ordinal. Boolean `FALSE` has the 32-bit encoding `0x00000000`, and `TRUE` has
`0x00000001`; normal completions must still yield a Boolean value, not merely a
different one-register source type or a numeric 0/1 result.

An eligible first-class function value is opaque and occupies one 32-bit register.
Its source type carries the function's signature; its own value footprint is not
the return footprint declared by that signature. If an eligible function value is
returned, its value occupies `g0`. This does not expose a raw code address or
specify its machine encoding, cross-unit linkage, or lifetime beyond the current
eligibility rules. A nested function needing parent-local bindings is not eligible
as a first-class value until a capture and lifetime contract exists; direct calls
to it still use the implicit activation link.

The following numeric source types are admitted as declared function results with
fixed return-register footprints:

- A 32-bit integer uses one register, `g0`.
- A 32-bit ordinal uses one register, `g0`.
- A 64-bit ordinal uses two registers, `g0`–`g1`.
- A 96-bit ordinal uses three registers, `g0`–`g2`.
- A 128-bit ordinal uses four registers, `g0`–`g3`.
- IEEE 754 binary32 uses one register, `g0`.
- IEEE 754 binary64 uses two registers, `g0`–`g1`.
- Intel 80-bit extended real uses three registers, `g0`–`g2`.

Sharing a register footprint does not equate different source types or allow implicit
conversion among them. An ordinal produced by two-, three-, or four-field `wide-value`
construction has respectively 64, 96, or 128 bits and may satisfy a matching declared
ordinal result type and footprint. This does not assign an ordinal type to unrelated wide loads
or instruction results. When an extended-real function's final result resides in an i960
floating-point register, lowering uses `movre` to transfer its bits into the three return
registers. The upper 16 bits of `g2` are guaranteed zero. Remaining bit-to-register mapping
and other lowering details are not fixed by this return-footprint rule.

Every function must still explicitly declare its source result type (or `void`/`VOID`). The
compiler infers the fixed return-register footprint from that type, not from the function body;
the count need not be written. If supplied, it is checked against the type's fixed mapping,
not freely chosen by the function. A mismatch is a source error at the function declaration,
including an external declaration, even if no caller uses the result. Every reachable normal
completion still has to match the declared type and its derived footprint; neither a compatible
register count nor an ignored result excuses a type mismatch.

The existing `g0`–`g3` prefix rule governs each footprint. This decision does not introduce a
second return layout for a type or implicit conversion between types. At an indirect call, the
separate rule requiring the same source result type and footprint across possible retained
callees remains in force; it does not infer a common type from equal counts.

## Boundaries
Apart from the address, Boolean, eligible first-class function values, and numeric types
assigned above, other accepted source result types and their individual type-to-footprint
assignments remain open. Function values have an opaque one-register footprint; their
physical encoding and further lifetime rules remain open. Type aliases are transparent
to canonical source-type identity, while their declaration and resolution mechanics
remain open. Extended-real representation details beyond the `movre` transfer and
zeroed upper half of `g2` remain open. The declaration uses
`(result <source-type-or-void> [<register-count>])`, with the count optional for every type.
A result type without a single defined footprint cannot be admitted to this return contract
until its representation is specified.

Ordinary unannotated locals may still hold values of different kinds or widths
at different points; this does not permit a variable-width declared function result. Every
reachable normal completion must yield its function's declared source result type (or `void`)
and footprint; see the
[exact body-result design](2026-12-18-lang0-exact-body-result-types-design.md). A directly final
bare integral literal may take a compatible concrete type and width from the result declaration
instead of its ordinary word-width default, within its sign-determined category; see the
[integral literal design](2026-12-18-lang0-integral-literal-result-typing-design.md).
Cross-unit function declarations compare resolved canonical source-type identities rather
than textual type spellings or equal footprints. Signature-bearing function types are
structurally equivalent when their resolved parameter types, argument transport, source
result type (or `void`), and fixed return footprint match. Identity-resolution and
linkage mechanics, and other literal typing, remain open.
