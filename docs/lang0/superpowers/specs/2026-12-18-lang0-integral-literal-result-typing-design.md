# Lang0 numeric literals and direct results — working design
Status: Agreed source-level direction for discussion, not a complete numeric type vocabulary.
This design extends the
[exact body-result design](2026-12-18-lang0-exact-body-result-types-design.md) and
[lang0 contracts](2026-12-03-lang0-contracts.md).

## Numeric literal categories and ordinary defaults
A bare integral literal with a value of zero or greater has the ordinal category; one with a
negative value has the integer category. Classification depends on the literal's numeric value,
not on whether a minus sign appears in its spelling: integral `-0` is accepted, has the value
zero, and is ordinal. It defaults to a 32-bit ordinal, without a distinct signed-zero
integral value. This does not classify floating-point literals or the result
of an arithmetic expression by the sign of its computed value. The scanner distinguishes
floating-point literals from integral literals: a floating-point token has the floating-point
category, regardless of its sign, not an ordinal or integer category inferred from its value.
An explicitly typed integral literal uses
`(integral-literal <source-type> <bare-integral-literal>)`, with the type before
the bare literal, rather than a suffix, general ascription, or implicit conversion.
Initial supported types have defined result footprints: 32-, 64-, 96-, and 128-bit
ordinals and a 32-bit integer. Narrower types, wider signed integers, and concrete
type-designator spellings remain open. This does not change the defaults or the
direct-final bare-literal exception below. The explicit wrapper may give a
representable nonnegative literal the 32-bit integer type:
`(integral-literal <32-bit-integer-type> 7)` is valid with a placeholder type
designator. The bare `7` remains ordinal by default, and the category-preserving
direct-final rule does not silently give a bare `7` an integer type.

An ordinary bare floating-point literal defaults to a 64-bit IEEE 754 binary64 source value.
A 32-bit floating-point value uses the IEEE 754 binary32 format when explicitly selected.
An explicitly selected `extended real` value uses the Intel 80-bit extended floating-point
format. These formats fix the representation of typed floating-point values, not a claim
that every literal can be encoded as an i960 floating-point instruction immediate or is
an ordinal with the same bits. A different floating-point width requires an explicit
source choice where supported. Neither a consuming operation nor a function boundary
implicitly reinterprets or changes the width of an already typed value.

For finite decimal text, the Layer 0 `float-format` form chooses binary32, binary64,
or Intel 80-bit extended real before source rounding. Its extended-real selector
is `extended-real`, as in `(float-format extended-real 1.5)`. The same form selects
the format of a designated infinity or quiet-NaN symbol, constructing that source
value directly in the chosen format. Explicit binary64 selection gives the same value
and source type as the bare binary64 default for either kind of source, without converting
an already typed value. The format selector comes first, followed by the decimal
literal or designated special-value symbol; no reversed ordering is accepted.
Higher-layer wrappers `binary32`, `binary64`, and `extended-real` expand before
rounding. `(binary32 1.5)` expands to `(float-format binary32 1.5)`, and
`(extended-real 1.5)` expands to `(float-format extended-real 1.5)`.
The `binary64` wrapper selects the bare default format explicitly, not by
conversion; its Layer 0 selector is `binary64`, as in
`(float-format binary64 1.5)`. The wrappers' exact higher-layer placements remain
open. No literal suffix or general type-ascription form is established here.

The mathematical value denoted by decimal floating-point literal text is rounded directly
to the nearest representable value in its selected format: binary64 by default, or
binary32 or Intel 80-bit extended real when explicitly selected. If it lies exactly
halfway between two representable values, choose the one with an even significand
(round-to-nearest, ties-to-even). This source-level literal rule does not depend on the
runtime floating-point rounding mode. A literal must not first be rounded to binary64
and then to its explicitly selected format if that would change the result. Parsing
must retain enough information from the decimal source to apply the rule in the selected
format; an already-rounded binary64 token value alone is not necessarily sufficient.

An explicit runtime conversion between floating-point formats instead rounds using
the active i960 AC rounding mode at the time of conversion. This does not change
source decimal text's round-to-nearest, ties-to-even rule or settle conversion syntax,
or make all directed format pairs legal: each supported source/target pair requires its
own conversion contract. Finite runtime binary32-to-binary64 conversion yields the
exact numerical value, including subnormals, without newly setting floating-status
flags. This is a source guarantee. Compiled and interpreted lang0 ensure i960 floating
normalizing mode and all five floating-exception masks are enabled for this conversion,
even if they were clear at program entry; machine lowering and other cases remain open.
This does not authorize other pairs or settle the target-type spelling. At program
entry, lang0 inherits the active AC rounding mode rather than resetting it;
enabling floating normalizing mode and all five floating-exception masks preserves
that rounding mode. Whether lang0 source can change the rounding mode later is
deferred. For a supported floating-format conversion of positive or negative zero,
the destination is zero with the same sign. For a supported conversion of positive
or negative infinity, the destination is infinity with the same sign in the target
format.
Binary32-to-binary64 conversion of a quiet NaN preserves the binary32 fraction bits
at corresponding significance and appends 29 zero low-order fraction bits to form
the binary64 fraction. This retains the quiet bit and payload rather than substituting
the designated source NaN. Its sign bit is preserved. A binary32 signaling NaN
is quieted by the conversion, sets the floating invalid-operation flag under
the established mask rather than faulting, and preserves its sign. Its fraction
bits remain at corresponding significance; the binary64 quiet bit is set and
29 zero low-order fraction bits are appended. This retains its payload instead
of substituting a designated source NaN. Unlike these conversions, the sign
of an arithmetic NaN result remains unspecified. Other exceptional effects and
other directed pairs' payload contracts remain open. For finite runtime values
that exceed the destination's range or round from nonzero to zero, specific
results and flag circumstances remain deferred to per-pair or instruction
contracts; maskable floating exceptions do not enter a handler.
The source errors for finite decimal text do not establish runtime
conversion outcomes. Other exceptional-value conversion behavior remains open.

If rounding a finite decimal literal directly to its selected format would overflow to
infinity, the literal is a source error. It is not silently widened, nor accepted as an
infinity. Thus a bare literal that overflows binary64 does not become `extended real`;
the source must select the 80-bit format for that literal before decimal conversion.
An explicitly selected 80-bit literal that overflows its own format is also an error.
Converting an already invalid binary64 literal afterward cannot make it valid.

The correctly rounded result may be subnormal: a nonzero decimal literal that rounds
to a nonzero subnormal in its selected format is valid and produces no warning,
including when the decimal text rounds inexactly to that subnormal. If its mathematical
value is nonzero but direct rounding in that format would produce zero, the literal
is instead a source error, not an accepted zero. This applies to default binary64 as
well as explicitly selected binary32 or 80-bit extended real; a different format must
be selected for the literal before rounding rather than converting the invalid result
afterward. A decimal literal whose mathematical value is exactly zero is not rejected
by this rule.

For decimal floating-point literals, `0.0` denotes positive zero and `-0.0` denotes
negative zero in the selected binary32, binary64, or Intel 80-bit extended format.
The sign of exact-zero decimal text is retained when producing the selected format's
zero bit pattern; it is not discarded merely because both spellings have mathematical
value zero. This does not change the integral-literal rule: `-0` is accepted as an
ordinal zero, not a distinct signed-zero value. Nor does it permit a nonzero decimal literal
to round to a signed zero instead of producing the underflow source error above.

Positive and negative infinity and NaN are available as explicit floating-point source
values in binary32, binary64, and Intel 80-bit extended real. Bare
`POSITIVE-INFINITY` and `NEGATIVE-INFINITY` denote the two distinct binary64 infinities;
neither sign requires negating the other symbol. Bare `QUIET-NAN` and `QNAN` are
equivalent spellings for the same designated binary64 quiet NaN. These reserved
symbols denote floating-point values rather than ordinary symbol data or quoted
strings. `float-format` with the selector first constructs the corresponding value
directly in binary32 or extended real; a consumer or result declaration cannot
select that format implicitly. A finite decimal literal that overflows its selected
format remains a source error; it cannot produce infinity instead. The designated
NaN symbols produce quiet NaNs only in all three formats; they do not directly
construct signaling NaNs. Each source NaN uses the i960 standard quiet-NaN significand
`1.1000...00`: the quiet fraction bit is one and every lower fraction bit is
zero. The sign bit is zero in every format. The exact fields are:

- Binary32: sign `0`; exponent `0xff`; 23-bit fraction `0x400000`.
- Binary64: sign `0`; exponent `0x7ff`; 52-bit fraction `0x8000000000000`.
- Intel 80-bit extended real: sign `0`; exponent `0x7fff`; 64-bit significand
  `0xc000000000000000`, including its explicit integer bit and quiet fraction bit.

These symbols assign no other quiet-NaN bit patterns; other sign and payload
combinations remain available for future uses. Other causes of infinity or NaN at
runtime and their operation-specific behavior remain open beyond the rules below.

Separately from these quiet-only symbols, an explicit same-width `bit-view` of a
compile-time-known 32-bit or 64-bit ordinal can form a typed binary32 or binary64
signaling NaN. `ldconst` accepts that typed constant and materializes its bits
unchanged, without quieting it, performing numeric conversion, or setting a
floating exception flag. A signaling NaN has an all-ones exponent, a nonzero
fraction, and a clear highest fraction bit; binary32 ordinal `2139095041`
(`0x7f800001`) viewed as binary32 is one example. This does not introduce a bare
signaling-NaN symbol, a decimal NaN literal, a format-inferred ordinal, or an
extended-real bit-pattern construction. Target-type spelling and exact lowering
remain open; a later arithmetic use follows the operation-time rule below.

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

A directly final bare floating-point literal instead keeps its 64-bit binary64 source type.
A function result declaration does not change its width, even if the numeric value
could also be represented at the declared precision. For example, a final `1.5` does not
satisfy a declared 32-bit floating-point result merely because `1.5` is representable there.
The source must explicitly produce the declared type, including by explicitly selecting
the 80-bit format for an eligible literal when that is the desired type. The selector-first
`float-format` form is settled; the wrappers' exact higher-layer placements remain open.
Conversion rules for other pairs and exceptional cases beyond the established
binary32-to-binary64 finite and NaN guarantees remain open.

A 64-bit float result declaration may match the bare literal's default type under
the normal exact-result rule; the result declaration never silently selects
extended real.

For a directly final integral literal, the contextual type is assigned at its source position;
this is not an implicit conversion of an already typed result at the function boundary. The
result declaration does not reach through `bind`, a store, or another value-producing form to
type a nested literal. A final `(bind ?x 7)` yields the ordinary word-width ordinal; its
containing function's result declaration cannot choose a narrower or wider type. A final
`bind` or store retains its existing result contract, and the value it yields must independently
have the function's declared source result type and fixed footprint. Explicit source views
and conversions remain available where their own rules permit them.

## Runtime signaling-NaN boundary
Compiled and interpreted lang0 ensure the i960 floating normalizing mode (AC bit 29)
and all five floating-exception masks (bits 24–28) are enabled for runtime floating
operations. The mask bits cover overflow, underflow, invalid operation, zero divide,
and inexact; their sticky flags (bits 16–20) are not cleared, and the inherited
rounding mode (bits 30–31) is preserved. Maskable floating exceptions use hardware
masked results rather than a software handler. Reserved encoding has no mask and may
still fault for an invalid extended-real operand; standard faults also remain
possible. No lang0 handler or guaranteed resumption is established. See the
[numerics notes](../../Numerics.md) for the mask and flag mapping.

In particular, the lang0 execution model enables the i960 floating invalid-operation
mask (AC bit 26) for floating-point arithmetic. When an arithmetic floating-point
instruction encounters a signaling NaN operand, the masked operation quiets it and
sets the floating invalid-operation flag. When it produces a floating-point result,
a quiet NaN result is stored in the destination. This is an operation-time rule, not
an assertion that loading, storing, or merely holding a signaling NaN converts it.
Source NaN symbols constructing only quiet NaNs do not imply that signaling NaNs
cannot be encountered at runtime. Floating-point comparisons are outside this
arithmetic rule: their flag and result behavior on signaling NaNs is deferred to
instruction-specific contracts; maskable floating exceptions do not enter a handler.

For arithmetic floating-point instructions producing a floating-point quiet-NaN
result from NaN operands, lang0 follows the i960 QNaN result rules in the
[80960MC manual, Table 7-8](../../../manuals/i960/271081-001_80960MC_Programmers_Reference_Manual_Jul88.pdf);
it does not replace the result with a designated source symbol's canonical NaN.
With one NaN operand, the result is its quiet-NaN version: retain its fraction at
the same width, extend the fraction with zeros for a wider destination, or truncate
it for a narrower destination. With two NaN operands, take the quiet-NaN version
of the source whose fraction field has the greatest magnitude and apply the same
destination-width rule. An encountered signaling NaN still sets the invalid-operation
flag under the mask described above. When an operation returns a quiet NaN despite
having no NaN operand, the i960 uses its standard `1.1000...00` significand.

The sign bit of a NaN result produced by floating-point arithmetic is unspecified
by lang0: either bit is permitted, with no guarantee of zero or preservation of a
NaN operand's sign. This applies even when an operand came from a designated source
NaN symbol, whose own sign bit is fixed at zero. If the two NaN operands have equal
fraction fields, selection of which source supplies the quieted, width-adjusted
result is unspecified by lang0: either may be selected, with no operand-order
tie-break or replacement by the canonical source NaN. These result rules do not
establish a NaN result for instructions without a floating-point destination or
specify which operations produce NaNs with no NaN operands.

Other invalid-operation causes, operation-specific floating-point results beyond the
rules above, and runtime overflow and underflow results remain open. The
source-symbol choice does not require every runtime NaN result to use that bit pattern.
Neither rule defines a dedicated source symbol or literal spelling for signaling
NaNs; the explicit `bit-view` and `ldconst` route above remains available.

## Boundaries
Ordinal widths of 32, 64, 96, and 128 bits and the 32-bit integer type have established function
result footprints. Type names, additional admissible widths, other wrapper type
permissions, and the treatment of unsupported wider values remain open. The wrapper
uses `(integral-literal <source-type> <bare-integral-literal>)` for the types above
and permits representable nonnegative literals as 32-bit integers.
For floating-point literals, other diagnostics, other special-value spellings, remaining
exceptional operation behavior, other widths, and explicit precision-change rules beyond
runtime rounding remain open. The binary32, binary64, and Intel 80-bit extended formats
themselves are fixed; this does not settle all operations on their values, any
runtime overflow or underflow rule, or the remaining representation of extended-real
results within their established `g0`–`g2` return footprint. If the final result is
in an FP register, `movre` transfers its bits to those registers; the upper 16 bits
of `g2` are guaranteed zero. Encoded EFA fields still use their own numeric
range and constant rules; their names `offset` and `displacement` do not retag
the literal, and an i960 instruction's immediate range does not limit all
lang0 ordinal literals. The `routine` head and
`(result <source-type-or-void> [<register-count>])` declaration are established in the
function contracts; this draft fixes no type-designator spellings or new literal suffix.
