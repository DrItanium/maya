# Lang0 typed-value views and conversions — working design
Status: Working source-language design for discussion, not approved grammar or a complete
instruction catalog. `bit-view`, `convert`, and `write-through` are established heads with
settled operand order; type-designator spellings and the other open questions below remain open.

## Purpose and existing boundaries
An i960 general-purpose register can hold the bits of a floating-point value, an integer, or an
ordinal. The register containing the bits does not determine their lang0 source type. Machine
instructions can use the same bits under different interpretations, but lang0 must make that choice
visible where it occurs rather than implicitly treating a floating-point value as ordinal bits.

The [lang0 contracts](2026-12-03-lang0-contracts.md) already prohibit implicit bit reinterpretation
of a floating-point value for bit-oriented use and distinguish numeric words from Boolean values.
The [lang0 philosophy](../../philosophy.md) favors an explicit choice at the point of use without
requiring programmers to prescribe machine-register allocation. This draft distinguishes an
explicit **view** of existing bits from an explicit **conversion** that computes a new value. It
does not change the established numeric-to-Boolean and Boolean-to-numeric conversion results;
target-type spellings and language layer remain open.

## Value interpretation and viewing
A typed machine value has a source-level interpretation and a bit width. Its physical placement,
including whether it resides in a general-purpose register, does not silently change that
interpretation. An operation requiring an ordinal must not consume a floating-point value merely
because both could occupy the same register. `(bit-view <target-type> <value-expression>)`
makes an explicit same-width reinterpretation visible, with the target type before the value.
The target type's source spelling remains open.

A **view** evaluates its operand once and presents its existing bits as an expression of a chosen
target type. The source and target types must have the **same bit width**. Viewing neither changes
nor numerically converts the bits, and creating the view does not change the type of the original
value or binding. Reading a view yields a result interpreted under its target type; reading the
original later still uses its original type. A 32-bit floating-point value uses IEEE 754
binary32, a 64-bit floating-point value uses IEEE 754 binary64, and explicitly selected
`extended real` uses the Intel 80-bit extended floating-point format; a bare
floating-point literal defaults to binary64. A view of a binary32 value as a 32-bit
ordinal thus reads the original 32 bits as an ordinal, not the ordinal obtained by
numerically converting the floating-point number. This fixes the source floating-point
bit formats, not which target types may view extended real or the separate rules for
exceptional values or precision-changing conversions.

In the other direction, a view of a 32-bit ordinal as binary32 accepts every 32-bit
pattern, including one encoding a signaling NaN. The view preserves the bits without
quieting the NaN or triggering a floating invalid-operation flag. Merely reading or
holding the viewed value is not floating-point arithmetic; an instruction that later
uses it follows its own operation-time signaling-NaN contract.

Equal-width integer and ordinal values may be `bit-view`ed as each other in either
direction. The operation preserves every bit and changes only its source
interpretation, without numeric conversion or a change to the original binding.
Binary64 and a 64-bit ordinal may likewise be viewed as each other's bits in
either direction. Every 64-bit ordinal pattern is accepted when viewed as binary64,
including patterns encoding signaling NaNs; the view itself neither quiets a NaN
nor raises the floating invalid-operation flag. Later floating-point operations
retain their own exceptional-value contracts. These permissions do not establish
views between values of different widths.

A compile-time-known binary32 or binary64 result of an ordinal-to-floating `bit-view`
may be supplied to `ldconst`. The resulting floating value retains the view's exact
bits and source type, even if it is a signaling NaN. Neither the view nor `ldconst`
quiets it, converts it numerically, or sets a floating exception flag; a later
floating operation follows its own signaling-NaN rule. The view's target type must
be explicit, not inferred from ordinal bits. This does not establish an
extended-real bit view, an extended-real `ldconst` construction, or a new literal
syntax; type-designator spellings and machine lowering remain open.

This rule concerns fixed-width machine values with a defined bit representation. It does not
establish that a CCR dependency, an effective-address item, a body or function reference, a
multifield, or an arbitrary higher-layer object is viewable as raw bits. Nor does it grant a raw
machine address or an implicit conversion between a fixed-width wide value and a multifield.
Explicit conversion from a wide value into a multifield and from a multifield into a wide
ordinal are both deferred. This does not decide other conversion directions or authorize
them without individual contracts.

The distinct address type returned by explicit address-of-global occupies one 32-bit register,
but neither an address-to-ordinal nor an ordinal-to-address bitwise view is supported for now.
Matching footprints do not expose address representation or make arbitrary ordinal bits
addresses. Either view needs a further contract if a use arises. Which other value kinds
have a defined viewable representation remains open.

## Immediate write-through
`(write-through (bit-view <target-type> <mutable-location>) <value-expression>)` places the
immediately used view of a mutable binding or storage location before the value to write.
After evaluating its operands under the established source-order rule, the operation updates
the original location's bits. It yields the value supplied for the write, not a readback
of the original location under its own type. Subsequent reads of that location use its
original type: write-through does not retag a binding or change the source type declared
for a typed parameter. Creating or merely reading the view performs no write. Ordinary
value-producing operations on the viewed expression do not silently write their results
back; a write-through operation must make that update explicit.

An explicit write-through through a binary32 view of a mutable 32-bit ordinal binding may
write any binary32 bit pattern, including one encoding a signaling NaN. The underlying
binding remains ordinal and contains those exact bits; the write-through does not itself
perform floating-point arithmetic or quiet the NaN. An explicitly imported mutable global
may likewise be updated through an immediate writable view: the exporter and importer
observe the same updated binding. This is a typed-cell update, not the separate
address-of-global operation, and does not require stable addressable backing. A constant
global is not a writable-view target.

Write-through is limited to immediate use of the view expression. A view of a temporary expression
is read-only. A view read may supply a typed value to another expression or to `bind`, but binding
that value does not retain a writable alias to the original. A writable view cannot be stored for
later write-through, returned as an alias, or used to extend the lifetime of the original location.
Whether any separate, persistent typed-alias feature should exist is outside this draft.

This is a source-level relationship, not a requirement that the compiler create a second physical
register or an addressable slot for every local binding. A view of a value loaded from memory is
not automatically a writable view of the memory from which it was loaded: the operand must itself
identify a mutable location under its own access contract. This draft does not add an
address-of-binding operation or change `replace-lane`'s existing direct-binding target rule.
Target-type spelling, further accepted updates, and remaining effect details remain open;
target-first operand order and the written-value result are settled.

## Conversion
`(convert <target-type> <value-expression>)` puts the target type before the value expression.
It evaluates that operand once and computes a separate value of the chosen target type.
It transforms the represented value rather than preserving its bit pattern as a new interpretation.
For example, converting a representable floating-point value of 1 to an ordinal would yield the
ordinal 1, whereas viewing its bits as an ordinal would preserve the floating-point encoding.
Converting does not mutate the original binding or provide write-through access to it.

Conversion is explicit, not a fallback for an incompatible operand or call signature. A source and
target type pair needs its own value, range, and exceptional-case contract before that conversion
can be used; this draft does not declare every pair legal. A conversion may require machine work,
while a view need not require a new instruction. Both interpreted and compiled lang0 must give the
same source-visible results and effects regardless of lowering.

For an explicit runtime conversion between floating-point formats, rounding follows the
active i960 AC rounding mode at conversion time. This differs from finite decimal source
text, which rounds directly to its selected format using round-to-nearest, ties-to-even
regardless of that mode. Each directed floating-format source/target pair needs its
own contract before it is supported; this draft does not authorize all pairs or fix
target-type spellings or conversions with other types. Lang0 inherits the active AC
rounding mode at program entry rather than resetting it; enabling floating normalizing
mode and all five floating-exception masks preserves that rounding mode. A lang0 source
operation for changing the rounding mode is deferred, not prohibited. A supported
floating-format conversion preserves the sign of a positive or negative zero operand,
and converts positive or negative infinity to infinity with the same sign in the target
format.
Binary32-to-binary64 conversion of a quiet NaN preserves its 23-bit fraction
at corresponding significance and appends 29 zero low-order fraction bits in
binary64, retaining its quiet bit and payload rather than using a canonical
source NaN. Its sign is preserved. A binary32 signaling NaN is quieted by this
conversion, sets the floating invalid-operation flag under the established
mask rather than faulting, and retains its sign. Its fraction bits keep their
corresponding significance, the binary64 quiet bit is set, and 29 zero
low-order fraction bits are appended. Neither case substitutes a designated
source NaN. This sign guarantee is specific to conversion; arithmetic NaN
results have an unspecified sign. Other exceptional effects and other pairs'
quiet-NaN payload rules remain open.
When a finite runtime operand exceeds the destination range or a nonzero finite
operand rounds to zero, its specific result and flag circumstances remain deferred
to the pair's or instruction's contract. Maskable floating exceptions take the
hardware's masked path rather than entering a handler; reserved-encoding and
standard faults remain separate. Source-decimal overflow and underflow errors
do not decide runtime conversion outcomes. Other exceptional-value conversion
behavior remains open.

Finite binary32-to-binary64 conversion yields the exact numerical value, including
for binary32 subnormals, without newly setting floating-status flags. This is a
source-level guarantee. Compiled and interpreted lang0 ensure i960 floating normalizing
mode and all five floating-exception masks are enabled for this conversion, even if
they were clear at program entry. A denormal operand can cause a reserved-encoding
fault when that mode is clear, but that is not the lang0 execution state; machine
lowering and other exceptional effects remain open.
This does not authorize other conversion directions. The `float-format` selector and
higher-layer literal wrappers do not settle `convert` target-type spellings.

The existing explicit numeric-word-to-Boolean conversion maps zero to `FALSE` and nonzero to
`TRUE`; the reverse conversion maps `FALSE` to 0 and `TRUE` to 1 as a 32-bit ordinal, regardless
of the receiving context. Those results are instances of value transformation, not permission to
reinterpret arbitrary Boolean bits as a machine word. Boolean `FALSE` has the 32-bit
encoding `0x00000000`, and `TRUE` has `0x00000001`; those matching conversion results
do not establish a Boolean-to-ordinal `bit-view`. Both directions use target-first
`convert`; target-type spellings and language layer remain open.

## Expression order and call boundaries
Viewing and converting retain the source-order effects of their operands, each evaluated once.
An explicit write-through is an update at its own source position; a conversion does not update its
operand. Neither operation implicitly changes the type of an unrelated binding. A viewed or
converted expression is consumed under its resulting source type, subject to the receiving
operation's existing restrictions.

A bitwise view of a compile-time-known value may be evaluated in a global initializer when
its resulting type matches that global's declared type. This adds no implicit view and does
not permit a dependency on an imported constant in a global initializer.

At function completion, an explicit view or conversion can supply the declared source result
type; the function boundary never inserts either operation implicitly. See the
[exact body-result design](2026-12-18-lang0-exact-body-result-types-design.md).

A function's source result type and an indirect call's common invocation contract remain
source-level requirements. Merely sharing a register footprint does not make different result
types interchangeable. All possible retained callees at one indirect call must declare the same
source result type (or all `void`) and footprint, even if the result is ignored. This draft supplies
a way to request an explicit view or conversion at a particular use; it cannot make an indirect call
with mismatched result declarations valid or introduce callee-specific adapters. See the
[indirect-call result design](2026-12-18-lang0-indirect-call-result-identity-design.md).

## Still to settle
- Define type-designator spellings and remaining operand restrictions for `bit-view`,
  `convert`, and `write-through`. Their heads and operand orders are established; immediate
  write-through yields the value written, not `void` or a readback.
- Define which other fixed-width types have viewable representations, including bit-pattern
  validity under their target interpretations and exceptional encodings. The 32-bit
  ordinal-to-binary32 and 64-bit ordinal-to-binary64 cases accept every bit pattern,
  including signaling NaNs; views preserve bits exactly and do not silently canonicalize
  them. Equal-width integer/ordinal views are also permitted in both directions.
  Views between address and ordinal are not supported under the present contract.
- Define the operations that may write through a view, their effects and diagnostics, and how they
  interact with mutable memory, typed parameters, aliasing, and any invalid representations.
  Existing `replace-lane` is not silently extended to accept a view as its target.
- Finish binary32-to-binary64 exceptional behavior and lowering beyond its finite
  exact-value/no-new-flags guarantee and quiet/signaling-NaN rules, then specify other
  legal conversion pairs, signedness and numeric meanings, rounding for other
  conversion kinds, finite runtime overflow and nonzero-to-zero underflow behavior,
  other quiet-NaN payload conversions, and possible machine faults or other effects.
- Decide whether lang0 source can change the inherited AC rounding mode, and if so how;
  no such source operation is established here.
- Define **remaining narrowing and widening conversion rules** beyond the established
  binary32-to-binary64 finite and NaN guarantees. Other pairs still need precision-change,
  truncation, extension, and exceptional-effect contracts; this does not settle the remaining
  behavior or lowering of binary32-to-binary64 conversion.
- Decide whether any first-class or escaping typed-alias operation is wanted in a separate design;
  immediate writable views do not establish one.
