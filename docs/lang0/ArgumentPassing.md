# Argument passing to routines

Each fixed parameter declares a source type whose footprint determines its number of 32-bit
argument words. A fixed parameter may additionally carry the transport modifier `ALIGNED` after
its bare source type, as in `(?a LONG-ORDINAL ALIGNED)`; `LONG-ORDINAL` is illustrative because
type-designator spellings remain open. The modifier does not change the source type or make the
parameter a reference. A one-word or subword parameter occupies one full register or block slot;
`ALIGNED` has no placement effect on it and never packs subword values together. A programmer must
explicitly construct a shared word to pass subword values together. The final typed wildcard
parameter cannot carry `ALIGNED`: each of its elements is one 32-bit word.

## Fixed argument registers

Process fixed parameters in source order, starting with `g0` and using at most `g0`–`g11`. Without
`ALIGNED`, each argument starts at the next register after the preceding argument, even when a
wide argument begins at a nonpreferred register. This is the default packed convention. With
`ALIGNED`, a two-word argument starts at the next even register number; a three- or four-word
argument starts at the next register number divisible by four. Each argument occupies consecutive
registers. Skipped registers are unavailable to later arguments and may be used for internal work
when doing so preserves the call's values. The compiler never reorders arguments or their
left-to-right evaluation to improve placement.

For widths `1, 3 ALIGNED, 1`, placement is `g0`, `g4`–`g6`, then `g7`; `g1`–`g3` are skipped.
Without `ALIGNED`, the same arguments use `g0`, `g1`–`g3`, then `g4`, with a performance warning for
the unaligned triple. If the next argument cannot fit wholly through `g11`, including when
alignment would move its base beyond `g11`, that argument and every later fixed argument spill.
Unused trailing argument registers do not receive later arguments; they may be used internally
when safe. A fixed spill still triggers the existing call-site diagnostic.

## Spilled fixed arguments and the wildcard block

The caller supplies a 16-byte-aligned block base in `g12`. Its fixed portion contains every spilled
fixed argument in source order, whether or not the function declares a wildcard parameter. Packed
fixed arguments occupy consecutive 32-bit slots without padding. An `ALIGNED` two-word argument
starts at the next even slot offset from `g12` (an 8-byte boundary); an `ALIGNED` three- or
four-word argument starts at the next slot offset divisible by four (a 16-byte boundary). Insert
only the padding necessary before such an argument. Padding slots are not argument values and
their contents are unspecified. Every argument occupies its full width without being split.

If the function declares a final typed wildcard, its words follow the entire fixed portion
immediately, even when registers remain available. They are never aligned or padded individually.
`g13` counts the block's total used extent in 32-bit slots, **including internal padding**, from
`g12` through the final argument slot. It excludes unused space after that slot. With no block
slots, `g13` is zero and `g12` is ignored. The callee calculates the fixed portion's slot extent
from its declared widths and alignment modifiers, then subtracts that extent from `g13` to
determine the number of wildcard elements. Spilled fixed arguments remain distinct source-level
parameters; they do not become elements of the wildcard binding.

For fixed widths `4, 4, 4, 1, 3 ALIGNED` followed by two wildcard words, the first three
arguments use `g0`–`g11`. In the block, the next fixed word is at slot 0, slots 1–3 are padding,
the aligned triple occupies slots 4–6, and the wildcard words occupy slots 7–8. Thus `g13` is 9,
the statically known fixed portion is 7 slots, and the wildcard has `9 - 7 = 2` elements.

`routine` and `extern-routine` declarations must agree on each fixed parameter's resolved source
type and `ALIGNED` modifier, including across translation units. The modifier is part of a
function value's argument-transport signature. Direct, indirect, and assembly calls honor the
declared placement without a call-site layout selector or runtime adapter. Return placement is
unchanged.
