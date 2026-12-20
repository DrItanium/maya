# lang0 MEM-format effective-address arguments
Status: Working design for discussion, not an approved grammar or an implementation specification.
This replaces the earlier draft's contradictory examples and encoding claims. It describes the
source-level effective-address argument, not the complete syntax of each MEM-format instruction.


## Purpose
Every lang0 MEM-format instruction form requires an effective-address item for its effective-address
argument, supplied by an `(effective-address ...)` form or by a variable bound to such an item. The
form describes **which effective-address calculation** the operation requests by naming the
components of that calculation. The compiler validates the combination against the i960's supported
MEM addressing modes, then chooses the corresponding machine encoding. It does not silently treat an
unsupported combination as a request to perform a different calculation.

`(effective-address ...)` produces a **conceptual effective-address item**: a description of how the
i960 will compute the resulting address when an instruction using the item executes, not the
resulting numeric address itself. The item may be bound with `bind` and reused as an
effective-address argument. Binding captures the results of its ordinary register-field expressions
at the bind; it does not perform a memory read, compute the final address, direct register
allocation, or obtain the address of a lang0 variable's storage. The bound EFA item remains
unchanged until that variable is updated. Numeric-address extraction from an EFA item is
deferred; no source operation converts the item into a numeric address now. Future consumers
require separate contracts, including a point of evaluation for an `ip`-relative item.

In this document, **EFA** abbreviates “effective-address argument”; it does not introduce
`(efa ...)` as a second source spelling. The instruction heads and data/address selector
spellings elsewhere in lang0 remain provisional.

## Working form
```lisp
(effective-address
  (abase <address-expression>)
  (offset <unsigned-byte-constant>)
  (index <index-expression> <scale-literal>)
  (displacement <signed-byte-constant>))
```

This is an inventory of possible fields, **not** an example of a legal combination: `offset` and
`displacement` cannot appear together. Each permitted field appears at most once. A particular mode
may omit `abase`, `index`, `offset`, or `displacement`; see the legal combinations below. An empty
`(effective-address)` is invalid.

**Field order does not select the mode or change its address formula.** Only which fields are
present (and their values, including the special `ip` base) matters for mode selection. However,
fields are processed in written order: the compiler emits the runtime computations for `abase` and
`index` expressions in that order, even when those computations are pure or their inputs are known
at compile time. Eligible known portions of ordinary expressions may be evaluated during
compilation, but the EFA register-field computations remain runtime work. Static `offset`,
`displacement`, and scale values are resolved before encoding and emit no runtime computation of
their own; their placement does not change the required order of the other fields. Reordering
effectful field expressions can therefore change the captured values and resulting address despite
selecting the same mode. Any permutation of an illegal set remains illegal.

- `abase` takes a lang0 expression whose result is a usable register value. The field itself
  explicitly says to **treat that result as an address**: `(abase ?pointer)` is complete when
  `?pointer` supplies a register-valued result, without an additional `(address-value ...)`
  selector. The compiler evaluates the expression and supplies its result in a register for the MEM
  instruction's base field; the source does not have to name a physical register. A constant-valued
  result, whether a literal, a folded expression, or the current value of a compile-time-constant
  binding, is not a register-valued result: the programmer must explicitly use `ldconst` to load it
  into a register first. This makes the choice to pay for register-based addressing rather than use
  an available immediate form explicit. It neither reads memory at that address nor obtains the
  address of any storage holding the result. In the IP-relative mode only, `(abase ip)` instead
  designates the architectural instruction pointer without `ldconst`. This is a position-specific
  use of the bare symbol `ip`, not a rule that bare symbols elsewhere resolve to addresses.

  An explicit address-of-global result has a distinct address source type and supplies a
  usable register-valued `abase` directly, including when returned by a function. It does
  not need `ldconst`: the explicit address-of operation supplies the register value under
  its own still-open lowering. Ordinary global references do not themselves produce addresses.
- `offset` supplies a **static constant** unsigned byte offset for a MEMA calculation. Its 12-bit
  field accepts integers from **0 through 4095**, inclusive. Any resolved value outside that range
  is a source error, whether written as a literal or obtained from a constant expression or binding.
  A runtime-computed value is not an `offset` field.
- `index` takes a lang0 expression whose result is a usable register-valued numeric offset;
  the compiler supplies it in a register for the MEM instruction's index field. A distinct
  address-typed value is not a numeric index, even though it fits one register. A constant-valued
  index result, including one obtained from a compile-time-constant binding, requires explicit
  `ldconst`, not implicit register materialization. It also takes a **required, explicitly written
  scale literal**. Exactly **1, 2, 4, 8, and 16** are accepted; there is no omitted or inferred
  scale. Even a provably compile-time-constant expression or imported constant cannot replace the
  written literal. The scale is a separate constant field and does **not** need `ldconst`. The
  indexed contribution is the numeric index value multiplied by that factor.
- `displacement` supplies a **static constant** signed 32-bit two's-complement integer byte
  displacement for a MEMB calculation: **-2,147,483,648 through 2,147,483,647**, inclusive. A
  runtime-computed value is not a `displacement` field. Its presence requests a mode with a second
  instruction word, including when its value is zero.

These field names and encoded ranges do not determine the source type of a bare integral literal:
zero and positive literal values are ordinal, while negative literal values are integer. Thus a
positive literal can still supply `displacement` when its resolved constant fits the signed field.
The field-range checks apply to resolved constant values, including folded expressions and
bindings, independently of the ordinary word-width literal default and the direct-final
function-result typing rule. See the
[integral literal result design](2026-12-18-lang0-integral-literal-result-typing-design.md).

`offset` and `displacement` may contain a numeric literal, a binding whose current value is known to
be constant before instruction encoding, **or an expression evaluated as a constant before
instruction encoding**. An eligible call, including a user-defined call with known arguments whose
reached path can be evaluated entirely at compile time, may participate without an explicit
declaration. For example, `(+ 8 4)` supplies the constant `12` when that call is eligible. A
binding such as `(bind ?p 4096)` retains a constant value for this purpose while that is its known
current value; `(displacement ?p)` is then valid, but `(offset ?p)` is out of range. The resolved
result must fit the field's range; a runtime-dependent expression does not become a valid field
merely because its eventual value might fit. The complete evaluation and effect contract still
needs a separate specification. A future constant might also be denoted by a symbol tied to a
particular address or number, provided it resolves to an encodable constant, but
**symbol declaration, resolution, and relocation syntax are not specified here**. This does not
make an arbitrary bare symbol an address.

Outside global initializers, an explicitly imported constant may supply an `offset` or
`displacement` if its value is resolved before instruction encoding. It must satisfy the
field's numeric range and the same one-encoding-per-instruction-site proof as any other
constant expression; an unresolved import has no runtime fallback in an encoded field.
Importing a constant does not authorize using it in a global initializer.

Partial compile-time evaluation of an ordinary expression does not relax the requirement that the
entire encoded `offset` or `displacement` resolve to one constant before instruction encoding.
An unresolved remainder cannot be deferred to runtime in these fields. Likewise, `ldconst` still
requires its entire operand to be constant and remains an explicit runtime instruction; a known
operand does not eliminate it. The detailed eligibility of ordinary work and its effects remains
open; an explicit declaration of compile-time intent, if added later, is a separate topic.

**One encoding per instruction site:** The `offset` is encoded in a MEMA instruction word, and a
present `displacement` is encoded in a MEMB instruction's second word. Each MEM instruction site
must therefore have one selected addressing mode and one encodable value for each present immediate
field on every reachable path. If `?p` can hold `12` on one path and `16` on another, `(offset ?p)`
cannot supply a single instruction's offset, even though both values fit: this is a source error,
not a request to re-encode the instruction at runtime. If the compiler can establish the same
encodable value on every path, the binding is acceptable. The same rule applies when a variable
supplying an EFA item could hold items with different encoded fields at one consuming site; binding
an EFA does not make its instruction encoding dynamic. Distinct MEM instructions on different
branches may each encode their own constants.

These fields name contributions to the address calculation, not separate memory operations. `abase`
and `index` accept computed expressions as well as already-bound values, provided the expression
produces a usable register value of a kind accepted by that field; `index` excludes address-typed
values. `void`, CCR-only, and constant-valued results do not supply a register value. A binding
does not turn its known constant into a register-valued result merely by naming it: after
`(bind ?p 4096)`, `(abase ?p)` is invalid, whereas `(abase (ldconst ?p))` explicitly requests
register materialization. An explicit `ldconst` may also materialize a constant produced by a
compile-time function such as `(+ 8 4)`. When an EFA form is evaluated, its runtime register-field
expressions execute once in written field order before the enclosing operation's effect; a bound EFA
does not rerun them on each later use.

For this EFA-facing use, lang0 `ldconst` has the source form `(ldconst <constant-expression>)`:
**one compile-time-constant operand and a register-valued result**. Its input may be a numeric
literal, a classified compile-time expression, or a binding known to hold a compile-time constant.
The programmer writes no destination operand; the compiler selects the physical register and
instruction sequence. This source form differs from the i960 assembler's `ldconst src, dest`
pseudo-instruction spelling. Exact lowering and any broader constant or symbolic operand rules
remain separate questions; the
[instruction and builtin reference](2026-12-10-lang0-instruction-and-builtin-reference.md) collects
the initial lang0-facing entries.

An explicitly imported constant may supply this operand in ordinary code when its value
resolves before execution; if unresolved, the operand is invalid rather than runtime work.

An EFA item can be named in a local binding for reuse, for example
`(bind ?location (effective-address (abase ?pointer) (offset 12)))`. At the bind, `?location`
captures the current result of `?pointer` as its base together with the fixed offset and selected
mode; changing `?pointer` afterward does not change the bound item. Where a MEM-format form requires
an effective-address argument, `?location` supplies its current EFA item rather than a numeric
address or an implicit memory load. Rebinding `?location` may replace that item with another value.
This initial design permits reuse through a visible local binding within the current routine, but
does not permit passing an EFA item as a function-call argument, returning it from a routine, or
storing it in a nonlocal/global binding.

`(abase ip)` is different from an ordinary register-field expression: it retains the architectural
IP-relative calculation, not the IP at the bind. Thus a bound
`(effective-address (abase ip) (displacement 0))` refers to `IP + 8` for **each consuming
instruction**; two uses at different instruction addresses can yield different numeric addresses
without changing the bound EFA item.

## Legal field combinations
The combinations below correspond to the addressing modes in
[i960 instruction formats](../../../i960/InstructionFormats.md#mem-format). Field presence selects
the calculation; no separate MEMA/MEMB mode selector is needed.

| Fields in `(effective-address ...)` | Calculation | Format | Mode bit(s) |
| --- | --- | --- | --- |
| `offset` | offset from byte zero of the process address space | MEMA | `0b0` |
| `abase`, `offset` | base + offset | MEMA | `0b1` |
| `abase` | base | MEMB | `0b0100` |
| `abase ip`, `displacement` | IP + displacement + 8 | MEMB | `0b0101` |
| `abase`, `index` | base + index × scale | MEMB | `0b0111` |
| `displacement` | displacement | MEMB | `0b1100` |
| `abase`, `displacement` | base + displacement | MEMB | `0b1101` |
| `index`, `displacement` | index × scale + displacement | MEMB | `0b1110` |
| `abase`, `index`, `displacement` | base + index × scale + displacement | MEMB | `0b1111` |

In the rows that say `abase` without `ip`, that field supplies an address value from an expression.
`ip` is only the special IP-relative base in the `abase ip` + `displacement` combination. The table
lists permitted **sets**, not sequences, of fields. Written field order still governs emitted
runtime computations and their observable effects; it does not affect mode selection.

All other field sets are invalid. In particular, `offset` cannot coexist with either `index` or
`displacement`, and `abase ip` cannot stand alone or be combined with `offset` or `index`. The
`index` + `displacement` combination is valid **without** `abase`; supplying `abase` selects the
distinct three-component calculation. No mode combines all four fields.

**Legality is not an efficiency judgment.** Every supported combination remains valid even when
another combination could calculate the same address with fewer instruction words or less work. For
example, `abase` with a zero `displacement` is valid and explicitly requests the two-word
base-plus-displacement mode; the compiler must not reject it, discard the field, or silently replace
it with the shorter base-only mode. The same principle applies to other legal but potentially
wasteful choices, such as `abase` with a zero `offset`. The programmer may have reasons to request a
particular legal form.

**Zero-field warning:** When a legal EFA combines an ordinary, non-`ip` `abase` with an `offset` or
`displacement` whose constant value is zero, the compiler should warn that the selected form may
waste space or time. This includes zero obtained by evaluating a compile-time constant expression.
Issue the warning at **each static MEM instruction site that consumes the EFA**, whether it is
supplied inline or through a local binding; merely binding an unused EFA does not warn, and repeated
runtime execution of one site does not create additional compiler warnings. In particular, `abase` +
`index` + zero `displacement` warns **regardless of the index scale**: omitting the displacement
would leave the same base-plus-scaled-index calculation. It remains a warning, **not an error**: the
compiler must still emit the requested mode and retain the zero field. `(abase ip)` with
`(displacement 0)` does **not** trigger this warning: IP-relative addressing uses the displacement
and computes `IP + 8`, the address following its two-word instruction. `(abase ip)` with `offset` is
invalid regardless of the offset value, not a case for this warning. No warning is specified here
for zero `offset` or `displacement` without `abase`.

With **no `abase`**, an `index` at scale `1` and a zero `displacement` computes exactly the index
register's value. It therefore computes the same address as the base-only form
`(effective-address (abase <same-register-value>))`, although it selects the longer
index-plus-displacement mode. This equivalence does **not** apply to a form that also has `abase`:
that form computes base + index × scale, even when its displacement is zero.

## Bounded validation cases
Each row shows fields *inside* one `(effective-address ...)`, not an entire MEM instruction.
Assume `?p` supplies a register-valued address, `?i` a register-valued numeric index, and the
written constants are resolved before encoding. Valid cases retain their selected mode even
when a warning applies. "No warning" below means no **zero-field warning**; other diagnostics
are outside this check. For invalid cases, no machine mode is selected.

| Fields | Outcome at a consuming MEM instruction site |
| --- | --- |
| `(offset 0)` | Valid MEMA `0b0`; no warning without an ordinary `abase`. |
| `(abase ?p) (offset 0)` | Valid MEMA `0b1`; warn at this site, retaining the zero field. |
| `(offset 4095)` | Valid MEMA `0b0`; largest unsigned 12-bit offset. |
| `(offset 4096)` | Invalid; exceeds the unsigned 12-bit maximum of 4095. |
| `(offset -1)` | Invalid; a negative value cannot be an unsigned offset, even by itself. |
| `(abase ?p) (offset -1)` | Invalid; adding `abase` does not change the offset range or select MEMB. |
| `(abase ?p) (index ?i 4)` | Valid MEMB `0b0111`; no encoded displacement. |
| `(abase ip) (displacement 0)` | Valid MEMB `0b0101`; computes this instruction's IP + 8; no warning. |
| `(displacement 0)` | Valid MEMB `0b1100`; no warning without an ordinary `abase`. |
| `(displacement -1)` | Valid MEMB `0b1100`; a negative byte displacement uses a different field. |
| `(abase ?p) (displacement 0)` | Valid MEMB `0b1101`; warn; retain the second instruction word. |
| `(index ?i 1) (displacement 0)` | Valid MEMB `0b1110`; no warning; computes the index value. |
| `(abase ?p) (index ?i 16) (displacement 0)` | Valid MEMB `0b1111`; warn despite the non-unit scale. |
| `(displacement -2147483648)` or `(displacement 2147483647)` | Valid MEMB `0b1100`; both signed 32-bit endpoints. |
| `(displacement -2147483649)` or `(displacement 2147483648)` | Invalid; outside the signed 32-bit range. |
| `(index ?i 4)` | Invalid; no index-only MEM mode. |
| `(abase ip)` or `(abase ip) (offset 0)` | Invalid; `ip` requires `displacement`. |
| `(offset 1) (displacement 1)` | Invalid; no mode combines the two immediate fields. |
| `(abase ?p) (index ?i 3)` or `(abase ?p) (index ?i (+ 1 1))` | Invalid; scale must be a written literal from 1, 2, 4, 8, or 16. |

The warning is attached to each *static consuming instruction site*, not to construction of
an unused EFA item. A bound EFA must still supply one fixed mode and encoded immediate value
at each consuming site on every reachable path; these rows do not permit dynamic re-encoding.

## Examples
These illustrate the effective-address argument only; the surrounding instruction syntax is not
specified here.

```lisp
; Register-indirect MEMB: the current value of ?pointer supplies the base.
(effective-address (abase ?pointer))

; MEMA: base plus an unsigned byte offset.
(effective-address (abase ?pointer) (offset 12))
(effective-address (offset 12) (abase ?pointer)) ; same mode and calculation
(effective-address (offset (+ 8 4)) (abase ?pointer)) ; constant expression also supplies 12

; MEMB: IP-relative. A zero displacement still denotes IP + 8.
(effective-address (abase ip) (displacement 0)) ; valid, no zero-field warning

; MEMB: valid base-plus-displacement form even though the displacement is zero.
(effective-address (abase ?pointer) (displacement 0)) ; valid, warn

; MEMA: base plus zero offset is also legal but warns.
(effective-address (abase ?pointer) (offset 0)) ; valid, warn

; MEMB: indexed, with no base register.
(effective-address (index ?element 4) (displacement -8))

; MEMB: scale 1 and zero displacement, with no abase, computes ?element.
(effective-address (index ?element 1) (displacement 0)) ; same address as (abase ?element)

; MEMB: abase + index + zero displacement warns at any scale, including 8.
(effective-address (abase ?pointer) (index ?element 8) (displacement 0)) ; valid, warn

; MEMB: constants for register fields require explicit materialization.
(effective-address (abase (ldconst 4096)))
(effective-address (index (ldconst 3) 4) (displacement 0))

; MEMB: both register fields can be supplied by computed expression results.
(effective-address
  (index (addi ?element 1) 4)
  (abase (addo ?pointer 16)))

; MEMB: base, scaled index, and displacement.
(effective-address
  (abase ?pointer)
  (index ?element 
         4)
  (displacement -8))
```

For contrast, neither of these is a legal effective-address argument:

```lisp
(effective-address 
  (abase ?pointer) 
  (offset 12) 
  (displacement -8))
(effective-address 
  (abase ip) 
  (index ?element 
         4))
```

The first mixes MEMA and MEMB fields; the second has no IP-plus-displacement addressing mode. An
invalid field set is a source error, not an invitation to synthesize a different mode silently.

An `(index ?element)` with no scale, or `(index ?element 3)`, is also invalid: `index` requires an
explicit scale literal from the five accepted values. Likewise, a runtime-computed `offset` or
`displacement` cannot fill an instruction's constant field.

`(abase 4096)` and `(index 3 4)` are invalid even though their constants are known: the base and
index operands require register-valued results. The `ldconst` wrappers above express the required
conversion explicitly; the same rule applies when the constant comes from a binding. This
requirement does not apply to `offset`, `displacement`, the scale argument, or the special
`(abase ip)` form.

## Boundary of this draft
- This form produces an EFA item describing the address calculation for a MEM-format operand; it
  does not itself produce the numeric address. A local binding captures ordinary register-field
  results once for reuse within the current routine, while an `ip` base stays relative to each
  consuming instruction. Extracting a numeric address remains deferred, not implied by
  binding or consuming the item. Passing, returning, or nonlocal storage of EFA items requires
  a later representation and lifetime contract and is not supported by this draft. In particular,
  a routine's general final-form result rule does not make an EFA item returnable. This draft does
  not decide load destination syntax, the value/result contracts of loads and stores, or whether
  any control-transfer operation accepts this argument; it does not extend the current
  [named-body design](2026-12-09-lang0-named-body-entrances-design.md) to calls or branches.
- `?pointer` in the examples denotes a variable's current value used as the base address because it
  appears inside `abase`. No additional address-value selector is required there, and none is
  currently specified outside EFA. Converting a symbol or named body to a machine address, if needed
  later, raises separate resolution and validity questions; it is not implied by EFA or by the
  possibility of a future selector. The
  [global-variable design](2026-12-10-lang0-global-variables-design.md) establishes a distinct
  address-typed result for an explicit address-of-global operation on mutable globals with stable
  backing. Layer 0 `(address-of-global ?*name*)` directly names a mutable global and supplies
  `abase`, not `index`; its lowering remains open. A source-level machine store through this
  address cannot update the global under the current typed-cell contract. This does not turn
  an ordinary global reference into an address value.
  Address-of for other variable storage remains open.
- The detailed eligibility and evaluation rules of compile-time calls, the exact lowering and
  broader operand domain of unary lang0 `ldconst`, and any future syntax for symbolic addresses or
  numbers and relocations still need separate design; none of these changes the constant requirement
  or immediate-field ranges. `ip` is a deliberate special case, not general label syntax. Physical
  register placement and lowering of otherwise valid `abase` and `index` expressions remain compiler
  responsibilities.
- A present `displacement` selects a two-word mode even when it is zero. The zero-field warning
  above does not make a legal EFA an error or authorize a different mode. The IP-relative zero
  displacement is meaningful as written and does not warn.
