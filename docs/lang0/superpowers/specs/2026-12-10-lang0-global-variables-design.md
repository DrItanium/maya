# lang0 global variables — discussion design
Status: Agreed source-level direction for discussion, not a complete grammar or implementation
specification. The Layer 0 `global` head, qualifier/type/name order, `export` marker
placement, and initial source-file-path `import` shape are settled; other declaration
details below remain illustrative. This design extends the
[lang0 contracts](2026-12-03-lang0-contracts.md),
[structured-language draft](2026-12-02-i960-structured-language-design.md), and
[named-body draft](2026-12-09-lang0-named-body-entrances-design.md).

## Purpose and boundary
A global is a shared name whose binding belongs to no executable body. It is not an i960 physical
global register, necessarily a block of memory, or an implicit address of storage. A body can refer
to it without owning it; entering, leaving, or re-entering a body does not create or reset it. The
source file itself is the translation unit; no separate source wrapper defines unit membership.
That unit supplies the declaration context, not an executable initializer body or a prescribed
runtime storage layout. For now, each source-file unit has one instance per program execution:
its mutable globals share one state throughout that execution, and another execution starts
with their declared initial values. Entering or re-entering a body does not make a new instance.
This does not prescribe loading, physical allocation, or cross-unit linkage.

This design covers globals declared in one translation unit and explicitly imported by another. It
distinguishes constants from mutable shared variables without changing the syntax of their variable
references or requiring a mutable global initialized from a constant to use a particular memory
layout.

## Declaration and resolution
A Layer 0 `global` declaration occurs at translation-unit level, outside all executable bodies.
Its qualifier (`constant` or `mutable`) precedes the declared source type, which precedes the
`?*name*` binding. It supplies an initializer that must be a compile-time-constant expression.
Neither the designation nor the type is inferred from the initializer's spelling or value; a
mutable global initialized to `42` remains mutable with its declared type. Both constant and
mutable globals require a declared type. An omitted designation, type, or initializer is invalid
in this initial design. To export a global at Layer 0, put `export` immediately after `global`
and before the qualifier: `(global export mutable <source-type> ?*name* <initializer>)`.
An unmarked global remains private. No separate unit-level export form is used. Type
vocabulary and remaining declaration grammar remain open.

Within that unit, the declared name resolves in every body, including nested bodies, regardless of
whether its use precedes the declaration in source order. `$?*name*` denotes the same binding as
`?*name*`, following the existing variable convention; it neither declares a second global nor
converts the global's value into a multifield. Local `?name`/`$?name` tokens are distinct from
`?*name*`/`$?*name*`; a `bind` to an undeclared global does not implicitly introduce one in the
nearest body. Two declarations of the same global in one unit are a source error regardless of their
qualifiers, positions, or whether any body uses them. An imported global's local name, whether
aliased or unchanged, must not collide with a `global` declared in that unit: the collision is a
source error, not shadowing in either direction. Two imports introducing the same local global
name are a source error even when they identify the same export; no implicit deduplication occurs.
Other declaration-name interactions remain open.

A global is private to its source-file unit unless its declaration explicitly marks it as
exported. Another unit may refer to the global only after declaring an `import` at translation-unit
level, outside executable bodies. Merely writing its name in another unit does not search other
units, and an import cannot expose an unexported global. An import refers to the exporting unit's
binding, not to a new global or a copy of its initial value. It must permit a local alias so an
importer can refer to the export under a different global-variable name; an alias is not required
when the exporter name is usable locally.

The initial unaliased `import` form names the exporting source-file unit with a quoted
path in a `(from "source-file-path")` field immediately after `import`, followed by
the explicit qualifier, source type, and exported global-variable name:
`(import (from "shared.l0") mutable <source-type> ?*count*)`. This is an explicit
compile-time reference to the owning source-file unit, not a search through units
for a matching global name or a separate logical unit-name declaration. The source
file remains the translation unit. Path resolution, normalization, and linkage mechanics
remain open. Revisit this initial path-based notation if it causes practical problems
or makes imports too wordy; a later design may refine how units are identified without
changing the present requirement that imports identify their exporter explicitly.

Each imported global explicitly states its source type and `constant` or `mutable` designation;
both must match the export. The importing unit does not infer either from the export or from the
imported binding's current value. Type aliases are transparent to canonical source-type identity:
matching does not require identical spelling when two names resolve to the same type. Cross-unit
identity resolution and checking mechanics remain open; an incompatible import is a source error,
not a conversion or a new binding with independent storage. The import form's language layer,
alias syntax, remaining operands, and other name-resolution details remain open.

Reads of an imported mutable global observe that exporting unit's shared state for the program
execution. An importer may `bind` to that explicitly imported mutable global; the update changes
the exporting unit's same binding, not an independent imported copy, and must satisfy its declared
source type. Importing a constant global does not permit updates. This rule applies to globals,
not to the separate naming and linkage of bodies or functions. Import/export linkage remains open.

For now an importing unit cannot re-export an imported global; another unit imports it
from its originating exporter instead. Re-exporting a value through an intermediate unit
is an important future abstraction feature, not permanently forbidden: downstream units
should eventually be able to import without knowing the value's originating unit. Its
identity, linkage, and alias rules still require a separate design.

An initializer may use literals, accepted compile-time expressions, and constant globals in the same
translation unit, including ones declared later. It cannot depend on a mutable global merely because
that global's initializer is constant. Constant-global dependencies must be acyclic, and each
initializer must be provably reducible to a determined value before execution; a dependency cycle or
an expression not established as compile-time constant is an error. Initializers use an
explicitly defined set of compile-time-safe operations; known inputs do not make every
operation eligible. The complete set and classification of compile-time
expressions remain open in the
[lang0 contracts](2026-12-03-lang0-contracts.md).

For now, a global initializer may not depend on an imported constant, directly or through a
compile-time expression or call, even if its value is known. The same-unit initializer rule does
not require cross-unit dependency or cycle checking. Supporting cross-unit constant dependencies
would need a separate design; ordinary uses of imported constants remain distinct from initializers.

The initializer's resulting source type must match the global's declared type. Neither a constant
initializer nor a mutable initializer gains an implicit view, conversion, or new literal-typing
exception from the declaration. A source expression may explicitly produce the required type
where its own rules permit it. Exact type matching concerns type identity, not necessarily
identical type-name spelling if later alias rules establish that two names denote the same type.
This requirement does not make every value kind eligible for global lifetime.

### Worked same-unit initializer dependency graphs
Each row is a separate source-file unit. In this table only, `C(a) = b` abbreviates a constant
global `?*a*` initialized by the value of `?*b*`; `M(m) = a` abbreviates a mutable global
initialized by `?*a*`. Every declared or imported global has the same admitted 32-bit ordinal type;
bare `7` and `5` are representable ordinals. `I(ext)` means an explicitly imported constant,
known to have value `7` at its exporter, not a declaration owned by this unit. An edge `a → b`
means `a`'s initializer reads `b`, not an assignment or an execution order. The abbreviations
are graph notation, not new lang0 declaration syntax.

| Case | Declarations in one unit | Dependency edges | Check |
| --- | --- | --- | --- |
| G1 | `M(c) = b; C(b) = a; C(a) = 7` | `c → b → a` | Valid: later same-unit constant declarations resolve; all three initial values are `7`. |
| G2 | `C(a) = 7; C(b) = a; C(c) = a; M(d) = c` | `b → a; c → a; d → c` | Valid: shared constant dependency has no cycle; all four initial values are `7`. |
| G3 | `C(a) = 7; M(m) = a; C(c) = a` | `m → a; c → a` | Valid: a mutable may be initialized from the constant; it is not a constant dependency for others. |
| G4 | `C(a) = a` | `a → a` | Source error: a constant initializer depends on itself. |
| G5 | `C(a) = b; C(b) = a` | `a → b; b → a` | Source error: a two-constant dependency cycle, regardless of declaration order. |
| G6 | `C(a) = b; C(b) = a; C(ok) = 5; M(m) = ok` | `a → b → a; m → ok` | Source error: the independent valid component does not repair the cycle. |
| G7 | `M(m) = 7; C(a) = m` | `a → m` | Source error: an initializer cannot depend on a mutable global with a constant initial value. |
| G8 | `C(a) = 7; M(m) = a; M(n) = m` | `m → a; n → m` | Source error for `n`: the initialized mutable `m` cannot be used as an initializer dependency. |
| G9 | `I(ext); C(a) = ext` | `a → imported ext` | Source error: an imported constant is not an initializer dependency, even when its value is known. |
| G10 | `C(a) = missing` | `a → undeclared missing` | Source error: there is no same-unit declaration or permitted import to resolve the name. |

G1 has this concrete working source shape, written in reverse dependency order. The type name
is a descriptive placeholder rather than a finalized type-designator spelling:

```lisp
(global mutable <32-bit-ordinal-type> ?*c* ?*b*)
(global constant <32-bit-ordinal-type> ?*b* ?*a*)
(global constant <32-bit-ordinal-type> ?*a* 7)
```

The three initial values are available before a body in this unit begins; `?*c*` may change
after execution starts. These graphs do not authorize an arbitrary operation merely because
its inputs are known, introduce runtime initializer order, or require cross-unit cycle checks.
Each initializer separately needs a determined, compile-time-safe expression of its declared
source type, even when its same-unit constant dependency graph is acyclic.

An explicit `bit-view` of a compile-time-known value may supply an initializer if the
view's result has the declared source type. In particular, a known 32-bit ordinal may
be viewed as binary32 without performing floating-point arithmetic or altering its
bits. This does not make an imported constant eligible as an initializer dependency.

An eligible user-defined call with known arguments is evaluated automatically in an
initializer when its reached path has no runtime-mandatory operations or observable runtime
effects and yields a determined value. No separate evaluation-intent annotation is needed; the
function still declares its result contract. A call that cannot be fully resolved before execution
remains invalid here, even though it may run in an ordinary expression. A future explicit
declaration of intent is a separate topic.

The `global` examples use the settled qualifier → type → binding order, with `export`
before the qualifier when present. Their type placeholder is **not final type grammar**.
A `routine` requires a documentation string before the settled result-declaration form:

```lisp
(global constant <word-ordinal-type> ?*limit* 42)
(global mutable <word-ordinal-type> ?*count* 0)
(global export constant <word-ordinal-type> ?*next-limit* (+ ?*limit* 1))

(routine [step] "" (result <word-ordinal-type> 1) ()
  (bind ?*count* (addi ?*count* 1))
  ?*limit*)
```

The declarations belong at unit level, not inside `[step]`. The angle-bracketed type name is a
placeholder, not an approved type spelling. The example does not settle constant-expression
operators or all operand constraints of `addi`.

In another source-file unit, an unaliased import of that export uses the path of the
exporting source file and repeats its designation and type:

```lisp
(import (from "shared.l0") constant <word-ordinal-type> ?*next-limit*)
```

The example does not fix the filename of the exporting unit above or the base used to
resolve a path. Import aliases and physical cross-unit linkage remain separate questions.

## Reading and updating
Using a constant global yields its declared value on every use. It can supply a
compile-time-constant operand when its value satisfies that operand's existing contract. A `bind`
targeting a constant global is invalid, even if its proposed new value equals the original or the
write appears on a path that will not execute. This is a pre-execution source error, not a request
to turn the constant into storage.

Using a mutable global yields its current shared value. A `bind` targeting it evaluates the
right-hand side under the existing left-to-right effect rule, updates that same global binding, and
yields the assigned value as ordinary `bind` does. Subsequent uses, including in other bodies of the
same unit, observe the update in source execution order. Initializing it with a constant does not
make later uses compile-time constant: the value can change after execution begins. No body entry
re-runs its initializer or silently resets an earlier update.

A mutable global's declared source type remains fixed across updates. Each `bind` to it must
produce that same source type, without an implicit view, conversion, or reinterpretation; an
explicit source operation may produce the required type where supported. A mismatched assignment
is a source error even when the proposed value would fit or has the same machine footprint.
This invariant does not constrain the changing types of ordinary unannotated local bindings.
The same update and type rules apply to `bind` on an explicitly imported mutable global: it
updates the exporting unit's binding and is visible through every reference to that binding.
Ordinary mutable-global references read through Layer 0 `(read-cell <cell-identifier>)`,
and `bind` updates use `(write-cell <cell-identifier> <value-expression>)` beneath their
familiar expressions. The identifier directly names the logical cell, not an address
or arbitrary expression; `?*count*` may identify its mutable global cell in
`(read-cell ?*count*)` or `(write-cell ?*count* <value-expression>)`. These forms
do not create first-class cell references. The update checks the value against the
cell's fixed source type, changes the cell, and yields the value written. It is
distinct from `bind`, even though `bind` uses it for mutable globals.

An immediate `write-through` through a `bit-view` may also update such a mutable imported binding,
without retagging its declared type or creating a second imported copy. This update does
not require address-of-global or stable addressable backing. Write-through through a
binary32 view of a mutable 32-bit ordinal global accepts any bit pattern, including a
signaling NaN, and stores the bits as an ordinal without floating-point arithmetic.

A nested function's use of a global in the same unit does not, by itself, capture a parent body's
activation-local binding. Whether that function may be turned into a first-class value still depends
on the separate function-value rules.

A mutable global's compile-time-evaluated initial value is available before any executable body in
the unit begins running. No programmer-written initialization call, first-read check, or implicit
ordering between runtime initializer expressions is required. This is a source-visible readiness
guarantee, not a choice of data image, startup instructions, or loader. For a constant global, no
runtime mutation or particular physical allocation is implied.

The existing `ldconst` rule still applies where an operand requires a register-valued result from a
known constant: a constant global's value does not implicitly materialize a register for an EFA
`abase` or `index`. Conversely, a mutable global is not an acceptable compile-time-constant input
merely because it started with a known value. Global name and global value are distinct from an
address of any storage chosen by an implementation. Layer 0 `(address-of-global ?*count*)`
explicitly obtains a mutable global's address by naming its binding directly; its operand
must be a global-variable token, not an arbitrary expression. Lowering remains open. Ordinary
global references do not produce addresses. Taking a mutable global's address requires a stable,
addressable location for that binding throughout its unit instance; this does not require
unaddressed globals to use a particular physical layout. Constant globals are not eligible for
this operation and need not have storage.

An explicitly imported mutable global is also eligible for this address-of operation when its
exporting unit supplies stable addressable backing. The address identifies the exporting unit's
binding, not separate storage in the importing unit. Import/export linkage, address permissions,
and lowering remain open. The chosen lifetime is described below; this does not establish
address-of for local bindings or arbitrary variable storage.

An explicitly obtained address of a mutable global has a distinct source address type,
not a 32-bit ordinal. Its fixed result and return footprint is one 32-bit register; a
function declaring the address type and that footprint may return it in `g0`. It remains
usable for the originating unit instance's program-execution lifetime. Returning it
exposes access to that shared binding; it does not re-export its global name, make
ordinary global references address values, or make local bindings addressable.
The address type and ordinal type remain distinct even though both fit one register.

The explicit address result may directly supply EFA `abase`, including after being returned
from a function; no separate `ldconst` is required to provide its register value. EFA `index`
instead supplies a scaled numeric offset and does not accept an address-typed operand.
Ordinary integer and ordinal arithmetic does not accept address-typed operands. These
rules do not prescribe machine lowering or address-value permissions beyond the operations
established here.

A source-level machine store through an address obtained with `address-of-global` cannot update
that global under the present contract; such a store is invalid even if its value happens to match
the global's declared type. Updates use typed-cell operations, including ordinary `bind` and
supported immediate `write-through`, not a raw store that bypasses the declared type. This does
not prohibit a compiler from lowering a valid typed-cell update to machine instructions, nor
settle other address-based permissions.

Two address-typed values may be compared for equality, testing whether they identify the
same location without conversion to ordinals or exposing their numeric representation.
Layer 0 `(address-equal <left> <right>)` yields an ordinary numeric 1/0 word,
not a Boolean. Higher-layer Boolean use requires explicit conversion.
Ordering comparisons between addresses are unsupported for now. There is no designated
null address value. Address-to-ordinal and ordinal-to-address bitwise views are unsupported,
despite the matching 32-bit footprints; a need for either would require a further contract.
Subtracting addresses to obtain a `ptrdiff_t`-like distance is likewise unsupported for
now, pending a layout, unit, and provenance contract. Physical placement, linkage, remaining
permissions, and future address operations remain open.

Outside global initializers, an explicitly imported constant may supply `ldconst`
or an encoded EFA `offset` or `displacement` when its value resolves before the
required compilation/encoding point. Unresolved values have no runtime fallback
there. The EFA field must also satisfy its existing range and one-encoding-per-site
proof. These uses do not permit imported-constant initializer dependencies.

## Supported values and diagnostics
All defined fixed-width values are eligible for global bindings when their representations and
global lifetimes are established; there is no separate word-sized or scalar-only restriction.
Fixed width alone does not grant persistent storage or global lifetime to a transient machine
item. Existing exclusions remain: an effective-address item cannot be stored in a nonlocal/global
binding, and a non-function named-body reference cannot be held in one. CCR-provenance results
and wide register-lane groups still require their own representation and lifetime contracts.
First-class function values now have an opaque 32-bit one-register footprint, but global
lifetime and physical representation remain open; a global declaration does not establish
their eligibility. If a value kind is later defined as a stable, globally usable fixed-width
value, it falls under the same eligibility rule without a special numeric-only restriction.

The current `replace-lane` contract only targets existing body-local wide-value bindings, including
wide-valued routine parameters; it does not accept a global target even if that global is declared
mutable. This does not decide future eligibility of wide values in globals or their representation
and lifetime. Specifying wide values' global representation and lifetime is deferred for now;
fixed width alone does not establish their eligibility for persistent storage.

Declaration resolution, mutability, compile-time eligibility, and initializer cycles are checked
before the invalid source has effects. An undeclared global use or `bind` target, duplicate
declaration, import/local-global or import/import name collision, missing qualifier,
type, or initializer, import whose explicit source type or constant/mutable
designation disagrees with its export, mismatched initializer or assignment type,
write to a constant global, unsupported initializer, or unprovable initializer
value is rejected. A source-level machine store through an
`address-of-global` result to update its binding is also rejected.
A constant's source-level availability and a mutable global's pre-body readiness do not justify
fabricated values or hidden execution of a user expression.

## Layering and deferred work
Before global declarations can be implemented, Layer 0 must specify **typed persistent cells**
as the source-level capability for shared mutable state. A cell has a declared source value type
that remains fixed across updates and one logical identity for its program-execution lifetime.
Its initial value must be ready before any body in its unit begins running. Layer 0 needs
explicit contracts for cell creation and initialization. Cell reads use
`(read-cell <cell-identifier>)`; updates use
`(write-cell <cell-identifier> <value-expression>)`, distinct from `bind`.
The identifier names a logical cell directly. The read produces its current
declared-type value; the update checks and writes a value of that type, yielding
the value written. Cell creation, initialization, further effects, and lowering remain
open. Mutable global declarations and ordinary global reads and updates use this
typed-cell capability, not raw storage reservation plus loads and stores as their
source-level meaning. A constant global need not allocate a runtime cell.

Taking a mutable global's address with Layer 0 `address-of-global` requires stable
addressable backing for the cell throughout its unit instance. A cell's existence alone does
not produce an address value, and its ordinary reads and updates do not imply one. The
compiler/interpreter may implement cells using storage directives such as `space` or `word`
and machine loads and stores, but those implementation choices cannot supply missing
source-language semantics. No particular memory layout or loader is required by this choice.

The source file fixes translation-unit membership, with one instance per program execution
for now. The program boundary and the lower-layer realization of that lifetime, physical
placement or allocation, and import/export linkage remain to be specified. Runtime-computed
initializers require a separate explicit ordering and invocation design; they are not permitted here.
This initial contract assumes single-threaded access. Concurrent access, synchronization, and
atomicity require a separate future design; the `mutable` qualifier does not promise thread
safety. This design does not redefine how local bindings are introduced, how functions are called,
or how a body name identifies an entrance.
