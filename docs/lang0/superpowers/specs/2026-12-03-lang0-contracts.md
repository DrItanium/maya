# Lang0 contracts to settle
Status: Working reference for the language-design discussion; unresolved items are not approved
syntax. See [the discussion draft](2026-12-02-i960-structured-language-design.md) for context and
the [instruction and builtin reference](2026-12-10-lang0-instruction-and-builtin-reference.md) for a
provisional source-facing catalog.

## Parsing baseline
`cortex/tokenizer.clp` is the first pass. Later modules must classify forms by head and context;
operation arity alone cannot distinguish an operation, a binding, a body-bearing form, and a store.

The scanner and tokenizer recognize `~`, `&`, and `|` as `NOT_CONSTRAINT`, `AND_CONSTRAINT`, and
`OR_CONSTRAINT` connective-constraint tokens. They are currently unused as lang0 source constraints,
but could gain connective-constraint roles in the future. Layer 1 Boolean negation uses
`logical-not`; whether `~` can also spell it is a separate open question. No source placement,
combination, or meaning is established for these tokens, and this does not commit lang0 to a
pattern layer or make them ordinary infix operators. Recognition alone does not require current
lang0 source to accept them.

## 1. Binding versus operand
**Direction established:** A variable occurrence has a role determined by its enclosing form: the
target in `(bind ?x ...)` is a **binding** occurrence, which defines or updates `?x`; an occurrence
of `?x` as an expression operand is a **use** of its current value. The token itself does not
distinguish the two roles. `bind` changes the nearest visible variable's value, or introduces the
name in the nearest body-bearing scope if it is not already visible. A typed routine parameter
retains its declared restriction on every update. The compiler may describe a current value as
data, an address, or a group of lanes while generating code; this description need not exist at
runtime or remain the same after another `bind` to an ordinary local. Arithmetic operand positions
select the current data value directly; address and lane uses retain their separate contracts.

**Direction established for arithmetic operands:** An occurrence of `?x` in an arithmetic operand
position supplies its current data value without a separate data-value selector. The receiving
instruction's kind, width, and literal/register constraints still apply; this rule does not convert
a CCR value, an EFA item, an address-typed value, or a wide value into an ordinary word, or
materialize a constant in an EFA register field. Ordinary integer and ordinal arithmetic rejects
address-typed operands; a separate address operation or conversion would need its own contract.
Other operand positions and any additional selectors remain open. This does not reopen
`abase`, which already selects address use inside an effective-address form.

**Direction established:** Selecting a lane of a wide value yields that word's value, not an
updatable view or an alias that can be written through. This does not require a physical register
copy. Layer 0 `wide-value` constructs a fixed-width wide value from `(word <index> <expression>)`
fields without first performing a wide load. For example, `(wide-value (word 1 ?high) (word 0 ?low))`
supplies a two-word value. The number of supplied word fields determines the constructed value's
width in words; width is not a separate choice independent of those fields. Construction accepts
only two, three, or four word fields. Each supplied word explicitly identifies its zero-based lane;
its lane is not inferred from its position among the supplied words. For N supplied word fields,
the indices must be exactly 0 through N−1, each appearing once; they need not appear in numerical
order. Any provably compile-time-constant expression may supply an index if it resolves to the
required integer lane; literal spelling is not required. Runtime-dependent indices are invalid so
the compiler can respect the wide register group's placement and alignment constraints. This
requirement does not make the supplied word expressions compile-time constants. Their runtime code
is generated and executed in written field order, including when the lane indices are 0, 3, 1, 2,
not numerical lane order. A constructed wide value is accepted wherever a wide value of the same
width and source type is accepted, including as the value operand of a compatible wide store;
its origin does not restrict its consumers. Each word expression must produce a 32-bit integer
or 32-bit ordinal. Its bit pattern fills its selected lane without numeric conversion. For N
fields, `wide-value` produces one ordinal of width N × 32 bits (64, 96, or 128 bits); it does not
produce a kind-neutral word group or infer a signed type from any field. This does not settle
the source types produced by unrelated wide loads or instructions, or equate fixed-width wide
values with general multifields.

**Worked `wide-value` construction checks:** Each row lists the fields inside one
`(wide-value ...)` in written order, not a new shorthand source form. Assume `?a`, `?b`, `?c`,
`?d`, `?high`, and `?low` yield valid 32-bit integer or ordinal words. An imported constant
`?*slot*` is eligible as an index only when it resolves before the static proof; `?dynamic`
is runtime-dependent. These checks concern construction, not the source types of unrelated
wide instructions or the machine sequence used to assemble the result.

| Case | Word fields in written order | Construction check |
| --- | --- | --- |
| W1 | `(word 1 ?high) (word 0 ?low)` | Accept: two fields cover lanes 0–1; produce a 64-bit ordinal with `?high` in lane 1 and `?low` in lane 0. |
| W2 | `(word 2 -1) (word 0 ?a) (word 1 ?b)` | Accept: a 32-bit integer word supplies lane 2's bits; the three-field result is a 96-bit ordinal, not a signed 96-bit value. |
| W3 | `(word 0 ?a) (word 3 ?d) (word 1 ?b) (word 2 ?c)` | Accept: four fields cover lanes 0–3; produce a 128-bit ordinal. Word expressions execute in written field order 0, 3, 1, 2, not lane order. |
| W4 | `(word 0 ?a)` | Error: one word field is not a supported construction width. |
| W5 | `(word 0 ?a) (word 1 ?b) (word 2 ?c) (word 3 ?d) (word 4 ?high)` | Error: five word fields are not supported. |
| W6 | `(word 0 ?a) (word 0 ?b)` | Error: duplicate lane 0 leaves lane 1 absent; two fields do not imply positional assignment. |
| W7 | `(word 0 ?a) (word 1 ?b) (word 3 ?c)` | Error: three fields require lanes 0–2; lane 3 is out of range and lane 2 is missing. |
| W8 | `(word ?dynamic ?a) (word 1 ?b)` with `?dynamic` known only at runtime | Error: even a runtime value of 0 cannot supply a compile-time-constant index. |
| W9 | `(word ?*slot* ?a) (word 1 ?b)` with imported `?*slot*` resolved to 0 | Accept: the two resolved indices cover 0–1 and produce a 64-bit ordinal. |
| W10 | As W9, but imported `?*slot*` is unresolved | Error: there is no runtime fallback for a construction index. |
| W11 | `(word 0 1.5) (word 1 ?b)` | Error: bare `1.5` is binary64, not a 32-bit integer or ordinal word expression. |

The word-expression runtime code for a valid construction follows the written order even when
those expressions are pure. Static lane indices emit no runtime code; neither the field order
nor an integer-valued word changes the constructed ordinal source type.

**Direction established for wide values and multifields:** A fixed-width wide value is not a
multifield. `?words` and `$?words` refer to the same binding; neither spelling changes the kind of
its current value or performs a conversion. `(bind $?words (ldq ...))` may bind a wide result, but
the `$?words` spelling does not make it a multifield. A consumer requiring a multifield cannot
accept that wide value through either spelling without a separately specified explicit conversion.
Conversely, a multifield does not become a supported-width wide value by changing its variable
spelling. Explicit wide-to-multifield and multifield-to-wide-ordinal conversions are both
deferred; this does not decide other conversion directions. If either is supported later, it
uses target-first `(convert <target-type> <value-expression>)` under its own contract.

The distinct proposal to view a register group as a list of elements accessible through
load/store-like operations is deferred; it establishes neither a multifield conversion nor a
memory-access contract.

**Direction established for ordinary wide-group `lane`:** `(lane <lane-index> <wide-result>)` reads
one word from its evaluated wide-value operand, which need not be a binding target. At each static
`lane` site, that operand must have one provable supported width N on every reachable path when its
value is produced, after its nested effects. An ordinary local binding may hold other widths
elsewhere, but a parameter's declared fixed wide width cannot change. Multiple possible widths at
this read are invalid even when the index fits each. The index must resolve to a zero-based integer
from 0 through N−1 through a provably compile-time-constant expression; a runtime-dependent index
is invalid. This does not impose `replace-lane`'s body-local target restriction on a read.
`addc`/`subc` have separate source-level projections, not ordinary two-word groups: lane 0 is a
word and lane 1 is an unmaterialized CCR value requiring live state. Each static `lane` site must
have one provable interpretation on every reachable path: ordinary wide-group word selection or an
`addc`/`subc` result projection. Mixing these at a site is invalid even when the index is legal for
both: lane 1 of the latter yields a CCR value rather than a word.
Different `addc`/`subc` executions may reach one site if its special projection is valid on each
path, including lane 1's CCR-liveness proof.

**Worked ordinary `lane` read checks:** Each row concerns one static read unless it explicitly
names separate sites. `<three-word-wide-value>` describes an already valid ordinary wide-group
value, not a new source form. Assume word fields and other operands are valid,
each described path reaches the read, and an `addc` result has a valid live input CCR dependency.
The check concerns the read site; independent binding diagnostics and other operation contracts
still apply.

| Case | Operand and index at the read | Check |
| --- | --- | --- |
| L1 | `(lane 1 (wide-value (word 1 ?high) (word 0 ?low)))` | Accept: the direct expression has width two; lane 1 selects the word supplied by `?high`, not the second field's position. |
| L2 | `?words` holds a two-word ordinary group on either reaching path; `(lane 1 ?words)` | Accept: producers may differ, but the width and ordinary-group interpretation agree at this site. |
| L3 | `?words` holds a two-word ordinary group on one path and a three-word ordinary group on another; `(lane 1 ?words)` | Error at `lane`: index 1 fits both, but this site has no single provable width. |
| L4 | One `(lane 1 ?words)` site follows a two-word assignment; another follows a three-word reassignment | Accept at both separate sites if each has one proven width; the local need not retain one width for its lifetime. |
| L5 | `?words` holds two words before `(lane 2 (progn (bind ?words <three-word-wide-value>) ?words))` | Accept: the nested update finishes before the operand is read, leaving a known three-word group at this site. |
| L6 | `?words` has proven width two; `(lane 2 ?words)` | Error at `lane`: valid indices are 0 and 1. |
| L7 | `?words` has proven width two; `(lane ?index ?words)` with runtime-dependent `?index` | Error at `lane`: an eventual in-range runtime value is not a provable compile-time-constant index. |
| L8 | `?words` has proven width two; `(lane ?*slot* ?words)` with imported constant `?*slot*` resolved to 1 | Accept: the imported constant resolves before the static index proof. |
| L9 | As L8, but imported `?*slot*` is unresolved | Error at `lane`: the index has no runtime fallback. |
| L10 | `?mixed` may hold a two-word ordinary group or an `addc` result; `(lane 0 ?mixed)` | Error at `lane`: even though both projections yield a word, this site mixes ordinary-group and `addc` interpretations. |

The width check applies after evaluating the operand and its nested effects, not to an earlier
snapshot of a mutable local. The special `addc`/`subc` interpretation has its separate component
and live-CCR rules; these rows neither turn it into an ordinary two-word group nor define a
runtime width or kind dispatch for `lane`.

**Direction established:** `(replace-lane ?target <lane-index> <word-expression>)` replaces one
selected word lane of an existing two-, three-, or four-word wide value held in a binding. It
updates that binding's current wide value rather than producing a distinct wide value, preserving
its width and the other lanes' word values. The operation yields the updated wide value, like
`bind`, rather than computing an unrelated replacement value. Its target is a direct
variable occurrence naming an existing wide-value binding, not an arbitrary wide-value expression
or an implicit new binding. The binding must be local to a body, including a visible enclosing
body. A routine parameter holding a wide value of a supported width is a valid target; the binding
need not have been introduced by `bind`. Replacing its lane updates the callee's parameter binding,
not the caller's binding. The updated value may be returned for the caller to bind explicitly;
`replace-lane` does not itself propagate the binding update across the call. A nonlocal/global
binding cannot be a `replace-lane` target under the present contract. The target occurrence is a
binding, not an expression-operand use. Operands occur in this order: binding target, lane index,
replacement word expression. The bound value may come from any producer, including a load or
construction. An ordinary local binding may hold different widths at different points; a
parameter's declared fixed wide width is invariant. Each static `replace-lane` site must still
have one provable supported width N for the value it updates on every reachable path. This proof
concerns the binding after the word expression and its nested effects finish, not a snapshot from
before them. A site with multiple possible widths is invalid even if the selected index fits every
width; separate sites with known widths remain possible. No runtime width tracking is introduced
by this rule. For the site's proven width N, the index must be a zero-based integer from 0 through
N−1, supplied by any provably compile-time-constant expression. A runtime-dependent index is
invalid. The replacement word need not be constant, as with construction. Its expression and
nested effects finish before updating the target binding. A read of that binding within the
expression precedes this `replace-lane` update. For example,
`(replace-lane ?words 1 (lane 0 ?words))` reads lane 0 before lane 1 is replaced.
Replacement selects one lane; construction instead supplies every lane. If a nested expression
updates the same binding, the outer `replace-lane` uses its current value. It preserves nested
changes to other lanes rather than restoring a snapshot from before the expression. This is
separate from read-only `lane` projection and does not prescribe physical register allocation or
an instruction sequence.

**Worked `replace-lane` update checks:** Each row describes one static update site, not a
complete routine. Unless stated otherwise, `?words` is an existing ordinary body-local binding
holding a two-word wide value, and `?new` and `?other` are valid 32-bit integer or ordinal word
values. `<three-word-value>` describes an already valid three-word wide value, not a new source
form. The checks concern `replace-lane` validity and its binding result; unrelated diagnostics
and the lowering of a valid update remain separate.

| Case | Target, index, and replacement expression | Update check |
| --- | --- | --- |
| P1 | `(replace-lane ?words 1 ?new)` | Accept: update lane 1, retain lane 0 and width two, and yield the updated wide value. |
| P2 | `?words` is a three-word wide-valued routine parameter; `(replace-lane ?words 2 ?new)` | Accept: update the callee's parameter binding without changing the caller's binding. |
| P3 | `?fresh` has no existing binding; `(replace-lane ?fresh 0 ?new)` | Error at the target: replacement does not introduce a binding. |
| P4 | `(replace-lane (progn ?words) 1 ?new)` | Error at the target: an expression yielding the wide value is not a direct binding target. |
| P5 | `(replace-lane ?*words* 1 ?new)` with a proposed mutable-global target | Error at the target: the present rule excludes globals, independently of any future wide-global eligibility. |
| P6 | `?words` may hold two or three words on reaching paths; `(replace-lane ?words 1 ?new)` | Error at this site: index 1 fits both, but the binding has no single provable width. |
| P7 | `?words` has width three; `(replace-lane ?words 3 ?new)` | Error at the index: valid lanes are 0–2. |
| P8 | `(replace-lane ?words ?index ?new)` with runtime-dependent `?index` | Error at the index: a runtime in-range value cannot replace a static proof. |
| P9 | `(replace-lane ?words ?*slot* ?new)` with imported constant `?*slot*` resolved to 1 | Accept: the statically resolved index selects lane 1. |
| P10 | As P9, but imported `?*slot*` is unresolved | Error at the index: there is no runtime fallback. |
| P11 | `(replace-lane ?words 1 (lane 0 ?words))` | Accept: read the original lane 0 before updating lane 1; lane 0 stays unchanged. |
| P12 | `(replace-lane ?words 1 (progn (replace-lane ?words 0 ?other) ?new))` | Accept: inner update sets lane 0 first; outer update sets lane 1 on that current value, preserving `?other` in lane 0. |
| P13 | `(replace-lane ?words 2 (progn (bind ?words <three-word-value>) ?new))` | Accept: the ordinary local becomes width three before the outer update; update its then-current lane 2 and preserve its other two new lanes. |

P13 does not extend to a parameter whose declared wide width is fixed: an incompatible
intervening `bind` to that parameter remains an error at the assignment. At every update site,
the width proof concerns the value after evaluating the replacement word and its nested effects,
not a snapshot taken before those effects. Reading `lane` does not itself provide a writable
alias or change the target-binding requirement.

An explicitly imported constant may supply a wide-value lane index for construction, ordinary
`lane`, or `replace-lane` when resolved before the required compile-time proof. It must resolve
to the required zero-based integer at that static site; an unresolved import has no runtime
fallback. This does not make EFA `index` scale an expression or allow imported constants in
global initializers.

**Direction established for non-function body references:** A reference to a named non-function body
may be held in a local variable but cannot escape the lexical scope that owns the body's name. A
bind to an outer local, a return, or another propagation that would carry the reference beyond that
scope is a source error at the propagation site, even if the reference is never used as a branch
destination. Moving a reference to an active enclosing body into an enclosing local remains valid
when the body's name stays in scope there; any later branch must still prove one eligible active
target. This does not restrict eligible first-class function values under their separate contract.

**Direction established for MEM-format arguments:** In an `(effective-address ...)` form,
`(abase ?x)` already selects `?x`'s current result for use as an address when that result is
register-valued. An additional `(address-value ?x)` wrapper is not needed there. This is not an
address-of-storage operation: `?x` need not have an addressable location. An explicitly obtained
address-of-global result supplies `abase` directly with its distinct address type and one-register
result, without `ldconst`; ordinary global references still do not produce addresses. An `index`
field accepts a register-valued numeric offset, not an address-typed value. A constant-valued
result requires an explicit `ldconst` pseudo-instruction to supply either register field, whether
the constant is a literal, a folded expression, or the current value of a compile-time-constant
binding; naming the constant with `bind` does not implicitly materialize it. This does not apply
to the special `(abase ip)` mode. EFA `index` scale remains a required written literal of
1, 2, 4, 8, or 16, not a constant expression, including an imported constant; it needs no
`ldconst`. The `offset` and `displacement` fields require static constants, but may
obtain them from compile-time-constant bindings or eligible calls with known arguments (for example
`(+ 8 4)`); runtime-dependent expressions are invalid in those fields, and the resolved constant
must fit the selected field's range. For instance, after `(bind ?p 4096)`, `(displacement ?p)` is
valid but `(offset ?p)` is out of range, while `(abase ?p)` requires `(abase (ldconst ?p))`
instead. Outside global initializers, an explicitly imported constant may supply an `offset`
or `displacement` when resolved before encoding, subject to the same range and
one-encoding-per-instruction-site proof; unresolved imports have no runtime fallback. See the
[EFA draft](2026-12-05-lang0-mem-format-effective-address-arguments.md) for field combinations and
ranges. Earlier illustrative `(address-value ...)` examples do not establish a requirement for that
selector inside EFA.

**Direction established for lang0 `ldconst`:** `(ldconst <constant-expression>)` takes one
compile-time-constant source operand and produces a usable register-valued result. A literal, a
classified compile-time expression, or a binding known to be constant may supply its operand. Unlike
the assembler pseudo-instruction's `src, dest` operands, lang0 does not expose a destination operand
here: the compiler chooses the register and lowering sequence. Outside global initializers, an
explicitly imported constant is eligible when resolved before execution; an unresolved import
cannot defer this operand to runtime. A typed binary32 or binary64 constant, including a
signaling NaN built by an explicit same-width ordinal-to-floating `bit-view`, is eligible.
The resulting value retains the input's type and exact bits; `ldconst` neither quiets a
signaling NaN nor performs floating arithmetic, numeric conversion, or a floating-flag
update. A reached `ldconst` remains explicit runtime work even when its operand is known.
This does not add a signaling-NaN source symbol, implicit reinterpretation, a floating
bit-pattern literal, or extended-real bit-pattern construction. Type-designator spelling,
the remaining constant domain, symbol handling, and machine lowering remain open.

**Direction established for staged evaluation:** Evaluate eligible known portions of ordinary
expressions during compilation and leave unresolved portions for runtime, rather than requiring
an entire ordinary expression to be constant or deferring all of it. A user-defined function call
with known arguments is evaluated at compile time automatically when the compiler can resolve
its reached path entirely to a determined result using eligible operations, without a reached
runtime-mandatory operation or observable runtime effect. Eligibility is decided per call and
reached path: an instruction in an unselected path does not alone disqualify the call. A separate
evaluation-intent annotation is not required for this rule; every function still needs its
explicit result declaration. A future declaration of intent and other features are separate
design topics, with no syntax or semantics chosen here.

Global initializers use an explicitly defined set of compile-time-safe operations.
Known inputs alone do not make an operation eligible for a global initializer;
previously accepted views and eligible user-defined calls retain their own requirements.
The complete set, including which arithmetic operations qualify, remains to be specified.

Known inputs alone do not remove a reached explicit Layer 0 instruction, including `ldconst`,
register-only arithmetic, loads, or stores. EFA `abase` and `index` computations likewise remain
runtime work even with known inputs. An ordinary call that cannot be fully evaluated may still
have eligible known portions evaluated during compilation, with the rest left for runtime; it is
not rejected merely for needing runtime work. Compile-time-only positions still require a fully
resolved value before execution: global initializers, `ldconst` operands, encoded EFA `offset`
and `displacement` fields, and wide-value lane indices have no runtime fallback. Which individual
operations are eligible, and the full effect and evaluation contract, remain to be specified.

**Provisional direction for partially known calls:** When some arguments to a user-defined call
are known and others are runtime-dependent, specialize eligible known portions of the callee's
work for that call site and leave unresolved work for runtime. This does not elide reached explicit
Layer 0 instructions, EFA register-field computations, or observable effects, and does not make an
unresolved result valid in a compile-time-only position. Beyond the shared explicit call shape
below, parameter binding and call-opcode selection are established, but specialization and detailed
lowering are not; revisit this direction after the remaining call contracts are documented. It may
change in that design, rather than establishing a final specialization mechanism now.

**Direction established for EFA results:** `(effective-address ...)` produces a conceptual item
describing the address calculation that an i960 MEM instruction performs when it executes, not an
already computed numeric address. The item may be bound to a local variable and reused within the
current routine as a MEM-format form's effective-address argument; binding it evaluates its ordinary
register-field expressions once in written order and captures their results without performing a
memory read or computing the final address. Later uses do not rerun those expressions, even if their
source variables have changed. The special `(abase ip)` instead retains an instruction-relative
base: the same bound IP-relative item computes from each consuming instruction's IP, not the IP at
the bind. Passing an EFA item as a function-call argument, returning it from a routine, or storing
it in a nonlocal/global binding is not supported until its representation and lifetime are
specified.

**Direction established for encoded EFA fields:** A single MEM instruction site has one
addressing-mode encoding and one value for each encoded immediate field on every reachable path. A
compile-time-constant binding may supply `offset` or `displacement` only when the compiler can
establish the same in-range integer on all such paths; two different values cannot be selected at
runtime, even if both fit. This also applies when a bound EFA item may differ across paths in its
mode or encoded fields before one consumer. Separate MEM instructions on different control paths may
encode different values.

**Direction established for EFA warnings:** A legal zero `offset` or `displacement` with an ordinary
`abase` warns at each static MEM instruction site that consumes the EFA, whether the EFA is inline
or locally bound. An unused EFA binding does not warn; an `ip`-relative zero displacement does not
warn. The warning does not change the selected mode or make the source invalid.

**Deferred:** No general address-value selector has a specified use outside EFA at present. A
future operation that converts a symbol or named body to a machine address would require its own
rules for resolution, representation, and validity; this discussion does not add one or make a body
reference a raw address. Layer 0 `(address-of-global ?*name*)` takes a direct global-variable token
to obtain a mutable global's address, not an arbitrary expression. This requires stable addressable
backing when used; constants are not eligible. Lowering remains open, but the result-type and
return-footprint rules are established.

An explicitly imported mutable global is also eligible when the exporter supplies stable
addressable backing: the address identifies that exporting unit's binding, not a copy. Its
remaining permissions and cross-unit lowering remain open. A source-level machine store through
an `address-of-global` result cannot update that global for now; typed-cell operations must
perform the update. The explicit result has a distinct address source type, not an ordinal,
and a fixed one-register, 32-bit footprint; a function declaring that type and footprint may
return it in `g0`. It remains valid for the originating unit instance's program-execution
lifetime and exposes access to the shared binding without re-exporting the global's name.
Two address values may be tested for equality by location without conversion to ordinals.
Layer 0 `(address-equal <left> <right>)` yields an ordinary numeric 1/0 word,
not a Boolean. Higher-layer Boolean use requires explicit conversion.
Address ordering and subtraction are unsupported for now.
No designated null address value exists. Despite their equal footprint, address and ordinal
do not permit bitwise views in either direction without a further contract. Ordinary integer
and ordinal arithmetic does not accept addresses. Ordinary global references are not storage
addresses. Address-of for other variable storage, other selector spellings, and the lowering of
`wide-value` remain open. Future address subtraction would require a separate layout, unit, and
provenance contract.

The lowering of `replace-lane` remains open. The complete set and classification of
compile-time-safe expressions remain open, not a literal-only restriction for construction or
replacement indices. Wider constructions may be added later; they are not supported by the present
two-, three-, and four-word rule.

## 2. Observable order
**Direction established:** Observable effects of body forms and child expressions occur in source
order, left-to-right, including effects nested inside operands. The rule applies recursively: a
child expression's effects occur before proceeding to the next child and before the enclosing
operation's own effect. An interpreter and a native compiler must agree. Generally this is a
semantic ordering rule, not a required i960 instruction schedule; the compiler may rearrange pure
computations without changing the observable effect order. Call arguments are an exception: the
compiler lays out remaining runtime argument-expression code in written expression order, not
register order, even with explicit placement. `wide-value` fields are another exception:
the compiler generates and executes runtime code for their word expressions in written field
order, even for pure expressions, independently of numerical lane order. Compile-time lane
indices emit no runtime computation of their own. EFA fields are another deliberate exception:
the compiler emits runtime computations for `abase` and `index` expressions in written field order,
including pure computations and those with known inputs, so their source order also controls code
generation. Eligible known portions of ordinary expressions may be evaluated during compilation,
but this does not remove reached explicit Layer 0 instructions or these EFA runtime computations.
Static fields contribute no runtime computation of their own. A bound EFA captures its ordinary
register-field results in that order at the bind; later uses do not recompute them.

**Direction established for layer-0 memory operations:** On a reached path, each explicit load and
store must perform its memory access even when its result is unused: the address may designate
memory-mapped I/O. A load waits for the bus interface to supply its value. An interpreter or
compiler cannot remove either operation merely because no later form consumes its result. Their
place among other observable effects follows the source-order rule above; this does not rely on a
generic load/store fault.

**Direction established for unused load results:** Warn at an explicit word or wide load's source
site if its result is ignored without directly wrapping that load in `discard`. The direct discard
acknowledges the unused value and suppresses this warning, not the memory access. If a local `bind`
assigns the load result, warn at the `bind` site instead when that assigned value is provably never
read on any reachable path before overwrite or scope exit. A later read of a different value of the
same variable does not count; a read on any reachable path before overwrite prevents the warning.
Consuming `bind`'s yielded result uses the load result but does not read the local binding, so the
binding may still warn even when its result is discarded explicitly. Diagnose the bound case only
at `bind`, not again at the load. Neither warning removes the load, delays or omits its memory
access, or changes the effects of its address expression. Reading any part of a wide result counts
as using that load result; the warning does not require every lane to be read.

**Direction established for unused store-result bindings:** A standalone word or wide store does
not warn merely because its returned input value is ignored; its memory effect is sufficient reason
to write it as a standalone form. If a local `bind` assigns the store's returned value, warn at
`bind` when that assigned value is provably never read on any reachable path before overwrite or
scope exit. A later read of another assigned value does not count; reading it on any reachable path
prevents the warning. Consuming or returning `bind`'s yielded result does not read the local, so
the binding may still warn. This is an unused-binding warning, not a warning at the store site or
permission to remove its memory effect or operand effects. A store that is itself a routine's final
form returns the supplied value without an unused-binding warning.

**Direction established for explicit register-only arithmetic:** A source form directly
representing a register-only arithmetic instruction still emits that instruction on a reached path
even if its result is unused and it otherwise has no observable effect. Warn at the static source
site when all of that instruction's outputs are ignored and it has no other required effect, unless
`discard` directly acknowledges its result. For `addi` and `addo`, this includes an ignored numeric
result; for an instruction that also produces CCR provenance, consuming that provenance is a use of
an output. The warning does not invalidate the form or permit omission of the instruction or its
operand computations. This preservation requirement is distinct from the rule allowing pure
computations to be rearranged without changing observable effect order. It does not change the
separate error for an unused CCR-only comparison or settle the effects and result contracts of
instructions not yet specified in lang0.

**Direction established for a bound arithmetic result:** If a local `bind` stores the result of an
explicit register-only arithmetic instruction, warn at that binding site when the assigned value
is provably never read on any reachable path before its next overwrite or the end of its scope.
This includes a variable never read at all and an earlier arithmetic assignment overwritten
before a later value of the same variable is read. If any reachable path reads that assigned value
first, do not issue this warning for the assignment. A read of its word or live CCR provenance
counts as a use. `bind` itself yields the assigned result: consuming that yielded result does not
read the local, so the binding can still warn, but the arithmetic output is not unused. Diagnose
the bound case at `bind`, not again at the arithmetic site for the same value. The instruction and
its operand effects still execute; a warning does not establish that an enclosing block is
effect-free. This rule does not classify a mutable global as unused merely because the current
body does not read it.

**Direction established for other ordinary local assignments:** Apply the same never-read-local
warning to any ordinary value assigned by a body-local `bind`, regardless of its producer, including
literals and call results. Warn at the `bind` when no reachable path reads that assigned value before
overwrite or scope exit; a read on any reachable path prevents that assignment's warning. Consuming
or directly discarding `bind`'s yielded value does not itself read the binding. This remains a
warning, never permission to omit the operand's effects or a reached explicit instruction. It does
not apply to global updates or replace the existing error for an unused CCR-only comparison; the
existing no-warning rule for an unused EFA binding remains. A standalone store still has no
discarded-result warning.

**Direction established for unread incoming parameters:** For a function with an available body,
warn at a parameter's declaration when its incoming argument value is never read on any reachable
path before that binding is overwritten or the function exits. A read on any reachable path before
overwrite prevents this warning; reading only a later assigned value does not. Calls still evaluate
every argument, and this warning never removes argument or body effects. An external declaration
without a body is exempt. Subsequent `bind` assignments to the parameter remain subject to their
own use and type rules; this warning concerns the incoming value.

**Worked unused-result and unread-binding sites:** Each row is a separate eager `progn` used for
effects; its final empty `(progn)` or `discard` makes the enclosing result `void`. The forms
`ld`, `ldq`, `st`, `addo`, and `cmpo` are working instruction illustrations rather than a
complete operand grammar. Assume `<EFA>` is a legal memory operand, `?base` is eligible for
`abase`, and other named operands have the required values and types. "None" means no
unused-result or never-read-binding diagnostic for the forms shown, not an exemption from
unrelated checks. A warned or discarded explicit instruction still executes when reached.

| Case | Ordered effect-only body | Diagnostic site and reason |
| --- | --- | --- |
| L1 | `(progn (ld <EFA>) (progn))` | Warn at `ld`: its unbound result is ignored; the memory access remains. |
| L2 | `(progn (discard (ld <EFA>)))` | None: direct `discard` acknowledges the load result, not its memory effect. |
| L3 | `(progn (bind ?x (ld <EFA>)) (progn))` | Warn at `bind`, not `ld`: the assigned local value is never read. |
| L4 | `(progn (discard (bind ?x (ld <EFA>))))` | Warn at `bind`, not `ld`: consuming `bind`'s result does not read `?x`. |
| L5 | `(progn (bind ?x (ld <EFA>)) (bind ?x 2) (discard ?x))` | Warn only at the first `bind`: the later read uses the replacement value, not the loaded one. |
| L6 | `(progn (bind $?words (ldq <EFA>)) (discard (lane 2 $?words)))` | None: reading one valid lane reads the bound value and uses the wide load result. |
| S1 | `(progn (st ?value <EFA>) (progn))` | None: a standalone store needs no result consumer and still performs its memory effect. |
| S2 | `(progn (bind ?x (st ?value <EFA>)) (progn))` | Warn at `bind`, not `st`: the returned store input is assigned but never read. |
| A1 | `(progn (addo ?left ?right) (progn))` | Warn at `addo`: all its outputs are ignored; the instruction remains emitted. |
| A2 | `(progn (discard (addo ?left ?right)))` | None: direct `discard` acknowledges the arithmetic result without removing the instruction. |
| A3 | `(progn (bind ?x (addo ?left ?right)) (progn))` | Warn at `bind`, not `addo`: the assigned result is unread. |
| B1 | `(progn (bind ?x 7) (progn))` | Warn at `bind`: the never-read rule also applies to ordinary local literals. |
| E1 | `(progn (bind ?address (effective-address (abase ?base))) (progn))` | No never-read warning: the existing bound-EFA exception applies. |
| C1 | `(progn (cmpo ?left ?right) (progn))` | Source error, not an unused-result warning: the CCR-only compare has no meaningful consumer. |

The incoming parameter has a different warning site. With a declared 32-bit ordinal result and
a parameter `(?p <32-bit-ordinal-type>)`, a body with `(bind ?p 7)` followed by final `?p`
reads the replacement but never the incoming value: warn at the parameter declaration, not at the
replacing `bind`. A body ending directly in `?p` reads the incoming value and prevents that
warning. A bodyless `extern-routine` with the same parameter declaration is exempt.
These examples do not establish a concrete type-designator spelling or an additional warning
for a discarded `bind` result; other source errors remain independent.

**Still to settle:** Which other operations are observable in detail (including device accesses),
and how the compiler represents the necessary dependencies when addresses may alias. Device
protocols and bus-error behavior are not specified by the unused-load rule.

## 3. Results of forms
**Direction established:** `bind` yields the value it assigns, so it can participate in an enclosing
expression. Single-word and wide stores perform their memory effect and yield the value supplied to
them, allowing the value chain to continue or a routine to return that value when a store is its
final form. This result is the input value, not a readback or guarantee about a later load. An `if`
owns a lexical scope covering its condition and both branch bodies: a name first bound in the
condition is visible to either branch but not after the `if` ends. Binding an already visible outer
name updates that outer variable, which remains visible afterward. A routine returns the value of
its final form when that form produces a value; if its final form is `void` or its body is empty, it
has no return value. The EFA-item boundary is an explicit exception: a final form yielding an EFA
item cannot return that item from the routine. `TRUE` and `FALSE` are reserved for values of a
distinct Boolean type, not ordinary symbol values. `FALSE` is not a general fallback for missing
routine results or `void` forms.

**Direction established for `write-through`:** A target-first write through an immediately used
view of a mutable location yields the value supplied for writing, not `void` or a readback of
the original location. It does not retag that location or create a persistent writable alias.

**Direction established for bare numeric literals:** An ordinary bare integral literal defaults
to a word-width type: values of zero or greater are 32-bit ordinal, and negative values are
32-bit integer. Integral `-0` is accepted as value zero, defaults to a 32-bit ordinal, and has no
distinct integral negative-zero value. A different type or width must be explicit where supported;
an ordinary consumer does not silently widen an unrepresentable literal. Explicitly typed
integral literals use `(integral-literal <source-type> <bare-integral-literal>)`, with
the type first, rather than suffixes or a general ascription. Initial supported types
are 32-, 64-, 96-, and 128-bit ordinals and a 32-bit integer; concrete type spellings
remain open. The explicit wrapper permits a representable nonnegative literal
to use the 32-bit integer type, as in
`(integral-literal <32-bit-integer-type> 7)` with a placeholder type spelling.
Bare defaults and their category-preserving direct-final exception remain unchanged.
The scanner distinguishes floating-point literals from integral literals,
regardless of sign. An ordinary bare floating-point literal defaults to a
64-bit IEEE 754 binary64 source value, not an ordinal or integer. An explicitly
selected 32-bit floating-point value
uses IEEE 754 binary32. Explicitly selected `extended real` uses the Intel 80-bit extended
floating-point format. A directly final bare floating-point literal retains its binary64
type; its function's result declaration does not choose another width, even when the value
would fit. The Layer 0 `float-format` form chooses binary32, binary64, or extended
real for finite decimal text before rounding, not by converting a binary64
result. The same form selects the format of a designated infinity or quiet-NaN symbol,
constructing its source value directly rather than converting the binary64 default.
Explicit binary64 selection for either kind of source has the same value and source
type as the bare default, not a conversion. A higher-layer `binary32` wrapper expands
`(binary32 1.5)` to `(float-format binary32 1.5)` before rounding. The higher-layer
`binary64` and `extended-real` wrappers likewise select their format before rounding;
`(extended-real 1.5)` expands to `(float-format extended-real 1.5)`. The Layer 0
extended-real selector is `extended-real`; the binary64 selector is `binary64`, as
in `(float-format binary64 1.5)`. Exact higher-layer wrapper placement remains open.
Every `float-format` form puts its selector before the decimal literal or
designated special-value symbol.
Decimal floating-point literal text rounds directly to the nearest value in its selected
binary64, binary32, or Intel 80-bit extended format, breaking exact ties toward an even
significand independently of the runtime rounding mode. Source rounding to another
explicitly selected format must not double-round through binary64.

An explicit runtime conversion between floating-point formats instead rounds using the
active i960 AC rounding mode at conversion time. Each directed source/target format
pair requires its own contract; not all pairs are implicitly supported. Finite
binary32-to-binary64 conversion yields the exact numerical value, including for
subnormals, without newly setting floating-status flags. Compiled and interpreted
lang0 ensure i960 floating normalizing mode and all five floating-exception masks
are enabled for this operation, even if they were clear at program entry; the exact
lowering remains open.
This does not settle the `convert` target-type spelling. Lang0 inherits the active AC
rounding mode at program entry; enabling floating normalizing mode and all five
floating-exception masks preserves it. A source operation for changing rounding is deferred.
A supported floating-format conversion of positive or negative zero preserves its sign;
a supported conversion of positive or negative infinity yields infinity with the same
sign in the target format. Binary32-to-binary64 conversion of a quiet NaN preserves
its fraction bits at corresponding significance and appends 29 zero low-order
fraction bits, retaining its quiet bit, payload, and sign. A binary32 signaling NaN
is quieted by conversion and sets the floating invalid-operation flag under the
established mask rather than faulting. Its fraction bits retain corresponding
significance, the binary64 quiet bit is set, and 29 zero low-order fraction bits
are appended; its sign is preserved. Arithmetic NaN result signs remain
unspecified. Other exceptional effects and other pairs' payload rules remain open.
Finite runtime values too large for the destination or rounding from nonzero
to zero have deferred instruction-specific result and flag details; maskable
floating exceptions take the hardware's masked path rather than faulting.
Source-decimal overflow and underflow errors do not apply to conversions.
Target-type spellings and other exceptional cases remain open; `convert` puts its target first.

If the selected-format rounding of a finite decimal would overflow to infinity, the
literal is a source error, not an infinity or an implicitly widened value. A bare
binary64 literal cannot be rescued by converting it after overflow; the source must
explicitly select the extended format for that literal. A nonzero decimal literal
rounding to a nonzero subnormal is valid and produces no warning, even if the decimal
text rounds inexactly; one whose nonzero mathematical value would round to zero in its
selected format is a source error, for default binary64 as well as explicitly selected
formats. Exact-zero decimal text is not rejected by that rule.
For decimal floating-point literals, `0.0` gives positive zero and `-0.0` gives
negative zero in the selected format; the sign of exact-zero text must be preserved.
Integral `-0` remains ordinal, and a nonzero decimal rounding to zero remains an error.
Explicit positive and negative infinity source values are available for binary32,
binary64, and Intel 80-bit extended real through designated symbols, not through
overflowing finite decimal text. Bare `POSITIVE-INFINITY` and `NEGATIVE-INFINITY`
denote the two binary64 infinities; neither sign requires negating the other symbol.
Bare `QUIET-NAN` and `QNAN` are equivalent spellings for the same designated
binary64 quiet NaN. Binary32 and extended-real variants require explicit
`float-format` selection, with the selector preceding the designated symbol.
These symbols denote floating-point values rather than ordinary symbol data.
Source NaN symbols construct only quiet NaNs in each format, not signaling NaNs.
They use the i960 standard quiet-NaN significand `1.1000...00`: binary32 has
exponent `0xff` and fraction `0x400000`, binary64 has exponent `0x7ff` and
fraction `0x8000000000000`, and Intel 80-bit extended real has exponent `0x7fff`
and significand `0xc000000000000000` (including its explicit integer bit). The
quiet bit is set and all lower fraction bits are zero.
Each source NaN has sign bit zero. Other literal diagnostics, instruction-specific
runtime overflow and underflow results and flags, and explicit precision-change
rules beyond runtime rounding remain open. These source symbols assign no other
quiet-NaN bit patterns; other sign and payload combinations remain available
for future uses.

**Direction established for floating-exception masks in execution:** Compiled and
interpreted lang0 enable AC normalizing mode (bit 29) and all five floating-exception
masks (bits 24–28) whenever a lang0 floating-point operation runs, including supported
runtime format conversions. The masks cover overflow (bit 24), underflow (25),
invalid operation (26), zero divide (27), and inexact (28). Their corresponding
sticky flags occupy bits 16–20 and are not cleared as part of enabling the masks.
The inherited rounding mode in bits 30–31 is preserved. Maskable floating exceptions
use hardware masked results and flags without entering a software fault handler.
Exact denormalization under the underflow mask does not signal underflow; inexact
denormalization may set both the underflow and inexact flags. Reserved encoding has
no mask or flag and can still fault for invalid extended-real encodings; normalizing
mode prevents a denormal operand from faulting solely because that mode was clear.
Standard faults also remain possible. No lang0 handler or resumption guarantee,
source-level mask control, or flag-clearing operation is established. AC setup
mechanics and instruction-specific results remain open; see the
[numerics notes](../../Numerics.md).

**Direction established for signaling NaNs in execution:** In particular, lang0 enables
the i960 floating invalid-operation mask (AC bit 26) for floating-point arithmetic.
When an arithmetic floating-point instruction encounters a signaling NaN operand,
the masked operation quiets it and sets the floating invalid-operation flag. Where it
produces a floating-point result, a quiet NaN result is stored in its destination.
Neither a load nor a store nor merely holding such a value performs this conversion.
Quiet-only source NaNs do not exclude signaling NaNs encountered at runtime.
Floating-point comparisons are outside this arithmetic rule; their signaling-NaN
flag and result behavior are deferred to instruction-specific contracts, but
maskable floating exceptions do not enter a handler. Other invalid-operation
causes and instruction-specific floating-point results remain open. See the
[numeric literal design](2026-12-18-lang0-integral-literal-result-typing-design.md#runtime-signaling-nan-boundary).

**Direction established for runtime quiet-NaN results:** A floating-result arithmetic
instruction follows the i960 NaN result rules rather than replacing a propagated NaN
with the source symbols' canonical bit pattern. With one NaN operand, use its quiet-NaN
version, retaining its fraction at the same destination width, zero-extending for a
wider destination, or truncating for a narrower one. With two NaN operands, take the
quiet-NaN version of the source whose fraction field has the greatest magnitude and
adjust its fraction to the destination width as above. A quiet-NaN result produced
without a NaN operand has the i960 standard `1.1000...00` significand. The sign bit
of an arithmetic NaN result is deliberately unspecified by lang0: either bit is
permitted, without a promise of zero or preservation of any operand's sign. This
does not change the fixed zero sign of designated source NaNs. When two NaN operands
have equal fraction fields, either may supply the quieted, width-adjusted result;
source selection is unspecified, with no operand-order tie-break. Operations without
floating results and which operations produce a NaN without a NaN operand remain open.
See the [numeric literal design](2026-12-18-lang0-integral-literal-result-typing-design.md#runtime-signaling-nan-boundary).

Encoded EFA fields still check resolved constants against their own numeric ranges
rather than requiring a typed word-width operand. See the
[integral literal result design](2026-12-18-lang0-integral-literal-result-typing-design.md).

**Direction established for function results:** Every function explicitly declares a source
result type (or `void`/`VOID`), whether its body is available or only an external declaration
is available. `void` and `VOID` are equivalent. The compiler infers one fixed return footprint
of zero through four registers from that type, not from the body. An omitted result declaration
is a source error. Either spelling of `void` requires zero registers; each admissible value
result type determines one fixed footprint of one through four. The register count is optional
in the declaration, but a supplied count must match the type's footprint. Each reachable
normally completing path's final result must match both the declared type and derived footprint:
a value-producing path must yield the declared source type itself, not a different type that shares
its footprint. A mismatched completion is a source error in the function body even if the result
is unused; an explicit view or conversion in the source may yield the declared type. A bare
integral literal used directly as the final form may instead take a compatible concrete type and
width from that declaration rather than its ordinary word-width default, provided its value is
representable. This does not implicitly convert an already typed result or propagate the result
type into a literal nested in a final `bind` or store. The body validates the contract rather
than establishing it by inference. A value-producing path cannot alternate with a `void` path in
the same function. The fixed return registers are the corresponding prefix of the i960 globals:
one uses `g0`, two use `g0`–`g1`, three use `g0`–`g2`, and four use `g0`–`g3`; `void` defines none.
Equal register counts alone do not make differing source types compatible: a caller consumes the
declared type without implicit bit reinterpretation. The caller uses the declaration even for
forward and recursive calls and when the body is unavailable; saving data to the caller's stack
frame is not a return-register alternative. The distinct address type fixes one 32-bit register,
returned in `g0`, when a function returns an explicitly obtained global address. A declared Boolean
result also uses one 32-bit register (`g0`), without becoming ordinal. Boolean `FALSE`
has runtime bits `0x00000000`, and Boolean `TRUE` has runtime bits `0x00000001`.
Declared 32-bit integer, 32-bit ordinal, and binary32 results each use `g0`;
binary64 uses `g0`–`g1`, and Intel 80-bit extended real is admitted using
`g0`–`g2`. When the final extended-real result is in an FP register, `movre`
transfers its bits into the return registers. The upper 16 bits of `g2` are
guaranteed zero; remaining bit-placement and lowering details remain open.
Type-designator grammar, inner register-layout operands, remaining declaration details,
type vocabulary, remaining individual type-to-footprint assignments, alias resolution,
other literal typing, and cross-unit identity-resolution and linkage mechanics remain open.

Function declarations across units match resolved canonical source-type identities, not textual
spellings: different spellings resolving to one type may match, but the same spelling resolving
to distinct types or equal register footprints does not suffice. The fixed placement applies
to direct and indirect calls; it does not settle argument placement or other register
preservation, or alter final-form results and the separate EFA/CCR return
restrictions. See the
[explicit function result design](2026-12-18-lang0-explicit-function-results-design.md),
[exact body-result design](2026-12-18-lang0-exact-body-result-types-design.md), and
[integral literal result design](2026-12-18-lang0-integral-literal-result-typing-design.md).

**Direction established for layer-0 body completion:** An eager `progn` may contain zero forms,
whether named or anonymous. Entering an empty `progn` performs no body-form effects and completes
normally as `void`, supplying no ordinary value or implicit `FALSE`; it is invalid where an ordinary
value is required, such as a `bind` right-hand side. Its optional name still identifies an entrance
without expanding the legal branch-target set. A branch-if's inline deferred `(body ...)` is
different: an empty `(body)` or `(body [name])` is invalid. On every reachable path through a
selected body, the programmer must explicitly transfer control before reaching its end; falling off
the end is invalid, even if the last form yields a value or `void`. An explicit `b` terminates its
source path rather than completing the body as `void`. This rule does not change the eager `progn`'s
ordinary completion or a branch-if's not-taken continuation.

For a nonempty eager `progn`, reaching the bottom is a normal exit even after self-reentry. Its
final form determines the result under that form's existing contract: a value-producing final form
supplies that value, while a `void` final form supplies no ordinary value. A back-edge never
produces the result itself. No early value-completion operation is available now; a future breakout
mechanism would need its own source and result contract. An existing `b` or branch-if transfer does
not complete it. This does not permit a branch escaping a value-used body.

**Direction established:** A `void` form may stand alone in a body for its effect, but it is invalid
in a value-required position such as a `bind` right-hand side, an arithmetic operand, or an `if`
condition. The post-tokenizer semantic passes can check this value-versus-void distinction without
imposing a full type system; interpreted and compiled lang0 must agree. The false-with-no-`else`
case follows CLIPS's [`IfFunction`](../../../../clips/prcdrfun.c#L312): in lang0 it produces Boolean
`FALSE`. If a selected branch's final form is `void`, its effect still occurs and the `if` produces
`FALSE`; if the branch ends in a value-producing form, the `if` produces that value. In both cases
this fallback belongs to `if`, not to `void` forms generally.

**Direction established for mixed `if` results:** An `if` is not invalid solely because its
normally reached branches produce different source types, including a value on one path and its
Boolean `FALSE` fallback on another. At each use of that `if` result, every value that can reach
the use must satisfy the receiving operation's requirements; an unannotated local may hold the
different results and be checked at its later uses. No join inserts an implicit conversion or
changes `FALSE` to `void`. A function using the `if` as its final result must still prove that every
reachable normal completion matches its declared source result type and return footprint.

**Direction established for higher-layer `if` conditions:** The condition must be a Boolean
expression. An explicit numeric-to-Boolean conversion takes an ordinary numeric word and yields
Boolean `FALSE` for zero and Boolean `TRUE` for any nonzero number. These are values of a distinct
Boolean type, not ordinary symbols. An explicit Boolean-to-numeric conversion yields a 32-bit
ordinal: `FALSE` maps to 0, and `TRUE` maps to 1, regardless of the receiving context. A bare
numeric expression, including a test-if instruction's 1/0 word, is not implicitly a Boolean
condition; a Boolean is not implicitly a numeric operand. Machine instructions and core numeric
operators do not directly emit Boolean values. A CCR-only reference is not a number and cannot be
converted by this numeric rule; layer-0 branch-if still tests live CCR state through its own
instruction-specific condition. The target-first form is
`(convert <target-type> <value-expression>)`; target-type spellings and floating-point
conversion remain open. Boolean `FALSE` uses `0x00000000` and Boolean `TRUE` uses
`0x00000001` as 32-bit runtime encodings. These match the numeric conversion results
without making Boolean an ordinal or allowing implicit numeric/Boolean operands.
This preserves the established `if`-specific Boolean `FALSE` result and
`void` handling.

**Direction established for Layer 1 Boolean connectives:** `logical-and` and `logical-or`
each take exactly two Boolean operands. Evaluate the first operand; conjunction yields `FALSE`
without evaluating the second if the first is `FALSE`, while disjunction yields `TRUE` without
evaluating the second if the first is `TRUE`. Otherwise, evaluate the second and yield its Boolean
value. The skipped second operand has no effects. These binary operations are distinct from numeric
bitwise operations and the currently unused `~`, `&`, and `|` connective-constraint tokens.

**Direction established for additional Layer 1 Boolean operations:** `logical-not` negates one
Boolean operand, and `logical-equal` directly compares two Boolean values for equality. Both
yield Boolean results. Whether `~` can also express negation is a later question, not an
assigned role for that token. Layer 0 `address-equal` instead yields a numeric word.

**Direction established for higher-layer Boolean connectives:** `logical-all` and `logical-any`
are the positive-arity conjunction and disjunction forms above Layer 1, respectively. With
one Boolean operand, evaluate it once and yield its Boolean value. With two or more, compose
`logical-and` or `logical-or`, respectively, so evaluation and any effects occur from left to
right and later operands are skipped as soon as the result is known. Zero operands are invalid;
programmers can use `TRUE` or `FALSE` directly instead. Their exact layer placement remains open.

**Direction established for layer-0 branch-if sequences:** The branch-if's first operand selects
a live CCR value; its taken target follows that operand. A selected deferred `(body ...)` has no
automatic edge to the next sibling form; only its explicit transfer can leave it. On a false test,
execution skips the target and reaches the next sibling form in source order. That form can be
another branch-if explicitly naming the same live CCR value, but no branch-if yields either a CCR
value or an ordinary value, even on fallthrough. A branch-if is invalid as another expression's
operand or a `bind` right-hand side; `(cc (be ...))` is invalid. A higher-layer `if` must construct
its established result through lower-layer operations rather than borrow a value from a branch-if;
its `FALSE` fallback remains specific to `if`. `be` is the established source head for the
equal-condition branch-if; `bne` is the not-equal-condition branch-if with the
same explicit `(cc ...)` operand and taken-destination rules. Other heads remain open.

**Direction established for explicit layer-0 branches:** An unconditional `(b [name])` or proven
`(b ?destination)` is a control-flow terminator at its source location, not a form that normally
completes with a `void` result. It supplies no ordinary value, `FALSE`, or normal continuation to an
enclosing consumer. Forms written after it in the current body are not reached on that transfer
path; they may still be reached through another path. A branch-if with a directly named or proven
variable-held destination has the same terminating behavior on its taken transfer edge only; its
false edge reaches the next sibling form without producing a CCR value. A direct or proven
single-target self-back-edge within the same value-used eager `progn` is permitted, including on a
branch-if's taken edge: it does not supply a value or abandon the pending value computation. A
transfer that escapes a value-used body remains invalid. Reaching the `progn`'s bottom after
re-entry completes it normally under its final form's existing result contract; an early
result-bearing completion needs the separate breakout mechanism described above.

**Direction established for direct forward entry:** From inside an already selected branch-if
`(body ...)`, the working `(b [after])` form may explicitly leave for a visible, lexically later
eager named `progn` in the same activation whose result is **unused**. A directly named `b` from
an ordinary eager `progn` used only for effects may also enter a later eager named sibling `progn`
in their same immediate parent, likewise used only for effects. Each target is entered for its
effects even if operations within it yield values; its result cannot feed an enclosing expression
or routine return. Either branch may skip intervening effectful forms, which run on paths that
reach them. Required bindings, CCR liveness, and value-used-body restrictions hold on every
reaching path; the new case cannot escape a value-used body, including one used as a `discard`
operand. The branch-if's false continuation remains independent: it may reach its target
sequentially or transfer elsewhere, without changing its established CCR behavior. These bounded
exceptions to active-target entry do not extend to variable-held `b`, branch-if's directly named
or variable-held taken destination, other inactive bodies, or unselected deferred arms. A name's
visibility alone is insufficient. A selected body may also use otherwise eligible transfers to
its current or an active enclosing body. Its required exit is not an implicit `b`, an ordinary
value result, or a generic machine-address transfer.

**Current unreachable-form diagnostic:** A source form proven unreachable on **every valid
control-flow path** receives a warning, not an error solely for being unreachable. Skipping a form
on one transfer path is not enough to warn if another valid path can reach it; inability to prove
that a form is unreachable is not itself grounds for this warning. The warning does not relax
independent source errors, including invalid targets or missing values on reachable paths. This is
the current diagnostic policy, not a claim that unreachable forms execute or that their effects
occur.

**Direction established for layer-0 test-if results:** A test-if instruction materializes its
selected condition on a live CCR reference as an ordinary word: 1 when met and 0 otherwise. It does
not extract the CCR bit pattern or change AC.cc. Its result does not carry a CCR value: `(cc ?tested)`
on a bound test-if word is invalid, even while the original state remains live. Another consumer may
explicitly use that original CCR value while live; a later clobber invalidates the original reference
without changing the already produced 1/0 word. This does not make the word a Boolean: a
higher-layer `if` requires an explicit numeric-to-Boolean conversion.

**Direction established for AC.cc-pattern materialization:** The `read-cc` head takes exactly one
explicit `(cc <CCR-value>)` selection, not a raw CCR expression or ambient AC.cc, and yields
the exact AC.cc pattern as a 32-bit ordinal via `modac 0, 0, <temp>` followed
by `and 7, <temp>, <result>`. AC.cc occupies bits 0–2; the zero `modac` mask
preserves AC while copying its previous full value, and `0x7` isolates the CCR bits.
The operation preserves live AC.cc. It physically reads AC.cc but never counts as
a CCR-only producer's required meaningful condition-code use, even if its ordinal
is read or returned. A compare used only for materialization is invalid; a
conditional test (including test-if) or a
carry-dependent operation is a qualifying use. This is not test-if's 1/0 predicate
or a Boolean conversion.

**Direction established for Layer 0 floating classification:** `classr` accepts a binary32
or extended-real expression; `classrl` accepts a binary64 or extended-real expression. Each
evaluates its sole operand once, executes the corresponding i960 classification instruction,
and returns an ordinary 32-bit ordinal whose low four bits contain the resulting
AC arithmetic-status field `sXYZ`, with all higher bits zero: bit 3 is the operand
sign and bits 2–0 encode its class. On normal completion, zero-mask
`modac 0, 0, <temp>` copies AC without changing it; `extract`
selects AC bits 6–3 before another arithmetic-status writer. The materialized
result remains valid across later AC changes and is not a Boolean or an AC.cc/CCR
dependency. Extended-real classification by either instruction requires an FP-register
operand; bit-preserving `movre` can move a three-register extended-real value into an
FP register without numeric conversion. Binary32 and binary64 classification retain
their respective GPR interpretations. No separate source arithmetic-status reference,
read operation, or implicit format conversion is established. The i960MC class table
does not assign class code `111`, and neither classification instruction raises a
floating-point exception; general standard faults are separate.

**Working fault-if boundary:** A fault-if is an effect-only conditional CCR consumer, not a
predicate materialization. If triggered, it constructs a fault record containing the CCR and exits
the function's normally trackable flow. The record permits a handler to return to the fault point
and restores the CCR on return, but lang0 does not guarantee that a handler returns. If not
triggered, execution continues after the form. Inside a selected branch-if `(body ...)`, fault-if
alone is never the required explicit exit: source must provide an explicit transfer for its
continuing path, and a handler's possible failure to return does not excuse an otherwise reachable
fall-off. A handler might in fact never return, but lang0 cannot know that from fault-if alone or
use it to waive the exit requirement without additional source-level description. How non-resumption
might be described in source execution flow is deferred; no such description is established here.
This does not fix where or whether a handler resumes. Fault-if generation is not forbidden merely
because its fault edge cannot be modeled as an ordinary in-function branch. A pre-fault
CCR reference remains live on a resumed path only when that path is proven to restore
its saved CCR state with no intervening CCR writer before the reference's next use.
The fault record or an uncertain handler return alone cannot prove this. Record layout
and further handler/resume behavior remain open; fault-if produces no CCR value
on a non-triggered continuation and no ordinary word result.

**Still to settle:** Which other forms are `void`. `if` is value-producing on normal completion,
including when a selected branch ends with a `void` effect.

**Direction established for explicit result discard:** The layer-0
`(discard <value-expression>)` evaluates its operand once, preserves all its effects, discards its
value, and completes normally as `void`. As a routine's final form, it requests no return value
without changing the operand's own result contract; a final store otherwise returns its input.
It can be used anywhere an ordinary `void` form is legal but is invalid in value-required
positions. Its operand must supply an ordinary value: `void`, a CCR-only comparison, or an EFA item
is not made discardable by this operation. It suppresses an unused-result warning for its direct
operand, not a never-read-binding warning or a CCR-only comparison's required meaningful use.
It is not an early return, a selected-body exit, or a way to mix `void` and value-returning paths
in one function. The
[explicit result-discard design](2026-12-18-lang0-explicit-result-discard-design.md)
details this boundary; classification of other `void` forms remains open.

## 4. One variable and operand convention
**Direction established:** `?x` and `$?x` are the same variable within a context. The multifield
spelling does not turn its current value into a multifield or change the kind required by an operand;
the consuming form's contract governs compatibility. `?*x*` is a nonlocal reference, not
automatically an address or an i960 global register. Other bare symbols are symbol values, not
implicit label references; `TRUE` and `FALSE` are reserved Boolean values.

**Direction established:** Store operands follow i960 assembly order: `(store value address)`. Under
left-to-right effect ordering, evaluate the value operand's effects before the address operand's
effects, then perform the store.

The earlier `cortex/ideas.l0` sketch uses `$?` for macro expansion, `$?*…*` for direct register
access, and `?*…*` for addresses; those are not the current variable conventions. `$?*name*`
and `?*name*` name the same global binding, not a physical register or an implicit address.
Layer 0 `address-of-global` explicitly obtains an eligible mutable global's address.

**Still to settle:** Any separate macro-expansion feature and remaining nonlocal declaration,
import-alias, path-resolution, cross-unit identity, and linkage mechanics.

## 5. Function-call source shape
**Direction established for function definitions:** `routine` is the function-definition
head, not just an illustrative spelling. Its `[name]` immediately follows the head.
The name is followed immediately by a required documentation string literal, then the required
`(result <source-type-or-void> [<register-count>])` declaration and parameter list. An empty
string `""` explicitly signals that no additional routine documentation is needed; omitting the
string or substituting a non-string value is a source error. The count is optional for every type:
`void` and `VOID` both imply zero, while a value type implies its fixed count. A supplied count
must agree with the type. Each parameter has one bare source-type designator after its variable,
as in `(?value <source-type>)`, without an enclosing `(type ...)` restriction form.
The type-designator vocabulary and remaining parameter-list syntax remain open.
An `extern-routine` uses the same header, including the required documentation string, without
a body to declare an external function; an empty `routine` is not an external declaration.
Its documentation string is independent of the corresponding `routine` string. Different
contents, including `""` on either side, are not a source error or a signature mismatch.

An explicit argument-register layout, when present, is declared in an optional
`(declare (register-layout ...))` block in the function header, after the parameter
list and before body forms. `declare` and its nested `register-layout` head are
established for this purpose; the register-mapping operands remain open. Omission
retains the established sequential register placement and default-only all-stack
fallback. No call-site layout annotation exists: only the function's contract determines
transport, without an alternate call-site layout. Mappings identify parameters by
variable name rather than position; their exact inner syntax remains open.
`extern-routine` declarations must expose the same transport contract.

**Direction established:** Lang0 exposes one `call` operation for both a named function and a
variable holding an eligible callable function value: `(call [function] <arguments>...)` or
`(call ?function <arguments>...)`. Evaluate and retain the target value before evaluating any
argument expression. If `?function` holds `[old]` and an argument rebinds it to `[new]`, this
invocation still calls `[old]`; a later call may use `[new]`. The choice of i960 `call` or `callx`
belongs to the compiler/interpreter, not to distinct source operations or an explicit source
selector. A bare `[function]` in a value position remains a function reference, not an
invocation; `(b [name])` transfers to a body entrance, not a call. A non-function body reference
does not become callable merely by supplying it to `call`.

**Direction established for parameters:** Each parameter receives the corresponding evaluated
argument value in a fresh binding owned by the called function's activation. Rebinding a parameter
with `bind` changes that callee-local binding, not the caller's binding that supplied the argument.
The same rule applies to `replace-lane` on a wide-valued parameter: propagating the callee's updated
value back requires the caller to explicitly bind a returned updated value. This describes binding
identity, not a mandatory copy of underlying memory or a physical register allocation. If a
parameter holds an address, an explicit store through it can change shared memory; an explicit
update to a mutable global also remains visible to the caller. Call arguments' observable effects
follow the existing left-to-right rule. An ordinary call supplies exactly one argument expression
for each declared parameter; mismatched counts are invalid. An argument expression supplies one
value, subject to the parameter's still-open value-kind compatibility rules. Using `$?name` as an
argument does not expand its current multifield value into multiple arguments, nor does passing a
fixed-width wide value expand it into word arguments; neither spelling is an implicit conversion.
Whether lang0 later provides an explicit expansion operation for multifields or wide values is a
separate question. Variadic parameters, including a possible final multifield parameter and how it
would receive excess arguments, are deferred without a source form or contract.

**Direction established for argument transport:** Without an explicit function layout, register
placement begins at `g0` and uses at most `g0`–`g11` in source parameter order, without silently
inserting alignment padding or reordering earlier arguments to align later ones. Each argument
needing one word or less occupies one register, including types smaller than a word: subword values
are not packed together.
Two-word values occupy two consecutive registers; an even base (`g0`, `g2`, `g4`, `g6`, `g8`, or
`g10`) is preferred for performance but not required. Three- and four-word values occupy three
or four consecutive registers; bases divisible by four (`g0`, `g4`, or `g8`) are preferred but
not required. An unaligned wide argument is valid and receives a performance warning rather than
being silently moved. For example, after a one-register argument in `g0`, a triple may occupy
`g1`–`g3`, with a warning; the compiler does not move it to `g4`–`g6` and hide the gap. A triple
occupies only three registers: a later one-register argument can use its group's fourth register
when available, and the existing permission to use any otherwise unused alignment gap remains. Any
unused gap produces a warning, not a source error or silent register reassignment. Physical register
placement does not change left-to-right argument evaluation. A wide value still counts as one source
argument, though it occupies multiple machine registers. The optional
`(declare (register-layout ...))` header block chooses starting registers for
parameters and may intentionally leave gaps.
It must specify a starting register for every parameter; an omission is a source error at the
function declaration, not a request to assign that parameter a default register.
The assigned register groups of distinct parameters must be disjoint, including every consecutive
register occupied by a wide parameter. An overlap is a source error at the function declaration;
the compiler neither repacks nor shifts an argument to resolve it. Intentional unused gaps remain
permitted, with the established warning rather than a source error.
Every register-passed call to that function, direct or indirect, must use the same layout. Calls
have no layout annotation; the caller does not choose a new layout per call, and no per-call adapter
or specialized entry is introduced. Without such a declaration, sequential placement applies.
Each one-register argument remains independent; wide arguments still occupy consecutive registers
within `g0`–`g11`.
An explicit layout must place every parameter within `g0`–`g11`; if it cannot, the function
declaration is a source error rather than a request for all-stack fallback. Intentional gaps do not
extend the available register range.
Regardless of the register-mapping operands inside `register-layout`, the compiler lays out
remaining runtime argument-expression code in written expression order, not register order.
The declared layout does not change source argument order or evaluation order.

Argument transport is part of the function's call contract: its declared register layout,
sequential default, or default-only all-stack mode. An `extern-routine` exposes this contract
when the body is unavailable; a callable function value preserves it. Its source value is
an opaque 32-bit one-register value, not a source-visible machine address; its physical
encoding remains open. An indirect call must have one known compatible transport contract
across its possible callees before lowering; it does not select a layout or install an adapter
at runtime.
The inner layout operands and how transport compatibility is established and checked remain open.

**Direction established for first-class function types:** Source type grammar provides a
signature-bearing type for a function value, carrying its declared parameter restrictions,
argument transport, source result type (or `void`), and fixed return footprint. The type's
spelling remains open. These types are structurally equivalent when their resolved
parameter types in order, argument transport, source result type (or `void`), and fixed
return footprint match. Parameter variable names do not distinguish function types;
an explicit layout's effective transport mapping does. An eligible function value
occupies one opaque 32-bit register, independently of the return footprint of the
function it names. It is not a raw source-level code address. A nested function that
reads parent-local bindings is ineligible as a first-class value until a capture and
lifetime contract exists; a direct nested call retains its implicit activation link.
Further eligible-value lifetime rules and physical encoding remain open.

**Direction established for indirect-call signatures:** An indirect call requires one statically
usable invocation contract across its possible retained callees before lowering: parameter count
and restrictions, argument transport, source result type (or `void`), and fixed return-register
footprint. The callees need not declare identical parameter restrictions if, on every reachable
invocation, the actual retained callee accepts the actual value of each corresponding argument.
The proof may use correlations between the retained callee and arguments; impossible
combinations need not be accepted. A nonempty intersection of restrictions alone does
not prove the call safe. One representation per argument and one transport contract
must work at the site, including register layout or stack-block field placement. All possible
retained callees must declare the same source result type (or all `void`) and the same fixed
return-register footprint, even when the call result is ignored. Equal footprints do not make
different source types interchangeable; a later view or conversion cannot repair the call-site
mismatch. No callee-specific conversion, adapter, layout, or result interpretation is selected at
runtime. Failure to establish the common contract before lowering is a source error at the call
site, not a runtime choice among signatures.
Each callable function value still preserves its own declared signature; the common invocation
contract belongs to this call site, not to the function value's declaration. Each restriction
admits one source type in the initial design; two different restrictions still require the
reachable-invocation acceptance proof above. Type-designator vocabulary, other compatibility
rules, and proof mechanisms remain open. The
[indirect-call result design](2026-12-18-lang0-indirect-call-result-identity-design.md)
details the result-type requirement.

An ordinary unannotated local may be rebound on different paths to callable functions with
incompatible signatures. Their difference alone is not a source error at any `bind`, including if
no indirect call ever uses the resulting value. Each indirect call site separately checks the
possible callable values retained when its target is evaluated, across paths reaching that point.
Later argument effects cannot change the retained target's declared signature, but must be
accounted for when proving argument acceptance. Distinct callees are permitted if one common
invocation contract can be established for that site; if not, the source error is at that call
site, not at the earlier bindings. The same local may be called at separate sites with different
individually established common contracts. This does not waive declared parameter restrictions or
other independent assignment errors, and it prescribes no particular proof algorithm.

Without an explicit function layout, if the arguments cannot all fit in `g0`–`g11`, the caller puts
**all** arguments in a stack argument block and passes its pointer in `g0`. The fallback does not
mix a register-passed prefix with stack-passed remaining arguments. The cutoff counts registers
needed for argument values, not source arguments; misalignment alone does not force the stack
fallback. `g0` carries the block pointer on entry to a stack-based call; its separate
return-register role applies after the call returns. Emit a call-site diagnostic when this
all-stack fallback is selected; it is not a source error, and the diagnostic must make clear that
no arguments remain register-passed.

**Default transport worked placements:** The lists below give parameter widths in source order;
each entry is one source argument, not a sequence of separate word arguments. The register groups
shown apply only without `(declare (register-layout ...))`. A `byte` or `short` still uses one
register when passed by register; `3` and `4` denote three- and four-word values. All placements
follow the same sequential rule, with no hidden alignment gap or reordering.

| Argument widths in source order | Register words | Default transport | Diagnostic |
| --- | --- | --- | --- |
| `1, 3, 1` | 5 | `g0`; `g1`–`g3`; `g4` | Performance warning: triple begins at `g1`, not `g0` or `g4`. |
| `1, 4` | 5 | `g0`; `g1`–`g4` | Performance warning: quad begins at `g1`; no automatic gap before it. |
| `4, 4, 4` | 12 | `g0`–`g3`; `g4`–`g7`; `g8`–`g11` | No alignment or fallback diagnostic. |
| `1, 3, 4, 4` | 12 | `g0`; `g1`–`g3`; `g4`–`g7`; `g8`–`g11` | Performance warning for the triple; exactly 12 words still fit. |
| `1, 3, 4, 4, 1` | 13 | All arguments in one stack block; `g0` carries its pointer. | Call-site all-stack diagnostic; no register-passed prefix. |
| `byte, short, 3, 4` | 9 | `g0`; `g1`; `g2`–`g4`; `g5`–`g8` | Performance warnings for the triple and quad; subwords are not packed. |

These register-path warnings do not make a call invalid or force stack transport by themselves.
In the 13-word case there is no partial register assignment: even arguments that would have fit
earlier in the sequence move to the stack block. The all-stack diagnostic replaces any hypothetical
warning about an unaligned wide *register* argument in that case. The stack block's separate field
alignments and padding rules below apply instead; no source-level argument is expanded into words.

**Explicit-layout worked checks:** These are abstract parameter-name-to-starting-register mappings,
not proposed operands or inner syntax for `(register-layout ...)`. The parameters are listed in
source order; each width is its register-word footprint, and `@` describes the declared start.
Only the registers occupied by listed parameters are shown. Unlisted trailing registers are not
the intentional *intervening* gap in the gap case.

| Parameters in source order | Explicit starts | Occupied registers | Outcome |
| --- | --- | --- | --- |
| `?a:3, ?b:1, ?c:4, ?d:4` | `?a @ g0; ?b @ g3; ?c @ g4; ?d @ g8` | `?a g0`–`g2`; `?b g3`; `?c g4`–`g7`; `?d g8`–`g11` | Valid, no gap or alignment warning: the word uses the triple's fourth group slot. |
| `?a:1, ?b:3, ?c:4, ?d:4` | `?a @ g11; ?b @ g8; ?c @ g4; ?d @ g0` | `?a g11`; `?b g8`–`g10`; `?c g4`–`g7`; `?d g0`–`g3` | Valid, no gap or alignment warning despite reordered register groups. |
| `?a:1, ?b:3, ?c:1` | `?a @ g0; ?b @ g4; ?c @ g7` | `?a g0`; `?b g4`–`g6`; `?c g7` | Valid; unused `g1`–`g3` is an intentional gap and receives a gap warning. |
| `?a:1, ?b:2, ?c:1, ?d:4, ?e:4` | `?a @ g0; ?b @ g1; ?c @ g3; ?d @ g4; ?e @ g8` | `?a g0`; `?b g1`–`g2`; `?c g3`; `?d g4`–`g7`; `?e g8`–`g11` | Valid; performance warning for the double starting at odd `g1`, with no gap. |
| `?a:1, ?b:3, ?c:1` | `?a @ g0; ?c @ g4` | `?a g0`; `?b` unmapped; `?c g4` | Declaration error: missing `?b` mapping, not implicit placement at `g1` or elsewhere. |
| `?a:3, ?b:2, ?c:1` | `?a @ g4; ?b @ g6; ?c @ g8` | `?a g4`–`g6`; `?b g6`–`g7`; `?c g8` | Declaration error: both wide groups occupy `g6`; neither is shifted. |
| `?a:1, ?b:3` | `?a @ g0; ?b @ g10` | `?a g0`; `?b g10`–`g12` | Declaration error: the triple extends beyond `g11`, not an all-stack fallback. |

The valid mappings apply unchanged to direct and indirect register-passed calls. Reordering
register groups does not reorder written argument evaluation or the remaining runtime
argument-expression code; an invalid mapping is rejected at the function declaration rather
than repaired at a call site.

**Working stack-block direction:** The caller builds the argument block in parameter order, and
`g0` points to its 16-byte-aligned base. Each byte argument occupies a 1-byte field, aligned to a
byte; each short argument occupies a 2-byte field starting on a 2-byte boundary. One-word values
start on 4-byte boundaries, two-word values on 8-byte boundaries, and three- or four-word values
on 16-byte boundaries. The compiler inserts padding between values as needed while preserving
parameter order. This differs from the register path, where it does not silently pad or rearrange
arguments to obtain preferred alignment. The i960 has separate byte and short memory accesses,
including signed narrow loads; adjacent narrow fields are still independent arguments even when
they occupy the same 4-byte memory region, not a single packed register value. This does not
settle source signedness or type-restriction grammar. Unaligned wide memory accesses are possible,
but crossing a 16-byte boundary can cost time. A misaligned 16-bit access can span two 16-bit bus
quantities on 16-bit-bus variants. The stack alignment rule avoids these costs; neither
misalignment is a new source error. Padding contents are unspecified by default: the caller need
not initialize padding, and callee parameter access reads only the corresponding argument field.
This does not specify an optional padding-initialization mechanism.

**Worked all-stack field offsets:** In the two sequences below, each entry is one argument in
parameter order. `byte` and `short` occupy one register word apiece when testing the cutoff;
`1` through `4` denote values of that many register words. Each sequence needs 13 register
words and has no declared register layout, so every argument uses the stack block and `g0`
carries its pointer. Starts, occupied bytes, and padding are offsets from that block's
16-byte-aligned base; `—` means no padding before the field.

For the `1, 3, 4, 4, 1` sequence from the default transport placements above:

| Argument | Padding before (byte offsets) | Field start | Occupied byte offsets |
| --- | --- | --- | --- |
| 1 (`1`) | — | 0 | 0–3 |
| 2 (`3`) | 4–15 | 16 | 16–27 |
| 3 (`4`) | 28–31 | 32 | 32–47 |
| 4 (`4`) | — | 48 | 48–63 |
| 5 (`1`) | — | 64 | 64–67 |

For a `byte, short, byte, 2, 3, 4, 1` sequence:

| Argument | Padding before (byte offsets) | Field start | Occupied byte offsets |
| --- | --- | --- | --- |
| 1 (`byte`) | — | 0 | 0 |
| 2 (`short`) | 1 | 2 | 2–3 |
| 3 (`byte`) | — | 4 | 4 |
| 4 (`2`) | 5–7 | 8 | 8–15 |
| 5 (`3`) | — | 16 | 16–27 |
| 6 (`4`) | 28–31 | 32 | 32–47 |
| 7 (`1`) | — | 48 | 48–51 |

The first byte and short in the second sequence occupy separate fields within the same
four-byte memory region, not one packed register argument; byte offset 1 is padding.
These examples specify only field positions and intervening padding, not a final block size,
tail-padding rule, or initialized padding contents.

**Direction established for parameter type restrictions:** Every parameter explicitly declares the
type of argument value it accepts after its variable name; the compiler/interpreter does not infer
the entire call contract solely from uses within the body or from call sites. If it accepts a
fixed-width wide value, its restriction identifies the accepted width. A wide value and a
multifield remain different kinds regardless of `?name` or `$?name` spelling. Type restrictions
in CLIPS functions and methods motivate the source direction, but this restriction is a bare
source-type designator after the variable name; its accepted type vocabulary and inner type
grammar remain open. At a call, each argument must meet its
corresponding parameter's declared restriction; the variable token's spelling does not imply
conversion or expansion.
Initially, one parameter restriction admits exactly one source type. Differentiating functions
by input argument types or return types is a possible future design, not present method overloading
or permission for a restriction to admit multiple types.
The declaration remains an invariant of the fresh callee-local parameter binding: each later
`bind` to the parameter must produce a value satisfying the same type and any fixed wide width.
`replace-lane` preserves the declared width. An incompatible nested `bind` is invalid at that
update even if an enclosing expression would later yield a compatible value. Ordinary unannotated
locals retain their ability to change kinds and widths, subject to use-site checks. This helps
select compatible operations but does not waive operand-kind checks: a floating-point value cannot
implicitly be inspected as ordinal bits. The
[typed-value view/conversion draft](2026-12-18-lang0-typed-value-views-and-conversions-design.md)
sketches explicit same-width viewing. An ordinal-to-binary32 view accepts all 32-bit patterns,
including signaling NaNs, and preserves their bits without floating-point invalid-operation
behavior. Immediate explicit write-through may likewise write any such pattern to a mutable
32-bit ordinal binding without changing its type or performing floating-point arithmetic.
An imported mutable global may be updated through this view without requiring addressable backing.
The heads are `bit-view`, `convert`, and `write-through`: the first preserves
same-width bits, the second computes a new value, and the third updates a mutable
location through an immediately used view without retagging its binding. Equal-width
integer and ordinal values are viewable in both directions, as are binary64 and a
64-bit ordinal. A 64-bit ordinal-to-binary64 view accepts every bit pattern,
including signaling NaNs, without floating-point arithmetic or invalid-operation
behavior at view time. `bit-view` and `convert` take the target type first; `write-through`
takes the viewed mutable target before the value and yields the value written. Target-type
spellings and other supported type kinds remain open. This does not add CLIPS-style method
overloading. Accepted type vocabulary and type-designator grammar, remaining proof
mechanics for indirect calls, inner layout operands and checking details, and return details
beyond the fixed footprint and declared source result type remain open. Each admissible source
result type has exactly one return-register footprint; an optional declared count inconsistent
with that type is a source error at the function declaration, not a call-site choice. Either
spelling of `void` uses zero registers, and a value result uses one through four. The exact
mapping for other types remains open; see the
[fixed result-footprint design](2026-12-18-lang0-fixed-result-footprint-design.md).

**Direction established for machine lowering:** i960 `call` encodes a displacement relative to its
IP, so a known function local to the translation unit may use it when the target is encodable. A
static function name outside the current translation unit instead uses i960 `callx`; the
compiler/linker/interpreter is responsible for connecting units, with that mechanism deferred. A
genuinely runtime-selected function target held in a variable uses `callx`, with effective
addressing calculated internally. If the retained target value identifies the same function on
every reachable invocation path when the target is evaluated, the compiler/interpreter may lower
its source call to direct `call` when the function is locally encodable; otherwise it uses `callx`.
The fixed-target proof concerns the function retained before argument evaluation; argument effects
may rebind the variable but cannot redirect this invocation. This does not impose the single-target
requirement for branches to non-function bodies on runtime-selected function calls. A `callx` may
also use a statically known target through its MEM addressing modes, or the compiler may
materialize a target such as `[new]` in a register and use `callx` with an implicit `abase`; no
source-level EFA item is required. A function reference is not automatically a raw source-level
address. A direct call to a nested function reading or updating parent-local bindings receives an
implicit activation link to the relevant live parent invocation, with no additional source call
operand or declared parameter. The link is not a first-class closure and has no specified register,
frame, or machine lowering here. Other activation details, precise relocations, range handling,
address representation, and cross-unit connection remain open.

**Still to settle:** Specify type-designator syntax and accepted type kinds, other individual
type-to-footprint assignments, remaining type-compatibility rules, type-alias declaration
and cross-unit identity-resolution and linkage mechanics, remaining activation-link lowering,
register-layout operands and remaining stack-block details, other register preservation,
proof mechanisms for indirect calls, function-value lifetime and physical encoding, and details
of dynamically selecting a callable value. Method overloading, variadic parameters, and explicit
argument expansion remain separate deferred designs. The typed-value draft sketches viewing
and conversion; their heads and operand orders are set, while target-type spellings and
remaining accepted operands remain open.
Target-first source evaluation does not force use of the machine `call` opcode or place the machine
call before argument computations.

## 6. Assembly entry points
**Proposed:** Expose supported i960 instructions through structured lang0 forms, while allowing
handwritten assembly to enter the assembler directly without being forced through the CLIPS reader.
If inline raw assembly is later supported, specify its operand, side-effect, and register-clobber
boundaries.

**Still to settle:** The precise builtin set and how either assembly path is assembled and loaded by
an on-device interactive system.

## Remaining result question
Which other forms should be classified as `void` rather than value-producing?
