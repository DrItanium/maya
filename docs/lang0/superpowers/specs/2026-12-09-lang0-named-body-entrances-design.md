# lang0 named body entrances — discussion draft
Status: Working design for discussion, not an approved grammar or implementation specification. The
optional body-name direction and `(b [name])` idea come from the current discussion; unresolved
control-flow rules are identified below. This draft extends the
[CCR-state reference design](2026-12-03-lang0-ccr-state-reference-design.md) and
[lang0 contracts](2026-12-03-lang0-contracts.md).

## Intent
Allow a programmer to describe an explicit transfer of control to an earlier section of code without
writing assembly labels or introducing a loop-specific construct. Lang0 already represents
dependencies through nested expressions and execution order through the sequence of forms in a body.
An optional name on the body itself would make its entrance available as a branch destination while
keeping those existing relationships visible.

This design concerns source-level destinations, not register allocation, instruction scheduling, or
the machine encoding of a branch. It does not make body completion jump anywhere: only an explicit
control-transfer operation adds an edge contrary to ordinary fallthrough.

## Approaches considered
- A standalone `[check]` between body forms identifies a position without a new form, but separates
  the entrance from the code whose execution it begins.
- `([check] <expression>)` associates a destination with an expression, but introduces a general
  expression wrapper solely to name its entry.
- An **optional name on an existing body** associates the entrance with an ordered region of code,
  without an extra wrapper or a special loop form. This is the direction chosen for this draft. To
  revisit an expression, the body must contain it; an empty named eager `progn` is valid, but an
  empty deferred branch-if `body` is not. Naming a branch's taken body does not also name the
  branch's condition.

## Working source shape
An explicit `INSTANCE_NAME` token such as `[check]` in a body-bearing form's name position denotes
that body's entrance. An omitted token leaves the body anonymous in the source. This is an optional
*source-visible* name, not a claim that the compiler has no private machine destinations for unnamed
bodies. In `progn`, the optional name appears immediately after the head, before the ordered forms.
In the branch-if's inline deferred `(body ...)` form, the optional name likewise appears immediately
after `body`, before its ordered forms:

```lisp
(progn [check]
  <form> ...)

(body [taken]
  <form> ... <explicit-exit>)

(progn [empty])
```

The `progn` head and the placement of its optional `[name]` immediately after it are established for
an eager ordered body. `body` is the established head specifically for a branch-if's inline deferred
taken body, with optional `[name]` immediately after it. This does not establish a general lazy
ordered-body form or its head; that remains a possible future design. An eager `progn` may have no
forms, with or without an optional name: it performs no body-form effects and completes normally as
`void`, not with an ordinary value or `FALSE`. Its name still identifies an entrance but does not
make an otherwise ineligible transfer valid. In contrast, `(body)` and `(body [name])` are invalid:
every reachable path through a selected deferred body must explicitly transfer control before its
end. A function uses `routine [name]` with a required documentation string immediately after
the name, then its required result declaration before the parameter list. Whether its implicit
body has a separate optional entrance name, and where that name would appear, is not specified
here.

An eager `progn` reaches a normal exit by executing through its bottom, even after one or more
self-back-edges. Its final form supplies its result under that form's existing contract: a
value-producing final form supplies that value, while a `void` final form supplies no ordinary
value. An empty `progn` completes as `void`. A back-edge only restarts execution; it never supplies
a value. Completing the `progn` early would require a separate breakout mechanism, with its own
result contract; neither `b` nor a branch-if's taken transfer has that meaning. No such mechanism
is established here. This does not change a selected `(body ...)`'s explicit-exit requirement.

An explicit body name is introduced **in that body's immediate parent**, regardless of what kind of
form the parent is. Its visibility and lexical lifetime follow the same scope boundaries as lang0
variables: the parent and code nested within its scope can refer to the name, but the name does not
escape that scope merely because the body executes or completes. The name is resolvable throughout
that parent scope, including in forms written before the named body; no separate forward declaration
is required. A named routine's body can therefore expose its name to the translation-unit parent; a
nested named body's name belongs to its own parent instead of to the body it names. Code inside the
named body can resolve its name through that parent. This is a rule about where a name is available
in source, not about the lifetime of a runtime invocation or a stored code address. Duplicates
within one scope or along its lexical ancestor chain are invalid as specified below.

Two distinct bodies cannot introduce the **same body name in one immediate parent**, nor can a body
name duplicate one introduced in an enclosing lexical scope: nested body-name shadowing is invalid.
This is a source error rejected before execution, whether the bodies are sequential, deferred,
mutually exclusive at runtime, or unreachable; source order and path selection do not choose which
entrance the name denotes. Both `(progn (progn [foo] ...) (progn [foo] ...))` and
`(progn [foo] ... (progn [foo] ...))` are invalid. The same spelling is permitted for body names in
non-overlapping lexical scopes:
`(progn (progn [left] (progn [foo] ...)) (progn [right] (progn [foo] ...)))` is valid with respect
to body-name uniqueness. This does not make a name visible outside its own scope or permit a branch
to an otherwise ineligible body. Name/linkage rules across translation units remain open.

A body name identifies that particular body throughout its parent's lexical scope, even before its
source declaration. Sharing variable-like scope boundaries does **not** give body names the
mutability of variables: `(bind [check] ...)` is not a way to redirect `[check]` to another body. A
local variable may hold a reference to a named body without changing the body's fixed identity.

The same `INSTANCE_NAME` convention is established for function names: a function can be understood
as a named body with parameters and invocation/return behavior layered on top. Its `routine` head
immediately precedes `[name]`, followed by a required documentation string, the mandatory result
declaration, the typed parameter list, and any optional `(declare (register-layout ...))` block
before body forms. `""` explicitly means no additional documentation is needed. The bodyless
`extern-routine` requires a string in the same header position. The external and defined routine
strings need not have the same contents; a difference is not a declaration error. This does not
equate branching to a body's entrance with calling a function. The result declaration is
`(result <source-type-or-void> [<register-count>])`: the count may be omitted for any result type
and is then inferred; `VOID` and `void` are equivalent and use zero registers. If present, the
count must match the type's fixed footprint. Remaining type-designator and inner register-layout
syntax, and invocation details, remain open.

`[check]` is not a symbol value, a `?check` binding, a CLIPS instance created at runtime, or
necessarily a materialized address. The CLIPS scanner already emits an `INSTANCE_NAME` token
distinct from `SYMBOL` and variable tokens, and `cortex/tokenizer.clp` retains it as a token for a
later semantic pass to interpret according to its position. A bare `[name]` in a value position
**always denotes a reference to the named body**, never the result of running that body. For an
eligible function body, this is a callable function reference; the initial no-closure restriction
below still applies. An eager body-bearing expression used as a value instead yields its *execution
result*, if it has one under that form's result contract. If it produces `void`, it cannot supply a
`bind` right-hand side. A branch's deferred `(body ...)` does not become an eager expression merely
by appearing in a value-required position, and no value computed within it becomes a branch-if
result. Naming a body does not change whether that body's containing form evaluates it
eagerly or defers it until a branch is taken.

The working direct-branch spelling is `(b [check])`: `b` transfers control to the entrance of the
body named `[check]`, subject to the active-target restriction and the bounded direct-name forward
cases below. This is a branch to a source region, not a request to evaluate
`[check]` as an ordinary value. `(b ?destination)` is also a source-level branch when that local
variable's current value refers to a named body; it transfers to the referenced body's entrance
without changing the variable or the name and is subject to the active-target restriction. A
nonlocal/global variable cannot hold such a non-function body reference. A branch-if has exactly one
taken destination: its inline deferred `(body ...)`, a directly named active body such as `[check]`,
or a local variable holding an eligible active-body reference such as `?destination`. On a true
test, either body-reference alternative transfers exactly as `(b [check])` would; it does not
evaluate the body as an ordinary value or acquire an implicit join. The live CCR-value operand
appears before the destination. On a false test, branch-if does not read a variable-held destination
and continues with the next sibling form without producing a CCR value. Variable-held transfers
require the single-target proof below. `be` and `bne` are established heads for
equal- and not-equal-condition branch-ifs, respectively; each takes the same
explicit `(cc ...)` operand and one taken destination. Other heads remain open.
`body` is settled for the inline taken arm.

An explicit `b` is a control-flow terminator at its source location: after transferring to its
target, it does not complete there as a value-producing or normally completing `void` form. Later
forms in the current body are skipped on that transfer path, though another path may still reach
them. The same holds for a branch-if's true edge to a directly named or proven variable-held body;
the false edge continues under the branch-if's separate not-taken rule. Unlike eager `progn`, a
selected inline deferred body cannot complete by falling off its end; it requires an explicit exit
on every reachable path. A self-back-edge inside a value-used eager `progn` is allowed under the
ordinary target and path-validity checks; it does not itself complete that `progn` or supply a
value.

If a form is provably unreachable on every valid path, lang0 currently warns rather than rejecting
it solely for that reason. A form reached through a branch-if's false continuation or another valid
path is not unreachable merely because a different path transfers away. This warning does not make
an invalid branch target or another independent source error valid.

## Initial first-class function boundary
A name identifying a function that needs **no captured state from an enclosing lexical activation**
can be used as a function value. Such a reference may be bound to a variable, passed, and returned;
the name itself stays fixed even if a variable holding its reference is subsequently rebound.
Returning the value can carry a reference outside the name's lexical scope without making the name
itself visible there. A function value preserves its function's full call signature, including
argument transport and return behavior; invocation must honor that signature and call boundary,
not behave like a raw `b` into its body. Source type grammar provides a signature-bearing type for
such values, recording parameter restrictions, transport, source result type (or `void`), and
fixed return footprint. Function types are structurally equivalent when those resolved
signature components match, independently of parameter variable names and function identity.
Type aliases are transparent to canonical source-type identity. The eligible function value
itself is an opaque 32-bit one-register value, not a source-visible code address or a
return footprint selected by the named function. Its physical encoding, further lifetime
rules, and code-residency requirements remain open.

For this initial design, a returned or otherwise first-class nested function must not need
parent-local variables or parameters captured from a particular invocation. A nested function with
no such dependencies is eligible. A nested function **may** refer to parent-local state and be
called directly while the relevant parent activation is available; that function's definition and
direct call are not errors merely because it reads the parent scope. Only attempting to turn such a
function into a first-class value is rejected until closure/environment support exists. This
restriction is about carrying captured *lexical activation* state in a value, not a blanket
prohibition on separately defined nonlocal data whose access and lifetime are specified elsewhere.
A direct call to a nested function that uses parent-local state receives an implicit activation
link to the relevant live parent invocation, without an extra source operand or declared parameter.
The link does not make the function a first-class closure or permit access after that invocation
ends. Its machine representation and lowering remain open; no captured environment object is
assumed to exist as a source-level value.

Schematic source with placeholder **type spelling**: both result declarations below
specify a 32-bit ordinal result with the established `g0` return footprint.

```lisp
(routine [outer] "" (result <word-ordinal-type> 1) ()
  (bind ?counter 0)
  (routine [advance] "" (result <word-ordinal-type>) ()
    (bind ?counter (addo ?counter 1)))
  (call [advance]))
```

The direct call supplies no source argument for the link; `[advance]` updates the binding owned by
the live `[outer]` invocation. Its final `bind` yields the updated ordinal, and the outer call yields
that result. This illustration fixes neither the link's machine representation nor
the placeholder source-type spelling.

Lang0 exposes one `call` operation for named and variable-held function targets:
`(call [function] <arguments>...)` and `(call ?function <arguments>...)`, respectively. The target
is evaluated and retained before the arguments; if an argument rebinds `?function`, this call still
invokes the retained function while later calls see the new binding. Source does not distinguish
i960 `call` from `callx`. This shared shape does not turn a non-function body reference into a
callable function value or a `b` to a named body into a call. Each parameter is a fresh callee-local
binding initialized from its argument value; a callee's `bind` or `replace-lane` on that parameter
does not update the caller's binding. Shared globals and explicit writes through passed addresses
retain their separate effects. An ordinary call supplies one argument expression per declared
parameter; `$?name` does not splice a multifield and a wide-value argument does not expand into
word arguments. Variadic parameters and explicit argument expansion are separate deferred designs.
Machine arguments use at most `g0`–`g11`; without a declared function layout they start at `g0`
in source order without automatic padding or reordering. One-word and subword arguments each use
one register, with no subword packing; wide arguments use consecutive registers.
Even bases for double words and four-register-aligned bases for triple and quad words are preferred,
not mandatory. An unaligned wide argument is valid but receives a performance warning: after a word
in `g0`, a triple can use `g1`–`g3` rather than being silently moved to `g4`–`g6`. A later
one-register argument may still occupy an otherwise unused alignment gap, including an aligned
triple's fourth group slot. Unused gaps receive a warning, not silent repacking or an error.
An optional `(declare (register-layout ...))` header block belongs to the function's call contract:
it chooses parameter starting registers and may leave intentional gaps. It must name a starting
register for every parameter; omitting one is a source error at the function declaration, not an
implicit placement. Distinct parameters must have nonoverlapping register groups, including every
register in a wide value's consecutive group. An overlap is a declaration error, not a reason to
repack or shift either parameter. All direct and indirect register-passed calls use that layout;
calls have no layout annotation or per-call choice or adapter. Functions without a declared layout
retain sequential placement. Mappings identify parameters by variable name rather than
position; their exact inner syntax remains open.
An explicit layout must fit every parameter within `g0`–`g11`, even with intentional gaps;
otherwise the function declaration is a source error, not an all-stack fallback.
Register placement does not change source evaluation order. Regardless of the inner layout
operands, the compiler lays out remaining runtime argument-expression code in written expression
order, not register order. Without a declared layout, if the arguments do not fit in
`g0`–`g11`, all go in a caller-managed stack block, with its pointer passed in `g0` and no
register-passed prefix.
A wide value remains one source argument despite its multiword transport. The call site reports
that all arguments use memory; this diagnostic is not an error.
The block base passed in `g0` is 16-byte aligned. In parameter order, each byte argument uses a
1-byte field; each short argument uses a 2-byte field starting on a 2-byte boundary. One-word
values start on 4-byte boundaries, two-word values on 8-byte boundaries, and three- and four-word
values on 16-byte boundaries. The compiler inserts padding as needed to avoid costly boundary
crossings, without changing the register path. Adjacent narrow fields remain separate arguments
even within the same 4-byte memory region; they are not packed into one register value. Padding
contents are unspecified by default; callers need not initialize them, and parameter access uses
only its own field.

Argument transport is part of the function's call contract: its declared register layout,
sequential default, or default-only all-stack mode. An `extern-routine` exposes that contract
when the body is unavailable. An indirect call must have one known compatible transport contract
across its possible callees before lowering; it does not choose a layout or install an adapter at
runtime. Inner layout operands and how compatibility is established and checked remain open.

An indirect call also requires one statically usable invocation contract across its possible
retained callees before lowering: parameter count and restrictions, argument transport, source
result type (or `void`), and fixed return-register footprint. Parameter restrictions may differ
if the actual retained callee accepts each argument value on every reachable invocation.
The proof may use correlations between callee and argument values; it need not accept
impossible combinations. Overlap alone is insufficient. Each argument needs one
representation usable at the site; one transport contract, including
layout or stack-block fields, and one usable result contract must work without callee-specific
conversion, adapter, layout, or result interpretation. If the common contract cannot be established,
the indirect call is a source error at its call site. Each callable value preserves its declared
signature; the common contract belongs to the site. Every possible retained callee must declare
the same source result type (or all `void`) and fixed return footprint, even if the call result is
ignored. Equal footprints do not suffice for different types, and a later view or conversion does
not repair the call. Type-designator vocabulary, alias-resolution mechanics,
other compatibility rules, and proof mechanisms remain open. See the
[indirect-call result design](2026-12-18-lang0-indirect-call-result-identity-design.md).

An unannotated local may be rebound to callable functions with incompatible signatures; their
difference alone is not an error at either binding, even if the local is never called. Each
indirect call site checks the possible callable values retained when its target is evaluated,
across paths reaching that point. Later argument effects cannot change the retained target's
declared signature, but must be accounted for when proving argument acceptance. Different sites
may establish different common invocation contracts for the same local. If one such contract
cannot be established at a site, that call is the source error, not the earlier rebinding.
Declared parameter restrictions still apply to their bindings; this rule does not excuse
independently invalid assignments.

Each parameter explicitly restricts the type of argument it accepts with a bare source-type
designator after its variable, including the width of a fixed-width wide value. Type-designator
spelling remains open. Later `bind` updates must meet the same parameter restriction;
incompatible rebinding is invalid, while `replace-lane` preserves a declared wide width.
Ordinary locals may still change kinds or widths.
Initially, each parameter restriction admits exactly one source type; future differentiation of
functions by input or return types remains open, not present method overloading. Every function
explicitly declares a source result type (or `void`/`VOID`), whether it has an available body
or only an external declaration. Omitting the result declaration is invalid; omitting its count
is valid for every type. The compiler infers a fixed return footprint of zero through four
registers from that type. `void` and `VOID` are equivalent and use zero registers; a value
result uses one through four. Each reachable normal completion must match the declared type
and its inferred footprint rather than establish them by inference.
Each value-producing normal completion must yield the declared source type itself; sharing a
register count with a different type does not suffice. An explicit source view or conversion can
instead yield the declared type. A mismatch is a source error in the function body even when
no caller uses the result. Ordinary bare integral literals default to a 32-bit word type:
nonnegative values are ordinal and negative values are integer. A directly final literal may
instead take a compatible type and width from the result declaration if representable. This
does not type nested literals through a final `bind` or store.
Each admissible source result type fixes exactly one return-register footprint; an explicit
matching count is valid, while a different count is a source error at the function declaration,
not an alternative representation.
Returns use the fixed prefix of `g0`–`g3`: one register uses `g0`, two use `g0`–`g1`, three use
`g0`–`g2`, and four use `g0`–`g3`; `void` defines no returned register value.
Caller-frame stack storage is not a substitute for this return transport. A shared register count
is not sufficient to justify different source-type interpretations. Callers use the declared type
and footprint, without implicit bit reinterpretation, even for forward, recursive, or external
calls. The address type's one-register, 32-bit footprint is fixed; an eligible
first-class function value has an opaque one-register footprint. Other individual
type-to-footprint assignments, alias declaration and resolution mechanics, other literal
typing, and cross-unit identity-resolution and linkage mechanics remain open. Function
declarations across units compare resolved canonical source-type identity, not text or
matching register footprints. See the
[explicit function result design](2026-12-18-lang0-explicit-function-results-design.md) for
the focused boundary; see also the
[fixed result-footprint design](2026-12-18-lang0-fixed-result-footprint-design.md),
[exact body-result design](2026-12-18-lang0-exact-body-result-types-design.md), and the
[integral literal result design](2026-12-18-lang0-integral-literal-result-typing-design.md).

A locally encodable function known at the call site may use i960 `call` with an IP-relative
displacement. A named function outside the current translation unit instead uses `callx`, as does a
dynamic variable-held function target. A variable-held target may use direct `call` when the value
retained at target-evaluation time identifies the same locally encodable function on every reaching
path; argument effects cannot change this call's retained target. Otherwise it uses `callx`.
Effective-address calculation for `callx` is internal and may use a static target or a register
holding a target such as `[new]`. This does not extend source-level MEM effective-address items to
calls or make a function reference a raw source-level address. Cross-unit connection and
activation-link lowering remain separate questions; direct nested access to live parent locals
uses the implicit link described above.

Non-function body references may also be held in **local** variables: `(bind ?destination [check])`
is permitted when `[check]` resolves to a visible body name. `?destination` and `$?destination`
denote the same local variable in single- and multifield use. Such a reference may **not** be held
in a lang0 nonlocal/global variable (`?*destination*` or `$?*destination*`); “global” here does not
mean an i960 physical global register. A variable may be rebound without redirecting `[check]`
itself. A branch may use its current reference directly, as in `(b ?destination)`. A non-function
body reference must not escape the lexical scope in which its body's name is introduced. Binding or
rebinding an outer local with a reference whose name belongs to a nested scope, returning it across
that scope boundary, or otherwise propagating it outside the name's owning scope is a source error
at the propagation site, even if no branch later uses it. A reference to an active enclosing body
may be moved into an enclosing local if that body's name remains in scope there; this does not relax
the active-target restriction at a later branch.

For example, the final `bind` below is invalid even without a subsequent `b`:

```lisp
(progn [outer]
  (bind ?destination [outer])
  (progn
    (progn [inner])
    (bind ?destination [inner])))
```

`[inner]` belongs to the nested `progn`'s scope, but `?destination` is owned by `[outer]`; the
assignment would carry the non-function reference outside `[inner]`'s owning scope. This rule is
about reference escape, distinct from a branch's separate requirement for an eligible active target
and from the first-class rules for closed function values.

Holding a non-function body reference does **not** make that body a function value. A variable-held
callable function reference and a reference to a branch destination have distinct invocation,
control-flow, and validity rules. The restriction on non-function references in nonlocal/global
variables does not by itself settle whether closed function values can be stored in those variables.

At a variable-held `(b ?destination)` or branch-if, the target body is the one referenced by the
local variable's **current** value on the path that transfers, not necessarily the body originally
assigned to that variable. A branch-if evaluates its CCR dependency and performs its test first; it
reads its destination variable only on the taken path, after any preceding source-ordered effects. A
false test does not require the variable to have a value on that path and does not enter the target.
An unconditional `b` always uses its destination when reached.

**One fixed target per static branch site:** Before executing the code, the compiler or interpreter
must prove that on every reachable path that transfers at a given variable-held branch site, the
variable exists and its current value identifies the **same one** named body. That body must be the
current active body or an active enclosing body in the same activation on each such path, and the
transfer must satisfy the existing value-used-body restrictions. Both forward-entry cases below
are for directly named `b` sites only, not variable-held targets. For a branch-if, this proof
concerns its reachable **taken** paths; a false path does not use or validate the destination's
current value. Changes to the variable during earlier operand evaluation, including the
CCR-producing expression, must be accounted for. If the proof cannot establish one eligible body for
the site, the source is invalid before its effects execute. In particular, two possible bodies at
one transferring site are not accepted even if both are active, and an unbound, non-body, inactive,
or otherwise invalid destination on a transferring path is an error. This is a source-level proof
obligation, not a prescribed analysis algorithm.

The proven body identity allows fixed-target branch lowering at that site. A body reference held in
a variable does **not** request that an i960 `b` or branch-if instruction be rewritten with a
runtime displacement, nor does it become a raw machine address. The choice of fixed encoding or
private lowering labels remains a compiler responsibility. Genuinely runtime-selected non-function
body targets remain deferred; body-address representation and indirect-transfer lowering require
a separate lower-layer contract. This design does not extend MEM effective-address source forms
to accept body references.

## Future effective-address integration
A compiler may eventually allow the existing effective-address forms to consume a body reference as
a component of control-transfer operations, including calls. This possibility does not make `[name]`
a raw address at source level, does not make an arbitrary named body callable, and does not add a
legal operand to the current
[MEM-format effective-address draft](2026-12-05-lang0-mem-format-effective-address-arguments.md).
The forms, permitted body kinds, address representation, and call/return behavior require a later
specification.

## Control-flow example
The `progn` head and its optional name position are established; so are the branch-if's inline
deferred `body` head and its optional name position. Other heads and positions below follow their
separate contracts or remain illustrative. The `routine` head, result form, and header order are
established; type-designator spelling remains open. These examples use an enclosing,
optionally named `progn` body so the comparison and branch test both lie **inside**
the entrance being revisited:

```lisp
(routine [count-up] "" (result <source-result-type> <register-count>) ()
  (bind ?i 0)
  (progn [check]
    (bne (cc (cmpi ?i 3))
         (body
           (bind ?i (addi ?i 1))
           (b [check]))))
  ?i)
```

On first entry, `cmpi` establishes CCR state and `bne` tests it. If its body is taken, `?i` changes
and the explicit `b [check]` transfers to the start of `progn`'s body, where `cmpi` executes afresh.
When `bne` is not taken, control proceeds to `?i` after the `progn`. If the inner `b` is omitted,
the selected body has a reachable fall-off and the source is **invalid**: neither the named entrance
nor the enclosing branch-if supplies an exit for it.

Naming the *taken* `(body [taken] ...)` instead would identify that body's entrance, **after** the
branch test. A permitted self-transfer within that already selected body would not re-evaluate the
enclosing `cmpi` merely because that compare appears in the enclosing branch expression. This does
not grant entry to an unselected deferred body; an entrance name must not be mistaken for a request
to replay the containing expression.

Alternatively, a directly named branch-if destination can express the back-edge without an inline
taken body. The following working shape places both the update and comparison inside the named body,
so re-entry executes them again:

```lisp
(routine [count-up] "" (result <source-result-type> <register-count>) ()
  (bind ?i 0)
  (progn [check]
    (bind ?i (addi ?i 1))
    (bne (cc (cmpi ?i 3)) [check]))
  ?i)
```

When `bne` is taken, control restarts `[check]`; it does not select an inline taken body. When it is
not taken, execution continues after the `progn`. The binding of `?i` belongs to the enclosing
routine, so the update persists across re-entry; any binding owned by `[check]` would instead start
fresh. This illustration does not fix the result type's spelling; `be` and `bne` are both established
branch-if heads.

The named destination in this illustration could instead be a visible local `?destination` bound to
`[check]`, provided the single-target proof establishes `[check]` on every path where `bne` is
taken. If some taken paths could instead select another body, that variable-held branch-if is
invalid in the initial design even when the other body is also active.

An already selected inline body can instead exit **forward** to a visible, lexically later eager
named `progn`, without granting the branch-if itself a forward named destination:

```lisp
(progn
  (be (cc (cmpi ?left ?right))
      (body
        (st ?matched (effective-address (abase ?out)))
        (b [after])))
  (progn [after]
    (st ?marker (effective-address (abase ?trace))))
  (progn))
```

On a true test the selected body stores `?matched` and explicitly branches to `[after]`; on a false
test it is not entered, and sequencing reaches `[after]` directly. `[after]` belongs to the
enclosing scope and is an eager `progn` whose store's value is discarded; the final empty `progn`
makes the enclosing example complete as `void`. The two paths must each satisfy the target's
required bindings and any explicit `(cc ...)` use there; neither the body boundary nor the branch
automatically forwards live CCR provenance. A directly named `b` from an earlier effect-only eager
sibling body may also enter `[after]` under the separate rule below; a branch-if taking `[after]`
directly as its destination does **not** gain forward permission. Neither does a variable-held
branch.

The false path need not reach the forward target. Here it performs an effect and branches back to an
active body, while only the selected arm branches forward:

```lisp
(progn
  (progn [retry]
    (be (cc (cmpi ?left ?right))
        (body (b [after])))
    (st ?miss (effective-address (abase ?out)))
    (b [retry]))
  (progn [after]
    (st ?hit (effective-address (abase ?out))))
  (progn))
```

The true path skips the `?miss` store and the false-path back-edge; the false path executes both
without entering `[after]` on that pass. `[after]` is a later eager body used only for effects, not
for its result, and its entry still requires valid bindings and CCR uses. An observable effect
between the branch-if and target is not itself a reason to forbid the forward exit; it occurs only
on paths that actually execute that form. These branch paths do not implicitly join or forward
ambient CCR provenance into `[after]`.

An ordinary effect-only eager body may also branch directly to a later eager sibling whose result
is unused, without first entering a selected branch-if arm:

```lisp
(progn
  (bind ?x 42)
  (progn [first]
    (b [after]))
  (st ?x (effective-address (abase ?out)))
  (progn [after]
    (st ?x (effective-address (abase ?trace))))
  (progn))
```

Assuming `?out` and `?trace` have usable register-valued address results, `[first]` transfers
directly to `[after]`, skipping the middle store on that path. `[after]` reads the already
established enclosing `?x` and executes for effects; the final empty `progn` makes the enclosing
result `void`. The branch does not complete `[first]` normally or turn `[after]` into a call.
The store skipped on every valid path here receives the existing unreachable-form warning; an
alternate valid route could make it reachable. `st` is working instruction notation; the inline
`effective-address` and `abase` fields use the established EFA shape.

## Entry past a required binding
A body name being visible does not make every path to its entrance valid. In the following
illustrative sibling-body case, the branch skips the only `bind` that would supply `?x` before
`[second]` reads it:

```lisp
(progn
  (progn [first]
    (b [second]))
  (bind ?x 42)
  (progn [second]
    ?x)
  (progn))
```

**This transfer is invalid.** The compiler/interpreter must not invent a value for `?x` or proceed
as though the skipped binding executed. A path that reaches a use requiring a binding must actually
establish that binding before the use; a source-visible name or destination is not proof that its
required work occurred. This direct `b` has the newly eligible forward sibling shape, and `[second]`
is used only for effects, but the missing binding still invalidates the transfer.

The selected-arm forward exception does not bypass this independent requirement either:

```lisp
(progn
  (be (cc (cmpi ?left ?right))
      (body (b [after])))
  (bind ?x 42)
  (progn [after] ?x)
  (progn))
```

This `b` has the eligible forward **shape**, but its taken path skips the only binding of `?x`; the
read in `[after]` makes the source invalid. On the false path the binding executes before `[after]`,
which does not repair the taken path. If `[after]` instead contains `(cc ?state)`, every reaching
path must likewise carry a current, explicitly bound, live CCR producer; the branch does not
synthesize one.

## Initial explicit-branch targets
In the initial layer-0 design, an explicit branch to a named body entrance ordinarily targets only
the **currently executing body** or an **active enclosing body** in the same control-flow
activation. Such a branch is an explicit back-edge to an entrance, not an invocation of the body or
an automatic jump performed by its normal completion. Two bounded forward-entry cases permit a
**directly named `b`** to enter a visible, lexically later eager named `progn` in the same
activation, **used only for its effects**:

- A `b` inside an already selected branch-if `(body ...)` may leave that arm for the later eager
  body outside it. The arm's explicit-exit requirement remains in force on every reachable path.
- A `b` inside an ordinary eager `progn` used only for effects may leave it for a later sibling
  eager named `progn` in the same immediate parent. The target's result must also be unused.

The target's forms may produce values, but the target `progn`'s result must not feed an enclosing
expression or routine return. Intervening observable effects are skipped only on transferring
paths, not on paths that execute them. Required bindings must exist before each use on every
reaching path, and explicit CCR consumers at or after the entrance need a current live producer
on every reaching path. The transfer cannot escape any value-used body, including one evaluated
as the operand of `discard`: discarding its eventual value does not remove that operand's need
to produce a value. The target starts its own body-local bindings fresh, while enclosing bindings
keep their current values. Neither case permits entering an unselected deferred body or an
otherwise unavailable region. The branch-if's false continuation may reach a forward target
sequentially or transfer elsewhere; no such route is required. A name's visibility alone is
insufficient; these checks apply before execution. Forward `b` from other sites, variable-held
forward targets, and a general lazy-body form remain open.

The ordinary active-target restriction applies to a branch-if's **directly named or proven
variable-held** taken destination, without either forward-entry case. A true test transfers
as an explicit `b` to that active entrance; it does not select an inline deferred body. A false
test does not read a variable-held destination or enter the target: it reaches the next sibling
form without producing a CCR value. A later branch-if may explicitly use the same bound CCR value
if it remains live. A body reference does not replay a comparison outside its body, create a
function activation, or grant entry to a visible but inactive body.

Except for those two directly named forward cases, an explicit `b` to a sibling body, a body not
active on this path, or a deferred taken body that was not selected is **outside the initial
design**. This is a deliberate source-level restriction for legible execution flow, not a claim
that every other sibling branch would lack a value. The active-target restriction still applies
to `(b ?destination)` and the taken destination of a branch-if. A variable-held site must pass
the pre-execution single-target proof above; lexical visibility alone is not sufficient.

Normal sequential execution of sibling eager bodies and a branch-if's selection of its inline
deferred `(body ...)` are not explicit `b` transfers to a named entrance and are unaffected.
Selection alone does not supply the deferred body's required explicit exit. A branch from inside an
already selected deferred body to its own entrance is subject to the same active-body rule; it does
not re-run the enclosing branch test. Body-local bindings, path-sensitive CCR references, and the
restriction on escaping a value-used body follow below. This rule does not make a branch into a
function call or establish a new function activation.

## Fresh body-local bindings on entry
Every entry to a body, including a permitted branch back to its own or an active enclosing body's
entrance or either eligible direct forward entry, starts **fresh for bindings owned by that body**.
A value held by one of its local bindings on a previous pass cannot be read on the new pass until
that binding is established again. No old value or fabricated default fills the gap. The same rule
applies to nested bodies when they are entered again.

Bindings owned by a body *outside* the re-entered body keep their current values. In particular, a
`bind` inside the re-entered body that updates a visible enclosing binding remains an update to that
enclosing binding, not an implicit local shadow declaration; the updated value is available on the
next pass. A branch from a nested body to an active enclosing body abandons the nested body's local
binding values and begins a fresh entry for the target body's locals. This is a source-level
lifetime rule, not a requirement to choose any particular register-allocation or runtime storage
mechanism.

The compiler/interpreter must reject a path that reads a fresh body-local binding before a binding
has been established on that entry, even if a previous pass assigned it. The restriction below keeps
explicit named-body transfers out of bodies whose results are being consumed; it applies equally to
a branch-if with a directly named or proven variable-held taken destination. CCR uses after
permitted transfers follow the path-sensitive rule below.

## CCR references on re-entry
A CCR consumer in a named body may use an explicit `(cc ?state)` from an enclosing binding after
normal entry, a permitted back-edge, or either eligible direct forward entry. On **every** path
reaching that consumer, `?state`'s current result must have CCR provenance from a producer whose
AC.cc version is still live. Different paths or passes may supply different producer executions; the
body need not perform a fresh comparison merely because it was re-entered. A body-local `?state`
starts fresh on each entry and must be established again before use. The branch neither forwards
ambient CCR provenance nor restores a previously clobbered state. See the
[CCR-state reference design](2026-12-03-lang0-ccr-state-reference-design.md#ccr-references-at-named-body-entrances)
for a path-sensitive example. This does not relax target eligibility or value-used-body
restrictions.

## Explicit branches in value-used bodies
An explicit named-body branch that **escapes** a body whose result is being used as a value is
invalid. This applies to a body used as a `bind` right-hand side, as an operand, or in any other
value-required position: leaving it before normal completion abandons the pending value computation
and gives the enclosing consumer no result. No rule pretends the consumer completes without its
value, supplies `FALSE` or `void`, or silently skips it. This restriction applies whether the branch
uses `(b [name])` or `(b ?destination)`; a variable-held destination cannot make an escape valid.

For example, the following earlier suggestion is invalid, not a request to define a partially
completed `bind`:

```lisp
(progn [again]
  (bind ?result
    (progn
      (b [again])
      7))
  ?result)
```

The inner `progn` is used as the value for `bind`, so its branch to `[again]` escapes the value-used
body and is invalid. A branch-if with a directly named or proven variable-held taken destination has
the same restriction on an escaping taken edge; making the transfer conditional does not provide the
abandoned value. Either direct forward `b` case has an additional restriction: its target `progn` must
be used only for effects, not supply a value to a `bind`, another enclosing expression, or a
routine's final return. This is about use of the target's result, not whether its internal
operations may produce values. A **self-back-edge** to the entrance of the same value-used eager
`progn` is allowed: it restarts that body without escaping or abandoning the enclosing value
computation. This applies to directly named `b`, a variable-held `b` proven to have that one
eligible target, and a branch-if's directly named or proven variable-held self-destination on its
taken path. The transfer does not itself supply a result or guarantee that the body will ever
complete. Each re-entry starts body-local bindings fresh and must satisfy the usual
required-binding and CCR checks; a branch to an enclosing or sibling body that escapes the
value-used `progn` remains invalid.

In this illustrative source shape, the self-back-edge restarts the value-used `progn`; when `bne` is
not taken, execution reaches its last form and normally completes with the current `?count`:

```lisp
(bind ?count 0)
(bind ?result
  (progn [retry]
    (bind ?count (addi ?count 1))
    (bne (cc (cmpi ?count 3)) [retry])
    ?count))
```

Each taken edge skips the final `?count` and supplies no result to `?result`. The not-taken
continuation reaches the bottom of `[retry]`, whose final form supplies the value to `bind`.
No early breakout form is established. Explicit branches from bodies used only for their effects
remain permitted when their other target and lifetime rules allow them.

## Worked transfer-validity checks
Each row is a separate illustrative source shape; assume names and operands are otherwise
valid, `?a`, `?b`, and `?count` have suitable existing values, and both branch-if outcomes
are reachable. An outer `progn` is used only for effects unless a row says otherwise.
The checks concern source validity, not whether a permitted back-edge eventually terminates.
Body names remain visible throughout their immediate parent, but visibility alone does not
grant entry. The `routine` result type below is a placeholder for the established 32-bit
ordinal type, not a settled type-designator spelling.

| Case | Source shape | Transfer check |
| --- | --- | --- |
| V1 | `(progn [loop] (b [loop]))` | Valid: directly re-enters the currently active eager body. |
| V2 | `(progn [outer] (progn [inner] (b [outer])) (progn))` | Valid: `[outer]` is an active enclosing body. |
| V3 | `(progn (progn [first] (b [after])) (progn [after]) (progn))` | Valid: direct `b` from an effect-only eager sibling to a later effect-only eager sibling. |
| V4 | `(progn (be (cc (cmpi ?a ?b)) (body (b [after]))) (progn [after]) (progn))` | Valid: direct `b` from an already selected arm supplies its explicit exit to a later effect-only eager body. |
| V5 | `(progn [loop] (bind ?destination [loop]) (b ?destination))` | Valid: the current reference has one proven active target at the static `b` site. |
| V6 | `(progn [loop] (be (cc (cmpi ?a ?b)) [loop]) (progn))` | Valid: the taken edge re-enters an active body; the false edge reaches the next form. |
| V7 | `(progn (bind ?result (progn [retry] (bne (cc (cmpi ?count 3)) [retry]) 7)) (discard ?result))` | Valid: a taken self-back-edge restarts the same value-used body; a false edge reaches its final value. |
| V8 | `(progn [loop] (bind ?destination [loop]) (be (cc (cmpi ?a ?b)) ?destination) (progn))` | Valid: the taken path reads one proven active target; the false path does not read it. |
| E1 | `(progn (bind ?destination [after]) (progn [first] (b ?destination)) (progn [after]) (progn))` | Invalid at `(b ?destination)`: a variable-held target gets no forward-entry exception. |
| E2 | `(progn (be (cc (cmpi ?a ?b)) [after]) (progn [after]) (progn))` | Invalid on the taken edge: a branch-if's named destination gets no forward-entry exception. |
| E3 | `(progn (progn [past]) (progn [now] (b [past])) (progn))` | Invalid at `b`: the completed earlier sibling is no longer active. |
| E4 | `(progn (be (cc (cmpi ?a ?b)) (body (progn))) (progn))` | Invalid when selected: the deferred body falls off its end without explicit transfer. |
| E5 | `(routine [f] "" (result <32-bit-ordinal-type> 1) () (progn [first] (b [after])) (progn [after] 7))` | Invalid: `[after]` is the routine's final value-producing body, not an effect-only forward target. |
| E6 | `(progn [again] (bind ?result (progn (b [again]) 7)) ?result)` | Invalid: `b` escapes the inner value-used `progn`, abandoning the pending `bind` value. |
| E7 | `(progn (progn [first] (b [after])) (bind ?x 7) (progn [after] (discard ?x)) (progn))` | Invalid at `?x`: the permitted forward shape skips the only binding required at the target. |

At a variable-held `b` site, two possible current targets on transferring paths are invalid
even if each is an active body; the proof must identify the same one target. A branch-if using
a variable-held target requires that proof only on its reachable taken paths: a false path
does not read the target. Valid re-entry starts the entered body's own bindings fresh while
enclosing bindings keep their current values; neither a previous pass's local value nor an
unproven CCR reference can repair a missing requirement at the target. These independent
checks still apply to the valid transfer shapes above. Naming a deferred taken arm never
authorizes entry to it before selection; the name must also be in scope at the branch site.

## Boundaries inherited from existing contracts
- The body remains an ordered sequence: observable effects occur in source order except where
  explicit control transfer changes the path. A name itself has no observable effect.
- `bne` consumes a proven live CCR-state reference. Re-entering a comparison executes a new
  comparison and establishes new CCR provenance; branching never restores a previously clobbered
  AC.cc state. An explicit reference to an enclosing binding remains usable only if its current
  producer is live on every reaching path.
- A selected inline deferred body has no normal-completion exit: every reachable path must transfer
  explicitly, and an empty body or reachable fall-off is invalid. A directly named `b` from that arm
  may target a visible, lexically later eager named `progn` used only for effects if entry is valid,
  skipping intervening effects on that path. An unmatched outermost branch-if can reach the target
  sequentially, but may instead take a different path; no false-path route to that target is
  required. Neither path supplies an ordinary or CCR value from the branch-if. A directly named
  or proven variable-held taken destination instead transfers to an active entrance. A directly
  named `b` from an effect-only eager `progn` may also enter a later eager sibling used only for
  effects, subject to the same binding, CCR, and value-used-body checks.
- Named entrances follow the existing lexical scope boundaries for visibility and lifetime without
  automatically changing `bind`: `bind` updates an existing visible variable or creates one in the
  nearest body-bearing scope. Body names remain fixed; closed function references can be variable
  values, and local variables can hold references to other named bodies. Fresh entry clears the
  previous values of bindings owned by the re-entered body; a non-function body reference cannot
  escape its name's owning scope, unlike an eligible closed function value.
- Source-visible instance-name destinations and compiler-generated internal labels have different
  roles. This draft does not require a one-to-one mapping between a name and a machine instruction
  or any particular i960 branch encoding.

## Decisions for further discussion
- **Using local body references:** Local variables may hold references to named bodies;
  `(b ?destination)` and a variable-held branch-if use the current reference only on paths that
  transfer. At each site, pre-execution validation must prove one and the same eligible active
  target on all such paths; otherwise the site is invalid, even if multiple possible targets are
  individually legal. Lang0 nonlocal/global variables may not hold non-function body references.
  Such a reference cannot escape the scope owning its target name: reject an assignment to an outer
  local, a return, or other propagation that would carry it out, even if no branch uses it. A
  reference to an active enclosing body may move into an enclosing local when its name remains in
  scope there. Genuinely runtime-selected non-function body destinations remain deferred until
  their body-address and indirect-transfer contracts are defined; neither branch instruction is
  dynamically re-encoded.
- **Function-value details:** Lang0 exposes one target-first `call` operation; the machine opcode is
  chosen internally. A locally encodable fixed function may use i960 `call`; a dynamic variable-held
  target or a static out-of-unit name uses `callx`. A variable-held function can use direct `call`
  only when its identity is provably fixed when the target is evaluated before argument effects,
  and the function is locally encodable. How are callable values represented and kept valid?
  Directly called nested functions access live parent locals through an implicit activation link;
  its lowering remains open. First-class conversion of such a function is initially an error;
  closure/environment support can later remove that restriction without changing its direct calls.
- **Effective-address integration:** If a control-transfer operation accepts a body reference
  through an effective-address form, which components and body kinds are legal, and how does this
  interact with the call boundary? No current MEM-format source form is extended by this draft.
- **Entry validity:** Explicit branches ordinarily target the current active body or an active
  enclosing body, whether named directly or held in a local variable. A directly named `b` may
  enter a visible later eager named `progn` used only for effects either from an already selected
  branch-if body or from an ordinary effect-only eager sibling body in the same parent. Both
  require valid bindings, live explicit CCR references, and no escape from a value-used body;
  skipping intervening effects is permitted. The selected arm still needs an explicit exit, and
  its false path need not reach the target. A branch-if may use a directly named or proven
  single-target variable-held active-body reference in place of its inline deferred body, but
  neither forward case. Other sibling and inactive-body targets remain outside the design; the
  skipped-required-binding case is independently invalid.
- **Re-entry and results:** Body-local binding values start fresh at each entry; enclosing bindings
  retain their current values. An explicit `(cc ?state)` may name different producers on different
  incoming paths only when the current result is live at its consumer on every path. An explicit
  branch escaping a value-used body is invalid because it abandons the pending value computation. A
  self-back-edge within the same value-used eager `progn` is allowed without itself producing a
  value. Reaching the bottom after any number of re-entries is its normal exit; the final form's
  existing contract determines its result. Completing early would require a separate breakout
  mechanism whose source and result contracts remain open. The exact analysis proving a single
  fixed variable-held target is an implementation question, not permission for runtime target
  selection.
- **Names and grammar:** Duplicate body names in one immediate parent or along its enclosing lexical
  scope chain are rejected before execution, regardless of reachability or path selection; nested
  shadowing is not permitted. The same body name may be reused in non-overlapping lexical scopes. A
  tagged body name resolves throughout its parent scope without a forward declaration, including
  before its body appears in source; resolution alone does not permit a branch to an ineligible
  target. What is the exact name position for a routine's implicit body, and what are the conditional
  branch heads beyond `be` and `bne`? Both established heads select a live CCR value before their
  one taken destination. The lifetime/extent of the translation-unit scope for top-level named
  bodies is deferred; naming across translation units remains open. Directly named and proven
  single-target local-variable alternatives are established; genuinely runtime-selected
  non-function body targets remain deferred.

None of these open decisions changes the core distinction: the body's name identifies an entrance;
the branch supplies the transfer; the body's end alone does not.
