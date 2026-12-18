# lang0 global variables — discussion design
Status: Agreed source-level direction for discussion, not an approved grammar or implementation
specification. Declaration spellings below are illustrative. This design extends the
[lang0 contracts](2026-12-03-lang0-contracts.md),
[structured-language draft](2026-12-02-i960-structured-language-design.md), and
[named-body draft](2026-12-09-lang0-named-body-entrances-design.md).

## Purpose and boundary
A global is a shared name whose binding belongs to no executable body. It is not an i960 physical
global register, necessarily a block of memory, or an implicit address of storage. A body can refer
to it without owning it; entering, leaving, or re-entering a body does not create or reset it. The
translation unit supplies the source-level declaration context, not an executable initializer body
or a prescribed runtime storage layout.

This first design covers names declared and used within one translation unit. It distinguishes
constants from mutable shared variables without changing the syntax of their variable references or
requiring a mutable global initialized from a constant to use a particular memory layout.

## Declaration and resolution
A global declaration occurs at translation-unit level, outside all executable bodies. It names a
`?*name*` binding, explicitly designates that binding **constant** or **mutable**, and supplies an
initializer that must be a compile-time-constant expression. Neither designation is inferred from
the initializer's spelling or value; a mutable global initialized to `42` remains mutable. An
omitted designation or initializer is invalid in this initial design. The exact declaration head,
qualifier positions, and translation-unit source grammar remain open.

Within that unit, the declared name resolves in every body, including nested bodies, regardless of
whether its use precedes the declaration in source order. `$?*name*` denotes the same binding as
`?*name*`, following the existing variable convention; it neither declares a second global nor
converts the global's value into a multifield. Local `?name`/`$?name` tokens are distinct from
`?*name*`/`$?*name*`; a `bind` to an undeclared global does not implicitly introduce one in the
nearest body. Two declarations of the same global in one unit are a source error regardless of their
qualifiers, positions, or whether any body uses them. Cross-unit lookup and linkage are not specified
here.

An initializer may use literals, accepted compile-time expressions, and constant globals in the same
translation unit, including ones declared later. It cannot depend on a mutable global merely because
that global's initializer is constant. Constant-global dependencies must be acyclic, and each
initializer must be provably reducible to a determined value before execution; a dependency cycle or
an expression not established as compile-time constant is an error. The full domain and
classification of compile-time expressions remains a separate open question in the
[lang0 contracts](2026-12-03-lang0-contracts.md).

An eligible user-defined call with known arguments is evaluated automatically in an
initializer when its reached path has no runtime-mandatory operations or observable runtime
effects and yields a determined value. No separate evaluation-intent annotation is needed; the
function still declares its result contract. A call that cannot be fully resolved before execution
remains invalid here, even though it may run in an ordinary expression. A future explicit
declaration of intent is a separate topic.

The following is illustrative notation, **not final grammar**:

```lisp
(global constant ?*limit* 42)
(global mutable ?*count* 0)
(global constant ?*next-limit* (+ ?*limit* 1))

(routine [step] ()
  (bind ?*count* (addi ?*count* 1))
  ?*limit*)
```

The declaration forms belong at unit level, not inside `[step]`. The illustrative `routine` omits
its required result declaration because its syntax remains open. The example does not settle
routine syntax, constant-expression operators, or all operand constraints of `addi`.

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
address of any storage chosen by an implementation; no address-of-global operation is added here.

## Supported values and diagnostics
This design does not grant every specialized value kind global lifetime. Existing restrictions
remain: an effective-address item cannot be stored in a nonlocal/global binding, and a non-function
named-body reference cannot be held in one. Eligibility of CCR-provenance results, wide
register-lane groups, and first-class function values for global bindings needs their own
representation and lifetime contracts; the global declaration alone does not make them eligible.

The current `replace-lane` contract only targets existing body-local wide-value bindings, including
wide-valued routine parameters; it does not accept a global target even if that global is declared
mutable. This does not decide future eligibility of wide values in globals or their representation
and lifetime.

Declaration resolution, mutability, compile-time eligibility, and initializer cycles are checked
before the invalid source has effects. An undeclared global use or `bind` target, duplicate
declaration, missing qualifier or initializer, write to a constant global, unsupported initializer,
or unprovable initializer value is rejected. A constant's source-level availability and a mutable
global's pre-body readiness do not justify fabricated values or hidden execution of a user
expression.

## Layering and deferred work
The language contract requires a lower-layer account of persistent shared mutable state and of how
its initial value is ready before body execution. The compiler/interpreter cannot supply those
missing source-layer capabilities by an unexplained special case: their lower-layer expression must
be specified before this feature is implementable. Assembly storage-reservation directives such as
`space` or `word` are possible implementation tools, not the source-level meaning of every global. A
higher-layer declaration may hide such mechanics only after its lower-layer dependencies are
established.

The precise translation-unit wrapper and unit instantiation lifetime, physical placement or
allocation, and cross-unit linkage are deferred. Runtime-computed initializers require a separate
explicit ordering and invocation design; they are not permitted here. Concurrent access,
synchronization, and atomicity are also outside this contract: the `mutable` qualifier does not
promise thread safety. This design does not redefine how local bindings are introduced, how
functions are called, or how a body name identifies an entrance.
