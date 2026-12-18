# Lang0 explicit result discard — working design
Status: Source-language design agreed for discussion. This defines a focused layer-0 operation,
not an early-return mechanism or a complete classification of lang0 result kinds.

## Purpose and source form
Lang0 stores yield the value supplied to them. When a store is the final form of a routine, the
routine consequently returns that value. A programmer can already place a final empty eager
`(progn)` after the store to complete as `void`; that does not say directly which result was meant
to be ignored. An explicit discard makes the intention visible at the value-producing form.

The source form is `(discard <value-expression>)`. `discard` is a layer-0 head that takes exactly
one value-producing expression. It evaluates the operand once, preserves all of its effects, ignores
its resulting value, and completes normally as `void`. It supplies no ordinary value, Boolean
`FALSE`, or return-register value. This form may appear anywhere an ordinary `void` form is legal,
not only at the end of a routine; it is invalid wherever the enclosing operation requires a value.

The operand must produce a usable source value under its own contract. A `void` operand has no
value to discard and is invalid, as is a CCR-only comparison with no ordinary value. Discard does
not turn an EFA item or an unmaterialized CCR dependency into an ordinary value, and cannot be
used to evade their existing use and lifetime rules. The operand's other type, width, and
compatibility requirements still apply.

## Completion and effects
A reached `(discard <value-expression>)` executes the operand, including its nested operand
effects and any explicit machine-facing instruction. The operand's own result contract does not
change: a store still produces its input value and performs its memory access; a load still performs
and completes its memory access; an explicit register-only arithmetic instruction remains emitted.
Discarding a returned call value does not change the callee's declared result contract. Compiled
and interpreted execution must agree on the source-visible effects and their order.

If `discard` is the final normally completing form of a routine, the routine completes as `void`
after evaluating the operand. The established rule requiring one declared result contract on
every normally completing path still applies: a `void` path cannot alternate with a
value-returning path in that function, and every value path must yield the declared source type
itself. A routine whose normal paths all complete as `void` has no return-register value. A call
used as the operand keeps its own result type and footprint.

If `discard` ends a selected branch of a higher-layer `if`, that `if` retains its existing
`FALSE` fallback for a `void` branch. `discard` itself does not yield `FALSE`.

Discard is **not** an early return, an exit from a selected deferred `(body ...)`, a branch, or an
early completion of a value-used eager `progn`. Control continues normally after `discard` wherever
its enclosing context permits. A terminating branch or a fault path cannot be made into a normal
`void` completion by wrapping it in `discard`; independent exit and reachability rules remain.

For illustration only, `(discard (stq ?value <EFA>))` would perform the store and complete as
`void`, whereas an unwrapped final `(stq ?value <EFA>)` returns the store's input value. `stq` and
`<EFA>` are working illustration notation, not newly approved operand grammar.

## Diagnostics
An explicit `discard` acknowledges the unused result of its **direct value operand**. Suppress an
unused-result or unused-outputs warning that would otherwise be issued solely because that
direct operand's result is ignored. For example, the ordinary unused-load warning is suppressed
for `(discard (ld <EFA>))`, and the unused-output warning is suppressed for a directly wrapped
register-only arithmetic instruction. A standalone store already has no discarded-result warning.
These warning changes do not permit removal of any reached instruction, memory access, or operand
effect.

Discarding the result of `(bind ?x ...)` does not read `?x`: if that assigned value is never read
before overwrite or scope exit under the established rule, its never-read-binding warning remains
at `bind`. Nor does an outer `discard` silently suppress warnings on other nested forms whose
results are ignored within its operand. A CCR-only comparison still requires a meaningful CCR
consumer; discarding it is not such a consumer and remains invalid. Existing source errors,
including `void` in value-required positions and incompatible routine completion paths, are
not warning-only conditions and cannot be suppressed by `discard`.

## Boundaries left open
This design does not classify other forms as `void`, provide a routine header annotation, or
establish an early-return or breakout operation. The
[exact body-result design](2026-12-18-lang0-exact-body-result-types-design.md) specifies the
function-completion check, while the
[indirect-call result design](2026-12-18-lang0-indirect-call-result-identity-design.md) specifies
matching possible callees. Operand-specific contracts beyond the value-versus-`void` boundary
remain in their respective drafts.
