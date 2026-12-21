# Lang0 condition-code dependencies — working specification
Status: Working specification for the agreed source-level direction, not an implementation plan or a
finalized grammar. Open decisions are called out below. Example spellings and positions remain
illustrative where not otherwise established; `progn` is the settled head for eager ordered bodies,
and `body` is the settled head for a branch-if's inline deferred taken body. Optional `[name]`
immediately follows either head. This document extends
[the lang0 contracts reference](2026-12-03-lang0-contracts.md) and
[the structured-language draft](2026-12-02-i960-structured-language-design.md).

## Problem and boundary
On the i960, the condition code is a field of the arithmetic controls register (AC.cc). Compare
instructions such as `cmpo` and `cmpi` establish it implicitly; branch-if instructions inspect it
implicitly. A source tree that records only explicit instruction operands cannot express the
compare-to-branch dependency or protect it from another CCR writer.

Lang0 exposes this *dependency* without requiring a machine instruction to copy the condition-code
bits into a general-purpose register merely to pass them to a conditional consumer or another
carry-dependent operation. This specification focuses on compares, explicitly selected CCR values,
and sequential branch-if fallthrough, and establishes the source of an initial carry and the result
projections of `addc` and `subc`. Exact carry values, initialization sequences, and wide-word
assembly still need subsequent design. Higher-level `if` lowering is outside this scope.

The `classr`/`treat-as-ccr` forms in `cortex/condition-code-propagation.l0` are exploratory. This
draft does not establish how `classr` status would become a CCR value or whether `treat-as-ccr` is
an operation; the examples below use specified CCR-producing comparisons.

Machine `classr` and `classrl` write the AC arithmetic-status field, not AC.cc, as described in the
[i960 floating-point notes](../../../i960/FloatingPoint.md). Layer 0
`classr` accepts binary32 or extended real; `classrl` accepts binary64 or extended real.
Either uses an FP-register operand for extended real, and each directly yields an ordinary
32-bit ordinal containing the classified `sXYZ` field in bits 3–0. As the
[lang0 numerics notes](../../Numerics.md) describe, zero-mask `modac 0, 0, <temp>` obtains the
full AC word without changing AC; `extract` then isolates arithmetic status immediately after
classification. The result is a stable value, not a live arithmetic-status or CCR dependency,
and `read-cc` instead isolates AC.cc bits 0–2. The
[i960MC manual](../../../manuals/i960/271081-001_80960MC_Programmers_Reference_Manual_Jul88.pdf)
defines the four-bit arithmetic-status field in AC bits 6–3 as `sXYZ`: bit 6 carries the
operand sign, and bits 5–3 carry the class code. Its `classr`/`classrl` table assigns
codes `000`–`110` but not `111`. No separate arithmetic-status reference or read operation is
established by these classification forms.

## Results and the `(cc ...)` projection
- A CCR-state reference identifies the AC.cc state established by a particular instruction. It is a
  compiler/interpreter dependency description, **not** a snapshot of the bits, an allocated general
  register, an ordinary integer, or a Boolean. The hardware still has only one AC.cc field.
- An operation result may be an ordinary value, a CCR value, or a composite with explicitly
  selectable components. A compare produces a CCR value but no ordinary word. `addc` and `subc`
  produce a destination word and a separate CCR component from **one execution**. Their CCR
  component requires explicit `(lane 1 <result>)` selection, even if the result is bound; the
  destination word is selected by `(lane 0 <result>)` or the existing bare-result word convention.
- `(cc <CCR-value>)` accepts a CCR-valued expression only. It identifies a live AC.cc dependency
  without reading, copying, materializing, or changing the field. `(cc (cmpi ?a ?b))` and
  `(cc ?comparison)` for a bound compare are valid shapes; `(cc (lane 1 ?step))` selects an
  `addc`/`subc` successor. `(cc ?step)` on the composite result is invalid, as is `(cc ...)` on
  an ordinary word merely because its producer inspected or preserved AC.cc.
- A CCR value can be bound and later selected with `(cc ?name)` if the binding's current result
  remains CCR-valued and its producer is still live. A reference does not persist physical AC.cc
  state: a later writer, call, or unknown clobber makes it stale. A missing CCR value is an error,
  not a request for ambient CCR or an implicit `FALSE`. A CCR value cannot serve as an ordinary
  arithmetic operand.
- A CCR-only instruction must have a meaningful use of its CCR result on **at least one reachable
  path**. A standalone discarded compare is an error; binding it but never consuming its CCR result
  is also an error. Direct nesting or binding may carry the result to a later branch-if, test-if,
  fault-if, carry-dependent operation, or other defined conditional consumer. Converting AC.cc into
  an ordinal through explicit bit-pattern materialization does **not** satisfy this meaningful-use
  requirement, even if the ordinal is later read. A `(cc ...)` projection that is itself discarded
  does not count either. There is no requirement that every path after the producer consume it.
- A CCR reference is not an ordinary return value. A routine cannot return AC.cc contents by ending
  with a CCR-only result or projecting one into its final value position. To return information
  derived from AC.cc, the routine must first obtain an ordinary value through a defined operation,
  such as a test-if instruction's predicate result or `read-cc` for its exact bit pattern.
  A CCR-only producer used solely by `read-cc` remains invalid under the meaningful-use rule
  above; a qualifying conditional or carry-dependent use must also be reachable. `lane 1` does
  not perform materialization.
- As with existing `bind` rules, a variable's current result can change after rebinding. The
  selector examines that current result; it does not acquire the CCR provenance of an earlier value
  of the same variable.

## Compare producers and conditional consumers
Compare forms such as `cmpo`, `cmpi`, `cmpr`, and `cmprl` establish new AC.cc state according to
their instruction-specific semantics. A branch-if consumes a proven, live CCR-state reference in
its **first operand**, before its one taken destination: a nonempty deferred `(body ...)` containing
operations and an explicit exit for its taken path, a directly named body, or a local variable
proven before execution to refer to the same one eligible active body on every reachable taken path.
`be` and `bne` are the established source heads for equal- and not-equal-condition
branch-ifs; both take an explicit `(cc ...)` operand before the destination. Other
conditional-branch heads remain open. A true test of either body-reference alternative
transfers as an explicit `b` to that entrance; the i960 branch still reads AC.cc
implicitly and uses a fixed displacement. The source-level reference is a
dependency, not an extra encoded operand. The branch condition comes from the
specific branch-if instruction's condition-code test, not from converting
the compare to a Boolean.
Genuinely runtime-selected non-function body targets remain deferred; variable-held targets
must satisfy the fixed-target proof and do not request dynamic instruction re-encoding.

```lisp
(progn
  (be (cc (cmpo ?left ?right))
      (body
        (st ?equal-value (effective-address (abase ?out)))
        (b [after])))
  (bind ?comparison (cmpi ?left ?right))
  (be (cc ?comparison)
      (body
        (st ?equal-value (effective-address (abase ?out)))
        (b [after])))
  (progn [after]
    (st ?after-value (effective-address (abase ?marker))))
  (progn))
```

`?left`, `?right`, `?equal-value`, and `?out` use the established binding convention. `body` is the
head for a branch-if's inline deferred taken body: its ordered forms execute only when the condition
is met, not as an eagerly evaluated value operand. An optional `[name]` immediately follows `body`;
these examples use unnamed taken bodies. Their explicit `b [after]` exits target the visible later
eager `progn`, whose result is discarded before the final empty `progn` completes the example as
`void`; if neither test is taken, ordinary sequencing reaches it. That false-path route is
illustrative, not required for a valid forward exit. These examples do **not** define user-visible
names for the taken bodies. The head does not define a general lazy ordered-body form. An ordinary
bare symbol remains a symbol value, not an implicit label; reserved `TRUE` and `FALSE` are Boolean
values.

Here and in the examples below, `st` is working instruction notation; address variables used in
`abase` are assumed to have usable register-valued results, not constant-valued literals.

In contrast, a bare `(cmpo ?left ?right)` as a discarded body form is invalid even though the
hardware would write AC.cc. Binding that result without ever using `(cc ?comparison)` as a
dependency for a CCR consumer is invalid too. The compiler must not let a later consumer infer that
it should use this ambient state.

Test-if instructions are also CCR consumers: they test the live referenced AC.cc state against the
selected instruction's condition, including its instruction-specific unordered case, and produce an
ordinary register-valued word: **1** when the condition is met, **0** otherwise. This materializes
one condition-specific view, not the AC.cc bits or the full condition-code pattern. A test-if
instruction does not modify AC.cc, but its 1/0 result is only an ordinary word, not a CCR value:
`(cc ?tested)` after `(bind ?tested (teste (cc ?comparison)))` is invalid. Another test can instead
use `(cc ?comparison)` while that original CCR value is live. A later clobber does not alter the
previously produced 1/0 word, but does invalidate the original CCR reference. Test-if does not
create a new CCR version, save the state, or change the result of another test.

The 1/0 word is numeric, not a Boolean. A higher-layer `if` requires a Boolean expression, so its
use as a condition requires an explicit numeric-to-Boolean conversion: zero becomes false, and any
nonzero numeric word becomes true. The conversion yields Boolean `FALSE` or `TRUE`, not numeric
0 or 1 and not an ordinary symbol. A separate explicit conversion maps Boolean `FALSE` to numeric
0 and Boolean `TRUE` to numeric 1 as a 32-bit ordinal; neither direction is implicit. Machine
instructions do not directly emit Boolean values. Boolean `FALSE` has the 32-bit runtime
encoding `0x00000000`, and `TRUE` has `0x00000001`; matching numeric conversion results
do not make a numeric test-if word Boolean. These conversions do not convert `(cc ...)` or
change the live CCR dependency; target-type spellings and floating-point conversion remain open.

Fault-if instructions are **effect-only** CCR consumers, not another way to materialize a predicate
word or extract AC.cc. On a triggered condition, a fault record is constructed that includes the CCR
among other state; the faulting edge leaves the normally trackable control flow of the function. The
record allows a handler to return to the fault point and restores the CCR if it does return. Lang0
does not promise that the handler will return or treat fault handling as an ordinary trackable
in-function branch. On a non-triggered condition, ordinary execution continues after the fault-if. A
fault-if at the end of a selected `(body ...)` is not its explicit exit: the source must provide an
explicit transfer for the continuing path, without assuming the fault handler will not return.
Intentionally non-resuming execution would need an explicit source-flow stipulation with its own
future contract; it is not inferred from fault-if. A pre-fault CCR reference remains live on a
resumed path only if that path is proven to restore the reference's saved CCR state and no
intervening CCR writer occurs before its next use. Neither a fault record nor an uncertain
handler return alone establishes liveness. This uncertain fault path is not a reason to
prohibit generating a fault-if. The return location, record layout, and further
handler/resume details remain open. Fault-if produces no CCR value on its
non-triggered continuation; whether a separately bound earlier CCR value remains live after a
non-triggered fault-if depends on its instruction-specific effects. Other conditional consumers
likewise require their own contracts.

## Branch-if fallthrough sequences
A branch-if has a taken edge to its deferred `(body ...)` target or to a directly named or proven
single-target variable-held active-body entrance. On a false test it skips the target and continues
with the **next sibling form** in the containing ordered body. A branch-if is a control-flow form,
not an expression operand: it yields neither an ordinary value nor a CCR value on either edge.
Writing `(cc (be ...))`, using a branch-if as another branch-if's CCR operand, or binding its
not-taken result is invalid. Branch-ifs may still occur as separate forms inside a selected body.
Successive tests are written in execution order and name the same earlier CCR value explicitly:

```lisp
(progn
  (bind ?comparison (cmpi ?left ?right))
  (be (cc ?comparison)
      (body
        (st ?equal-value (effective-address (abase ?out)))
        (b [after])))
  (bg (cc ?comparison)
      (body
        (st ?greater-value (effective-address (abase ?out)))
        (b [after])))
  (progn [after]
    (st ?after-value (effective-address (abase ?marker))))
  (progn))
```

`cmpi` establishes state C0 and binds its CCR value. `be` tests C0; if taken, its selected body
explicitly leaves for `[after]`, so `bg` is skipped. If not taken, execution skips the deferred
body and reaches `bg` as the next sibling form. `bg` tests the same C0 through another explicit
`(cc ?comparison)`; neither branch has produced or forwarded a CCR value. If neither test is taken,
ordinary sequencing reaches `[after]`. The compiler may use the failed `be` test to reason about
reachability, but cannot replace explicit source control flow or infer an ambient CCR value.

`bg` is a provisional conditional-head illustration; only `be` and `bne` are established here.

The `be` instruction consumes the CCR reference by **performing its test**, regardless of whether
the branch is taken. Its fallthrough can represent the remaining conditions the program does not
care to test; it has no obligation to pass the reference to another consumer. Similarly, when a
producer precedes an independent path split, it is enough for a real CCR consumer to be reachable on
one path. An untaken or unchosen path need not perform a redundant test solely to satisfy the
producer-use rule.

`(body ...)` groups its ordered operations as a separate taken path, not an eagerly evaluated
operand between the branch and its next sibling. A selected body **must explicitly leave on every
reachable path**: an empty body or a path that falls off its end is invalid. Its final store value
does not complete the arm or create an automatic edge to the next sibling. In the example each
selected arm explicitly uses `b [after]` to reach the visible, lexically later eager `progn` for its
effects, not its result. The false path can execute intervening forms, transfer elsewhere, or reach
`[after]` sequentially. A taken `be` skips `bg` because it transfers, not because the compiler
supplies a source-level shared join. Lowering may use private labels to implement these edges but
must not invent an unconditional branch solely to join an arm lacking an explicit exit.

A branch-if whose taken destination is a directly named or proven single-target variable-held active
body differs from a deferred taken body: its true edge is a source-level `b`-equivalent transfer
rather than selection of an arm that must explicitly exit. Its false edge skips that target and
continues with the next sibling form; it does not read a variable-held destination or produce CCR
provenance. The CCR dependency and test execute before the destination is used on a taken path;
any source-ordered effects that change the variable must be included in the pre-execution proof
of its one fixed target at this site. The named entrance starts fresh for bindings owned by that
body; explicit CCR uses there must have a live producer on every reaching path. The target
restriction and the rules against escaping a value-used body apply exactly as for an explicit `b`;
a self-back-edge within the same value-used eager `progn` is permitted when its entry and
path-sensitive CCR uses are valid. That edge produces no value. If execution later reaches the eager
`progn`'s bottom, it completes normally under its final form's existing result contract; an early
completion with a result would need a separate breakout mechanism, not the branch-if. The
direct-name forward `b [after]` permissions apply inside an already selected inline arm or from
an effect-only eager body to its later eager sibling in the same immediate parent, not to a
branch-if's directly named or variable-held taken destination. Referring to a target neither
implicitly repeats an earlier comparison nor creates a function call. A runtime-selected branch
destination would require a separate lower-layer contract.

The not-taken continuation is **not a value merge**. An operation inside a selected body may produce
a value under that operation's own contract, but the selected path must explicitly transfer before
the body's end. Neither that value nor the unmatched path becomes a branch-if result. A branch-if
cannot satisfy an operand or `bind` right-hand side, and supplies neither implicit `FALSE` nor
forwarded CCR provenance. A higher layer can construct an ordinary result through explicit bindings
and a later value-producing expression; its exact lowering remains to be specified.

No CCR provenance is automatically forwarded into or out of a body, even if hardware AC.cc happens
to remain unchanged. Explicit use of an in-scope reference still requires the usual liveness checks.
The [named-body draft](2026-12-09-lang0-named-body-entrances-design.md) describes entrances; body
results outside branch-if sequences and any unmatched-body spelling are separate design decisions.

## Provenance, liveness, and stopping rules
- CCR values originate in instructions establishing AC.cc or in explicit CCR-component selections
  such as `(lane 1 ?step)` from `addc`/`subc`. Children execute left-to-right: a later CCR writer
  supersedes an earlier one. A parent which merely preserves or consumes AC.cc does not thereby
  acquire a CCR-valued result; test-if and branch-if cannot forward one. A possible clobber
  invalidates a previously selected reference.
- CCR provenance does **not** arise from an unrelated expression merely because the machine happens
  to retain AC.cc. Bind an actual CCR value for reuse across CCR-preserving work; body boundaries
  do not automatically pass ambient state along.
- Function entry has no usable inherited CCR provenance: the i960 calling convention does not
  promise preservation of the condition code. An ordinary call inside a function also ends reliance
  on the previous AC.cc version unless a later operation explicitly establishes a new one. Unknown
  CCR effects, including unannotated assembly, cannot be assumed to preserve it.
- A CCR consumer requires both provenance and **liveness on every path that reaches that consumer**;
  this does not require a consumer on every path leaving the producer. The reference itself is not a
  copy; if another operation overwrites AC.cc, the old reference is stale even when its binding
  remains visible. At control-flow merges or after separately executed bodies, no CCR state is
  implicitly propagated. The explicit path-sensitive rule for named-body entrances below does not
  require the same producer on every incoming path; other kinds of merge still need their own
  contracts.
- The existing left-to-right observable-effect rule applies to operands and to operations within a
  selected body. A nested compare executes before the enclosing branch's test, but a deferred body
  executes **after** that test and only on the taken path; an unselected body has no effects.
  Lowering may rearrange independent pure work, but not change CCR producer/consumer ordering or the
  taken-versus-fallthrough paths.

### CCR references at named-body entrances
For a body reached by normal entry, a permitted explicit back-edge, or either direct forward entry,
a consumer of `(cc ?state)` selects the **current result of that binding on each path reaching the
consumer**. Different incoming paths, including different passes through the body, may have
different CCR-producing executions bound to `?state`. This is valid only when, on **every** such
path, the binding exists, its current result has explicit CCR provenance, and that producer's AC.cc
version is still live at the consumer. A missing producer, or a clobber or call after the referenced
producer without a newer live producer bound to `?state`, makes the use invalid on that path; a live
producer on another path does not repair it. The proof is path-sensitive, not a requirement that all
paths share one producer or a request to merge or materialize AC.cc.

Each entry starts fresh for bindings owned by the entered body, so a body-local `?state` from an
earlier pass cannot justify a read before rebinding on the new entry. An enclosing `?state` retains
its current binding across the re-entry, but its CCR provenance remains usable only if the
referenced AC.cc version survives the intervening operations. The entrance and branch do not forward
ambient CCR state, save it, restore a stale reference, or replay an earlier producer.

For example, this working source shape illustrates two possible producers for one explicit
reference, assuming the intervening branch operations preserve AC.cc:

```lisp
(bind ?state (cmpi ?left ?right))
(progn [again]
  (be (cc ?state)
      (body
        (bind ?state (cmpo ?other-left ?other-right))
        (b [again]))))
```

On normal entry, `be` consumes the `cmpi` result. On the back-edge, the update to the enclosing
`?state` makes it refer to the `cmpo` result instead; `be` may consume that result if it is still
live. If an intervening operation clobbered AC.cc without updating `?state`, the back-edge path
would make the `be` use invalid. This rule also applies to a direct `b` from an effect-only eager
body to its later eager sibling; it does not admit other sibling or inactive-body targets or
change the separate restrictions on branching from a value-used body.

Using a stale reference is an **error**. In this illustrative sequence, the first result still
exists as a binding, but the second compare replaces its physical AC.cc state:

```lisp
(bind ?first (cmpo ?a ?b))
(discard (teste (cc ?first)))
(bind ?second (cmpi ?c ?d))
(discard (teste (cc ?second)))
(be (cc ?first)
    (body
      (st ?value (effective-address (abase ?out)))
      (b [after]))) ; invalid: AC.cc belongs to ?second
(progn [after] ?value)
(progn)
```

Here `teste` illustrates a CCR consumer with an ordinary 1/0 word result; its exact lang0 form is
provisional. It does not change the AC.cc state established by `?second` or make its own result
CCR-valued. The compiler must not replay `?first`'s defining expression tree to restore its CCR
state: its operands or nested expressions may have effects, and repeating them later may be invalid.
It must not silently change the branch to use `?second` either. The error concerns the attempted
use of the stale reference: both comparisons already have qualifying tests. An unused CCR-only
binding would separately be an error, never a reason to replay its expression. Any future
*explicit* save/restore operation would require its own contract and real instructions, unlike
`(cc ...)` selection.

### Worked CCR-version traces
The arrows below denote execution order of sibling forms, not a new source operator. The
instruction forms remain working illustrations; assume their ordinary operands are valid,
`[callee]` names an eligible zero-argument `void` function, and all shown steps are reachable.
`teste` is a conditional CCR consumer with an ordinary word result; its direct `discard` does
not discard the CCR dependency. A source error at a later use does not make an earlier CCR-only
producer's missing meaningful use valid. Unrelated diagnostics on ordinary results remain
subject to their own rules.

| Trace | Ordered forms | CCR result at the last relevant step |
| --- | --- | --- |
| T1 | `(bind ?old (cmpo ?a ?b))` → `(discard (addo ?x ?y))` → `(discard (teste (cc ?old)))` | Live: `addo` does not write AC.cc; `teste` meaningfully consumes `?old`. |
| T2 | `(bind ?old (cmpo ?a ?b))` → `(discard (teste (cc ?old)))` → `(bind ?new (cmpi ?c ?d))` → `(discard (teste (cc ?new)))` → `(discard (teste (cc ?old)))` | Error at the final `(cc ?old)`: `cmpi` replaced its AC.cc version; both compares had earlier meaningful uses. |
| T3 | `(bind ?old (cmpo ?a ?b))` → `(discard (teste (cc ?old)))` → `(call [callee])` → `(discard (teste (cc ?old)))` | Error at the final `(cc ?old)`: the call ends reliance on the pre-call version. |
| T4 | `(bind ?old (cmpo ?a ?b))` → `(bind ?bits (read-cc (cc ?old)))` → `(discard ?bits)` | Error for `cmpo`: materializing and reading its ordinal pattern is not a meaningful conditional or carry use. |
| T5 | `(bind ?old (cmpo ?a ?b))` → `(discard (teste (cc ?old)))` → `(bind ?bits (read-cc (cc ?old)))` → `(bind ?new (cmpi ?c ?d))` → `(discard (teste (cc ?new)))` → `(discard ?bits)` | Valid: `?bits` is an ordinary ordinal that survives `cmpi`; the old CCR reference itself would be stale. |
| T6 | `(bind ?seed (cmpo ?a ?b))` → `(bind ?step (addc ?x ?y (cc ?seed)))` → `(discard (teste (cc (lane 1 ?step))))` | Valid: `addc` consumes the seed, then establishes a distinct live successor selected through lane 1. |
| T7 | T6 followed by `(discard (teste (cc ?seed)))` | Error at the added `(cc ?seed)`: `addc` wrote AC.cc, so its input seed is stale despite the live successor. |

For a path-sensitive use at a named entrance, consider this working shape. The selected arm's
direct forward `b` enters an effect-only eager `progn`; the false branch reaches it in sequence.

```lisp
(progn
  (bind ?state (cmpo ?left ?right))
  (be (cc ?state)
      (body
        (bind ?next (cmpi ?other-left ?other-right))
        (discard (teste (cc ?next)))
        (b [after])))
  (progn [after]
    (discard (teste (cc ?state))))
  (progn))
```

The `be` meaningfully consumes `?state` on either outcome. At `[after]`, the false path still
has its live `cmpo` version, but the taken path has executed `cmpi` and made that reference
stale. The `(cc ?state)` in `[after]` is therefore invalid on the taken path, even though
`?state` remains bound and `?next` was meaningfully consumed. If the taken arm instead
rebinds the enclosing `?state` with `(bind ?state (cmpi ?other-left ?other-right))` before
`(b [after])`, omitting the separate `?next` test, then `[after]` may consume `?state` on both
paths: `cmpo` on fallthrough, `cmpi` on the taken edge. No shared producer or implicit
saved CCR value is required; each path must have its own live current binding.

A fault-if's continuing and resumed paths retain their separate established checks: on a
resumed path, a pre-fault reference is usable only if restoration of its saved AC.cc state is
proven and no intervening writer precedes the next use. A possible handler return alone cannot
prove this; the fault-if's instruction-specific effects also govern its non-triggered path.

## Parsing and lowering responsibilities
`cortex/tokenizer.clp` remains the mandatory first pass and constructs the ordered expression tree.
Later passes classify instruction heads and CCR-valued results, distinguish explicitly exited
branch-if taken bodies from sibling-form fallthrough, and validate selector types, operand order,
and branch targets. The experimental arity-based packages in `cortex/l0.clp` do not yet describe
implicit state or mixed-kind results; arity alone cannot supply this contract.

Instruction metadata must identify CCR reads, writes, preservation, and unknown effects, as well as
ordinary and CCR result components and control-flow edges. Lowering checks that the referenced
producer is live at each consumer on the relevant path and emits ordinary i960 compare and
conditional instructions without CCR extraction for `(cc ...)` or `(lane 1 ...)`. `read-cc` must
take an explicit `(cc <CCR-value>)` selection of a live reference, read AC and isolate the
AC.cc field without changing that live state; the selector alone does not do so. An interpreter
must track equivalent condition-code state, ordinary values, and branch reachability. Both modes
should reject a missing or stale CCR value before executing the expression's effects, rather than
accidentally running a partial expression.

## Word lanes and `addc`/`subc` result projections
For a fixed-width wide group, `lane` continues to select a zero-based **word value**; selecting
several such lanes does not repeat the instruction that produced the group. An ordinary wide-group
`lane` site requires one provable supported width for its evaluated operand on every reachable path
after that operand's nested effects, and a provably compile-time-constant in-range index.

Each static `lane` site must be proven to read an ordinary wide group or an `addc`/`subc` result
on every reachable path. Mixing these interpretations is invalid, even where the index exists in
both; lane 1 of an ordinary wide group yields a word, while lane 1 of an `addc`/`subc` result is a
CCR value. Different `addc`/`subc` executions may reach one site, provided the chosen component
has the required kind on every path and a CCR component is live on every path that uses it.

An `addc` or `subc` result has two *source-level components* of one execution, not an ordinary
two-word wide register group:

- `?step` and `(lane 0 ?step)` both select the ordinary destination word under the existing
  bare-result word convention.
- `(lane 1 ?step)` selects the successor CCR value without reading or materializing AC.cc.
  `(cc (lane 1 ?step))` uses that live value for another `addc`/`subc`, branch-if, test-if, or
  other defined CCR consumer. `(cc ?step)` is invalid because `?step` has not selected its CCR
  component. A selected CCR value may itself be bound for later use while it remains live.
- Lane 1 cannot be used as an ordinary word, an arithmetic operand, or a returned AC.cc pattern;
  it does not denote a second physical destination register or a wide-group word lane.

`(read-cc (cc <CCR-value>))` materializes the **exact AC.cc condition-code bit pattern** as a
32-bit ordinal. Its single operand must be an explicit `(cc ...)` selection of a CCR-valued
expression with a live producer on every reaching path; `(read-cc ?state)` and ambient AC.cc
reads are invalid. A variable binding is not mandatory, and neither `cc` nor `read-cc` revives
stale provenance. `read-cc` preserves the live AC.cc state, so a following carry-dependent
`addc`/`subc` may consume the same reference. The machine sequence while the selected
CCR version is live is `modac 0, 0, <temp>` followed by `and 7, <temp>, <result>`.
With mask zero, `modac` preserves AC and copies its previous **full AC word** into
`<temp>`; AC.cc is bits 0–2, and `and` with `0x7` isolates those bits.
`modac` alone does **not** yield the requested pattern. A word explicitly materialized
and bound by `read-cc` survives a subsequent CCR writer, although the original
unmaterialized reference becomes stale then. The
[i960 CA/CF instruction reference](https://mark-ogden.uk/files/intel/publications/270710-003%20i960%20CA_CF%20Microprocessor%20Users%20Manual-Mar94.pdf)
describes `modac` as returning the previous full AC in its destination and modifying AC according to
its mask; a zero mask preserves the carry state.
Materialization reads AC.cc physically but is a value conversion, not a qualifying use of a
CCR-only producer's result as condition-code state. Even a retained or returned ordinal
does not make a comparison used only for this conversion valid. Test-if differs because
it tests a particular condition; carry-dependent operations use live CCR state directly.

The mechanisms must not be conflated: `(lane 1 ?step)` selects a CCR-valued component, `(cc ...)`
selects a live CCR dependency for a consumer, and neither reads AC.cc. `read-cc` materializes
its exact bit pattern. Test-if instead evaluates a *particular condition* and produces a
1/0 word, not another CCR value. None of these operations re-executes `addc`/`subc` or changes the
meaning of `?x` and `$?x` as the same variable in single- and multifield use.

## Carry-chain seed
The first carry-dependent operation in a chain must consume a live CCR reference from an **explicit
i960 instruction that establishes AC.cc**. There is no implicit function-entry carry, ambient carry,
or lang0-only zero-carry constant. A later `addc`/`subc` may consume the selected CCR component
of a preceding `addc`/`subc`, which also produces an ordinary destination word; those two components
come from one machine instruction. The compiler cannot insert an unspecified initialization behind
the programmer's back.

Illustrative dependency shape, **not** a prescription for how to set a particular carry value:

```lisp
(bind ?seed (cmpo ?seed-left ?seed-right))
(bind ?low (addc ?a0 ?b0 (cc ?seed)))
(bind ?low-cc (lane 1 ?low))
(bind ?high (addc ?a1 ?b1 (cc ?low-cc)))
```

The programmer must choose a real seed instruction and operands whose CCR effect establishes the
intended carry under the target's instruction semantics. The `cmpo` here is merely an example of a
concrete CCR-producing instruction, not a claim that arbitrary operands clear the carry. `?low` and
`(lane 0 ?low)` select the same ordinary destination word. `(lane 1 ?low)` selects, but does not
materialize, the first `addc`'s live successor CCR value. Binding it as `?low-cc` does not copy
AC.cc; the second `addc` consumes that same live state through `(cc ?low-cc)`. After `?high` is
computed, `?low-cc` and a new `(lane 1 ?low)` are stale and invalid. To retain an ordinary word
containing the AC.cc bit pattern across that writer, use `read-cc` before it. Exact carry
initialization sequences remain open.

## Design checks and open decisions
- A compare in a branch-if's CCR operand executes once. A taken branch enters or transfers to its
  target; an untaken branch skips that target and reaches the next sibling form without forwarding
  a CCR result. The next test must explicitly name a live CCR value.
- `(cc ...)` requires a CCR-valued operand. A compare result is CCR-valued but not an arithmetic
  word; a test-if result is a 1/0 word, not CCR-valued. A composite `addc`/`subc` result requires
  `(cc (lane 1 ?step))`, not `(cc ?step)`. No generic `FALSE` fallback applies.
- Bare and bound-but-unused CCR-only compares are both invalid. A producer's reference must reach a
  defined conditional or carry-dependent CCR consumer on at least one reachable path, not every
  path. Materialization alone does not count, even when its 32-bit ordinal result is used; a routine
  may return the ordinal, not the CCR reference itself, only if the CCR-only producer also has a
  qualifying use.
- Two sibling branch-if tests may explicitly inspect one bound compare's live AC.cc state; a CCR
  writer, call, or unknown clobber between them makes that reference stale.
- At a named-body entrance, an explicit `(cc ?state)` may depend on different CCR-producing
  executions on different incoming paths when `?state`'s current result is proven live at the
  consumer on every reaching path. A fresh body-local binding cannot borrow a previous pass's CCR
  reference; an enclosing binding does not make a stale AC.cc version live.
- An inline `(body ...)` executes only on its branch's taken path and must explicitly exit on every
  reachable path; an empty arm or reachable fall-off is invalid. A directly named `b` from a
  selected arm may reach a visible later eager named `progn` used only for effects when its entry is
  valid; a directly named `b` from an effect-only eager `progn` may likewise enter a later eager
  sibling used only for effects. Neither target's result may feed an enclosing value computation.
  The branch-if's not-taken path may reach its target sequentially, execute other effects, or
  transfer elsewhere; none of these creates an automatic taken-arm join. A directly named or
  proven single-target variable-held taken destination instead transfers to an eligible active
  body entrance. A branch-if produces neither an ordinary nor a CCR value on either path and
  cannot be nested as an expression operand.
- A fault-if inside a selected body does not itself provide the body's exit, regardless of
  assumptions about whether a handler returns. The continuing path requires an explicit transfer;
  intentionally non-resuming source flow needs a separate explicit contract, not an inferred
  exception. A pre-fault CCR reference is live on a resumed path only if its saved
  state is proven restored with no intervening CCR writer before its next use.
  Precise fault-resumption behavior beyond that condition remains open.
- The first `addc`/`subc` in a chain requires a CCR reference established by an explicit i960
  instruction; an assumed zero or the unspecified state at function entry is invalid.
- Bare `?step` and `(lane 0 ?step)` denote the same `addc`/`subc` destination word. A live
  `(lane 1 ?step)` denotes the unmaterialized CCR component, not an ordinary bit-pattern word.
  `(read-cc (cc (lane 1 ?step)))` materializes a 32-bit ordinal while preserving AC.cc.
  A CCR clobber makes the lane-1 reference stale, whereas a previously materialized ordinal
  remains stable. Test-if instead yields only a 1/0 predicate word and does not forward a
  CCR-valued result.
- CCR references are not ordinary `if` Boolean conditions. Test-if produces a separate numeric 1/0
  word; an explicit numeric-to-Boolean conversion supplies a higher-layer `if` condition, with zero
  false and nonzero true. Boolean `FALSE` and `TRUE` have the 32-bit encodings `0x00000000`
  and `0x00000001` respectively, without making the numeric test-if result Boolean.
  Target-type spellings remain open; the existing `if` result and `void` contracts are unchanged.
- Still to settle: body-name placement in forms other than `progn` and the branch-if-specific
  `(body ...)` form, unmatched-body syntax, and future genuinely runtime-selected non-function
  branch targets with their lower-layer representation; body results outside branch-if sequences;
  conditional-branch heads other than established equal-condition `be` and
  not-equal-condition `bne`, other selector spellings, and any general deferred-body form;
  fault-if record layout and handler/resume details beyond the path-sensitive CCR
  restoration condition, plus other conditional-consumer details beyond branch-if and
  the test-if result rule; and wide-word assembly from `addc`/`subc` destination words.
