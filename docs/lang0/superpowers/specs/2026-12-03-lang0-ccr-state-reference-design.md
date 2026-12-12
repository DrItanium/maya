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
carry-dependent operation. This specification focuses on compares and conditional consumers,
especially nested branch-if fallthrough, and establishes the source of an initial carry and the
result projections of `addc`. Exact carry values, initialization sequences, and wide-word assembly
still need subsequent design. Higher-level `if` lowering is outside this scope.

## Results and the `(cc ...)` projection
- A CCR-state reference identifies the AC.cc state established by a particular instruction. It is a
  compiler/interpreter dependency description, **not** a snapshot of the bits, an allocated general
  register, an ordinary integer, or a Boolean. The hardware still has only one AC.cc field.
- An operation result may have an ordinary value, CCR provenance, both, or neither. Using a result
  binding such as `?step` outside `(cc ...)` requests its ordinary value; `(cc ?step)` selects its
  CCR provenance. For a dual-result operation these are projections of **one execution**, not two
  instructions. A compare has CCR provenance but no ordinary word result.
- `(cc ...)` selects a reference; it does not emit an AC.cc read, materialize the bits, or itself
  modify AC.cc. It may select a state established deeper in the expression tree and carried through
  CCR-preserving operations, including the not-taken continuation of a branch-if. Such forwarding is
  not a claim that the intervening operation wrote AC.cc.
- A result with no known CCR-producing instruction in its explicit dependency chain has no CCR
  provenance. This chain may include a previously bound operation result; it need not be lexically
  nested at every use. `(cc ...)` on a result without provenance is an error, not a request for the
  ambient CCR and not `FALSE`. A CCR-only operation result can be bound for later `(cc ?name)` use,
  but cannot supply an ordinary arithmetic operand. Binding that result does not make its physical
  CCR state persistent.
- A CCR-only instruction must have a meaningful use of its CCR result on **at least one reachable
  path**. A standalone discarded compare is an error; binding it but never consuming its CCR result
  is also an error. Direct nesting or binding may carry the result to a later branch-if, test-if,
  fault-if, or other defined CCR consumer. A `(cc ...)` projection that is itself discarded does not
  count as a use. There is no requirement that every path after the producer consume it.
- A CCR reference is not an ordinary return value. A routine cannot return AC.cc contents by ending
  with a CCR-only result or projecting one into its final value position. To return information
  derived from AC.cc, the routine must first obtain an ordinary value through a defined operation,
  such as a test-if instruction's predicate result or an `addc` result's explicitly materialized
  condition-code lane.
- As with existing `bind` rules, a variable's current result can change after rebinding. The
  selector examines that current result; it does not acquire the CCR provenance of an earlier value
  of the same variable.

## Compare producers and conditional consumers
Compare forms such as `cmpo`, `cmpi`, `cmpr`, and `cmprl` establish new AC.cc state according to
their instruction-specific semantics. A branch-if consumes a proven, live CCR-state reference and
has exactly one taken destination: a nonempty deferred `(body ...)` containing operations and an
explicit exit for its taken path, a directly named body, or a local variable proven before execution
to refer to the same one eligible active body on every reachable taken path. A true test of either
body-reference alternative transfers as an explicit `b` to that entrance; the i960 branch still
reads AC.cc implicitly and uses a fixed displacement. The source-level reference is a dependency,
not an extra encoded operand. The branch condition comes from the specific branch-if instruction's
condition-code test, not from converting the compare to a Boolean. Genuinely runtime-selected
branch-if targets remain open; variable-held targets do not request dynamic instruction re-encoding.

```lisp
(progn
  (be (cc (cmpo ?left ?right))
      (body
        (store ?equal-value (address-value ?out))
        (b [after])))
  (bind ?comparison (cmpi ?left ?right))
  (be (cc ?comparison)
      (body
        (store ?equal-value (address-value ?out))
        (b [after])))
  (progn [after]
    (store ?after-value (address-value ?marker)))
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

In contrast, a bare `(cmpo ?left ?right)` as a discarded body form is invalid even though the
hardware would write AC.cc. Binding that result without ever using `(cc ?comparison)` as a
dependency for a CCR consumer is invalid too. The compiler must not let a later consumer infer that
it should use this ambient state.

Test-if instructions are also CCR consumers: they test the live referenced AC.cc state against the
selected instruction's condition, including its instruction-specific unordered case, and produce an
ordinary register-valued word: **1** when the condition is met, **0** otherwise. This materializes
one condition-specific view, not the AC.cc bits or the full condition-code pattern. A test-if
instruction does not modify AC.cc; its result separately carries forward the provenance of the CCR
state it tested. Thus `(cc ?tested)` may select that same state after
`(bind ?tested (teste (cc ?comparison)))`, provided it is still live at the later consumer. The 1/0
word remains the value produced at the test even if a later instruction clobbers AC.cc; the
forwarded reference then becomes stale and cannot be used through `(cc ?tested)`. Test-if does not
create a new CCR version, save the state, or change the result of another test.

The 1/0 word is numeric, not a Boolean. A higher-layer `if` requires a Boolean expression, so its
use as a condition requires an explicit numeric-to-Boolean conversion: zero becomes false, and any
nonzero numeric word becomes true. The conversion yields Boolean `FALSE` or `TRUE`, not numeric
0 or 1 and not an ordinary symbol. A separate explicit conversion maps Boolean `FALSE` to numeric
0 and Boolean `TRUE` to numeric 1; neither direction is implicit. Machine instructions do not
directly emit Boolean values. These conversions do not convert `(cc ...)` or change the live CCR
dependency; their source spellings, Boolean runtime representation, and floating-point conversion
remain open.

Fault-if instructions are **effect-only** CCR consumers, not another way to materialize a predicate
word or extract AC.cc. On a triggered condition, a fault record is constructed that includes the CCR
among other state; the faulting edge leaves the normally trackable control flow of the function. The
record allows a handler to return to the fault point and restores the CCR if it does return. Lang0
does not promise that the handler will return or treat fault handling as an ordinary trackable
in-function branch. On a non-triggered condition, ordinary execution continues after the fault-if. A
fault-if at the end of a selected `(body ...)` is not its explicit exit: the source must provide an
explicit transfer for the continuing path, without assuming the fault handler will not return.
Intentionally non-resuming execution would need an explicit source-flow stipulation with its own
future contract; it is not inferred from fault-if. This does not settle the return location or CCR
provenance on resumption. This uncertain fault path is not a reason to prohibit generating a
fault-if. The record layout, further handler/resume details, source-level CCR provenance across a
returned fault, and whether the non-triggered fault-if result forwards live CCR provenance for
`(cc ...)` remain open pending further research; the fact that the instruction reads but does not
write AC.cc does not by itself settle that source-level result contract. Other conditional consumers
likewise require their own contracts.

## Branch-if fallthrough chains
A branch-if has a taken edge to its inline deferred body or to a directly named or proven
single-target variable-held active-body entrance, and a **not-taken continuation** for an enclosing
expression. Only on the not-taken path does its result carry the same live AC.cc provenance forward,
together with the fact that this branch's test failed. Neither an individual branch-if nor the
completed chain produces an ordinary value. A later branch-if nested around `(cc ...)` on the
not-taken result is reachable only through that continuation:

```lisp
(progn
  (bg (cc (be (cc (cmpi ?left ?right))
              (body
                (store ?equal-value (address-value ?out))
                (b [after]))))
      (body
        (store ?greater-value (address-value ?out))
        (b [after])))
  (progn [after]
    (store ?after-value (address-value ?marker)))
  (progn))
```

Read this expression **inside out**: `cmpi` establishes state C0; `be` tests C0. If `be` is taken,
its body executes and `bg` is not evaluated. Otherwise `(cc (be ...))` supplies the not-taken
continuation C1: still C0 in the hardware, but now known to have failed `be`'s test. `bg` tests C1;
its not-taken edge can similarly feed a later test. The branch tests are not interchangeable with a
flat list that merely repeats `(cc ?comparison)`, because the nested result records *which path
reaches the next test*. The compiler may exploit the accumulated failed-test information but must
preserve that reachability.

The `be` instruction consumes the CCR reference by **performing its test**, regardless of whether
the branch is taken. Its fallthrough can represent the remaining conditions the program does not
care to test; it has no obligation to pass the reference to another consumer. Similarly, when a
producer precedes an independent path split, it is enough for a real CCR consumer to be reachable on
one path. An untaken or unchosen path need not perform a redundant test solely to satisfy the
producer-use rule.

`(body ...)` groups its ordered operations as a separate taken path, not part of the eager
evaluation of the branch-if's operands. A selected body **must explicitly leave on every reachable
path**: an empty body or a path that falls off its end is invalid. Its final store value does not
complete the arm or create an automatic edge to the end of the nested chain. In the example each
selected arm explicitly uses `b [after]` to reach the visible, lexically later eager `progn` for its
effects, not its result. If neither condition matches, the outermost branch-if's not-taken
continuation reaches `[after]` by ordinary sequencing in this example; it could instead perform
intervening effects or transfer elsewhere. A taken `be` skips `bg` because it transfers, not because
the compiler supplies a source-level shared join. Lowering may use private labels to implement these
stated edges, but must not invent an unconditional branch solely to join an arm that lacks an
explicit exit.

A branch-if whose taken destination is a directly named or proven single-target variable-held active
body differs from an inline taken body: its true edge is a source-level `b`-equivalent transfer
rather than selection of an arm that must explicitly exit. Its false edge still carries the
not-taken CCR provenance and failed-test information to any enclosing test and does not read a
variable-held destination. The CCR dependency and test execute before the destination is used on a
taken path; any source-ordered effects that change the variable must be included in the
pre-execution proof of its one fixed target at this site. The named entrance starts fresh for
bindings owned by that body; explicit CCR uses there must have a live producer on every reaching
path. The target restriction and the rules against escaping a value-used body apply exactly as for
an explicit `b`; a self-back-edge within the same value-used eager `progn` is permitted when its
entry and path-sensitive CCR uses are valid. That edge produces no value. If execution later reaches
the eager `progn`'s bottom, it completes normally under its final form's existing result contract;
an early completion with a result would need a separate breakout mechanism, not the branch-if. The
narrow forward `b [after]` exit applies inside an already selected inline arm, not to a branch-if's
directly named or variable-held taken destination. Referring to a target neither implicitly repeats
an earlier comparison nor creates a function call. A runtime-selected branch destination would
require a separate lower-layer contract.

The outermost not-taken continuation is **not an ordinary-value merge**. An operation inside a
selected body may produce a value under that operation's own contract, but the selected path must
explicitly transfer before the body's end, and that value does not become the branch-if's or chain's
result. The unmatched path supplies no ordinary value either. A chain cannot satisfy an
ordinary-value-required operand or `bind` right-hand side, and it never supplies an implicit `FALSE`
or other ordinary fallback. This does not change the CCR-only not-taken result used to compose
nested branch-if tests, nor the separate higher-layer `if` result contract. A higher layer can
construct an ordinary result through explicit bindings and a later value-producing expression rather
than expecting the layer-0 chain to yield one; the exact lowering remains to be specified.

No CCR provenance is automatically forwarded into or out of a body, even if hardware AC.cc happens
to remain unchanged. Explicit use of an in-scope reference still requires the usual liveness checks.
The [named-body draft](2026-12-09-lang0-named-body-entrances-design.md) describes entrances; body
results outside branch-if chains and any unmatched-body spelling are separate design decisions.

## Provenance, liveness, and stopping rules
- CCR provenance begins at an instruction that establishes AC.cc. Within one expression chain,
  evaluate children left-to-right: a CCR-preserving parent can forward the latest proven state
  established by its evaluated children; a CCR-writing parent produces a new version. A later child
  that writes AC.cc supersedes an earlier child, and an operation that may clobber AC.cc cannot
  forward the older reference.
- Provenance does **not** arise from an unrelated expression merely because the machine happens to
  retain AC.cc. Named results may carry an explicit reference across CCR-preserving work, but body
  boundaries do not automatically pass it along. This retains an identifiable producer rather than
  introducing ambient state by inference.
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
For a body reached by normal entry or a permitted explicit back-edge, a consumer of `(cc ?state)`
selects the **current result of that binding on each path reaching the consumer**. Different
incoming paths, including different passes through the body, may have different CCR-producing
executions bound to `?state`. This is valid only when, on **every** such path, the binding exists,
its current result has explicit CCR provenance, and that producer's AC.cc version is still live at
the consumer. A missing producer, or a clobber or call after the referenced producer without a newer
live producer bound to `?state`, makes the use invalid on that path; a live producer on another path
does not repair it. The proof is path-sensitive, not a requirement that all paths share one producer
or a request to merge or materialize AC.cc.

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
would make the `be` use invalid. This rule does not admit general sibling or inactive-body targets
beyond the selected-arm forward-exit exception, or change the separate restrictions on branching
from a value-used body.

Using a stale reference is an **error**. In this illustrative sequence, the first result still
exists as a binding, but the second compare replaces its physical AC.cc state:

```lisp
(bind ?first (cmpo ?a ?b))
(bind ?second (cmpi ?c ?d))
(bind ?tested (teste (cc ?second)))
(be (cc ?first)
    (body
      (store ?value (address-value ?out))
      (b [after]))) ; invalid: AC.cc belongs to ?second
(progn [after] ?value)
(progn)
```

Here `teste` illustrates a CCR consumer with an ordinary 1/0 word result and forwarded provenance;
its exact lang0 form is provisional. It preserves the AC.cc state established by `?second`, not the
stale state referenced by `?first`. The compiler must not replay `?first`'s defining expression tree
to restore its CCR state: its operands or nested expressions may have effects, and repeating them
later may be invalid. It must not silently change the branch to use `?second` either. The error
concerns the attempted use of the stale reference; an unused CCR-only binding would separately be an
error, never a reason to replay its expression. Any future *explicit* save/restore operation would
require its own contract and real instructions, unlike `(cc ...)` selection.

## Parsing and lowering responsibilities
`cortex/tokenizer.clp` remains the mandatory first pass and constructs the ordered expression tree.
Later passes classify instruction heads, record ordinary and CCR result projections, distinguish
explicitly exited branch-if taken bodies from not-taken continuations, and validate selector and
branch-target use. The experimental arity-based packages in `cortex/l0.clp` do not yet describe
implicit state or multiple results; arity alone cannot supply this contract.

Instruction metadata must identify CCR reads, writes, preservation, and unknown effects, as well as
ordinary results (including `addc`'s separately materialized lane) and control-flow edges. Lowering
checks that the referenced producer is live at each consumer on the relevant path and emits ordinary
i960 compare and conditional instructions without additional CCR extraction for the basic case. It
must emit a real AC read followed by field isolation when materialization is requested, rather than
treating `(cc ...)` as a read. An interpreter must track equivalent condition-code state,
materialized values, and branch reachability. Both modes should reject a missing or stale CCR
reference before executing that expression's effects, rather than accidentally running a partial
expression.

## Word lanes and `addc` result projections
For a fixed-width wide group, `lane` continues to select a zero-based **word value**; selecting
several such lanes does not repeat the instruction that produced the group. An ordinary wide-group
`lane` site requires one provable supported width for its evaluated operand on every reachable path
after that operand's nested effects, and a provably compile-time-constant in-range index.

Each static `lane` site must be proven to read an ordinary wide group or an `addc` result on every
reachable path. A mixture is invalid even if the same index is legal for both and both yield a
word. Different `addc` executions may reach the site; a lane-1 projection still requires live CCR
provenance on every such path, not one common producer.

An `addc` result instead describes two *source-level word projections* of one `addc` execution,
plus a separate non-value CCR reference; these are not an ordinary two-word wide group:

- `?step` and `(lane 0 ?step)` both select the word written to `addc`'s destination register.
- `(cc ?step)` selects the live successor AC.cc state established by that `addc`, as a dependency
  for another `addc`, branch-if, test-if, or other defined CCR consumer. This selector does not
  read, save, or materialize AC.cc.
- `(lane 1 ?step)` requests an ordinary word holding the **exact AC.cc condition-code bit pattern**
  from that `addc` result, not a predicate's 1/0 answer. Each occurrence is a *fresh projection*
  that requires the `addc`'s AC.cc state to be live at that occurrence; `?step` does not acquire a
  hidden cached copy when an earlier projection materializes it. `addc` itself does not write a
  second general-purpose destination register. This is a special `addc` result lane, not a claim
  that AC.cc is a physical word lane in the wide-group register layout.

Each lane-1 projection materializes via a **two-instruction sequence** while the `addc`'s AC.cc
version is still live: first `modac` copies the old **full AC word** into an ordinary destination
without changing the live AC.cc field; then a bitwise `and` with the AC.cc-field mask clears every
other AC field from that word. `modac` alone does **not** yield the requested lane. The resulting
word can be explicitly bound, used, or returned as ordinary data; a subsequent CCR writer does not
change a previously bound materialized word, but it *does* invalidate `(cc ?step)` and any later
`(lane 1 ?step)`, even if an earlier projection succeeded. Preserving AC.cc during the `modac` read
permits a following carry-dependent `addc` to consume the same live state. The
[i960 CA/CF instruction reference](https://mark-ogden.uk/files/intel/publications/270710-003%20i960%20CA_CF%20Microprocessor%20Users%20Manual-Mar94.pdf)
describes `modac` as returning the previous full AC in its destination and modifying AC according to
its mask; a non-modifying mask preserves the carry state. Exact target-specific operands and the
AC.cc mask encoding remain to be pinned down.

The three mechanisms must not be conflated: `(cc ...)` is dependency selection without a machine
read; `(lane 1 ?step)` is `modac`-backed extraction of the condition-code pattern into a word;
test-if evaluates a *particular condition* and produces a 1/0 general-register word while carrying
forward the same live CCR provenance. Neither reading the pattern nor testing a predicate
re-executes `addc`. None of this changes the current meaning of `?x` and `$?x` as the same variable
in single- and multifield use.

## Carry-chain seed
The first carry-dependent operation in a chain must consume a live CCR reference from an **explicit
i960 instruction that establishes AC.cc**. There is no implicit function-entry carry, ambient carry,
or lang0-only zero-carry constant. A later `addc` may consume the CCR result of the preceding
`addc`, which also produces an ordinary destination word; those two results come from one machine
instruction. The compiler cannot insert an unspecified initialization behind the programmer's back.

Illustrative dependency shape, **not** a prescription for how to set a particular carry value:

```lisp
(bind ?seed (cmpo ?seed-left ?seed-right))
(bind ?low (addc ?a0 ?b0 (cc ?seed)))
(bind ?low-cc-pattern (lane 1 ?low))
(bind ?high (addc ?a1 ?b1 (cc ?low)))
```

The programmer must choose a real seed instruction and operands whose CCR effect establishes the
intended carry under the target's instruction semantics. The `cmpo` here is merely an example of a
concrete CCR-producing instruction, not a claim that arbitrary operands clear the carry. `?low` and
`(lane 0 ?low)` select the same ordinary destination word. `(lane 1 ?low)` requests the AC.cc
pattern through the two-instruction, non-clobbering `modac`-then-`and` sequence before the next
`addc`; `(cc ?low)` selects the first `addc`'s still-live successor CCR state, not that saved word.
After `?high` is computed, `?low-cc-pattern` remains usable as an ordinary word, but a new
`(lane 1 ?low)` is stale and invalid. The second `addc` must not accidentally consume
`?low-cc-pattern` as though it were a CCR reference. Exact carry initialization sequences remain
open.

## Design checks and open decisions
- A compare nested in a branch-if executes once; a taken branch skips all enclosing fallthrough
  tests, while an untaken branch forwards its proven CCR state and failed-test information.
- A bound result yields its ordinary value outside `(cc ...)` when it has one; inside `(cc ...)` it
  yields a CCR reference only when one is proven. A compare-only result is not an arithmetic value.
  No generic `FALSE` fallback applies.
- Bare and bound-but-unused CCR-only compares are both invalid. A producer's reference must reach a
  defined CCR consumer on at least one reachable path, not every path; a routine may return only an
  ordinary value obtained by a defined conversion, not the CCR reference itself.
- Two branch-if tests on the same not-taken chain may inspect one compare's AC.cc state; a CCR
  writer, call, or unknown clobber between them must not silently redirect the second test.
- At a named-body entrance, an explicit `(cc ?state)` may depend on different CCR-producing
  executions on different incoming paths when `?state`'s current result is proven live at the
  consumer on every reaching path. A fresh body-local binding cannot borrow a previous pass's CCR
  reference; an enclosing binding does not make a stale AC.cc version live.
- An inline `(body ...)` executes only on its branch's taken path and must explicitly exit on every
  reachable path; an empty arm or reachable fall-off is invalid. A directly named `b` from a
  selected arm may reach a visible later eager named `progn` used only for effects when its entry is
  valid; the target's result cannot feed an enclosing value computation. The not-taken path may
  reach that body sequentially, execute other effects, or transfer elsewhere; none of these creates
  an automatic taken-arm join. A directly named or proven single-target variable-held taken
  destination instead transfers to an eligible active body entrance. No ordinary value from either
  path is merged by the chain; only a not-taken branch-if result may carry CCR provenance to a
  subsequent test.
- A fault-if inside a selected body does not itself provide the body's exit, regardless of
  assumptions about whether a handler returns. The continuing path requires an explicit transfer;
  intentionally non-resuming source flow needs a separate explicit contract, not an inferred
  exception. Precise fault-resumption behavior and CCR provenance across a returned fault remain
  open.
- The first `addc` in a chain requires a CCR reference established by an explicit i960 instruction;
  an assumed zero or the unspecified state at function entry is invalid.
- Bare `?step` and `(lane 0 ?step)` denote the same `addc` destination word. `(cc ?step)` is a live
  dependency, while each `(lane 1 ?step)` is a fresh `modac`-then-`and` materialization of the exact
  AC.cc pattern that requires live CCR provenance at that occurrence. Only an explicitly retained
  materialized word survives a later CCR clobber; test-if instead yields a 1/0 predicate word and
  forwards the tested state as a separate reference that becomes stale after a clobber.
- CCR references are not ordinary `if` Boolean conditions. Test-if produces a separate numeric 1/0
  word; an explicit numeric-to-Boolean conversion supplies a higher-layer `if` condition, with zero
  false and nonzero true. Conversion spelling and Boolean runtime representation remain open; the
  existing `if` result and `void` contracts are unchanged.
- Still to settle: body-name placement in forms other than `progn` and the branch-if-specific
  `(body ...)` form, unmatched-body syntax, and genuinely runtime-selected branch targets with their
  lower-layer representation; body results outside branch-if chains; conditional-branch heads, other
  selector spellings, and any general deferred-body form; fault-if record layout and handler/resume
  details beyond CCR restoration on return, CCR provenance across a returned fault and non-triggered
  CCR-result forwarding, plus other conditional-consumer details beyond branch-if and the test-if
  result rule; exact target-specific `modac` operands and AC.cc mask encoding; and wide-word
  assembly from `addc` destination words.
