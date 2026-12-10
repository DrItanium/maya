# lang0 named body entrances — discussion draft
Status: Working design for discussion, not an approved grammar or implementation specification. The optional body-name direction and `(b [name])` idea come from the current discussion; unresolved control-flow rules are identified below. This draft extends the [CCR-state reference design](2026-12-03-lang0-ccr-state-reference-design.md) and [lang0 contracts](2026-12-03-lang0-contracts.md).

## Intent
Allow a programmer to describe an explicit transfer of control to an earlier section of code without writing assembly labels or introducing a loop-specific construct. Lang0 already represents dependencies through nested expressions and execution order through the sequence of forms in a body. An optional name on the body itself would make its entrance available as a branch destination while keeping those existing relationships visible.

This design concerns source-level destinations, not register allocation, instruction scheduling, or the machine encoding of a branch. It does not make body completion jump anywhere: only an explicit control-transfer operation adds an edge contrary to ordinary fallthrough.

## Approaches considered
- A standalone `[check]` between body forms identifies a position without a new form, but separates the entrance from the code whose execution it begins.
- `([check] <expression>)` associates a destination with an expression, but introduces a general expression wrapper solely to name its entry.
- An **optional name on an existing body** associates the entrance with an ordered region of code, without an extra wrapper or a special loop form. This is the direction chosen for this draft. To revisit an expression, the body must contain it; an empty named body is nevertheless valid, and naming a branch's taken body does not also name the branch's condition.

## Working source shape
An explicit `INSTANCE_NAME` token such as `[check]` in a body-bearing form's name position denotes that body's entrance. An omitted token leaves the body anonymous in the source. This is an optional *source-visible* name, not a claim that the compiler has no private machine destinations for unnamed bodies. The proposed placement is immediately before the body's ordered forms:

```lisp
(progn [check]
  <form> ...)

(body [taken]
  <form> ...)

(progn [empty])
```

The `progn` head is the established layer-0 symbol for an eager ordered body; the shown position of optional `[name]` remains provisional. `(body ...)` remains the working shape of a branch's deferred taken body, not a general lazy ordered-body form. A distinct lazy-body head may be considered in the future, but none is specified here. A layer-0 body may also have no forms, with or without an optional name: it performs no body-form effects and completes normally as `void`, not with an ordinary value or `FALSE`. Its name still identifies an entrance but does not make an otherwise ineligible transfer valid; an empty body's normal completion is not an explicit `b`. An implicit routine body should follow the same naming principle if it can be named, but the placement of its optional name relative to a routine's name and parameters is not specified here.

An explicit body name is introduced **in that body's immediate parent**, regardless of what kind of form the parent is. Its visibility and lexical lifetime follow the same scope boundaries as lang0 variables: the parent and code nested within its scope can refer to the name, but the name does not escape that scope merely because the body executes or completes. The name is resolvable throughout that parent scope, including in forms written before the named body; no separate forward declaration is required. A named routine's body can therefore expose its name to the translation-unit parent; a nested named body's name belongs to its own parent instead of to the body it names. Code inside the named body can resolve its name through that parent. This is a rule about where a name is available in source, not about the lifetime of a runtime invocation or a stored code address. Duplicates within one scope or along its lexical ancestor chain are invalid as specified below.

Two distinct bodies cannot introduce the **same body name in one immediate parent**, nor can a body name duplicate one introduced in an enclosing lexical scope: nested body-name shadowing is invalid. This is a source error rejected before execution, whether the bodies are sequential, deferred, mutually exclusive at runtime, or unreachable; source order and path selection do not choose which entrance the name denotes. Both `(progn (progn [foo] ...) (progn [foo] ...))` and `(progn [foo] ... (progn [foo] ...))` are invalid. The same spelling is permitted for body names in non-overlapping lexical scopes: `(progn (progn [left] (progn [foo] ...)) (progn [right] (progn [foo] ...)))` is valid with respect to body-name uniqueness. This does not make a name visible outside its own scope or permit a branch to an otherwise ineligible body. Name/linkage rules across translation units remain open.

A body name identifies that particular body throughout its parent's lexical scope, even before its source declaration. Sharing variable-like scope boundaries does **not** give body names the mutability of variables: `(bind [check] ...)` is not a way to redirect `[check]` to another body. A local variable may hold a reference to a named body without changing the body's fixed identity.

The same `INSTANCE_NAME` convention is proposed for function names: a function can be understood as a named body with parameters and invocation/return behavior layered on top. This does not yet equate branching to a body's entrance with calling a function; a call may need its own activation and return path. The exact routine header and invocation syntax remain open.

`[check]` is not a symbol value, a `?check` binding, a CLIPS instance created at runtime, or necessarily a materialized address. The CLIPS scanner already emits an `INSTANCE_NAME` token distinct from `SYMBOL` and variable tokens, and `cortex/tokenizer.clp` retains it as a token for a later semantic pass to interpret according to its position. A bare `[name]` in a value position **always denotes a reference to the named body**, never the result of running that body. For an eligible function body, this is a callable function reference; the initial no-closure restriction below still applies. An eager body-bearing expression used as a value instead yields its *execution result*, if it has one under that form's result contract. If it produces `void`, it cannot supply a `bind` right-hand side. A branch's deferred `(body ...)` does not become an eager expression merely by appearing in a value-required position, and its final value does not become the branch-if chain's result. Naming a body does not change whether that body's containing form evaluates it eagerly or defers it until a branch is taken.

The working direct-branch spelling is `(b [check])`: `b` transfers control to the entrance of the body named `[check]`, subject to the initial target restriction below. This is a branch to a source region, not a request to evaluate `[check]` as an ordinary value. `(b ?destination)` is also a source-level branch when that local variable's current value refers to a named body; it transfers to the referenced body's entrance without changing the variable or the name and is subject to the same restriction. A nonlocal/global variable cannot hold such a non-function body reference. A branch-if has exactly one taken destination: its existing inline deferred `(body ...)`, a directly named body such as `[check]`, or a local variable holding a body reference such as `?destination`. On a true test, either body-reference alternative transfers exactly as `(b [check])` would; it does not evaluate the body as an ordinary value or return to the abandoned branch-if chain's join. On a false test, branch-if does not read a variable-held destination and retains its existing not-taken CCR continuation. Variable-held transfers require the single-target proof below. These are source-level directions, not final head or operand spellings.

An explicit `b` is a control-flow terminator at its source location: after transferring to its target, it does not complete there as a value-producing or normally completing `void` form. Later forms in the current body are skipped on that transfer path, though another path may still reach them. The same holds for a branch-if's true edge to a directly named or proven variable-held body; the false edge continues under the branch-if's separate not-taken rule. This does not alter how a selected inline deferred taken body completes, nor resolve the provisional self-back-edge restriction for value-used bodies.

If a form is provably unreachable on every valid path, lang0 currently warns rather than rejecting it solely for that reason. A form reached through a branch-if's false continuation or another valid path is not unreachable merely because a different path transfers away. This warning does not make an invalid branch target or another independent source error valid.

## Initial first-class function boundary
A name identifying a function that needs **no captured state from an enclosing lexical activation** can be used as a function value. Such a reference may be bound to a variable, passed, and returned; the name itself stays fixed even if a variable holding its reference is subsequently rebound. Returning the value can carry a reference outside the name's lexical scope without making the name itself visible there. Invocation of a function value must still honor the function's parameters, call boundary, and return behavior, not behave like a raw `b` into its body. The representation of the value, indirect-call syntax, and code-residency requirements are not yet specified.

For this initial design, a returned or otherwise first-class nested function must not need parent-local variables or parameters captured from a particular invocation. A nested function with no such dependencies is eligible. A nested function **may** refer to parent-local state and be called directly while the relevant parent activation is available; that function's definition and direct call are not errors merely because it reads the parent scope. Only attempting to turn such a function into a first-class value is rejected until closure/environment support exists. This restriction is about carrying captured *lexical activation* state in a value, not a blanket prohibition on separately defined nonlocal data whose access and lifetime are specified elsewhere. How a direct nested call accesses the live parent state during lowering still needs a contract; a direct call must not assume a captured environment object already exists.

Non-function body references may also be held in **local** variables: `(bind ?destination [check])` is permitted when `[check]` resolves to a visible body name. `?destination` and `$?destination` denote the same local variable in single- and multifield use. Such a reference may **not** be held in a lang0 nonlocal/global variable (`?*destination*` or `$?*destination*`); “global” here does not mean an i960 physical global register. A variable may be rebound without redirecting `[check]` itself. A branch may use its current reference directly, as in `(b ?destination)`. Whether a body reference may escape its owning scope through a return, an outer local binding, or another transfer still needs explicit rules.

Holding a non-function body reference does **not** make that body a function value. A variable-held callable function reference and a reference to a branch destination have distinct invocation, control-flow, and validity rules. The restriction on non-function references in nonlocal/global variables does not by itself settle whether closed function values can be stored in those variables.

At a variable-held `(b ?destination)` or branch-if, the target body is the one referenced by the local variable's **current** value on the path that transfers, not necessarily the body originally assigned to that variable. A branch-if evaluates its CCR dependency and performs its test first; it reads its destination variable only on the taken path, after any preceding source-ordered effects. A false test does not require the variable to have a value on that path and does not enter the target. An unconditional `b` always uses its destination when reached.

**One fixed target per static branch site:** Before executing the code, the compiler or interpreter must prove that on every reachable path that transfers at a given variable-held branch site, the variable exists and its current value identifies the **same one** named body. That body must be the current active body or an active enclosing body in the same activation on each such path, and the transfer must satisfy the existing value-used-body restrictions. For a branch-if, this proof concerns its reachable **taken** paths; a false path does not use or validate the destination's current value. Changes to the variable during earlier operand evaluation, including the CCR-producing expression, must be accounted for. If the proof cannot establish one eligible body for the site, the source is invalid before its effects execute. In particular, two possible bodies at one transferring site are not accepted even if both are active, and an unbound, non-body, inactive, or otherwise invalid destination on a transferring path is an error. This is a source-level proof obligation, not a prescribed analysis algorithm.

The proven body identity allows fixed-target branch lowering at that site. A body reference held in a variable does **not** request that an i960 `b` or branch-if instruction be rewritten with a runtime displacement, nor does it become a raw machine address. The choice of fixed encoding or private lowering labels remains a compiler responsibility. Genuinely runtime-selected targets, body-address representation, and indirect-transfer lowering require a separate lower-layer contract; this design does not extend MEM effective-address source forms to accept body references.

## Future effective-address integration
A compiler may eventually allow the existing effective-address forms to consume a body reference as a component of control-transfer operations, including calls. This possibility does not make `[name]` a raw address at source level, does not make an arbitrary named body callable, and does not add a legal operand to the current [MEM-format effective-address draft](2026-12-05-lang0-mem-format-effective-address-arguments.md). The forms, permitted body kinds, address representation, and call/return behavior require a later specification.

## Control-flow example
The `progn` head is established; other heads and positions below follow their separate contracts or remain illustrative. The example uses an enclosing, optionally named `progn` body so the comparison and branch test both lie **inside** the entrance being revisited:

```lisp
(routine [count-up] ()
  (bind ?i 0)
  (progn [check]
    (bne (cc (cmpi ?i 3))
         (body
           (bind ?i (addi ?i 1))
           (b [check]))))
  ?i)
```

On first entry, `cmpi` establishes CCR state and `bne` tests it. If its body is taken, `?i` changes and the explicit `b [check]` transfers to the start of `progn`'s body, where `cmpi` executes afresh. When `bne` is not taken, control proceeds to `?i` after the `progn`. If the inner `b` is omitted, reaching the bottom of the taken body does **not** go back to `[check]`: it takes the continuation owned by the outermost branch-if in its chain, as the CCR draft specifies.

Naming the *taken* `(body [taken] ...)` instead would identify that body's entrance, **after** the branch test. A transfer to `[taken]` would not re-evaluate the enclosing `cmpi` merely because that compare appears in the enclosing branch expression. Which transfers into deferred bodies are valid is a separate question; an entrance name must not be mistaken for a request to replay the containing expression.

Alternatively, a directly named branch-if destination can express the back-edge without an inline taken body. The following working shape places both the update and comparison inside the named body, so re-entry executes them again:

```lisp
(routine [count-up] ()
  (bind ?i 0)
  (progn [check]
    (bind ?i (addi ?i 1))
    (bne (cc (cmpi ?i 3)) [check]))
  ?i)
```

When `bne` is taken, control restarts `[check]`; it does not complete a taken body or reach the branch-if's old join. When it is not taken, execution continues after the `progn`. The binding of `?i` belongs to the enclosing routine, so the update persists across re-entry; any binding owned by `[check]` would instead start fresh. This illustration does not fix the final `routine` or branch-if spellings or the position of optional `[check]`.

The named destination in this illustration could instead be a visible local `?destination` bound to `[check]`, provided the single-target proof establishes `[check]` on every path where `bne` is taken. If some taken paths could instead select another body, that variable-held branch-if is invalid in the initial design even when the other body is also active.

## Entry past a required binding
A body name being visible does not make every path to its entrance valid. In the following illustrative sibling-body case, the branch skips the only `bind` that would supply `?x` before `[second]` reads it:

```lisp
(progn
  (progn [first]
    (b [second]))
  (bind ?x 42)
  (progn [second]
    ?x))
```

**This transfer is invalid.** The compiler/interpreter must not invent a value for `?x` or proceed as though the skipped binding executed. A path that reaches a use requiring a binding must actually establish that binding before the use; a source-visible name or destination is not proof that its required work occurred. Even if `?x` had an earlier value, skipping its update could make the source hard to follow. The initial explicit-branch restriction below excludes sibling transfers altogether; the shown path remains invalid independently because it also lacks a required binding.

## Initial explicit-branch targets
In the initial layer-0 design, an explicit branch to a named body entrance may target only the **currently executing body** or an **active enclosing body** in the same control-flow activation. Such a branch is an explicit back-edge to an entrance, not an invocation of the body or an automatic jump performed by its normal completion. Name visibility by itself does not make another target eligible.

The same restriction applies to a branch-if's **directly named or proven variable-held** taken destination. A true test transfers as an explicit `b` to that active entrance and abandons the current branch-if chain; it does not select the body as a deferred arm that can complete and rejoin the chain. A false test does not read a variable-held destination, does not enter the target, and may forward the proven live CCR reference and failed-test information to a nested not-taken test. A body reference does not replay a comparison outside its body, create a function activation, or grant entry to a visible but inactive body.

An explicit `b` to a sibling body, a body that is not active on this path, or a deferred taken body that was not selected is **outside the initial design**. This is a deliberate source-level restriction for legible execution flow, not a claim that every sibling branch would lack a value; sibling transfers may be reconsidered after their entry contract is specified. The restriction applies equally to `(b [name])`, a proven `(b ?destination)`, and the taken destination of a branch-if. A variable-held site must pass the pre-execution single-target proof above; lexical visibility alone is not sufficient.

Normal sequential execution of sibling bodies and a branch-if's selection of its inline deferred `(body ...)` are not explicit `b` transfers to a named entrance and are unaffected. A branch from inside an already selected deferred body to its own entrance is subject to the same active-body rule; it does not re-run the enclosing branch test. Body-local bindings, path-sensitive CCR references, and the restriction on explicit branching from a value-used body follow below. This rule does not make a branch into a function call or establish a new function activation.

## Fresh body-local bindings on entry
Every entry to a body, including a permitted branch back to its own or an active enclosing body's entrance, starts **fresh for bindings owned by that body**. A value held by one of its local bindings on a previous pass cannot be read on the new pass until that binding is established again. No old value or fabricated default fills the gap. The same rule applies to nested bodies when they are entered again.

Bindings owned by a body *outside* the re-entered body keep their current values. In particular, a `bind` inside the re-entered body that updates a visible enclosing binding remains an update to that enclosing binding, not an implicit local shadow declaration; the updated value is available on the next pass. A branch from a nested body to an active enclosing body abandons the nested body's local binding values and begins a fresh entry for the target body's locals. This is a source-level lifetime rule, not a requirement to choose any particular register-allocation or runtime storage mechanism.

The compiler/interpreter must reject a path that reads a fresh body-local binding before a binding has been established on that entry, even if a previous pass assigned it. The restriction below keeps explicit named-body transfers out of bodies whose results are being consumed; it applies equally to a branch-if with a directly named or proven variable-held taken destination. CCR uses after permitted transfers follow the path-sensitive rule below.

## CCR references on re-entry
A CCR consumer in a named body may use an explicit `(cc ?state)` from an enclosing binding after normal entry or a permitted back-edge. On **every** path reaching that consumer, `?state`'s current result must have CCR provenance from a producer whose AC.cc version is still live. Different paths or passes may supply different producer executions; the body need not perform a fresh comparison merely because it was re-entered. A body-local `?state` starts fresh on each entry and must be established again before use. The branch neither forwards ambient CCR provenance nor restores a previously clobbered state. See the [CCR-state reference design](2026-12-03-lang0-ccr-state-reference-design.md#ccr-references-at-named-body-entrances) for a path-sensitive example. This does not relax the active-target or value-used-body restrictions.

## Explicit branches in value-used bodies
An explicit named-body branch that **escapes** a body whose result is being used as a value is invalid. This applies to a body used as a `bind` right-hand side, as an operand, or in any other value-required position: leaving it before normal completion abandons the pending value computation and gives the enclosing consumer no result. No rule pretends the consumer completes without its value, supplies `FALSE` or `void`, or silently skips it. This restriction applies whether the branch uses `(b [name])` or `(b ?destination)`; a variable-held destination cannot make an escape valid.

For example, the following earlier suggestion is invalid, not a request to define a partially completed `bind`:

```lisp
(progn [again]
  (bind ?result
    (progn
      (b [again])
      7))
  ?result)
```

The inner `progn` is used as the value for `bind`, so its branch to `[again]` escapes the value-used body and is invalid. A branch-if with a directly named or proven variable-held taken destination has the same restriction on an escaping taken edge; making the transfer conditional does not provide the abandoned value. Separately, the initial design **provisionally disallows** explicit named-body transfers that stay within a value-used body, including a self-back-edge such as `(progn [retry] (b [retry]) 7)` used as a value. This provisional restriction also applies to a branch-if's directly named or proven variable-held self-back-edge. Unlike the escape, a self-back-edge restarts the body without abandoning its enclosing value computation: a body that later completes normally could still supply its result. The self-back-edge restriction is a source-clarity choice, not a consequence of an impossible value result, and may be retracted.

**Open question:** Is disallowing a self-back-edge within a value-used body too restrictive? Should the initial restriction be retained for clearer value flow, or retracted so a body can loop and then complete with a value? A body still yields its final form's value on **normal completion** under the existing result contract. Explicit named-body branches from bodies used only for their effects remain permitted when the other target and lifetime rules allow them. A branch-if selecting its own inline deferred `(body ...)` is not a source-level `b` to a named entrance and remains unaffected.

## Boundaries inherited from existing contracts
- The body remains an ordered sequence: observable effects occur in source order except where explicit control transfer changes the path. A name itself has no observable effect.
- `bne` consumes a proven live CCR-state reference. Re-entering a comparison executes a new comparison and establishes new CCR provenance; branching never restores a previously clobbered AC.cc state. An explicit reference to an enclosing binding remains usable only if its current producer is live on every reaching path.
- A branch out of a selected body prevents that body's normal completion and therefore does not take its ordinary join. A normally completing inline taken body reaches the continuation owned by the outermost branch-if in its chain, not the next nested branch test; it supplies no ordinary value to the chain. A directly named or proven variable-held taken destination is instead a `b`-equivalent transfer and does not rejoin the abandoned chain.
- Named entrances follow the existing lexical scope boundaries for visibility and lifetime without automatically changing `bind`: `bind` updates an existing visible variable or creates one in the nearest body-bearing scope. Body names remain fixed; closed function references can be variable values, and local variables can hold references to other named bodies. Fresh entry clears the previous values of bindings owned by the re-entered body; reference escape remains open.
- Source-visible instance-name destinations and compiler-generated internal labels have different roles. This draft does not require a one-to-one mapping between a name and a machine instruction or any particular i960 branch encoding.

## Decisions for further discussion
- **Using local body references:** Local variables may hold references to named bodies; `(b ?destination)` and a variable-held branch-if use the current reference only on paths that transfer. At each site, pre-execution validation must prove one and the same eligible active target on all such paths; otherwise the site is invalid, even if multiple possible targets are individually legal. Lang0 nonlocal/global variables may not hold non-function body references. Can such a reference escape its owning lexical scope through a return or an enclosing local variable? Genuinely runtime-selected destinations and the required body-address and indirect-transfer contracts remain separate questions; neither branch instruction is dynamically re-encoded.
- **Function-value details:** What is the syntax for indirect calls, and how are callable values represented and kept valid? How does a directly called nested function access an active parent's locals? First-class conversion of such a function is initially an error; closure/environment support can later remove that restriction without changing the validity of its direct calls.
- **Effective-address integration:** If a control-transfer operation accepts a body reference through an effective-address form, which components and body kinds are legal, and how does this interact with the call boundary? No current MEM-format source form is extended by this draft.
- **Entry validity:** Explicit branches initially target only the current active body or an active enclosing body, whether named directly or held in a local variable. A branch-if may likewise use a directly named or proven single-target variable-held active-body reference in place of its inline deferred body. Sibling and inactive-body targets are outside this initial design, even if a binding already has a value; the separate skipped-required-binding case is independently invalid. Whether later designs admit any such transfers remains open. A CCR reference still requires its own proven live producer on the path that uses it.
- **Re-entry and results:** Body-local binding values start fresh at each entry; enclosing bindings retain their current values. An explicit `(cc ?state)` may name different producers on different incoming paths only when the current result is live at its consumer on every path. An explicit branch escaping a value-used body is invalid because it abandons the pending value computation. A self-back-edge inside such a body does not abandon that computation but is provisionally disallowed for source clarity; should this restriction be retained or retracted to allow loop-valued bodies? The exact analysis proving a single fixed variable-held target is an implementation question, not permission for runtime target selection.
- **Names and grammar:** Duplicate body names in one immediate parent or along its enclosing lexical scope chain are rejected before execution, regardless of reachability or path selection; nested shadowing is not permitted. The same body name may be reused in non-overlapping lexical scopes. A tagged body name resolves throughout its parent scope without a forward declaration, including before its body appears in source; resolution alone does not permit a branch to an ineligible target. What is the exact name position for a routine's implicit body, and what are the final branch-if head and operand spellings? The lifetime/extent of the translation-unit scope for top-level named bodies is deferred; naming across translation units remains open. Directly named and proven single-target local-variable alternatives are established; genuinely runtime-selected targets remain open.

None of these open decisions changes the core distinction: the body's name identifies an entrance; the branch supplies the transfer; the body's end alone does not.
