# lang0 named body entrances — discussion draft
Status: Working design for discussion, not an approved grammar or implementation specification. The optional body-name direction and `(b [name])` idea come from the current discussion; unresolved control-flow rules are identified below. This draft extends the [CCR-state reference design](2026-12-03-lang0-ccr-state-reference-design.md) and [lang0 contracts](2026-12-03-lang0-contracts.md).

## Intent
Allow a programmer to describe an explicit transfer of control to an earlier section of code without writing assembly labels or introducing a loop-specific construct. Lang0 already represents dependencies through nested expressions and execution order through the sequence of forms in a body. An optional name on the body itself would make its entrance available as a branch destination while keeping those existing relationships visible.

This design concerns source-level destinations, not register allocation, instruction scheduling, or the machine encoding of a branch. It does not make body completion jump anywhere: only an explicit control-transfer operation adds an edge contrary to ordinary fallthrough.

## Approaches considered
- A standalone `[check]` between body forms identifies a position without a new form, but separates the entrance from the code whose execution it begins.
- `([check] <expression>)` associates a destination with an expression, but introduces a general expression wrapper solely to name its entry.
- An **optional name on an existing body** associates the entrance with an ordered region of code, without an extra wrapper or a special loop form. This is the direction chosen for this draft. The body needs to contain the expression to be revisited; naming a branch's taken body does not also name the branch's condition.

## Working source shape
An explicit `INSTANCE_NAME` token such as `[check]` in a body-bearing form's name position denotes that body's entrance. An omitted token leaves the body anonymous in the source. This is an optional *source-visible* name, not a claim that the compiler has no private machine destinations for unnamed bodies. The proposed placement is immediately before the body's ordered forms:

```lisp
(progn [check]
  <form> ...)

(body [taken]
  <form> ...)
```

The `progn` head is provisional, as in the earlier lang0 drafts. `(body ...)` is already the working shape of a branch's deferred taken body. An implicit routine body should follow the same naming principle if it can be named, but the placement of its optional name relative to a routine's name and parameters is not specified here.

An explicit body name is introduced **in that body's immediate parent**, regardless of what kind of form the parent is. Its visibility and lexical lifetime follow the same scope boundaries as lang0 variables: the parent and code nested within its scope can refer to the name, but the name does not escape that scope merely because the body executes or completes. A named routine's body can therefore expose its name to the translation-unit parent; a nested named body's name belongs to its own parent instead of to the body it names. Code inside the named body can resolve its name through that parent. This is a rule about where a name is available in source, not about the lifetime of a runtime invocation or a stored code address. How name collisions and shadowing work remains open.

Once declared, a body name identifies that particular body for its lexical lifetime. Sharing variable-like scope boundaries does **not** give body names the mutability of variables: `(bind [check] ...)` is not a way to redirect `[check]` to another body. A local variable may hold a reference to a named body without changing the body's fixed identity.

The same `INSTANCE_NAME` convention is proposed for function names: a function can be understood as a named body with parameters and invocation/return behavior layered on top. This does not yet equate branching to a body's entrance with calling a function; a call may need its own activation and return path. The exact routine header and invocation syntax remain open.

`[check]` is not a symbol value, a `?check` binding, a CLIPS instance created at runtime, or necessarily a materialized address. The CLIPS scanner already emits an `INSTANCE_NAME` token distinct from `SYMBOL` and variable tokens, and `cortex/tokenizer.clp` retains it as a token for a later semantic pass to interpret according to its position. A bare `[name]` in a value position **always denotes a reference to the named body**, never the result of running that body. For an eligible function body, this is a callable function reference; the initial no-closure restriction below still applies. An eager body-bearing expression used as a value instead yields its *execution result*, if it has one under that form's result contract. If it produces `void`, it cannot supply a `bind` right-hand side. A branch's deferred `(body ...)` does not become an eager expression merely by appearing in a value-required position. Naming a body does not change whether that body's containing form evaluates it eagerly or defers it until a branch is taken.

The working direct-branch spelling is `(b [check])`: `b` transfers control to the entrance of the body named `[check]`. This is a branch to a source region, not a request to evaluate `[check]` as an ordinary value. `(b ?destination)` is also a source-level branch when that local variable's current value refers to a named body; it transfers to the referenced body's entrance without changing the variable or the name. A nonlocal/global variable cannot hold such a non-function body reference. Branch-if forms may still accept an inline deferred `(body ...)` as in the CCR draft; the named target is an additional destination mechanism, not an implicit repetition rule. Whether branch-if forms also accept a named body or a variable-held reference instead of an inline body is open.

## Initial first-class function boundary
A name identifying a function that needs **no captured state from an enclosing lexical activation** can be used as a function value. Such a reference may be bound to a variable, passed, and returned; the name itself stays fixed even if a variable holding its reference is subsequently rebound. Returning the value can carry a reference outside the name's lexical scope without making the name itself visible there. Invocation of a function value must still honor the function's parameters, call boundary, and return behavior, not behave like a raw `b` into its body. The representation of the value, indirect-call syntax, and code-residency requirements are not yet specified.

For this initial design, a returned or otherwise first-class nested function must not need parent-local variables or parameters captured from a particular invocation. A nested function with no such dependencies is eligible. A nested function **may** refer to parent-local state and be called directly while the relevant parent activation is available; that function's definition and direct call are not errors merely because it reads the parent scope. Only attempting to turn such a function into a first-class value is rejected until closure/environment support exists. This restriction is about carrying captured *lexical activation* state in a value, not a blanket prohibition on separately defined nonlocal data whose access and lifetime are specified elsewhere. How a direct nested call accesses the live parent state during lowering still needs a contract; a direct call must not assume a captured environment object already exists.

Non-function body references may also be held in **local** variables: `(bind ?destination [check])` is permitted when `[check]` resolves to a visible body name. `?destination` and `$?destination` denote the same local variable in single- and multifield use. Such a reference may **not** be held in a lang0 nonlocal/global variable (`?*destination*` or `$?*destination*`); “global” here does not mean an i960 physical global register. A variable may be rebound without redirecting `[check]` itself. A branch may use its current reference directly, as in `(b ?destination)`. Whether a body reference may escape its owning scope through a return, an outer local binding, or another transfer still needs explicit rules.

Holding a non-function body reference does **not** make that body a function value. A variable-held callable function reference and a reference to a branch destination have distinct invocation, control-flow, and validity rules. The restriction on non-function references in nonlocal/global variables does not by itself settle whether closed function values can be stored in those variables.

At a variable-target branch, the target body is the one referenced by the variable's **current** value, not necessarily the one originally assigned. The same entry-validity rules must apply whether the branch names a body directly or obtains its reference from a local variable. This source-level rule does not prescribe a single machine encoding: a fixed target can use a direct branch, while a runtime-selected target may require an indirect branch. How to validate potentially changing target values and represent their machine addresses remains open.

## Future effective-address integration
A compiler may eventually allow the existing effective-address forms to consume a body reference as a component of control-transfer operations, including calls. This possibility does not make `[name]` a raw address at source level, does not make an arbitrary named body callable, and does not add a legal operand to the current [MEM-format effective-address draft](2026-12-05-lang0-mem-format-effective-address-arguments.md). The forms, permitted body kinds, address representation, and call/return behavior require a later specification.

## Control-flow example
All heads and positions below are illustrative rather than final syntax. The example uses an enclosing, optionally named `progn` body so the comparison and branch test both lie **inside** the entrance being revisited:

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

On first entry, `cmpi` establishes CCR state and `bne` tests it. If its body is taken, `?i` changes and the explicit `b [check]` transfers to the start of `progn`'s body, where `cmpi` executes afresh. When `bne` is not taken, control proceeds to `?i` after the `progn`. If the inner `b` is omitted, reaching the bottom of the taken body does **not** go back to `[check]`: it takes the normal continuation after the branch chain, as the CCR draft already specifies.

Naming the *taken* `(body [taken] ...)` instead would identify that body's entrance, **after** the branch test. A transfer to `[taken]` would not re-evaluate the enclosing `cmpi` merely because that compare appears in the enclosing branch expression. Which transfers into deferred bodies are valid is a separate question; an entrance name must not be mistaken for a request to replay the containing expression.

## Boundaries inherited from existing contracts
- The body remains an ordered sequence: observable effects occur in source order except where explicit control transfer changes the path. A name itself has no observable effect.
- `bne` consumes a proven live CCR-state reference. Re-entering a comparison executes a new comparison and establishes new CCR provenance; the branch target does not preserve or restore an old physical AC.cc state.
- A branch out of a selected body prevents that body's normal completion and therefore does not take its ordinary join. A normally completing taken body still joins after the branch chain, not at the next nested branch test.
- Named entrances follow the existing lexical scope boundaries for visibility and lifetime without automatically changing `bind`: `bind` updates an existing visible variable or creates one in the nearest body-bearing scope. Body names remain fixed; closed function references can be variable values, and local variables can hold references to other named bodies. Reference escape and binding behavior on body re-entry still require definition.
- Source-visible instance-name destinations and compiler-generated internal labels have different roles. This draft does not require a one-to-one mapping between a name and a machine instruction or any particular i960 branch encoding.

## Decisions for further discussion
- **Using local body references:** Local variables may hold references to named bodies and `(b ?destination)` branches to the body referenced by the variable's current value; lang0 nonlocal/global variables may not hold non-function body references. Can such a reference escape its owning lexical scope through a return or an enclosing local variable? How are all possible destinations validated when the variable changes? A direct i960 `b` has a relative target, whereas `bx` uses a memory-format target; lowering must choose an appropriate encoding without changing the source-level rule.
- **Function-value details:** What is the syntax for indirect calls, and how are callable values represented and kept valid? How does a directly called nested function access an active parent's locals? First-class conversion of such a function is initially an error; closure/environment support can later remove that restriction without changing the validity of its direct calls.
- **Effective-address integration:** If a control-transfer operation accepts a body reference through an effective-address form, which components and body kinds are legal, and how does this interact with the call boundary? No current MEM-format source form is extended by this draft.
- **Entry validity:** Even when a name is lexically visible, which named bodies may a branch target: its own body, an enclosing body, or a later sibling? In particular, should jumping directly into a deferred taken body, or past forms that establish bindings or CCR state, be prohibited or given explicit semantics? Lexical visibility does not by itself establish that a transfer is valid.
- **Re-entry:** What happens to body-local bindings and the body's eventual result when control re-enters its entrance? Is a branch to an already active enclosing body different from entry into an inactive body?
- **Names and grammar:** What is the exact name position for a routine's implicit body? Are duplicate names rejected or can a nested scope introduce a distinct fixed name that shadows an outer one? Are forward references permitted, and can a branch-if accept a named body in place of its inline `(body ...)`?

None of these open decisions changes the core distinction: the body's name identifies an entrance; the branch supplies the transfer; the body's end alone does not.
