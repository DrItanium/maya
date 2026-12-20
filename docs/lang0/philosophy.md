# lang0 philosophy: make relationships visible

Status: Design philosophy for evaluating lang0 proposals, not a complete grammar or an
implementation specification. The examples below illustrate existing directions; `progn` is the
settled layer-0 head for an eager ordered body, and `body` is the settled head specifically for a
branch-if's inline deferred taken arm. Both place an optional name immediately after the head; other
spellings remain provisional.

## Intent

Lang0 should make the relationships a reader needs to understand visible in the source's layout. A
reader should be able to find where a value comes from, where a name is available, what work can
have an effect, and which control path can execute without reconstructing an invisible sequence of
machine instructions. This matters especially for a language close to i960 assembly, where flat
instructions leave many such relationships for the programmer to track mentally.

**Explicitness is about semantic relationships, not spelling out every machine detail.**
Parentheses, proximity, and named forms should carry useful information. Register allocation,
private branch labels, and instruction encoding can remain compiler responsibilities when they do
not conceal a source-level choice.

## Principles

1. **Put a choice where it matters.** A feature is opted into at its point of use: the relevant form
   or operand makes the choice visible where a reader encounters its consequence. Do not make a
   reader search for a distant switch or infer a feature from ambient machine state. Explicit
   selection of a condition-code dependency is one example; it does not imply that every possible
   selector spelling has been decided.
2. **Keep related work spatially close.** A value's production and its immediate consumer should be
   adjacent when practical. If a value needs reuse, give it a name near the first use rather than
   duplicating its computation or hiding a dependency. Source order also communicates observable
   effects: child expressions and body forms execute left-to-right, subject to explicit control flow
   and deferred bodies.
3. **Use nesting to show containment and dependency.** A nested expression supplies a value to its
   enclosing operation; an explicitly body-bearing form groups an ordered region of work and owns
   its local bindings. An ordinary operation's parentheses express association, not a new lexical
   scope. Depth should reveal a relationship, not merely add punctuation.
4. **Make name lifetime legible.** A name introduced in a body-bearing scope is available within
   that scope and not outside it; a body's result may still carry a value outward. `bind` changes
   the nearest visible binding if there is one, and otherwise introduces one in the nearest
   body-bearing scope. Therefore an inner `bind` is not an implicit shadowing declaration. A name's
   lexical lifetime is distinct from the lifetime of the value it holds, a runtime activation, or a
   physical register's live range.
5. **Never substitute an implicit dependency for an explicit one.** A variable's current value, an
   address held in that value, a condition-code state, and the address of possible storage for the
   variable are different things. A condition-code consumer must identify a valid producer rather
   than reading whatever the hardware happens to hold. If a meaningful dependency cannot be proved,
   report it rather than guess, silently replay work, or conjure a default.
6. **Make control-flow boundaries visible.** A named body's entrance is not itself a jump, and a
   branch is not a call. Lexical visibility of a name does not guarantee that every transfer to it
   is valid. An eager `progn` can complete at its end; a selected branch-if `(body ...)` cannot and
   must explicitly specify its exit on every reachable path. The not-taken branch-if path continues
   in sequence, but the compiler must not invent a taken-arm join. Source layout should help a
   reader see the entry, the possible path, and which exit is actually taken.

For example, in the working body-and-binding notation:

```lisp
(progn
  (bind ?sum (addo ?left ?right))
  (progn
    (bind ?local (addi ?sum 1))
    ?local)
  ?sum)
```

The nested arithmetic shows where each input is used. The inner body's `?local` belongs to that
body, while the outer `?sum` remains available after it. The inner body can produce a value without
exporting its local name. This example does not settle any still-open spellings or imply that all
parentheses introduce scopes.

## Layered language design

Lang0 is a hierarchy of language layers, not a single flat set of features. Each layer depends on
the layer immediately below it for the capabilities it uses. The hierarchy bottoms out at the
compiler/interpreter layer; that layer is not itself another language layer to which source
constructs can appeal for missing semantics.

- **Layer -1 (or lower): compiler/interpreter.** This is the bottom of the hierarchy. It takes the
  language layers and compiles or interprets them to produce their output. Its implementation will
  use CLIPS and C++. Its detailed architecture does not need to be specified now.
- **Layer 0: instruction layer.** This is the lowest source-language layer. It exposes the
  instructions and other primitive constructs that higher layers need to express their behavior. It
  must have explicit contracts for the capabilities higher layers build on; not every primitive has
  to correspond one-to-one with an i960 instruction. This layer also includes primitive data types like
  `integer`, `ordinal`, `real`, `long real`, `extended real`, `byte ordinal`, `byte integer`, 
  `short integer`, `short ordinal`, `quad ordinal`, `long integer`, `long ordinal`, and `triple ordinal`. 
  Not all builtin functions are directly associated with a specific i960 instruction but a large 
  number of them do. Layer 0 includes `float-format`, which selects a primitive floating-point
  source format before rounding. Higher-layer wrappers can make that selection more concise:
  `(binary32 1.5)` expands to `(float-format binary32 1.5)`; analogous wrappers for the other
  formats are intended, with their names and exact higher layers still open.
- **Layer 1: higher-level type descriptions.** This layer begins the design of types such as
  Boolean, symbol, and string. Binary `logical-and` and `logical-or` belong here; each takes exactly
  two Boolean operands and short-circuits left-to-right. The second operand and its effects do not
  execute once the result is known. Unary Boolean negation and equality of two Boolean values also
  belong here; their source spellings are open. This describes source behavior, not a new machine
  instruction or an assigned use of the currently unused connective-constraint tokens. Whether
  `~` can express Boolean negation remains a later question.
- **Other higher-layer constructs:** These express more convenient constructs using lower-layer
  capabilities. Differently named Boolean conjunction and disjunction forms above Layer 1 accept
  any positive number of operands by composing the binary operations, preserving left-to-right
  short-circuiting; a single operand is evaluated once and returned. Functions, for example, are
  higher-layer syntactic sugar rather than an unexplained compiler-level primitive. The precise
  placement of these variadic forms, `if`, and functions, the full Layer 1 type contracts, the
  number of further layers, and the inventory of instruction-layer primitives remain to be designed.

A programmer may use forms from several language layers in one program. The compiler/interpreter
translates higher-layer forms into lower-layer forms, ultimately reaching the instruction layer and
then its implementation. Using a higher-layer form is a visible, point-of-use choice: a reader
should recognize the abstraction where it appears and be able to understand its meaning in terms of
lower-layer relationships. Higher layers may infer or package details that the instruction layer
asks the programmer to state, but must preserve its observable behavior and make their own scope and
lifetime rules clear.

**Do not bypass a missing lower-layer capability.** Before specifying a higher-layer feature,
identify the lower-layer operations and contracts needed to express it, including its effects,
dependencies, scope, and control flow. If those capabilities are absent or insufficient, discuss
and, if appropriate, specify the missing lower-layer feature first. Do not grant the higher layer
special semantics available only through the compiler/interpreter or an ad hoc lowering shortcut. An
implementation may optimize a translation, but the result must retain the semantics of the
layer-by-layer expression.

The instruction layer includes binding, ordered bodies and their scopes, named body entrances, and
explicit control transfers as compositional primitives, alongside its instruction-facing operations.
`if` and functions are higher-layer constructs. The existing drafts illustrate their behavior but do
not settle final syntax, entry validity, or the exact lower-layer mechanisms needed for function
arguments, return, and state. Those mechanisms must be identified and specified before a function
contract is complete; doing so does not require finishing the compiler/interpreter design first.

## A review test for new proposals

When considering a lang0 feature, ask:

- Can a reader identify the feature's use and its consequences at the relevant source location?
- Does placing related operations together or nesting them make their relationship clearer without
  obscuring execution order?
- Is it clear which body owns each new name, whether a binding updates an outer name, and where that
  name stops being usable?
- Are value, address, condition-code, and control-flow dependencies stated rather than inferred from
  incidental machine state?
- Can the compiler choose registers, encodings, and private labels without changing what the source
  visibly promises?
- Could this construct live in a higher layer while preserving the underlying behavior and making
  its use recognizable?
- Can each capability it needs be expressed by the layer immediately below it, or must that lower
  layer be specified first?

If a proposal makes the common path shorter by hiding one of these answers, it should justify that
trade-off rather than treating brevity as clarity. Conversely, extra syntax that only exposes an
encoding detail, without clarifying a source-level relationship, does not serve this philosophy.

## Boundary

This document guides design decisions; it does not resolve the open syntax for data/address
selection, body entry validity, or all feature-specific lifetime rules. The working
[structured-language draft](superpowers/specs/2026-12-02-i960-structured-language-design.md),
[lang0 contracts](superpowers/specs/2026-12-03-lang0-contracts.md),
[condition-code design](superpowers/specs/2026-12-03-lang0-ccr-state-reference-design.md), and
[named-body draft](superpowers/specs/2026-12-09-lang0-named-body-entrances-design.md) provide the
relevant examples and open questions. This philosophy should be used to evaluate those choices, not
as evidence that every draft is approved.
