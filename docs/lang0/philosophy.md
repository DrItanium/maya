# lang0 philosophy: make relationships visible

Status: Design philosophy for evaluating lang0 proposals, not a grammar or an implementation specification. The examples below illustrate existing directions; their form names are not final syntax.

## Intent

Lang0 should make the relationships a reader needs to understand visible in the source's layout. A reader should be able to find where a value comes from, where a name is available, what work can have an effect, and which control path can execute without reconstructing an invisible sequence of machine instructions. This matters especially for a language close to i960 assembly, where flat instructions leave many such relationships for the programmer to track mentally.

**Explicitness is about semantic relationships, not spelling out every machine detail.** Parentheses, proximity, and named forms should carry useful information. Register allocation, private branch labels, and instruction encoding can remain compiler responsibilities when they do not conceal a source-level choice.

## Principles

1. **Put a choice where it matters.** A feature is opted into at its point of use: the relevant form or operand makes the choice visible where a reader encounters its consequence. Do not make a reader search for a distant switch or infer a feature from ambient machine state. Explicit selection of a condition-code dependency is one example; it does not imply that every possible selector spelling has been decided.
2. **Keep related work spatially close.** A value's production and its immediate consumer should be adjacent when practical. If a value needs reuse, give it a name near the first use rather than duplicating its computation or hiding a dependency. Source order also communicates observable effects: child expressions and body forms execute left-to-right, subject to explicit control flow and deferred bodies.
3. **Use nesting to show containment and dependency.** A nested expression supplies a value to its enclosing operation; an explicitly body-bearing form groups an ordered region of work and owns its local bindings. An ordinary operation's parentheses express association, not a new lexical scope. Depth should reveal a relationship, not merely add punctuation.
4. **Make name lifetime legible.** A name introduced in a body-bearing scope is available within that scope and not outside it; a body's result may still carry a value outward. `bind` changes the nearest visible binding if there is one, and otherwise introduces one in the nearest body-bearing scope. Therefore an inner `bind` is not an implicit shadowing declaration. A name's lexical lifetime is distinct from the lifetime of the value it holds, a runtime activation, or a physical register's live range.
5. **Never substitute an implicit dependency for an explicit one.** A variable's current value, an address held in that value, a condition-code state, and the address of possible storage for the variable are different things. A condition-code consumer must identify a valid producer rather than reading whatever the hardware happens to hold. If a meaningful dependency cannot be proved, report it rather than guess, silently replay work, or conjure a default.
6. **Make control-flow boundaries visible.** A named body's entrance is not itself a jump, and a branch is not a call. Lexical visibility of a name does not guarantee that every transfer to it is valid. Source layout should help a reader see the entry, the possible path, and what happens on ordinary completion; any exceptional path needs an explicit contract.

For example, in the working body-and-binding notation:

```lisp
(progn
  (bind ?sum (addo ?left ?right))
  (progn
    (bind ?local (addi ?sum 1))
    ?local)
  ?sum)
```

The nested arithmetic shows where each input is used. The inner body's `?local` belongs to that body, while the outer `?sum` remains available after it. The inner body can produce a value without exporting its local name. This example does not prescribe final form names or imply that all parentheses introduce scopes.

## Layers of expression

Raw lang0 is the explicit foundation, not a requirement that every program be written at the same level of detail. Higher layers can provide familiar constructs from other languages by expressing them in terms of lower-layer relationships. A construct belongs in a higher layer when it can spare the programmer repetition without making its effects, dependencies, or scope misleading.

Using a higher-layer construct is itself a visible, point-of-use choice: a reader should recognize the abstraction where it appears and be able to understand what it means in terms of the underlying layer. Higher layers may infer or package details that raw lang0 asks the programmer to state, but they must preserve its observable behavior and make their own scope and lifetime rules clear. This keeps the raw language small and inspectable without forbidding more convenient ways to write programs.

## A review test for new proposals

When considering a lang0 feature, ask:

- Can a reader identify the feature's use and its consequences at the relevant source location?
- Does placing related operations together or nesting them make their relationship clearer without obscuring execution order?
- Is it clear which body owns each new name, whether a binding updates an outer name, and where that name stops being usable?
- Are value, address, condition-code, and control-flow dependencies stated rather than inferred from incidental machine state?
- Can the compiler choose registers, encodings, and private labels without changing what the source visibly promises?
- Could this construct live in a higher layer while preserving the underlying behavior and making its use recognizable?

If a proposal makes the common path shorter by hiding one of these answers, it should justify that trade-off rather than treating brevity as clarity. Conversely, extra syntax that only exposes an encoding detail, without clarifying a source-level relationship, does not serve this philosophy.

## Boundary

This document guides design decisions; it does not resolve the open syntax for data/address selection, body entry validity, or all feature-specific lifetime rules. The working [structured-language draft](superpowers/specs/2026-12-02-i960-structured-language-design.md), [lang0 contracts](superpowers/specs/2026-12-03-lang0-contracts.md), [condition-code design](superpowers/specs/2026-12-03-lang0-ccr-state-reference-design.md), and [named-body draft](superpowers/specs/2026-12-09-lang0-named-body-entrances-design.md) provide the relevant examples and open questions. This philosophy should be used to evaluate those choices, not as evidence that every draft is approved.
