# Lang0 conversation handoff
Status: Context handoff, not an implementation plan or an approved language specification. This is a
consolidated account of the discussion through the address/data-selector question on 2026-12-03, not
a verbatim transcript. Distinguish settled decisions from illustrative spellings and assistant
suggestions below.

## What the user wants
The user is brainstorming **lang0**, a low-level, CLIPS/Lisp-shaped language over i960 assembly.
They initially wanted to discuss the *structure* of the language, rather than commit to instruction
sequences or register allocation: parentheses express association, and nested forms can supply
values to their enclosing operations. They also want an interactive environment **on the i960 SB/KB
device** in which they can write lang0 programs, compile them to direct i960 assembly or try a
threaded/interpreted representation, and write handwritten assembly directly to test things.
Assembly should be expressible through language builtins or something similar as well; these are
complementary ways to experiment, not a requirement to force handwritten assembly through the CLIPS
reader. The device has no currently usable MMU; the underlying core may have one, but it is hard to
test. Emulating a Burroughs large system or requiring runtime descriptors is not the current goal.

The discussion has remained about contracts and exploratory syntax. No lang0 compiler, on-device
REPL/assembler/loader, or interpreted runtime was implemented as part of this conversation. Do not
infer that the illustration files are accepted syntax or that the on-device architecture is settled.

## Sources and state
Repository root: `/home/jscoggins/dev/maya`; the conversation's working directory was
`/home/jscoggins/dev/maya/tmp`.

- `docs/superpowers/specs/2026-12-02-i960-structured-language-design.md`: longer working design
  draft, with background, source examples, and open issues.
- `docs/superpowers/specs/2026-12-03-lang0-contracts.md`: shorter contract-oriented discussion
  reference. Its “Next decision” still asks which forms are void; the user has explicitly deferred
  that question, so the *actual current discussion* is address/data selectors.
- `electron/ParsingExtensions.cc`: CLIPS scanner exposed through `next-token`, yielding token
  kind/value pairs. Source forms use the existing token kinds; heads such as `load` are symbols, not
  new lexer tokens.
- `cortex/tokenizer.clp`: **must be the first lang0 parsing pass**. It produces ordered parent/child
  expression objects from parentheses; subsequent modules classify and interpret forms by their
  heads and positions.
- `cortex/l0.clp`: existing experimental operation-package/register sketch. Its arity-based package
  recognition is not sufficient to distinguish bindings, body-bearing forms, and stores.
- `cortex/ideas.l0`: exploratory, untracked earlier sketch. It describes `$?foo` as macro expansion,
  `$?*foo*` as direct register access, and `?*foo*` as an address. Those comments **conflict with
  the user's current variable conventions** and must not silently override them. Its value-first
  store ordering agrees with the current decision.
- `clips/prcdrfun.c`: CLIPS `if` behavior was examined to verify that a false condition with no
  `else` yields `FALSE`.

At the time of handoff, the repository already had unrelated untracked files/build directories and
an untracked `docs/` tree. Do not delete or commit unrelated work. The two design drafts above are
working documents, not a finalized spec.

## Settled language direction
### Structure, scopes, and variables
- Source uses compact headed forms, not verbose internal records. Nested expressions carry value
  dependencies; final machine instruction scheduling and physical registers are later concerns.
- A routine's parameter list follows its name in the *illustrations*; the routine-defining head
  `routine` is a placeholder. Routines and other body-bearing forms, including a lang0 `progn`-like
  form, introduce lexical binding scopes. Parentheses around an ordinary operation alone do not
  create a binding scope. A mandatory `let` around each reused value was not chosen.
- The same `?x` token has roles determined by context: the target of `(bind ?x ...)`
  introduces/updates a binding, while an operand occurrence reads the binding's current value.
  `bind` updates the nearest visible variable; if none exists, it introduces the name in the nearest
  body-bearing scope. It does **not** automatically shadow an outer name. `bind` returns the
  assigned value.
- `if` has a scope spanning condition and both branches. If the condition first binds `?x`, either
  branch can see it but code after the `if` cannot. If a branch instead binds a name already in an
  outer scope, the update remains observable afterward. Normal body-local bindings do not escape
  their body; the body's resulting value can escape.
- `?x` and `$?x` refer to the **same variable in the same context**; `$?x` uses it as a
  multifield/list, potentially containing zero or more fields. `?*x*` is a nonlocal reference, not
  automatically a memory address or an i960 physical global register. The same caution applies to
  `$?*x*`. A bare `?` matches one unspecified field and a bare `$?` matches zero or more unspecified
  fields in the user's CLIPS convention; general pattern matching is not yet part of lang0. A bare
  symbol is a symbol value, distinct from a string and not an implicit label reference.
- A variable is a scoped name whose **current value can change**. The user objected to calling it a
  “stable descriptor.” The compiler can maintain changing internal descriptions of values,
  addresses, or register lanes, but those descriptions need not exist at runtime. Binding lifetime
  and physical register live range are different concepts.

### Operands, wide values, and memory
- The low-level direction is to make address, data, and lane use explicit at the source level,
  rather than silently infer how an operand is used. **Exact selector names and the extent of
  explicitness are still unresolved** (see active question below). In particular, using the address
  *held as a variable's current value* is different from asking for an address of storage that
  happens to hold that variable; a variable may not have an addressable slot at all.
- `lane` selects a zero-based word value from a fixed-width wide group. It is not a writable alias
  or an updatable projection and need not force a physical register copy. i960 long/triple/quad
  loads use groups of consecutive 32-bit registers with target-specific placement constraints; one
  quad load plus two lane projections is not three memory reads. General multifields and
  register-lane groups are not yet completely reconciled. A future construct may assemble a wide
  value directly from individual words, without loading it from memory.
- Store operands are in i960 assembly order: `(store value address)`. A single-word or wide store
  evaluates both operands, performs the memory effect, and returns its **input value**, not a
  readback or a guarantee about subsequent loads. A routine whose final form is a store returns that
  value. Loads produce values; separate operations exist for wide loads/stores.
- Observable effects of body forms and of child expressions occur **left-to-right**, recursively,
  before the enclosing operation's own effect. For a store, evaluate the value operand's effects,
  then the address operand's effects, then the store itself. An interpreter and native compiler must
  agree on this order, but pure computations can be rescheduled without changing observable effects.
  Treatment of aliased memory and other observable operations during lowering remains open.

### Results, void, and `if`
- A `void` form has no result, may stand alone for its effect, and cannot be used directly as a
  `bind` right-hand side, arithmetic operand, or `if` condition. A routine ending in a void form, or
  with an empty body, has no return value. `FALSE` is an ordinary symbol, **not** a general fallback
  for missing results.
- `if` is an exception at its own boundary: with a false condition and no `else`, it returns
  `FALSE`, preserving CLIPS behavior. If a selected branch ends with a value, the `if` returns that
  value. If a selected branch ends with a void/effect-only form, the effects still happen, and the
  **`if` returns `FALSE`**. Thus `(bind ?x (if ...))` can safely receive a result even on a selected
  void branch, while `(bind ?x (effect-only ...))` remains invalid.
- The user first considered a broad `FALSE`-instead-of-void scheme but rejected it and explicitly
  explored void instead; then they accepted the narrower `if`-specific conversion. They have **not
  decided which additional forms, if any, are void**. They said “that may remain an open form for
  now” and “I'm not sure yet.” Do not push a classification as if it were already approved.

## Illustrations, not final grammar
The existing draft illustrates a load, two zero-based projections, and a wide store:

```lisp
(routine first-two (?address)
  (bind $?words (ldq (address-value ?address)))
  (addo (lane 0 ?words) (lane 1 ?words)))

(routine copy-quad (?source ?destination)
  (stq (ldq (address-value ?source))
       (address-value ?destination)))
```

Here `(address-value ?address)` is *illustrative*: it means to use the address held by the current
value of `?address`, **not** find the address of the variable's storage and **not** resolve a bare
symbol as a label. The `ldq` result supplies the `stq` value before the destination address is
evaluated; the store and the enclosing routine yield the loaded group. `routine`, `address-value`,
`ldq`, `stq`, and selector names in examples are not an approved final vocabulary.

## Current conversation position: address/data selectors
After deciding to leave further void-form classification open, the user said, “let's start that
part,” referring to **address/data selectors**. The last assistant reply proposed treating
`(address-value ?p)` as a provisional way of using `?p`'s current value as an address; it does not
perform a load or require storage for `?p`. It floated `(data-value ?x)` as a provisional matching
way of using current data, and contrasted `lane` as a word-value projection. It explicitly **did not
assume** that `(address-of ?x)` exists for an ordinary binding.

The assistant's last unanswered question to the user was: **Should arithmetic require
`(data-value ?x)`, or should `?x` naturally supply its current value while only address use requires
`(address-value ?x)`?** The user has not chosen either approach. There is a tension with the earlier
direction that source explicitly selects address/data/lane: explore and clarify it rather than
silently treating either option as settled. One possible alternative is explicit selection only
where ambiguous, but this too has not been approved.

## Other open design matters
- Exact address/data selector syntax and semantics; whether an address-of-storage operation exists
  at all; label/address resolution; how literals and nonlocal data are selected.
- Which forms produce void and which have results; exact heads for routines, body-bearing forms,
  builtin instructions, and control flow; detailed rules for value-required positions.
- Wide-group constructors and word replacement; register group allocation; relationship to
  multifields.
- Which operations are observable, alias/dependency representation in lowering, and pass
  responsibilities after `tokenizer.clp`.
- Declarations, linkage, and distinction between nonlocal names, constants, data, and routines;
  reconcile or retire conflicting conventions in `cortex/ideas.l0`.
- Structured assembly builtins, a direct handwritten assembly path, possible inline assembly and its
  side effects/register clobbers, interactive on-device assembler/loader, and whether CLIPS itself
  runs on-device or another implementation reproduces `tokenizer.clp` semantics. Compiled and
  interpreted modes should share the settled language behavior.

## Guidance for the receiving agent
Resume the **discussion**, not implementation, by asking the pending address/data question or by
using concrete load, arithmetic, and store examples to probe it. State clearly which syntax is
provisional and which semantics are settled. Preserve the user's CLIPS variable conventions; avoid
resurrecting generic `FALSE` substitution, implicit label resolution, or automatic
address-of-variable semantics. Consult the two existing drafts when recording future decisions, and
update their open-question wording if and when the user chooses a selector rule. Do not commit
changes without being asked.
