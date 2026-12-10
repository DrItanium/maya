# lang0 instruction and builtin operator reference — working draft
Status: Incomplete source-language reference for discussion, not a complete builtin inventory, approved grammar, or implementation specification.

## Purpose and sources
This document records how selected i960 instructions and lang0-specific operators appear **in lang0**. The hand-maintained [i960 instruction list](../../../i960/InstructionList.md) supplies machine format, assembly operands, and pseudo-instruction background; it does not by itself define a lang0 form or make every listed instruction available as a builtin. The [lang0 contracts](2026-12-03-lang0-contracts.md), [EFA draft](2026-12-05-lang0-mem-format-effective-address-arguments.md), [CCR-state design](2026-12-03-lang0-ccr-state-reference-design.md), and [named-body draft](2026-12-09-lang0-named-body-entrances-design.md) supply source-level decisions. Where those drafts leave a form open, this reference does too.

An **established direction** below is a source-level contract already chosen in those drafts; it is not a claim that the entire language grammar has been approved. A **working illustration** shows the current discussion's notation without fixing all operand positions or instruction-specific rules. **Catalog candidate** means an i960 instruction is known, but a corresponding lang0 form is not yet specified. Destination registers written in the assembly instruction list are generally chosen by the compiler for value-producing lang0 expressions; that convention must be settled per instruction rather than inferred for the whole catalog.

## Machine-backed forms
### `ldconst` — established EFA-facing source form; assembly pseudo-instruction
- **Source:** `(ldconst <constant-expression>)`. One compile-time-constant input; no source destination operand.
- **Result:** A usable register-valued result, including when the input was a literal, a classified compile-time expression, or a binding whose value is provably constant. This is the explicit way to materialize a constant for EFA `abase` or `index`; merely binding a constant does not do so.
- **Machine relationship:** The assembler pseudo-instruction takes `src, dest` and may lower through REG or MEM instructions. Lang0 chooses a destination register and lowering sequence without requiring the programmer to write one. Its complete constant domain, symbolic operands, and precise lowering remain open; its source arity and result kind do not.
- **Examples:** `(ldconst 4096)` and `(ldconst (+ 8 4))` produce register-valued results. Given `(bind ?n 4096)`, `(ldconst ?n)` explicitly materializes that known constant.

### `addo` / `addi` — REG instructions; working source illustrations
- **Machine:** The i960 list gives `src1, src2, dst` and marks neither instruction as a condition-code writer.
- **Source direction:** The working notation treats two input expressions as supplying one ordinary word result, with the physical destination chosen by the compiler; for example `(addi ?index 1)` inside an EFA register field. Written operand effects retain the lang0 left-to-right rule.
- **Still open:** A complete source operand/literal contract and final instruction-specific result and fault details. The examples do not convert an arbitrary constant into an EFA register operand without `ldconst`.

### `cmpo` / `cmpi` — REG instructions; established CCR-result direction
- **Machine:** The i960 list gives two source operands, no destination word, and an AC.cc write.
- **Source direction:** `(cmpo ?left ?right)` and `(cmpi ?left ?right)` illustrate a result with CCR provenance but **no ordinary word value**. A meaningful CCR consumer must use the result on at least one reachable path; a discarded or bound-but-never-consumed CCR-only comparison is invalid. `(cc ?comparison)` selects its proven, live reference, not a copied register value.
- **Still open:** Complete operand constraints and exact machine condition-code semantics belong to instruction-specific work and the CCR-state design.

### `addc` — REG instruction; established result projections, provisional source shape
- **Machine:** The i960 list marks `addc` as both reading and writing AC.cc, with two sources and a destination.
- **Source direction:** The working form `(addc ?left ?right (cc ?prior))` explicitly supplies a live CCR dependency. One execution yields an ordinary destination word and successor CCR provenance; `(lane 0 ?step)` equals `?step`, `(cc ?step)` selects the live dependency, and `(lane 1 ?step)` separately materializes the AC.cc pattern as described in the CCR-state design. These are not multiple `addc` executions.
- **Still open:** Final source arity and the exact target-specific materialization details.

### `ld` / `ldq` and `st` / `stq` — MEM instructions; established common operand contracts
- **Machine:** The i960 list records word and quad load/store instructions as MEM format, with an address operand and a register destination or source. These four mnemonics are representative, not an exhaustive load/store list.
- **Source direction:** Any lang0 form directly representing one of these MEM operations takes an EFA argument, inline or from a local EFA binding. A load supplies an ordinary word or, for `ldq`, a group of four selectable word lanes. A store takes its value **before** its address argument, evaluates both operands in that order before the memory effect, and yields the supplied value (not a readback). The working shapes `(ldq <EFA>)` and `(stq <value-expression> <EFA>)` illustrate this direction without fixing all instruction-head and result spellings.
- **Still open:** Complete load/store instruction inventory, final individual source shapes, width-specific constraints, and lowering details. Older `(address-value ...)` examples predate the EFA rule.

### `lda`, `bx`, `balx`, `callx` — MEM catalog candidates
- The i960 format notes list address-producing `lda` and extended control-transfer instructions among MEM operations. They do **not** make their lang0 source forms, result behavior, or legal control-flow targets settled here. In particular, a source-level named-body reference is not automatically a machine address, and a higher-level branch that lowers to a MEM opcode is not necessarily a direct MEM-format lang0 form.
- If a direct MEM-format lang0 instruction form is later specified, its address operand follows the EFA draft. Whether control-transfer forms accept an EFA at all, and any instruction-specific restrictions, remain separate decisions.

### Conditional branches and test-if instructions — CTRL / COBR catalog candidates
- The i960 list includes `be`/`bg` and other conditional branches in CTRL format, and `teste` and other test-if instructions in COBR format. The CCR-state design illustrates a branch consuming `(cc ...)` with a deferred `(body ...)`. A branch-if may instead take a directly named current or active enclosing body, or a local body-reference variable proven to name the same one eligible body on every reachable taken path, as its one taken destination. A true test transfers as `b` would rather than rejoining the chain; a false test does not read the variable-held destination. The outermost branch-if owns the shared continuation of a nested not-taken chain for normally completing inline taken bodies and the unmatched path; the chain produces no ordinary value at that join, while a not-taken branch-if may still forward CCR provenance to another test. Exact lang0 heads, operand positions, and genuinely runtime-selected branch targets remain open; a local reference does not re-encode a branch or automatically become a MEM EFA operand.
- **Test-if result direction:** A test-if consumes an explicit live CCR reference and materializes its particular condition as an ordinary register-valued word, **1** when met and **0** otherwise. It does not extract AC.cc bits or change AC.cc. Its result also carries the tested CCR provenance separately, so `(cc ?tested)` after binding a test-if result may select the original state while that state is live; a later clobber invalidates that reference, not the already materialized 1/0 word. This does not decide higher-layer `if` truth testing or finalize every test-if operand spelling and instruction-specific condition.

## Language builtins and selectors
### `bind` — established builtin
- **Source:** `(bind ?name <expression>)`. The target is a binding occurrence; a variable used inside the expression supplies its current value.
- **Effect and result:** Evaluate the expression, then update the nearest visible binding of `?name`, or introduce it in the nearest body-bearing scope. `bind` yields the assigned value, so it may be nested where that kind of value is allowed. A `void` expression cannot be the right-hand side. Binding a CCR-only result carries its provenance for a later `(cc ...)` but not an ordinary word; binding an EFA captures its register-field results once and retains the EFA item, not the final numeric address.
- **Boundary:** A locally bound EFA may be reused as a MEM operand within its routine, but not passed as a function argument, returned, or stored in a nonlocal/global binding under the current EFA draft. A name's lexical scope is not a physical register allocation or a promise of addressable storage.

### `effective-address` — established EFA-facing operator
- **Source and result:** `(effective-address <legal-fields>...)` yields a conceptual effective-address item for a MEM-format instruction; it does not read memory or itself yield the numeric address. `offset` and `displacement` are statically encoded; ordinary `abase` and `index` results are captured when the EFA is evaluated, in written field order. A bound `(abase ip)` remains relative to each consuming instruction.
- **Authority:** The EFA draft defines the nine legal field sets, accepted scales, ranges, one-encoding-per-instruction-site rule, and zero-field warnings. This entry does not create an `(efa ...)` alias or another address-value selector.

### `cc` / `lane` — established projections with working spellings
- `(cc <result>)` selects proven, live CCR provenance, not an AC.cc read or an ordinary result. A missing or stale reference is an error. A CCR reference itself cannot be returned as an ordinary routine value.
- `(lane <zero-based-word-index> <wide-result>)` selects a word value from a wide group without replaying its producer. The CCR-state design also gives `addc` its special lane-0 and lane-1 result projections; lane 1 requests a fresh AC.cc-pattern materialization requiring the relevant state to remain live. This does not make a general word lane into a writable alias.

### `if`, body-bearing forms, and named-body transfers — working language forms
- `if` owns a scope spanning its condition and both branches. A false condition with no `else` yields the symbol `FALSE`; a selected `void` branch also causes `if` to yield `FALSE` after the branch's effects. The complete source spelling and all body-bearing heads are not fixed here.
- The named-body draft explores `(body ...)`, an optional `[name]` at a body's entrance, and `(b [name])` or `(b ?destination)` as **source-level** transfers. An explicit `b` terminates control flow at its source location; it produces neither an ordinary value nor a normally completing `void` result, so later forms are not reached on that transfer path even if another path can reach them. A branch-if may use a directly named active-body destination or a local variable proven to name one fixed legal active body at that branch site instead of an inline deferred body. The same pre-execution single-target rule applies to `(b ?destination)`; a branch-if's taken edge to such a destination terminates that path as `b` does, while its false edge continues. These are not automatically identical to i960 instruction operands or raw machine addresses. Runtime-selected target representation, other entry validity, invocation, and final instruction lowering remain in that draft.

## Expansion boundary
Add an entry only after distinguishing the machine instruction's operands and effects from the proposed lang0 source operands, result kind, CCR behavior, and control-flow effects. The remaining i960 instruction list is a catalog to work through, not implicit permission to invent lang0 syntax. Pseudo-instructions and lang0-only builtins belong here alongside machine-backed forms; this draft deliberately starts with examples already discussed rather than claiming complete coverage.
