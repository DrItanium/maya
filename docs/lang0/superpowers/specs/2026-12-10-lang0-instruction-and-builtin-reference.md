# lang0 instruction and builtin operator reference — working draft
Status: Incomplete source-language reference for discussion, not a complete builtin inventory,
approved grammar, or implementation specification.

## Purpose and sources
This document records how selected i960 instructions and lang0-specific operators appear **in
lang0**. The hand-maintained [i960 instruction list](../../../i960/InstructionList.md) supplies
machine format, assembly operands, and pseudo-instruction background; it does not by itself define a
lang0 form or make every listed instruction available as a builtin. The
[machine-instruction status inventory](2026-12-20-lang0-machine-instruction-status-inventory.md)
groups that list by machine attributes and distinguishes catalog-only instructions from those
already discussed in source-level contracts or mentioned as lowering. The
[lang0 contracts](2026-12-03-lang0-contracts.md),
[EFA draft](2026-12-05-lang0-mem-format-effective-address-arguments.md),
[CCR-state design](2026-12-03-lang0-ccr-state-reference-design.md), and
[named-body draft](2026-12-09-lang0-named-body-entrances-design.md) supply source-level decisions.
Where those drafts leave a form open, this reference does too.

An **established direction** below is a source-level contract already chosen in those drafts; it is
not a claim that the entire language grammar has been approved. A **working illustration** shows the
current discussion's notation without fixing all operand positions or instruction-specific rules.
**Catalog candidate** means an i960 instruction is known, but a corresponding lang0 form is not yet
specified. Destination registers written in the assembly instruction list are generally chosen by
the compiler for value-producing lang0 expressions; that convention must be settled per instruction
rather than inferred for the whole catalog.

## Machine-backed forms
### `ldconst` — established EFA-facing source form; assembly pseudo-instruction
- **Source:** `(ldconst <constant-expression>)`. One compile-time-constant input; no source
  destination operand.
- **Result:** A usable register-valued result, including when the input was a literal, a classified
  compile-time expression, or a binding whose value is provably constant. This is the explicit way
  to materialize a constant for EFA `abase` or `index`; merely binding a constant does not do so.
  A compile-time-known typed binary32 or binary64 value is also accepted. It keeps its source
  type and exact bits, including the sign and payload of a signaling NaN obtained by an explicit
  same-width ordinal-to-floating `bit-view`. Materialization does not quiet that NaN, perform
  floating arithmetic or numeric conversion, or set a floating exception flag. The floating
  result is not thereby a legal numeric EFA `abase` or `index` operand.
  An explicit address-of-global result already supplies EFA `abase` as a register-valued address
  without `ldconst`; it is not a constant-valued operand needing this pseudo-instruction.
  An explicitly imported constant is eligible in ordinary code when its value is resolved before
  execution; an unresolved import is not a valid operand and gets no runtime fallback. Global
  initializers remain unable to depend on imported constants.
- **Machine relationship:** The assembler pseudo-instruction takes `src, dest` and may lower through
  REG or MEM instructions. Lang0 chooses a destination register and lowering sequence without
  requiring the programmer to write one. Floating constants require bit-preserving placement,
  not an arithmetic operation or an FP immediate that changes their encoding. A reached `ldconst`
  still executes under the established explicit-instruction rule; a constant operand does not
  erase that runtime operation. Its remaining constant domain, symbolic operands, and precise
  lowering remain open; no extended-real bit-pattern construction is established.
- **Examples:** `(ldconst 4096)` and `(ldconst (+ 8 4))` produce register-valued results. Given
  `(bind ?n 4096)`, `(ldconst ?n)` explicitly materializes that known constant.
  As a working illustration with a placeholder type designator,
  `(classr (ldconst (bit-view <binary32-type> 2139095041)))` yields ordinal 5 on
  normal completion without a floating exception: ordinal `2139095041` is
  `0x7f800001`, a positive binary32 signaling NaN after the view. `ldconst`
  retains those exact bits, and a later arithmetic consumer follows its own
  signaling-NaN rule. The source spelling of `<binary32-type>` remains open.

### `addo` / `addi` — REG instructions; working source illustrations
- **Machine:** The i960 list gives `src1, src2, dst` and marks neither instruction as a
  condition-code writer.
- **Source direction:** The working notation treats two input expressions as supplying one ordinary
  word result, with the physical destination chosen by the compiler; for example `(addi ?index 1)`
  inside an EFA register field. A bare `?index` in an arithmetic operand position supplies its
  current data value without another selector, subject to that instruction's operand constraints.
  Ordinary integer or ordinal arithmetic does not accept the distinct address source type merely
  because it has a one-register, 32-bit footprint.
  Written operand effects retain the lang0 left-to-right rule. Like other explicit register-only
  arithmetic instructions, a reached `addi` or `addo` is emitted even when its result is discarded
  and it otherwise has no observable effect. Warn at the static source site for that unused result
  unless the instruction is directly wrapped in `discard`; the warning rule does not permit
  removing the instruction or its operand computations. If its result is bound to a local, warn
  at the `bind` site when that assigned value is never read before overwrite or scope exit on any
  reachable path, even if a later assignment to the same local is read. A separately consumed
  `bind` result still uses the arithmetic output.
- **Still open:** A complete source operand/literal contract and final instruction-specific result
  and fault details. The examples do not convert an arbitrary constant into an EFA register operand
  without `ldconst`.

### `cmpo` / `cmpi` — REG instructions; established CCR-result direction
- **Machine:** The i960 list gives two source operands, no destination word, and an AC.cc write.
- **Source direction:** `(cmpo ?left ?right)` and `(cmpi ?left ?right)` illustrate a result with CCR
  provenance but **no ordinary word value**. A meaningful CCR consumer must use the result on at
  least one reachable path; a discarded or bound-but-never-consumed CCR-only comparison is invalid.
  `(cc ?comparison)` accepts the bound CCR value while it is live, not a copied register value.
  Explicit AC.cc-pattern materialization does not satisfy the comparison's meaningful-use rule,
  even if its resulting ordinal is read: a conditional or carry-dependent use is still needed.
- **Still open:** Complete operand constraints and exact machine condition-code semantics belong to
  instruction-specific work and the CCR-state design.

### `classr` / `classrl` — REG instructions; direct classification results
- **Source:** `(classr <binary32-or-extended-real-expression>)` and
  `(classrl <binary64-or-extended-real-expression>)` each accept exactly one
  floating-point operand, evaluated once. Neither form implicitly converts its format.
- **Result:** On normal completion, each form directly yields an ordinary 32-bit ordinal
  whose low four bits contain `sXYZ`, with bits 31–4 zero. Bit 3 is the operand sign,
  and bits 2–0 encode zero `000`, denormal `001`, normal `010`, infinity `011`,
  quiet NaN `100`, signaling NaN `101`, or reserved operand `110`. The i960MC
  table does not assign code `111`. The result is not a Boolean or a live AC.cc/CCR
  or arithmetic-status dependency; it can be bound, returned, or used after later
  AC changes.
- **Machine relationship:** Each i960 instruction writes AC arithmetic status in bits
  6–3, not AC.cc. Binary32 `classr` and binary64 `classrl` use their corresponding
  GPR interpretations. Either instruction can instead classify an extended-real value
  in an FP register; when its source value is in a three-register group, bit-preserving
  `movre` can transfer it to an FP register without numeric conversion. The compiler
  arranges this placement, not the programmer. Zero-mask `modac 0, 0, <temp>` copies
  the full AC without changing it; `extract` moves bits 6–3 into the result's low
  four bits before any intervening arithmetic-status writer. There is no separate
  lang0 status-read form. Neither classification instruction raises a floating-point
  exception; general standard faults are a separate machine concern.
- **Examples:** `(classr (float-format binary32 -0.0))` yields ordinal 8 (`1000`);
  `(classrl NEGATIVE-INFINITY)` and
  `(classr (float-format extended-real NEGATIVE-INFINITY))` each yield ordinal 11
  (`1011`) on normal completion. `classrl` also accepts an extended-real operand.
- **Still open:** Exact physical register selection and general standard-fault details.
  The compiler must respect machine operand constraints without adding a source
  destination register.

### `addc` / `subc` — REG instructions; established result kinds, provisional source shapes
- **Machine:** The i960 list marks both as reading and writing AC.cc, with two sources and a
  destination.
- **Source direction:** The working form `(addc ?left ?right (cc ?prior))` explicitly supplies a
  live CCR dependency; analogous `subc` spelling remains illustrative. One execution yields an
  ordinary destination word and a distinct CCR-valued successor component. `(lane 0 ?step)` and
  bare `?step` select the destination word; `(lane 1 ?step)` selects the unmaterialized CCR value.
  `(cc (lane 1 ?step))` uses it as a dependency, while `(cc ?step)` is invalid. No projection
  reruns the producer or reads AC.cc into a word. The register-only arithmetic preservation rule
  retains a reached instruction even if its outputs are unused; consuming either component
  prevents the unused-outputs warning. This does not replace its required live input CCR reference.
- **Still open:** Final `addc`/`subc` source arity. The separate `read-cc` form below already
  specifies explicit AC.cc-pattern materialization.

### `ld` / `ldq` and `st` / `stq` — MEM instructions; established common operand contracts
- **Machine:** The i960 list records word and quad load/store instructions as MEM format, with an
  address operand and a register destination or source. These four mnemonics are representative, not
  an exhaustive load/store list.
- **Source direction:** Any lang0 form directly representing one of these MEM operations takes an
  EFA argument, inline or from a local EFA binding. A load supplies an ordinary word or, for `ldq`,
  a group of four selectable word lanes. Each reached load and store performs its memory access
  even if its result is unused: the address may refer to memory-mapped I/O. A load waits for its
  value from the bus interface. Warn at the load site if its result is ignored without a direct
  `discard`. If a local `bind` assigns that result, warn at the `bind` site instead when the
  assigned value is never read on any reachable path before overwrite or scope exit, even if
  `bind`'s result is separately consumed.
  Reading a word or any lane of a wide load counts as using the load result. Neither warning removes
  the load or its address effects. A store takes its value **before** its address argument, evaluates
  both operands in that order before the memory effect, and yields the supplied value (not a
  readback). The working shapes `(ldq <EFA>)` and `(stq <value-expression> <EFA>)` illustrate this
  direction without fixing all instruction-head and result spellings. The value operand of a wide
  store may be a constructed wide value of the required width, just as it may be a wide load result;
  the store does not require one particular origin for that value. An ignored standalone store
  result does not warn. If the store's returned value is assigned to a local that is never read
  before overwrite or scope exit on any reachable path, warn at `bind` for that unused assignment,
  even if `bind`'s yielded value is consumed. A store that is itself the final form of a routine
  returns its supplied value without a warning; no readback occurs. No generic load/store fault
  is assumed by this rule. A final `(discard (stq <value-expression> <EFA>))` would instead
  complete as `void`, without changing the store's own result or effect; the existing final empty
  eager `(progn)` remains another way to complete without a routine result.
- **Still open:** Complete load/store instruction inventory, final individual source shapes,
  width-specific constraints, and lowering details. A source-level machine store through an
  `address-of-global` result cannot update that global for now; use typed-cell operations.
  Older `(address-value ...)` examples predate the EFA rule.

### `routine` — function definition; header structure established
- **Header:** `routine` is the function-definition head. `[name]` immediately follows it,
  then a mandatory documentation string literal precedes the mandatory
  `(result <source-type-or-void> [<register-count>])` declaration and parameter list. `""`
  states that no additional documentation is needed; omission or a non-string is an error.
  The count is optional for any result type and, when supplied, must match the footprint
  inferred from that type. `VOID` and `void` are equivalent and imply zero return registers.
  Each parameter uses a bare source-type designator after its variable name, as in
  `(?value <source-type>)`, without an enclosing `(type ...)` form. A fixed
  parameter may append the transport modifier `ALIGNED` after that type. A final
  `($?rest <32-bit-source-type>)` accepts zero or more words of that declared type;
  nothing may follow it, and it cannot carry `ALIGNED`. The header has no arbitrary
  argument-register layout declaration; type-designator vocabulary remains open.
- **Contract:** All calls use the single register-prefix/wildcard-block convention
  below. A bodyless `extern-routine` uses the same header, including a required
  documentation string, and exposes the same result and argument transport contract;
  an empty `routine` is not an external declaration. Remaining external-declaration
  details are open. The external string may differ from the corresponding routine's
  string, including when one is `""`, without a declaration or signature error.
  A bodyless `extern-routine` supplies no implementation or effect guarantee. Its signature,
  name, and documentation string do not license replacing a call with an assumed result;
  optimization based on a later available implementation requires its actual behavior. A future
  extension could add explicit, verifiable behavioral guarantees for external declarations;
  none are established now.

### `call` — one lang0 invocation operation; i960 `call` / `callx` lowering
- **Source:** `(call [function] <arguments>...)` or `(call ?function <arguments>...)`. The target
  is evaluated and retained before any argument expression. An argument may rebind `?function`,
  but this call still invokes the retained function; later calls see the new binding. There is no
  separate lang0 `callx` operation or source-level selector for which i960 call instruction to
  use. A named non-function body reference is not a callable function value.
- **Parameters:** Each parameter is a fresh callee-local binding initialized from its
  corresponding evaluated argument. `bind` or `replace-lane` on that parameter does not update the
  caller's binding. This does not prevent an explicit store through a passed address or an update
  to a shared mutable global. Argument effects follow the established left-to-right source order;
  a call supplies exactly one argument expression per fixed parameter and, if there is
  a final typed wildcard parameter, zero or more additional expressions of its declared
  32-bit type. Without it, the fixed argument count is exact. Passing `$?name` as an
  ordinary multifield argument copies one two-word pointer/count descriptor; it does
  not expand its elements. A wide-value argument also remains one source argument.
  Explicit expansion remains deferred. Fixed machine arguments use at most
  `g0`–`g11`; they start at `g0` in source order without reordering. Unmarked
  parameters are packed; marked `ALIGNED` parameters may skip registers.
  One-word and subword values each take one register without packing; wide values take consecutive
  registers. Even bases for two-word values and bases divisible by four for three- and
  four-word values are preferred for packed arguments; unaligned ones are valid but
  receive a performance warning. After a word in `g0`, an unmarked triple takes
  `g1`–`g3`, then the next word takes `g4`. If marked `ALIGNED`, that triple starts
  at `g4` and the next word uses `g7`; the skipped `g1`–`g3` cannot receive later
  arguments but may be used internally when safe. A marked double starts at the next
  even base, and a marked triple or quad at the next base divisible by four. `ALIGNED`
  has no placement effect on one-register arguments. Direct and indirect calls use
  the declared packed-or-aligned placement without an arbitrary layout or adapter.
  Runtime argument-expression code remains in written order; register location does not
  change evaluation order.
  When the actual target and body are known, the compiler may inline the call or omit its
  machine call if it preserves the result type, argument and body evaluation order, reached
  explicit operations, and observable effects. A four-word ordinal constructed from four
  consecutive word parameters can reuse their `g0`–`g3` argument values as `g0`–`g3` result
  lanes when already in place; another context may require moves. This does not make
  a bodyless `extern-routine` transparent or change the calling convention.
  If a fixed argument would cross `g11`, including after its required alignment,
  the whole argument and all subsequent fixed arguments use the wildcard block;
  any remaining register slots stay unused for arguments.
  All variadic arguments use the block even when fixed arguments leave registers free.
  `g12` points to its 16-byte-aligned base, and `g13` counts its used 32-bit slot
  extent including internal padding, not trailing unused storage. Unmarked spilled
  fixed arguments use consecutive slots; `ALIGNED` doubles begin at even block
  offsets, and triples and quads at offsets divisible by four. Padding slots are
  not argument values and have unspecified contents. Variadic words immediately
  follow the padded fixed portion; the callee subtracts its statically known slot
  extent from `g13` to derive their count. When empty, `g13` is zero and `g12`
  is ignored. Narrow fixed arguments each use one full word slot, while wide fixed
  arguments occupy consecutive slots without splitting. Crossing a preferred memory
  boundary in packed mode can cost performance but is valid. A fixed spill gets a
  call-site diagnostic, not an error; a variadic tail alone does not.

  Argument transport follows the single register-prefix/wildcard-block convention
  determined by fixed widths, alignment modifiers, and any typed wildcard. An
  `extern-routine` must match the routine's fixed parameter types and alignment
  modifiers, including across translation units; a callable function value preserves them.
  An indirect call must have one known compatible transport contract across its possible
  callees before lowering; it does not choose a layout or install an adapter at runtime.
  Remaining compatibility-checking mechanics remain open.
  Source type grammar provides a signature-bearing type for a first-class function value: it
  records fixed parameter restrictions and alignment modifiers, any final typed wildcard
  element type, transport, declared source result type (or `void`), and fixed return
  footprint. Such types are structurally equivalent when these resolved signature
  components match, independently of parameter variable names or function identity.
  An eligible function value occupies one opaque 32-bit register independently of its
  function's return footprint; it is not a source-visible machine code address.
  Nested functions reading parent locals are not first-class values until a capture
  and lifetime contract exists. Function-type spelling, physical encoding, and further
  lifetime rules remain open.

  More generally, an indirect call requires one statically usable invocation contract across its
  possible retained callees before lowering: parameter count and restrictions, argument transport,
  source result type (or `void`), and fixed return-register footprint. Parameter restrictions may
  differ if, on every reachable invocation, each argument value is accepted by the
  actual retained callee; the proof may use correlations and need not accept
  unreachable callee–argument combinations. Overlap alone does not suffice. Each
  argument needs one representation usable at the site; the caller uses one
  transport contract, including fixed register placement and wildcard-block slots,
  and one usable result contract, without callee-specific conversion, adapter, or
  result interpretation. Failure to establish this contract is a source error at the
  call site. Each callable value preserves its declared signature; the common contract
  is site-specific. Every possible retained callee must declare the same source result
  type (or all `void`) and return footprint, even when the call result is ignored.
  Equal footprints do not suffice for different types; a later view or conversion
  cannot repair this mismatch. Cross-unit function declarations compare resolved canonical
  source-type identity and fixed-parameter alignment modifiers, not text or register
  footprint alone. Aliases are transparent to canonical identity; alias declaration
  and resolution mechanics, other compatibility rules, and proof mechanisms remain open.
  See the [indirect-call result design](2026-12-18-lang0-indirect-call-result-identity-design.md).

  An unannotated local may be rebound to callable functions with incompatible signatures; their
  difference alone is not an error at either binding, even if the local is never called. Each
  indirect call site checks the possible callable values retained when its target is evaluated,
  across paths reaching that point. Later argument effects cannot change the retained target's
  declared signature, but must be accounted for when proving argument acceptance. Different sites
  may establish different common invocation contracts for the same local. If one such contract
  cannot be established at a site, that call is the source error, not the earlier rebinding.
  Declared parameter restrictions still apply to their bindings; this rule does not excuse
  independently invalid assignments.

  Each parameter explicitly restricts the type it accepts beside its variable name, including
  the width of an accepted fixed-width wide value. In the initial design, one restriction admits
  exactly one source type; future differentiation by input or return types remains open, without
  introducing method overloading now. Call arguments and each later `bind` to the parameter must
  meet the same restriction. `replace-lane` preserves a declared wide width;
  incompatible rebinding is invalid.
  For a function with an available body, warn at the parameter declaration if its incoming value
  is never read on any reachable path before overwrite or exit. A later read of an overwritten
  value does not count; argument expressions still execute. External declarations without bodies
  are exempt.
  Ordinary locals may still change kinds or widths under their use-site checks. A floating-point
  value is not implicitly viewed as ordinal bits for bit-oriented use. The
  [typed-value view/conversion draft](2026-12-18-lang0-typed-value-views-and-conversions-design.md)
  establishes the `bit-view`, `convert`, and `write-through` heads. A `bit-view`
  preserves same-width bits; equal-width integer/ordinal and binary64/64-bit-ordinal
  pairs are permitted in both directions. A 64-bit ordinal viewed as binary64 may
  encode a signaling NaN without triggering floating-point arithmetic or an
  invalid-operation flag. `convert` computes a separate value, while
  `write-through` explicitly changes a mutable location through an immediately
  used view without retagging it. `bit-view` and `convert` put the target type
  before their value expression; `write-through` puts the viewed mutable target
  before the value and yields the value supplied for writing. Type-designator
  spellings and other supported type kinds remain open.
  Accepted type vocabulary and type-designator grammar, remaining proof mechanisms
  for indirect calls remain open. Method overloading is not established.
- **Returns:** Every function explicitly declares a source result type (or `void`/`VOID`), even
  when its body is available. The compiler infers the fixed return count of zero through four
  registers from that type; an omitted result declaration is invalid. `void` and `VOID` are
  equivalent and use zero registers; a value result uses one through four. Each admissible
  source result type fixes exactly one footprint in that range. Supplying the matching count is
  valid but optional; a different count is a source error at the function declaration. Each
  reachable normally completing path must match the declared type and inferred footprint; a
  value path yields the declared source type itself, not a different type with the same footprint.
  An explicit source view or conversion may yield the required type; otherwise a mismatched
  completion is a source error in the function body even if callers ignore it. Ordinary bare
  integral literals default to a 32-bit word type: nonnegative values, including accepted `-0`,
  are ordinal and negative nonzero values are integer. `-0` has value zero, with no separate
  integral negative-zero value. A directly final bare integral literal may instead take a
  compatible declared type and width if representable; a final `bind` or store does not pass this
  context to its operand.
  A declared 32-bit integer, 32-bit ordinal, or binary32 result uses `g0`;
  a 64-bit ordinal or binary64 uses `g0`–`g1`; a 96-bit ordinal or Intel 80-bit extended real
  uses `g0`–`g2`; and a 128-bit ordinal uses `g0`–`g3`. Their source types stay distinct
  despite shared footprints.
  If the final extended-real result resides in an FP register, `movre`
  transfers its bits to `g0`–`g2`. The upper 16 bits of `g2` are
  guaranteed zero; remaining bit-placement and lowering details remain open.
  The address source type from explicit address-of-global has a fixed one-register, 32-bit result
  footprint. A function declaring that type and footprint may return the address in `g0`,
  without turning it into an ordinal.
  Final results validate rather than infer the contract. Return values use a fixed prefix: `g0`
  for one register, `g0`–`g1` for two, `g0`–`g2` for three, and `g0`–`g3` for four; `void`
  defines none. Callers use the declaration even for forward, recursive, and external calls.
  Saving data in the caller's stack frame is not a return-register alternative. Equal register
  counts alone do not make source types compatible; callers cannot implicitly reinterpret
  returned bits. Remaining type-designator and external-declaration details, other individual
  type-to-footprint assignments, alias-resolution mechanics, other literal typing,
  cross-unit linkage mechanics and other register preservation remain open. See the
  [explicit function result design](2026-12-18-lang0-explicit-function-results-design.md),
  [fixed result-footprint design](2026-12-18-lang0-fixed-result-footprint-design.md),
  [exact body-result design](2026-12-18-lang0-exact-body-result-types-design.md), and the
  [integral literal result design](2026-12-18-lang0-integral-literal-result-typing-design.md).
- **Machine relationship:** i960 `call` encodes an IP-relative displacement and may be used for a
  known, locally encodable function. A static name outside the translation unit uses `callx`, as
  does a dynamic variable-held target. A variable-held function may use direct `call` only when its
  retained value identifies one locally encodable function on every reachable invocation path;
  argument effects cannot redirect this call. `callx` may use a static MEM target or a target loaded
  into a register and used as `abase`. The compiler/interpreter calculates its effective address
  internally; source does not have to supply a MEM EFA item or a raw machine address. Cross-unit
  connection, implicit activation-link lowering, other register preservation, and exact
  representation remain open. A direct nested call accessing parent-local bindings receives an
  implicit link to the relevant live parent invocation, with no added source operand or declared
  parameter. The link does not create a first-class closure; nested functions reading parent locals
  are not first-class values for now.
  Assembly callers and assembly routine implementations use the same argument transport
  and declared `g0`–`g3` return prefix, without a special register mapping or call adapter.

### `lda`, `bx`, `balx` — MEM catalog candidates
- The i960 format notes list address-producing `lda` and extended branch instructions among MEM
  operations. They do **not** make direct MEM-instruction lang0 source forms, result behavior, or
  legal control-flow targets settled here. A higher-level branch that lowers to a MEM opcode is not
  necessarily a direct MEM-format lang0 form.
- If a direct MEM-format lang0 instruction form is later specified, its address operand follows the
  EFA draft. Whether branch forms accept an EFA at all, and any instruction-specific restrictions,
  remain separate decisions.

### Conditional branches and test-if — established `be`/`bne`, other heads open
- The i960 list includes `be`/`bne`/`bg` and other conditional branches in CTRL format,
  and `teste` and other test-if instructions in COBR format. `be` and `bne` are the
  established source heads for equal- and not-equal-condition branch-ifs. Each consumes
  `(cc ...)` **before** an inline deferred `(body ...)` taken arm; `body` is established
  as that arm's head, not as a general deferred-body form.
  A selected arm must explicitly exit on every reachable path; it never automatically joins the
  next sibling after its last form. A branch-if may instead take a directly named current or active
  enclosing body, or a local body-reference variable proven to name the same one eligible active
  body on every reachable taken path, as its one taken destination. A true test with such a
  destination transfers as `b` would; a false test does not read the variable-held destination.
  The not-taken path skips its target and continues with the next sibling form; another branch-if
  there may explicitly name the same bound CCR value while live.
  No branch-if yields a CCR or ordinary value, so `(cc (be ...))` and other expression-operand
  nesting of a branch-if are invalid. A selected inline arm can explicitly branch forward to a
  valid later eager named `progn` used only for effects through directly named `b`; the target's
  result must not feed an enclosing expression or routine return. A directly named `b` from an
  ordinary effect-only eager `progn` can likewise enter a later eager sibling used only for effects
  under the separate rule above. Intervening effects may be skipped, and the branch-if's false path
  may transfer elsewhere without reaching the selected arm's target. Neither case creates an
  automatic join or permits the branch-if itself to take a forward named destination.
  Other conditional-branch heads remain open; genuinely runtime-selected non-function body
  branch targets remain deferred. The CCR-before-target order is established. A local reference
  does not re-encode a branch or automatically become a MEM EFA operand.
- **Test-if result direction:** A test-if consumes an explicit live CCR reference and materializes
  its particular condition as an ordinary register-valued word, **1** when met and **0** otherwise.
  It does not extract AC.cc bits or change AC.cc. Its result is an ordinary word, not a CCR value:
  `(cc ?tested)` after binding a test-if result is invalid. Another consumer may explicitly select
  the original CCR value while live; a later clobber invalidates that original reference, not the
  already materialized 1/0 word. To use the numeric result as a higher-layer `if` condition, source
  must explicitly convert it to Boolean: zero yields Boolean `FALSE`, and nonzero yields Boolean
  `TRUE`. These are distinct from numeric 0/1 and ordinary symbols. The conversion
  form is `(convert <target-type> <value-expression>)`; target-type spellings remain open.
  Boolean `FALSE` has the runtime encoding `0x00000000`, and `TRUE` has `0x00000001`;
  this does not make the numeric test-if result Boolean. Final test-if operand spellings
  and instruction-specific conditions remain open.
- **Fault-if boundary:** The i960 list also includes `faultno`, `faultg`, and other fault-if CTRL
  instructions that read but do not write AC.cc. Lang0 treats them as effect-only CCR consumers,
  without an ordinary word result. A triggered fault constructs a fault record including the CCR and
  leaves normally trackable in-function control flow. The record permits a handler to return to the
  fault point, restoring the CCR on return, but a return is not guaranteed; uncertain fault handling
  does not prohibit generating the instruction. An untriggered test continues after the form. Within
  a selected `(body ...)`, fault-if alone does not count as an explicit exit: source must provide an
  explicit transfer for the continuing path rather than assume a handler will not return. A
  deliberate non-resuming path would require an explicit source-flow contract not established here.
  A pre-fault CCR reference is live on a resumed path only when that path is proven
  to restore the reference's saved CCR state and no intervening CCR writer precedes
  its next use. A fault record or uncertain handler return alone does not establish
  liveness. Record layout and precise resumption behavior remain open. Its
  non-triggered continuation has no CCR-valued result.

## Language builtins and selectors
### `get-register` / `set-register` — direct access to allocator-excluded registers
- Both builtins accept only `g14`, `fp`, `rip`, `pfp`, or `sp` as the named register. The
  compiler's register allocator never assigns this exact set to ordinary values or
  temporaries, even in a routine that does not use either builtin. Explicit builtin access
  and hardware-required uses remain possible; they are not automatic allocations.
- `get-register` reads the selected register without changing it; `set-register` writes the
  selected register from its value expression. See
  [direct register manipulators](../../BuiltinOperators.md#direct-register-manipulators)
  for their existing source shapes and routine-local access boundaries.

### `bit-view`, `convert`, `write-through` — explicit typed-value operations
- **Source:** `(bit-view <target-type> <value-expression>)` and
  `(convert <target-type> <value-expression>)` put the target type first;
  `(write-through (bit-view <target-type> <mutable-location>) <value-expression>)`
  puts the immediately viewed writable target first.
- `bit-view` preserves the bits of a value while giving an equal-width target
  interpretation; it never silently converts a numeric value. A view of a mutable
  location can be used immediately by `write-through`, but reading a view never writes.
- `convert` computes a separate value under an individually supported source/target
  pair's contract. Finite binary32-to-binary64 conversion yields the exact numerical
  value, including subnormals, without newly setting floating-status flags. A quiet
  NaN retains its binary32 fraction bits at corresponding significance with 29
  zero low-order bits appended in binary64, preserving its sign. A signaling
  NaN is quieted, sets the floating invalid-operation flag under the established
  mask rather than faulting, and preserves its sign and fraction bits at corresponding
  significance with the destination quiet bit set and 29 zero low-order bits appended.
  Arithmetic NaN result signs remain unspecified. Other exceptional effects
  and machine lowering remain open. Compiled and interpreted lang0 ensure i960
  floating normalizing mode (AC bit 29) and all five floating-exception masks
  (bits 24–28) are enabled for the conversion, preserving the inherited rounding
  mode and sticky exception flags. Maskable floating exceptions take the hardware's
  masked path without entering a handler; reserved encoding and standard faults
  remain possible. Other conversion pairs are not implicitly legal.
- `write-through` changes the original mutable location's bits through the view
  without retagging its binding; it creates no persistent writable alias and
  yields the supplied value, not `void` or a readback.
- Target-type spellings, other accepted write operations, and remaining effect
  details remain open. See the
  [typed-value design](2026-12-18-lang0-typed-value-views-and-conversions-design.md).

### `float-format` — Layer 0 floating-point source-format selection
- Select binary32, binary64, or Intel 80-bit extended real for finite decimal text
  before rounding, or construct a designated infinity or quiet-NaN source value
  directly in that format. The Intel 80-bit selector is `extended-real`, as in
  `(float-format extended-real 1.5)`. This is not conversion of an already typed
  binary64 value.
- Higher-layer `binary32`, `binary64`, and `extended-real` wrappers select the corresponding
  source format before rounding. `(binary32 1.5)` expands to `(float-format binary32 1.5)`;
  `(extended-real 1.5)` expands to `(float-format extended-real 1.5)`. The binary64 wrapper
  explicitly chooses the bare default format, not a conversion. The Layer 0 selector is
  `binary64`, as in `(float-format binary64 1.5)`; exact higher-layer placement of the
  wrappers remains open. In every `float-format` use the selector precedes the
  decimal literal or designated special-value symbol.
- Bare `POSITIVE-INFINITY` and `NEGATIVE-INFINITY` are the designated binary64
  infinity symbols. Bare `QUIET-NAN` and `QNAN` are equivalent spellings for
  the same designated binary64 quiet NaN; `float-format` selects their source
  values in binary32 or extended real before construction.
- Source-decimal rounding and exceptional-value rules remain those of the
  [numeric literal design](2026-12-18-lang0-integral-literal-result-typing-design.md).

### `integral-literal` — explicitly typed integral literal
- `(integral-literal <source-type> <bare-integral-literal>)` puts the type before
  the bare literal. Initial supported types are 32-, 64-, 96-, and 128-bit ordinals
  and a 32-bit integer with defined result footprints. Concrete type spellings
  and exact language layer remain open. An explicit wrapper may give a
  representable nonnegative literal a 32-bit integer type, as in
  `(integral-literal <32-bit-integer-type> 7)`. Bare integral defaults and the
  category-preserving direct-final result-declaration exception remain unchanged;
  this is not an implicit conversion or general type-ascription form. See the
  [numeric literal design](2026-12-18-lang0-integral-literal-result-typing-design.md).

### `address-of-global` — Layer 0 direct mutable-global operand, open lowering
- **Source:** `(address-of-global ?*name*)` names a mutable global binding directly, not an
  arbitrary expression. Obtaining its address requires stable backing, including when the
  global is imported from an exporter providing that backing. It produces a distinct
  address-typed value, not an ordinal or an EFA item. Lowering remains open; ordinary
  global references do not yield addresses.
- **Result and uses:** The address occupies one 32-bit register and may be returned in `g0`
  from a function declaring that source type and footprint. It may supply EFA `abase`
  directly without `ldconst`, but not the numeric `index`. Address equality compares
  whether two address values identify the same location without ordinal conversion.
  Layer 0 `(address-equal <left> <right>)` produces a numeric 1/0 word rather than
  a Boolean. Higher-layer Boolean use requires explicit conversion.
- **Boundaries:** Ordinary integer and ordinal arithmetic, address ordering, address
  subtraction, and bitwise address/ordinal views in either direction are unsupported for
  now. There is no designated null address. A future view or `ptrdiff_t`-like operation
  needs a separate contract; address equality does not expose physical layout.

### `discard` — explicit layer-0 result discard
- **Source:** `(discard <value-expression>)`. Evaluate one value-producing operand once and
  preserve its effects, then complete normally as `void`. It does not turn a `void` operand, a
  CCR-only comparison, or an EFA item into a usable value; it is invalid in a value-required
  position. A final `discard` makes a routine complete as `void` on that normal path, subject to
  its single-result-contract rule. It is not an early return or an exit from a selected body.
- **Diagnostics:** Directly acknowledging a load or register-only arithmetic instruction's unused
  result suppresses that source site's unused-result warning, not the operation itself. Discarding
  a `bind` result does not read the local or suppress its never-read-binding warning. A CCR-only
  comparison still needs a meaningful consumer.
- **Details:** See the
  [explicit result-discard design](2026-12-18-lang0-explicit-result-discard-design.md).

### `wide-value` — Layer 0 fixed-width wide-value construction, open lowering
- **Source:** `(wide-value (word <index> <expression>) ...)`, with two, three, or four
  `word` fields; `(wide-value (word 1 ?high) (word 0 ?low))` is a two-word example.
  Layer 0 constructs a fixed-width wide value from individual word values without first loading
  it from memory. The number of supplied word fields determines the result's width in words; no
  independent width choice is needed. Construction currently accepts only two, three, or four word
  fields. Each supplied word identifies its zero-based lane explicitly; the lane is not inferred
  from the word's position. For N supplied word fields, the indices must cover 0 through N−1
  exactly once each, but need not occur in numerical source order. Any expression provably constant
  at compile time may supply an index if it resolves to the required integer lane; runtime-dependent
  indices are invalid. A resolved explicitly imported constant is eligible; an unresolved
  import has no runtime fallback. Fixed indices permit wide register-group placement and
  alignment; supplied word expressions need not be constants. Each expression must yield a
  32-bit integer or ordinal, whose bit pattern fills its lane without numeric conversion. The
  result is an ordinal of N × 32 bits: 64, 96, or 128 bits for two, three, or four fields.
  Its source type is not inferred from a field's signedness; unrelated wide loads or
  instructions do not acquire an ordinal type merely because they have the same footprint.
  Runtime word-expression code is generated and executed in written field order, including
  pure expressions and a field order of 0, 3, 1, 2; compile-time lane indices emit no runtime
  computation of their own. A compatible consumer, including a wide store, may use the result
  when it accepts the ordinal source type and width. Ordinary `lane` projects a word from the
  result, not a writable alias; the special `addc`/`subc` projections remain separate. A wide value
  is not a multifield: `?words` and `$?words` name the same binding without converting its value.
  A multifield-only consumer cannot accept a wide value simply because it is spelled `$?words`.
  Explicit wide-to-multifield and multifield-to-wide-ordinal conversions are deferred;
  other conversion directions are not settled.
  Constructor lowering and future wider constructions remain open.

### `replace-lane` — established wide-value update, open lowering
- **Source:** `(replace-lane ?target <lane-index> <word-expression>)` replaces one word lane of an
  existing two-, three-, or four-word wide value held in a binding. It updates that binding's
  current wide value rather than producing a distinct wide value, preserving its width and the
  other lanes' word values. The operation yields the updated wide value, as `bind` yields its
  assigned value. Its target is a direct variable occurrence identifying an existing wide-value
  binding, not an arbitrary wide-value expression or a newly introduced binding. The occurrence
  is a binding target rather than an expression-operand use. Only body-local bindings, including
  visible enclosing-body bindings and wide-valued routine parameters, may be targeted for now; a
  mutable global is not a valid target. A parameter need not have been introduced by `bind`.
  Replacing its lane updates only the callee's parameter binding, leaving the caller's binding
  unchanged; the updated value may instead be returned and explicitly bound by the caller. The
  operand order is binding target, lane index, replacement word expression. The bound value may
  come from a load, construction, or another producer. Replacement is separate from ordinary `lane`
  projection, which yields a word value rather than a writable alias. An ordinary local may have
  different widths at different points, but a parameter's declared fixed wide width cannot
  change. The value updated at each static `replace-lane` site must still have one provable
  supported width on every reachable path after the word expression's nested effects finish.
  Multiple possible widths at that update are invalid even if the index fits all of them; use
  separate sites with known widths instead. No runtime width tracking is implied. For its
  proven width N, the selected lane must be a zero-based integer from 0 through N−1, supplied by
  any provably compile-time-constant expression, including a resolved imported constant;
  runtime-dependent or unresolved indices are invalid. The
  replacement word need not be constant. Its expression and nested effects complete before the
  target binding is updated, so a read of that binding within the expression sees its value before
  this update.
  If the expression also updates the binding, the outer replacement uses its current value after
  those inner effects, preserving changes to other lanes rather than restoring a pre-expression
  snapshot. Unlike construction, replacement does not supply every lane. Lowering remains open;
  no particular physical register assignment or instruction sequence is required.

### Boolean operations by layer — established heads, arity, and short-circuiting
- **Runtime values:** Boolean `FALSE` has the 32-bit encoding `0x00000000` and Boolean
  `TRUE` has `0x00000001`. These coincide with the ordinal results of explicit
  Boolean-to-numeric conversion without making Boolean numeric or permitting implicit
  numeric-to-Boolean use.
- Layer 1 `logical-and` and `logical-or` each take exactly two Boolean operands. Evaluate the
  first operand, then the second only if the result is not already known: conjunction stops at
  `FALSE`, disjunction at `TRUE`. A skipped second operand has no effects. Each operation yields a
  Boolean result and is distinct from numeric bitwise operations and the currently unused `~`,
  `&`, and `|` connective-constraint tokens.
- Above Layer 1, `logical-all` and `logical-any` accept any positive number of Boolean
  operands as conjunction and disjunction. They compose `logical-and` and `logical-or`,
  respectively, in source order and stop as soon as the result is known, skipping later
  operands and their effects. With one operand, they evaluate it once and yield its Boolean
  value. Neither layer accepts zero operands; `TRUE` and `FALSE` can be used directly.
  Their exact higher-layer placement remains open.
- Layer 1 `logical-not` negates one Boolean value, and `logical-equal` directly compares
  two Boolean values for equality; both yield Boolean results. Whether the unused `~`
  connective-constraint token can also express negation is a separate later question;
  the existing `~`, `&`, and `|` tokens gain no Boolean roles from these decisions.
- A Boolean is an admissible declared function result with one 32-bit return register
  (`g0`). Its 0/1 encoding does not convert Boolean to ordinal or change the
  exact-source-type result rule.

### `bind` — established builtin
- **Source:** `(bind ?name <expression>)`. The target is a binding occurrence; a variable used
  inside the expression supplies its current value.
- **Effect and result:** Evaluate the expression, then update the nearest visible binding of
  `?name`, or introduce it in the nearest body-bearing scope. `bind` yields the assigned value, so
  it may be nested where that kind of value is allowed. A `void` expression cannot be the right-hand
  side. An explicitly imported mutable global may be updated by `bind`, changing the exporter's
  shared binding rather than an imported copy; a constant global cannot be updated. Updating a
  typed parameter or mutable global must satisfy its declared type and any fixed wide width, even
  when `bind` is nested inside another expression. Ordinary unannotated locals retain their
  site-checked flexibility. Binding a CCR-only result carries its provenance for a later `(cc ...)`
  but not an ordinary word; binding an EFA captures its register-field results once and retains
  the EFA item, not the final numeric address. For any ordinary value assigned to a body-local
  binding, including a literal or call result, warn if that assigned value is never read before
  overwrite or scope exit on any reachable path, whether or not `bind`'s yielded value is used
  elsewhere. A later read of a replacement value does not use the earlier assignment. The warning
  does not remove the expression's effects or change the separate CCR-only and EFA rules; global
  updates are excluded.
- **Boundary:** A locally bound EFA may be reused as a MEM operand within its routine, but not
  passed as a function argument, returned, or stored in a nonlocal/global binding under the current
  EFA draft. A name's lexical scope is not a physical register allocation or a promise of
  addressable storage.

### `read-cell` / `write-cell` — Layer 0 typed persistent-cell access
- `(read-cell <cell-identifier>)` reads the current value of a logical typed cell;
  `(write-cell <cell-identifier> <value-expression>)` checks the value against that
  cell's fixed source type, updates it, and yields the value written.
- A cell identifier directly names the cell, not an address-valued or arbitrary
  expression; `(read-cell ?*count*)` identifies a mutable global's cell. This does
  not introduce first-class cell references. Ordinary mutable-global value references
  use `read-cell`, and their `bind` updates use `write-cell` beneath familiar syntax.
  The cell update is distinct from `bind`. Creation, initialization, detailed effects,
  and lowering remain open.

### `effective-address` — established EFA-facing operator
- **Source and result:** `(effective-address <legal-fields>...)` yields a conceptual
  effective-address item for a MEM-format instruction; it does not read memory or itself yield the
  numeric address. `offset` and `displacement` are statically encoded; ordinary `abase` and `index`
  results are captured when the EFA is evaluated, in written field order. A bound `(abase ip)`
  remains relative to each consuming instruction. Numeric-address extraction from an EFA item
  remains deferred; no such source operation is added now.
- **Authority:** The EFA draft defines the nine legal field sets, accepted scales, ranges,
  one-encoding-per-instruction-site rule, and zero-field warnings. This entry does not create an
  `(efa ...)` alias or another address-value selector. An explicit address-of-global
  result may directly supply `abase`, but not numeric `index`; `index` scale remains a
  written literal from 1, 2, 4, 8, or 16, not a constant expression or import.

### `read-cc` — explicit AC.cc-pattern materialization
- **Source:** `(read-cc (cc <CCR-value>))` takes one explicit selection of a live CCR-valued
  expression, not a raw CCR expression or ambient state. The inner `cc` selects the dependency
  without reading AC.cc; `read-cc` reads and masks the exact AC.cc pattern to a 32-bit ordinal.
- **Result and boundary:** The ordinal remains available after a later CCR clobber, while the
  selected CCR reference becomes stale. `read-cc` preserves live AC.cc and does not count as
  meaningful condition-code use of a CCR-only producer, even if its result is read or returned.
  A separate conditional or carry-dependent use must also be reachable. This differs from a
  test-if's condition-specific 1/0 word and from a Boolean conversion. The machine
  sequence is `modac 0, 0, <temp>` followed by `and 7, <temp>, <result>`.
  A zero `modac` mask preserves AC and copies its previous full word to `<temp>`;
  AC.cc is bits 0–2, and the `0x7` mask isolates those bits.

### `cc` / `lane` — established projections with working spellings
- `(cc <CCR-value>)` requires a live CCR-valued operand, not an ordinary word or a composite result.
  It selects a dependency without reading AC.cc. A missing or stale CCR value is an error; the
  reference cannot be returned as an ordinary routine value.
- `(lane <zero-based-word-index> <wide-result>)` selects a word value from a wide group without
  replaying its producer. The wide operand may be an expression, not only a body-local binding. At
  each static ordinary wide-group `lane` site, its evaluated operand must have one provable
  supported width N on every reachable path, after its nested effects. Multiple possible widths at
  this read are invalid even if the index fits each; an ordinary local may change width elsewhere,
  but a parameter's declared fixed wide width cannot. The index must be a provably
  compile-time-constant expression resolving to an integer from 0 through N−1; runtime-dependent
  indices are invalid. A resolved explicitly imported constant may supply the index;
  an unresolved import has no runtime fallback. The CCR-state design also gives `addc` and `subc`
  special lane-0 and lane-1 projections, not ordinary two-word wide groups: lane 0 selects a
  destination word and lane 1 selects an unmaterialized, live CCR value. `(cc (lane 1 ?step))`
  uses it, while `(cc ?step)` is invalid. `(read-cc (cc (lane 1 ?step)))` materializes the exact
  AC.cc bits as a 32-bit ordinal while preserving AC.cc. That read does not itself count as a
  CCR-only producer's required meaningful use. Each static `lane` site must prove one
  interpretation on every reachable path. A mixture with ordinary wide-group selection is
  invalid even if the index exists in both: their lane-1 results have different kinds.
  Different `addc`/`subc` executions may still reach one site; lane 1 requires live CCR state
  on every relevant path.
  No general word lane becomes a writable alias.

### `if`, body-bearing forms, and named-body transfers — working language forms
- `if` requires a Boolean expression as its condition, not a bare numeric instruction result; an
  explicit numeric-to-Boolean conversion treats zero as false and every nonzero numeric word as
  true. It owns a scope spanning its condition and both branches. A false condition with no `else`
  yields Boolean `FALSE`; a selected `void` branch also causes `if` to yield `FALSE` after the
  branch's effects. `TRUE` and `FALSE` are reserved Boolean values, not ordinary symbols. The
  reverse explicit conversion produces a 32-bit ordinal: 0 from Boolean `FALSE` and 1 from Boolean
  `TRUE`, independent of the receiving context. An `if` may have different result types on
  different paths; a use must accept every result that can reach it, and a function's normal
  completions must still match its declared result type and footprint. Neither conversion direction
  permits implicit numeric/Boolean operand coercion. The target-first form is
  `(convert <target-type> <value-expression>)`; target-type spellings remain open.
  Boolean `FALSE` has the runtime encoding `0x00000000`, and `TRUE` has `0x00000001`.
  The complete `if` source spelling and heads of other body-bearing forms remain open.
- `progn` is the established layer-0 head for an eagerly executed ordered body. It owns its bindings
  and may be anonymous or optionally named; when present, `[name]` immediately follows `progn`,
  before the ordered forms. `body` is the established head for a branch-if's inline deferred taken
  arm, not a general lazy ordered-body form; such a general form is only a future possibility.
- An empty eager `progn` is valid whether named or anonymous. It performs no body-form effects and
  completes normally as `void`, with no ordinary value or implicit `FALSE`; it cannot satisfy a
  value-required operand. An optional name still identifies an entrance but does not extend the
  body's legal branch-target set. By contrast, an empty branch-if `(body)` or `(body [name])` is
  invalid, and a selected nonempty `body` must explicitly transfer control on every reachable path
  before its end. No final `void` or ordinary value substitutes for that transfer. A nonempty eager
  `progn` produces its value by reaching its final form; there is no early value-completion
  operation for it now.
- The named-body draft establishes the branch-if's `(body ...)` taken-arm head, where optional
  `[name]` immediately follows `body` before the ordered forms. It also establishes `(b [name])`
  and `(b ?destination)` as **source-level** transfers. An explicit `b` terminates control flow
  at its source location; it produces neither an ordinary value nor a normally completing `void`
  result, so later forms are not reached on that transfer path even if another path can reach
  them. A form proven unreachable on every valid path currently warns rather than failing solely
  for deadness; being skipped on only one path does not suffice. A directly named `b` in an
  already selected arm may exit forward to a visible lexically later eager named `progn` used
  only for effects. A directly named `b` in an ordinary effect-only eager `progn` may also enter
  a later eager sibling in the same immediate parent, used only for effects. Both cases require
  valid bindings on every reaching path, live explicit CCR references, and no escape from a
  value-used body. Otherwise branches are limited to the current active or an active enclosing
  body, including `(b ?destination)` and a branch-if's directly named or proven variable-held
  taken destination. A local variable must
  satisfy the pre-execution single-target proof; a branch-if's taken edge to such a destination
  terminates that path as `b` does, while its false edge continues. These are not automatically
  identical to i960 instruction operands or raw machine addresses, and neither forward case adds a
  `bx` source form or MEM EFA control-transfer operand. Genuinely runtime-selected non-function
  body targets are deferred, including their representation and indirect-transfer lowering;
  other entry validity and final instruction lowering remain in that draft.
- **Body-name uniqueness and resolution:** Two distinct bodies bearing the same name in one
  immediate parent, or a body reusing a name declared in an enclosing lexical scope, are a source
  error before execution, even if they are mutually exclusive or unreachable. Nested shadowing is
  invalid; reuse of the same body name in non-overlapping lexical scopes is permitted. A tagged body
  name resolves throughout its parent scope, including before its body appears in source, without a
  forward declaration. Cross-unit naming remains open. Neither name visibility nor this uniqueness
  rule extends a body's legal branch-target set.

## Expansion boundary
Add an entry only after distinguishing the machine instruction's operands and effects from the
proposed lang0 source operands, result kind, CCR behavior, and control-flow effects. The remaining
i960 instruction list is a catalog to work through, not implicit permission to invent lang0 syntax.
Pseudo-instructions and lang0-only builtins belong here alongside machine-backed forms; this draft
deliberately starts with examples already discussed rather than claiming complete coverage.
