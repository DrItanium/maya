# i960 structured language — discussion draft
Status: Working draft for further brainstorming, not an implementation specification or an approved
syntax.

## Intent
Describe a low-level, CLIPS/Lisp-shaped language over i960 assembly. Parentheses express association
and value dependencies: a nested expression can supply a result to its parent, inverting the flat
instructions eventually needed to compute that result. Keep register allocation and instruction
scheduling out of the source-level structural discussion for now.

## Interactive target
The goal is to experiment directly on the i960 SB/KB device: write lang0 programs, compile them to
i960 assembly or try a threaded/interpreted representation, and write handwritten assembly for
direct machine tests. Structured lang0 builtins and handwritten assembly are complementary entry
points. The handwritten path need not go through the CLIPS reader; see the
[assembly entry points](2026-12-03-lang0-contracts.md#6-assembly-entry-points).

Assembly calls into lang0 routines and assembly implementations callable from lang0 follow
the same argument and return calling convention, without an alternate register mapping.

The target setup does not currently have a usable MMU. The underlying core may have MMU support,
but that is difficult to test on this setup. Emulating a Burroughs large system or requiring
runtime descriptors is not a goal of this work.

The on-device architecture is deferred, including the interactive environment, assembler, loader,
and interpreter. It is open whether CLIPS runs on the device or another implementation reproduces
the required `cortex/tokenizer.clp` first-pass behavior.

## Existing foundation and constraints
- `electron/ParsingExtensions.cc` exposes CLIPS scanner tokens through `next-token` as kind/value
  pairs. The existing `cortex/tokenizer.clp` is the required first parsing pass: it builds
  parent/child expression objects from parentheses for later modules to interpret. `cortex/l0.clp`
  sketches operation packages whose destination registers are assigned later. Its arity-based
  recognition is not a source grammar: it cannot distinguish bindings, body-bearing forms, and
  stores by itself.
- The scanner distinguishes symbols, strings, integers, floats, instance names, local and global
  single-/multifield variables, bare wildcards, and the `~`, `&`, `|` connective-constraint tokens.
  The connective constraints are currently unused by lang0. Form heads such as `load` are ordinary
  symbols, not new lexer tokens. A floating-point literal is recognizable as such, regardless of
  its sign; its ordinary source default is IEEE 754 binary64, not an ordinal or integer.
  A 32-bit floating-point value instead uses IEEE 754 binary32 when explicitly selected.
  Explicitly selected `extended real` uses the Intel 80-bit extended floating-point format.
  Finite decimal text selects binary32, binary64, or extended real with the Layer 0
  `float-format` form before rounding, not a conversion of a binary64 value. The same form
  selects a designated infinity or quiet-NaN symbol's source format directly. The
  Intel 80-bit selector is `extended-real`: `(float-format extended-real 1.5)`.
  Higher-layer wrappers `binary32`, `binary64`, and `extended-real` select their
  respective source formats before rounding. `(binary32 1.5)` expands to
  `(float-format binary32 1.5)`, and `(extended-real 1.5)` expands to
  `(float-format extended-real 1.5)`. The binary64 selector is `binary64`,
  as in `(float-format binary64 1.5)`; exact higher-layer placement of the
  wrappers remains open. In every `float-format` form, the format selector precedes
  the decimal literal or special-value symbol.
  Explicit binary64 selection for either source kind yields the same value and
  source type as the bare default, not a conversion.
  Decimal literal text rounds directly to the nearest value in that selected format,
  breaking exact ties toward an even significand, regardless of the runtime rounding mode.
  Binary32 and extended-real literals must not be double-rounded through binary64.
  A finite decimal literal whose selected-format rounding would overflow to infinity
  is a source error, not an infinity or a reason to widen automatically; selecting
  extended real must precede rounding. A nonzero decimal that rounds to a nonzero
  subnormal is valid without warning, even when rounding is inexact; one that rounds
  to zero in its selected format is a source error, including under the binary64
  default. Exact-zero decimal text remains valid.
  Decimal floating-point `0.0` yields positive zero and `-0.0` yields negative zero in
  the selected format; parsing must retain the sign of exact-zero source text rather
  than erase it because its mathematical value is zero. Integral `-0` is accepted as
  ordinal zero without a distinct signed-zero value; a nonzero decimal rounding to
  zero is still a source error.
  Explicitly typed integral literals use
  `(integral-literal <source-type> <bare-integral-literal>)`, not a suffix,
  general ascription, or implicit conversion. Initial supported types are
  32-, 64-, 96-, and 128-bit ordinals and a 32-bit integer with defined
  result footprints; concrete type names remain open. The explicit wrapper
  permits a representable nonnegative literal as a 32-bit integer, for example
  `(integral-literal <32-bit-integer-type> 7)`. Bare defaults and the
  category-preserving direct-final rule are unaffected.
  Designated source symbols provide explicit positive and negative infinity and
  quiet NaN values in binary32, binary64, and Intel 80-bit extended real. Bare
  `POSITIVE-INFINITY` and `NEGATIVE-INFINITY` denote the respective binary64 values;
  neither sign requires negating the other symbol. Bare `QUIET-NAN` and `QNAN` are
  equivalent spellings for the same designated binary64 quiet NaN. The symbols are
  not finite decimal literals or ordinary symbol values. Binary32 and extended-real
  values require explicit `float-format` selection, with the selector before the
  designated symbol. The NaN symbols do not directly construct signaling NaNs.
  Source NaNs use the i960 standard quiet-NaN significand `1.1000...00`:
  binary32 fraction `0x400000`, binary64 fraction `0x8000000000000`, and
  Intel 80-bit extended real significand `0xc000000000000000` with its explicit
  integer bit. Exponents are all ones, all fraction bits below the quiet bit are
  zero, and each source NaN's sign bit is zero. These symbols do not assign other
  quiet-NaN bit patterns.
  An overflowing finite decimal cannot produce an infinity value.
  The parsing passes need enough decimal-source information even if a scanner token's
  value is already rounded to binary64. This does not specify a change to `next-token`
  or the tokenizer. An explicit runtime conversion between floating-point formats
  instead rounds using the active i960 AC rounding mode at conversion time. Each
  directed source/target format pair needs its own contract. Finite
  binary32-to-binary64 conversion yields the exact numerical value, including
  subnormals, without newly setting floating-status flags. Compiled and interpreted
  lang0 ensure i960 floating normalizing mode is enabled for this conversion, even
  if it was clear at program entry. Lowering and other cases remain open; other
  directed pairs are not implicitly authorized. Lang0 inherits the active AC
  rounding mode at program entry, preserving it when enabling floating normalizing
  mode and all five floating-exception masks. Whether lang0 source can change
  the rounding mode later is deferred.
  Supported conversions of zero preserve its sign, and those of infinity preserve
  its sign and infinity value in the target format. Binary32-to-binary64 conversion
  of a quiet NaN retains its 23 fraction bits at corresponding significance,
  appending 29 zero low-order fraction bits in binary64 and preserving its sign.
  A signaling NaN is quieted by conversion and sets the floating invalid-operation
  flag under the established mask rather than faulting. Its fraction bits keep
  corresponding significance, the binary64 quiet bit is set, 29 zero low-order
  bits are appended, and its sign is preserved. This does not fix arithmetic
  NaN result signs. Other exceptional effects and other pairs' payload rules
  remain open.
  Finite runtime overflow and nonzero-to-zero underflow have deferred
  instruction-specific result and flag details; their maskable floating exceptions
  use the hardware's masked path, distinct from source-decimal errors.
  The explicit conversion is target-first
  `(convert <target-type> <value-expression>)`; target-type spelling and other
  exceptional cases remain open.
- Compiled and interpreted lang0 enable i960 AC normalizing mode (bit 29) and
  all five floating-exception masks (bits 24–28) for lang0 floating-point
  operations, preserving inherited rounding (bits 30–31) and the sticky
  exception flags (bits 16–20). Hardware handles masked overflow, underflow,
  invalid operation, zero divide, and inexact conditions without invoking a
  floating-point handler. Reserved encoding has no mask or flag and can still
  fault for invalid extended-real encodings; standard faults remain possible.
  Neither a lang0 software handler nor guaranteed resumption is established.
  Exact denormalization does not signal underflow; inexact denormalization may
  set both underflow and inexact flags. Source-level mask control and flag
  clearing, AC setup mechanics, and instruction-specific results remain open.
  The [numerics notes](../../Numerics.md) detail the mask and flag bits.
- In particular, lang0 keeps the i960 floating invalid-operation mask
  (AC bit 26) enabled for floating-point arithmetic. An arithmetic floating-point
  instruction encountering a signaling NaN operand quiets it and sets the floating
  invalid-operation flag under that mask. If it produces a floating-point result,
  a quiet NaN result is stored in its destination. Loading, storing, or merely
  holding a signaling NaN does not itself quiet it; the quiet-only source-symbol
  choice does not preclude encountering one at runtime. Floating-point
  comparisons are outside this arithmetic rule; their signaling-NaN flag and
  result behavior are deferred to instruction-specific contracts; maskable
  floating exceptions do not enter a handler. Other invalid-operation causes
  and operation-specific floating-point results remain open. See the
  [numeric literal design](2026-12-18-lang0-integral-literal-result-typing-design.md#runtime-signaling-nan-boundary).
- A floating-result arithmetic operation follows the i960 quiet-NaN result rules, not
  canonicalization to a designated source NaN. One NaN operand supplies its quieted
  fraction, retained at the same width, zero-extended for a wider destination, or
  truncated for a narrower one. With two NaN operands, the source with the greatest
  fraction field supplies the quieted, width-adjusted result. When the operation
  returns a quiet NaN with no NaN operand, its significand is the i960 standard
  `1.1000...00`. The sign bit of an arithmetic NaN result is unspecified by lang0;
  no zero sign or operand-sign preservation is guaranteed. This does not change the
  designated source NaNs' zero sign. For two NaN operands with equal fraction fields,
  source selection is unspecified by lang0: either may supply the quieted,
  width-adjusted result, with no operand-order tie-break. Instructions without
  floating results and operation-specific NaN causes retain their separate contracts.
- i960 wide loads and stores operate on consecutive 32-bit registers. A quad load, for example,
  produces four separately accessible words in a register group. Aligned wide-register bases are
  preferred for performance; the call-argument policy below permits unaligned bases with a warning.
  This draft does not prescribe a general register-allocation algorithm.
- `cortex/ideas.l0` is an earlier exploratory sketch with some different variable conventions. In
  particular, its comments give `$?` and `$?*…*` other meanings. Its value-first store order agrees
  with the source order chosen here.

## Approaches considered
- Entirely nested expressions make dependency and scope easy to see, but reusing a computed value
  requires repeated work or some way to name it.
- Routine-wide CLIPS-style bindings make shared values easy to name, but the rules for introduction,
  shadowing, and visibility from nested expressions need care.
- The current direction combines nesting for direct data dependencies with `bind` for a named value
  chain that can be reused or updated. Routines and other forms accepting a body of expressions are
  scope-bearing. `bind` updates the nearest visible lexical binding if one exists; otherwise it
  creates a new binding owned by the nearest body-bearing form. It does not implicitly shadow an
  outer binding. A mandatory `let` around every shared value was not selected.

## Current structural direction
- Programmers write compact headed forms, rather than verbose internal `op`/`source`/`result`
  records. `routine` is the function-definition head. Its `[name]` immediately follows
  the head, then a required documentation string precedes the required
  `(result <source-type-or-void> [<register-count>])` declaration and parameter list. The
  string may be `""` to explicitly say the routine needs no additional documentation; omission
  is a source error. Each parameter has a bare source-type designator after its variable,
  as in `(?value <source-type>)`. A final typed `($?rest <32-bit-source-type>)`
  parameter captures zero or more extra words; a subsequent parameter is invalid.
  Fixed parameters may carry an `ALIGNED` transport modifier after the bare source type;
  the header has no arbitrary register-placement declaration. The final typed wildcard
  parameter does not accept `ALIGNED`.
  An `extern-routine` uses the same required header fields, including a documentation
  string, without a body. Its string may differ from the matching routine's string,
  including when one is `""`; this does not invalidate the declaration. The final form's
  value supplies a routine result when one exists.
  When its final form is `void` or the body is empty, the routine has no return
  value. `TRUE` and `FALSE` are reserved for values of a distinct Boolean type, not ordinary
  symbols; `FALSE` is not a general fallback for missing routine results or `void` forms.
  Every function explicitly declares a source result type (or `void`/`VOID`), including when
  its body is available. The compiler derives its fixed return footprint of zero through four
  registers from that type; the count is optional in the result declaration. An omitted result
  declaration is invalid; the body's final results validate that contract on every reachable
  normal completion rather than infer it.
  `void` and `VOID` are equivalent and require zero registers. Each admissible value result type
  determines exactly one footprint of one through four registers. A supplied count that does not
  match the type's fixed footprint is a source error at the function declaration. A declared
  Boolean result uses one 32-bit return register without equating Boolean with an ordinal. At
  runtime `FALSE` has bits `0x00000000`, and `TRUE` has bits `0x00000001`.
  Declared 32-bit integer, 32-bit ordinal, and binary32 results each use `g0`;
  a 64-bit ordinal and binary64 use `g0`–`g1`; a 96-bit ordinal and Intel 80-bit extended real
  use `g0`–`g2`; and a 128-bit ordinal uses `g0`–`g3`. If the final extended-real value
  resides in an FP register, `movre` transfers its bits into the return registers. The upper
  16 bits of `g2` are guaranteed zero; remaining bit-placement and lowering details remain open.
  Return values always occupy the prefix of `g0` through `g3`: one register uses `g0`, two use
  `g0`–`g1`, three use `g0`–`g2`, and four use `g0`–`g3`; `void` defines no returned register
  value. A caller must know the count to consume the result; storing data in the caller's stack
  frame is not an alternative return transport. Every reachable normally completing value path
  must yield the declared source result type itself; a different type with the same footprint
  cannot satisfy it without an explicit source view or conversion yielding the declared type.
  Matching return counts alone do not allow implicit bit reinterpretation by callers.
  Type-designator grammar, remaining individual type-to-footprint assignments, alias
  declaration and resolution mechanics, and other literal typing remain open. An
  explicitly obtained mutable-global address has a distinct source address type and a
  fixed one-register, 32-bit footprint in `g0`; its type does not become ordinal just
  because the footprint is equal. Ordinary bare integral literals default to a word-width
  type: nonnegative values are 32-bit ordinal and negative values are
  32-bit integer. A directly final bare integral literal may instead take a compatible concrete
  result type and width if representable; this does not type nested literals through `bind` or
  a store. A directly final floating-point literal instead keeps its 64-bit default; a different
  declared floating-point width requires an explicit source choice. See the
  [fixed result-footprint design](2026-12-18-lang0-fixed-result-footprint-design.md),
  [exact body-result design](2026-12-18-lang0-exact-body-result-types-design.md), and the
  [integral literal result design](2026-12-18-lang0-integral-literal-result-typing-design.md).
- Lang0 exposes one `call` operation for named or variable-held callable function targets. The
  target is evaluated and retained before its arguments; if an argument rebinds the target
  variable, this call still invokes the retained function and later calls see the new binding.
  Arguments initialize fresh callee-local parameter bindings. Rebinding a parameter changes only
  that binding, not the caller's binding, as already specified for `replace-lane` on a wide-valued
  parameter. An explicit store through a passed address or update to a mutable global can still
  affect shared state. The compiler/interpreter chooses i960 `call` or `callx` internally; call
  target and lowering rules are detailed in the contracts. Calls supply one expression
  per fixed parameter, plus zero or more expressions of the declared 32-bit type for
  a final wildcard. Without that parameter, the fixed argument count is exact. A
  captured `$?rest` passed to a fixed multifield parameter is one two-word pointer/count
  descriptor, not an implicit expansion; a wide value is likewise one argument.
  Fixed machine argument placement uses at most `g0`–`g11`. It begins at `g0` in
  source order without reordering. Unmarked fixed arguments are packed consecutively;
  a one-word or smaller value takes one register without subword packing, and two-, three-,
  and four-word values take consecutive registers. Even bases for doubles and bases
  divisible by four for triples and quads are preferred in packed mode, not required.
  An unaligned packed wide value produces a performance warning: after a word in `g0`,
  an unmarked triple takes `g1`–`g3` and the next word takes `g4`. Marking that triple
  `ALIGNED` instead advances to `g4`–`g6` and puts the next word in `g7`. Skipped
  registers are unavailable to later arguments but may be used internally when safe.
  A one-register `ALIGNED` parameter has no placement effect. Direct and indirect
  calls use the declared packed-or-aligned placement; neither an arbitrary register
  mapping nor a call-site adapter is available.
  The compiler lays out remaining runtime argument-expression code in written order.
  Register location does not change left-to-right argument evaluation.
  A known routine body may be inlined or its machine call omitted when this preserves the
  actual target's result type, required runtime operations, evaluation order, and effects.
  Four word arguments passed in `g0`–`g3` to a body that only constructs a four-word
  ordinal may already form its `g0`–`g3` return value without a call or copy. A bodyless
  `extern-routine` declares only the signature and transport; its name, documentation string,
  and types do not prove that it performs this construction or has no effects.
  A future extension could add explicit, verifiable behavioral guarantees for such declarations;
  no such guarantee is available now.
  If a fixed argument would cross `g11`, including after advancing to a required
  aligned base, it and every later fixed argument instead occupy a block without
  splitting a value; free trailing registers remain unused for arguments.
  Every variadic word also occupies the block, whether or not fixed arguments fill
  the registers. `g12` points to its 16-byte-aligned base, and `g13` counts the
  used 32-bit slot extent, including any padding before aligned spilled fixed
  arguments but not unused trailing storage. With zero slots, `g13` is zero and
  `g12` is ignored. Unmarked fixed arguments occupy consecutive slots;
  `ALIGNED` doubles begin at even block offsets and triples and quads at offsets
  divisible by four. Padding slots have unspecified contents and are not argument
  values. Each subword fixed argument gets a separate full word slot; wide fixed
  arguments use consecutive slots without implicit expansion. Variadic words
  immediately follow the statically known padded fixed portion; the callee subtracts
  its slot extent from `g13` to obtain the captured count. Crossings of preferred
  memory alignment boundaries in packed mode may cost performance but are valid.
  A fixed spill produces a call-site diagnostic; variadic words alone do not.

  Argument transport follows one register-prefix/wildcard-block convention determined by
  fixed widths, alignment modifiers, and any final typed wildcard. An `extern-routine`
  must match the defining routine's fixed parameter types and `ALIGNED` modifiers,
  including across translation units; a callable function value preserves that transport.
  Source type grammar provides a signature-bearing type for such values, recording fixed
  parameter restrictions and alignment modifiers, optional wildcard element type,
  transport, source result type (or `void`), and fixed return footprint. Function types are
  structurally equivalent when those resolved components match; aliases are
  transparent to canonical type identity. An eligible function value itself occupies
  one opaque 32-bit register, not a source-visible code address.
  Its type spelling, physical encoding, and further lifetime rules remain open. An indirect call
  must have one known compatible transport contract across its possible callees before lowering;
  it does not choose a layout or install an adapter at runtime. How compatibility is established
  and checked remains open.

  More generally, an indirect call requires one statically usable invocation contract across its
  possible retained callees: parameter count and restrictions, argument transport, source result
  type (or `void`), and fixed return-register footprint. Declared parameter restrictions may differ
  if, on every reachable invocation, the actual retained callee accepts each actual argument
  value. The proof may exploit correlations; impossible callee–argument combinations need
  not be accepted. Overlap alone does not suffice. Each argument needs one representation
  usable at the site; one transport contract, including fixed register placement and wildcard
  block slots, and one usable result contract must work without callee-specific conversion, adapter,
  or result interpretation. Failure to prove this before lowering is a source error
  at the call site. Each callable value preserves its own declared signature; the common
  contract is site-specific. Every possible retained callee must declare the same source
  result type (or all `void`) and fixed return footprint, even if the result is ignored.
  Equal footprints do not suffice for different types; an explicit view
  or conversion after the call cannot repair this mismatch. Type-designator vocabulary,
  alias-resolution mechanics, other compatibility rules, and proof mechanisms remain open.
  Cross-unit function declarations compare resolved canonical source-type identities and
  fixed-parameter alignment modifiers, not textual spellings or shared register footprints. See the
  [indirect-call result design](2026-12-18-lang0-indirect-call-result-identity-design.md).

  An unannotated local may be rebound to callable functions with incompatible signatures; their
  difference alone is not an error at either binding, even if the local is never called. Each
  indirect call site checks the possible callable values retained when its target is evaluated,
  across paths reaching that point. Later argument effects cannot change the retained target's
  declared signature, but must be accounted for when proving argument acceptance. Different sites
  may establish different common invocation contracts for the same local. If one such contract
  cannot be established at a site, that call is the source error, not the earlier rebinding.
  Declared parameter restrictions still apply to their bindings; this rule does not excuse
  independently invalid assignments.

  Other variadic element representations and explicit expansion require separate designs.
  Type-designator and remaining parameter-list grammar remain open. Each parameter explicitly
  declares its accepted type bare after its variable; a fixed-width wide-value restriction
  includes its width. Initially one parameter restriction admits exactly one source type.
  Future differentiation of functions by input or return types remains open; method overloading
  is not introduced. The declaration stays invariant for the callee's parameter binding: later
  `bind` updates must meet the same type and fixed width. Ordinary locals may still change kinds
  or widths.
  A floating-point value is not implicitly interpreted as ordinal bits for bit-oriented use;
  explicit reinterpretation uses `bit-view` with a same-width target type.
  Equal-width integer and ordinal values are viewable as each other's bits, as
  are binary64 and a 64-bit ordinal. Such views preserve signaling-NaN patterns
  without quieting them or performing floating-point arithmetic. The explicit
  `write-through` head immediately updates a mutable location through its view
  without changing the binding's original type. `bit-view` and `convert` put
  the target type before the value expression; `write-through` puts the viewed
  mutable target before the value and yields the value supplied for writing.
  Target-type spellings and other viewable kinds remain open. A direct nested call uses an implicit
  activation link for live parent-local bindings, without an additional source argument or
  first-class closure. Such a nested function is not first-class until capture and lifetime
  rules are defined. Its link's machine representation and other activation details remain open.
- A head is the initial symbol in a form, not an optional body name following it. `progn` is the
  established layer-0 head for an eager ordered body, whether anonymous or named; its optional
  `[name]` appears immediately after the head, before the ordered forms. It owns its body's bindings
  even though CLIPS's existing `progn` does not create a new binding scope. Parentheses preserve
  association; routines and other body-bearing constructs create lexical binding scopes, while
  parentheses around an operation alone do not. `body` is the established head for a branch-if's
  inline deferred taken body, with optional `[name]` immediately after `body` before its ordered
  forms. It is not a general lazy ordered-body form. `routine` is the established function
  head with `[name]` immediately after it; names of other body-bearing forms remain open.
  A distinct general lazy-body form may be designed later, but none is specified now.
  Modules following the tokenizer pass can turn its expression tree into
  dependencies and operation packages.
- At layer 0, an eager `progn` may contain no forms, whether it has a source-visible name or is
  anonymous. It performs no body-form effects and completes normally as `void`, not an ordinary
  value or `FALSE`. It cannot supply a value-required operand, and naming it does not relax
  branch-target restrictions. A branch-if's deferred `(body ...)` is instead invalid if empty: once
  selected, every reachable path must explicitly transfer control before its end. A directly named
  `b` from inside that selected arm may exit to a visible later eager named `progn` used only for
  effects when entry is valid; the target's result cannot supply an enclosing value or routine
  return. Intervening effects may be skipped on the transferring path, while the branch-if's
  not-taken path continues in sequence and may transfer elsewhere without reaching that target. This
  direct-name permission also applies to a `b` from an ordinary effect-only eager `progn` into a
  later eager sibling with the same immediate parent, when the sibling is used only for effects.
  Both cases require valid bindings and live explicit CCR uses on each path, and neither allows
  escape from a value-used body. Variable-held `b` targets and branch-if taken destinations remain
  limited to active bodies. This does not specify a general lazy-body form, an implicit taken-arm
  join, or a new machine-address branch operand.
- Aside from reserved `TRUE` and `FALSE` and the designated special-value symbols above,
  bare symbols are values distinct from strings: `ready` and `"ready"` have different lexical
  kinds. A symbol in the head position names an operation; an ordinary symbol in an operand
  position is a symbol value, not an implicit label reference. `TRUE` and `FALSE` instead
  denote Boolean values. The designated infinity and NaN symbols denote floating-point
  values. Variables such as `?name` refer to bindings. No compile-time type checker
  is required by this structural layer; later passes may apply operand rules.
- `?name` and `$?name` refer to the same variable in a context; the `$?` spelling alone does not
  convert its current value into a multifield or change an operand's accepted value kinds.
  `?*name*` and `$?*name*` designate bindings outside the current routine, irrespective of whether
  the corresponding i960 physical registers are called “global.” The translation-unit declaration
  head for globals is Layer 0 `global`: the constant/mutable qualifier precedes the declared
  type, which precedes the global binding name. The type vocabulary and other declaration
  grammar remain open. Export visibility is marked on that declaration. The separate
  translation-unit `import` head permits a local alias and explicitly states the source type and
  constant/mutable status, which must match the export. Two imports introducing the
  same local global name are an error even if both identify the same export. The
  unaliased `(import (from "shared.l0") mutable <source-type> ?*count*)` form
  identifies the exporting source-file unit; path resolution and alias syntax
  remain open. Ordinary mutable-global reads use Layer 0
  `(read-cell <cell-identifier>)`, and global `bind` updates use
  `(write-cell <cell-identifier> <value-expression>)` beneath their familiar
  syntax. The identifier directly names a logical typed cell, not an address
  or first-class cell reference. An update checks its value against the cell's
  fixed type and yields the value written; creation and lowering remain open.
  Layer 0 `(address-of-global ?*name*)` takes a direct mutable global token, not an arbitrary
  expression; address lowering and permissions remain open.
  Declarations can eventually distinguish nonlocal data, constants, and routines, as well as
  linkage. The same variable token can occur in two roles: a target of `bind` defines or updates
  the variable, while an occurrence as an expression operand uses its current value. Later parsing
  passes identify the role from the enclosing form and position, not from a different token kind.
- A variable first introduced by `bind` belongs to the nearest enclosing body-bearing form, not
  necessarily the operation containing that `bind`. It can be used by later expressions within that
  body, including outside the nested operation, but its name does not escape that body's lexical
  scope. If the name already resolves to an enclosing binding, `bind` updates that binding instead
  of introducing a new one: an outer `?x` set to `1` becomes `2` after `(progn (bind ?x 2))`. The
  body's result can still carry a value outward.
- `bind` yields the value it assigns, allowing it to occur within a larger expression. An `if` owns
  a lexical scope spanning its condition and both branch bodies: a variable first bound in the
  condition is available in either branch and ceases to be visible after the `if`. If the name
  already resolves to an outer binding, `bind` updates that outer variable instead; its new value
  remains visible after the `if`.
- `void` means that a form produces no value. Such a form is permitted as a standalone body form for
  its effect but is invalid in any position requiring a value, including a `bind` right-hand side,
  an arithmetic operand, or an `if` condition. The post-tokenizer passes need only distinguish
  value-producing from `void` forms to reject this misuse; no full static type system is assumed. An
  `if` requires a Boolean expression as its condition; a numeric instruction result needs explicit
  conversion, with zero false and any nonzero numeric word true. With no `else`, `if` yields the
  Boolean `FALSE` when its condition is false, following CLIPS. When a selected branch ends in a
  `void` form, that form's effects occur and the `if` yields `FALSE`; when it ends in a
  value-producing form, the `if` yields that value. This is an `if`-specific fallback, not a general
  `void` fallback. Different result types on reachable `if` paths are allowed until a use: each
  consuming site must accept every result that can reach it. A function's normally completing
  paths must still match its declared result type and footprint. An explicit Boolean-to-numeric
  conversion yields a 32-bit ordinal, 0 from `FALSE` and 1 from `TRUE`; neither conversion direction
  is implicit. The target-first form is `(convert <target-type> <value-expression>)`;
  target-type spellings remain open. At runtime Boolean `FALSE` has the 32-bit encoding
  `0x00000000`, and Boolean `TRUE` has `0x00000001`; identical numeric bit patterns
  do not permit implicit conversion or change the Boolean source type.
- A variable reference such as `?x` names a binding visible for its lexical scope, not inherently a
  physical memory slot or register. `bind` creates the binding if needed or changes its current
  value. The compiler may describe that value as data, an address, or the separately accessible
  lanes produced by a long/triple/quad operation; this internal description can change with the
  value and need not exist at runtime. Access may eventually use registers, physical memory via
  load/store, or another mechanism; choosing and lowering it is deferred. A nonlocal variable can
  follow the same rule without making every nonlocal symbol mutable storage. The lexical lifetime of
  a name and the live range of a physical register are separate.
- At this lowest layer, an arithmetic operand position directly uses a variable's current data
  value; no extra data selector is required. The operand must still satisfy the arithmetic
  instruction's type, width, and literal/register constraints. Address use in an effective-address
  form and explicit CCR or lane selection retain their separate rules. Other operand positions and
  any further selector spellings remain open. An address held by a variable is distinct from the
  physical address of any storage used to hold that variable.
- Observable effects follow the written order of body forms and of child expressions, left-to-right,
  including nested child effects before the enclosing operation's own effect. This fixes
  interpreter/compiler behavior but does not generally prescribe the final instruction schedule;
  pure work may be rearranged without changing observable effects, except where call argument code
  has the written-order layout rule above. Layer 0 `wide-value` also requires the runtime code for
  its word expressions to be generated and executed in written field order, even when pure and
  irrespective of lane order; compile-time indices emit no runtime code. EFA `abase` and `index`
  runtime computations likewise follow written field order. Eligible known portions of ordinary
  expressions may be evaluated during compilation, leaving unresolved work for runtime. A
  user-defined call with known arguments is evaluated automatically when its reached path is fully
  evaluable to a determined result using eligible operations, without a reached
  runtime-mandatory operation or observable runtime effect; no separate
  evaluation-intent annotation is required, but the function's result
  declaration remains mandatory. Global initializers specifically use an explicitly
  defined set of compile-time-safe operations; known inputs alone do not make an
  operation eligible. The complete set and a possible future declaration of
  intent remain separate topics. Specializing eligible known portions of a call with partially
  known arguments is provisional and must be revisited after calls are documented. Reached explicit
  Layer 0 instructions remain runtime operations even with known inputs, as do
  EFA `abase` and `index` computations in written field order. An explicit register-only arithmetic
  instruction still runs when its outputs are discarded. Warn at its source site if it has no
  other required effect, rather than silently removing it; consuming CCR provenance counts as using
  an output. If its result is assigned to a local and that assigned value is never read on any
  reachable path before overwrite or scope exit, warn at the `bind` instead. This applies even
  when a later value of the variable is read; a path
  that reads the earlier value prevents its warning. A separately consumed `bind` result still uses
  the arithmetic output. The never-read-local warning also applies to ordinary values assigned
  by local `bind` from other producers, including literals and calls; it does not extend to globals
  or override separate CCR-only and EFA rules. Neither warning eliminates the instruction or its
  operand effects or relaxes the error for an unused CCR-only comparison.
- Layer 1 begins the higher-level descriptions of Boolean, symbol, and string types. Its Boolean
  conjunction and disjunction each take exactly two Boolean operands and short-circuit
  left-to-right, skipping the second operand and its effects once the result is known.
  `logical-all` and `logical-any` above Layer 1 accept any positive number of Boolean operands
  by composing those binary operations; a one-operand form evaluates its operand once and yields
  that Boolean value.
  Zero operands are invalid at either layer. Layer 1's binary forms are `logical-and` and
  `logical-or`; unary `logical-not` and direct Boolean equality `logical-equal` also belong
  there. These are not numeric bitwise operations. Whether `~` can also express Boolean
  negation remains a later question; no Boolean meaning is assigned to the currently
  unused `~`, `&`, or `|` connective-constraint tokens. The exact layer of `logical-all` and
  `logical-any` remains open.
- A load produces a value for enclosing expressions. A single-word or wide store takes the value
  first and the address second, matching i960 assembly: “store this value to this address.” Both
  operands' effects are evaluated left-to-right before the memory effect, and the store yields the
  supplied value to its parent expression. A routine ending in a store returns that value without
  an unused-binding warning. A standalone store does not warn merely because its returned value
  is ignored; if that result is assigned to a local and never read before overwrite or scope exit
  on any reachable path, warn at `bind` instead, even if `bind`'s yielded value is used. The store
  is still executed. Its result is not a readback or proof of what a later load will observe; memory
  effects still need their own dependency ordering. Each reached load or store executes even if no
  one uses its result, since its address might refer to memory-mapped I/O. A load waits for the
  bus interface to supply the value; neither operation can be eliminated as dead merely because
  its result is unused. This rule does not rely on a generic load/store fault. Separate operations
  exist for wide loads and stores. Warn at a load site when its result is ignored without a direct
  `discard`. If its result is bound to a local but that assigned value is never read before overwrite
  or scope exit on any reachable path, warn at `bind` instead. A read of any lane of a wide load uses
  its result. Neither warning permits removing the load or its address effects.
- A wide load produces a fixed-size group of individually accessible words, which the compiler can
  track as lanes rather than as an inherently opaque scalar or arbitrary-length list. `lane` is a
  zero-based projection yielding a word value, not an updatable view of the group; lowering need not
  copy the corresponding physical register. Ordinary wide-group `lane` reads an evaluated wide
  expression, not necessarily a local binding. Each static read requires one provable supported
  width N for that operand's value on every reachable path, after its nested effects. Different
  possible widths at the read are invalid even if the index fits each; ordinary locals may change
  width elsewhere, but a parameter's declared fixed wide width cannot. The index must be a
  provably compile-time-constant expression resolving to a zero-based integer from 0 through N−1;
  runtime-dependent values are invalid. `addc`'s lane-0 and lane-1 projections remain special
  source results, not an ordinary two-word group; lane 1 retains its separate live-CCR requirement.
  A static `lane` site must prove one interpretation on every reachable path: an ordinary wide-group
  word or an `addc` projection. Mixing them is invalid even if both yield a word at the selected
  index. Different `addc` executions may reach a site; lane 1 still requires live CCR state on every
  relevant path. CLIPS's `nth$` is one-based and returns `nil` for index zero; retaining that name
  with zero-based indexing would be misleading. Layer 0 `wide-value` constructs a fixed-width wide
  value from `(word <index> <expression>)` fields without first loading from memory. For example,
  `(wide-value (word 1 ?high) (word 0 ?low))` supplies the two lanes in reverse order.
  Its word-field count determines its width in words, not a separately chosen width. Currently
  only two, three, or four word fields are accepted for construction. Each word
  identifies its zero-based lane explicitly instead of acquiring a lane from its position in the
  constructor. With N supplied word fields, each lane from 0 through N−1 must be identified exactly
  once; the fields need not be written in numerical lane order. Any provably compile-time-constant
  expression may supply a lane index if it resolves to that integer lane, not only a literal.
  Runtime-dependent indices are invalid so the compiler can respect the register group's alignment
  and placement constraints. A resolved explicitly imported constant may supply a construction,
  `lane`, or `replace-lane` index when it resolves to the required lane; unresolved imports have
  no runtime fallback. Each word expression must yield a 32-bit integer or ordinal; it need
  not be compile-time constant. The expression's bits fill its lane without numeric conversion.
  Construction produces a 64-, 96-, or 128-bit ordinal according to the two, three, or four
  supplied fields; no signed interpretation is inferred from an integer-valued field.
  The compiler generates and executes the word expressions' runtime code in written field
  order, even for pure expressions and a field order of 0, 3, 1, 2; static lane indices emit
  no runtime code.
  The constructed value is usable wherever its ordinal source type and width are accepted,
  including compatible wide stores; its origin alone does not restrict a consumer. This does
  not assign an ordinal source type to every wide load or instruction result. Fixed-width wide
  values are distinct from general multifields: neither `?words` nor `$?words` converts a wide
  result into a multifield. Changing the variable spelling cannot satisfy a multifield-only
  consumer. Explicit wide-to-multifield and multifield-to-wide-ordinal conversions are deferred;
  other conversion directions remain open. Construction's lowering remains open; wider values may
  be added in a future extension. A proposed register-group list view with load/store-like element
  access is deferred and is not established by a wide-to-multifield conversion.
- Layer 0 uses `(replace-lane ?target <lane-index> <word-expression>)` to replace one selected word
  lane of an existing two-, three-, or four-word wide value held in a binding. It updates that
  binding's current wide value rather than producing a distinct wide value, retaining its width and
  the other lanes' word values. The operation yields the updated wide value, as `bind` yields its
  assigned value. The target directly names an existing wide-value binding, not an arbitrary
  wide-value expression or a new binding; the variable occurrence is a binding target rather than a
  use of its value. For now the target must be a body-local binding, including one visible from an
  enclosing body. A routine parameter holding a wide value of a supported width is eligible; the
  binding need not originate from `bind`. Replacing its lane changes the callee's parameter binding,
  not the caller's binding; the updated value may be returned and explicitly bound by the caller.
  Mutable globals are not targets until wide-global eligibility is settled. The operands are the
  binding target, lane index, then replacement word expression. The bound value may come from any
  producer, including a load or construction. An ordinary local may change width over time, but a
  parameter's declared fixed wide width cannot. Each static `replace-lane` site requires one
  provable supported width for the binding's value after the word expression and its nested effects
  finish, on every reachable path. Different possible widths at that update make the site invalid
  even if the chosen lane exists in all of them; separate sites with known widths remain valid.
  This does not require runtime width tracking or fix an ordinary local's width for its entire
  lifetime. For the site's proven width N, the index must be a zero-based integer from 0 through
  N−1, supplied by any provably compile-time-constant expression; runtime-dependent indices are
  invalid. The replacement word need not be constant. Evaluate it
  and its nested effects before updating the target binding. For example,
  `(replace-lane ?words 1 (lane 0 ?words))` reads lane 0 before lane 1 changes. Unlike construction,
  replacement selects only one lane. If the inner expression also updates the target binding, the
  outer update uses its then-current value, preserving inner changes to other lanes rather than
  restoring an earlier snapshot. This leaves `lane` read-only and does not prescribe physical
  register allocation or lowering.

Illustrative source, **not finalized type designators**. A documentation string is required
between each routine name and its result declaration, even when that string is `""`.
Result declarations use `(result <source-type-or-void> [<register-count>])`; parameters use bare
type designators after their variables. The address operands follow the
[effective-address draft](2026-12-05-lang0-mem-format-effective-address-arguments.md):
`abase` selects the current register-valued address, not the address of the variable's storage.

```lisp
(routine [first-two] "" (result <source-result-type>)
  ((?address <source-type>))
  (bind $?words (ldq (effective-address (abase ?address))))
  (addo (lane 0 ?words) (lane 1 ?words)))

(routine [copy-quad] "" (result <source-result-type> <register-count>)
  ((?source <source-type>) (?destination <source-type>))
  (stq (ldq (effective-address (abase ?source)))
       (effective-address (abase ?destination))))
```

The first example expresses one four-word load and two projections, not two additional loads. In the
second, the wide store takes the loaded value before the destination address, performs its effect,
and returns the loaded four-word value as the routine's result.

## Reserved and deferred features
- Bare `?` and `$?` retain their CLIPS-style wildcard meanings (one required field and zero or more
  fields, respectively), but generic pattern matching is not part of this low-level layer yet.
- `~`, `&`, and `|` are currently unused **connective constraints**, not ordinary infix
  computation. The tokenizer classifies them as NOT, AND, and OR constraint tokens; they could be
  given connective-constraint roles in a future lang0 design. This does not specify their placement,
  composition, or meaning in source, nor require a pattern layer. `[name]` instance-name tokens can
  name the entrance of a `progn` body or a branch-if's inline `(body ...)` arm; their other source
  roles follow the named-body draft or remain open.
- A future form may explicitly interpret a symbol as a label and obtain its address. Label lookup,
  special treatment of strings and symbols, compile-time type checks, runtime symbol resolution,
  register-width details beyond the bundle shape, and instruction sequences are deliberately
  deferred.
- Recognized tokens need not be accepted by this language: unsupported wildcards, currently unused
  connective constraints, or instance names in unsupported positions can be rejected until they gain
  defined roles.

## Open decisions for continued discussion
- Which routine, parameter, binding, and operation shapes should the modules after
  `cortex/tokenizer.clp` recognize or validate first? The tokenizer-first architecture is settled;
  the responsibilities of subsequent passes are not.
- Routines and any constructs accepting a body of expressions own lexical binding scopes. Which
  other heads are body-bearing remains open beyond `progn` and the branch-if-specific `body`; `bind`
  updates an existing outer name rather than shadowing it, and an explicit shadowing mechanism is
  deferred unless a use case requires one.
- How should Layer 0 `wide-value` lower to machine operations? Construction uses
  `(word <index> <expression>)` fields, with word-expression runtime code emitted and executed
  in written field order, independent of lane order, including for pure expressions. Its width is
  determined by the number of supplied word fields (currently two, three, or four); explicit
  zero-based indices covering each lane exactly once in any source order, any provably
  compile-time-constant expression supplying a constructor index, and ordinal-source-type and
  width compatibility for consumers are established. Single-lane replacement for those widths
  updates an existing wide-value binding rather than making a distinct wide value; it yields the
  updated wide value. Its single zero-based index obeys the constructor's compile-time-constant and
  in-range rules but does not have to cover all lanes. The established `replace-lane` form directly
  targets an existing body-local wide-value binding rather than a global or an arbitrary wide-value
  expression; `lane` itself only reads a word value. Constructor lowering, replacement lowering,
  and future wider widths remain open.
- How are the settled left-to-right effect dependencies represented during lowering, including
  possibly aliased memory operations? Which further forms are `void` rather than value-producing?
- `routine` and `extern-routine` are settled function heads; both require a documentation string
  immediately after the name, with `""` valid when no additional text is needed. Result
  declarations use `(result <source-type-or-void> [<register-count>])`, and fixed parameters
  use bare type designators after variable names with optional `ALIGNED` transport.
  All functions share the packed-by-default calling convention with that declared option.
  Specify type-designator grammar; the value-then-address store order is also settled.
- Layer 0 `global` declares source-file-unit bindings; `$?*name*` and `?*name*` denote the same
  binding, not direct register access or an implicit address. An explicit `import` names the
  exporting unit, while `address-of-global` explicitly obtains a mutable global's address.
  Other nonlocal declaration kinds, import alias syntax, path resolution, cross-unit identity and
  linkage mechanics, and any separate macro-expansion feature remain to be specified. The older
  `cortex/ideas.l0` variable conventions do not override these settled global rules.
- Which [operand uses](2026-12-03-lang0-contracts.md#1-binding-versus-operand) still need a separate
  selector? `abase` selects an address value inside an effective address, and `lane` selects a
  word value. Neither operation obtains the address of a variable's storage.
