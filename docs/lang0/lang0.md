# lang0 : a higher level wrapper around i960 assembly using CLIPS syntax

lang0 is my attempt to create an interactive/compiled language that makes it possible to write i960
assembly that maintains relationships between the instructions. Normally, assembly is one statement
after another that requires the programmer to keep track of what is going on in their head. lang0 is
designed to make that association trivial to understand. Using CLIPS/LISP syntax makes this very
easy to do.

It is not a LISP-like language because I find the concept of linked-lists as a core data structure
to be quite gross. I also want to be able to maintain the concepts of SYMBOLS and STRINGS having
special meaning within the language itself.

The [lang0 philosophy](philosophy.md) describes how source layout, local scope, and point-of-use
choices should make these relationships explicit. Its
[layered language design](philosophy.md#layered-language-design) establishes the instruction layer
above the CLIPS/C++ compiler/interpreter and requires each higher-layer construct to be expressible
through the layer below it. Programs may use several layers together; a missing lower-layer
capability must be resolved there rather than bypassed in the compiler/interpreter.

The current lang0 numerics specifications focus on the i960 floating-point formats:
IEEE 754 binary32 and binary64, and Intel 80-bit extended real. The separate decimal
arithmetic component of the Numerics architecture is outside this scope for now, not
permanently prohibited or restricted in the separate handwritten-assembly path; see
the [numerics notes](Numerics.md). Decimal source text for floating-point literals is
still supported: it rounds into the selected binary format under the existing
[numeric literal design](superpowers/specs/2026-12-18-lang0-integral-literal-result-typing-design.md).

## Missing specifications

This is a working inventory of design questions, not approved syntax or a change to contracts
already established in the drafts. The
[structured-language draft](superpowers/specs/2026-12-02-i960-structured-language-design.md),
[lang0 contracts](superpowers/specs/2026-12-03-lang0-contracts.md),
[effective-address draft](superpowers/specs/2026-12-05-lang0-mem-format-effective-address-arguments.md),
[CCR-state design](superpowers/specs/2026-12-03-lang0-ccr-state-reference-design.md),
[named-body draft](superpowers/specs/2026-12-09-lang0-named-body-entrances-design.md),
[typed-value view/conversion draft](superpowers/specs/2026-12-18-lang0-typed-value-views-and-conversions-design.md),
[explicit result-discard design](superpowers/specs/2026-12-18-lang0-explicit-result-discard-design.md),
[explicit function result design](superpowers/specs/2026-12-18-lang0-explicit-function-results-design.md),
[integral literal result design](superpowers/specs/2026-12-18-lang0-integral-literal-result-typing-design.md),
[global-variable design](superpowers/specs/2026-12-10-lang0-global-variables-design.md), and
[instruction and builtin reference](superpowers/specs/2026-12-10-lang0-instruction-and-builtin-reference.md)
record the current direction and its boundaries.

**Terminology:** A form's **head** is the initial symbol immediately after `(`, such as `progn` in
`(progn [name] ...)`, `body` in a branch-if's `(body [name] ...)` taken arm, or `routine` in
`(routine [name] ...)`. The optional name of `progn` or `body`, and the required function name
of `routine`, are separate from the head and appear immediately after it. A `routine` then
requires a documentation string before its result declaration. Name placement in other
body-bearing forms remains open.

### Language and control flow

1. **Value kinds and operand compatibility:** Define where words, constants, symbols, strings,
   Booleans, multifields, fixed-width lane groups, effective-address items, CCR references, and
   body/function references may be produced, bound, passed, and consumed. A higher-layer `if`
   requires an explicit Boolean expression: converting an ordinary numeric word treats zero as false
   and any nonzero number as true; machine instruction results do not become Boolean implicitly.
   `TRUE` and `FALSE` are reserved for values of a distinct Boolean type, not ordinary symbol
   values. Converting Boolean `FALSE` or `TRUE` to a numeric word also requires an explicit
   conversion, yielding 0 or 1, respectively, as a 32-bit ordinal regardless of the receiving
   context. Conversion uses `(convert <target-type> <value-expression>)`; the target-type
   spelling remains open. At runtime Boolean `FALSE` uses the 32-bit pattern `0x00000000` and
   Boolean `TRUE` uses `0x00000001`; these encodings do not make Boolean a numeric ordinal or
   remove the explicit-conversion requirement.
   Fixed-width lane groups are distinct from multifields: `?words` and `$?words` name the same
   binding, and neither spelling converts its current value. A multifield-only operand cannot accept
   a wide value just because its variable is spelled `$?words`; explicit wide-to-multifield and
   multifield-to-wide-ordinal conversions are both deferred. Layer 1 begins the higher-level
   descriptions of Boolean, symbol, and string types. Its binary `logical-and` and `logical-or`
   each take exactly two Boolean operands and short-circuit: evaluate the left operand first,
   skipping the right operand and its effects if the result is already known. Layer 1 also includes
   unary `logical-not` and direct Boolean equality `logical-equal`. Higher-layer `logical-all`
   and `logical-any` accept any positive number of Boolean operands and compose the respective
   binary operations while preserving left-to-right short-circuiting. With one operand, they
   evaluate it once and yield its Boolean value; zero operands are invalid at both layers.
   These operations are distinct from numeric bitwise operations. Whether the currently unused
   `~` connective-constraint token can denote Boolean negation is a later question; no role for
   `&` or `|` is assigned here.
   The exact layer of `logical-all` and `logical-any` remains open.

   An arithmetic operand position uses the current data value of `?x` directly, without a separate
   data selector; the value must still satisfy that operation's kind and width requirements.
   Address use, CCR dependencies, and lane selection retain their distinct explicit contracts.
   Other operand positions and any additional selectors remain open; see
   [binding versus operand](superpowers/specs/2026-12-03-lang0-contracts.md#1-binding-versus-operand).

   `(bit-view <target-type> <value-expression>)` names explicit, same-width bit-preserving
   reinterpretation; `(convert <target-type> <value-expression>)` instead computes a separate
   value without mutating the original binding. Equal-width integer and ordinal values, and
   binary64 and a 64-bit ordinal, may be viewed as each other's bits in either direction. A view
   of a 32-bit ordinal as binary32 or a 64-bit ordinal as binary64 preserves every pattern,
   including signaling NaNs, without quieting or raising floating invalid-operation behavior.
   Immediate `write-through` through a view of a mutable binding changes its bits
   without changing its original source type; through a binary32 view of a mutable
   ordinal binding it accepts every pattern and is not floating-point arithmetic.
   Target-first `(write-through (bit-view <target-type> <mutable-location>) <value-expression>)`
   yields the supplied value, not a readback. Target-type spellings, other viewable kinds, and
   remaining conversion-pair contracts remain open.

   Layer 0 `address-of-global` explicitly obtains a mutable global's address and produces a
   distinct address source type rather than an ordinal, although each has a one-register, 32-bit
   footprint. Ordinary integer and ordinal arithmetic rejects address operands. Two address
   values may be tested for equality by the location they identify, without ordinal conversion.
   Layer 0 `(address-equal <left> <right>)` yields an ordinary numeric 1/0 word, not a
   Boolean. Higher-layer Boolean use requires explicit conversion. Ordering and subtraction
   are unsupported for now. No designated null address exists. Bitwise views between
   address and ordinal in either direction are unsupported pending a further contract.
   Address subtraction would need its own layout, unit, and provenance rules;
   equality does not define physical address order.

2. **Results and `void`:** An empty eager `progn` is valid and normally completes as `void`, not an
   ordinary value or `FALSE`, whether named or anonymous. An empty branch-if `(body)` or
   `(body [name])` is invalid; every reachable path through a selected body must leave by explicit
   transfer, not by falling off its end. Classify the remaining forms by result kind and define
   value-required positions and results at control-flow joins other than an automatic taken-arm
   join. Preserve the established `if`-specific Boolean `FALSE` fallback rather than treating
   `FALSE` as the result of every `void` form. A routine whose final form is a store returns the
   store's input value; a final empty eager `(progn)` instead completes as `void`. The layer-0
   `(discard <value-expression>)` explicitly evaluates a value-producing form and completes as
   `void` without changing that form's result contract or suppressing its effects. As the final
   form it requests no routine return value, not an early return. Direct intentional discard
   suppresses that operand's unused-result warning but not independent never-read-binding warnings.
   A nonempty eager `progn` produces a value only on normal completion at its final form; no
   early value-completion operation is available now. A higher-layer `if` may yield different
   source types on different reachable paths, including its Boolean `FALSE` fallback. It is not
   rejected solely for that difference: each use must accept every value that can reach it.
   A function's normal completions must still match its declared result type and footprint.
3. **Named-body entry and re-entry:** Explicit transfers ordinarily target only the current active
   body or an active enclosing body. A directly named `b` may enter a visible, lexically later eager
   named `progn` **used only for effects** from an already selected branch-if body or from an
   ordinary effect-only eager sibling in the same parent. Its result cannot feed an enclosing
   expression or routine return. Intervening effects may be skipped on the transfer path; required
   bindings, CCR liveness, and value-used-body checks still apply. This does not grant variable-held
   forward exits, direct branch-if forward destinations, other inactive-body entries, or entry to
   an unselected deferred body. Re-entry starts target-body bindings fresh while enclosing bindings
   retain their values. Non-function body references cannot escape the scope owning the target name:
   an assignment or return that would carry one outside that scope is invalid even if no branch
   uses it. Other forward-entry shapes remain open; lexical visibility alone does not establish
   entry validity.
4. **Conditional branch fallthrough:** A branch-if's CCR operand precedes its one taken destination.
   On a false test it skips that destination and reaches the next sibling form in the ordered body.
   Successive branch-ifs therefore appear in execution order and must each identify a live CCR
   value; a branch-if produces neither a CCR value nor an ordinary value and cannot be used as an
   expression operand. Fallthrough may execute further effects or transfer elsewhere: it need not
   reach a selected arm's forward target. A selected deferred `(body ...)` has no automatic path to
   that continuation and must explicitly exit, for example with `b [after]` to a valid later eager
   named body used only for effects. A directly named taken destination, or a local variable proven
   before execution to name one fixed eligible active body on every reachable taken path, transfers
   to that entrance instead of selecting a deferred arm. A false test does not read a variable-held
   destination. `be` and `bne` are the established heads for equal- and not-equal-condition
   branch-ifs; both require an explicit `(cc ...)` operand and one taken destination.
   Other conditional-branch heads remain open. Genuinely runtime-selected
   non-function body targets are deferred, including their representation and
   lower-layer indirect-transfer contract.
5. **Functions and calls:** Function definitions use the `routine` head. A function's `[name]`
   immediately follows `routine`, then a mandatory string literal documents it before the
   `(result <source-type-or-void> [<register-count>])` declaration and parameter list. An empty
   string `""` is valid and explicitly states that no additional documentation is needed;
   omitting the string or placing it elsewhere in the header is a source error. The
   documentation string is header metadata, not a parameter or body form.
   The count is optional for every result type and, when omitted, is inferred from that type.
   `VOID` and `void` name the same no-result type. A supplied count must match the type's
   fixed footprint; neither spelling of `void` permits a nonzero count.
   Each parameter's single source-type restriction appears bare after its variable name,
   as in `(?value <source-type>)`, without an enclosing `(type ...)` form. A declaration
   without a body uses `extern-routine` with the same header shape and required string position,
   rather than an empty `routine`. Both strings must be present, but the `extern-routine` string
   may differ from the corresponding `routine` string without a declaration error, including
   when either one is `""`. Documentation text is not part of the function's call signature.
   A fixed parameter may add `ALIGNED` after its bare source type, as in
   `(?a LONG-ORDINAL ALIGNED)` (with the type spelling illustrative); omission selects packed
   placement. This is a transport modifier, not a new source type or a choice of arbitrary
   registers. It is not allowed on the final typed wildcard parameter. Even for a one-register
   parameter, `ALIGNED` does not combine subword arguments.
   `routine` and `extern-routine` must match on each fixed parameter's resolved source type
   and alignment modifier, including across translation units.
   Type-designator spellings and remaining declaration details are open.
   An `extern-routine` specifies the callable signature and transport but says nothing about
   its implementation or effects. Its name, documentation string, and types do not authorize
   replacing a call with an assumed value construction. A compiler may optimize using a
   verified actual body when available; a bodyless external declaration alone remains opaque.
   A future extension could specify explicit, verifiable behavioral guarantees for external
   declarations; none are part of the current declaration.
   Lang0 exposes one `call` operation for named and variable-held function targets:
   `(call [function] <arguments>...)` or `(call ?function <arguments>...)`. The target
   precedes the arguments and is evaluated and retained before any argument expression. If an
   argument rebinds `?function`, this call still invokes the retained function; later calls see
   the new binding. Callers do not choose between i960 `call` and `callx` in source. A call is
   distinct from a `b` to a body entrance. i960 `call` encodes a displacement relative to the
   current IP, so it is an option for a known function local to the translation unit when its target
   can be encoded. A static function name outside the unit instead requires i960 `callx`; cross-unit
   connection is deferred. A dynamic variable-held target uses `callx` with internally calculated
   effective addressing. A variable-held target may use direct `call` if its value, evaluated on
   every reaching path, identifies one locally encodable function; otherwise it uses `callx`.
   Argument effects cannot redirect this invocation. A function reference is not thereby a raw
   source-level address, nor does a call require a programmer-written EFA item. Each parameter
   receives its argument value in a fresh callee-local binding; rebinding that parameter changes
   no caller binding. This does not prevent explicit updates to shared globals or memory through
   a passed address. A routine or `extern-routine` may declare one final typed wildcard parameter,
   schematically `($?rest <32-bit-source-type>)`; another parameter after it is an error.
   Calls supply every fixed argument and then zero or more additional arguments of the
   wildcard's declared 32-bit type. A routine without this parameter requires exactly
   its fixed arguments. Each call argument expression supplies one value: `$?name` does
   not splice a multifield, and a wide value does not expand into word arguments.
   Passing a captured `$?rest` to a fixed multifield parameter sends a single two-word
   pointer/count descriptor, not copies of or separate arguments for its elements.
   Explicit argument expansion and other variadic element representations remain open.

   Fixed machine arguments use global registers `g0`–`g11` from `g0` in source order,
   without reordering. An unmarked parameter uses the next consecutive register (packed
   placement). A one-word or smaller fixed argument takes one register; subword arguments
   are not packed together. Two-, three-, and four-word fixed arguments take consecutive
   registers. Even bases for doubles and four-register-aligned bases for triples and quads
   are preferred for unmarked arguments, not required; an unaligned packed argument is valid
   but receives a performance warning. Marking a fixed parameter `ALIGNED` advances to the
   next even register for a double or next register divisible by four for a triple or quad.
   For widths `1, 3 ALIGNED, 1`, arguments use `g0`, `g4`–`g6`, and `g7`; `g1`–`g3`
   cannot be reused for later arguments but may be used internally when safe. Without the
   modifier the same widths use `g0`, `g1`–`g3`, and `g4`, with an alignment warning.
   If the next fixed argument cannot fit wholly within `g0`–`g11`, including after its
   required alignment, that entire argument and all later fixed arguments go into a block;
   any unused trailing register slots stay unused for arguments. Every variadic argument
   also goes into the block, even if registers remain free. The caller passes its
   16-byte-aligned base in `g12` and its used extent in `g13` as a count of 32-bit slots,
   including internal alignment padding but not unused storage beyond the final argument.
   With no block slots, `g13` is zero and `g12` is ignored. Spilled fixed arguments precede
   variadic words. Each narrow fixed argument occupies one 32-bit slot; wide arguments
   occupy consecutive slots. Unmarked fixed arguments add no padding; an `ALIGNED` double
   starts at an even slot offset from `g12`, and an `ALIGNED` triple or quad starts at an
   offset divisible by four. The callee derives the variadic count by subtracting its
   statically known padded fixed-block extent from `g13`. Crossing preferred memory
   alignment boundaries with an unmarked argument may cost performance but remains valid.
   Report fixed-argument spills at the call site; intentional variadic arguments alone
   do not trigger that diagnostic. All direct and indirect calls use the declared
   packed-or-aligned transport without a layout adapter. Runtime argument-expression
   code remains in written order; placement does not change left-to-right evaluation.

   A call with a known actual target and available body may be inlined or eliminated when the
   replacement preserves its source result type, evaluation order, required runtime operations,
   and observable effects. A routine that only constructs a 128-bit ordinal from four word
   parameters may reuse their `g0`–`g3` argument values as the `g0`–`g3` result lanes when
   already placed there. This does not promise a copy-free lowering in every context or permit
   such a substitution for a bodyless `extern-routine` on the strength of its signature alone.

   Argument transport is fixed by parameter widths, fixed-parameter alignment modifiers,
   an optional typed wildcard, and the common register-prefix/wildcard-block rule.
   An `extern-routine` exposes that contract when the body is unavailable, and a callable
   function value preserves it. An indirect call must have one known compatible transport
   contract across its possible callees before lowering; it cannot choose an alternate
   placement or install an adapter at runtime. Remaining compatibility-checking mechanics
   remain open.

   Source type grammar provides a signature-bearing type for first-class function values. Its
   signature records fixed parameter restrictions and alignment modifiers, optional wildcard
   element type, argument transport, declared source result type (or `void`), and fixed return
   footprint. These function types are structurally equivalent when their resolved
   fixed parameter types and alignment modifiers in order, presence and element type of
   a final wildcard, argument transport, source result type (or `void`), and return
   footprint match; parameter variable names do not distinguish types. Their spelling
   remains open.
   A first-class function value itself occupies one opaque 32-bit register, independently
   of its function's return footprint; its bits are not a source-visible raw code address.
   Its physical encoding and further lifetime rules remain open. A nested function
   reading parent locals is ineligible as a first-class value until a capture/lifetime
   contract exists; direct nested calls
   still use their implicit activation link.

   More generally, an indirect call requires one statically usable invocation contract across its
   possible retained callees: parameter count and restrictions, argument transport, source result
   type (or `void`), and fixed return-register footprint. Their declared parameter restrictions
   need not be identical if, on every reachable invocation, the actual retained callee accepts
   each argument value. The proof may exploit correlations between the retained callee and
   argument values; impossible combinations need not be accepted. A nonempty overlap of
   restrictions alone is insufficient. Each argument needs one representation usable at
   the call site, and the call uses one transport contract, including fixed register placement
   and wildcard-block slots, and one result contract. All possible retained callees
   must declare the same source result type (or all declare `void`) and identical
   fixed return-register footprints, even if the call's result is ignored. Equal
   footprints alone do not suffice, and a later view or conversion cannot repair
   different result types at this site. It cannot select a callee-specific
   conversion, adapter, or result interpretation at runtime. Failure to establish this
   common contract before lowering is a source error at the call site, not a runtime signature
   choice. Each callable value preserves its own declared signature; the common invocation contract
   is site-specific. **Open indirect-call questions:** Define accepted type kinds, proof
   mechanisms, and remaining compatibility details without imposing an impossible
   callee–argument cross-product. The site-specific rule above settles whether
   identical declared parameter restrictions are required; the
   [indirect-call result design](superpowers/specs/2026-12-18-lang0-indirect-call-result-identity-design.md)
   settles the result-type requirement.

   An unannotated local may be rebound to callable functions with incompatible signatures; their
   difference alone is not an error at either binding, even if the local is never called. Each
   indirect call site checks the possible callable values retained when its target is evaluated,
   across paths reaching that point. Later argument effects cannot change the retained target's
   declared signature, but must be accounted for when proving argument acceptance. Different sites
   may establish different common invocation contracts for the same local. If one such contract
   cannot be established at a site, that call is the source error, not the earlier rebinding.
   Declared parameter restrictions still apply to their bindings; this rule does not excuse
   independently invalid assignments.

   Each parameter explicitly declares its accepted type after its variable name instead of
   deriving it only from uses or call sites. A fixed-width wide-value restriction identifies
   the accepted width. The restriction is a bare source-type designator, not an enclosing
   `(type ...)` form; its accepted type vocabulary and type-designator grammar remain open. The
   callee-local parameter binding retains the declaration as an invariant: each later `bind`
   must satisfy its type and any fixed wide width, and `replace-lane` preserves that width.
   In the initial design, each parameter restriction admits exactly one source type. Future
   differentiation of functions by input argument types or return types remains open; no
   method overloading or multi-type parameter restriction is introduced now.

   For a function with an available body, warn at the parameter declaration if its incoming
   value is never read on any reachable path before overwrite or exit. A read on any reachable
   path before overwrite prevents that warning; a later read of a replacement value does not.
   Call arguments still evaluate. External declarations without bodies are exempt.

   Ordinary unannotated locals retain their existing width flexibility and use-site checks. A
   floating-point value is not implicitly treated as ordinal bits for bit-oriented use. The
   [typed-value view/conversion draft](superpowers/specs/2026-12-18-lang0-typed-value-views-and-conversions-design.md)
   details `bit-view`, `convert`, and `write-through`; their operand orders are settled, while
   type-designator spellings and other supported type kinds remain open.
   This does not introduce method overloading. Every function explicitly declares its source
   result type (or `void`) for functions with available bodies and external declarations alike.
   The compiler derives the fixed zero-to-four-register return footprint from the type, not from
   the function body. An omitted result declaration is a source error; final forms validate the
   declared type and derived footprint rather than infer them from the body. `VOID` and `void`
   are equivalent and require zero return registers. Each admissible value result type determines
   exactly one return-register footprint of one through four. An optional explicit count must
   match that mapping, not select a different representation for the type; a mismatch is a source
   error at the function declaration. A declared Boolean result has a one-register, 32-bit return
   footprint in `g0`; this does not make Boolean an ordinal despite the fixed 0/1 encoding.
   The distinct address type also fixes a one-register, 32-bit return footprint in `g0`; equal
   footprint does not make it an ordinal or a Boolean. A declared 32-bit integer, 32-bit ordinal,
   or binary32 result uses `g0`; a 64-bit ordinal or binary64 uses `g0`–`g1`; a 96-bit ordinal or
   Intel 80-bit extended real uses `g0`–`g2`; and a 128-bit ordinal uses `g0`–`g3`.
   When an extended-real final result is in an i960 FP register, `movre` transfers its bits
   into these return registers. The upper 16 bits of `g2` are guaranteed zero; remaining
   bit-placement and lowering details remain open. Every reachable normally completing path must
   match both the declared source type and footprint: a value path must produce the
   declared source type itself, not merely a different type with the same footprint.
   A value path cannot alternate with `void`.
   A mismatched normal completion is a source error in the function body even if its callers ignore
   the result; an explicit view or conversion in the source may supply the declared type.
   Return registers always use the prefix starting at `g0`: one uses `g0`, two use `g0`–`g1`,
   three use `g0`–`g2`, and four use `g0`–`g3`; `void` defines no returned register value. Saving
   data in the caller's stack frame does not replace this contract. Matching register counts
   alone do not make different source types compatible; callers cannot implicitly reinterpret
   returned bits. An indirect call with multiple possible callees requires the same declared
   source result type (or all `void`) and footprint. Ordinary bare integral literals default to
   a 32-bit word type: nonnegative values, including accepted `-0`, are ordinal and negative
   nonzero values are integer. Integral `-0` has value zero without a distinct negative zero. A bare
   integral literal directly final in a function can instead take a compatible type and width
   from its result declaration if its value is representable. This does not convert an already
   typed result or type a literal nested inside a final `bind` or store. Explicitly typed
   integral literals use `(integral-literal <source-type> <bare-integral-literal>)`, not a
   suffix, general ascription, or implicit conversion. Initially supported types have
   defined result footprints: 32-, 64-, 96-, and 128-bit ordinals and a 32-bit integer.
   The explicit wrapper may give a representable nonnegative literal a 32-bit integer
   type, as in `(integral-literal <32-bit-integer-type> 7)`; this does not change the
   ordinal default or category-preserving direct-final rule for bare literals.
   Concrete type-designator spellings and further types remain open. Floating-point
   literals are separately recognizable and ordinarily default to IEEE 754 binary64;
   explicitly selected 32-bit floating-point values use IEEE 754 binary32, and explicitly
   selected `extended real` uses the Intel 80-bit extended format.
   Even a directly final bare floating-point literal keeps its binary64 default rather than
   adopting its function's declared result width. For finite decimal text, the Layer 0 `float-format`
   form chooses binary32, binary64, or extended real before rounding; it is not a
   conversion of a binary64 literal. The same form directly selects a designated infinity or
   quiet-NaN symbol's source format, not by converting its binary64 default. Explicit binary64
   selection for either source kind yields the same value and source type as the bare default.
   The Layer 0 selector for Intel 80-bit extended real is `extended-real`, as in
   `(float-format extended-real 1.5)`.
   Higher-layer `binary32`, `binary64`, and `extended-real` wrappers select their
   respective formats before source rounding. `(binary32 1.5)` expands to
   `(float-format binary32 1.5)`, and `(extended-real 1.5)` expands to
   `(float-format extended-real 1.5)`. The `binary64` wrapper names the bare default
   format explicitly; its Layer 0 selector is `binary64`, as in
   `(float-format binary64 1.5)`. Exact higher-layer placement of the wrappers remains
   open. In every `float-format` use, the selector precedes the decimal literal or
   designated special-value symbol.
   Decimal floating-point literal text rounds directly to the nearest value in its selected
   format, breaking exact ties toward an even significand, independent of the runtime
   rounding mode; another format must not be double-rounded through binary64. Explicit
   runtime conversions between floating-point formats instead use the active i960 AC
   rounding mode at conversion time. Each directed format pair needs its own
   conversion contract. Finite binary32-to-binary64 conversion yields the exact numerical
   value, including for subnormals, without newly setting floating-status flags. Lang0
   enables i960 floating normalizing mode and all five floating-exception masks for this
   runtime conversion even if they were clear at program entry; machine lowering
   remains open. This does not approve all pairs or fix `convert` target-type
   spellings. Lang0 inherits the active AC rounding mode at program entry and preserves
   it when enabling floating normalizing mode and all five floating-exception masks;
   source-level control of rounding is deferred.
   A supported conversion of zero preserves its sign, and a supported conversion
   of infinity yields infinity with the same sign in the target format. Binary32-to-binary64
   conversion of a quiet NaN retains its 23 fraction bits at corresponding significance,
   appending 29 zero low-order fraction bits in binary64 and preserving its sign.
   A signaling NaN instead becomes quiet and sets the floating invalid-operation flag
   under the established mask rather than faulting. Its binary32 fraction bits are
   retained at corresponding significance, the destination quiet bit is set, 29 zero
   low-order bits are appended, and its sign is preserved. This conversion rule does
   not change the separate unspecified-sign rule for arithmetic NaN results.
   Other exceptional effects and other pairs' payload conversions remain open.
   Results, flags, and faults for finite runtime conversion overflow or
   nonzero-to-zero underflow are deferred; source-decimal errors do not determine
   them. The target-first `convert` form is established, but target-type spellings
   and other exceptional cases remain open.
   A finite decimal literal whose
   selected-format rounding would overflow to infinity is a source error, not
   an infinity or an implicitly widened value. An extended-real literal must be
   selected as such before rounding; a conversion cannot rescue an overflowing
   bare binary64 literal. A nonzero decimal rounding to a nonzero subnormal is
   valid without warning, even when rounding is inexact; rounding a nonzero decimal
   to zero in the selected format is a source error, while exact-zero decimal text
   remains valid in both the default and explicitly selected formats. Decimal
   floating-point `0.0` yields positive zero and `-0.0` yields negative zero
   in the selected format; exact-zero text retains its sign, unlike integral `-0`,
   which has no distinct signed-zero value.
   Explicit positive and negative infinity values are available for all three formats
   through designated source symbols rather than finite decimal overflow.
   `POSITIVE-INFINITY` and `NEGATIVE-INFINITY` are distinct bare symbols for the two
   binary64 infinities; neither requires negating the other. Bare `QUIET-NAN` and
   `QNAN` are equivalent names for the same designated binary64 quiet NaN. To select
   binary32 or extended real, use `float-format` with the selector before any of
   these symbols, as for finite decimals. The symbols construct only quiet NaNs,
   not signaling NaNs. They use the i960 standard quiet-NaN significand `1.1000...00`:
   binary32 fraction `0x400000`, binary64 fraction `0x8000000000000`, and Intel
   80-bit extended-real significand `0xc000000000000000` (including its explicit
   integer bit), with all-one exponents.
   Each source NaN has sign bit zero; these symbols assign no other quiet-NaN bit
   patterns. They denote floating-point values rather than ordinary symbol data.
   Separately, `ldconst` can materialize a compile-time-known typed binary32 or
   binary64 value, including a signaling NaN explicitly `bit-view`ed from a
   same-width ordinal pattern. It preserves the value's type and exact bits,
   including NaN sign and payload, without quieting it, converting numerically,
   or setting a floating exception flag. The symbols remain quiet-only; no
   signaling-NaN literal spelling, implicit ordinal interpretation, or
   extended-real bit-pattern construction follows from this rule. Machine
   lowering and target-type spelling remain open.
   Instruction-specific runtime results and flags beyond existing contracts, and other
   precision-conversion rules, remain open.
   Type vocabulary, other type-to-footprint assignments, alias declaration and resolution
   mechanics, and other literal typing remain open. Cross-unit function declarations
   compare resolved canonical source-type identity and per-fixed-parameter `ALIGNED`
   modifiers, not textual type spelling alone:
   different spellings of one resolved type may match, while identical text resolving to different
   types or equal register footprints alone do not suffice. A type alias is transparent
   to canonical source-type identity, not a new nominal type. Exact linkage and
   identity-resolution mechanics remain open. The
   [fixed result-footprint design](superpowers/specs/2026-12-18-lang0-fixed-result-footprint-design.md)
   details this mapping rule; the
   [exact body-result design](superpowers/specs/2026-12-18-lang0-exact-body-result-types-design.md)
   details normal completion. The
   [integral literal result design](superpowers/specs/2026-12-18-lang0-integral-literal-result-typing-design.md)
   details the direct-final exception. A direct call to a nested function accessing live parent
   locals uses an implicit activation link to that parent; no source operand supplies the link,
   and the call's explicit argument count and order stay unchanged. It requires the relevant
   parent activation to be live, does not create a first-class closure, and fixes no machine
   register or frame representation. Other activation and register-frame behavior,
   and the physical encoding and further lifetime rules for eligible first-class
   function values remain open.
   An otherwise resolvable call with known arguments needs no separate evaluation-intent
   annotation to be evaluated at compile time; the function's result declaration remains
   mandatory. Its reached path must be fully evaluable without runtime-mandatory operations or
   observable runtime effects. An explicit evaluation-intent annotation and other features may
   be designed later, separately from this automatic rule. Provisionally, a call with some known
   and some runtime-dependent arguments specializes its eligible known work at the call site,
   leaving the rest for runtime. Revisit this direction after the remaining call semantics are
   documented; it may change then.
6. **Names across scopes and units:** Duplicate body names within one immediate parent or along an
   enclosing lexical scope chain are rejected, including nested shadowing; the same body name may be
   reused in non-overlapping lexical scopes. Tagged body names resolve throughout their parent scope
   without forward declarations, including before their bodies appear in source. The lifetime/extent
   of the translation-unit scope for top-level named bodies is deferred, not settled by lexical name
   resolution. The
   [global-variable design](superpowers/specs/2026-12-10-lang0-global-variables-design.md)
   identifies each source file as a translation unit. Layer 0 `global` is the translation-unit
   declaration head: an optional `export` immediately follows `global`, then `constant` or
   `mutable` precedes the source type, which precedes the binding name. An unmarked global
   stays private. Each declaration supplies a compile-time initializer of the declared type. Mutable
   global updates preserve the declared type; neither initialization nor update inserts an
   implicit view or conversion. All defined fixed-width values are eligible when their global
   representation and lifetime are established, subject to existing exclusions for transient
   machine items.
   Each source-file unit has one instance per program execution for now, not per body entry;
   remaining declaration grammar, typed-cell creation and startup mechanics, physical
   placement, and cross-unit linkage remain open. `export` belongs to the Layer 0 global
   declaration, not a separate unit-level form. Another unit declares an `import` at
   translation-unit level to refer to an export. The initial unaliased form is
   `(import (from "shared.l0") mutable <source-type> ?*name*)`: the quoted source-file
   path identifies the exporting unit explicitly, rather than searching by global name.
   Imports permit a local alias and explicitly state the source type and `constant` or
   `mutable` status, both of which must match the export. Two imports introducing the
   same local global name are an error even if they name the same export; no implicit
   deduplication occurs. Path resolution, alias syntax, other import operands, and
   cross-unit type-identity mechanics remain open. Revisit path-based unit naming if it
   causes problems or excessive wordiness.
   An imported global's local name, aliased or unchanged, cannot collide with a same-unit `global`
   declaration; neither shadows the other.
   `bind` may update an explicitly imported mutable global, subject to its declared type, and
   updates the exporting unit's shared binding rather than a copy. A global initializer may use
   same-unit constant globals but may not depend on imported constants for now, even if their
   values are known; cross-unit initializer dependencies remain a separate future design.

   An initializer may use an explicit bitwise view of a compile-time-known value if the
   view's result matches the declared type, without making imported constants eligible.
   Immediate write-through through a view of an imported mutable global likewise updates
   the shared exporter binding without address-of-global or stable addressable backing.
   Importers cannot re-export an imported global for now; re-export through an intermediate
   unit is a required future abstraction feature, so downstream users need not know the
   originating unit.

   Remaining import alias syntax and cross-unit body/function naming remain open. The initial
   global contract assumes single-threaded access; concurrent behavior needs a separate design.
   Layer 0 typed persistent cells have fixed source types and program-execution identity;
   ordinary mutable global reads and `bind` updates use Layer 0
   `(read-cell <cell-identifier>)` and `(write-cell <cell-identifier> <value-expression>)`,
   not raw storage operations. The identifier directly names a logical typed cell,
   not an arbitrary expression or first-class cell reference. A global binding name
   may identify that cell. `write-cell` checks the value against the cell's fixed type,
   updates it, and yields the value written; it is distinct from `bind`.
   Cell creation, initialization, further effects, and lowering remain open.
   Layer 0 `(address-of-global ?*name*)` takes a direct mutable global-variable token, not an
   arbitrary expression; taking its address requires stable addressable backing throughout that
   unit instance. Constants are not eligible. An imported mutable global is eligible when its
   exporting unit provides stable addressable backing; its address identifies the same binding,
   not an imported copy. Its remaining permissions and cross-unit lowering remain open. A
   source-level machine store through this address cannot update that global for now, even when
   its value matches the global's declared type; use typed-cell operations instead. The operation
   yields a distinct address-typed result with a fixed one-register, 32-bit footprint. A function
   declaring that type and footprint may return it in `g0`. It remains valid for the originating
   unit instance's program-execution lifetime and exposes shared binding access, not the global's
   name. The result may directly supply EFA `abase` without `ldconst`, but cannot supply EFA
   `index`, whose contribution is a scaled numeric offset.
   The global type vocabulary, remaining declaration grammar, and address lowering remain open.
   This design does not support runtime-computed initializers. Wide values' global representation
   and lifetime are deferred, not granted merely by their fixed width.

### Machine-facing semantics

The compiler's register allocator never assigns `g14`, `fp`, `rip`, `pfp`, or `sp` to ordinary
values or temporaries. This never-allocated set is exactly the set accessible through the
[`get-register` and `set-register` builtins](BuiltinOperators.md#direct-register-manipulators);
their explicit uses and the registers' hardware roles are not allocator assignments. The rule
does not change the `g0`–`g11` fixed-argument prefix, `g12`/`g13` wildcard
transport, or `g0`–`g3` result convention.

7. **Per-instruction lang0 contracts:** For each supported i960 instruction or builtin, specify
   source operands, legal literal/register forms, result kind, CCR effects, control-flow edges,
   faults, and architecture-level availability. The current instruction reference is only a partial
   catalog.
8. **Constants, symbols, and relocations:** Define the remaining compile-time eligibility rules,
   the full `ldconst` constant domain and lowering contract, symbol/address resolution,
   relocations, and the lowering of Layer 0 `address-of-global` for mutable globals. Address-of
   for other variable storage remains open. The established MEM effective-address modes and field
   ranges do not settle these questions. Numeric-address extraction from an EFA item is deferred:
   the item describes the calculation for a consuming instruction, not an address-valued result,
   and an `ip` base remains relative to each consuming instruction. The direction is staged
   evaluation: evaluate eligible known portions of ordinary expressions at compile time, leaving
   unresolved portions for runtime. This does not remove reached explicit Layer 0 instructions
   or EFA `abase`/`index` runtime computations, even with known inputs. Positions requiring
   compile-time constants still have no runtime fallback. User-defined calls are evaluated
   automatically when their arguments are known and their reached path uses only an
   explicitly defined set of compile-time-safe operations and has a determined result.
   Known inputs alone do not make every operation eligible. Otherwise ordinary calls retain
   runtime work, while static-only positions
   remain invalid if unresolved. Partial call-site specialization is a provisional direction under
   item 5, not a settled call or lowering contract. The detailed eligibility and effect contract
   remains open.

   Outside global initializers, an explicitly imported constant may supply `ldconst` when
   resolved before execution, or an encoded EFA `offset` or `displacement` when resolved
   before encoding, subject to the field's range and one-encoding-per-site proof. None
   of these positions has a runtime fallback for an unresolved import.
   EFA `index` scale instead remains a required written literal: only 1, 2, 4, 8,
   or 16. Even a provably constant expression or imported constant cannot supply it.
9. **Wide-value construction and machine value rules:** Layer 0 `wide-value` constructs a fixed-width
    wide value from `(word <index> <expression>)` fields without first loading it; any consumer
    accepting its ordinal source type and width, including a compatible wide store, may use it
    regardless of origin. The field count determines the value's width in words. Only two, three,
    or four fields are accepted now; wider widths remain future work. Each field names its
    zero-based lane explicitly, not by position. For N fields, indices must cover 0 through
    N−1 exactly once, in any source order. Any provably compile-time-constant expression may supply
    an index when it resolves to the required integer; runtime-dependent indices are invalid to
    respect wide-register alignment. An explicitly imported constant is eligible for construction,
    ordinary `lane`, or `replace-lane` indices when resolved to the required integer before the
    static proof; unresolved imports have no runtime fallback. Supplied word expressions need not
    be compile-time constants. The compiler generates and executes their runtime code in written
    field order, even for pure expressions and an index order such as 0, 3, 1, 2; indices need no
    runtime computation. Each word expression must yield a 32-bit integer or ordinal; its bits
    fill the specified lane without numeric conversion. A constructor with N fields produces an
    N × 32-bit ordinal: 64, 96, or 128 bits for two, three, or four fields. This result has a
    definite ordinal source type, not one inferred from the fields or assigned to all wide
    instruction results. Constructor lowering remains open. Ordinary read-only `lane` accepts a
    wide-value expression, not just a binding. At each static read site, its evaluated operand must
    have one provable supported width N on every reachable path, after its nested effects. Multiple
    possible widths at that read are invalid even if the index fits each; ordinary locals may change
    widths elsewhere, but a parameter declared with a fixed wide width cannot. Its index must be a
    provably compile-time-constant expression resolving to an integer from 0 through N−1, not a
    runtime-dependent value. The special lane-0 and lane-1 projections of `addc` and `subc` remain
    distinct from a two-word wide group. Both operations' lane 0 selects a destination word; lane 1
    selects an unmaterialized CCR value, so `(cc (lane 1 ?step))` is valid while `(cc ?step)` is not.
    Each static `lane` site must prove one interpretation on reachable paths: ordinary wide-group
    selection or an `addc`/`subc` projection. Mixing them is invalid even where both have the chosen
    index: their lane-1 result kinds differ. Different `addc`/`subc` executions remain possible;
    lane 1 requires live CCR on each relevant path. The established replacement form is
    `(replace-lane ?target <lane-index> <word-expression>)`. It selects one lane of an existing
    two-, three-, or four-word wide value held in a binding. It updates that binding's current wide
    value, preserving its width and other lanes rather than producing a distinct wide value, and
    yields the updated wide value. An ordinary local's width may change over time; a parameter's
    declared fixed wide width cannot. Each static `replace-lane` site still requires one provable
    supported width on every reachable path after the word expression and its nested effects finish.
    Multiple possible widths at that update invalidate the site even when its index fits all of
    them; separate sites with known widths remain valid. This does not require runtime width
    tracking. For the proven width N, replacement selects one zero-based lane from 0 through N−1
    using a provably compile-time-constant expression, not a runtime-dependent index; the
    replacement word need not be constant. Unlike construction, replacement need not cover every
    lane. Its target directly names an existing wide-value binding, not an arbitrary wide-value
    expression or a newly introduced binding. For now, only body-local bindings are valid targets,
    including visible enclosing-body bindings and routine parameters holding supported-width wide
    values; a mutable global is not a valid target. Routine parameters need not have been introduced
    by `bind`. Replacing a routine parameter's lane changes only the callee's binding; the caller
    may explicitly bind a returned updated value. The replacement word expression and its nested
    effects complete before the target is updated; reads of that binding in the expression precede
    this update. If the expression also updates that binding, the outer replacement applies to its
    post-expression value. This retains nested changes to other lanes rather than restoring an
    earlier snapshot. `lane` remains a read-only projection. Wide values are not multifields, and
    switching between `?name` and `$?name` does not convert either kind of value. Explicit
    wide-to-multifield and multifield-to-wide-ordinal conversions are deferred; other conversion
    directions and contracts, replacement lowering, and exact alignment and register-group
    constraints remain open.
10. **Complete CCR and fault behavior:** Finish instruction-specific CCR producer/consumer rules,
    conditional-consumer behavior, carry initialization, and state at control-flow merges. Specify
    other instruction-specific condition-code effects; `lane 1` does not materialize
    AC.cc. `(read-cc (cc <CCR-value>))` requires an explicit selection of a live
    CCR-valued expression, which need not be a named binding. A raw CCR expression or ambient
    AC.cc is not an operand. The operation preserves live AC.cc for subsequent consumers and
    yields a 32-bit ordinal through `modac 0, 0, <temp>` followed by
    `and 7, <temp>, <result>`, isolating AC.cc bits 0–2, not a Boolean
    or CCR-bits type.

    Materialization physically reads AC.cc but does not satisfy a CCR-only producer's required
    meaningful condition-code use, even if its ordinal is read or returned. A compare used only
    for materialization is invalid; a conditional test (including test-if) or carry-dependent
    use qualifies. After a fault return, a pre-fault CCR reference remains live only
    on a resumed path proven to restore its saved CCR state with no intervening CCR
    writer before its next use.

    Layer 0 `classr` accepts binary32 or extended real, and `classrl` accepts binary64
    or extended real. Each evaluates one operand once and directly returns a 32-bit
    ordinal with its four-bit AC arithmetic status in bits 3–0, with bits 31–4 zero.
    For extended real, either instruction must use an FP register rather than
    interpreting the value as binary32 or binary64 in GPRs; bit-preserving `movre`
    can transfer a three-register extended-real value into that FP register.
    The [numerics notes](Numerics.md) describe the zero-mask `modac 0, 0, <temp>`
    read and subsequent `extract` of AC bits 6–3; the read must follow the
    classification instruction before another arithmetic-status writer. Its ordinary,
    stable result is not a live arithmetic-status or CCR dependency. It may be bound
    or returned after later AC changes; `read-cc` still extracts only AC.cc.
    As the [i960MC manual](../manuals/i960/271081-001_80960MC_Programmers_Reference_Manual_Jul88.pdf)
    specifies, the four-bit field in AC bits 6–3 is `sXYZ`: bit 6 carries the
    operand sign, and bits 5–3 carry the class code. Its table assigns codes
    `000`–`110` but not `111`. The low ordinal bit positions represent the
    sign and class as `sXYZ`; no meaning is assigned to the unlisted class code.
    Neither operation implicitly converts operand formats or supplies a Boolean.
    The i960MC instruction reference says neither classification instruction raises
    a floating-point exception; general standard faults remain a separate matter.
11. **Observable effects and explicit operations:** Each reached load and store executes even if
    its result is unused, because its address might refer to memory-mapped I/O; loads wait for their
    bus value. Warn at the load site when its result is ignored without a direct `discard`. If its
    result is bound to a local but that assigned value is never read on any reachable path before
    overwrite or scope exit, warn at `bind` instead, even if a later value of the variable is read
    or `bind`'s result is consumed. Neither warning eliminates the load or its address effects.
    Explicit register-only arithmetic instructions also remain emitted despite unused outputs;
    warn at that source site when no output or other required effect is used unless `discard`
    directly acknowledges the unused result. Apply the same unread-local warning to their bound
    results without eliminating the arithmetic or its operand effects. A standalone store does not
    warn merely because its returned input value is ignored, but warn at a local `bind` if its
    assigned store result is never read before overwrite or scope exit on any reachable path. This
    remains a binding warning even when `bind`'s result is consumed. A store that is itself a
    routine's final form still returns its input value, not a readback, without a warning; a final
    `discard` of it instead completes as `void`. Extend the same never-read-local warning to
    every ordinary value assigned by a local `bind`, including literals and call results: a read
    on any reachable path before overwrite or scope exit prevents that assignment's warning.
    Consuming or discarding `bind`'s yielded result does not read the binding. This does not
    warn on global updates, remove effects, or replace the distinct CCR-only and EFA diagnostics.
    Materializing a CCR pattern alone is not a meaningful CCR-only use.
    Identify remaining device, atomic/synchronization, faulting, and assembly effects and how
    potentially aliased operations constrain reordering. Left-to-right source evaluation is
    established; this does not assume generic load/store faults.

### Execution and reference consistency

12. **Compiled/interpreted and assembly boundaries:** Define semantic-pass responsibilities after
    the required tokenizer, validation before effects occur, structured assembly builtins versus
    handwritten assembly, and any inline assembly effect/clobber rules. The proposed
    [on-device interactive environment](superpowers/specs/2026-12-02-i960-structured-language-design.md#interactive-target),
    including its assembler and loader, needs a separate architecture contract.

    Assembly that calls a lang0 routine or supplies a callable routine body follows its
    declared packed-or-`ALIGNED` `g0`–`g11` fixed-argument placement, `g12` wildcard-block
    pointer and `g13` used-slot extent including internal alignment padding, and declared
    `g0`–`g3` return prefix. A final typed variadic parameter receives the tail after
    the statically known padded fixed portion. There is no assembly-only alternate layout
    or automatic calling-convention adapter. General register preservation, inline
    assembly effects, and the implicit activation link for nested functions remain
    separate questions.

    Compiled and interpreted lang0 execution ensure i960 AC floating normalizing mode
    (bit 29) and all five floating-exception masks (bits 24–28) are enabled whenever
    a lang0 floating-point operation runs, including supported runtime format
    conversions, regardless of their settings at program entry. Enabling them
    preserves the inherited AC rounding mode (bits 30–31) and does not clear
    sticky floating flags (bits 16–20). Masked invalid operation, zero divide,
    overflow, underflow, and inexact conditions follow the hardware's masked path
    without invoking a floating-point fault handler. Exact denormalization under
    the underflow mask does not signal underflow; inexact denormalization can set
    both the underflow and inexact flags. Denormal operands do not cause
    reserved-encoding faults solely because normalizing mode was clear, but an
    invalid extended-real encoding can still cause an unmaskable
    floating-reserved-encoding fault. Standard faults also remain possible. No
    lang0 handler, guaranteed resumption, source-level mask control, or flag-clearing
    operation is specified; AC setup mechanics and instruction-specific results
    outside existing contracts remain open. See the [numerics notes](Numerics.md).

    In particular, lang0 keeps the i960 floating invalid-operation mask (AC bit 26)
    enabled for floating-point arithmetic. When an arithmetic floating-point
    instruction encounters a signaling NaN operand, the masked operation quiets it
    and sets the floating invalid-operation flag. When it produces a floating-point
    result, a quiet NaN result is stored in its destination. Loading, storing, or merely
    holding a signaling NaN does not itself perform this conversion; quiet-only source
    NaNs do not exclude signaling NaNs encountered at runtime. Compiled and
    interpreted execution must honor this operation-time rule. Floating-point
    comparisons are outside this arithmetic rule; their signaling-NaN flag and
    result behavior are deferred to instruction-specific contracts; maskable
    floating exceptions do not enter a handler. Other invalid-operation causes
    and operation-specific floating-point results remain open. For arithmetic
    operations producing a floating-point NaN result, follow the i960 quiet-NaN
    result rules rather than canonicalizing to a source-symbol NaN:
    one NaN source propagates with its fraction retained, zero-extended, or truncated to
    destination width; with two NaN sources, take the quieted fraction of the source with the
    greatest fraction field and adjust it to destination width. A quiet NaN produced without
    a NaN operand uses the i960 standard `1.1000...00` significand. The sign bit of an
    arithmetic NaN result is unspecified by lang0, with no guarantee of zero or preservation
    of an operand's sign; designated source NaNs still have sign bit zero. When two NaN
    operands have equal fraction fields, source selection is unspecified by lang0:
    either may supply the quieted, width-adjusted result, with no operand-order
    tie-break. Instructions without floating results and operation-specific NaN causes
    remain open; see the
    [numeric literal design](superpowers/specs/2026-12-18-lang0-integral-literal-result-typing-design.md#runtime-signaling-nan-boundary).

### Grammar and layer assignment

13. **Canonical source grammar and layer assignment:** `progn` is the established layer-0 head for an
    eager ordered body, with or without a source-visible name. `body` is the established head
    specifically for a branch-if's inline deferred taken body, not a general deferred-body form.
    Their optional `[name]` follows the head immediately. Functions use `routine [name]`
    followed immediately by a required documentation string (possibly `""`), then mandatory
    `(result <source-type-or-void> [<register-count>])` before typed parameters. A fixed
    parameter may opt into aligned transport with `ALIGNED` after its source type; no
    arbitrary register layout is declared. `extern-routine` uses the same header without a
    body. The count may be omitted for any result type and is then inferred from the type;
    `VOID` and `void` are equivalent. Finalize type designators, names in other body-bearing
    forms, conditional heads other than equal-condition `be` and not-equal-condition `bne`,
    remaining operand positions, and which scanner tokens are valid in each position.
    Assign the remaining constructs to language layers and identify the lower-layer
    capabilities they need; other example heads and
    selectors remain provisional. A general lazy ordered-body form is a possible future design,
    not established by the branch-if-specific `body` head.

## Resolved reference errata

The [i960 format notes](../i960/InstructionFormats.md) now give the 12-bit MEMA offset range as
0–4095; the
[80960MC manual](../manuals/i960/271081-001_80960MC_Programmers_Reference_Manual_Jul88.pdf) prints
4096 on p. B-5, but that value is not encodable. The
[i960 instruction list](../i960/InstructionList.md) now marks `cmpr`/`cmprl` and the adjacent
`cmpor`/`cmporl` as condition-code producers, as stated in the same manual (pp. 17-38 and 17-40).
Their full lang0 operand, result, and fault contracts remain open under item 7.

## Layered specification focus

The layer boundary is now established: **layer 0** includes binding, explicit result discard,
ordered bodies and their scopes, named body entrances, explicit branches, and the instruction-facing
operations they compose. **Layer 1** begins the descriptions of higher-level types such as Boolean,
symbol, and string, with binary short-circuit `logical-and` and `logical-or`, unary `logical-not`,
and Boolean `logical-equal`. Positive-arity `logical-all` and `logical-any` above Layer 1 compose
the respective binary operations. Other higher-layer constructs, including `if` and functions,
use lower-layer contracts; their exact layer placement remains open. The CLIPS/C++
compiler/interpreter sits below layer 0; implementation details do not supply missing
source-language semantics. This assigns a home to the primitives without settling the
remaining spellings or behavior.

The missing specifications above cut across layers, so split them by what a higher construct
actually needs:

- **Layer 0, needed first:** Establish the minimal shared value/result and `void` rules (items 1–2),
  binding (item 1) and body composition (item 13), plus named-body entry, re-entry, and branch
  continuation rules (items 3–4). Specify the necessary instruction effects and CCR dependencies
  (items 7, 10–11) for the chosen control-flow examples. The effective-address rules already
  provide a substantial starting point for MEM operands (item 8).
- **Layer 1 and other higher layers, dependent on that core:** Specify Boolean, symbol, and string
  type behavior at Layer 1, including Boolean short-circuiting, without treating numeric bitwise
  operations as Boolean operations. Define `if` in terms of lower-layer conditional control flow,
  preserving its existing `FALSE` and scope contracts (items 1–2, 4). Define functions only once
  layer 0 has sufficient entry, call/return, argument, result, and state mechanisms; do not treat a
  branch to a body as a call (items 5–6). The full inventory of i960 instructions, wide-value
  constructors, and unrelated nonlocal features need not be settled before exploring these
  dependencies (items 6–9).
- **Compiler/interpreter and reference work:** Defer internal pass architecture and the on-device
  assembler/loader (item 12), while stating source-visible requirements of both execution modes at
  layer 0. The two previously noted i960 reference discrepancies are resolved; instruction-specific
  lang0 contracts remain open under item 7.

**Recent decisions and deferred question:** Variable-held `(b ?destination)` and branch-if
destinations share a
[single-target proof](superpowers/specs/2026-12-09-lang0-named-body-entrances-design.md#working-source-shape):
before execution, each static transferring branch site must have one and the same eligible active
body on every reachable transfer path. A branch-if does not read its destination on a false path:
it skips that target and continues to the next sibling form, without producing a CCR result
([branch-if fallthrough](superpowers/specs/2026-12-03-lang0-ccr-state-reference-design.md#branch-if-fallthrough-sequences));
a true edge to a named or variable-held destination transfers as `b` would. A selected inline
`(body ...)` instead requires an explicit exit. A directly named `b` from such an arm or from an
ordinary effect-only eager sibling has the bounded forward-entry permission to a later eager
named `progn` used only for effects; branch-if and variable-held branches do not. This does not
require dynamic re-encoding of an i960 branch or settle body-address representation for genuinely
runtime-selected non-function body targets, which remain deferred.
[Each re-entry starts fresh for target-body bindings](superpowers/specs/2026-12-09-lang0-named-body-entrances-design.md#fresh-body-local-bindings-on-entry),
while enclosing bindings keep their current values and
[CCR references remain path-sensitive](superpowers/specs/2026-12-03-lang0-ccr-state-reference-design.md#ccr-references-at-named-body-entrances).
An escaping taken edge from a value-used body is invalid, but a **self-back-edge within that same
value-used eager `progn`** is permitted: the transfer itself supplies no value. Reaching the bottom
after re-entry is the `progn`'s normal exit; the final form determines its result. An early
completion with a result needs a separate breakout mechanism, not `b`. Separately,
[test-if materializes one condition as a 1/0 word](superpowers/specs/2026-12-03-lang0-ccr-state-reference-design.md#compare-producers-and-conditional-consumers)
and does not forward a CCR-valued result; a later consumer must name the original CCR value while
live. It neither extracts the CCR bits nor directly supplies a Boolean. An explicit
numeric-to-Boolean conversion makes its zero result false and its nonzero result true for a
higher-layer `if`. A separate explicit conversion maps Boolean `FALSE` to 0 and Boolean `TRUE`
to 1 as a 32-bit ordinal, regardless of the receiving context.


## Addons that need to be formatted into the document at large

In layer0, the idea that there are _builtin-operations_ that are understood by the compiler to be instruction sequences underneath (or whatever we desire).
These [builtin operations](BuiltinOperators.md) are found in a separate document.
