# Lang0 explicit function result contracts — working design
Status: Agreed source-level direction for discussion; the routine-header order, result form,
bare parameter restriction, and external-declaration head are established. Type designators
and some declaration details remain open.
This design extends the
[lang0 contracts](2026-12-03-lang0-contracts.md) and
[structured-language draft](2026-12-02-i960-structured-language-design.md).

## Declared result and normal completion
Every function explicitly declares one source result type or `void`; the compiler derives its
fixed return-register footprint from that type. `VOID` and `void` are equivalent spellings of
the no-result type. The declaration is required even when the function's body is available, and
it is part of the contract exposed for a function whose body is unavailable. A missing result
declaration is a source error, not a request to infer the programmer's intent from final forms
or call sites.
The function-definition head is `routine`, immediately followed by its `[name]`. A required
documentation string literal follows the name before the mandatory
`(result <source-type-or-void> [<register-count>])` declaration and parameter list. An empty
string `""` explicitly says no additional documentation is needed; an omitted or non-string
documentation string is a source error. The count may be omitted for any result type:
`void`/`VOID` implies zero, and an admissible value type implies its fixed footprint. If
supplied, the count must match that footprint; writing a matching count is valid even though it
can be inferred. Each parameter has a bare source-type designator after its variable name,
as in `(?value <source-type>)`; there is no enclosing `(type ...)` restriction form.
A fixed parameter may add `ALIGNED` after its source type to select aligned argument
transport; a final typed `($?rest <32-bit-source-type>)` has no such modifier and permits
no later parameter. The header has no arbitrary register-layout declaration. A declaration
with no body uses `extern-routine` instead of `routine` and exposes the same header shape:
`[name]`, required documentation string, result, and parameters. It has no executable body; an
empty `routine` is not an external declaration. Type-designator spellings, remaining parameter-list
and external-declaration details, and other individual type-to-footprint assignments remain open.
The required external documentation string may differ from the corresponding `routine` string,
including when either is `""`; the difference alone is not a declaration or signature error.
A declared Boolean result uses one 32-bit return register (`g0`). Boolean `FALSE` has the 32-bit
encoding `0x00000000`, and `TRUE` has `0x00000001`, but Boolean remains distinct from an ordinal.
Declared 32-bit integer, 32-bit ordinal, and binary32 results each use `g0`; binary64
and 64-bit ordinal results use `g0`–`g1`; Intel 80-bit extended real and 96-bit ordinal
results use `g0`–`g2`; and 128-bit ordinal results use `g0`–`g3`.
These types remain distinct despite any shared footprint. If the final extended-real
result is in an i960 floating-point register, `movre` transfers its bits to `g0`–`g2`
before return. The upper 16 bits of `g2` are guaranteed zero on an extended-real
return; the remaining bit-to-register mapping and other lowering details remain open.
A declaration of `void` or `VOID` requires zero return registers. Each admissible value result
type determines exactly one footprint of one through four registers; an optional explicit count
must match it. A mismatch is a source error at the function declaration. Supplying a count
cannot make a result type without an established footprint admissible.
This fixed-mapping rule is described in the
[fixed result-footprint design](2026-12-18-lang0-fixed-result-footprint-design.md).

The existing final-form rule determines what each reachable normally completing path actually
produces. Validate that result against the declared type and its derived footprint: each `void`
normal completion must match a declared `void`/`VOID` and zero registers; each value-returning
normal completion must supply a value of the declared source type itself and exactly the inferred
register count. A different source type cannot satisfy the declaration by sharing its footprint
or through an implicit conversion; an explicit source view or conversion may yield the required
type. An empty body or final `discard` completes as `void`; a final store returns its input value.
A mismatch is a source error before execution, even if a caller ignores the result. See the
[exact body-result design](2026-12-18-lang0-exact-body-result-types-design.md).
A directly final bare integral literal may take a compatible concrete type and width from this
declaration instead of its ordinary word-width default while retaining its value-determined
ordinal or integer category; see the
[integral literal design](2026-12-18-lang0-integral-literal-result-typing-design.md).
A directly final bare floating-point literal instead keeps its ordinary 64-bit type.
The result declaration cannot change its width implicitly, including to the Intel 80-bit
extended-real format; a different declared type needs an explicit source choice yielding
that type, subject to the separate precision and conversion rules.
Paths that explicitly transfer and do not normally complete do not supply a result on that edge.
This does not add an early-return or breakout operation or change a selected deferred body's
explicit-exit requirement.

The fixed return registers remain the prefix of `g0`–`g3`. A caller uses the declared contract for
direct calls, including forward and recursive calls, and a callable function value preserves its
function's declared contract. The declaration is not an implicit conversion, a fabricated return
value, or permission to reinterpret bits when a result's type does not match. It does not change
the separate restrictions against returning EFA items or CCR-only results.

An explicitly obtained address of a mutable global with stable backing has a distinct address
source type and a fixed one-register, 32-bit return footprint. A function declaring this type
and footprint may return the address in `g0`; it remains valid for the originating unit
instance's program-execution lifetime and grants access to the shared binding, not a re-export
of the global's name. Sharing a register footprint with an ordinal does not equate their types
or provide a bitwise view in either direction. Layer 0 `(address-of-global ?*name*)` takes
a direct mutable global token, not an arbitrary expression. Its permissions and lowering
remain open; ordinary global references do not themselves yield address values.

## Boundaries
An `extern-routine` must expose the same source result type (or `void`) and footprint to its
callers as the function's definition; its documentation string need not match the definition's
documentation string. Across units, compare resolved canonical source-type identity and
per-fixed-parameter `ALIGNED` modifiers, not textual type spelling or equal register
footprints. A type alias is transparent: it names the same canonical source type rather
than establishing a new nominal type.
Different spellings that resolve to the same type may match; identical spelling resolving
to different types does not. Signature-bearing function types are structurally equivalent
when their resolved fixed parameter types and `ALIGNED` modifiers in order, presence
and element type of a final wildcard, argument transport, source result type (or `void`),
and fixed return footprint match. Parameter variable names do not distinguish the
types; argument transport follows the same packed-by-default convention with
per-fixed-parameter alignment for all functions. This equivalence concerns types,
not the identity of callable functions.
Alias declaration syntax, identity-resolution mechanics, and cross-unit linkage remain open.
At an indirect call with more than one possible callee, the existing requirement for one usable
site-specific result contract now requires the same declared source result type (or all `void`) and
the same fixed footprint for every possible retained callee, even if the result is ignored. See the
[indirect-call result design](2026-12-18-lang0-indirect-call-result-identity-design.md). The type
vocabulary, alias declaration and resolution mechanics, other literal typing, and return
representation beyond the existing register prefix remain open. The result form with its
optional count, bare parameter-restriction placement, and external-declaration head are
established; remaining declaration details are not.

Automatic compile-time evaluation of an eligible call still needs no separate **evaluation-intent**
annotation. That is distinct from the required result declaration on every function.
