# Lang0 contracts to settle
Status: Working reference for the language-design discussion; unresolved items are not approved syntax. See [the discussion draft](2026-12-02-i960-structured-language-design.md) for context.

## Parsing baseline
`cortex/tokenizer.clp` is the first pass. Later modules must classify forms by head and context; operation arity alone cannot distinguish an operation, a binding, a body-bearing form, and a store.

## 1. Binding versus operand
**Direction established:** A variable occurrence has a role determined by its enclosing form: the target in `(bind ?x ...)` is a **binding** occurrence, which defines or updates `?x`; an occurrence of `?x` as an expression operand is a **use** of its current value. The token itself does not distinguish the two roles. `bind` changes the nearest visible variable's value, or introduces the name in the nearest body-bearing scope if it is not already visible. The compiler may describe that current value as data, an address, or a group of lanes while generating code; this description need not exist at runtime or remain the same after another `bind`. Low-level source explicitly selects the address, data, or lane it needs rather than relying on inference.

**Direction established:** Selecting a lane of a wide value yields that word's value, not an updatable view or an alias that can be written through. This does not require a physical register copy. A future extension may construct a wide value directly from individual words, without first performing a wide load.

**Still to settle:** Other selector spellings, how an address held by a variable differs from the address of any storage used for that variable, and the syntax and behavior of future wide-value constructors or word-replacement operations.

## 2. Observable order
**Direction established:** Observable effects of body forms and child expressions occur in source order, left-to-right, including effects nested inside operands. The rule applies recursively: a child expression's effects occur before proceeding to the next child and before the enclosing operation's own effect. An interpreter and a native compiler must agree. This is a semantic ordering rule, not a required i960 instruction schedule; the compiler may rearrange pure computations without changing the observable effect order.

**Still to settle:** Which operations are observable in detail (including memory and device accesses), and how the compiler represents the necessary dependencies when addresses may alias.

## 3. Results of forms
**Direction established:** `bind` yields the value it assigns, so it can participate in an enclosing expression. Single-word and wide stores perform their memory effect and yield the value supplied to them, allowing the value chain to continue or a routine to return that value when a store is its final form. This result is the input value, not a readback or guarantee about a later load. An `if` owns a lexical scope covering its condition and both branch bodies: a name first bound in the condition is visible to either branch but not after the `if` ends. Binding an already visible outer name updates that outer variable, which remains visible afterward. A routine returns the value of its final form when that form produces a value; if its final form is `void` or its body is empty, it has no return value. `FALSE` remains an ordinary symbol, not a general fallback for missing routine results or `void` forms.

**Direction established:** A `void` form may stand alone in a body for its effect, but it is invalid in a value-required position such as a `bind` right-hand side, an arithmetic operand, or an `if` condition. The post-tokenizer semantic passes can check this value-versus-void distinction without imposing a full type system; interpreted and compiled lang0 must agree. Following CLIPS, an `if` with no `else` produces the symbol `FALSE` when its condition is false. If a selected branch's final form is `void`, its effect still occurs and the `if` produces `FALSE`; if the branch ends in a value-producing form, the `if` produces that value. In both cases this fallback belongs to `if`, not to `void` forms generally.

**Still to settle:** Which other forms are `void`. `if` is value-producing on normal completion, including when a selected branch ends with a `void` effect.

## 4. One variable and operand convention
**Direction established:** `?x` and `$?x` are the same variable within a context, with the latter used as a multifield; `?*x*` is a nonlocal reference, not automatically an address or an i960 global register. A bare symbol is a symbol value, not an implicit label reference.

**Direction established:** Store operands follow i960 assembly order: `(store value address)`. Under left-to-right effect ordering, evaluate the value operand's effects before the address operand's effects, then perform the store.

**Still to settle:** Reconcile the remaining variable conventions with the earlier `cortex/ideas.l0` sketch, which uses `$?` for macro expansion, `$?*…*` for direct register access, and `?*…*` for addresses.

## 5. Assembly entry points
**Proposed:** Expose supported i960 instructions through structured lang0 forms, while allowing handwritten assembly to enter the assembler directly without being forced through the CLIPS reader. If inline raw assembly is later supported, specify its operand, side-effect, and register-clobber boundaries.

**Still to settle:** The precise builtin set and how either assembly path is assembled and loaded by an on-device interactive system.

## Next decision
Which other forms should be classified as `void` rather than value-producing?
