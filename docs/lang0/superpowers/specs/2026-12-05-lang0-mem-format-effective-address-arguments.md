# lang0 MEM Format Effective Address Arguments

## Status: Working Draft for Brainstorming and Discussion

**Date:** 2026-12-05  
**Version:** 0.3 (subcomponent composition design)

---

## Intent

Describe how lang0 represents and manipulates the arguments to effective address fields in i960 MEM format instructions (loads, stores, Ida). This spec provides a compositional interface where addresses are built from explicit subcomponents that map to the i960's addressing mode fields.

**Goal:** Provide a consistent, type-safe way to express memory operations that clearly distinguishes between data values and address components while supporting all standard i960 addressing modes.

---

## Core Design: Subcomponent Composition

Instead of multiple form heads like `(r-indirect ...)`, `(regind-off ...)`, etc., lang0 provides a single `(effective-address ...)` expression that takes subcomponents representing different parts of the effective address computation.

### Expression Structure

```
(effective-address 
  (abase <base-expr>)      ; required: register or IP literal
  (offset <byte-offset>)   ; optional for MEMA mode
  (displacement <disp>)    ; optional for MEMB displacement modes
  (index <reg> <scale>)    ; optional for MEMB index modes
)
```

### Subcomponent Types

| Subcomponent | Required Arguments | Type Constraints |
|--------------|-------------------|------------------|
| `(abase ...)` | See below | Register number or `ip` literal |
| `(offset ...)` | One expression | Unsigned byte value: 0..4096 (12 bits) |
| `(displacement ...)` | One expression | Signed 32-bit integer (any range) |
| `(index ...)` | Two expressions: register, scale | Local register, scale ∈ {1,2,4,8,16} |

---

## Subcomponent Definitions

### Base Address (`abase`)

The base address component specifies what goes in the `abase` field of the instruction format.

```lang0
;; Register indirect — ?var holds a memory address
(effective-address (abase ?var))

;; IP-relative addressing mode — uses current instruction pointer
(effective-address (abase ip) (displacement ?disp-val))
```

**Type constraint:** The `abase` argument must resolve to either:
- A variable holding an address value, or  
- The literal symbol `ip` for IP-relative addressing

---

Byte Offset (`offset`)

The offset component specifies a byte offset added to the base address. This is used in MEMA format and can be combined with other components.

```lang0
(effective-address 
  (abase ?base-var)
  (offset ?byte-offset)
)
```

**Type constraint:** Offset must be an unsigned value in range 0..4096 bytes (fits in 12 bits).

---

Signed Displacement (`displacement`)

The displacement component specifies a signed byte displacement loaded from the optional second instruction word. This is used in MEMB format modes that support displacement.

```lang0
(effective-address 
  (abase ?base-var)
  (displacement ?disp-val)
)
```

**Type constraint:** Displacement must be a signed 32-bit integer (any value from -2^31 to 2^31-1 bytes).

**Zero-displacement handling:** Because stating a displacement declares the intent to use a full 32-bit signed integer, its presence signals a second 32-bit instruction word in the final encoding. A zero displacement therefore costs space that a mode not requiring displacement could avoid. lang0 accepts any displacement value as written, but the compiler should **honor the request and emit a warning** that a zero displacement is a waste of space, rather than silently dropping it. This preserves the programmer's explicit intent while alerting them to the inefficiency. (This is a compiler behavior, not a lang0 representation concern.)

**Exception for IP-relative addressing:** When the address uses IP-relative mode (`(abase ip)`), a zero displacement is **not** wasteful. IP-relative mode computes `(IP) + displacement + 8`, so a zero displacement deliberately targets the address of the *next* instruction (at `IP + 8`). In this case no warning should be emitted. The warning should fire only when a zero displacement is used in a mode that does not rely on the `+ 8` IP adjustment.

---

Scaled Index (`index`)

The index component specifies an index register and its scale factor for MEMB scaled-index addressing modes.

```lang0
(effective-address 
  (abase ?base-var)
  (index ?idx-reg 1)      ; scale by 1
)

(effective-address 
  (abase ?base-var)
  (index ?idx-reg 4)      ; scale by 4
)
```

**Type constraints:**
- Index register must be a local register (per i960 addressing mode requirements)
- Scale factor must be a power of 2: 1, 2, 4, 8, or 16 (encoded as 3-bit values)

---

## Full Effective Address Construction

All subcomponents are optional except `abase`. They combine left-to-right in terms of addressing mode encoding, but semantically they represent parts that contribute to the final effective address.

### Example: Register Indirect with Offset + Displacement + Index

```lang0
(effective-address 
  (abase ?base-var)       ; base register
  (offset ?byte-offset)   ; MEMA offset field
  (displacement ?disp)    ; MEMB displacement from second word
  (index ?idx-reg 2)      ; scale by 2^2 = 4 bytes
)
```

**Note:** The i960's addressing mode encoding is a bit complex - different components appear in different modes. The subcomponent form allows programmers to specify all parts they need; the underlying instruction encoder determines which bits get set based on what's provided.

---

## Address Computation Semantics

### Left-to-Right Evaluation Order

Like all lang0 operations, address computation evaluates left-to-right:

```lang0
(stw 
  (data-value ?val1)      ;; Evaluate first: prepare value to store
  (effective-address      ;; Then compute the effective address
    (abase ?base-var)
    (offset ?byte-offset)
    (displacement ?disp)
  )
)                          ;; Finally perform store
```

The evaluation order ensures:
1. Base address is resolved first
2. Offset value is computed/prepared  
3. Displacement value is prepared (if present)
4. Index register and scale are set (if present)
5. Memory effect occurs after all operands are ready

### Subcomponent Type Checking

#### Base Address Constraints

The `abase` field in i960 must contain a register (not an immediate). Lang0 enforces:

```lang0
;; Valid — variable holds address value
(effective-address (abase ?addr-var))

;; Invalid at compile time — no direct literals allowed here
;; (effective-address (abase 0x1000))  ; ERROR: must resolve to register

;; Valid for IP-relative
(effective-address (abase ip))
```

#### Offset Constraints

Offset must fit in 12 bits (byte address, not word):

```lang0
(effective-address 
  (abase ?base)
  (offset 4096)           ; MAXIMUM valid offset
)

(effective-address 
  (abase ?base)
  (offset -1)             ; ERROR: must be unsigned
)
```

#### Displacement Constraints

Displacement is any signed 32-bit value:

```lang0
(effective-address 
  (abase ?base)
  (displacement -2147483648)  ; MINIMUM valid displacement
)

(effective-address 
  (abase ?base)
  (displacement 2147483584)   ; Maximum for IP-relative (+8 adjustment applies)
)
```

#### Index Register Constraints

Index register must be local (per i960 addressing mode tables):

```lang0
;; Valid — local register as index
(effective-address 
  (abase ?base)
  (index ?local-r0 1)
)

;; Invalid at compile time — globals cannot be indices
;; (effective-address 
;;   (abase ?base)  
;;   (index ?global-g0 1)
;; )  ; ERROR: global registers not allowed as index operands
```

#### Scale Factor Constraints

Scale must be a valid power of 2 (encoded values):

```lang0
(effective-address 
  (abase ?base)
  (index ?idx-reg 16)    ; Maximum scale = 16
)

;; Scale encodings:
;;   000 = 1x, 001 = 2x, 010 = 4x, 011 = 8x, 100 = 16x
;;   Values beyond 16x are reserved in i960
```

---

## Mode Selection Through Component Presence

The subcomponents implicitly select the appropriate MEM format mode based on which components are provided:

| Components Provided | Resulting Mode | Encoding Characteristics |
|---------------------|-----------------|-------------------------|
| `(abase ?var)` only | Register indirect (MEMB 0100) | No offset, no displacement, no index |
| `(abase ?var) (offset ?off)` | MEMA register indirect with offset | Offset added to abase content |
| `(abase ?var) (displacement ?disp)` | MEMB register indirect with displacement | Displacement from second word |
| `(abase ip) (displacement ?disp)` | IP-relative addressing (MEMB 1100/1101) | Uses instruction pointer |
| `(abase ?var) (index ?idx ?scale)` | MEMB index addressing | Base + scaled index |
| All four components | Full complex address | Depends on i960 encoding rules for component combination |

**Note:** The actual instruction encoding follows the i960's bit-field format. Lang0 provides a compositional interface; the encoder handles mapping these subcomponents to the appropriate bits in the instruction word.

> **NOTE — offset and displacement are mutually exclusive.** The `offset` field exists only in MEMA format; the `displacement` field exists only in MEMB format (the optional second instruction word). The **only field common to both MEMA and MEMB formats is `abase`**. Therefore `abase` may be paired with either `offset` or `displacement`, but `offset` and `displacement` can never appear together in a single `(effective-address ...)` expression. Supplying both must be rejected as an undefined addressing mode.

> **NOTE — lang0 never emits encoding information, but it does validate legality.** The set of subcomponents provided in an `(effective-address ...)` expression *is* the encoding description. Lang0 has two distinct responsibilities here:
> 1. **Validate legality** — Lang0 *checks* whether the subcomponent combination corresponds to a legal i960 addressing mode (e.g. offset+displacement is illegal, offset+index is illegal, missing required components, illegal scale, global-as-index, `ip` outside the `abase` position). This is a compile-time check against a static table of legal modes, and it is entirely independent of any knowledge of the bit patterns.
> 2. **Emit encoding** — Lang0 *never translates* the subcomponents into i960 mode bits, offsets, or displacement values. That translation — consulting the i960 bit-field layout (Table B-3) and producing the concrete instruction word(s) — is the job of the compiler/interpreter, which does not exist yet.
>
> These responsibilities are not in conflict: validation is a check on the source description, emission is a translation of it. The compiler sits in between — it consumes the validated lang0 description and produces the encoded instruction. Consequently, lang0 does **not** need an explicit mode-selector subcomponent (e.g. `(mode mema)` / `(mode memb)`) — the subcomponent set already fully describes the intended mode, and any selector would be redundant encoding information that lang0 is explicitly not responsible for emitting.

---

## Load and Store Forms

### Basic Load/Store Structure

Memory operations use `(effective-address ...)` as one operand along with either:
- A data value for loads (destination is register)  
- A data value for stores (source is register, destination is address)

```lang0
;; Load a word from effective address into register ?dest
(ldw 
  (effective-address 
    (abase ?base-var)
    (offset ?byte-offset)
  )
  ?dest-reg
)

;; Store a word from register ?src to effective address
(stw 
  (data-value ?src-var)
  (effective-address 
    (abase ?base-var)
    (index ?idx-reg 4)
  )
)
```

### With Displacement Support

```lang0
;; Store with displacement (uses second instruction word)
(stw 
  (data-value ?value-var)
  (effective-address 
    (abase ?base-var)
    (displacement -8)    ; store at address base + (-8)
  )
)
```

### IP-Relative Load

```lang0
;; Load from instruction-relative address
(ldw 
  (effective-address 
    (abase ip)
    (displacement 256)   ; load from IP + 256 bytes
  )
  ?result-reg
)
```

---

## Ida Instruction Support

The `Ida` instruction uses absolute addressing (MEMA with offset only, abase ignored). This is supported as a special case:

```lang0
;; Load constant using Ida (offset from process start)
(ldw 
  (effective-address 
    (offset 4096)        ; maximum MEMA offset for Ida use  
  )
  ?value-reg
)
```

---

## Label Resolution in Base Expressions

Labels can appear in `abase` expressions, resolving to their absolute address:

```lang0
;; Resolve label to its address
(effective-address 
  (abase (@label:my-array))
)

;; Combined with offset for array element access
(effective-address 
  (abase (@label:my-array))
  (offset (* (literal 4) ?index-var))  ; word-aligned offset
)
```

**Constraint:** The result of label resolution is a compile-time constant address, not a data value. It can only be used where the i960 allows an address in that position.

---

## Complex Address Examples

### Pattern: Dynamic Offset Calculation

```lang0
(routine dynamic-array-access 
  (?array-var ?index-val)
  
  (bind ?offset (* ?index-var (literal 4)))
  
  (ldw 
    (effective-address 
      (abase ?array-var)
      (offset ?offset)
    )
    ?result-reg
  )
  
  ?result-reg
)
```

### Pattern: Multi-dimensional Access Simulation

```lang0
;; Conceptual example — single dimension for i960 flat memory
(routine row-col-access 
  (?row-var ?col-var)
  
  (bind ?offset (* (+ ?row-var (literal 10)) (literal 32))) ;; 32 bytes per row
  
  (ldw 
    (effective-address 
      (abase ?data-base-var)
      (offset ?offset)
    )
    ?result-reg
  )
  
  ?result-reg
)
```

### Pattern: Scaled Index Array Access

```lang0
(routine indexed-access 
  (?base-var ?idx-reg)
  
  (ldw 
    (effective-address 
      (abase ?base-var)
      (index ?idx-reg 2)   ; scale by 2^2 = 4
    )
    ?result-reg
  )
  
  ?result-reg
)
```

### Pattern: Displacement-Adjusted Store

```lang0
(routine save-with-disp 
  (?value-var ?base-var ?disp-val)
  
  (stw 
    (data-value ?value-var)
    (effective-address 
      (abase ?base-var)
      (displacement ?disp-val)
    )
  )
  
  ;; Store returns the value being stored
  (var ?value-var)
)
```

---

## Open Questions for Discussion

1. **Subcomponent Ordering:** Does the order of subcomponents matter? The i960 encoding has specific bit fields; we need to clarify whether lang0's left-to-right ordering matches the instruction format requirements. *(Resolved #1)*

2. **Implicit Mode Selection:** When both `offset` and `index` are provided, what does that mean? The i960 doesn't have a single addressing mode that uses all components simultaneously - different modes use different combinations. We may need explicit mode selectors. *(Resolved #2)*

3. **Mode Selector Form:** Should we add a `(mode mema)` or `(mode memb)` subcomponent to explicitly select MEM format variant, or is this implicit based on component presence? *(Resolved #3)*

4. **Displacement Zero Handling:** When displacement is zero, should it be omitted from the expression to indicate single-word encoding, or is it always present and just encoded as zero? *(Resolved #4)*

5. **IP Literal Syntax:** Should we allow `ip` in the `abase` position only, or also in other forms? The i960 IP-relative mode has special semantics. *(Resolved #5)*

6. **Type Error Messages:** When type checking fails (e.g., global register used as index), should errors be clear about which constraint is violated? *(Resolved #6)*

7. **Second Word Indication:** How do we indicate that the instruction will need a second word (for displacement)? Does this happen implicitly, or do we need explicit annotation? *(Resolved #7)*

8. **Constant Folding:** Can offset expressions like `(+ (literal 4) ?index-var)` be folded into the effective address computation at compile time? *(Resolved #8)*

---

## Resolutions of Open Questions

The following answers were reached by reasoning from the i960 addressing-mode model (Intel 80960MC Manual, Table B-3) and the compositional lang0 design. Each answer is also recorded at the relevant location in the spec body.

### 1. Subcomponent Ordering
**Order does not affect the encoded instruction.** Each subcomponent maps to a fixed bit field (or the optional second word), and the encoder sets fields by name regardless of source order. The left-to-right evaluation order describes *when operands are evaluated*, not *where bits go*. lang0 should state that subcomponent order is significant only for readability, and the encoder should be order-insensitive.

### 2. Implicit Mode Selection
**Implicit selection works for single-family combinations but fails for cross-family ones.** `offset` appears only in MEMA modes; `index`/`scale` appear only in MEMB modes; they live in different format families distinguished by bit 12. No bit pattern can encode "offset + index" or "offset + displacement." The spec is correct that explicit mode selectors would be an escape hatch for underspecified-but-legal cases — but per the "lang0 never emits encoding information" resolution they are not actually needed: the subcomponent set already fully describes the mode, and illegal combinations must be rejected.

### 3. Mode Selector Form
**No explicit mode selector is needed.** Per the resolution below, lang0 never emits encoding information, and the subcomponent set already describes the intended mode. Any explicit `(mode mema)`/`(mode memb)` subcomponent would be redundant.

### 4. Displacement Zero Handling
**Zero displacement signals a second word, but the compiler should honor the request and warn.** Because stating a displacement declares intent to use a full 32-bit signed integer, its presence signals a second 32-bit instruction word. The compiler should honor this but emit a warning that a zero displacement wastes space (unless it is IP-relative, where zero displacement deliberately targets `IP + 8` and no warning is warranted). This is a compiler behavior, not a lang0 representation concern.

### 5. IP Literal Syntax
**`ip` is valid only in the `abase` position.** IP is a fixed architectural register (the instruction pointer) with special IP-relative semantics `(IP) + displacement + 8`. It can only sensibly fill the `abase` slot; using `ip` elsewhere is a compile-time error.

### 6. Type Error Messages
**Yes — messages should name the specific violated constraint and the offending operand.** Type checking is a lang0 concern. Since the i960 has no diagnostics (only runtime invalid-opcode faults), good messages convert a runtime fault into a clear compile-time fix. Each constraint should produce a descriptive error (e.g., "index operand must be a local register; global ?g1 is not allowed").

### 7. Second Word Indication
**Implicit, signalled by the presence of a `displacement` subcomponent.** The second word is required iff displacement is supplied in a MEMB mode. lang0 never emits encoding information, so no explicit annotation is possible or needed; the compiler infers the word count from the subcomponent set.

### 8. Constant Folding
**Yes — folding applies to offset/index/displacement expressions when their operands are compile-time constants.** Lang0 already folds constant expressions. This enables compile-time range checking and direct placement into the 12-bit MEMA offset field. Non-constant offsets are out of scope for the immediate field (the compiler must handle runtime offset loading).

---

## Relationship to Existing i960 Specification

This design must remain compatible with:
- Intel 80960MC Assembler conventions for addressing mode encoding  
- The C compiler's use of MEM format instructions
- Any existing lang0 examples that use loads/stores

The compositional approach makes it clearer what parts of the address are being specified, while still producing valid i960 instructions.

---

## Summary of Design Decisions

1. **Single Form Multiple Components:** One `(effective-address ...)` form with subcomponents instead of many form heads
2. **Explicit Subcomponent Types:** Each component (`abase`, `offset`, `displacement`, `index`) has its own type constraints
3. **Compositional Structure:** Build addresses from parts that map to instruction format fields
4. **Left-to-Right Evaluation:** Maintain lang0's evaluation order semantics across subcomponents
5. **Implicit Mode Selection:** The combination of subcomponents determines the effective address computation method
6. **Validation vs. Emission Separation:** lang0 validates that a subcomponent combination is a legal i960 addressing mode (static table check), but never translates subcomponents into mode bits, offsets, or displacement values. That translation is the compiler's job. This is the governing principle for the open questions.
7. **offset ↔ displacement Mutual Exclusivity:** `offset` (MEMA-only) and `displacement` (MEMB-only) can never appear together; only `abase` is common to both formats. Illegal combinations are rejected at compile time.
8. **Displacement Zero Warning:** Zero displacement is honored (signalling a second word) but the compiler warns it wastes space, except in IP-relative mode where zero displacement deliberately targets `IP + 8`.
9. **`ip` Restricted to `abase`:** The `ip` literal is valid only in the `abase` position; it is not usable in any other subcomponent.
10. **Constant Folding:** Offset/index/displacement expressions are folded when their operands are compile-time constants, enabling range-checking and direct 12-bit field placement.

This design provides a clean, compositional interface for expressing all i960 MEM format addressing modes while maintaining type safety and compile-time checking where possible.
---

---

## Legal Effective Address Combinations

Based on the i960MC instruction format specification, not all combinations of subcomponents are valid. The i960 uses different MEMA and MEMB modes, each with specific constraints on which fields can be used together.

### Addressing Mode Table (from i960MC Manual)

| Mode Bits | Address Computation | Subcomponent Combination |
|-----------|---------------------|-------------------------|
| MEMA 0b0 | `offset` | `(offset ?val)` only - absolute offset mode |
| MEMA 0b1 | `(abase) + offset` | `(abase ?var) (offset ?val)` |
| MEMB 0b0100 | `(abase)` | `(abase ?var)` only - pure register indirect |
| MEMB 0b0101 | `(IP) + displacement + 8` | `(abase ip) (displacement ?disp)` |
| MEMB 0b0110 | *reserved* | **ILLEGAL** combination |
| MEMB 0b0111 | `(abase) + (index)*2^scale` | `(abase ?var) (index ?idx-reg ?scale)` |
| MEMB 0b1100 | `displacement` | `(displacement ?disp)` only - pure displacement |
| MEMB 0b1101 | `(abase) + displacement` | `(abase ?var) (displacement ?disp)` |
| MEMB 0b1110 | `(index)*2^scale + displacement` | `(index ?idx-reg ?scale) (displacement ?disp)` - no abase |
| MEMB 0b1111 | `(abase) + (index)*2^scale + displacement` | All four components present |

---

### Valid Subcomponent Combinations

#### Single Component Patterns

```lang0
;; Absolute offset only (MEMA, abase ignored)
(effective-address 
  (offset 256)
)

;; Pure register indirect (MEMB 0100)
(effective-address 
  (abase ?base-var)
)

;; Displacement only (MEMB 1100)
(effective-address 
  (displacement -512)
)

;; IP-relative addressing (MEMB 0101)
(effective-address 
  (abase ip)
  (displacement ?disp-val)
)
```

#### Two Component Patterns

```lang0
;; Register indirect with offset (MEMA 0b1)
(effective-address 
  (abase ?base-var)
  (offset ?byte-offset)
)

;; Register indirect with displacement (MEMB 1101)
(effective-address 
  (abase ?base-var)
  (displacement ?disp-val)
)

;; Index addressing (MEMB 0111)
(effective-address 
  (abase ?base-var)
  (index ?idx-reg ?scale)
)

;; Index with displacement (MEMB 1110 - note: NO abase here!)
(effective-address 
  (index ?idx-reg ?scale)
  (displacement ?disp-val)
)
```

#### Three Component Patterns

```lang0
;; All four except one
(effective-address 
  (abase ?base-var)
  (offset ?byte-offset)
  (displacement ?disp-val)
)

(effective-address 
  (abase ?base-var)
  (index ?idx-reg ?scale)
  (displacement ?disp-val)
)
```

#### Four Component Pattern (MEMB 1111)

```lang0
;; Full combination: abase + index*scale + displacement
(effective-address 
  (abase ?base-var)
  (index ?idx-reg ?scale)
  (displacement ?disp-val)
)

;; Note: The i960 does NOT have a defined mode that uses all four components
;; simultaneously with offset. Offset and displacement are mutually exclusive 
;; in practice - use one or the other, not both.
```

---

### ILLEGAL Combinations

These combinations violate i960 addressing mode encoding rules:

#### 1. Missing Required Components

```lang0
;; ERROR: abase is required for all MEM format instructions except 
;; pure displacement mode (which uses no abase field at all)
(effective-address 
  (offset ?val)          ;; This would be valid as absolute addressing
  (displacement ?disp)   ;; But combined? That's not a defined mode!
)

;; ERROR: Cannot have just displacement without abase unless it's pure displacement mode
(effective-address 
  (displacement ?disp)
  (index ?idx ?scale)    ;; Adding index creates undefined mode
)
```

#### 2. Offset + Displacement Together

According to the i960 manual, offset and displacement serve different addressing modes and are generally mutually exclusive:

- **Offset** is used in MEMA format (unsigned byte offset, ignored if MEMB uses other modes)
- **Displacement** comes from the optional second instruction word (signed 32-bit)

The i960 does NOT have a defined mode that combines both offset and displacement. While our compositional form allows it syntactically, this should be flagged as invalid during instruction encoding:

> **NOTE — offset and displacement are mutually exclusive.** `offset` is a field that exists only in MEMA format; `displacement` is a field that exists only in MEMB format (the optional second instruction word). The two live in different format families, and no addressing mode uses both at once. The **only field common to both MEMA and MEMB formats is `abase`**, so `abase` may be combined with either offset or displacement, but never with both. Supplying both `offset` and `displacement` in a single `(effective-address ...)` must be rejected as an undefined addressing mode.

```lang0
;; ILLEGAL in practice - undefined addressing mode on i960 hardware
(effective-address 
  (abase ?base-var)
  (offset ?byte-offset)
  (displacement ?disp-val)  ;; This combination has no defined semantics!
)
```

**Alternative:** Choose one or the other:
- Use offset for MEMA-style addressing
- Use displacement for MEMB-style addressing

#### 3. Index Without Abase In Some Modes

Some index modes don't use abase at all:

```lang0
;; Valid in MEMB 1110 mode - index-only with displacement
(effective-address 
  (index ?idx-reg ?scale)
  (displacement ?disp-val)
)

;; But adding abase would create a different mode (MEMB 1111)
(effective-address 
  (abase ?base-var)        ;; This creates MEMB 1111, not a different mode
  (index ?idx-reg ?scale)
  (displacement ?disp-val)
)
```

**Note:** The MEMB 1110 vs 1111 distinction is subtle. The difference is whether the abase field is used in address computation. In our compositional form, both could be represented the same way; the encoder would need to know whether to include or exclude the abase field based on which mode is intended.

#### 4. Invalid Scale Values

```lang0
;; ERROR: scale values beyond 16 are reserved
(effective-address 
  (abase ?base)
  (index ?idx-reg 32)    ;; Scale encoding 2^5 = 32 doesn't exist!
)

;; ERROR: Non-power-of-2 scales are illegal
(effective-address 
  (abase ?base)
  (index ?idx-reg 3)     ;; Not a power of 2, undefined mode
)
```

#### 5. Global Register as Index

Per i960 addressing mode tables, index registers must be local:

```lang0
;; ERROR: global registers cannot be used as index operands
(effective-address 
  (abase ?global-g0)     ; This is fine for abase field
  (index ?global-g1 1)   ;; ERROR: g1 is a global, not allowed as index!
)

;; Valid - local register as index
(effective-address 
  (abase ?base-var)      ; Could be local or global
  (index ?local-r0 1)    ; r0..r15 are local, OK for indexing
)
```

---

### Mode Encoding Details

For reference, here's how the i960 encodes these modes in the instruction format:

```c
// From the InstructionFormats.md documentation:
struct MEMA {
    uint32_t offset : 12;          // bits 12-23 (or 4-15 depending on view)
    uint32_t discriminant : 1;     // bit 24: if 0 = MEMA, if 1 = MEMB
    uint32_t mode : 1;             // offset field interpretation
    uint32_t abase : 5;            // bits 29-33
    uint32_t srcDst : 5;           // src/dst register
    uint32_t opcode : 8;           // upper nibble of opcode
};

struct MEMB {
    uint32_t index : 5;            // bits 17-21
    uint32_t unused : 2;           // bits 22-23 (for alignment)
    uint32_t scale : 3;            // bits 24-26
    uint32_t mode : 4;             // bits 27-30 (bit 12 set = MEMB always)
    uint32_t abase : 5;            // bits 29-33
    uint32_t srcDst : 5;           // src/dst register  
    uint32_t opcode : 8;           // upper nibble of opcode
};

// The optional displacement is a second 32-bit word (if needed)
```

The `mode` field determines which addressing mode variant is used. Our compositional subcomponent form should map to these bit patterns during instruction encoding.

---

### Instruction Word Count Considerations

Some addressing modes require an optional displacement from a second instruction word:

**Single-word instructions** (displacement = 0):
- `(abase ?var)` - no displacement needed
- `(abase ?var) (offset ?val)` - offset fits in first word
- `(abase ?var) (index ?idx ?scale)` - index mode doesn't use displacement field

**Two-word instructions** (displacement encoded separately):
- `(abase ip) (displacement ?disp)` - IP-relative with displacement
- `(abase ?base-var) (displacement ?disp-val)` - abase + displacement mode
- `(index ?idx-reg ?scale) (displacement ?disp-val)` - index + displacement mode  
- `(abase ?base-var) (index ?idx-reg ?scale) (displacement ?disp-val)` - all three

The encoder needs to determine whether the `displacement` subcomponent should be encoded as:
1. **Zero** and omitted from instruction (single-word form)
2. **Non-zero value** requiring second word (two-word form)
3. **Present but zero** in second word (explicit single-word with displacement field = 0)

This is an implementation detail; for now, any non-zero displacement implies a two-word instruction.

---

### Practical Guidelines for Effective Address Construction

1. **Always provide `abase`** unless using pure displacement mode or IP-relative
2. **Choose offset OR displacement**, not both (unless you want to target an undefined mode)
3. **Index requires local registers only** - check register type before using as index
4. **Scale must be power of 2**: 1, 2, 4, 8, or 16
5. **IP-relative uses `(abase ip)`** in the abase position
6. **Offset is unsigned bytes**, displacement is signed bytes  
7. **Pure offset-only mode** (absolute addressing) uses only `(offset ?val)` with no abase

---

### Examples of Illegal Patterns and Why They're Problematic

#### Example 1: Missing Base Address

```lang0
;; This would be an undefined instruction on i960
(effective-address 
  (offset 256)          ;; offset only - valid as absolute addressing
  (index ?idx 1)        ;; Adding index creates undefined behavior!
)
```

**Why illegal:** The i960 doesn't have a mode that combines pure offset with scaled indexing. These are separate addressing mechanisms used in different instruction format variants.

#### Example 2: Using Displacement and Offset Simultaneously

```lang0
;; While syntactically valid in lang0, this has no defined meaning
(effective-address 
  (abase ?base)
  (offset 16)           ;; MEMA-style offset field
  (displacement -8)     ;; MEMB-style displacement from second word
)
```

**Why problematic:** The i960 addressing modes are mutually exclusive in practice. Using both fields would require a mode that doesn't exist, leading to undefined behavior or invalid opcode fault.

#### Example 3: Global Register as Index

```lang0
;; Type error at compile time
(effective-address 
  (abase ?global-g0)    ; Valid - globals can be base addresses
  (index ?global-g1 4)  ;; ERROR - global registers not allowed as index!
)
```

**Why illegal:** The i960 addressing mode tables specify that index field must contain local register numbers. Using a global would produce an invalid opcode on the processor.

---

## Summary of Legal Combinations

Here's a quick reference table:

| Subcomponents Provided | Legal? | Corresponding i960 Mode | Notes |
|------------------------|--------|------------------------|---------|
| `(abase ?var)` | ✓ | MEMB 0100 | Pure register indirect |
| `(offset ?val)` | ✓ | MEMA 0b0 | Absolute offset only |
| `(displacement ?disp)` | ✓ | MEMB 1100 | Displacement-only addressing |
| `(abase ?var) (offset ?val)` | ✓ | MEMA 0b1 | Register indirect with offset |
| `(abase ip) (displacement ?disp)` | ✗ | N/A | Should be `(abase ip)` not `(abase ip)` |
| `(abase ?var) (index ?idx ?scale)` | ✓ | MEMB 0111 | Scaled index addressing |
| `(index ?idx ?scale) (displacement ?disp)` | ✓ | MEMB 1110 | Index with displacement (no abase) |
| `(abase ?var) (displacement ?disp)` | ✓ | MEMB 1101 | Register indirect with displacement |
| `(abase ?base) (index ?idx ?scale) (displacement ?disp)` | ✓ | MEMB 1111 | Full combination mode |
| `(offset ?val) (displacement ?disp)` | ✗ | Undefined | No such mode exists |
| `(abase ?var) (offset ?val) (displacement ?disp)` | ⚠️ | Undefined* | Combination not officially defined |

*\*This combination may or may not have special handling - needs clarification.*

---

