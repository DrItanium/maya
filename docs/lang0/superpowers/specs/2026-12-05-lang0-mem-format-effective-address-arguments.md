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

1. **Subcomponent Ordering:** Does the order of subcomponents matter? The i960 encoding has specific bit fields; we need to clarify whether lang0's left-to-right ordering matches the instruction format requirements.

2. **Implicit Mode Selection:** When both `offset` and `index` are provided, what does that mean? The i960 doesn't have a single addressing mode that uses all components simultaneously - different modes use different combinations. We may need explicit mode selectors.

3. **Mode Selector Form:** Should we add a `(mode mema)` or `(mode memb)` subcomponent to explicitly select MEM format variant, or is this implicit based on component presence?

4. **Displacement Zero Handling:** When displacement is zero, should it be omitted from the expression to indicate single-word encoding, or is it always present and just encoded as zero?

5. **IP Literal Syntax:** Should we allow `ip` in the `abase` position only, or also in other forms? The i960 IP-relative mode has special semantics.

6. **Type Error Messages:** When type checking fails (e.g., global register used as index), should errors be clear about which constraint is violated?

7. **Second Word Indication:** How do we indicate that the instruction will need a second word (for displacement)? Does this happen implicitly, or do we need explicit annotation?

8. **Constant Folding:** Can offset expressions like `(+ (literal 4) ?index-var)` be folded into the effective address computation at compile time?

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


---

## Useless Forms and Optimization Opportunities

Some `(effective-address ...)` compositions provide no benefit over simpler alternatives. These "useless forms" should be handled appropriately to maintain performance and code clarity.

### Categories of Useless Forms

#### 1. Identity-like Expressions

**Offset zero:**
```lang0
;; This is equivalent to pure register indirect (MEMB 0100)
(effective-address 
  (abase ?base-var)
  (offset 0)
)
```
**Problem:** Adding offset=0 creates MEMA mode instead of pure register indirect, which is less efficient.

**Simpler form:**
```lang0
;; Just use pure register indirect
(effective-address (abase ?base-var))
```

**Displacement zero:**
```lang0
;; Displacement zero with other components has no benefit
(effective-address 
  (abase ?base-var)
  (displacement 0)
)
```
**Problem:** This is the same as pure register indirect but requires a second instruction word.

**Simpler form:**
```lang0
(effective-address (abase ?base-var))
```

#### 2. No-Benefit Index Usage with Scale=1 (No Displacement)

**Index with scale=1 without displacement:**
```lang0
;; When there's no displacement, scale=1 adds nothing to address computation
(effective-address 
  (abase ?base-var)
  (index ?idx-reg 1)
)
```
**Problem:** This is equivalent to pure register indirect but wastes encoding space.

**Simpler form:**
```lang0
(effective-address (abase ?base-var))
```

**Index with scale=1 AND displacement=0:**
```lang0
;; Wastes both index field and second word
(effective-address 
  (abase ?base-var)
  (index ?idx-reg 1)
  (displacement 0)
)
```
**Problem:** Both fields are zeroed, equivalent to simple register indirect but more complex.

**Simpler form:**
```lang0
(effective-address (abase ?base-var))
```

#### 3. No-Benefit Index Usage with Scale=1 AND Zero Displacement

When you combine index(scale=1) with zero displacement and no offset, this is useless:

```lang0
;; This is effectively pure register indirect
(effective-address 
  (abase ?base-var)
  (index ?idx-reg 1)   ; scale=1 means no multiplication effect
  (displacement 0)     ; zero displacement = not using second word
)
```
**Problem:** Index field set to 1x with zero displacement is same as pure register indirect.

**Simpler form:**
```lang0
(effective-address (abase ?base-var))
```

#### 4. Scale=1 WITHOUT Displacement IS MEANINGLESS

Important: Scale factor of 1 only has semantic meaning when combined with a non-zero displacement in MEMB mode. Without displacement, the scaled index field adds nothing to address computation.

```lang0
;; Valid and meaningful: index scaling is used with displacement
(effective-address 
  (abase ?base-var)
  (index ?idx-reg 1)   ; scale=1 with disp creates "indirect array access" mode
  (displacement -8)    ; displacement makes this a valid addressing mode
)

;; Useless: no displacement, so index field unused
(effective-address 
  (abase ?base-var)
  (index ?idx-reg 1)   ; scale=1 but no displacement = same as pure reg indirect!
)
```

**Simpler form for useless case:**
```lang0
(effective-address (abase ?base-var))
```

#### 5. Scale > 1 Without Displacement - Also Useless?

Actually, scale>1 without displacement is ALSO the same as pure register indirect on i960 hardware, since index field just adds nothing when no displacement:

```lang0
;; Hardware effect: same as (abase ?base-var)
(effective-address 
  (abase ?base-var)
  (index ?idx-reg 4)   ; scale=4 but no displacement - index unused!
)
```

**Conclusion:** ANY `index` subcomponent without a non-zero displacement is useless, regardless of scale value.

#### 6. Redundant Arithmetic in Subcomponents

**Multiplication by identity:**
```lang0
;; Slower: computing multiplication by 1
(effective-address 
  (offset (* (literal 4) ?idx-reg))
)
```
**Simpler form:**
```lang0
;; Pre-compute in variable or use literal
(bind ?computed-offset (* (literal 4) ?idx-reg))
(effective-address (offset ?computed-offset))

;; Or just compute on-the-fly if simpler
(effective-address 
  (offset (* (literal 4) ?idx-reg))
) ;; Let compiler handle constant folding if possible
```

**Adding zero:**
```lang0
(effective-address 
  (abase (+ ?base-var (literal 0)))
  ...
)
```
**Simpler form:**
```lang0
(effective-address (abase ?base-var) ...)
```

#### 7. Multiple Zero Components

Any combination with multiple zero-valued components is problematic:

```lang0
;; Wasteful - offset=0, disp=0, index unused
(effective-address 
  (abase ?base)
  (offset 0)
  (displacement 0)
)
```
**Simpler form:**
```lang0
(effective-address (abase ?base))
```

#### 8. Incomplete IP-Relative Addressing

IP-relative addressing always needs a displacement field in MEMB format:

```lang0
;; The abase=ip mode requires displacement - this is incomplete
(effective-address (abase ip))
```

**Correct form:**
```lang0
(effective-address 
  (abase ip)
  (displacement ?disp-val)
)
```

---

## Summary of Useless Form Patterns

| Pattern | Reason It's Useless | Better Form |
|---------|---------------------|--------------|
| `(offset 0)` | Same as pure register indirect | `(abase ?base)` |
| `(displacement 0)` with abase | Second word needed, no benefit | Omit displacement component |
| `(index ?idx N)` without disp | Index field unused when no displacement | Omit index component |
| `(offset (* ?n 1))` | Multiplication by identity | `(offset ?n)` |
| `(offset (+ ?off 0))` | Adding zero | `(offset ?off)` |
| Any form with multiple zero components | Wastes fields | Remove zeros |

**Key rule:** An `index` subcomponent is ONLY useful when combined with a non-zero displacement. Otherwise, it wastes encoding space.

---

## Proposed Handling Strategies

### Strategy A: Compile-Time Rewrite (Silent Optimization)

The compiler or encoder automatically rewrites useless forms to simpler equivalents:

**Rewrite rules:**
1. `(effective-address (abase ?base) (offset 0))` → `(effective-address (abase ?base))`
2. `(effective-address (abase ?base) (index ?idx N))` (no disp) → `(effective-address (abase ?base))`
3. `(effective-address (abase ?base) (index ?idx N) (displacement 0))` → `(effective-address (abase ?base))`
4. `(effective-address (offset (* ?n 1)))` → `(effective-address (offset ?n))`
5. `(effective-address (offset (+ ?off 0)))` → `(effective-address (offset ?off))`
6. Any combination with multiple zero components → simplified form without zeros

**Pros:** 
- Zero performance impact to programmers using simple forms
- Programmers using complex but equivalent forms get same code generated
- No warnings or errors for programmers who don't know the simpler form exists

**Cons:**
- Compiler/encoder must be smart enough to recognize patterns
- Debuggers might see "optimized away" code that doesn't match source
- Harder to trace what instruction was generated from which source form

### Strategy B: Error on Useless Forms

Reject useless forms at compile time with clear error messages:

**Error examples:**
```
Error: offset zero is redundant - use pure register indirect instead
  (effective-address (abase ?base) (offset 0))
                 ^^^^^^ use (abase ?base) instead

Error: scale factor N has no effect when no displacement provided
  (effective-address (abase ?base) (index ?idx N))
             ^^^^^ use pure register indirect instead

Error: index with scale N and displacement zero has no effect
  (effective-address (abase ?base) (index ?idx N) (displacement 0))
```

**Pros:**
- Forces programmers to write idiomatic code
- Smaller, faster generated code from the start
- Clear error messages educate about simpler alternatives

**Cons:**
- Breaks programmer expectations if they write "natural" but suboptimal forms
- Harder for newcomers to learn the language

### Strategy C: Warning + Optional Rewrite

Generate warnings for useless forms but allow compilation:

**Warning example:**
```
Warning: This form is equivalent to a simpler expression:
  (effective-address (abase ?base) (offset 0))
Use `(effective-address (abase ?base))` instead.
```

**Pros:**
- Educates programmers gradually
- Doesn't break existing code
- Allows programmer choice between verbosity and idiomatic style

**Cons:**
- Warnings can become annoying over time
- Programmers might ignore warnings or suppress them
- Doesn't guarantee optimal code generation

### Strategy D: Accept All Forms (No Optimization)

Allow any combination; generate corresponding instruction with all fields set:

**Pros:**
- Most permissive, least restriction
- Simplest encoder implementation

**Cons:**
- Potentially suboptimal code (wasted bytes, slower execution)
- Wastes register bandwidth setting unused fields
- Doesn't teach idiomatic usage

---

## Recommended Approach: Strategy B with Education

I recommend **Strategy B (error on useless forms)** because:

1. **Performance matters** - i960 is a high-performance architecture; unnecessary instructions hurt
2. **Teaches good habits** - forcing programmers to write simpler forms educates them about addressing modes
3. **Smaller code footprint** - fewer bytes in generated machine code  
4. **Clearer semantics** - each subcomponent combination has specific meaning; useless forms create ambiguity

**Implementation:** The encoder should parse the subcomponents, detect useless patterns, and emit clear errors suggesting simpler alternatives.

### Error Message Guidelines

1. Be specific about which part is useless
2. Suggest the simpler form to use instead
3. Explain why it's better (faster, fewer bytes, clearer semantics)

**Example error:**
```
Compiler Error at line 42:

Error: Redundant offset component detected

The following form is equivalent to a simpler expression:

    (effective-address 
      (abase ?my-pointer)
      (offset 0))

Replace with:

    (effective-address (abase ?my-pointer))

Reason: An offset of zero means the base register's value is used directly.
         Using MEMA mode (with offset field) instead of MEMB register-indirect
         mode requires extra encoding and may slow execution.
```

**Another example:**
```
Compiler Error at line 78:

Error: Index component without displacement has no effect

The following form is equivalent to:

    (effective-address 
      (abase ?base-var)
      (index ?idx-reg 4))

Replace with:

    (effective-address (abase ?base-var))

Reason: Without a non-zero displacement, the index field adds nothing to
         address computation. Scale factor N is irrelevant - it only matters
         when combined with displacement for indirect array access patterns.
```

---

## Additional Considerations

### When Optimization Might Be Wrong

Some cases where "useless" optimization could be incorrect:

1. **Debug builds** - sometimes programmers want verbose forms for readability
2. **Documentation examples** - showing complex forms even if suboptimal
3. **Macro expansion contexts** - macros might generate these forms intentionally

**Mitigation:** Add compiler flags like `-no-optimize-addresses` or similar to disable useless-form rewriting in specific builds.

### Compiler Flags Suggestion

```bash
# Default: error on useless forms (strict mode)
lang0c -std=lang0-mem2345.c -o program.exe 

# Disable optimization, allow any address form
lang0c -no-optimize-addresses -std=lang0-mem2345.c -o relaxed-program.exe

# Warning-only mode (less strict)
lang0c -warn-useless-forms -std=lang0-mem2345.c ...
```

### Documentation for Programmers

Programmer guide should say:

```
## Avoiding Useless Forms

When writing effective address expressions, prefer simple forms over 
equivalent but more complex compositions. Examples of useless forms to avoid:

- Never use (offset 0) - just omit the offset component
- Don't index with any scale unless you're also using displacement
- Avoid adding zero to any address component
- Don't multiply offsets by literal 1

Index registers only have meaning when combined with a non-zero 
displacement. Using them without displacement wastes encoding space.
```

---

## Summary of Useless Form Patterns

| Pattern | Reason It's Useless | Better Form |
|---------|---------------------|--------------|
| `(offset 0)` | Same as pure register indirect | `(abase ?base)` |
| `(displacement 0)` with abase | Second word needed, no benefit | Omit displacement component |
| `(index ?idx N)` without disp | Index field unused when no displacement | Omit index component |
| `(offset (* ?n 1))` | Multiplication by identity | `(offset ?n)` |
| `(offset (+ ?off 0))` | Adding zero | `(offset ?off)` |
| Multiple zero components | Wastes fields | Remove zeros |
| Any form with `abase ip` only | IP-relative needs displacement | Add `(displacement ?disp)` |

