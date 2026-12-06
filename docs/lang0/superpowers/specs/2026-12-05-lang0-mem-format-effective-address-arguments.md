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
    (ibase ip)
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