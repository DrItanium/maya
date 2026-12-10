# Machine-Level Instruction Formats

This appendix describes the machine-level format for 80960MC instructions. Included is a
description of the four instruction formats and how the addressing modes relate to these
formats. Also, a table is given that shows the relationship between the machine-level instruction operands and the assembly-language-level instruction operands.

## GENERAL INSTRUCTION FORMAT

At the machine-level, all the 80960MC instructions are one word long and begin on word boundaries. (One group of instructions allows a second word, which contains a 32-bit displacement. )
There are four basic instruction formats: REG, COBR, CTRL, and MEM.  Each instruction has only one format, which is defined by the opcode field of the instruction.

```
    union Instruction {
        uint32_t word;
        struct REG {
            uint32_t src1 : 5;
            uint32_t unused : 2;
            uint32_t opcode_lo : 4; // lower four bits of the opcode
            uint32_t m1 : 1;
            uint32_t m2 : 1;
            uint32_t m3 : 1;
            uint32_t src2 : 5;
            uint32_t srcDst : 5; // src/dst
            uint32_t opcode : 8; // the normal opcode is shifted to the left by four places and combined with opcode_lo. All other instructions just use this field
        };
        struct COBR {
            uint32_t unused : 2;
            int32_t displacement : 10; // this is a bit of a hack since you actually read the unused bits to provide automatic alignment
            uint32_t m1 : 1;
            uint32_t src2 : 5;
            uint32_t srcDst : 5; // src/dst
            uint32_t opcode : 8; 
        };
        struct CTRL {
            uint32_t unused : 2;
            int32_t displacement : 22; // this is a bit of a hack since you actually read the unused bits to provide automatic alignment
            uint32_t opcode : 8;
        };
        // MEM is comprised of two different forms, MEMA and MEMB. Bit 12 denotes if it is mema or memb
        struct MEMA {
            uint32_t offset : 12;
            uint32_t discriminant : 1; // if 0 then MEMA else MEMB
            uint32_t mode : 1; 
            uint32_t abase : 5; 
            uint32_t srcDst : 5; // src/dst
            uint32_t opcode : 8;
        };
        struct MEMB {
            uint32_t index : 5;
            uint32_t unused : 2;
            uint32_t scale : 3;
            uint32_t mode : 4; // bit 12 will always be 1 when it is a MEMB format instruction
            uint32_t abase : 5; 
            uint32_t srcDst : 5; // src/dst
            uint32_t opcode : 8;
            int32_t displacement; // optional 
        };
    };
```

The following sections describe the fields in the instruction word for each format.


## REG FORMAT

The REG format is for operations that are performed on data contained in the global, local, and
floating-point registers. The majority of the 80960MC instructions use this format.

The opcode for the REG instructions is 12 bits long (3 hexadecimal digits) and is split between
bits 7 through 10 and bits 24 through 31. 

For example, the opcode for the **addi** instruction is 0x591. Here, 0x59 is contained in bits 24 through 31 and 0x1 is contained in bits 7 through 10.

The `src1` and `src2` fields specify source operands for the instruction. 
The operands can be either registers or literals. The mode bits (`m1` for `src1` and `m2` for `src2`) and the instruction type
(non-floating point or floating point) determine whether an operand is a register or a literal. 
The following table shows the relation between instruction type, the mode bits, and the `src1` and `src2` operands. (Table B-1)

### Table B-1 (Encoding of Src1 and Src2 Fields in REG Format)
| Instruction Type | M1 or M2 | Src1 or Src2 operand value | register number | literal value |
| ---------------- | -------- | -------------------------- | --------------- | ------------- |
| Non FP           | 0        | 0b00000                    | pfp (or r0)     |               |
| Non FP           | 0        | 0b00001                    | sp  (or r1)     |               |
| Non FP           | 0        | 0b00010                    | rip (or r2)     |               |
| Non FP           | 0        | 0b00011                    | r3              |               |
| Non FP           | 0        | ...                        | ...             |               |
| Non FP           | 0        | 0b01111                    | r15             |               |
| Non FP           | 0        | 0b10000                    | g0              |               |
| Non FP           | 0        | ...                        | ...             |               |
| Non FP           | 0        | 0b11111                    | fp (or g15)     |               |
| Non FP           | 1        | 0b00000                    |                 | 0             |
| Non FP           | 1        | ...                        |                 | ...           |
| Non FP           | 1        | 0b11111                    |                 | 31            |
| FP               | 0        | 0b00000                    | pfp (or r0)     |               |
| FP               | 0        | 0b00001                    | sp  (or r1)     |               |
| FP               | 0        | 0b00010                    | rip (or r2)     |               |
| FP               | 0        | 0b00011                    | r3              |               |
| FP               | 0        | ...                        | ...             |               |
| FP               | 0        | 0b01111                    | r15             |               |
| FP               | 0        | 0b10000                    | g0              |               |
| FP               | 0        | ...                        | ...             |               |
| FP               | 0        | 0b11111                    | fp (or g15)     |               |
| FP               | 1        | 0b00000                    | fp0             |               |
| FP               | 1        | 0b00001                    | fp1             |               |
| FP               | 1        | 0b00010                    | fp2             |               |
| FP               | 1        | 0b00011                    | fp3             |               |
| FP               | 1        | 0b00100 to 0b01111         | reserved        |               |
| FP               | 1        | 0b10000                    |                 | +0.0          |
| FP               | 1        | 0b10001 to 0b10101         | reserved        |               |
| FP               | 1        | 0b10110                    |                 | +1.0          |
| FP               | 1        | 0b11111 to 0b10111         | reserved        |               |


For non-floating-point instructions, if a mode bit is set to 0, the respective `src1` or `src2` field
specifies a global or local register. If the mode bit is set to 1, the field specifies an ordinal
literal in the range of 0 to 31.

For floating-point instructions, if the mode bit is set to 0, the respective `src1` or `src2` field
specifies a global or local register (just as it does for non-floating-point instructions). If the
mode bit is set to 1, the field specifies either a floating-point register or one of two real-number
literals (+0.0 or + 1.0). All of the other encoding when the mode bit is set to 1 are reserved.
When a reserved encoding is used as a source, the processor either signals an invalid opcode
fault or produces an undefined value.

The `src/dst` field can specify either a source operand or a destination operand or both, depending on the instruction. Here again, the mode bit (`m3`) and the instruction type (non-floating point
or floating point) determine how this field is used.  The following table shows this relationship (Table B-2)

### Table B-2 (Encoding of Src/Dst Field in REG Format)
> | Instruction Type | `m3`  | `src/dst`    | src only  | dest only |
> | ---------------  | --- | ----       | -------   | --------- |
> | Non-FP           | 0   | g0 .. g15  | g0 .. g15 | g0 .. g15 |
> | Non-FP           | 0   | r0 .. r15  | r0 .. r15 | r0 .. r15 |
> | Non-FP           | 1   | N/A        | LITERAL   | N/A       |
> | FP               | 0   | N/A        | N/A       | g0 .. g15 |
> | FP               | 0   | N/A        | N/A       | r0 .. r15 |
> | FP               | 1   | N/A        | N/A       | fp0 .. fp3 |
> 
> NOTE: N/A means not allowed


For non-floating-point instructions, if M3 is clear, the `src/dst` operand is a global or local
register that is encoded as shown in Table B-1. If M3 is set, the `src/dst` operand can be used
only as a src operand that is an ordinal literal.

For floating-point instructions, the `src/dst` field is only used to encode destination operands.
Here, the encoding is the same as shown in Table B-1, except that the encodings for floating-point literals are not allowed. That is, if M3 is clear, the destination operand is a global or
local register; if M3 is set, the destination operand is a floating-point register. When a reserved encoding or literal encoding is used as a destination, the processor either signals an
invalid opcode fault or produces an undefined result.

## COBR FORMAT

The COBR format is used primarily for control-and-branch instructions. (The test-if instructions also use this format.) The opcode field for this format is 8 bits (two hexadecimal digits).
The `src1` and `src2` fields specify source operands for the instruction. The `src1` field can specify
either a global or local register or a literal as determined by mode bit `m1`. (The encoding of the
`src1` field is the same as is shown in Table B-1 for the non-floating point instructions.) The
`src2` field can only specify a local or global register.

The displacement field contains a signed, twos complement number that specifies a word displacement. 
The processor uses this value to compute the address of a target instruction that the processor goes to as the result of a comparison. 
The displacement field can range from -2^10 to (2^(10) - 1). To determine the IP of the target instruction, the processor converts the displacement value to a byte displacement (i.e., multiplies the value by 4). 
It then adds the resulting byte displacement to the IP of the current instruction.

#### NOTE
> To allow labels or absolute addresses to be used in the assembly-language version of the COBR
> format instructions, the Intel 80960MC Assembler converts a `targ` (target) operand value in an
> assembly-language instruction into the displacement value required for the COBR format, using
> the following calculation:
> 
>   displacement = (targ - IP)/4
> 

For the test-if instructions, only the `src1` field is used. Here, this field specifies a destination global or local register (`m1` is ignored).

## CTRL FORMAT

The CTRL format is used for instructions that branch to a new IP, including the branch, branch-if, **bal**, and **call** instructions. The return (**ret**) instruction also uses this format. The opcode field for this format is 8 bits (two hexadecimal digits).

The target address for a branch is specified with the displacement field in the same manner as is done with the COBR format instructions. Here, the displacement field specifies a word displacement (also a signed, twos complement number) that can range from -2^21 to 2^(21) -1.

The processor ignores the displacement field for the return (**ret**) instruction.

## MEM FORMAT

The MEM format is used for instructions that require a memory address to be computed.
These instructions include the load, store, and Ida instructions. Also, the extended versions of
the branch, branch-and-link, and call instructions (**bx**, **balx**, and **callx**) uses this format.

There are two MEM formats, MEMA and MEMB. The MEMB format offers the option of
including a 32-bit displacement (contained in a second word) to the instruction. Bit 12 of the
first word of the instruction determines whether the format is MEMA (clear) or MEMB (set).

For both formats the opcode field is 8 bits long. The src/dst field specifies a global or local
register. For load instructions, the src/dst field specifies the destination register for a word
loaded into the processor from memory or, for operands larger than one word, the first of
successive destination registers. For store instructions, this field specifies the register or group
of registers that contain the source operand to be stored in memory.

The mode bit (or bits for the MEMB format) determine the address mode used for the instruction. 
Table B-3 summarizes the addressing modes for the two versions of the MEM format.  
The fields used in these addressing modes are described in the following sections.


### Table 8-3: Addressing Modes for MEM Format Instructions

> | Format | Mode Bit(s) | Address Computation |
> | -----  | -----       | -----------         |
> | MEMA   | 0b0           | `offset`            |
> | MEMA   | 0b1           | `(abase) + offset`  |
> | MEMB   | 0b0100        | `(abase)` |
> | MEMB   | 0b0101        | `(IP) + displacement + 8` |
> | MEMB   | 0b0110        | reserved |
> | MEMB   | 0b0111        | `(abase) + (index)*2^scale` |
> | MEMB   | 0b1100        | `displacement` |
> | MEMB   | 0b1101        | `(abase) + displacement` |
> | MEMB   | 0b1110        | `(index)*2^scale + displacement` |
> | MEMB   | 0b1111        | `(abase) + (index)*2^scale + displacement` |
> 
> Note:
> 1. In the address computations above, a field in parentheses (e.g., (abase)) indicates that the value in the specified register is used in the computation.
> 2. The use of a reserved encoding causes an invalid opcode fault to be signaled.

### MEMA Format Addressing
The MEMA format provides two addressing modes:
- absolute offset
- register indirect with offset

The offset field specifies an unsigned byte offset from 0 to 4095.
The 80960MC manual prints 4096 as the upper bound here, but the 12-bit offset field cannot encode 4096.
The abase field specifies a global or local register that contains an address in memory. 
The address is interpreted as either a virtual address or a physical address depending on whether the processor is operating in virtual-addressing or physical-addressing mode, respectively.

For the absolute offset addressing mode (the mode bit is clear), the processor interprets the offset field as an offset from byte 0 of the current process address space. 
The abase field is ignored. Using this addressing mode along with the Ida instruction allows a constant of from 0 to 4095 to be loaded into a register.

For the register indirect with offset addressing mode (the mode bit is set), the value in the offset field is added to the address in the abase register. 
Setting the offset value to zero creates a register indirect addressing mode; however, this operation can generally be carried out faster by using the MEMB version of this addressing mode.

### MEMB Format Addressing
The MEMB format provides the following seven addressing modes:

- absolute displacement
- register indirect
- register indirect with displacement
- register indirect with index
- register indirect with index and displacement
- index with displacement
- IP with displacement

The abase and index fields specify local or global registers, the contents of which are used in the address computation. 
When the index field is used in an addressing mode, the processor automatically scales the value in the index register by the amount specified in the scale field.  
Table B-4 gives the encoding of the scale field. The optional displacement field is contained in the word following the instruction word. 
The displacement is a 32-bit, signed, twos complement value.

#### Table B-4: Encoding of Scale Field
>
> | Scale | Scale Factor (Multiplier) |
> | ---   | ---                       |
> | 0b000 | 1 |
> | 0b001 | 2 |
> | 0b010 | 4 |
> | 0b011 | 8 |
> | 0b100 | 16 |
> | 0b101 to 0b111 | reserved |
> 
> Note: The use of a reserved encoding causes an invalid opcode fault to be signaled.

For the `IP with displacement` mode, the value of the displacement field plus 8 is added to the
address of the current instruction.
