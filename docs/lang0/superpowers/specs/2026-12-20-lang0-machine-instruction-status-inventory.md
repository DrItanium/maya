# Lang0 machine-instruction status inventory
Status: Documentation inventory of the hand-maintained i960 list, not a new lang0 grammar or
instruction contract.

## Reading the inventory
The [i960 instruction list](../../../i960/InstructionList.md) records 201 machine-instruction rows.
This inventory partitions those rows by what the
[lang0 instruction and builtin reference](2026-12-10-lang0-instruction-and-builtin-reference.md)
already says: 165 are **catalog-only**, 32 have some **source-level discussion**, and four are
**lowering-only mentions**. A discussed instruction may still have only a working source
illustration or a family-level result/effect rule; it need not have a complete lang0 form. A
lowering mention does not establish a standalone lang0 operation. The catalog-only rows have no
specified individual lang0 source form in that reference; this is not a claim that the compiler
could never use the machine instruction.

Each row below groups machine mnemonics with the same format, architecture level, and documented
condition-code (CCR/AC.cc) write/read flags. `Yes/No` means writes but does not read condition
codes, and `No/Yes` means reads but does not write them. These are the list's machine-level
columns, not lang0 CCR-provenance or consumer contracts. For operands, opcodes, and source
reference pages, consult the i960 list. Neither that list nor this inventory establishes
lang0 availability, source arity, value type, result, fault behavior, or lowering for a candidate.

## Catalog-only machine instructions (165)
No individual lang0 source form is established for the following machine mnemonics. `lda` also
appears in the i960 list's non-exhaustive assembler `ldconst` lowering recipes, and `ret` is an
i960 return instruction; neither fact defines a standalone lang0 form. The established lang0
`call` operation likewise does not grant a source form to `calls`, `bal`, or another call-related
machine instruction.

| Format | Architecture | CCR writes/reads | Machine mnemonics |
| --- | --- | --- | --- |
| COBR | Core | Yes/No | `bbc`, `cmpobg`, `cmpobe`, `cmpobge`, `cmpobl`, `cmpobne`, `cmpoble`, `bbs`, `cmpibno`, `cmpibg`, `cmpibe`, `cmpibge`, `cmpibl`, `cmpibne`, `cmpible`, `cmpibo` |
| CTRL | Core | No/No | `ret`, `bal` |
| CTRL | Core | No/Yes | `bno`, `bg`, `bge`, `bl`, `ble`, `bo` |
| MEM | Core | No/No | `ldob`, `stob`, `bx`, `balx`, `ldos`, `stos`, `lda`, `ldl`, `stl`, `ldt`, `stt`, `ldib`, `stib`, `ldis`, `stis` |
| REG | Core | No/No | `notbit`, `andnot`, `setbit`, `notand`, `xor`, `or`, `nor`, `xnor`, `not`, `ornot`, `clrbit`, `notor`, `nand`, `subo`, `subi`, `shro`, `shrdi`, `shri`, `shlo`, `rotate`, `shli`, `mov`, `movl`, `movt`, `movq`, `atmod`, `atadd`, `modify`, `extract`, `modtc`, `modpc`, `calls`, `mark`, `fmark`, `flushreg`, `syncf`, `emul`, `ediv`, `mulo`, `remo`, `divo`, `muli`, `remi`, `modi`, `divi` |
| REG | Core | No/Yes | `alterbit` |
| REG | Core | Yes/No | `concmpo`, `concmpi`, `cmpinco`, `cmpinci`, `cmpdeco`, `cmpdeci`, `scanbyte`, `chkbit`, `synmov`, `synmovl`, `synmovq`, `synld`, `spanbit`, `scanbit` |
| REG | Numerics | No/No | `cvtir`, `cvtilr`, `scalerl`, `scaler`, `atanr`, `logepr`, `logr`, `remr`, `sqrtr`, `expr`, `logbnr`, `roundr`, `sinr`, `cosr`, `tanr`, `atanrl`, `logeprl`, `logrl`, `remrl`, `sqrtrl`, `exprl`, `logbnrl`, `roundrl`, `sinrl`, `cosrl`, `tanrl`, `cvtri`, `cvtril`, `cvtzri`, `cvtzril`, `movr`, `movrl`, `cpysre`, `cpyrsre`, `divr`, `muir`, `subr`, `addr`, `divrl`, `mulrl`, `subrl`, `addrl` |
| REG | Numerics | Yes/No | `dmovt`, `cmpor`, `cmpr`, `cmporl`, `cmprl` |
| REG | Numerics | Yes/Yes | `daddc`, `dsubc` |
| REG | Protected | No/No | `movqstr`, `movstr`, `inspacc`, `ldphy`, `fill`, `condrec`, `receive`, `send`, `sendserv`, `resumprcs`, `schedprcs`, `saveprcs`, `wait`, `signal`, `ldtime` |
| REG | Protected | Yes/No | `cmpstr`, `condwait` |

## Machine instructions with source-level discussion (32)
These are *not* catalog-only. The scope of each lang0 discussion differs; individual source
syntax, operand restrictions, and effects may still be open. The machine attributes below remain
those of the i960 list, not additional lang0 promises.

| Format | Architecture | CCR writes/reads | Machine mnemonics | Existing lang0 discussion |
| --- | --- | --- | --- | --- |
| COBR | Core | No/Yes | `testno`, `testg`, `teste`, `testge`, `testl`, `testne`, `testle`, `testo` | Test-if result and CCR dependency direction; final operand spellings and individual conditions open. |
| CTRL | Core | No/No | `b`, `call` | Source `b` transfer and target-first `call`; machine opcode/encoding choice is not a separate source choice. |
| CTRL | Core | No/Yes | `be`, `bne` | Established equal-/not-equal-condition branch-if heads and CCR-before-target order. |
| CTRL | Core | No/Yes | `faultno`, `faultg`, `faulte`, `faultge`, `faultl`, `faultne`, `faultle`, `faulto` | Fault-if effect/continuation and CCR-consumer direction; record/resumption details open. |
| MEM | Core | No/No | `ld`, `st`, `ldq`, `stq` | Common EFA, load/store effect, operand order, and result direction; individual source shapes incomplete. |
| REG | Core | No/No | `addo`, `addi` | Two-operand working illustrations and ordinary word-result direction; full operand/fault contracts open. |
| REG | Core | Yes/No | `cmpo`, `cmpi` | CCR-only result direction; full operand and condition-code semantics open. |
| REG | Core | Yes/Yes | `addc`, `subc` | Word and successor-CCR result projections; final source arity open. |
| REG | Numerics | No/No | `classr`, `classrl` | Unary binary32/binary64 or FP-register extended-real classification yields a materialized `sXYZ` ordinal; these write AC arithmetic status, not AC.cc. |

The `be` and `bne` source heads do not settle the other conditional-branch heads. A family-level
test-if or fault-if discussion does not automatically establish every machine mnemonic as a
separately spelled lang0 operation.

## Machine instructions mentioned only as lowering (4)
The reference names `modac` and `and` in the machine sequence for `read-cc`. An extended-real
function result in an i960 floating-point register uses `movre` to transfer its bits to the
return registers. The lang0 `call` operation can use machine `callx` for indirect or out-of-unit
targets. These mentions do not define standalone source forms.

| Format | Architecture | CCR writes/reads | Machine mnemonics |
| --- | --- | --- | --- |
| MEM | Core | No/No | `callx` |
| REG | Core | No/No | `and`, `modac` |
| REG | Numerics | No/No | `movre` |

## Assembler pseudo-instructions, separate from the 201 machine rows
The i960 list additionally records `bf` → `bno`, `bt` → `bo`, `faultf` → `faultno`,
`faultt` → `faulto`, `testf` → `testno`, and `testt` → `testo` as Core assembler
pseudo-instructions. Their formats are respectively CTRL for the four branch/fault aliases
and COBR for the two test aliases. The alias rows do not have independent CCR columns;
their underlying machine rows are `No/Yes`. No additional lang0 source heads follow from the
assembler aliases.

Assembler `ldconst src, dest` is also a Core pseudo-instruction, with REG or MEM lowering;
unlike those aliases, lang0 already establishes a separate unary source operation
`(ldconst <constant-expression>)`. Its machine sequence depends on the operand, so the i960
list supplies no single instruction format or CCR read/write pair for that pseudo-instruction.
