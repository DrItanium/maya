# Floating Point / Numerics Architecture Information

The Numerics architecture level is a superset of the Core architecture level and provides Floating Point and decimal support. 
The decimal support isn't as big of a deal for us compared to the hardware Floating Point support. It provides the same FPU as found in the i386 
but it is not stack based. Instead it uses GPRS and provides four 80-bit (intel extended format) FP registers that can be used in place of GPRs.
It is not possible to directly load values into the FP registers. Instead you load a constant +1.0 or +0.0 in as a floating point literal or you transfer them using various kinds of
operations. 

The Numerics Architecture also expands the arithmetic controls (ac) register to provide support for a lot of new fields to control features of the FPU.

The FPU supports IEEE754 binary32 (real) and binary64 (long real) formats in addition to the 80-bit intel extended format.

Internally, the FPU operates exclusively on 80-bit extended real format instructions. 


## Constants and Arguments to floating point instructions

Unlike the normal instructions, the i960 floating point instructions support
using GPRs, FPRs, and FP literals. This is found in [Instruction Reference](InstructionList.md).

What is important to note is that if you ever mix a FPR into the instruction
encoding then you are denoting a conversion to do an extended-real/80-bit
operation in some form.

If one of the source registers is a FPR then you telling the processor that you
want to do a full 80-bit operation. The documents state that this is _mixed
precision_. The following combinations denote what is possible and not:

| `src1` kind   | `src2` kind   | valid? |
| -----------   | -----------   | ------ |
| binary32      | binary32      | Yes    |
| binary64      | binary32      | Not possible     |
| binary32      | binary64      | Not possible     |
| binary32      | extended real | Yes |
| binary64      | binary64      | Yes |
| extended real | binary64      | Yes |
| binary64      | extended real | Yes |
| extended real | extended real | Yes |
| extended real | binary32      | Yes |


This is why there are no extended-real versions of instructions as you can just leverage mixed precision to do the same thing. 

When the destination is an FPR then the result will be in valid 80-bit format.
From what I can tell the processor will convert the result to 80-bit if the
source operands were both in GPRs or FP literals. Let's extend the table some more because of this.

| execution kind | `src1` kind   | `src2` kind   | `dest` kind | computation   | saves as |
| -------------- | -----------   | -----------   | ----------- | -----------   | -------- |
| binary32       | GPR           | GPR           | GPR         | binary32      | binary32 |
| binary32       | FP Literal    | GPR           | GPR         | binary32      | binary32 |
| binary32       | GPR           | FP Literal    | GPR         | binary32      | binary32 |
| binary32       | FP Literal    | FP Literal    | GPR         | binary32      | binary32 |
| binary32       | FPR           | GPR           | GPR         | extended-real | binary32 |
| binary32       | GPR           | FPR           | GPR         | extended-real | binary32 |
| binary32       | FPR           | FPR           | GPR         | extended-real | binary32 |
| binary32       | FP Literal    | FPR           | GPR         | extended-real | binary32 |
| binary32       | FPR           | FP Literal    | GPR         | extended-real | binary32 |
| binary32       | GPR           | GPR           | FPR         | extended-real | extended-real |
| binary32       | FP Literal    | GPR           | FPR         | extended-real | extended-real |
| binary32       | GPR           | FP Literal    | FPR         | extended-real | extended-real |
| binary32       | FPR           | GPR           | FPR         | extended-real | extended-real |
| binary32       | GPR           | FPR           | FPR         | extended-real | extended-real |
| binary32       | FPR           | FPR           | FPR         | extended-real | extended-real |
| binary32       | FP Literal    | FPR           | FPR         | extended-real | extended-real |
| binary32       | FPR           | FP Literal    | FPR         | extended-real | extended-real |
| binary32       | FP Literal    | FP Literal    | FPR         | extended-real | extended-real |
| binary64       | GPR           | GPR           | GPR         | binary64      | binary64 |
| binary64       | FP Literal    | GPR           | GPR         | binary64      | binary64 |
| binary64       | GPR           | FP Literal    | GPR         | binary64      | binary64 |
| binary64       | FP Literal    | FP Literal    | GPR         | binary64      | binary64 |
| binary64       | FPR           | GPR           | GPR         | extended-real | binary64 |
| binary64       | GPR           | FPR           | GPR         | extended-real | binary64 |
| binary64       | FPR           | FPR           | GPR         | extended-real | binary64 |
| binary64       | FP Literal    | FPR           | GPR         | extended-real | binary64 |
| binary64       | FPR           | FP Literal    | GPR         | extended-real | binary64 |
| binary64       | GPR           | GPR           | FPR         | extended-real | extended-real |
| binary64       | FP Literal    | GPR           | FPR         | extended-real | extended-real |
| binary64       | GPR           | FP Literal    | FPR         | extended-real | extended-real |
| binary64       | FPR           | GPR           | FPR         | extended-real | extended-real |
| binary64       | GPR           | FPR           | FPR         | extended-real | extended-real |
| binary64       | FPR           | FPR           | FPR         | extended-real | extended-real |
| binary64       | FP Literal    | FPR           | FPR         | extended-real | extended-real |
| binary64       | FPR           | FP Literal    | FPR         | extended-real | extended-real |
| binary64       | FP Literal    | FP Literal    | FPR         | extended-real | extended-real |


A good rule is that if the FP instruction has a FPR as its destination then the
result will be in extended-real format.  If you ever _use_ an FPR as a source
operand then the instruction will become an extended-real operation. If the
destination is a GPR then the result will be converted to match the instruction
kind regardless of how it is computed internally. This _mixed precision_ is the
reason why there are almost no extended-real specific instructions. This means
that the operands define the style of computation not the action to apply (the
operation itself describes that).

## Numerics Operations which modify parts of the AC register

- classr : classify real | bits [3, 6] are affected by this routine. The field is known as arithmetic status
- classrl : classify long real | bits [3, 6] are affected by this routine. The field is known as arithmetic status. 

`classr 0.0` will zero the arithmetic status bits

The arithmetic status bits with classr/rl are sXYZ where s is the sign bit of the number being classified and the MSB of the field. 
These bits take a different form for the other instructions that affect the arithmetic status bits.

Here is the table for classr/rl's output:

| class bits (AC 6–3) | meaning |
| ------------------- | ------- |
| s000 | zero |
| s001 | denormal |
| s010 | normal |
| s011 | infinity |
| s100 | qNaN |
| s101 | sNaN |
| s110 | reserved operand |
| s111 | not assigned by the i960MC `classr`/`classrl` table |


Doing an extended real classification is as simple as doing `classr fp0`
instead of a gpr.  Technically classrl will do the exact same thing but I see
that classrl is slower but I don't know if that applies to extended-real. 

So if you use a floating point register instead of a gpr, classr will do extended real classification. 

## comparisons

new instructions `cmpr`, `cmprl`, `cmpor`, and `cmporl` are introduced to allow
one to compare floating point values.  The difference between them is that the
`cmpor*` forms will generate a `floating invalid-operation exception` if there
is a NaN in either operand.  The `cmpr*` forms are the same but do not generate
the exception. 

Unlike the integer/ordinal compare operations there is a fourth state that can be recorded into the ac.cc field.

| condition code | comparison |
| -------------- | ---------- |
| 100            | `src1` < `src2` |
| 010            | `src1` == `src2` |
| 001            | `src1` > `src2` |
| 000            | if either `src1` or `src2` is a NaN |


This fourth state is where the `bo` and `bno` instructions get their names.
`bo` stands for `branch if ordered` and `bno` stands for `branch if unordered`.
This means we can easily identify NaN values by doing a sequence like:

`cmpr 0.0, 


## Other stuff 

- signalling NaNs (sNaN) has MSB of fraction portion clear
- quiet NaNs (qNaN) has MSB of fraction portion set

An sNaN triggers an invalid-operation exception when used. Whereas, qNaNs are allowed to propagate through. 

sNaN and qNaN are the values above and below the INFINTIY values. NaNs are infinity {sign doesn't really matter} where fraction is _not_ zero.

The arithmetic controls expose a bunch of other features for the numerics architecture including:

Normalizing mode. When set in ac, you are allowed to use normalized or denormalized values as operands regardless of type. Disabling it allows a `floating-point reserved-encoding fault` to be
generated and leaves the destination unchanged. Allows software to do its own unnormalized arithmetic in software. 

sNaNs can be implicitly converted to qNaN by setting the `floating invalid-operation mask` bit in AC. Otherwise the processor raises the `floating invalid-operation fault` and no result is
stored in dest. 

Here is the idea behind the mask fields in ac (or elsewhere). 

> When the mask is set, the corresponding flag field is set as well! 


CPU generates a standard qNaN w/ fraction of 1000...000. Other bit patterns in the qNaN space are free to be used by the programmer/system for other uses! 

Floating divide by zero can be masked to generate a correctly signed infinity. The corresponding flag will be set as well.


The mask for `invalid-operation exception` being set will generate proper out of range values. The flag field will get set



