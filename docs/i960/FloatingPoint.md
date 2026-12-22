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

We can actually come up with pseudo instructions that provide extended-real operations because of this design. 
It has to follow some rules though:

1. For the instruction to be considered an extended-real form it must involve a floating point register.
2. If all arguments to the instruction are floating point registers then it is a true extended-real operation. It is recommended to use the binary32/real forms of instructions for this
   purpose.
3. Floating point literals assume the type of the other argument (if it is a register), otherwise it takes the type of the destination.
4. If the destination is the only floating point register in the operation then view it as a converting operation where the result is computed with the type specified by the instruction and
   then _converted_ to extended-real at the end. 
5. If one of the source arguments is a FPR and the other is a GPR then the GPR is converted to 80-bit followed by the operation being performed at 80-bit precision. This _mixed precision_ form
   is useful for allowing easy adding of binary32/binary64 values with extended real values.
6. If the destination is a GPR then it is considered to be a _conversion_ operation at the _end_ of computation. Full extended-real computation is performed with the result being converted to
   the appropriate format. This is useful when you want to _fuse_ two operations together (computation + conversion) without losing the intermediate result.

Thus we can come up with the following example pseudo-instructions for operations which _only_ operate in extended real mode.


| operand                 | `src1` kind | `src2` kind | `dest` kind | actual instruction           | notes |
| -------                 | ----------- | ----------- | ----------- | ------------------------ --- | ----- |
| addre                   | FPR/FLIT    | FPR/FLIT    | FPR         | `addr ?src1, ?src2, ?dest`   |       |
| subre                   | FPR/FLIT    | FPR/FLIT    | FPR         | `subr ?src1, ?src2, ?dest`   |       |
| mulre                   | FPR/FLIT    | FPR/FLIT    | FPR         | `mulr ?src1, ?src2, ?dest`   |       |
| divre                   | FPR/FLIT    | FPR/FLIT    | FPR         | `mulr ?src1, ?src2, ?dest`   |       |
| classre                 | FPR         |             |             | `classr ?src1`               |       |
| cmpre                   | FPR/FLIT    | FPR/FLIT    |             | `cmpr ?src1, ?src2`          | one of the arguments must be a FPR otherwise error |
| cmpore                  | FPR/FLIT    | FPR/FLIT    |             | `cmpor ?src1, ?src2`         | one of the arguments must be a FPR otherwise error |
| cosre                   | FPR/FLIT    |             | FPR         | `cosr ?src, ?dest`           |       |
| sinre                   | FPR/FLIT    |             | FPR         | `sinr ?src, ?dest`           |       |
| cvtrei                  | FPR         |             | GPR         | `cvtri ?src, ?dest`          |       |
| cvtreil                 | FPR         |             | GPR         | `cvtril ?src, ?dest`         | dest is two registers |
| cvtzrei                 | FPR         |             | GPR         | `cvtzri ?src, ?dest`         |       |
| cvtzreil                | FPR         |             | GPR         | `cvtzril ?src, ?dest`        | dest is two registers |
| expre                   | FPR/FLIT    |             | FPR         | `expr ?src, ?dest`           |       |
| logbnre                 | FPR/FLIT    |             | FPR         | `logbnr ?src, ?dest`         |       |
| logepre                 | FPR/FLIT    |             | FPR         | `logepr ?src, ?dest`         |       |
| logre                   | FPR/FLIT    |             | FPR         | `logr ?src, ?dest`           |       |
| remre                   | FPR/FLIT    | FPR/FLIT    | FPR         | `remr ?src1, ?src2, ?dest`   | affects arithmetic status bits in AC register |
| roundre                 | FPR/FLIT    |             | FPR         | `roundr ?src1, ?dest`        |       |
| scalere                 | FPR/FLIT    | FPR/FLIT    | FPR         | `scaler ?src1, ?src2, ?dest` |       |
| sqrtre                  | FPR/FLIT    |             | FPR         | `sqrtr ?src, ?dest`          |       |
| tanre                   | FPR/FLIT    |             | FPR         | `tanr ?src, ?dest`           |       |
| atanre                  | FPR/FLIT    | FPR/FLIT    | FPR         | `atanr ?src1, ?src2, ?dest`  |       |
| cvtire                  | GPR/FLIT    |             | FPR         | `cvtir ?src, ?dest`          | 32-bit integer to extended-real |
| cvtilre                 | GPR/FLIT    |             | FPR         | `cvtilr ?src, ?dest`         | 64-bit integer to extended-real |
| incre                   | FPR/FLIT    |             | FPR         | `addre 1.0, ?src, ?dest`     |       |
| decre                   | FPR/FLIT    |             | FPR         | `subr 1.0, ?src, ?dest`      |       |
| minusre                 | FPR/FLIT    |             | FPR         | `cpyrsre ?src, 0.0, ?dest`   |       |
| absre                   | FPR/FLIT    |             | FPR         | `cpysre ?src, 0.0, ?dest`    |       |
| ldconstre -1.0          |             |             | FPR         | `cpyrsre 1.0, 0.0, ?dest`    |       |
| ldconstre -0.0          |             |             | FPR         | `cpyrsre 0.0, 0.0, ?dest`    |       |
| ldconstre [+2.0, +31.0] |             |             | FPR         | `cvtir ?src, ?dest`          | literal value pass through ?src |

NOTE: that FPR/FLIT is not the same as _freg/flit_ found in the manuals. It means a FPR or FLIT _only_.

## Higher-level concepts made up of instructions

### Numeric Conversion

When dealing with conversions between FP and non-FP formats the i960 makes it relatively easy to do the conversion.

Here are the conversions in a table that we care about:

| Input Format   | Output Format | 
| -------------- | ------------- |
| integer        | binary32      |
| integer        | binary64      |
| integer        | extended-real |
| long integer   | binary32      |
| long integer   | binary64      |
| long integer   | extended-real |
| binary32       | binary64      |
| binary32       | extended-real |
| binary32       | integer       |
| binary32       | long integer  |
| binary64       | binary32      |
| binary64       | extended-real |
| binary64       | integer       |
| binary64       | long integer  |
| extended-real  | binary32      |
| extended-real  | binary64      |
| extended-real  | integer       |
| extended-real  | long integer  |

For simplicity, an _integer_ is a 32-bit signed two's complement number and a _long integer_ is a signed 64-bit two's complement number.

#### 32-bit integer -> binary32 

```
cvtir ?src, ?dest 
```
NOTE: `?dest` must be a GPR to maintain 32-bit representation, `?src` must be a GPR or literal

Keep in mind that this conversion is capable of generating a `floating-inexact` exception.

If you are attempting to get a +0.0 or +1.0 in binary32 form then do the following instead:

```
movr 0.0, ?dest # will load the pattern for +0.0
movr 1.0, ?dest # will load the pattern for +1.0 
```

These special cases are _much_ faster than cvtir. You can then change the sign-bit with `setbit` to turn them negative. 


#### 32-bit integer -> binary64

Converting a 32-bit integer into a binary64 is not possible with a single instruction. Instead, here is the two instruction sequence:

```
cvtir ?src, ?temp 
movrl ?tmp, ?dest 
```
NOTE: `?temp` must be a FPR, `?src` must be a GPR or literal, `?dest` must be a GPR pair


#### 32-bit integer -> extended-real

This instruction will do 32-bit integer to extended-real conversion

```
cvtir ?src, ?dest 
```
NOTE: `?dest` must be a FPR, `?src` must be a GPR or literal

If you need to load +0.0, +1.0, -0.0, or -1.0 into an FPR then do _not_ use `cvtir` for this purpose. There are much faster versions:

```
movre 0.0, ?dest # load +0.0
movre 1.0, ?dest # load +1.0
cpyrsre 0.0, 0.0, ?dest # load -0.0
cpyrsre 1.0, 0.0, ?dest # load -1.0
```

#### 64-bit integer -> binary32

```
cvtilr ?src, ?dest
```

NOTE: `?dest` must be a GPR

Keep in mind that this conversion is capable of generating a `floating-inexact` exception. It is here for documentation purposes, it is not
known how useful such a form is in practice.

#### 64-bit integer -> binary64

It is not possible to convert a 64-bit integer into a binary64 in a single instruction. Instead, here is the two instruction sequence:

```
cvtilr ?src, ?temp 
movrl ?tmp, ?dest 
```

NOTE: `?temp` must be a FPR, `?src` must be a GPR pair, and `?dest` must be a GPR pair

If you are attempting to get a +0.0 or +1.0 in binary64 form then do the following instead:

```
movrl 0.0, ?dest # will load the pattern for +0.0 into the register pair
movrl 1.0, ?dest # will load the pattern for +1.0 into the register pair
```

These special cases are _much_ faster than. You can then change the sign-bit with `setbit` to turn them negative.

#### 64-bit integer -> extended-real

This instruction will do 64-bit integer to extended-real conversion. 

```
cvtilr ?src, ?dest 
```
NOTE: `?dest` must be a FPR, `?src` must be a GPR pair or literal


If the source value is a literal +0.0, +1.0, -0.0, or -1.0 then the more efficient method is to do:

```
movre 0.0, ?dest # load +0.0
movre 1.0, ?dest # load +1.0
cpyrsre 0.0, 0.0, ?dest # load -0.0
cpyrsre 1.0, 0.0, ?dest # load -1.0
```
#### binary32 -> binary64
This one is a two instruction sequence going through the floating point registers.
```
movr ?src, ?tmp
movrl ?tmp, ?dest 
```
NOTE: `?dest` is a GPR pair, `?src` must be a GPR or Floating Literal

#### binary32 -> extended-real

This one is pretty simple, it is a conversion routine
```
movr ?src, ?dest
```

NOTE: `?dest` must be a FPR, `?src` must be a GPR or Floating Literal

#### binary32 -> 32-bit integer

```
movr ?src, ?tmp # src is a register, tmp is a FP register
cvtri ?tmp, ?dest # dest is a register 
```

NOTE: this form can fault with an integer overflow fault if the result is too large for the destination format. The result that is stored is either maximum positive or maximum negative value.


#### binary32 -> 64-bit integer

```
cvtril ?src, ?dest
```
`?src` is a GPR or FPLiteral and `?dest` is a GPR pair. This version rounds according to the current rounding mode in the arithemetic
controls register. If that is not desired then there is a truncating version that will always round towards zero:

```
cvtzril ?src, ?dest
```

#### binary64 -> binary32
Same idea as the binary32 -> binary64 version but backwards

```
movrl ?src, ?tmp
movr ?tmp, ?dest
```

Where `?src` is a GPR pair or floating point literal. `?tmp` is a FPR, and `?dest` is a GPR.

#### binary64 -> extended-real

```
movrl ?src, ?dest
```

Where `?src` is a GPR pair or floating point literal, `?dest` is a FPR

#### binary64 -> 32-bit integer

```
movrl ?src, ?tmp
cvtri ?tmp, ?dest
```
Where `?src` is a GPR pair, `?tmp` is a FPR, and `?dest` is a GPR.

#### binary64 -> 64-bit integer

It is not possible to convert a binary64 into a 64-bit integer in a single instruction instead it requires two operations:

```
movrl ?src, ?tmp 
cvtril ?tmp, ?dest # dest is a register pair
```

NOTE: `?temp` must be a FPR, `?src` is a GPR register pair, and `?dest` is a GPR register pair
NOTE: this form can fault with an integer overflow fault if the result is too large for the destination format. The result that is stored is either maximum positive or maximum negative value.

#### extended-real -> binary32
```
movr ?src, ?dest
```

Where `?src` is an FPR and `?dest` is a GPR.

#### extended-real -> binary64

```
movrl ?src, ?dest
```

Where `?src` is an FPR and `?dest` is a GPR pair

#### extended-real -> 32-bit integer

There are two forms for this one. The first is where the rounding is determined by the rounding mode specified in the arithmetic controls:

```
cvtri ?src, ?dest
```

Where `?src` is an FPR, and `?dest` is a GPR.

There is a truncated version that always rounds to zero. This one ignores the rounding mode specified in the arithmetic controls.

```
cvtzri ?src, ?dest
```

Where `?src` is an FPR, and `?dest` is a GPR.


#### extended-real -> 64-bit integer


There are two forms for this one. The first is where the rounding is determined by the rounding mode specified in the arithmetic controls:

```
cvtril ?src, ?dest
```

Where `?src` is an FPR, and `?dest` is a GPR pair.

There is a truncated version that always rounds to zero. This one ignores the rounding mode specified in the arithmetic controls.

```
cvtzril ?src, ?dest
```

Where `?src` is an FPR, and `?dest` is a GPR pair.

### Compare and Branch forms

Unlike integer/ordinal types, there is no compare real and branch form as a single instruction. But we can demonstrate how they look as a
sequence of instructions:

#### branch if binary32 is unordered

This one is pretty interesting, we do a compare of our target value with 0.0. If it is any form of NaN then we branch.

```
cmpr 0.0, ?value
bno ?dest
```

where `?value` is a GPR

#### branch if binary64 is unordered

This one is pretty interesting, we do a compare of our target value with 0.0. If it is any form of NaN then we branch.

```
cmprl 0.0, ?value
bno ?dest
```

where `?value` is a GPR register pair

#### branch if extended-real is unordered

This one is pretty interesting, we do a compare of our target value with 0.0. If it is any form of NaN then we branch.

```
cmpr 0.0, ?value
bno ?dest
```

where `?value` is a FPR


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



