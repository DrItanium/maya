# Floating Point / Numerics Architecture Information

The Numerics architecture level is a superset of the Core architecture level and provides Floating Point and decimal support. 
The decimal support isn't as big of a deal for us compared to the hardware Floating Point support. It provides the same FPU as found in the i386 
but it is not stack based. Instead it uses GPRS and provides four 80-bit (intel extended format) FP registers that can be used in place of GPRs.
It is not possible to directly load values into the FP registers. Instead you load a constant +1.0 or +0.0 in as a floating point literal or you transfer them using various kinds of
operations. 

The Numerics Architecture also expands the arithmetic controls (ac) register to provide support for a lot of new fields to control features of the FPU.

The FPU supports IEEE754 binary32 (real) and binary64 (long real) formats in addition to the 80-bit intel extended format.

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



