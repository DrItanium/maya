# lang0 and the Numerics Architecture

We really only care about the FPU portion of the Numerics architecture. The decimal component is just a bolt on feature we really don't care about.

See the i960 FloatingPoint.md (docs/i960/FloatingPoint.md) file for more generic portion of the numerics architecture in how it applies to the i960 itself.


## lang0 choices

Lang0 `ldconst` accepts a compile-time-known binary32 or binary64 value, including a signaling
NaN formed by explicitly viewing a same-width ordinal bit pattern as floating point. It
materializes the value with exactly the same type and bits; it does not quiet a signaling NaN,
perform numeric conversion, or set a floating exception flag. For either binary format, a
signaling NaN has an all-ones exponent, a nonzero fraction, and a clear most-significant fraction
bit. For example, the 32-bit ordinal pattern `0x7f800001` (decimal `2139095041`) viewed as
binary32 is a positive signaling NaN. The view and `ldconst` preserve that pattern; a subsequent
`classr` yields the ordinary ordinal `5` (`sXYZ = 0101`) on normal completion without a floating
exception. An arithmetic operation that later consumes the value follows the established masked
invalid-operation rule instead. The integer/ordinal bit pattern must be explicitly viewed as
binary32 or binary64 before supplying it as a floating constant to `ldconst`; this is not a new
floating literal spelling, an implicit bit reinterpretation, or an extended-real construction
rule. Exact physical loading and the remaining `ldconst` constant domain stay open.

Compiled and interpreted lang0 ensure that floating normalizing mode (AC bit 29) and all five
maskable floating-exception masks (AC bits 24–28) are enabled whenever a lang0 floating-point
operation runs. This preserves the active rounding mode (AC bits 30–31), inherited at program
entry, and does not clear the sticky floating exception flags (AC bits 16–20). There is no
source-level mask, flag-clearing, or fault-handler operation established here.

| Exception | AC flag | AC mask | Masked hardware behavior |
| --- | --- | --- | --- |
| Overflow | 16 | 24 | Round for the destination format under the active rounding mode; set the overflow flag. |
| Underflow | 17 | 25 | Produce a denormalized result. Exact denormalization does not signal underflow; inexact denormalization sets the underflow flag and also follows the inexact-mask rule. |
| Invalid operation | 18 | 26 | Set the invalid-operation flag and use the instruction's masked result; existing arithmetic signaling-NaN rules remain in force. |
| Zero divide | 19 | 27 | Produce correctly signed infinity and set the zero-divide flag. |
| Inexact | 20 | 28 | Store the rounded result and set the inexact flag when an inexact condition is signaled. |

With all five masks set, these floating exceptions use the processor's masked path rather than
diverting to a floating-point fault handler. This does not define every instruction-specific
result or every condition that raises a flag. Floating reserved encoding has **no mask or flag**
and can still fault, including for an invalid extended-real encoding; normalizing mode only
prevents a denormal operand from faulting solely because that mode was clear. Standard machine
faults also remain possible. Lang0 does not install a software handler or promise handler
resumption for those faults; their handling remains outside this mask policy. Source-decimal
literal overflow and underflow remain source errors, not masked runtime results. See the
[i960MC arithmetic controls and exception rules](../manuals/i960/271081-001_80960MC_Programmers_Reference_Manual_Jul88.pdf)
(pp. 7-11 and 7-21–7-27).

Layer 0 `classr` classifies a binary32 or extended-real operand; `classrl` classifies a binary64
or extended-real operand. Each form evaluates one operand once and directly yields a 32-bit ordinal
containing the four-bit `sXYZ` arithmetic-status field in bits 3–0, with bits 31–4 zero. An
extended-real operand uses a floating-point register with either instruction, not a binary32 or
binary64 GPR interpretation; when needed, bit-preserving `movre` places a three-register
extended-real value in an FP register without numeric conversion. The corresponding classification
instruction runs once, and the field is immediately read and extracted from AC. No separate
source-level arithmetic-status dependency or read form is established. The result is an ordinary
value that survives later AC changes, not a Boolean or an AC.cc/CCR reference. Neither
classification instruction raises a floating-point exception; general standard faults are
separate from that statement.

For `classr` and `classrl`, the AC arithmetic-status field spans bits 6–3 and has the form
`sXYZ`: bit 6 (`s`) is the sign of the source operand, while bits 5–3 (`XYZ`) encode its
class. The [i960MC manual](../manuals/i960/271081-001_80960MC_Programmers_Reference_Manual_Jul88.pdf)
lists class codes `000`–`110` on p. 17-32 but does not assign code `111`. This field
is distinct from AC.cc in bits 0–2.

| class bits (AC 5–3) | meaning |
| ------------------- | ------- |
| 0b000 | zero |
| 0b001 | denormal |
| 0b010 | normal |
| 0b011 | infinity |
| 0b100 | qNaN |
| 0b101 | sNaN |
| 0b110 | reserved operand |
| 0b111 | not assigned by the i960MC `classr`/`classrl` table |


For either classification form, zero-mask `modac 0, 0, <temp>` copies the full AC without
changing it, and `extract` selects AC bits 6–3 into the low four bits of the ordinal. This
read must follow the corresponding `classr` or `classrl` before another arithmetic-status
writer; the compiler/interpreter must preserve the same single-execution result. A normal
result therefore preserves the operand sign as bit 3 and its class code as bits 2–0.
