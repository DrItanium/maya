# lang0 and the Numerics Architecture

We really only care about the FPU portion of the Numerics architecture. The decimal component is just a bolt on feature we really don't care about.

See the i960 FloatingPoint.md (docs/i960/FloatingPoint.md) file for more generic portion of the numerics architecture in how it applies to the i960 itself.


## lang0 choices

When it comes to lang0, we could generate NaNs that are signalling via ldconst if fraction is non zero but MSB of fraction is zero! bit 23, 52, and 63 respectively (for each format).

All floating point faults/exceptions should be handled in hardware and not a kick off to a fault handler! May change this later on. Normalizing mode should be active. Rounding mode? Not sure
yet what the default mode is. 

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


We need to mask as many of the floating point faults since our CPU should not stall when the value is not allowed. Normalizing mode _must_ be on since it prevents a whole class of hard to
diagnose and fix issues around normal and denormal values.
