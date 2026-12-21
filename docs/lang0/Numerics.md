# lang0 and the Numerics Architecture

We really only care about the FPU portion of the Numerics architecture. The decimal component is just a bolt on feature we really don't care about.

See the i960 FloatingPoint.md (docs/i960/FloatingPoint.md) file for more generic portion of the numerics architecture in how it applies to the i960 itself.


## lang0 choices

When it comes to lang0, we could generate NaNs that are signalling via ldconst if fraction is non zero but MSB of fraction is zero! bit 23, 52, and 63 respectively (for each format).

All floating point faults/exceptions should be handled in hardware and not a kick off to a fault handler! May change this later on. Normalizing mode should be active. Rounding mode? Not sure
yet what the default mode is. 

classification of numbers is interesting. Have to extract info out of ac to do anything with it. 


| arithmetic status bits | meaning | 
| ------                 | ------  |
| 0b000 | zero |
| 0b001 | denormal |
| 0b010 | normal |
| 0b011 | infinity |
| 0b100 | qNaN |
| 0b101 | sNaN |
| 0b110 | Reserved |
| 0b111 | Undefined |


We use modac plus extract to quickly pull out the arithmetic status bits. 


We need to mask as many of the floating point faults since our CPU should not stall when the value is not allowed. Normalizing mode _must_ be on since it prevents a whole class of hard to
diagnose and fix issues around normal and denormal values.
