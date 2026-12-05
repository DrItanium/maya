# i960 macro instructions

Since the i960 is a RISC architecture (well RISC-like) it is necessary to describe some more complex concepts using several instructions.

For example, when emitting a nop the instruction underneath is actually: `mov g0, g0`. This is found the i960 Hx manual and is absolutely a safe thing to do.

# Semi-undocumented aspects of the register frame system

The instructions which manipulate the local register frame (call, callx, synmov, synmovl, synmovq, synld, syncf, ret, and a few others) will cause a stall if
there are any uncompleted instructions in the pipeline. So it is not possible for loads to local registers to commit their result to the wrong register frame.
