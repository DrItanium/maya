# Extension to argument passing to routines

In lang0, at layer0 you define the arguments that are going to be passed to it in terms of how many registers will be consumed
by that type. Anything that is smaller than four bytes will fit in a single register. At layer0, the largest types are 4 registers in size.

Anything larger than that needs to be passed by reference (generally a pointer but it doesn't have to be). 

When it comes to argument layout, lang0 uses a _packed_ design (by default) where arguments are packed one after another even if it isn't optimal for the i960
itself. The programmer can opt for an _aligned_ parameter for a given multi-register type which will introduce some new rules. Applying this to a single register 
value will not cause arguments smaller than a register to get packed together. It is up to the programmer to do that. 

When the programmer opts for a parameter to be _aligned_ it states that instead of choosing the next available register to use as the base, it will look for the 
next aligned register given its requirements. Any register that is _skipped_ over is moved over into the set of registers used for internal operations. 

> The compiler will never rearrange arguments since that isn't consistent nor easy to debug by a programmer. 

If a type won't fit in the set of remaining registers then it is added to the wildcard's internally but is denoted as a variable externally. It is up to the
compiler to manage this 


Normally, the compiler will just do what is explicitly stated by the code but it isn't afraid to tell the user if the layout of arguments is sub-optimal. 

## Argument Register Allocation Algorithm

There are two argument register allocation algorithms to use based on the type of argument. By default arguments are "packed" but can also be explicitly marked as "aligned".

Both algorithms operate on a g0-g11 model where you start from g0 and work your way through the set of registers until you run out of registers for binding or arguments. When you run out of
arguments but not registers then it means all registers that are left in the argument set are free for use by the function. 

The algorithm is as follows given an argument:

1. Determine the number of registers required for the argument
2. From the set of free argument registers choose the next argument that meets the requirements of the given mode (see the modes below for more detail)
3. If any registers are skipped over in this process, then add them to the list of free registers the register allocator can use for whatever.
4. If there are not enough registers left to allocate for a given type then add the type to the internal argument storage block and mark all of the remaining registers as free. 
5. Repeat until you have resolved all arguments.

Once allocation is complete if the argument storage block was used then it is necessary to count how many 32-bit words were allocated and use that as a base for g13. 

### Packed (default) mode

When choosing the register to start the argument choose the first free register in order from g0-g11 that is left.

### Aligned mode

When choosing the register to start the argument choose the first free register that is divisible by the width of the type. For two register types the base register must be even (0, 2, 4, 6, 8, 10). 
For three and four register types, the base register must be divisible by four (0, 4, 8). 


