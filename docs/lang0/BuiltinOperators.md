# Builtin lang0 operations

At layer 0, lang0 uses the concept of builtin-operations are fairly thin layers over i960 instructions (or concepts).
This document details some of the builtin operations and their rationale.

## Direct Register Manipulators

Generally, lang0 does not allow direct access to i960 registers. The exceptions are `g14`, `fp`,
`rip`, `pfp`, and `sp`, which can be accessed through `get-register` and `set-register`.

These five registers are exactly the set the compiler's register allocator must never assign to
ordinary values or temporaries. This restriction applies even when a particular use of `g14`
would otherwise be safe. It does not prohibit their hardware-defined roles or explicit access
through these builtins.

There are some caveats to this:

1. They are _local_ to the routine that they are accessed/used in. If you want to pass them to another routine then you
   must pass them as an argument to that routine.
2. Attempts to access registers beyond the ones listed is an error!
3. Accessing these registers creates a fix-point in the layout of the function body. Anything that comes after the
   accessing cannot be moved above.

### The `get-register` routine

Get the content of the given register and place it into the expression tree. This is non-destructive. It is an error if
anything but those five names are used.

Syntax: 
```lisp
(get-register {g14, fp, rip, pfp, sp})
```



### The `set-register` routine

Makes the given register the destination of the given expression behind ?value. You can nest expressions
directly if so desired. Only the five registers described are valid register targets

Syntax: 

```lisp
(set-register {g14, fp, rip, pfp, sp} 
              ?value)
```



### The `preserve-globals` routine

Denotes that the global register g0-g14 need to be saved, the provided body executed, and then those registers are
restored. This form is most useful when dealing with fault and interrupt handlers. It is not defined exactly how the
save is performed but if possible a combination of local registers and the stack will be used. If there is not enough
locals then the stack will be utilized fully.

Syntax:

```lisp
(preserve-globals <body>)
```

NOTE: This function affects the register allocator inside the body. The allocator is free to throw its hands up if it
gets too complicated. 


### The `stack-alloc` routine

Bumps the stack pointer ahead by the specified amount and then returns the old stack pointer location. 

```lisp
(stack-alloc ?size)
```
`?size` can be an expression or signed constant.  If the size is a constant zero after compile-time evaulation then the
compiler will generate a warning. If it is a raw 0 then it will generate an error. The rationale behind that is you are
being sleazy when you do that. By forcing a level of indirection then you are stating you know it is strange and please
keep going. 

If you do not save the result then it is basically a stack-alignment operation. Wrap it in a discard if that is the
goal. 

Because of how the i960 works, you do not need to "deallocate" the stack allocation unless you need to for some reason.
If so then just provide a negative value. But the compiler will generate warnings and attempt to stop you if you get too
crazy!

## Routine declaration

The `routine` operation defines a body of reusable code that is visited via the `call` operator. It has a name
associated with it that other functions can use to call it. Argument and result transport follow
the packed-by-default lang0 calling convention; fixed parameters can request `ALIGNED` transport,
but the routine cannot declare an arbitrary register layout.

```lisp

(routine [name] ; required INSTANCE_NAME token
         ?doc-string ; required string literal, including ""
         (result ?type) ; or (result ?type ?register-count)
         ($?args) ; fixed (?name ?type [ALIGNED]) parameters, optionally ending in ($?rest ?word-type)
         $?body ; the actual contents of the function. Last expression returns its value (so remember to discard)
         )
```

The result type determines the number of return registers, including zero for `void` or `VOID`,
which are equivalent spellings. If a count is supplied, it must match the type's fixed footprint.
Unmarked fixed arguments use consecutive `g0`–`g11` registers in parameter order.
An `ALIGNED` two-word fixed argument starts at an even register base; a marked three-
or four-word argument starts at a base divisible by four, skipping any intervening
argument registers. A one-register `ALIGNED` argument is unchanged. An argument
that cannot fit after alignment and all later fixed arguments use the wildcard block
without splitting; unmarked arguments use consecutive 32-bit slots, while marked
arguments receive the padding needed for even or four-slot-aligned block offsets.
A final typed `$?rest` parameter captures zero or more additional arguments of its
declared 32-bit source type; they always use that block, even when registers are free.
It cannot carry `ALIGNED`, and no parameter may follow it. `g12` points to the
16-byte-aligned block, and `g13` counts its used extent in 32-bit slots, including
padding before aligned spilled fixed arguments but excluding trailing unused storage.
The wildcard starts after the statically known padded fixed portion; subtracting its
slot extent from `g13` gives the number of wildcard elements. With no slots, `g13`
is zero and `g12` is ignored. Passing `$?rest` as one ordinary multifield argument
copies its two-word pointer/count descriptor into its fixed-argument location; it
does not expand the elements. `routine` and `extern-routine` must agree on each fixed
parameter's resolved source type and alignment modifier. There is no arbitrary
per-routine argument-register layout declaration for either.

The documentation string immediately follows the routine name. It is mandatory even when the
routine needs no additional documentation: use `""` to state that intent explicitly. Omitting
the string, or placing the result declaration before it, is an error. A bodyless
`extern-routine` uses the same header shape, including a required documentation string.
Its documentation string need not match the corresponding `routine` string; either may be
`""` independently without causing a declaration error.

