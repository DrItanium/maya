# lang0 : a higher level wrapper around i960 assembly using CLIPS syntax

lang0 is my attempt to create an interactive/compiled language that makes it possible to write i960 assembly that maintains relationships between the instructions.
Normally, assembly is one statement after another that requires the programmer to keep track of what is going on in their head. lang0 is designed to make that association trivial to
understand. Using CLIPS/LISP syntax makes this very easy to do.

It is not a LISP-like language because I find the concept of linked-lists as a core data structure to be quite gross. 
I also want to be able to maintain the concepts of SYMBOLS and STRINGS having special meaning within the language itself.

The [lang0 philosophy](philosophy.md) describes how source layout, local scope, and point-of-use choices should make these relationships explicit.
