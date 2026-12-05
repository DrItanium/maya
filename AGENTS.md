# description
This repository contains code which combines the CLIPS programming language with a C++ based wrapper library called electron to create an enhanced version of CLIPS called "maya". It also acts
a monorepo-like design for various research efforts. This includes things like custom langauges or anything that would be written in maya/CLIPS

## project layout

The layout of this project is pretty simple but basically breaks different aspects into folders

- cmd/ contains the code for each executable that makes up maya
- cortex/ contains examples and on-going research that I am performing. 
- clips/ contains a snapshot of a CLIPS installation. Unless there are bugs to be fixed, you should not modify the source files here.
- electron/ contains the C++ interface to CLIPS which includes many different interesting features. This wrapper is meant to be tied to a specific version of CLIPS but not break compatibility with code that uses this library.
- docs/ contains documentation about various aspects of maya and other
- docs/lang0 design specs and language information about the lang0 language go here
- docs/manuals/i960 contains a bunch of different PDFs that describe how the i960 works. The i960MC is the most accurate manual. 
- docs/i960 contains information that acts as an addendum to the i960 manuals as well as a knowledge base

## Modifying maya for new functionality 

### Adding new user defined functions

If you want to add a new user defined function it needs be done in the electron directory and follow the design where the header provides a new registration function to call. This registration
function is then called inside the construction for the Environment. Do not use C++ lambdas as they can cause problems with constructs-to-c. 

### Unsupported aspects

- Because of the use of C++ code, the `constructs-to-c` function may act _very_ strange if you use lambdas to register. So it is not supported but still enabled if one wants to use it.

