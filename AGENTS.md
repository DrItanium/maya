This repository contains code which combines the CLIPS programming language with a C++ based wrapper library called electron to create an enhanced version of CLIPS called "maya".
The cortex directory contains examples and on-going research that I am performing. 
The clips directory contains a snapshot of a CLIPS installation. Unless there are bugs to be fixed, you should not modify the source files here.
The electron directory contains the C++ interface to CLIPS which includes many different interesting features. 


## Adding new user defined functions

If you want to add a new user defined function it needs be done in the electron directory and follow the design where the header provides a new registration function to call. This registration
function is then called inside the construction for the Environment. Do not use C++ lambdas as they can cause problems with constructs-to-c. 

## Unsupported aspects

- Because of the use of C++ code, the `constructs-to-c` function may act _very_ strange if you use lambdas to register. So it is not supported but still enabled if one wants to use it.

