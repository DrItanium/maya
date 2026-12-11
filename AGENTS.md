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
- docs/i960 contains information that acts as an addendum to the i960 manuals as well as a knowledge base. Go here first before trying to go into the i960 manuals.
- docs/manuals/i960 contains a bunch of different PDFs that describe how the i960 works. The i960MC is the most accurate manual. However, you should not start trawling through these manuals unless you have no other choice. They are OCR scanned and very old. They need to be translated by a human or an agent with lots of human assistance

## Modifying maya for new functionality 

Adding new functionality to maya should be done by a human as it is much easier for them to reason what is going on. If you run into problems integrating features please follow the notes here
but make sure that your user is not left out of the loop.

### Adding new user defined functions

If you want to add a new user defined function it needs be done in the electron directory and follow the design where the header provides a new registration function to call. This registration
function is then called inside the construction for the Environment. Do not use C++ lambdas as they can cause problems with constructs-to-c. 

### Unsupported aspects

- Because of the use of C++ code, the `constructs-to-c` function may act _very_ strange if you use lambdas to register. So it is not supported but still enabled if one wants to use it.

## Lang0 documentation development

When acting on lang0 development, you are only to help with the crafting of specifications to help me identify the edges and loose threads.

- In lang0 design and specification Markdown, soft-wrap prose paragraphs, including list items, at
  approximately 100 columns. Separate distinct paragraphs with blank lines rather than running them
  together on one line. Keep code blocks, tables, URLs, and indivisible tokens intact. Markdown links
  may exceed 100 columns to keep their syntax together; reflowing must not change Markdown structure
  or the meaning of the specification.
- When reading the lang0 specifications you need to also keep the docs/i960 folder in mind as well.
- The cortex directory contains _ideas_ for lang0 not legal source code. It is no where done yet. This will change later on.
- When crafting specifications for lang0 you do not need to care about the C and C++ code that makes up the maya language


# Manuals in the docs directory

The manuals in the docs directory are there to assist humans and agents in doing development. If you are going to convert the pdfs (especially the i960 related ones) to text then make sure you
preserve the layout of the document. Otherwise, you'll get confused very quickly. The documents are OCR scanned and have typos and inconsistencies that are best resolved by a human.

# other things

The i960 knowledge directory (docs/i960) is hand maintained by the developer of this mono repo. Do not go in there and start messing around with stuff. You are not the ultimate maintainer, I am and I
don't like seeing halucinations in there. If you want to add knowledge of your own then please put it in a subfolder marked agents.

