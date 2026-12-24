# Integer to string conversions

Not all general purpose, high-level programming languages, including their officially maintained libraries, provide inbuilt functions to convert an unsigned 16-bit integer number into its 
representations as a:

- **binary string**, including padding to 16 characters with leading "0"'s if needed, and
- **hexadecimal string**, including padding to 4 characters with leading "0"'s if needed, and only using lowercase letters "a" to "f".

In no corner of my microbenchmark program I employed more **user defined functions** than for these two functionalities (which already feature multi-functionalities).

Some languages, including young ones, provide inbuilt functions to do all jobs on an integer input number, some other languages, including very old ones, don't provide any official solutions at all.

Some languages only partly provide the required functionalities, often with lacking the padding with leading zeros.

In order to provide some overview of this messy situation, I created another language list as to be seen below.

<br/>

By the way: a clever implementation of above functionalities can have a surprisingly high impact; see at [String padding](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/README.md#string-padding):

> Integrated string padding on the left hand side of mandatory string variables _bits_x_str_ to 16 characters of '0' and '1' and _bits_hex_str_ (or similarly named) to 4 characters of '0' to 'f' can also have a major effect on execution speed at some implementations.
>
> For example, in the Haskell implementation this measure alone brought down program execution time by over 40%!

<br/>

programming language | integer to binary string | integer to hexa-decimal string | string padding with leading zeros | comment
--- | --- | --- | --- | ---
Ada (GNAT) | **user defined function** | **user defined function** | implicitly done with a preset result string "0000000000000000" or "0000" respectively | 2026-08-17: refactored both user defined functions for better efficiency
AssemblyScript | inbuilt function | inbuilt function | inbuilt function in both cases |   
Awk (GNU) | **user defined function** | inbuilt function with explicit string padding | the user defined function algorithm does the string padding implicitly (faster than using extra function _sprintf("%016d", ...)_ for padding)  | 2026-08-17: user defined function _integer_to_bin_string_ looks efficient
Ballerina | **user defined function** | inbuilt function | inbuilt function in both cases | 2026-08-18: refactored the user defined function for better efficiency
C | inbuilt function | inbuilt function | inbuilt function in both cases | 
C++ | inbuilt function | inbuilt function | inbuilt function in both cases | 
C3 | inbuilt function | inbuilt function | inbuilt function in both cases | 
C# | inbuilt function | inbuilt function | inbuilt function in both cases | 
Chapel | inbuilt function | inbuilt function | inbuilt function in both cases | The _.format()_ function has a lot of overhead and is thus very slow only!
Clojure | inbuilt function | inbuilt function | extra **user defined function** at integer to binary string conversion; implicitly done at integer to hexa-decimal string conversion | 
COBOL (GnuCOBOL) | **user defined procedure** | **user defined procedure** | implicitly done with a preset result string "0000000000000000" or "0000" respectively | 2026-08-18: user defined procedures look efficient
CoffeeScript | inbuilt function | inbuilt function | inbuilt function in both cases | 
Common Lisp | inbuilt function | inbuilt function | inbuilt function in both cases | 
Crystal | inbuilt function | inbuilt function | inbuilt function in both cases | 
Curry (KiCS2) | **user defined function** | the same **user defined function** | another, but same **user defined function** in both cases | 
D | inbuilt function | inbuilt function | inbuilt function in both cases | 
Dart | inbuilt function | inbuilt function | inbuilt function in both cases | 
Dylan | inbuilt function | inbuilt function | inbuilt function in both cases | 
Eiffel, Liberty | **user defined function** | **user defined function** | implicitly done at each user defined function | 
Factor | inbuilt function | inbuilt function | inbuilt function in both cases | 
Forth (Gforth) | **user defined function** | **user defined function** | implicitly done at each user defined function | 
Fortran (GNU) | inbuilt function | inbuilt function | inbuilt function in both cases | user defined function to convert the final, big hexadecimal string into lower case
FreeBASIC | inbuilt function | inbuilt function | inbuilt function in both cases | 
(Object) Free Pascal | inbuilt function | inbuilt function | inbuilt function in both cases | 
Gleam | inbuilt function | inbuilt function | inbuilt function in both cases | 
Go | inbuilt function | inbuilt function | inbuilt function in both cases | 
Goose | inbuilt function | inbuilt function | inbuilt function in both cases | 
Groovy | inbuilt function | inbuilt function | inbuilt function in both cases | 
Haskell | **user defined function** | **user defined function** | implicitly done at each user defined function | 
Haxe |  **user defined function** | inbuilt function | integrated in user defined function for integer to binary string conversion; using inbuilt function at integer to hexa-decimal string conversion | 
Hy | inbuilt function | inbuilt function | inbuilt function in both cases | 
Inko | **user defined function** | **user defined function** | implicitly done with a preset result string "0000000000000000" or "0000" respectively | 2026-08-17: refactored both user defined functions for better efficiency
J | inbuilt function | inbuilt function | inbuilt function in both cases | 
Java | inbuilt function | inbuilt function | inbuilt function in both cases |
Julia | inbuilt function | inbuilt function | inbuilt function in both cases |
Koka | **user defined function** | inbuilt function | integrated in user defined function for integer to binary string conversion; using inbuilt function at integer to hexa-decimal string conversion 
Kotlin | inbuilt function | inbuilt function | inbuilt function in both cases | 
Lua |  **user defined function** | inbuilt function | inbuilt function in both cases | 
Mercury | inbuilt function | inbuilt function | inbuilt function in both cases |
Modula-2 (GNU) | **user defined procedure** | **user defined procedure** | integrated in both user defined procedures |
Modula-3 (CM3) | inbuilt function | inbuilt function | inbuilt function in both cases |
Mojo | inbuilt function | inbuilt function | inbuilt function in both cases |
Nim | inbuilt function | inbuilt function | inbuilt function in both cases |
Oberon (OBC) | **user defined function** | **user defined function** | implicitly done at each user defined function |
OCaml | **user defined function** | inbuilt function | implicitly done at integer to binary string conversion; using inbuilt function at integer to hexa-decimal string conversion | 
Odin | inbuilt function | inbuilt function | inbuilt function in both cases |
Perl 5 | inbuilt function | inbuilt function | inbuilt function in both cases |
PHP | inbuilt function | inbuilt function | inbuilt function in both cases |
Picat | inbuilt function | inbuilt function | **user defined function** in both cases |
Pike | inbuilt function | inbuilt function | inbuilt function in both cases |
Pony | **user defined function** | **user defined function** | implicitly done at each user defined function |  
PowerShell | inbuilt function | inbuilt function | inbuilt function in both cases |
Prolog, SWI | inbuilt function | inbuilt function | inbuilt function in both cases |
PureScript | inbuilt function | inbuilt function | **user defined function** in both cases |
Python | inbuilt function | inbuilt function | inbuilt function in both cases |
Roc | **user defined function** | **user defined function** | implicitly done at integer to binary string conversion; using inbuilt function at integer to hexa-decimal string conversion | 
Ruby | inbuilt function | inbuilt function | inbuilt function in both cases |
Rust | inbuilt function | inbuilt function | inbuilt function in both cases |
Scala | inbuilt function | inbuilt function | implicitly done with a preset result string "0000000000000000" or "0000" respectively
Scheme, Bigloo | **user defined function** | **user defined function** | integrated in both user defined functions |
Scheme, Racket | **user defined function** | **user defined function** | integrated in both user defined functions |
Smalltalk (GNU) | **user defined function** | **user defined function** | integrated in both user defined functions |
Standard ML (MLton) | **user defined function** | **user defined function** | integrated in both user defined functions |
Swift | inbuilt function | inbuilt function | **user defined function** in both cases | 
Tcl | inbuilt function | inbuilt function | inbuilt function in both cases |
TypeScript | inbuilt function | inbuilt function | inbuilt function in both cases |
V | **user defined function** | **user defined function** | integrated in both user defined functions |
Zig | inbuilt function | inbuilt function | inbuilt function in both cases |

<br/>

## Fast nibble-based solutions for integer to binary and hexadecimal string conversions

In case that a programming language is missing an inbuilt or 3rd party function to convert (unsigned) 16 bit integer numbers into their binary string representations, Goole AI suggested a speedy algorithm
based on using precomputed 4-bit nibbles from "0000" to "1111", which makes these conversions instant (O(1)) lookups:

[A much faster user defined function integer_to_bin_string() with precomputed 4-bit nibbles](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/02%20-%20functional%20languages/Koka/README.md#a-much-faster-user-defined-function-integer_to_bin_string-with-precomputed-4-bit-nibbles) (*)

The same idea also works for converting (unsigned) 16 bit integer numbers into their hexadecimal string representations. However, and as above table shows, more languages feature a ready solution for this kind of conversion, a solution which may also be competitively fast (and not being restricted to unsigned 16 bit integer numbers).

However, I didn't implement this Google AI algorithm in any language implementation (and won't do it):

> ...to not start another execution speed optimization circus for the numerous programming languages (19 times as of 2026-12-05!) which don't have an inbuilt function for converting an integer value into its binary string representation.

from (*).

##_end
