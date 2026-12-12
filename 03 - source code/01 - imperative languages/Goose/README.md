2026-12-12: work in progress

</br>

A new (*2026) and as fast as [Zig](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/01%20-%20imperative%20languages/Zig#zig) (as of 2026-12-12)
kid in town.

(both executables have obviously reached the theoretical minimum mean execution time of around 3 milliseconds on my testing system):

# Goose

https://github.com/aardappel/goose/tree/master

[Goose, by example](https://github.com/aardappel/goose/blob/master/docs/tutorial.md#goose-by-example)

</br>

## Idea of Goose

_A memory-safe systems language with no heap allocator, garbage collector, or lifetime annotations. In this repository's benchmarks, Goose runs faster than C++ and Rust while using less memory._

And what about [Zig](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/01%20-%20imperative%20languages/Zig#zig)?

</br> 

> Compiles to C and can call C. Goose compiles to one C file, so it runs wherever a C compiler does and calls C directly through _extern fn_. The bundled TinyCC backend compiles and runs a program in-process, with no build step.

from [Why Goose](https://github.com/aardappel/goose#why-goose).

</br> 

> Much of the speed comes from the memory model: no heap allocation or per-object teardown, contiguous data, narrow links, and enums sized for the variant they contain.
> Every index is bounds-checked, and the compiler removes checks it can prove unnecessary.

from [Where the speed comes from](https://github.com/aardappel/goose#where-the-speed-comes-from).

</br> 

Benchmarking has been done on Windows 11 (AMD64)) system, see at: [Environment](https://github.com/aardappel/goose/blob/master/bench/results.md#environment).

</br>

> Goose is new. What exists today is a whole-program compiler of about thirty thousand lines of C++, the specification, the standard library, the samples, and a test suite that CI runs on Windows,
> macOS and Linux with an extra sanitizer job.

from [Status](https://github.com/aardappel/goose/tree/master#status).

CI = Continuous Integration

</br>

## Installation tips

I took tarball file _goose-v2026.6-linux-x64.tar.gz_ from here: https://github.com/aardappel/goose/releases, unzipped it, and expanded my _$PATH_ environment variable in config file _~/.bashrc_ to the _goose_ executable.

</br>

tbd

</br>

##_end


