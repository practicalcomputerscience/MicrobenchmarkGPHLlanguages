Take the information of this page with a grain of salt. In the end, all programming languages are ecosystems where most probably some parts have been written in one or more other programming languages.

<br/>

# Language dependencies

After implementing the microbenchmark program in [Odin](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/01%20-%20imperative%20languages/Odin#odin),
I tumbled over this sentence, when I started to read about [Nim](https://nim-lang.org/), another "statically typed compiled systems programming language":

> The Nim compiler needs a C compiler in order to compile software.

Then I had this question:

> How can a high-level programming language truly succeed an older high-level programming language, when it depends on it?

Thus, every time the underlying high-level programming language makes a change,
there's more or less the latent danger that the dependent high-level programming language may be up for a change too, also indirectly for the source code written in the dependent language.

Here's an interesting article on self-hosting and "dogfooding" in compiler building from 2022 (*): [Goodbye to the C++ Implementation of Zig](https://ziglang.org/news/goodbye-cpp/#:~:text=How%20we%20used%20WebAssembly%20to%20annihilate%2080%2C000,one%2C%20written%20in%20250%2C000%20lines%20of%20Zig.)

<br/>

So, I started to compile another table, where I try to list some main dependencies:

dependent programming language | underlying programming language or environment | comment
--- | --- | ---
Ada (GNAT) | C for the GCC (GNU Compiler Collection, that is the _gcc_ compiler) or the LLVM (that is the _clang_ compiler frontend usually) back end compilation families | GNAT = GNU NYU Ada Translator; for GCC see: https://ftp.gnu.org/gnu/gcc/
APL (GNU) | C++ | https://aplwiki.com/wiki/GNU_APL
AssemblyScript | Binaryen, "a compiler and toolchain infrastructure library for WebAssembly, written in C++" | https://github.com/WebAssembly/binaryen
Awk (GNU) | C; partly self-hosted | https://github.com/sbdtu5498/gawk/tree/master
Ballerina | current "jBallerina" is implemented in Java; "The long-term goal of the nBallerina project is to create a new compiler for the Ballerina language that is written in Ballerina and can generate native code using LLVM." | https://github.com/ballerina-platform/nballerina, https://ballerina.io/learn/ballerina-ffi/
C / C++ | C for GCC or LLVM, with both requiring a working C++ compiler version and having numerous other dependencies | only C++ is self-hosted to some extent nowadays, not even C anymore with GCC and LLVM (**); as of January 2026, about 29% of the gcc compiler is still written in C: https://github.com/gcc-mirror/gcc
C# | the C# compiler, _csc.exe_ or named _Roslyn_, is self-hosted nowadays; Microsoft's .NET Framework (CLR = Common Language Runtime) is then used to run the compiled Common Intermediate Language (CIL) code by Just-In-Time (JIT) compilation into native machine code | [Roslyn Compiler](https://github.com/dotnet/roslyn/tree/main/docs/compilers#roslyn-compiler)
C3 | C for LLVM | [Compiling on Ubuntu 24.04 LTS](https://github.com/c3lang/c3c#compiling-on-ubuntu-2404-lts)
Chapel | C++ for LLVM and clang | [Building From Source](https://chapel-lang.org/docs/usingchapel/QUICKSTART.html#building-from-source)
Clojure | Clojure's core for the JVM is written exclusively in [Java](https://github.com/clojure/clojure/tree/master/src/jvm/clojure), while the [core Clojure language](https://github.com/clojure/clojure/blob/master/src/clj/clojure/core.clj) is then exclusively written in Clojure, so it's partly self-hosted | the Java compiler itself is completely self-hosted since the late 90ies at least, see below at [Java](#java)
COBOL | _GnuCOBOL translates COBOL into C and compiles the translated code using the native C compiler.._ | [A clone of the sourceforge GnuCOBOL compiler from COBOL to C](https://github.com/OCamlPro/gnucobol/tree/gitside-gnucobol-3.x)
CoffeeScript | self-hosted for transpiling CoffeeScript code into JavaScript code | https://github.com/jashkenas/coffeescript/tree/main
Common Lisp (SBCL) | self-hosted; an ANSI-compliant Common Lisp implementation is needed for compilation | https://www.sbcl.org/getting.html
Crystal | bootstrapping by using an older version of the Crystal compiler; self-hosted since 2013; LLVM is still needed; the Crystal compiler was originally written in Ruby | https://crystal-lang.org/install/from_sources/
Curry (KiCS2) | partly self-hosted: the KiCS2-Curry compiler transpiles Curry source code into Haskell, which is then compiled into an executable by the Glasgow Haskell Compiler (GHC) | https://github.com/curry-language/kics2/tree/master/src/KiCS2; compilation command _$ kics2 :compile factorial.curry :q_ for example also automatically leaves a non-human readable Haskell program at hidden directory: _.curry/kics2-3.5.0/Curry_factorial.hs_
D | LDC (LLVM-based D Compiler): D + C++ + C; DMD (Digital Mars D compiler): D + C++ + C | https://github.com/ldc-developers/ldc; https://github.com/dlang/dmd; https://github.com/D-Programming-GDC/gcc
Dart | Dart + C++ + C, so, it's partly self-hosted | https://github.com/dart-lang/
Dylan (Open Dylan) | Open Dylan is mostly self-hosted, the rest implemented in C to bind the language to its runtime and garbage collector | https://github.com/dylan-lang/opendylan/tree/master
Eiffel (Liberty) | C for gcc or g++, and also Eiffel, or cl in Windows; so it's partly self-hosted | Eiffel source code is first fully transpiled into ANSI C code, which is then compiled to executable machine code by a standard C compiler
Factor | partly self-hosted, but traces of Zig and C++ can be seen on GitHub | https://github.com/factor/factor/
Forth (Gforth) | the virtual machine is written in GNU C, and partly the compiler to produce the bytecode; rest of compiler in Gforth | https://github.com/forthy42/gforth
Fortran (GNU) | C for gcc | for GCC see: https://ftp.gnu.org/gnu/gcc/
FreeBASIC | self-hosted with the help of the [GNU Binutils](https://www.gnu.org/software/binutils/) | https://www.freebasic.net/
(Object) Free Pascal | self-hosted | https://www.freepascal.org/faq.html#WhatIsFP
Gleam | Rust and Erlang (BEAM) | https://gleam.run/getting-started/installing/#installing-gleam; the Erlang compiler _erlc_ is written in Erlang, a language which started "as a modified prolog": https://www.erlang.org/faq/academic.html#idp33045264
Go | self-hosted since 2015; the Go compiler was originally written in C | [Installing Go from source](https://go.dev/doc/install/source)
Goose | C++; a Goose program is first implicitly transpiled into a C program, which is then compiled to an executable by the bundled TinyCC backend | [History & Use of AI](https://github.com/aardappel/goose/tree/master#history--use-of-ai)
Groovy | Groovy’s main compiler, groovyc, is written in Groovy itself; the rest in Java; so, partly self-hosted | 
Haskell | self-hosted; runtime written in C and cmm, a derivate of [C--](https://www.cs.tufts.edu/~nr/c--/) | https://gitlab.haskell.org/ghc/ghc
Haxe | as a standard target on the "backend" nowadays, Haxe source code is compiled to bytecode for the HashLink virtual machine; this compiler has been implemented in OCaml | [Building Haxe from source](https://github.com/HaxeFoundation/haxe/blob/development/extra/BUILDING.md#building-haxe-from-source): "The Haxe compiler is written in OCaml, ..."
Hy | Hy interpreter is implemented in Python | https://github.com/hylang/hy/tree/master/hy
Inko | Rust for LLVM | [Installation](https://docs.inko-lang.org/manual/main/setup/installation/)
J | _J is written in portable C_ | [J Overview](https://www.jsoftware.com/#/README)
Java | compiler _javac_ from the OpenJDK is written in Java; Sun's HotSpot Java Virtual Machine has been originally written in C++, still the same with the OpenJDK nowadays | https://github.com/openjdk/jdk/tree/master/src/java.compiler; https://www.stroustrup.com/applications.html, https://github.com/openjdk/jdk/tree/master/src/hotspot/os/linux
Julia | C and C++ for gcc or LLVM, plus flisp Scheme (is it this one? https://github.com/fjames86/flisp) | [Required Build Tools and External Libraries](https://github.com/JuliaLang/julia/blob/master/doc/src/devdocs/build/build.md#required-build-tools-and-external-libraries) and [Design discussion and developer documentation](https://github.com/JuliaLang/julia/blob/master/JuliaSyntax/docs/src/design.md#design-discussion-and-developer-documentation)
Koka | Haskell and [Stack](https://docs.haskellstack.org/en/stable/) (for developing Haskell projects) | [Build from Source](https://github.com/koka-lang/koka?tab=readme-ov-file#build-from-source); the Glasgow Haskell Compiler (GHC) is nowadays self-hosted; see below at [Haskell](#haskell)
Kotlin | compiler _kotlinc_ is written in a mixture of Java and Kotlin and uses a "staged, JVM‑based bootstrap pipeline: an older, trusted compiler builds the newer compiler" (MS Bing AI); LLVM multiplatform | [JetBrains/kotlin](https://github.com/JetBrains/kotlin/)
Lua | implemented in pure ISO C; Lua also compiles as C++ | https://www.lua.org/download.html
LuaJIT | C for gcc or LLVM | https://github.com/LuaJIT/LuaJIT/tree/v2.1
LunarML | Standard ML (MLton) | [Building and Installing](https://github.com/minoki/LunarML#building-and-installing)
Mercury | bootstrapping with C for gcc for an initial installation; Mercury is then self-hosted for more advanced library grades | [Bootstrapping a Mercury environment](https://github.com/Mercury-Language/mercury/blob/master/Documentation/README.bootstrap)
Modula-2 (GNU) | gm2 compiler is mostly self-hosted; a bootstrap compiler in C and C++ translates Modula-2 code to C++, which is then compiled to produce the Modula-2 compiler | https://www.math.utah.edu/~beebe/modula-2/app-modula-2-2025-01-13.pdf
Modula-3 (CM3) | CM3 compiler is self-hosted; bootstrapping with C++ | https://github.com/modula3/cm3/releases
Mojo | C++ for the MLIR (Multi-Level Intermediate Representation) compiler framework | https://mlir.llvm.org/
Nim | self-hosted since 2008: "the compiler and the standard library are implemented in Nim." | https://nim-lang.org/
Oberon (OBC) | OCaml for the compilation to bytecode for its own virtual machine named "Keiko Abstract Machine", which, together with a runtime system, is implemented in C | https://spivey.oriel.ox.ac.uk/corner/Design_overview_for_OBC
OCaml | bootstrapping in a staged approach, where C has been compiled to bytecode for booting; then gradually self-hosting | https://github.com/ocaml/ocaml/tree/trunk/boot
Odin | C and mostly C++ for clang | [3.3 Others (Unix)](https://odin-lang.org/docs/install/#others-unix)
Oz | The Mozart 2 bootstrapping process uses Scala and the simple build tool (sbt); otherwise self-hosted | [Mozart-Oz bootstrap compiler](https://github.com/mozart/mozart2/tree/master/bootcompiler#mozart-oz-bootstrap-compiler)
Perl 5 | C for gcc or clang | see _README.linux_ in [Perl Source](https://www.cpan.org/src/README.html)
PHP | the Zend engine, a virtual machine, is written in C | [PHP 7 Virtual Machine](https://www.npopov.com/2017/04/14/PHP-7-Virtual-machine.html) from 2017; sources: https://www.php.net/downloads.php
Picat | C and C++ for gcc and g++, respectively | see _README_ from sources at page [Download](https://picat-lang.org/download.html)
Pike | C | https://github.com/pikelang/Pike/tree/master/src
Pony | C and C++ for the LLVM (that is the clang compiler frontend usually) back end compilation families | [Upgrading the vendored LLVM in ponyc](https://github.com/ponylang/ponyc/blob/main/.agents/skills/upgrade-llvm/SKILL.md)
PowerShell | C# is mainly used for the command-line interface _pwsh_ ("PowerShell Core" to run PowerShell scripts in Linux); see from here: https://openhub.net/p/powershell/analyses/latest/languages_summary | see also for example [Program.cs](https://github.com/PowerShell/PowerShell/blob/master/src/powershell/Program.cs)
Prolog, SWI | C for gcc or clang | https://github.com/SWI-Prolog/swipl-devel
PureScript | the PureScript transpiler, to transpile PureScript into JavaScript, is written in Haskell | https://github.com/purescript/purescript
Python | C for gcc or clang for CPython, which is the reference implementation of Python | see for example from [README.rst](https://github.com/python/cpython/blob/main/README.rst)
Raku | Rakudo compiler: C for a C compiler, and a Perl 5 installation; bootstrapping also includes the help of NQP ("Not Quite Perl") files; multiplatform | [Build requirements (Installing from source)](https://github.com/rakudo/rakudo/blob/main/INSTALL.md#build-requirements-installing-from-source)
Roc | Rust and later additionally Zig | [Building the new Roc compiler from source](https://github.com/roc-lang/roc/blob/main/BUILDING_FROM_SOURCE.md#building-the-new-roc-compiler-from-source)
Ruby | C for gcc to implement the YARV (Yet Another Ruby VM) | [YARV: Yet Another RubyVM](http://www.atdot.net/yarv/oopsla2005eabstract-rc1.pdf) by its designer Koichi Sasada from 2005
Rust | bootstrapping with a current beta release of the _rustc_ compiler; self-hosted since 2011; the Rust compiler was originally written in OCaml | [Bootstrapping the compiler](https://rustc-dev-guide.rust-lang.org/building/bootstrapping/intro.html)
Scala | bootstrapping by using an older version of a Scala compiler since 2015: [We got liftoff!](https://dotty.epfl.ch/blog/2015/10/23/dotty-compiler-bootstraps.html); otherwise self-hosted (that is using Scala 3 resources); multiplatform | SJSIR = Scala JavaScript Intermediate Representation
Scheme, Bigloo | Bigloo Scheme initially starts from a bootstrap version of it; then gradually self-hosting also with C code for gcc | [Bigloo Installation Notice](https://github.com/manuel-serrano/bigloo/blob/master/INSTALL.md#bigloo-installation-notice) and [configure](https://github.com/manuel-serrano/bigloo/blob/master/configure)
Scheme, Chez | bootstrapping with C for gcc or clang; otherwise self-hosted | [BUILDING](https://github.com/cisco/ChezScheme/blob/main/BUILDING)
Scheme, CHICKEN | C for gcc or clang | [Installing CHICKEN](https://wiki.call-cc.org/man/5/Getting%20started#installing-chicken)
Scheme, Gambit | C for gcc | [INSTALL](https://github.com/gambit/gambit/blob/master/INSTALL.txt)
Scheme, Racket | partly self-hosted (~.rkt files), but mostly using Chez Scheme ["CS"](https://github.com/racket/racket/tree/master/racket/src/cs#readme) (with ~.ss files) as its core compiler and runtime system; C | [1.5 Implementations](https://docs.racket-lang.org/reference/); file extension ~.sls are for [Scheme Library Source files](https://www.scheme.com/csug8/libraries.html); Chez Scheme sources at: https://github.com/cisco/ChezScheme
Smalltalk (GNU) | Smalltalk, C and C++ | https://github.com/gnu-smalltalk/smalltalk/tree/master
Standard ML (MLton) | C for gcc or clang | [Build and Install (from source)](https://github.com/MLton/mlton#build-and-install-from-source)
Swift | bootstrapping with C++ for LLVM and clang; otherwise self-hosted | [Swift implemented in Swift](https://github.com/swiftlang/swift/tree/main/SwiftCompilerSources#swift-implemented-in-swift); SIL = Swift Intermediate Language
Tcl | C | "The Tcl interpreter is written in C and has been ported to almost every computer platform.": https://www.tcl-lang.org/doc/whatistcl.tml
TypeScript | runtimes: [node.js](https://github.com/nodejs/node): C and C++; Deno: Rust ; Bun: Zig | Deno: https://docs.deno.com/runtime/; Bun: https://bun.com/docs/runtime
V | C for gcc or clang or Tiny C Compiler (TCC) | [TCC](https://repo.or.cz/w/tinycc.git) and https://download.savannah.gnu.org/releases/tinycc/
Wolfram Language | the Wolfram System is "..written in C/C++, Java, and the Wolfram Language.." | [The Software Engineering of the Wolfram System](https://reference.wolfram.com/language/tutorial/TheInternalsOfTheWolframSystem.html#28134)
wren | C for gcc (in Linux) to compile wren's virtual machine (vm); uses [libuv](https://libuv.org/), like some others (Bigloo Scheme for example), for asynchronous i⁠/o | GitHub: [vm](https://github.com/wren-lang/wren/tree/main/src/vm); [wren.mk](https://github.com/wren-lang/wren/blob/93dac9132773c5bc0bbe92df5ccbff14da9d25a6/util/wren.mk)
Zig | partly self-hosted nowadays with the help of C and WebAssembly (Wasm) for operating system abstraction with WASI (WebAssembly System Interface), where "a minimal WASI interpreter implementation that is built from C source" is provided; the Zig compiler was originally written in C++ | see (*) from above

<br/>

So, by looking at above list, the following languages may be seen as "very original" and powerful languages nowadays, though their related runtime systems may often depend (still) on C and/or derivatives for **foundational parts**:

- C++ (**) (but not C nowadays, where even the Tiny C Compiler looks for another C compiler when configuring it for its making in a Linux system, and that C compiler may be very well _gcc_ in this Linux system, which has been implemented to some extent in C++ since 2013: [GCC 4.8 Release Series](https://www.gnu.org/software/gcc/gcc-4.8/changes.html) + [GCC 4.8 released](https://isocpp.org/blog/2013/03/gcc-4.8-released))
- C# and .NET
- Chrystal
- Common Lisp (SBCL)
- Erlang
- FreeBASIC
- Go
- Haskell
- Java
- Nim
- Rust
- Scala

<br/>

#### Black Duck Open Hub

The Black Duck Open Hub website may provide some high-level insights into the usage of programming languages of open-source software projects, for example:

- Perl: https://openhub.net/p/perl/analyses/latest/languages_summary
- Glasgow Haskell Compiler: https://openhub.net/p/ghc/analyses/latest/languages_summary

<br/>

#### Java

One of the earlier Java compilers and started in 1998, and which later became mainstream, has already been written exclusively in Java. That was the **GJ (Generic Java) compiler** (https://homepages.inf.ed.ac.uk/wadler/gj/Distribution/#gjc), also developed by Martin Odersky among others, the main inventor of Scala: https://lampwww.epfl.ch/gj/

From [Introduction to Java](https://www.realjavaonline.com/java_introduction/introductiontojava.php):

> In 1993, Arthur Van Hoff joined Sun Microsystems. He implemented Java compiler in Java which Gosling had previously implemented in C language. 

<br/>

#### Haskell

While the Glasgow Haskell Compiler ([GHC](https://www.haskell.org/ghc/)) is self-hosted since many years ([1.1. Obtaining GHC](https://downloads.haskell.org/ghc/latest/docs/users_guide/intro.html#obtaining-ghc)), Haskell's runtime system ([RTS](https://gitlab.haskell.org/ghc/ghc/-/tree/master/rts)) is not. That is written in a mixture of mostly C and a derivative of [C--](https://www.cs.tufts.edu/~nr/c--/), which is Cmm: [GHC Commentary: What the hell is a .cmm file?](https://gitlab.haskell.org/ghc/ghc/-/wikis/commentary/rts/cmm):

<br/>

##_end


