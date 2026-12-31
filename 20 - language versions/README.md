# Language versions

> [!WARNING]
> When I've tested the last language, the version of the first language I've tested probably has already become outdated.

Usually, I've no intention to re-test a language when an update has been published. But I may do so, when I feel the need for further tests or potential improvements.

This has already happened massively when I corrected a **logical error** in most language implementations in December 2025, that is constraining the random seed value of the pseudo-random number generator to a range of 1 to m - 1, both inclusively, with m being 65521. If not, that is also allowing values 0 and 65521, the ouput of this number generator would only be **zero's**.

<br/>

programming language | versions | Bash command to retrieve versions
--- | --- | ---
Ada (GNAT) | alr 2.1.0; gprbuild 25.0.1; gnat_native 15.2.1 | $ alr --version; $ alr toolchain
APL (GNU) | Project: GNU APL; Version: 2.0; SVN: no-svnversion (APL version hasn't been done with GNU Savannah) | apl --version
AssemblyScript | Version 0.28.17 | $ asc --version
Awk (GNU) | GNU Awk 5.2.1, API 3.2, PMA Avon 8-g1, (GNU MPFR 4.2.1, GNU MP 6.3.0); Copyright (C) 1989, 1991-2022 Free Software Foundation; ... | $ awk -V
Ballerina | Ballerina 2201.13.3 (Swan Lake Update 13), Language specification 2024R1, Update Tool 1.5.1; openjdk 21.0.10 2026-01-20, ... | $ bal version; java --version  # Ballerina wants JRE version 21 as of 2026-05!
C | Ubuntu clang version 22.1.8 (++20260714014902+ca7933e47d3a-1~exp1~20260714135019.80) ... | $ /usr/lib/llvm-22/bin/clang --version
C++ | g++ (Ubuntu 13.3.0-6ubuntu2~24.04) 13.3.0; Copyright (C) 2023 Free Software Foundation, Inc., ... | $ g++ --version
C# | Microsoft.AspNetCore.App 8.0.22 ... ; Microsoft.NETCore.App 8.0.22 ...; 8.0.122 ... | $ dotnet --list-runtimes; $ dotnet --list-sdks
C3 | C3 Compiler Version: 0.8.0_3; ... ; Backends: LLVM; LLVM version: 22.1.5; LLVM default target: x86_64-pc-linux-gnu | $ c3c -V
Chapel | chpl version 2.8.0; built with LLVM version 21.1.8; ... ; Copyright 2020-2026 Hewlett Packard Enterprise Development LP; Copyright 2004-2019 Cray Inc. ... | $ chpl --version
Clojure | org.clojure/clojure "1.11.1"; Leiningen 2.10.0; Java 25.0.2 OpenJDK 64-Bit Server VM | $ lein version; project.clj
COBOL | cobc (GnuCOBOL) 3.1.2.0, Copyright (C) 2020 Free Software Foundation, Inc., ..., C version "13.2.0" | $ cobc -V 
CoffeeScript | v24.13.0; ... coffeescript@2.7.0 ...  | $ node -v; npm ls coffeescript -g
Common Lisp | SBCL 2.5.11 | $ sbcl --version
Crystal | Crystal 1.18.2 [635ca37a6] (2025-10-21); LLVM: 18.1.8; Default target: x86_64-unknown-linux-gnu | $ crystal --version
Curry (KiCS2) | ... Version 3.5.0-b2 of 2025-12-15 ... | $ curry -V
D | gdc (Ubuntu 13.3.0-6ubuntu2~24.04) 13.3.0; Copyright (C) 2023 Free Software Foundation, Inc.; ... | $ gdc --version
Dart | Dart SDK version: 3.10.8 (stable) (Tue Jan 27 00:02:04 2026 -0800) on "linux_x64" | $ dart --version
Dylan | v0.13.0-11-gbb20956 built on 2026-02-19T02:05:17+00:00; Open Dylan 2026.1 | $ deft version; $ dylan-compiler -VERSION
Eiffel, Liberty | ...; Liberty Eiffel The GNU Eiffel Compiler, Eiffel tools and libraries; release 2022.dev (preparing Glenn Curtiss); ... | $ se compile --version
Factor | Factor 0.102 x86.64 (2301, heads/master-8e54de841b, Feb 11 2026 19:39:11); [GCC 11.4.0] | $ factor -version
Forth (Gforth) | gforth 0.7.9_20260610 amd64 | $ gforth --version
Fortran | GNU Fortran (Ubuntu 13.3.0-6ubuntu2~24.04) 13.3.0; Copyright (C) 2023 Free Software Foundation, Inc.; ... | $ gfortran --version
FreeBASIC | FreeBASIC Compiler - Version 1.10.1 (2023-12-24), built for linux-x86_64 (64bit); Copyright (C) 2004-2023 The FreeBASIC development team. | $ fbc --version
(Object) Free Pascal | Free Pascal Compiler version 3.2.2 [2021/05/16] for x86_64; Copyright (c) 1993-2021 by Florian Klaempfl and others; ... | $ fpc -V
Gleam | gleam 1.18.1; Erlang (SMP,ASYNC_THREADS) (BEAM) emulator version 17.0.6 | $ gleam -V; $ erl -version
Go | go version go1.26.3 linux/amd64 | $ go version
Goose | goose v2026.6 (runtime 7dae532b125a) | $ goose --version
Groovy | Groovy Version: 5.0.4 JVM: 25.0.2 Vendor: Homebrew OS: Linux; ...Gradle 9.3.0...; openjdk 25.0.2 2026-01-20... | $ groovy --version; $ gradle -v; $ java --version
Haskell | The Glorious Glasgow Haskell Compilation System, version 9.10.3 | $ ghc --version
Haxe | 4.3.3; 1.15.0 | $ haxe --version; hl --version
Hy | hy 1.3.0 | $ hy --version  # in Python 3.12.3 virtual environment
Inko | inko 0.22.0; rustc 1.92.0 (ded5c06cf 2025-12-08);  21.1.8 | $ inko --version; rustc --version; llvm-config --version
J | j9.7.1/j64avx2/linux/commercial/www.jsoftware.com/2026-04-06T04:03:13/clang-14-0-0/SLEEF=1 | $ jconsole -version
Java | javac 25.0.2 | $ javac --version
Julia | julia version 1.12.3 | $ julia --version
Koka | Koka 3.2.9, 05:27:08 Sep 18 2026 (ghc release version) | $ koka --version
Kotlin | info: kotlinc-jvm 2.3.0 (JRE 25.0.1+8-Ubuntu-124.04) | $ $HOME/.sdkman/candidates/kotlin/current/bin/kotlinc -version
Lua | Lua 5.4.8  Copyright (C) 1994-2025 Lua.org, PUC-Rio | $ lua -v
LuaJIT | LuaJIT 2.1.1753364724 -- Copyright (C) 2005-2025 Mike Pall. https://luajit.org/ | $ luajit -v
LunarML | LunarML version 0.2.1 | $ lunarml -v
Mercury | Mercury Compiler, version rotd-2025-11-01; Copyright (C) 1993-2012 The University of Melbourne; Copyright (C) 2013-2025 The Mercury team | $ mmc --version
Modula-2 (GNU) | gm2 (Ubuntu 13.3.0-6ubuntu2~24.04.1) 13.3.0, Copyright (C) 2023 Free Software Foundation, Inc., ... | $ gm2 --version
Modula-3 (CM3) | Critical Mass Modula-3 version d5.11.4, ..., last updated: 2021-10-07, ... | $ cm3 --version
Mojo | Mojo 1.4.0.dev2026121809 (4dff5a63); pixi 0.61.0 | $ pixi run mojo --version; pixi --version
Nim | Nim Compiler Version 2.2.6 [Linux: amd64]; Compiled at 2025-10-31; Copyright (c) 2006-2025 by Andreas Rumpf, ... | $ nim -v
Oberon (OBC) | ... Oxford Oberon-2 compiler version 3.3.0 [build hg-64b7090cfb52] ... | $ obc -v
OCaml | 2.5.0; 3.23.0; The OCaml toplevel, version 5.5.0 | $ opam --version; $ dune --version; $ ocaml --version
Odin | odin version dev-2026-10-nightly:84bc3fc | $ odin version
Oz | Mozart Compiler 1.4.0 (20080703) playing Oz 3 | >ozc -v  # Windows 11; misusing verbose switch
Perl 5 | This is perl 5, version 38, subversion 2 (v5.38.2) built for x86_64-linux-gnu-thread-multi | $ perl --version
PHP | PHP 8.3.6 (cli) (built: Oct 19 2026 15:16:58) (NTS); Copyright (c) The PHP Group; Zend Engine v4.3.6, Copyright (c) Zend Technologies; with Zend OPcache v8.3.6, Copyright (c), by Zend Technologies | $ php --version
Picat | Picat version 3.9 | $ picat --version
Pike | Pike v8.0 release 1738 Copyright © 1994-2022 Linköping University ... | $ pike -v
Pony | 0.78.2-0c9724df1 [release]; Compiled with: LLVM 23.1.7 -- Clang-23.0.0-x86_64; Defaults: pic=true | ponyc --version  # own compilation of the ponyc compiler v.0.78.2
PowerShell | PowerShell 7.6.2 | $ pwsh -v
Prolog, SWI | SWI-Prolog version 9.0.4 for x86_64-linux | $ swipl --version
PureScript | 0.15.16; 1.0.5; v24.13.0; 11.21.3 | $ purs --version; spago --version; node --version; npm --version
Python | Python 3.12.3 | $ python3 --version
Raku | Welcome to Rakudo™ v2025.11.; Implementing the Raku® Programming Language v6.d.; Built on MoarVM version 2025.11. | $ raku -version
Roc | roc nightly pre-release, built from commit d73ea109 on Tue 09 Sep 2025 09:02:08 AM UTC | $ roc --version
Ruby | ruby 3.2.10 (2026-01-14 revision a3a6d25788) [x86_64-linux] | $ ruby -v
Rust | rustc 1.92.0 (ded5c06cf 2025-12-08); binary: rustc; commit-hash: ded5c06cf21d2b93bffd5d884aa6e96934ee4234; commit-date: 2025-12-08; host: x86_64-unknown-linux-gnu; release: 1.92.0; LLVM version: 21.1.3 | $ rustc -V -v
Scala | sbt runner version: 1.11.7; Scala code runner version: 1.9.1; Scala version (default): 3.7.4 | $ sbt --version; $ scala --version
Scheme, Bigloo | Bigloo (4.6a) | $ bigloo -version
Scheme, Chez | 10.3.0; 10.3.0 | $ petite --version; $ scheme --version
Scheme, CHICKEN | CHICKEN; (c) 2008-2022, The CHICKEN Team; (c) 2000-2007, Felix L. Winkelmann; Version 5.4.0 (rev 1a1d1495); linux-unix-gnu-x86-64 [ 64bit dload ptables ] | $ csc -version
Scheme, Gambit | v4.9.7 20250713105902 x86_64-pc-linux-gnu "./configure '--enable-single-host'" | $ gsc -v
Scheme, Racket | Welcome to Racket v9.0 [cs]. | $ racket --version
Smalltalk | GNU Smalltalk version 3.2.91, Copyright 2009 Free Software Foundation, Inc., ... | $ gst --version
Standard ML | MLton 20241230.203305-gb15e2d2 | $ mlton
Swift | Swift version 6.2.3 (swift-6.2.3-RELEASE); Target: x86_64-unknown-linux-gnu | $ swift --version
Tcl | 8.6 | $ echo 'puts $tcl_version; exit 0' \| tclsh
TypeScript | Version 5.9.3; v22.21.0; deno 2.6.9; 1.3.9 | $ tsc -v; node -v; deno -v; bun -v
V | V 0.5.2 946e289 | $ v version
Wolfram Language | WolframScript 1.13.0 for Linux x86 (64-bit) | > wolframscript -version
wren | wren 0.4.0 | $ wren_cli --version
Zig | 0.15.2 | $ zig version

<br/>

other environments | versions | Bash command to retrieve versions
--- | --- | ---
GraalVM | native-image 24 2025-03-18; GraalVM Runtime Environment Oracle GraalVM 24+36.1 (build 24+36-jvmci-b01); Substrate VM Oracle GraalVM 24+36.1 (build 24+36, serial gc, compressed references) | $ $HOME/.sdkman/candidates/java/24-graal/lib/svm/bin/native-image --version
Java | openjdk 25.0.2 2026-01-20; OpenJDK Runtime Environment Homebrew (build 25.0.2); OpenJDK 64-Bit Server VM Homebrew (build 25.0.2, mixed mode, sharing); | $ java --version
node.js | v24.13.0 | $ node -v
SDKMAN | SDKMAN!; script: 5.20.0; native: 0.7.14 (linux x86_64) | $ sdk version
Wasmtime runtime | wasmtime 44.0.1 (f302ebd6b 2026-04-30) | $ wasmtime -V

<br/>

#### On SDKMAN and Kotlin

_$HOME/.sdkman_ refers to a directory created when installing _The Software Development Kit Manager_, in short _SDKMAN_: https://sdkman.io/

Usually, my SDKMAN configuration in my _.bashrc_ file is commented out to not interfere with my usual Java environment (that is the OpenJDK):

```
...
#THIS MUST BE AT THE END OF THE FILE FOR SDKMAN TO WORK!!!
export SDKMAN_DIR="$HOME/.sdkman"
[[ -s "$HOME/.sdkman/bin/sdkman-init.sh" ]] && source "$HOME/.sdkman/bin/sdkman-init.sh"
```

Actually, I need this environment only when working with Kotlin and doing Groovy related installations.

When working with the [GraalVM](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/04%20-%20GraalVM#graal-virtual-machine-graalvm), that is building a standalone, binary executable from a so called uberJAR file, I call the related command directly like this:

```
$ $HOME/.sdkman/candidates/java/24-graal/lib/svm/bin/native-image -jar <name of your uberJAR file>.jar
```

By doing so, the OpenJDK Runtime Environment (build 25.0.1+8-Ubuntu-124.04, or later) can be the active Java Runtime Environment:

> [!IMPORTANT]
> Make always sure what your current Java environment is!

<br/>

##_end
