# OCaml

https://ocaml.org/

https://github.com/ocaml/ocaml

https://dune.build/

<br/>

In my opinion: 

> If you want to tinker in an imperative style in the source code of a functional (and fast) programming language, then take OCaml.
>
> Albeit, OCaml is probably not the easiest functional programming language to learn first. It has a strict type system and you are forced to meticulously care about side effects.

---

Table of contents:

- [Installation tips](#installation-tips)
- [Consequence of the Hindley-Milner type inference: uninformative error reporting at compilation](#consequence-of-the-hindley-milner-type-inference-uninformative-error-reporting-at-compilation)
- [OCaml on the Java Virtual Machine (JVM)](#ocaml-on-the-java-virtual-machine-jvm)

<br/>

---

## Installation tips

First, I installed the OCaml Package Manager, called opam, see from here: https://opam.ocaml.org/doc/Install.html:

```
$ sudo apt-get update
...
# a couple of Linux resources have to be ready first for a proper installation of the OCaml Package Manager, like for example:
$ sudo apt-get install bzip2 rsync git mercurial darcs bubblewrap make yacc flex
...
$ bash -c "sh <(curl -fsSL https://opam.ocaml.org/install.sh)"  # ..only now start the core installation process
$ opam --version
2.5.0
$ 
```

Restart the Bash shell and then start this interactive building and installation process:

```
$ opam init  # be patient here! This will take some time.
...
1  # select 1 to update your ~/.bashrc file with this script
...  # the OCaml compiler will be made, which will take a little while
$ eval $(opam env --switch=default)  # update the current shell environment
$ ocaml --version
The OCaml toplevel, version 5.4.0
$
```

Now, install the Dune build tool, see from here: https://dune.readthedocs.io/en/stable/howto/install-dune.html

```
$ opam install dune
...
$ dune --version
3.20.2
$
```

<br/>

On 2026-09-16, I upgraded my OCaml version for a little source code improvement:

```
$ opam update
...
$ opam install ocaml.5.5.0 --update-invariant
...  # this takes its time
$ ocaml --version
The OCaml toplevel, version 5.5.0
$
```

<br/>

Rename:

- _random_streams_for_perf_stats_main.ml_ into _main.ml_ located in the _./bin_ project subdirectory
- _random_bitstring_and_flexible_password_generator_main.ml_ into _main.ml_ located in the _./bin_ project subdirectory

..here with project directories _random_streams_for_perf_stats_ and _random_bitstring_and_flexible_password_generator_ respectively, each built with the Dune build tool like this for example:

```
$ dune init proj random_streams_for_perf_stats
$ cd random_streams_for_perf_stats  # check main.ml file in project subdirectory ./bin
$ dune build
$ ./_build/default/bin/main.exe  # run program in Ubuntu 24 LTS
```

I'm not configuring special things in the generated _dune-project_ configuration file.

2026-05-29: for the _random_bitstring_and_flexible_password_generator_ module, I modified the generated _dune_ configuration file in subdirectory _./bin_, that is the same subdirectory for _main.ml_, to the following code in order to consider OCaml's [str library](https://ocaml.org/manual/5.3/libstr.html) for regular expressions and string processing:

```
(executable
 (public_name random_bitstring_and_flexible_password_generator)
 (name main)
 (libraries random_bitstring_and_flexible_password_generator str))
```

<br/>


## Consequence of the Hindley-Milner type inference: uninformative error reporting at compilation

> The Hindley–Milner type system (HM) is the foundation of type inference in functional languages such as ML, OCaml, and Haskell (in their pure fragments). Its power lies in automatically assigning the most general — or principal — types to expressions without explicit annotations.

from: [Hindley–Milner & Type Inference](https://notes.camadkins.com/cs/pl/hindleymilner-type-inference). Also see [Hindley–Milner type system](https://en.wikipedia.org/wiki/Hindley%E2%80%93Milner_type_system) in Wikipedia.

Fun fact:

> HM has been rediscovered many times by many people.

from: [10.6.1. OCaml Type Reconstruction](https://cs3110.github.io/textbook/chapters/interp/inference.html#ocaml-type-reconstruction)

However:

> Type inferencing according to the standard algorithms W and M often yields uninformative error messages.

from pdf document: [Generalizing Hindley-Milner Type Inference Algorithms](https://github.com/egormkn/type-theory/blob/master/Generalizing%20Hindley-Milner%20Type%20Inference%20Algorithms.pdf) by Bastiaan Heeren, Jurriaan Hage and Doaitse Swierstra from 2002.

Here's an example of how the error reporting of the OCaml compiler may emerge in a potentially unexpected way: [Error messaging](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/05%20-%20web%20programming/05e%20-%20Haxe#error-messaging) in Haxe language

Here may be some more help for [Common Error Messages](https://ocaml.org/docs/common-errors?utm_source=copilot.com) when compiling OCaml source code.

<br/>

## OCaml on the Java Virtual Machine (JVM)

When I had a look at what functional programming languages are available on the JVM: https://en.wikipedia.org/wiki/List_of_JVM_languages, I found OCaml: http://www.ocamljava.org/index.html

This version is pretty old from 2015 and abandoned, but I gave it a try.

I downloaded the last binary build to avoid compiling it by my own: http://www.ocamljava.org/downloads/ and set the path to the compiler binaries in my
_.bashrc_ config file (temporarily):

```
export PATH="$PATH:$HOME/scripts/OCaml-Java/ocamljava-2.0-alpha3-bin/bin/"
```

I checked my installation with:

```
$ ocamljava -v
... The OCaml Java-bytecode compiler, version 4.01.0 ... OCaml-Java version: 2.0-alpha3 ... Standard library directory: /ocamljava-2.0-alpha3/lib/ocaml
```

Then I compiled my original and working [OCaml source code file](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/02%20-%20functional%20languages/OCaml/password_encryption_perf_stats_main.ml), which is normally meant to be compiled into a binary executable:

```
$ ocamljava -c password_encryption_perf_stats_main.ml
```

..and linked it into an "uberJAR" file (same like with Scala and Kotlin for example):

```
$ ocamljava -o password_encryption_perf_stats_main.jar password_encryption_perf_stats_main.cmj
```

..with Java version:

```
$ java -version
... OpenJDK Runtime Environment (build 21.0.7...) ...
$
```

..and ran it on the JVM:

```
$ time java -jar password_encryption_perf_stats_main.jar
```

Result: 724 [milliseconds] 

Not bad.

<br/>

##_end
