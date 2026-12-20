2026-06-24: work in progress: tbd

# Lambda Prolog (λProlog)

https://www.lix.polytechnique.fr/Labo/Dale.Miller/lProlog/

<br/>

## Idea of Lambda Prolog

The idea of Lambda Prolog is to "program with Higher-Order Logic": https://www.cambridge.org/core/books/programming-with-higherorder-logic/90460BBDEF7ADE2B2B738DD05A39ECC5

Though, I'm not doing that here, because I'm just using this language as another general purpose, high-level programming language to implement my microbenchmark program, and
to see how it's comparing to the numerous other implementations with "normal" Prolog systems: [The TL;DR execution speed diagram](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/04%20-%20logic%20programming/Prolog#the-tldr-execution-speed-diagram)

<br/>

### Using the Embeddable Lambda Prolog Interpreter (Elpi)

I decided against using the "usual" Teyjus implementation (https://teyjus.cs.umn.edu/), because these sources haven't been updated since 2024: https://github.com/teyjus/teyjus

The [Embeddable Lambda Prolog Interpreter (Elpi)](https://lpcic.github.io/elpi/index.html) is regularly updated, at least as of December 2026: https://github.com/LPCIC/elpi,
and I don't have to use this λProlog implementation embedded in an [OCaml](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/02%20-%20functional%20languages/OCaml#ocaml) program, the environment Elpi is meant for:

- the Elpi interpreter allows to run Elpi programs directly (but needs a suitable OCaml ecosystem installed on the executing Linux system)
- embedding Elpi source code into an OCaml program is apparently (still) a complex affair: [Embedding and extending Elpi](https://lpcic.github.io/elpi/embedding.html)

<br/>

## Idea of Elpi

My streamlined version of [Elpi — Embeddable λProlog Interpreter](https://lpcic.github.io/elpi/index.html):

> Elpi is an embeddable implementation of λProlog extended with Constraint Handling Rules (CHR's).
> 
> λProlog is the logic programming language built on higher-order hereditary Harrop formulas described by Miller and Nadathur.
> 
> Constraint Handling Rules (Sneyers et al.) are a rule-based formalism for rewriting a store of constraints, adding to it, removing from it and combining its elements, which Elpi puts to work inspecting and simplifying goals it has set aside for later.
> 
> Elpi's terms are of the simply-typed λ-calculus rather than first-order trees.
> 
> Elpi is designed to be embedded into a larger OCaml application as an extension language.

<br/>

## Installation tips

Start with having an [OCaml](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/02%20-%20functional%20languages/OCaml#ocaml) installation ready. 

When installing Elpi, it may happen that OCaml's package manager _opam_ downgrades an existing OCaml installation to make Elpi work! In in this case, opam will first make a copy of the current OCaml installation like this:

```
$ ~/bin/opam switch import "~/.opam/default/.opam-switch/backup/state-<time>.export"
```

Otherwise, continue like this:
     
```
$ opam install elpi
...
$ eval $(opam env)  # update the current shell environment
$ cat ./hello_world.elpi  # get this offical example ready to test the Elpi installation
pred greeting -> string.
greeting "Hello, world from Elpi!".
main :- greeting S, print S.
$ elpi hello_world.elpi -test  # run the Elpi interpreter with the standard error output not being discarded:

Parsing time: 0.000

Compilation time: 0.000

Typechecking time: 0.005
Determinacy checking time: 0.003
Hello, world from Elpi!

Success:

Time: 0.000

Constraints:


State:

$ 
```

<br/>

<br/>

<br/>



<br/>

##_end
