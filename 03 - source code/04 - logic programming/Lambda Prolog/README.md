# Lambda Prolog (λProlog)

https://www.lix.polytechnique.fr/Labo/Dale.Miller/lProlog/

TL;DR: for more general purpose programming use the Embeddable Lambda Prolog Interpreter (Elpi) (instead of Teyjus Lambda Prolog): https://github.com/LPCIC/elpi

---

Table of contents:

- [Idea of Lambda Prolog](#idea-of-lambda-prolog)
- [Using the Embeddable Lambda Prolog Interpreter (Elpi)](#using-the-embeddable-lambda-prolog-interpreter-elpi)
- [Idea of Elpi](#idea-of-elpi)
- [Installation tips](#installation-tips)
- [Map coloring problem of Germany](#map-coloring-problem-of-germany)
- [Unaltered transpilations from SWI Prolog with agentic coding, and how not to conduct AI coding](#unaltered-transpilations-from-swi-prolog-with-agentic-coding-and-how-not-to-conduct-ai-coding)
- [Is unattended AI coding leading to unmaintainable and unreadable software?](#is-unattended-ai-coding-leading-to-unmaintainable-and-unreadable-software)

<br/>

---

## Idea of Lambda Prolog

The idea of Lambda Prolog is to "program with Higher-Order Logic": https://www.cambridge.org/core/books/programming-with-higherorder-logic/90460BBDEF7ADE2B2B738DD05A39ECC5

Though, I'm not doing that here, because I'm just using this language as another general purpose, high-level programming language to implement my microbenchmark program, and
to see how it's comparing to the numerous other implementations with "normal" [Prolog](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/04%20-%20logic%20programming/Prolog#prolog) systems.

Core idea of Lambda Prolog is its support of the:

> ..lambda tree syntax, a new and effective way to view the structure of complex syntactic objects such as types, formulas, proofs and programs.

from https://github.com/teyjus/teyjus.

<br/>

### Using the Embeddable Lambda Prolog Interpreter (Elpi)

At first, I decided against using the "usual" Teyjus implementation (https://teyjus.cs.umn.edu/), because these sources haven't been updated since 2024 as of December 2026: https://github.com/teyjus/teyjus, while the [Embeddable Lambda Prolog Interpreter (Elpi)](https://lpcic.github.io/elpi/index.html) is regularly updated, at least as of December 2026: https://github.com/LPCIC/elpi. 

Additionally, I don't have to use this λProlog implementation embedded in an [OCaml](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/02%20-%20functional%20languages/OCaml#ocaml) program, the environment Elpi is meant for:

- the Elpi interpreter allows to run Elpi programs directly on the console, but needs a suitable OCaml ecosystem installed at the executing Linux system
- embedding Elpi source code into an OCaml program is apparently (still) a complex affair: [Embedding and extending Elpi](https://lpcic.github.io/elpi/embedding.html)

<br/>

But only later, when I tried to transpile the nicely [working Elpi solution](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/04%20-%20logic%20programming/Lambda%20Prolog/graph_4coloring_Germany.elpi) of
[the map coloring problem of Germany with 16 states and 4 colors](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/04%20-%20logic%20programming/Prolog#the-map-coloring-problem-of-germany-with-16-states-and-4-colors),
a Google AI transpilation from the [SWI Prolog solution](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/04%20-%20logic%20programming/Prolog/graph_4coloring_Germany2c_SWI.pl),
into an equivalent Teyjus Lambda Prolog solution, I learned why not to use Teyjus Lambda Prolog for my purposes: 

> [!NOTE]
> While also Teyjus Lambda Prolog knows [lists](https://teyjus.cs.umn.edu/old/language/teyjus_7.html) (of course), it doesn't feature a _findall_ predicate!

And this fact makes quick programming of a constraint satisfaction problem a challenge in this Lambda Prolog implementation from my point of view.

Whereas Elpi has numerous examples with _findall_, for example in source file [findall.elpi](https://github.com/LPCIC/elpi/blob/master/tests/sources/findall.elpi):

```
$ elpi ./findall.elpi -test 2>/dev/null
1
2
3
4
.X0
----<<---- enter:  std.findall (c0 _ _) [c0 2 X1, c0 1 X2]
---->>---- exit:  std.findall (c0 _ _) [c0 2 X0, c0 1 X0]
5
$
```

That was then the end of my excursion into Teyjus Lambda Prolog.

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

When installing Elpi, it may happen that OCaml's package manager _opam_ downgrades an existing OCaml installation to make Elpi work!
In this case, you may later switch back manually to a prior OCaml installation like this:

```
$ ~/bin/opam switch import "~/.opam/default/.opam-switch/backup/state-<timestamp>.export"
```

Otherwise, continue like this:
     
```
$ opam install elpi
...
$ eval $(opam env)  # update the current shell environment
$ cat ./hello_world.elpi  # get this offical example ready to test the Elpi installation:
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

### Map coloring problem of Germany

As a next practical test, I asked Google AI to transpile the [SWI Prolog version](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/04%20-%20logic%20programming/Prolog/graph_4coloring_Germany2c_SWI.pl) of this problem into Elpi, with this nice [result](./graph_4coloring_Germany.elpi):

```
% --- 1. Types & Constructors ---
kind color type.
type red, green, blue, yellow color.

kind solution type.
type sol color -> color -> color -> color ->
         color -> color -> color -> color ->
         color -> color -> color -> color ->
         color -> color -> color -> color -> solution.


% --- 2. Domain & Adjacency Rules ---
pred color o:color.
color red.
color green.
color blue.
color yellow.

pred neighbor o:color, o:color.
neighbor StateAColor StateBColor :-
  color StateAColor, color StateBColor, not (StateAColor = StateBColor).

pred germany o:color, o:color, o:color, o:color,
             o:color, o:color, o:color, o:color,
             o:color, o:color, o:color, o:color,
             o:color, o:color, o:color, o:color.
germany SH MV HH HB NI ST BE BB SN NW HE TH RP SL BW BY :-
  neighbor SH NI,
  neighbor SH HH,
  neighbor SH MV,
  neighbor HH NI,
  neighbor MV NI,
  neighbor MV BB,
  neighbor NI HB,
  neighbor NI BB,
  neighbor NI ST,
  neighbor NI TH,
  neighbor NI HE,
  neighbor NI NW,
  neighbor ST BB,
  neighbor ST SN,
  neighbor ST TH,
  neighbor BB BE,
  neighbor BB SN,
  neighbor NW HE,
  neighbor NW RP,
  neighbor SN TH,
  neighbor SN BY,
  neighbor RP SL,
  neighbor RP HE,
  neighbor RP BW,
  neighbor HE BW,
  neighbor HE TH,
  neighbor HE BY,
  neighbor TH BY,
  neighbor BW BY.

pred solve o:solution.
solve (sol SH MV HH HB NI ST BE BB SN NW HE TH RP SL BW BY) :-
  germany SH MV HH HB NI ST BE BB SN NW HE TH RP SL BW BY.


% --- 3. Output Formatting Helpers ---
pred write_solution i:solution.
write_solution (sol SH MV HH HB NI ST BE BB SN NW HE TH RP SL BW BY) :-
  std.map [SH, MV, HH, HB, NI, ST, BE, BB, SN, NW, HE, TH, RP, SL, BW, BY]
          std.any->string Strs, output std_out {std.string.concat "," Strs}.

pred write_header.
write_header :-
  output std_out "\n               SH, MV, HH, HB, NI, ST, BE, BB, SN, NW, HE, TH, RP, SL, BW, BY\n".

pred write_elements i:list prop, i:int.
write_elements L X :-
  write_header, std.nth 0 L (solve Elem_0),
                 output std_out "1st solution = ", write_solution Elem_0,
                 Last is X - 1, std.nth Last L (solve Elem_N),
                 output std_out "\n...\nLast solution = ", write_solution Elem_N.

pred write_solutions i:list prop, i:int.
write_solutions L X :-
  output std_out "number N of different solutions = ", output std_out {std.any->string X},
  output std_out "\n", write_elements L X, output std_out "\n".


% --- 4. Entry Point ---
pred main.
main :-
  std.findall (solve _) L, std.length L X, write_solutions L X.
```

<br/>

The first and the last solutions are the same as with [SWI Prolog](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/04%20-%20logic%20programming/Prolog#swi-prolog), but the whole program runs much slower:

```
$ time elpi graph_4coloring_Germany.elpi -test 2>/dev/null
number N of different solutions = 191808

               SH, MV, HH, HB, NI, ST, BE, BB, SN, NW, HE, TH, RP, SL, BW, BY
1st solution = red,blue,blue,red,green,blue,green,red,green,red,blue,red,green,red,red,yellow
...
Last solution = yellow,green,green,yellow,blue,green,blue,yellow,blue,yellow,green,yellow,blue,yellow,yellow,red

real	0m3.976s
user	0m3.910s
sys	0m0.065s
$
```

Where the swift SWI Prolog just takes around 700 milliseconds, Elpi is the slowest of all tested logic programming implementations: [The TL;DR execution speed diagram](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/04%20-%20logic%20programming/Prolog#the-tldr-execution-speed-diagram)

<br/>

## Unaltered transpilations from SWI Prolog with _agentic coding_, and how not to conduct AI coding

Not surprisingly, [the "speed part" of the microbenchmark program in Elpi](./random_streams_for_perf_stats.elpi) is also not on the fast side with an execution time of over 3 seconds:

```
$ time elpi random_streams_for_perf_stats.elpi -test 2>/dev/null

generating a random bit stream...
Bit stream has been written to disk under name:  random_bitstring.bin
Byte stream has been written to disk under name: random_bitstring.byte

real	0m3.349s
user	0m3.315s
sys	0m0.034s
$
```

<br/>

This program, and also the [complete microbenchmark program](random_bitstring_and_flexible_password_generator.elpi) have been
[again](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/master/03%20-%20source%20code/01%20-%20imperative%20languages/Pony#pony-or-how-to-master-a-difficult-programming-language-in-the-age-of-agentic-coding) transpiled by AI coding agent OpenCode and Meta's Muse Ember 1.1 LLM (Large Language Model) in four runs.

So with Elpi, I diverged from my usual pattern and started directly with (interactive) AI coding.

I provided the coding agent:

- a working Elpi installation at my development system in order to let the coding agent generate a tested Elpi program (for interpretation) locally
- SWI Prolog source file [./random_streams_for_perf_stats.P](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/04%20-%20logic%20programming/Prolog/random_streams_for_perf_stats.P) and an executable version of it to be potentially run for tests by the coding agent

Then, I entered the following prompt in OpenCode (with an established account at OpenRouter and a connection to Muse Ember 1.1, which was then "free" to use): **Prompt #1**

> Transpile program ./random_streams_for_perf_stats.P for SWI Prolog into a program for the Embeddable Lambda Prolog Interpreter (Elpi): https://github.com/LPCIC/elpi
>
> Keep the terminal output of the SWI Prolog executable program faithfully:
> 
> $ ./random_streams_for_perf_stats
>
>
> generating a random bit stream...
> 
> Bit stream has been written to disk under name:  random_bitstring.bin
> 
> Byte stream has been written to disk under name: random_bitstring.byte
>
> $
>
> Run the Elpi program like this:
> 
> $ elpi random_streams_for_perf_stats.elpi -test 2>/dev/null

<br/>

However, while producing correct results (after working on it for only 2 minutes), the generated program showed a deficit when I tested it. So, I entered a second prompt (which shows the advantage of working interactively with OpenCode): **Prompt #2**

> Program ./random_streams_for_perf_stats.elpi basically works, but there is no error handling when trying to write strings to files like in the SWI Prolog program!
>
> In case of a problem, the Elpi program in its current version just terminates, which is not the targeted behavior!
>
> Instead, an error message should be printed to the normal standard output and not to the error output to not be suppressed by the redirection with 2>/dev/null.
>
> The Elpi program should just continue with the remaining tasks if there is an error when trying to write to a file.

After another 3 minutes, I got a better working program.

<br/>

Then I expanded the AI coding work - preliminarily as it became obvious later - to the complete microbenchmark program: **Prompt #3**

> Program ./random_streams_for_perf_stats.elpi now works fine and should serve as the basis for a bigger program in Elpi.
>
> So, transpile program ./random_bitstring_and_flexible_password_generator.P for SWI Prolog into an Elpi program.
>
> Keep the terminal output of the SWI Prolog executable program faithfully, here for only positive outcomes for example:
>
> $ ./random_bitstring_and_flexible_password_generator
>
>
> generating a random bit stream...
>
> Bit stream has been written to disk under name:  random_bitstring.bin
>
> Byte stream has been written to disk under name: random_bitstring.byte
>
>
> Password of 12 printable chars OK? 'y' or another integer number >= 8: y
>
> Do you want me to use special characters like .;,+*... ? 'y' or 'n': y
>
> Your password of 12 characters is: usi@Vr@#)d}_
>
> $
>
> Run the Elpi program like this:
>
> $ elpi random_bitstring_and_flexible_password_generator.elpi -test 2>/dev/null

<br/>

While the generated program worked correctly according to my manual tests, only _then_ I had a view into its source code. That was careless and naive, because: **Prompt #4**

> Elpi program ./random_bitstring_and_flexible_password_generator.elpi works, but its architecture is wrong, and thus of its base program random_streams_for_perf_stats.elpi.
>
> Func write-to-file is calling func's bits-loop and hex-loop, which is too late.
>
> Instead of individual func's bits-loop and hex-loop, there should be only one recursive masterloop function like in the SWI Prolog programs.
>
> The masterloop function should also return a list of its generated random integer numbers to the main function.
> 
> The masterloop should also return two lists of binary and hexadecimal strings from these random numbers to the main function, which are then concatenated in the main function into two big strings, which are then written to their individual files.
>
> Only the random integer numbers in the list which is made in the masterloop function, and not newly created ones, are to be used for the following password generation.

And indeed, OpenCode and the LLM now also saw this **architectural deficit**, and both program have been refactored into versions I can live with, and which are saved here without any further modifications of mine after this last prompt.

<br/>

Lesson to learn from this episode:

> [!IMPORTANT]
> Have at least a superficial view into the source code after the **first** AI generated program!
> 
> architecture OK?
> 
> algorithm(s) OK?
> 
> constant, variable, function and module names OK?
> 
> what else?

Because if issues like these are not corrected early on, they may lead to an unnecessarily inferior and human unreadable source code basis of the whole AI generated software project.

<br/>

Which made me think of this:

## Is unattended AI coding leading to unmaintainable and unreadable software?

My guess for now is "yes".

But what do the experts say? See for example:

[Evaluating Code Slop in Long-Horizon Coding Agents](https://arxiv.org/html/2612.01914v1)

01 Dec 2026, by Shubham Gandhi, Shyam Agarwal, Nachiket Kotalwar, & Atharva Naik, Carnegie Mellon University:

> ..We therefore argue that coding agents should be evaluated by the maintainability of their work as well as by whether they complete tasks.

<br/>

##_end
