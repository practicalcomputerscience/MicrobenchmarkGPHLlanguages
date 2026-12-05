# Koka

Koka is "a strongly typed functional-style language with effect types and handlers":

- http://koka-lang.org/
- https://github.com/koka-lang/koka
  
..and has been in development since 2012 by Daan Leijen, who is still at Microsoft Research (as of December 2026): https://www.microsoft.com/en-us/research/people/daan/

<br/>

Koka source code files are first transpiled into C source code files, which are then compiled with the "usual" C compiler, here gcc.

The Koka compiler itself is written in [Haskell](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/02%20-%20functional%20languages/Haskell#haskell) and compiled using the GHC (Glasgow Haskell Compiler).

Google AI:

> Haskell is a very common implementation language for research compilers because algebraic data types and pattern matching make AST transformations and type inference straightforward to express.

AST = Abstract Syntax Tree

---

Table of contents:

- [Installation tips](#installation-tips)
- [Be careful with plain string concatenations in a bigger loop](#be-careful-with-plain-string-concatenations-in-a-bigger-loop)
- [A much faster user defined function integer_to_bin_string() with precomputed 4-bit nibbles](#a-much-faster-user-defined-function-integer_to_bin_string-with-precomputed-4-bit-nibbles)

<br/>

---

## Installation tips

I installed and later version upgraded Koka (from originally v3.2.2) as officially described here: https://github.com/koka-lang/koka/releases/tag/v3.2.9

```
$ curl -sSL https://github.com/koka-lang/koka/releases/download/v3.2.9/install.sh | sh
Installing koka v3.2.9 for ubuntu linux-x64
...
Installed Koka v3.2.9 at /usr/local/bin/koka

Type 'koka' to enter the interactive compiler

$ koka --version
Koka 3.2.9, 05:27:08 Sep 18 2026 (ghc release version)
...
$ 
```

<br/>

## Be careful with plain string concatenations in a bigger loop

My original solution from 2025 was based on this idea, which is often not a good idea (but not in all cases!), also not in functional programming:

> This program is doing simple string concatenations with the _++_ operator in a recursive loop (_bits_x := bits_x ++ bits_x_str_), ...

<br/>

Fast forward to December 2026, and while doing another cleanup job at the implementations with functional programming languages, Google AI noticed that in
program [random-streams-for-perf-stats.kk](./random-streams-for-perf-stats.kk) replacing the plain string concatenations with the _++_ operator in the recursive masterloop with list _Cons()_
could lead to much faster executable, and is a very functional approach anyway.

Indeed, the program execution time dropped substantially from over 3 seconds to just around 39 milliseconds in its current version!

So, I could move Koka from the list of [Languages that were too slow](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/30%20-%20languages%20that%20didn't%20make%20it%20to%20my%20list#languages-that-were-too-slow) to my "official" list of languages at the [Master diagram with most program environments](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/02%20-%20execution%20times#master-diagram-with-most-program-environments). 

According to my test, putting the randomly generated integer numbers (x_) into a _vector_ instead of a _list_, didn't improve execution speed further (so, I didn't do it).

I didn't try to put the strings computed from the randomly generated integer numbers (_bits_x_str_ and _bits_hex_str_) into vectors too, since Google AI suggested not to do it.

By the way: the mutable _**array**_ type is not implemented yet ([github.com/koka-lang/koka/blob/dev/lib/std/data/array.kk#L9](https://github.com/koka-lang/koka/blob/dev/lib/std/data/array.kk#L9)).

<br/>

### A much faster user defined function _integer_to_bin_string()_ with precomputed 4-bit nibbles

Google AI suggested also to refactor user defined function _integer_to_bin_string()_ into this, when you only have to process (unsigned) integer numbers of 16 bits length:

```
// Google AI: precomputed 4-bit nibbles make binary conversion instant (O(1) lookups)
val nibbles = [
  "0000", "0001", "0010", "0011", "0100", "0101", "0110", "0111",
  "1000", "1001", "1010", "1011", "1100", "1101", "1110", "1111"
].vector

fun integer_to_bin_string(nbr : int) : exn string  // exn = exception
  val n3 = nibbles[(nbr / 4096) % 16]
  val n2 = nibbles[(nbr / 256) % 16]
  val n1 = nibbles[(nbr / 16) % 16]
  val n0 = nibbles[nbr % 16]
  n3 ++ n2 ++ n1 ++ n0
```

..though I didn't use this algorithm to not start another execution speed optimization circus for the numerous programming languages (19 times as of 2026-12-05!) which don't have an inbuilt function
for converting an integer value into its binary string representation. (Instead, I just re-used the established idea as implemented in the [OCaml solution](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/master/03%20-%20source%20code/02%20-%20functional%20languages/OCaml/random_streams_for_perf_stats_main.ml#L56) for example.)

Implementing this Google AI solution, only at user defined function _integer_to_bin_string()_, could bring down execution substantially further to about 14 milliseconds!
(measured with command _$ sudo perf stat -r 20 ./random-streams-for-perf-stats-nibbles_ for example.)

The idea of this algorithm could also be used to compute the hexadecimal string representation of an integer number, like this Google AI solution for Koka for example:

```
val hex-digits = [
  "0", "1", "2", "3", "4", "5", "6", "7",
  "8", "9", "a", "b", "c", "d", "e", "f"
].vector
fun integer_to_hex_string(nbr : int) : exn string
  val h3 = hex-digits[(nbr / 4096) % 16]
  val h2 = hex-digits[(nbr / 256) % 16]
  val h1 = hex-digits[(nbr / 16) % 16]
  val h0 = hex-digits[nbr % 16]
  h3 ++ h2 ++ h1 ++ h0
```

However, in case of Koka, this is not making a faster executable than using again Google AI's idea to just use inbuilt Koka function _.show-hex()_ (which I overlooked when initially writing this program):

```
fun integer_to_hex_string(nbr : int) : string
  // Uses Koka's built-in hex formatter padded to 4 characters
  nbr.show-hex(width = 4, use-capitals = False, pre = "")
```

However, in languages which miss such an inbuilt function, I will also stick to this  established idea as implemented in the [Standard ML](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/master/03%20-%20source%20code/02%20-%20functional%20languages/Standard%20ML/random_streams_for_perf_stats.sml#L73) solution for example:

```
fun integer_to_hex_string (n : int): string =
  let
    fun toHex 0 = ""
      | toHex n = toHex (n div 16) ^
        (let
           val mod_ = n mod 16
         in
          case mod_ of
              0  => "0"
            | 1  => "1"
            | 2  => "2"
            | 3  => "3"
            | 4  => "4"
            | 5  => "5"
            | 6  => "6"
            | 7  => "7"
            | 8  => "8"
            | 9  => "9"
            | 10 => "a"
            | 11 => "b"
            | 12 => "c"
            | 13 => "d"
            | 14 => "e"
            | 15 => "f"
            | _ => ""
         end)
    val hexadec = toHex n
    val paddedHex = StringCvt.padLeft #"0" 4 hexadec
  in
    paddedHex
  end
```

<br/>

##_end
