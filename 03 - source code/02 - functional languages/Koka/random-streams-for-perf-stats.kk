/* random-streams-for-perf-stats.kk

2025-06-22/23
2026-09-16: eliminated this redundancy two times: if nbr == 0 then, because nbr should never be 0
2026-12-04: moved constants like END, m, a, c outside of main, like in the other functional programs.
            Fun integer_to_hex_string() made much shorter by Duck.ai.
            Program refactered by Google AI for substantially faster execution speed
            by replacing the string concatenations in the masterloop with list Cons(),
            a very functional approach.
2026-12-13: see below


build on Ubuntu 24 LTS: $ koka -o random-streams-for-perf-stats random-streams-for-perf-stats.kk  # for development
                        $ koka -O2 -o random-streams-for-perf-stats random-streams-for-perf-stats.kk  # for production -- 2026-01-26
                        # Google AI:
                          -O2 is usually recommended over -O3 for Koka benchmarks,
                          as -O2 enables full C optimizations and Perceus inlining
                          without triggering aggressive loop-unrolling bloat or
                          GCC -O3 static-analysis quirks.
                          Me: though: -O2, with Koka 3.2.9, is also emitting compilation warnings,
                              at least at the first time of compilation!
                          My tests show:
                            - no exe speed improvement with -O3 over -O2
                            - no exe speed improvement with -O2 over -O1 (Same C file generated)
                            - putting the integer random numbers, generated in the masterloop, into a vector
                              instead of a list is a more complicated solution without any exe speed improvement


run on Ubuntu 24 LTS:   $ ./random-streams-for-perf-stats
                        $ time ./random-streams-for-perf-stats --> real	0m0.038s


Koka is an open source programming language created in 2012 by Daan Leijen
https://pldb.io/concepts/koka.html


$ koka --version
Koka 3.2.9, 05:27:08 Sep 18 2026 (ghc release version)
...
$

*/


import std/num/random
import std/num/int32
import std/os/path
import std/os/file


// 2026-12-04: move constants out of main():
val upper_limit = 62500  // 62500 for exactly 1M binary digits; val is immutable
// val upper_limit = 10  // for testing

val m = 65521  // = 2^16 - 15
val a = 17364
val c = 0

val file_bits_x   = "random_bitstring.bin"
val file_bits_hex = "random_bitstring.byte"


///////////////////////  user defined functions  ////////////////////////////
//
// 2026-12-04: a (much) faster Google AI solution!
//             However, I will keep the old OCaml based solution
//             to not start another execution speed optimization circus
//             for the numerous programming languages which don't have an inbuilt function
//             for converting an integer value into its binary string representation.
//
// Google AI: precomputed 4-bit nibbles make binary conversion instant (O(1) lookups)
// val nibbles = [
//   "0000", "0001", "0010", "0011", "0100", "0101", "0110", "0111",
//   "1000", "1001", "1010", "1011", "1100", "1101", "1110", "1111"
// ].vector
//
// fun integer_to_bin_string(nbr : int) : exn string  // exn = exception
//   val n3 = nibbles[(nbr / 4096) % 16]
//   val n2 = nibbles[(nbr / 256) % 16]
//   val n1 = nibbles[(nbr / 16) % 16]
//   val n0 = nibbles[nbr % 16]
//   n3 ++ n2 ++ n1 ++ n0
//
fun integer_to_bin_string(nbr : int) : <div|_e> string  // <div|_e> for effect typing
// this function is done according to the function of same name in the OCaml solution
  var buffer   := ""
  var aux_char := "0"  // this is a literal string

  fun aux (n : int, j : int)
    if n >= 0 && j >= 1 then
      aux (n / 2, j - 1)

      // if n % 2 == 0 then
      //   aux_char := "0"
      // else
      //   aux_char := "1"
      // 2026-12-13: shorter:
      if n % 2 == 0 then aux_char := "0" else aux_char := "1"

      buffer := buffer ++ aux_char  // string concatenation

  // 2026-09-16: eliminate this redundancy: nbr should never be 0:
  // if nbr == 0 then
  //   "0000000000000000"
  // else
  aux(nbr, 16)
  buffer


// 2026-12-04: proposed implementation by Google AI
//             I will take this solution for its idiomatic syntax
//             and for just being shorter:
fun integer_to_hex_string(nbr : int) : string
  // Uses Koka's built-in hex formatter padded to 4 characters
  nbr.show-hex(width = 4, use-capitals = False, pre = "")

// 2026-12-04: alternative by Google AI with similar exe time:
// val hex-digits = [
//   "0", "1", "2", "3", "4", "5", "6", "7",
//   "8", "9", "a", "b", "c", "d", "e", "f"
// ].vector
// fun integer_to_hex_string(nbr : int) : exn string
//   val h3 = hex-digits[(nbr / 4096) % 16]
//   val h2 = hex-digits[(nbr / 256) % 16]
//   val h1 = hex-digits[(nbr / 16) % 16]
//   val h0 = hex-digits[nbr % 16]
//   h3 ++ h2 ++ h1 ++ h0

//
////////////////////  end of user defined functions  ////////////////////////


fun main()  // fun: named function
  val x0 = srandom-int32-range(1.int32, m.int32).int  // strong random int32 uniformly distributed in the range [lo,hi).
  // println("\nx0 = " ++ x0.show)  // for testing

  // x: for implementing the OCaml solution with a Mutable array --> Todo:
  //   https://github.com/koka-lang/koka/blob/dev/lib/std/data/array.kk#L12
  //
  // though list append and string append exist:
  //   v2.1.1, 2021-03-08: bug fixes, use right-associative (++) for string- and list append (instead of (+)),
  //   improved internal string handling.
  //   https://github.com/koka-lang/koka/blob/dev/support/vscode/koka.language-koka/whatsnew.md?plain=1#L250

  println("\ngenerating a random bit stream...")

  //----------------------  recursive master loop  -----------------------------
  //
  // refactored by Google AI with prepending to lists in O(1) instead of appending to strings in O(N):
  fun masterloop(i : int, current_seed : int, x_ : list<int>,
                 bits_x_list : list<string>, bits_hex_list : list<string>) : <div|_e> (list<int>, string, string)
    // div: may not terminate (diverge)
    // _e:  wildcard effect type

    if i == 0 then
      // finally, reverse all lists and join lists of strings into big strings:
      (x_.reverse, bits_x_list.reverse.join, bits_hex_list.reverse.join)
    else
      // println("\ni = " ++ i.show)  // for testing

      val new_seed = (a * current_seed + c) % m
      // println("  new_seed = " ++ new_seed.show)  // for testing

      val bits_x_str = integer_to_bin_string(new_seed)
      // println("  bits_x_str = " ++ bits_x_str)  // for testing

      val bits_hex_str = integer_to_hex_string(new_seed)
      // println("  bits_hex_str = " ++ bits_hex_str)  // for testing

      masterloop(i - 1, new_seed,  // recursion
                 Cons(new_seed, x_), Cons(bits_x_str, bits_x_list), Cons(bits_hex_str, bits_hex_list))

  // val (x, bits_x, bits_hex) = masterloop(upper_limit, x0, [], [], [])  // for testing
  val (_, bits_x, bits_hex) = masterloop(upper_limit, x0, [], [], [])  // here, x became wildcard _

  // println("\nx = " ++ x.show)  // for testing
  // println("bits_x = " ++ bits_x)  // for testing
  // println("bits_hex = " ++ bits_hex)  // for testing

  // write bit stream to disk:
  handle/try(fn(exn) {  // exn = exception
    println("could not write to file: " ++ file_bits_x ++ " ! -- " ++ exn.message)
  }) {
    write-text-file(file_bits_x.path, bits_x)
    println("Bit stream has been written to disk under name:  " ++ file_bits_x)
  }

  // write byte stream to disk:
  handle/try(fn(exn) {
    println("could not write to file: " ++ file_bits_hex ++ " ! -- " ++ exn.message)
  }) {
    write-text-file(file_bits_hex.path, bits_hex)
    println("Byte stream has been written to disk under name: " ++ file_bits_hex)
  }

  // Last statement in a block must be an expression


// end of random-streams-for-perf-stats.kk
