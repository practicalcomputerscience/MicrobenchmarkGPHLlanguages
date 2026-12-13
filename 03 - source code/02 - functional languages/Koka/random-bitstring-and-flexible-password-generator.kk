/* random-bitstring-and-flexible-password-generator.kk

2025-06-23
2026-06-17: refactored at function ask_password_length() to catch invalid input '8.0'
2026-06-18: renamed function input_a_valid_number() to is_all_digits()
2026-07-23: renamed function to better follow project conventions:
              ask_password_length -> input_a_valid_number
2026-09-16: eliminated this redundancy two times: if nbr == 0 then, because nbr should never be 0
2026-12-04: moved constants like END, m, a, c and n_char_default outside of main, like in the other functional programs
            fun integer_to_hex_string() made much shorter by Duck.ai.
2026-12-05: applied Google AI's refactoring of random-streams-for-perf-stats.kk also in this program
2026-12-14: using regular expressions: https://github.com/koka-lang/koka/blob/dev/lib/std/text/regex.kk


build on Ubuntu 24 LTS: $ koka -O2 -o random-bitstring-and-flexible-password-generator random-bitstring-and-flexible-password-generator.kk

run on Ubuntu 24 LTS:   $ ./random-bitstring-and-flexible-password-generator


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
import std/os/readline
import std/text/regex  // 2026-12-13


// 2026-12-04: move constants out of main:
val upper_limit = 62501  // 62501 for exactly 1M binary digits; val is immutable
// val upper_limit = 10  // for testing

val m = 65521  // = 2^16 - 15
val a = 17364
val c = 0

val file_bits_x   = "random_bitstring.bin"
val file_bits_hex = "random_bitstring.byte"

val n_char_default = 12

val print_re = regex(r"^[!-~]$")        // 2026-12-14
val alnum_re = regex(r"^[A-Za-z0-9]$")  // 2026-12-14


///////////////////////  user defined functions  ////////////////////////////
//
fun integer_to_bin_string(nbr : int) : <div|_e> string  // <div|_e> for effect typing
// this function is done according to the function of same name in the OCaml solution
  var buffer   := ""
  var aux_char := "0"  // this is a literal string

  fun aux (n : int, j : int)
    if n >= 0 && j >= 1 then
      aux (n / 2, j - 1)

      if n % 2 == 0 then aux_char := "0" else aux_char := "1"

      buffer := buffer ++ aux_char  // string concatenation

  // 2026-09-16: eliminate this redundancy: nbr should never be 0:
  // if nbr == 0 then
  //   "0000000000000000"
  // else
  aux(nbr, 16)
  buffer

// 2026-12-04: proposed implementation by Google AI
fun integer_to_hex_string(nbr : int) : string
  // Uses Koka's built-in hex formatter padded to 4 characters
  nbr.show-hex(width = 4, use-capitals = False, pre = "")

// 2026-06-17: Google AI
fun is_all_digits(s : string) : bool {
  s.list.all(fn(c) { c >= '0' && c <= '9' })
}


fun input_a_valid_number(n_char : int) : <console|_e> int  // 2026-06-17
  print("\nPassword of " ++ n_char.show ++ " printable chars OK? 'y' or another integer number >= 8: ")  // not println here
  val answer_str = readline()

  if answer_str == "y" then
    n_char

  // https://github.com/koka-lang/koka/blob/c9c313f09cc10c24386f97f3d80a22f3f132baed/lib/std/core/int.kk#L275
  else
    val n_char_ = parse-int(answer_str).default(0)  // 2026-06-17: 8.0 is accepted as a valid integer value!
    // returned type: maybe<int>; with .default(0) illegal integer numbers will be defaulted to 0

    if is_all_digits(answer_str) && n_char_ >= 8 then  // 2026-06-17
      n_char_
    else
      println("enter an integer number >= 8 or 'y'")
      input_a_valid_number(n_char)


fun answer_yes_or_no(): <console|_e> bool
  print("\nDo you want me to use special characters like .;,+*... ? 'y' or 'n': ")
  val answer_str = readline()
  // println(answer_str)  // for testing

  if answer_str == "y" then
    True
  else
    False


// 2026-12-14: not needed anymore, using regular expressions:
// fun cp_string(start : int, end : int) : <div|_e> string
//   var i := start
//   var str := ""
//   while { i <= end }
//     str       := str ++ char/string(int/char(i))
//     i         := i + 1
//   return str


fun binary_str_to_unsigned_int(inp_str : string) : <div|_e> int
// following: random_bitstring_and_flexible_password_generator.inko
  var out_nbr := 0  // result
  var power := 2
  var j := 0
  val char_v = inp_str.vector  // Convert a string to a vector of characters.
  var pos := char_v.length - 1

  while { j < char_v.length }
    val digit = @index(char_v, pos)

    if digit == '1' then
      out_nbr := out_nbr + pow(power, j)  // 48 --> '0', 49 --> '1'

    pos := pos - 1
    j   := j + 1

  return out_nbr


//------------------  iterative password creation  ---------------------------
//
// similar to the Racket solution
fun pw_generator(n_char_ : int, x_ : list<int>, pattern_ : regex)
  var pw_chars_ := ""
  var j         := 0  // counter for x
  val x_v        = x_.vector  // convert list into vector since vector allows access to individual elements
                              // like in binary_str_to_unsigned_int
  var char0_add := ""
  var char1_add := ""

  while { pw_chars_.count < n_char_ }
    val x_ind =  @index(x_v, j)

    // type error: abstract type(s) escape(s) into the context
    // inferred type: () -> <local<$h>,console/console,div,exn|_e> ()
    // => put function pw_generator() out of main into an extra user defined function to get rid of these type problems!
    //    2025-06-23: so far, this is true for the first programming language


    // println("\nx_ind = " ++ x_ind.show)  // for testing
    val bin0 = integer_to_bin_string(x_ind)
    // println("bin0 = " ++ bin0)  // for testing

    val bin0_0 = first(bin0, 8).string  // first(bin0, 8) is of type sslice --> string needed
    val bin0_1 = last(bin0, 8).string
    // println("bin0_0 = " ++ bin0_0 ++ " -- bin0_1 = " ++ bin0_1)  // for testing

    // "no batteries included": binary string to integer, binary string to unsigned integer (tags)
    val char0_nbr = binary_str_to_unsigned_int(bin0_0)
    val char1_nbr = binary_str_to_unsigned_int(bin0_1)
    // println("char0_nbr = " ++ char0_nbr.show ++ " -- char1_nbr = " ++ char1_nbr.show)  // for testing

    val char0 = char/string(int/char(char0_nbr))
    val char1 = char/string(int/char(char1_nbr))
    // println("char0 = " ++ char0 ++ " -- char1 = " ++ char1)  // for testing

    if char0.contains(pattern_) then
      char0_add := char0
    else
      char0_add := ""

    if char1.contains(pattern_) && (pw_chars_.count + 1) < n_char_ then
      char1_add := char1
    else
      char1_add := ""

    pw_chars_ := pw_chars_ ++ char0_add ++ char1_add

    j := j + 1

  return pw_chars_

//
////////////////////  end of user defined functions  ////////////////////////


fun main()  // fun: named function
  val x0 = srandom-int32-range(1.int32, m.int32).int  // strong random int32 uniformly distributed in the range [lo,hi).
  // println("\nx0 = " ++ x0.show)  // for testing

  // x: for implementing the OCaml solution with a Mutable array --> Todo:
  //   https://github.com/koka-lang/koka/blob/c9c313f09cc10c24386f97f3d80a22f3f132baed/lib/std/data/array.kk#L12
  //
  // though list append and string append exist:
  //   v2.1.1, 2021-03-08: bug fixes, use right-associative (++) for string- and list append (instead of (+)),
  //   improved internal string handling.
  //   https://github.com/koka-lang/koka/tree/c9c313f09cc10c24386f97f3d80a22f3f132baed

  println("\ngenerating a random bit stream...")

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
  val (x, bits_x, bits_hex) = masterloop(upper_limit, x0, [], [], [])  // here, x became wildcard _

  // println("\nx = " ++ x.show)  // for testing
  // println("\nbits_x = " ++ bits_x)  // for testing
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


  // make a password of n_char printable chars: user input requested here
  val n_char = input_a_valid_number(n_char_default)  // 2026-06-17
  // println("\nmain: n_char = " ++ n_char.show)  // for testing

  val with_special_chars = answer_yes_or_no()
  // println("\nmain: with_special_chars = " ++ with_special_chars.show)  // for testing

  // 2026-12-14: use regular expressions instead:
  // var char_set := ""
  // if with_special_chars then
  //   char_set := cp_string(33, 126)  // both inclusive
  // else
  //   char_set := cp_string(48, 57)  // both inclusive
  //   char_set := char_set ++ cp_string(65, 90)
  //   char_set := char_set ++ cp_string(97, 122)
  // println("\nchar_set = " ++ char_set)  // for testing
  val pattern = if with_special_chars then print_re else alnum_re

  // so far (2025-06-23), this function has been outsourced only in this programming language:
  val pw_chars = pw_generator(n_char, x, pattern)

  println("\nYour password of " ++ n_char.show ++ " characters is: " ++ pw_chars)  // 2026-12-14
  // Last statement in a block must be an expression

// end of random-bitstring-and-flexible-password-generator.kk
