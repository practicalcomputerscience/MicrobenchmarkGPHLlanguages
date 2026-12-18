/*
random_bitstring_and_flexible_password_generator.pony

2026-12-15
2026-12-17: additional output flushing is needed here (but not in random_streams_for_perf_stats.pony)
            user defined function read_line_as_string() refactored by Google AI.
2026-12-18: - compiled with faster, Do-It-Yourself (DIY) ponyc version
            - another env.out.flush() added for better portability
            - just calling Rand() gets you always the same random seed of: x: U64 = 5489, y: U64 = 0
              at https://github.com/ponylang/ponyc/blob/main/packages/random/xoroshiro.pony#L22 !!
              So, I use Pony's advice to seed it with Time.now()


build on Ubuntu 24 LTS: $ make a dedicated project directory and save this source code file there:
                        $ mkdir ./random_bitstring_and_flexible_password_generator
                        $ cd ./random_bitstring_and_flexible_password_generator

                        do this after every source code change:
                        $ ponyc --cpu x86-64-v3  # compile with this switch for better portability

run on Ubuntu 24 LTS:   $ ./random_bitstring_and_flexible_password_generator


Some originally notes left from Muse Ember 1.1:
  Pony naming rules require type names to start with an upper-case letter and
  variable/field names with a lower-case letter.


$ ponyc --version  # Do-It-Yourself (DIY) ponyc version, system-wide installation
0.78.2-0c9724df1 [release]
Compiled with: LLVM 23.1.7 -- Clang-23.0.0-x86_64
Defaults: pic=true  # this means that ponyc compiles programs into Position Independent Code (PIC) by default
$


Most of this program has been originally transpiled from the
C++ version random_bitstring_and_flexible_password_generator.cpp,
here with Muse Ember 1.1 ("free") and OpenRouter and OpenCode (v2.4.3), and the ponyc compiler installed locally;
specifically, the very hard part to read user input from the keyboard into a string at a terminal.
User defined function read_line_as_string() has been later been simplified by Google AI.

*/


use "files"
use "random"
use iregex = "iregex"
use "time"  // 2026-12-18: using Time.now() as a seed for the default PRNG:
            //             https://github.com/ponylang/ponyc/blob/main/packages/random/random.pony#L12

// Synchronous stdin input (fd 0), one byte at a time, as C++'s getline() does.
// this is for reading user input at the terminal:
use @read[ISize](fd: I32, buf: Pointer[U8] tag, count: USize)


actor Main
  let upper_limit: USize = 62501  // for exactly 1M binary digits; let means the variable can only be assigned once.
  // let upper_limit: USize = 50  // for testing
  let m1: USize          = upper_limit * 16
  let k250: USize        = upper_limit * 4

  let m: USize = 65521  // = 2^16 - 15
  let a: USize = 17364
  let c: USize = 0

  let file_bits_x: String val = "random_bitstring.bin"
  let file_bits_hex: String val = "random_bitstring.byte"

  let print_re: (iregex.IRegexp | None) =
    match iregex.IRegexpCompiler.parse("[!-~]")
    | let re: iregex.IRegexp => re
    else None
    end

  let alnum_re: (iregex.IRegexp | None) =
    match iregex.IRegexpCompiler.parse("[A-Za-z0-9]")  // 2026-12-17
    | let re: iregex.IRegexp => re
    else None
    end

  new create(env: Env) =>
    var main_return_val: I32 = 0

    // var x: Array[USize] iso = recover Array[USize].init(0, upper_limit) end
    // 2026-12-17: same like bits_x + bits_hex
    var x: Array[USize] ref = Array[USize].init(0, upper_limit)
    // iso:     reference capability – read and write uniqueness
    // recover: removes the reference capability of a variable

    (let sec, let nsec) = Time.now()        // 2026-12-18
    let rand = Rand(sec.u64(), nsec.u64())  // 2026-12-18
    try x(0)? = rand.int[USize](m - 1) + 1 end  // int: a random integer in [0, n)
    // https://stdlib.ponylang.io/src/random/random/#L-0-143

    var bits_x: String ref = String(m1)  // Google AI from: var bits_x: String iso = recover String(m1) end
    var bits_x_str: String val = ""
    var byte_nbr: USize = 0

    var bits_hex: String ref = String(k250)  // Google AI
    var bits_hex_str: String val = ""

    env.out.print("\ngenerating a random bit stream...")
    // env.out.print() automatically appends a newline to the end of a string,
    // which should trigger an immediate flush in most terminal environments.

    var i: USize = 1
    while i < upper_limit do
      let x_prev: USize = try x(i - 1)? else 0 end
      let x_i: USize = ((a * x_prev) + c) % m
      try x(i)? = x_i end

      bits_x_str = integer_to_bin_string(x_i)
      byte_nbr = (i - 1) * 16
      if bits_x.size() == byte_nbr then
        bits_x.append(bits_x_str)
      end

      bits_hex_str = integer_to_hex_string(x_i)
      byte_nbr = (i - 1) * 4
      if bits_hex.size() == byte_nbr then
        bits_hex.append(bits_hex_str)
      end

      i = i + 1
    end

    env.out.flush()  // 2026-12-18: this flushing is absolutely needed here!


    // Write bit stream to disk:
    let f1_path = FilePath(FileAuth(env.root), file_bits_x)
    let f1 = File(f1_path)
    if not f1.valid() then
      env.err.print("could not write to file: " + file_bits_x + " !")
      main_return_val = 1
    else
      // f1.set_length(0)  // ofstream truncates the file; C++ left-over
      f1.write(consume bits_x)
      env.out.print("Bit stream has been written to disk under name:  " + file_bits_x)
      f1.dispose()
    end

    // Write byte stream to disk:
    let f2_path = FilePath(FileAuth(env.root), file_bits_hex)
    let f2 = File(f2_path)
    if not f2.valid() then
      env.err.print("could not write to file: " + file_bits_hex + " !")
      main_return_val = 1
    else
      // f2.set_length(0)  // ofstream truncates the file; C++ left-over
      f2.write(consume bits_hex)
      env.out.print("Byte stream has been written to disk under name: " + file_bits_hex)
      f2.dispose()
    end


    // make a password of N_CHAR printable chars: user input requested here
    var n_char: USize = 12
    var answer: Bool  = false
    var endptr: USize = 0

    while not answer do
      n_char = 12
      env.out.write("\nPassword of " + n_char.string() + " printable chars OK? 'y' or another integer number >= 8: ")
      env.out.flush()  // this flushing is absolutely needed here!
      var answer_str: String val = read_line_as_string()  // safe stdin, like getline in C++ in its own user defined function
      // env.out.print("answer_str=" + answer_str)  // for testing

      if answer_str == "y" then
        answer = true
      else
        /*
        // C++: strtol(answer_str.c_str(), &endptr, 10), with endptr reported as the number of characters consumed.
        // strtol first skips leading whitespace and an optional '+'; do the same.
        // me: this is redundant; there's no specific need to replicate
        //     C++'s strtol() (Interprets an integer value in a byte string pointed to by str) function here.
        //     White char's are anyway not accepted below:
        while answer_str.size() > 0 do
          let first_char: U8 = try answer_str(0)? else U8(0) end
          if (first_char == ' ') or (first_char == '\t') then
            answer_str = answer_str.trim(1)
          else
            break
          end
        end
        // env.out.print("answer_str=" + answer_str)  // for testing

        // no specific need to accept the '+' char here:
        if answer_str.size() > 0 then
          let first_char: U8 = try answer_str(0)? else U8(0) end
          if first_char == '+' then
            answer_str = answer_str.trim(1)
          end
        end
        */

        var parsed: (I64, USize) = (0, 0)
        try parsed = answer_str.read_int[I64](0, 10)? end
        endptr = parsed._2

        if endptr != answer_str.size() then
          env.out.print("enter an integer number >= 8 or 'y'")
        elseif parsed._1 < 8 then
          env.out.print("enter an integer number >= 8 or 'y'")
        else
          n_char = parsed._1.usize()
          answer = true
        end
      end
    end
    // env.out.print("n_char = " + n_char.string())  // for testing

    var with_special_chars: Bool  = true  // "true" default
    answer = false
    while not answer do
      env.out.write("\nDo you want me to use special characters like .;,+*... ? 'y' or 'n': ")
      env.out.flush()  // this flushing is absolutely needed here!
      var answer_str: String val = read_line_as_string()

      if answer_str == "y" then
        answer = true
      else
        with_special_chars = false
        answer = true
      end
    end
    // env.out.print("with_special_chars = " + with_special_chars.string())  // for testing

    let pattern: (iregex.IRegexp | None) =
      if with_special_chars then print_re else alnum_re end

    // var pw_chars: String iso = recover String end
    var pw_chars: String ref = String
    var bin0: String val = ""
    var bin0_0: String val = ""
    var bin0_1: String val = ""

    i = 0  // char counter for the password
    var j: USize = 0  // counter for x

    // The j bound only guards against running past the end of x for
    // absurdly large n_char values (undefined behaviour in the C++
    // program); it is never reached for ordinary password lengths.
    while (i < n_char) and (j < upper_limit) do
      let x_j: USize = try x(j)? else 0 end

      bin0 = integer_to_bin_string(x_j)  // format_to(bin0, "{:016b}", x[j]);

      bin0_0 = bin0.trim(0, 8)
      bin0_1 = bin0.trim(8, 16)

      // strtol(bin0_0, &endptr, 2) and strtol(bin0_1, &endptr, 2)
      var parsed0: (USize, USize) = (0, 0)
      try parsed0 = bin0_0.read_int[USize](0, 2)? end
      let char0a: USize = parsed0._1
      endptr = parsed0._2

      var parsed1: (USize, USize) = (0, 0)
      try parsed1 = bin0_1.read_int[USize](0, 2)? end
      let char1a: USize = parsed1._1
      endptr = parsed1._2

      let char0b: U8 = char0a.u8()  // static_cast<char>(char0a)
      let char1b: U8 = char1a.u8()  // static_cast<char>(char1a)

      // for regex_match() we need the string type
      let char0c: String val = recover val String .> push(char0b) end
      let char1c: String val = recover val String .> push(char1b) end

      let char0_matches: Bool =
        match pattern
        | let re: iregex.IRegexp => re.is_match(char0c)
        else false
        end
      let char1_matches: Bool =
        match pattern
        | let re: iregex.IRegexp => re.is_match(char1c)
        else false
        end

      if char0_matches then
        pw_chars.push(char0b)
        i = i + 1
      end

      if char1_matches and (i < n_char) then
        pw_chars.push(char1b)
        i = i + 1
      end

      j = j + 1
    end

    env.out.print("\nYour password of " +  n_char.string() + " characters is: " + consume pw_chars)

    env.exitcode(main_return_val)
    // end of environment env


  ///////////////////////////////////////////////////////
  //
  // user defined functions

  fun box integer_to_bin_string(value: USize): String val =>
    """
    Format value as {:016b}: 16 binary digits, zero padded.
    """
    let bits_x_str = recover String(16) end
    var bit: USize = 16
    while bit > 0 do
      bit = bit - 1
      if ((value >> bit) and 1) == 1 then
        bits_x_str.push('1')
      else
        bits_x_str.push('0')
      end
    end
    recover val bits_x_str.clone() end


  fun box integer_to_hex_string(value: USize): String val =>
    """
    Format value as {:04x}: 4 lower-case hex digits, zero padded.
    """
    let bits_hex_str = recover String(4) end
    var nibble_index: USize = 4
    while nibble_index > 0 do
      nibble_index = nibble_index - 1
      let nibble: USize = (value >> (nibble_index * 4)) and 0x0f
      let digit: U8 =
        if nibble < 10 then
          '0' + nibble.u8()
        else
          'a' + (nibble - 10).u8()
        end
      bits_hex_str.push(digit)
    end
    recover val bits_hex_str.clone() end


  /*
  // Muse Ember's 1.1 original version:
  fun box read_line_as_string(): String val =>
    """
    Read one line from stdin (fd 0), without the trailing newline, mirroring C++'s std::getline(std::cin, answer_str).
    A trailing carriage return is also dropped.
    """
    // me: this is not needed here:
    //     On end-of-file before any character was read, return "y" so that the default answers are accepted
    //     instead of spinning forever on EOF the way the C++ program would.
    let line: String iso   = recover String end
    var buf: Array[U8] iso = recover Array[U8].init(0, 1) end
    var saw_newline: Bool  = false
    var saw_eof: Bool      = false

    while true do
      let n: ISize = @read(0, buf.cpointer(), 1)
      if n <= 0 then
        saw_eof = true
        break
      end

      try
        let b: U8 = buf(0)?
        if b == '\n' then
          saw_newline = true
          break
        end
        line.push(b)
      else
        saw_eof = true
        break
      end
    end

    if line.size() > 0 then
      try
        if line(line.size() - 1)? == '\r' then
          line.pop()?
          None
        end
      end
    end

    // me: this extra safeguard is not needed here:
    if saw_eof and (not saw_newline) and (line.size() == 0) then
      return "y"
    end

    recover val line.clone() end  // Google AI: this is redundant
  */


  // 2026-12-17: refactored by Google AI: 2 lines of source code shorter:
  fun box read_line_as_string(): String val =>
    """
    Read one line from stdin (fd 0), without the trailing newline or carriage return.
    """
    recover val
      let line = String(99)  // 99 instead of 64 (Google) like in the other restricted implementations
      let buf = Array[U8].init(0, 1)

      while true do
        let n = @read(0, buf.cpointer(), 1)
        if n <= 0 then
          break
        end

        try
          let b = buf(0)?
          if b == '\n' then
            break
          end
          line.push(b)
        else
          break
        end
      end

      try
        if (line.size() > 0) and (line(line.size() - 1)? == '\r') then
          line.pop()?
        end
      end

      line
    end

  // end of user defined functions
  //
  ///////////////////////////////////////////////////////


// end of random_bitstring_and_flexible_password_generator.pony
