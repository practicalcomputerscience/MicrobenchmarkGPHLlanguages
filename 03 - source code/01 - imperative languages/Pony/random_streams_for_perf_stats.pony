/*
random_streams_for_perf_stats.pony

2026-12-14
2026-12-18: - compiled with faster, Do-It-Yourself (DIY) ponyc version
            - another env.out.flush() added for better portability
            - just calling Rand() gets you always the same random seed of: x: U64 = 5489, y: U64 = 0
              at https://github.com/ponylang/ponyc/blob/main/packages/random/xoroshiro.pony#L22 !!
              So, I use Pony's advice to seed it with Time.now()


build on Ubuntu 24 LTS: make a dedicated project directory and save this source code file there:
                        $ mkdir ./random_streams_for_perf_stats
                        $ cd ./random_streams_for_perf_stats

                        do this after every source code change:
                        $ ponyc --cpu x86-64-v3  # compile with this switch for better portability

run on Ubuntu 24 LTS:   $ ./random_streams_for_perf_stats
                        ($ time ./random_streams_for_perf_stats => real	0m0.072s  # precompiled ponyc v.0.78.2
                        $ time ./random_streams_for_perf_stats => real	0m0.015s  # Do-It-Yourself ponyc v.0.78.2


Some original notes of from Muse Ember 1.1 in the header comment block left by me :
  Pony naming rules require type names to start with an upper-case letter and
  variable/field names with a lower-case letter.


$ ponyc --version  # Do-It-Yourself (DIY) ponyc version, system-wide installation
0.78.2-0c9724df1 [release]
Compiled with: LLVM 23.1.7 -- Clang-23.0.0-x86_64
Defaults: pic=true  # this  means that ponyc compiles programs into Position Independent Code (PIC) by default
$


Most of this program has been originally transpiled from the
C++ version random_bitstring_and_flexible_password_generator.cpp,
here with Muse Ember 1.1 ("free") and OpenRouter and OpenCode (v2.4.3), and the ponyc compiler installed locally;
specifically, the very hard part to read user input from the keyboard into a string at a terminal.

*/


use "files"
use "random"
use "time"  // 2026-12-18: using Time.now() as a seed for the default PRNG:
            //             https://github.com/ponylang/ponyc/blob/main/packages/random/random.pony#L12 

actor Main
  let upper_limit: USize = 62501  // for exactly 1M binary digits; let means the variable can only be assigned once.
  let m1: USize          = upper_limit * 16
  let k250: USize        = upper_limit * 4

  let m: USize = 65521  // = 2^16 - 15
  let a: USize = 17364
  let c: USize = 0

  let file_bits_x: String val = "random_bitstring.bin"
  let file_bits_hex: String val = "random_bitstring.byte"


  new create(env: Env) =>
    var main_return_val: I32 = 0

    // var x: Array[USize] iso = recover Array[USize].init(0, upper_limit) end
    // 2026-12-17: same like bits_x + bits_hex
    var x: Array[USize] ref = Array[USize].init(0, upper_limit)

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
      // bits_x.append(bits_x_str)  // no faster executable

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

    env.exitcode(main_return_val)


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

  // end of user defined functions
  //
  ///////////////////////////////////////////////////////


// end of random_bitstring_and_flexible_password_generator.pony
