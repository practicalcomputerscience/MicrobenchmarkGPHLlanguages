# random_bitstring_and_flexible_password_generator.mojo
#
# 2025-05-05/06/07/21/22, 2025-06-18, 2025-12-13, 2025-12-18: see below
# 2026-01-10: Valgrind is also raising now a SIGILL signal even with prior program modifications at var char_set
#             => so, I will re-implement the old version, even though Valgrind will kill this program
#
# 2026-05-28: refactor for Mojo v.1.0.0
# 2026-05-28: no refactoring from char_set to pattern (for regular expressions), because Mojo v.1.0.0 still doesn't support them natively
# 2026-07-23: saving one more source lines of code (redundant)
# 2026-12-19: refactored for Mojo v.1.3.0
#
#
# build on Ubuntu 24 LTS: make this only once:
#                         # make a Mojo project in a virtual Pixi environment:
#                         $ pixi init password_encryption -c https://conda.modular.com/max/ -c conda-forge
#                         $ cd password_encryption
#                         $ pixi add mojo  # install the Mojo package if not done yet
#                         $ pixi shell  # change into a Pixi shell
#
#                         make this after every source code change inside the Pixi shell:
#                         $ mojo build --mcpu=x86-64-v3 random_bitstring_and_flexible_password_generator.mojo
#                         # switch --mcpu=x86-64-v3 is for good portability
#                         $ exit  # leave the Pixi shell after project work
#
# run on Ubuntu 24 LTS:   $ ./random_bitstring_and_flexible_password_generator  # execution doesn't need a Pixi shell
#
#
# see from Zig:
#   this is not working:  $ mojo build random_bitstring_and_flexible_password_generator.mojo -mcpu=native-avx512f
#                      => $ mojo: error: failed to create target info: unknown target triple 'unknown-unknown-linux'
#   this is not working:  $ .. -mcpu=native => mojo: error: failed to...
#                         https://mojolang.org/docs/cli/build/
#
#
# Valgrind, 2025-05-22 --> Illegal instruction (core dumped): how to fix??
#                      --> solution: not using ***char_set*** in this program,
#                                    but there are still bytes left on the heap at exit
#
#
# $ mojo --version  # run this command only in a Pixi shell!!
# Mojo 1.4.0.dev2026121809 (4dff5a63)
# $


from std.random import random_ui64, seed  # 2026-05-28
# from memory.unsafe_pointer import UnsafePointer  # 2025-05-22, this doesn't make a difference


def main() raises:  # 2026-05-28
    comptime END = 62501  # 62501 for exactly 1M binary digits
    # comptime END  = 25  # for testing
    # comptime M1   = 1_000_000
    # comptime K250 = 250_000

    comptime m    = 65521  # = 2^16 - 15
    comptime a    = 17364
    comptime c    = 0

    comptime file_bits_x   = "random_bitstring.bin"   # 2026-12-19
    comptime file_bits_hex = "random_bitstring.byte"  # 2026-12-19

    # var x = UnsafePointer[UInt32].alloc(END)
    var x = List[UInt32]()  # List is a dynamically-sized array of elements => this has the same speed than UnsafePointer

    var bits_x:     String = ""
    var bits_hex:   String = ""  # needed for program ENT - A Pseudorandom Number Sequence Test Program

    seed()
    x.append(UInt32(random_ui64(1, m - 1)))  # min and max are inclusive

    print("\ngenerating a random bit stream...")
    for i in range(1,END):
        var x_now = (a*x[i-1] + c) % m  # 2026-12-19
        x.append(x_now)

        # bit stream:
        var bits_x_str      = bin(x_now, prefix = "").ascii_rjust(width = 16, fillchar = "0")  # 2026-05-28
        # print("\n", bits_x_str, sep="")  # for testing
        bits_x             += bits_x_str

        # byte stream for program ENT:
        var bits_hex_str    = hex(x_now, prefix = "").ascii_rjust(width = 4, fillchar = "0")  # 2026-05-28
        # print(bits_hex_str)  # for testing
        bits_hex           += bits_hex_str  # 2026-05-28


    # writing streams to files:
    try:
      with open(file_bits_x, "w") as f:
          f.write(bits_x)
      print("Bit stream has been written to disk under name: ", file_bits_x)  # 2026-12-19
    except:
      print("could not write to file:", file_bits_x)

    try:
      with open(file_bits_hex, "w") as f:
          f.write(bits_hex)
      print("Byte stream has been written to disk under name:", file_bits_hex)
    except:
      print("could not write to file:", file_bits_hex)


    # make a password of N_CHAR printable chars: user input requested here
    var N_CHAR: Int = 12
    var answer: Bool = False
    var answer_str: String
    while not answer:
        N_CHAR = 12
        var q1_str = String("\nPassword of ", N_CHAR, " printable chars OK? 'y' or another integer number >= 8: ")
        answer_str = input(q1_str)

        if answer_str == "y":
          answer = True
          # N_CHAR = 12
        else:
          try:
            _ = Int(answer_str)
          except:
            # N_CHAR = 12  # redundant, 2026-07-23
            print("enter an integer number >= 8 or 'y'")
          else:
            N_CHAR = Int(answer_str)
            if N_CHAR < 8:
              print("enter an integer number >= 8 or 'y'")
            else:
              answer = True


    var WITH_SPECIAL_CHARS: Bool = True
    answer = False

    while not answer:
      var q2_str = String("\nDo you want me to use special characters like .;,+*... ? 'y' or 'n': ")
      answer_str = input(q2_str)

      if answer_str == "y":
        answer = True
      else:
        WITH_SPECIAL_CHARS = False
        answer = True


    # 2026-01-10:
    # this is the original definition of char_set, which will make Valgrind kill this program.
    # However, it's not only this definition which will make Valgrind kill this program.
    # So, any changes to make this program 'Valgrind-proof' may be futile,
    # while trying to keep it idiomatic and still compiling it with:
    # "$ mojo build random_bitstring_and_flexible_password_generator.mojo" in this fast evolving language.
    var char_set: String = ""
    if WITH_SPECIAL_CHARS == True:
        # add chars dec 33 .. dec 126:
        for i in range(33,127):
          char_set += chr(i)
    else:
        char_set = "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz"


    var i = 0  # char counter for the password
    var j = 0  # counter for x
    var pw_chars: String = ""

    while i < N_CHAR:
      var bin0 = bin(x[j], prefix = "").ascii_rjust(width = 16, fillchar = "0")  # 2026-05-28, 2026-12-19
      # bin(x[j]): no padding:
      #   0b1000001101100001 --> 16 bits
      #   0b11100110010011
      #   0b101110011010
      # https://mojolang.org/docs/std/builtin/string_literal/StringLiteral/#ascii_rjust
      # print("\n")  # for testing
      # print(bin0)  # for testing

      # 2026-05-28: old solution:
      # bin0_0 = "0b" + bin0[0:8]
      # bin0_1 = "0b" + bin0[8:16]

      # 2026-05-28: new solution:
      # StringSlice
      # https://mojolang.org/docs/std/collections/string/string_slice/StringSlice/
      # A StringSlice is a lightweight view into string data that lets you look at part (or all)
      # of an string without copying the data.
      # Unlike a String, a StringSlice doesn't own the string data, but it knows where to find it and how long it is.
      # It's designed for efficient zero-copy string operations without memory allocation,
      # while maintaining memory safety and UTF-8 awareness.
      var bin0a = StringSpan(bin0)  # 2026-12-19
      # print(bin0a)  # for testing

      var bin0_0 = "0b" + bin0a[byte = 0:8]   # 2026-12-19
      var bin0_1 = "0b" + bin0a[byte = 8:16]  # 2026-12-19
      # print(bin0_0)  # for testing
      # print(bin0_1)  # for testing

      # atol (--> C/C++): Parses and returns the given string as an integer in the given base:
      var int0_0 = atol(bin0_0, 0)  # 2026-12-19
      var int0_1 = atol(bin0_1, 0)  # 2026-12-19
      # print(int0_0)  # for testing
      # print(int0_1)  # for testing

      var char0: String = chr(int0_0)
      var char1: String = chr(int0_1)
      # print(char0)  # for testing
      # print(char1)  # for testing

      if char0 in char_set:  # 2026-12-19
          pw_chars += char0
          i += 1

      # 2026-12-19:
      if char1 in char_set and i < N_CHAR:  # 2026-05-28: take away the break command at prior if-then-else
          pw_chars += char1
          i += 1

      j += 1

    print("\nYour password of", N_CHAR, "characters is:", pw_chars)

# end of random_bitstring_and_flexible_password_generator.mojo
