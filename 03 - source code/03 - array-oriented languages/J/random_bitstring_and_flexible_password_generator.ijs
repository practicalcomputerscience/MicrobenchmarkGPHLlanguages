NB. random_bitstring_and_flexible_password_generator.ijs
NB.
NB. This program is for the J programming language: https://www.jsoftware.com
NB.
NB. 2026-12-23
NB. 2026-12-25: fixing the random seeding; the AI solution was only working accidentally in Linux too!!
NB. 2026-12-30: fixing wrong password lengths < 8 characters to be accepted as valid user input at a following 'y'!!
NB.
NB.
NB. run in Ubuntu 24 LTS: $ jconsole ./random_bitstring_and_flexible_password_generator.ijs
NB.
NB.
NB. $ jconsole -version
NB. j9.7.1/j64avx2/linux/commercial/www.jsoftware.com/2026-04-06T04:03:13/clang-14-0-0/SLEEF=1
NB. $
NB.
NB.
NB. Transpiled from RandomBitstringAndFlexiblePasswordGenerator.java by
NB. OpenCode, OpenRouter and Meta's Muse Ember's 1.1 (when Free).
NB. The first part (generating and writing the random bit/byte streams) is
NB. taken from random_streams_for_perf_stats.ijs, the rest (the prompts and
NB. the password generation) is the transpiled remainder of the Java program.
NB. Terminal output, architecture and names follow the Java original.


NB. -----------------------------------------------------------------------------
NB.
NB. user defined functions

write_to_file =: 4 : 0
  NB. x = content, y = filename
  NB. x and y are mandatory reserved parameter names in J's explicit function definitions!
  try.
    x 1!:2 < y
    1
  catch.
    0
  end.
)

NB. read_line: the equivalent of Java's Scanner.nextLine() in this script.
NB. J's built-in stdin read (1!:1 3, i.e. stdin '') slurps everything up to EOF
NB. and the keyboard read (1!:1 1) does not work within a script, so stdin
NB. (file descriptor 0) is read one byte at a time through libc read(2).
NB. stdout is flushed with libc fflush(NULL) first, so that a prompt written
NB. without a trailing newline is visible before blocking on input.
NB. read_line_eof is set to 1 when EOF is reached before a newline.

NB. Google AI for a Linux and Windows solution:
read_line_eof =: 0

3 : 0 ''
if. IFWIN do.
  get_std_handle  =: 'kernel32 GetStdHandle > x i'
  flush_buf_spec  =: 'kernel32 FlushFileBuffers > i x'
  read_file_spec  =: 'kernel32 ReadFile i x *c i *i x'
  stdin_handle    =: get_std_handle cd _10  NB. STD_INPUT_HANDLE  = (DWORD)-10
  stdout_handle   =: get_std_handle cd _11  NB. STD_OUTPUT_HANDLE = (DWORD)-11
else.
  flush_stdout_spec =: (unxlib 'c') , ' fflush > i x'
  read_stdin_spec   =: (unxlib 'c') , ' read x i *c i'
end.
''
)

read_line =: 3 : 0
  read_line_eof =: 0
  line =. ''
  if. IFWIN do.
    flush_buf_spec cd stdout_handle
    while. 1 do.
      r =. read_file_spec cd stdin_handle ; (1$' ') ; 1 ; (,0) ; 0
      ok =. > 0 { r
      n  =. > 4 { r
      if. (ok = 0) +. (n <: 0) do.
        read_line_eof =: 1
        break.
      end.
      ch =. > 2 {:: r
      if. ch = CR do. continue. end.
      if. ch = LF do. break. end.
      line =. line , ch
    end.
  else.
    flush_stdout_spec cd 0
    while. 1 do.
      r =. read_stdin_spec cd 0 ; (1$' ') ; 1
      if. (>{. r) <: 0 do.
        read_line_eof =: 1
        break.
      end.
      ch =. > 2 {:: r
      if. ch = LF do. break. end.
      line =. line , ch
    end.
  end.
  line
)

NB. end of user defined functions
NB.
NB. -----------------------------------------------------------------------------


main =: 3 : 0   NB. <-- Starts reading the multi-line body of 'main'
  END =. 62500  NB. 62500 for exactly 1M binary digits

  m   =. 65521  NB. = 2^16 - 15
  a   =. 17364
  c   =. 0

  fileBitsX   =. 'random_bitstring.bin'
  fileBitsHex =. 'random_bitstring.byte'

  NB. Seed RNG from /dev/urandom (8 bytes), falling back to session timer with 6!:1 on non-Unix systems:
  NB. seed =. ([: 256&#. a. i. [: 1!:11 '/dev/urandom' ; 0 8"_ ) :: ([: <. 1000 * 6!:1) ''  NB. original and faulty AI solution
  NB. 2026-12-25: seed only got accidentally a working value from the second part (in sec resolution only): ([: <. 1000 * 6!:1)
  NB. here, a manually tested solution for Linux (very high quality seed) and Windows 11 (high quality seed) by me and Google AI:
  seed =. ([: 256&#. a. i. [: 2!:0 'head -c 6 /dev/urandom'"_) :: ([: <. 6!:9) ''
  NB. echo 'seed = ', ": seed  NB. for testing

  9!:1 seed
  NB. 9!: accesses the Global Parameters family of system functions.
  NB. 1 specifies the "Set Random Seed" operation within that family (whereas 9!:0 queries the current seed).

  NB. x[0] = random integer in [1, m - 1]
  x0 =. 1 + ? m - 1

  echo LF , 'generating a random bit stream...'

  NB. Linear Congruential Generator (LCG): x[i] = (a * x[i-1] + c) mod m
  NB. Note: J uses exact/64-bit arithmetic automatically here, avoiding 32-bit overflow.
  NB. ^:(i. END - 1) applies the step 0..END-2 times and collects all results.
  NB. ^: is the power conjunction

  NB. Defining no extra strings bitsXStr and bitsHexStr in this program for each member of x is a
  NB. substantial aberration from all the other implementations of the microbenchmark program.
  NB. However, I think that doing so is a very idiomatic thing in J:
  step =. m | c + a * ]
  x    =. step ^: (i. END) x0

  NB. Convert each integer to a 16-bit binary string ('0'/'1' ASCII characters):
  bitsXStrTotal   =. , '01' {~ (16 # 2) #: x
  NB. Antibase (16 # 2) #: x converts all 62,500 integers ***at once***
  NB. into a 62500 × 16 matrix of bits, automatically padded with leading zeros.
  NB. Indexing {~ into '01' and raveling with , flattens it into a single 1,000,000-character string.

  NB. Convert each integer to a 4-character lowercase hex string ('0'-'9', 'a'-'f'):
  bitsHexStrTotal =. , '0123456789abcdef' {~ (4 # 16) #: x


  NB. write bit stream to disk:
  if. bitsXStrTotal write_to_file fileBitsX do.
    echo 'Bit stream has been written to disk under name:  ' , fileBitsX
  else.
    echo 'could not write to file: ' , fileBitsX , ' ! -- ' , 13!:12 ''
    NB. 13!:12 '' retrieves the last error message inside catch.
  end.

  NB. write byte stream to disk:
  if. bitsHexStrTotal write_to_file fileBitsHex do.
    echo 'Byte stream has been written to disk under name: ' , fileBitsHex
  else.
    echo 'could not write to file: ' , fileBitsHex , ' ! -- ' , 13!:12 ''
  end.


  NB. make a password of N_CHAR printable chars: user input requested here
  NB. Java: int N_CHAR = 12; while (!answer) { ... }
  NB. N_CHAR =. 12  NB. 2026-12-30: redundant now
  answer =. 0
  while. -. answer do.
    N_CHAR =. 12  NB. 2026-12-30: always start with this default number
    stdout LF , 'Password of ' , (": N_CHAR) , ' printable chars OK? ''y'' or another integer number >= 8: '
    answer_str =. dltb (read_line '')  NB. Google AI: dltb = delete leading and trailing blanks, a standard lib verb
    if. read_line_eof *. 0 = #answer_str do. exit 1 end.
    NB. Java: answer_str.equals("y") -- by value (=), as read_line may return
    NB. a literal2 string, for which Match (-:) against a literal1 'y' fails:
    is_y =. (1 = #answer_str) *. */ 'y' = answer_str
    if. is_y do.
      answer =. 1
    else.
      NB. Java: answer_str.matches("\\d+")
      is_digits =. (0 < #answer_str) *. */ ((48 <: a.i. answer_str) *. (57 >: a.i. answer_str))
      if. is_digits do.
        N_CHAR =. <. ". answer_str
        if. N_CHAR < 8 do.
          echo 'enter an integer number >= 8 or ''y'''
        else.
          answer =. 1
        end.
      else.
        echo 'enter an integer number >= 8 or ''y'''
      end.
    end.
  end.

  NB. Java: boolean WITH_SPECIAL_CHARS = true; while (!answer) { ... }
  WITH_SPECIAL_CHARS =. 1
  answer =. 0
  while. -. answer do.
    stdout LF , 'Do you want me to use special characters like .;,+*... ? ''y'' or ''n'': '
    answer_str =. dltb (read_line '')  NB. Google AI: dltb = delete leading and trailing blanks, a standard lib verb
    if. read_line_eof *. 0 = #answer_str do. exit 1 end.
    is_y =. (1 = #answer_str) *. */ 'y' = answer_str
    if. is_y do.
      answer =. 1
    else.
      WITH_SPECIAL_CHARS =. 0
      answer =. 1
    end.
  end.

  NB. 2026-05-26: new solution with regular expressions (in the Java original):
  NB.   POSIX patterns like [[:alnum:]] etc are not working there,
  NB.   because they are Unicode based by default!!
  NB.   See Java flag UNICODE_CHARACTER_CLASS, which is usually set to true.
  NB.   So, only use ranges of ASCII characters, and without the space character:
  NB.   Pattern alnum_re = Pattern.compile("[A-Za-z0-9]");
  NB.   Pattern print_re = Pattern.compile("[!-~]");
  NB.   Pattern pattern  = WITH_SPECIAL_CHARS ? print_re : alnum_re;
  NB. Here the regex.ijs utilities (PCRE2, loaded by the jconsole profile) are
  NB. used correspondingly: rxcomp compiles a pattern and returns a handle,
  NB. and pattern rxeq char is Java's pattern.matcher(char).matches(),
  NB. i.e. the pattern must match the whole (here single-character) subject:
  NB. rxutf8 0 first, as the patterns and the (char) values 0..255 taken from
  NB. x are plain ASCII bytes, and PCRE2 UTF-8 mode would error out on the
  NB. literal2 form of characters above 127 taken from a.:
  rxutf8 0
  alnum_re =. rxcomp '[A-Za-z0-9]'
  print_re =. rxcomp '[!-~]'
  pattern  =. alnum_re
  if. WITH_SPECIAL_CHARS do. pattern =. print_re end.


  i =. 0   NB. char counter for the password
  j =. 0   NB. counter for x
  pw_chars =. ''

  while. i < N_CHAR do.
    bin0 =. , '01' {~ (16 # 2) #: j { x

    bin0_0 =. 8 {. bin0
    bin0_1 =. 8 }. bin0

    char0 =. (2 #. '01' i. bin0_0) { a.
    char1 =. (2 #. '01' i. bin0_1) { a.

    if. pattern rxeq char0 do.
      pw_chars =. pw_chars , char0
      i =. i + 1
    end.

    if. (pattern rxeq char1) *. i < N_CHAR do.
      pw_chars =. pw_chars , char1
      i =. i + 1
    end.

    j =. j + 1
  end.

  NB. via stdout (not echo), as echo would truncate a long password with '...':
  stdout LF , 'Your password of ' , (": N_CHAR) , ' characters is: ' , pw_chars , LF

  exit 0
  NB. exit 0 closes jconsole cleanly instead of dropping into an interactive REPL prompt
)
NB. ) closes the '3 : 0' definition block

main ''

NB. end of random_bitstring_and_flexible_password_generator.ijs
