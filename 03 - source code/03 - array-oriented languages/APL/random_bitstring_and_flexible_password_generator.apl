⍝ random_bitstring_and_flexible_password_generator.apl
⍝
⍝ GNU APL transpilation of random_bitstring_and_flexible_password_generator.ijs mostly done
⍝ by OpenCode (v2.6.7), local Strata inference engine (v0.2.46, build 0.1.98; python 3.12.15) and
⍝ LLM Meta Muse-Glimmer 1.5 30B ("glimmer-gsq-rco-iq3_s") with a 64K context, and
⍝ with a reference to a working version of random_streams_for_perf_stats.apl
⍝ One idea taken from a transpilation of random_bitstring_and_flexible_password_generator.ijs
⍝ with Muse Ember 1.1 (when free) and OpenCode v2.7.0, and manually stitched into this program.
⍝
⍝
⍝ 2026-12-30/31
⍝ 2027-01-02: safe exe speed optimization with vectorization by Google AI
⍝
⍝
⍝ run in Ubuntu 24 LTS:  $ apl -s --noSV -f ./random_bitstring_and_flexible_password_generator.apl
⍝                        $ --noSV: very important setting here to not start the APserver (usually at /usr/local/bin/APserver),
⍝                                  that's the Shared Variable Processor daemon, which may easily take 500 milliseconds to start,
⍝                                  if not already running!
⍝                                  APL Shared Variables: ⎕SVO, ⎕SVC, ⎕SVQ
⍝                          -s/--script is for scripting, which suppresses all non-application output on the console, but also stdin to stdout!
⍝                          -f to be followed by an APL script file
⍝
⍝
⍝ $ apl --version
⍝ BUILDTAG:
⍝ ---------
⍝     Project:        GNU APL
⍝     Version / SVN:  2.0 / SVN: no-svnversion  ⍝ this APL version hasn't been done with GNU Savannah using Subversion
⍝     Build Date:     2026-12-25 13:16:55 CET
⍝     Build OS:       Linux 7.0.0-48-generic x86_64
⍝     config.status:  default ./configure options
⍝     Archive SVN:   no-svn
⍝ $
⍝
⍝
⍝ me: 5 times newline cosmetics


⍝ -----------------------------------------------------------------------------
⍝
⍝ user defined functions

⍝ ∇ is a function definition delimiter to mark the start and end of a traditional named function:
∇ r ← x write_to_file y
  ⍝ x = content, y = filename
  h ← 'w' ⎕FIO[3] y
  →(h < 0)/Fail
  n ← x ⎕FIO[23] h
  ⊣⎕FIO[4] h
  r ← n ≥ 0
  →Done
Fail: r ← 0  ⍝ this is a non-indented jump target in APL! Though, uniform block indentation is possible in GNU APL
Done:        ⍝ this too
∇


⍝ 2027-01-02: old, scalar solution:
⍝ ⍝ helper function step (Google AI):
⍝ ∇ r ← step x
⍝   r ← m | c + a × x
⍝ ∇


⍝ dltb = delete leading and trailing blanks (analogue of J's standard library verb)
∇ r ← dltb x
  r ← x
  →(0 = ⍴r)/Done
 Lead: →(' ' ≠ r[1])/Trail
        r ← 1↓r
        →(0 = ⍴r)/Done
        →Lead
 Trail: →(' ' ≠ r[⍴r])/Done
        r ← ⌽1↓⌽r
        →(0 = ⍴r)/Done
        →Trail
 Done:
∇


⍝ read_line: read stdin one byte at a time with ⎕FIO[9] (fgetc).
⍝ stdout is flushed first with ⎕FIO[16] (fflush), so that a prompt written
⍝ without a trailing newline is visible before blocking on input.
⍝ GNU APL puts the terminal in raw mode at startup (LineInput clears ECHO),
⍝ so the kernel does not echo typed characters; printable characters are
⍝ echoed manually with ⎕FIO[23] (fwrite_UNI) + ⎕FIO[16] (fflush) so the
⍝ user sees what they type, on the same line as the prompt.
⍝ read_line_eof is set to 1 when EOF is reached before a newline.
∇ r ← read_line dummy
  ⊣⎕FIO[16] 1
  read_line_eof ← 0
  r ← ''
 Loop: code ← ⎕FIO[9] 0
        →(code < 0)/Eof
        →(code = 10)/Done
        →((32 ≤ code) ∧ (code ≤ 126))/Echo
        r ← r, ⎕UCS code
        →Loop
 Echo: ⊣(⎕UCS code) ⎕FIO[23] 1
        ⊣⎕FIO[16] 1
        r ← r, ⎕UCS code
        →Loop
 Eof: read_line_eof ← 1
 Done:
∇

⍝ end user defined functions
⍝
⍝ -----------------------------------------------------------------------------


∇ r ← main dummy
  END ← 62500  ⍝ 62500 for exactly 1M binary digits
  ⍝ END ← 10  ⍝ for testing

  m ← 65521  ⍝ = 2^16 - 15
  a ← 17364
  c ← 0

  fileBitsX   ← 'random_bitstring.bin'
  fileBitsHex ← 'random_bitstring.byte'

  ⍝ seed: 6 random bytes from /dev/urandom, as a single integer
  seed ← ⎕FIO[60] 6
  ⍝ ⍞←'seed = ', ⎕SNUM seed  ⍝ for testing

  ⎕RL ← seed  ⍝ set random seed (analogue of J's 9!:1 seed)

  ⍝ x0 = random integer in [1, m - 1]
  ⍝ x0 ← 1 + ? m - 1
  ⍝ 2027-01-02: Google AI thinks that this is safer for 1 ≤ x0 ≤ m - 1:
  x0 ← 1 + ? m - ⎕IO  ⍝ now, ⎕IO can be 0 or 1

  ⍞←⎕UCS 10
  ⍞←'generating a random bit stream...', ⎕UCS 10


  ⍝ 2027-01-02: old, scalar solution:
  ⍝    ⍝ Linear Congruential Generator (LCG): x[i] = (a * x[i-1] + c) mod m
  ⍝    ⍝ Collect END values: x0 plus END-1 applications of step
  ⍝    x ← END ⍴ 0
  ⍝    x[1] ← x0
  ⍝    i ← 2
  ⍝  Loop: x[i] ← step x[i-1] ◊ i ← i + 1 ◊ →(i ≤ END)/Loop
  ⍝
  ⍝ 2027-01-02, Google AI:
  ⍝ 100% vectorized, zero-overflow LCG (works in both GNU APL & Dyalog APL) with my Google AI based explanations:
  v ← , 1  ⍝ v is a one-dimensional vector of integer numbers, which starts as one-element vector [a^0 mod m] = [1]
  step_pow ← a
  Loop:
    v ← v , m | v × step_pow
    ⍝ the vector concatenation with the , operator doubles the number of computed powers on every iteration: 1, 2, 4, 8, ...
    ⍝ this operation represents a binary splitting, or exponentiation by squaring, pattern
    ⍝ generating 62,500 pseudo-random numbers only takes 16 loop iterations: 2^16 = 65,536 elements
    ⍝ almost all the work inside this loop happens at the vectorized v × step_pow operation on contiguous memory,
    ⍝ something APL's C++ runtime can process very efficiently
    step_pow ← m | step_pow × step_pow
    →((⍴v) < END)/Loop  ⍝ operator ⍴ returns the shape of vector v, so here it returns a one-element vector containing the number of elements in v
  x ← m | x0 × END ↑ v
  ⍝ term END ↑ v trims the over-generated power vector v, with lengths of 1, 2, 4, 8, ... elements,
  ⍝ to resulting vector x with an exact target length of END elements
  ⍝ term x0 × is doing the final scaling of vector [a^0, a^1, a^2, ..., a^(END - 1)] to vector [x0*a^0, x0*a^1, x0*a^2, ..., x0*a^(END - 1)]
  ⍝ since this multiplication by x0 can generate values above constant m, another modulo operation m | ... is needed
  ⍝
  ⍝ Google AI (my shortening):
  ⍝   Since the LCG has c = 0, every step is simply multiplying by a modulo m: xi = (x0 * a^i) modulo m
  ⍝   In GNU APL, you can generate the entire 62,500-element vector of random integer numbers in one expression
  ⍝   using a modulo-power scan or a single power vector.


  ⍝ Convert each integer to a 16-bit binary string ('0'/'1' ASCII characters)
  bitsXStrTotal ← , '01'[1 + 2 ⊤[16] x]

  ⍝ Convert each integer to a 4-character lowercase hex string ('0'-'9', 'a'-'f')
  bitsHexStrTotal ← , '0123456789abcdef'[1 + 16 ⊤[4] x]

  ⍝ write bit stream to disk
  ok ← bitsXStrTotal write_to_file fileBitsX
  ok →→ ⍞←'Bit stream has been written to disk under name:  ', fileBitsX, ⎕UCS 10 ←→ ⍞←'could not write to file: ', fileBitsX, ' ! -- ', (⎕FIO[2] ⎕FIO[1] ''), ⎕UCS 10 ←←
  ⍝ structured control arrows →→ ... ←→ ... ←← are a GNU APL-specific extension, unlike →(cond)/Label, which is standard ISO/APL2

  ⍝ write byte stream to disk
  ok ← bitsHexStrTotal write_to_file fileBitsHex
  ⍝ no trailing ⎕UCS 10 here: ⍞ flushes a final newline at )OFF
  ok →→ ⍞←'Byte stream has been written to disk under name: ', fileBitsHex ←→ ⍞←'could not write to file: ', fileBitsHex, ' ! -- ', (⎕FIO[2] ⎕FIO[1] '') ←←


  ⍝ make a password of N_CHAR printable chars: user input requested here
  answer ← 0
 PwPromptLoop: →(answer ≠ 0)/SpecialPrompt
    N_CHAR ← 12  ⍝ always start with this default number
    ns ← ⍕N_CHAR
    ⍞←⎕UCS 10  ⍝ me: extra newline needed here
    p ← (⎕UCS 10), 'Password of ', ns, ' printable chars OK? ''y'' or another integer number >= 8: '
    ⊣p ⎕FIO[23] 1
    answer_str ← dltb read_line ''
    →(read_line_eof ∧ 0 = ⍴answer_str)/EofExit
    ⍝ is_y ← (1 = ⍴answer_str) ∧ ('y' = answer_str[1])  ⍝ inferior, original solution
    is_y ← (1 = ⍴answer_str) ∧ ∧/ 'y' = answer_str  ⍝ better solution to catch only [ENTER] from Muse Ember 1.1 solution
    →(is_y)/PwIsY
    codes ← ⎕UCS answer_str
    is_digits ← (0 < ⍴answer_str) ∧ ∧/(48 ≤ codes) ∧ (codes ≤ 57)
    →(is_digits)/PwDigits
    ⍞←⎕UCS 10  ⍝ me: extra newline needed here
    ⍞←'enter an integer number >= 8 or ''y'''
    →PwPromptLoop
 PwIsY: answer ← 1
    →SpecialPrompt
 PwDigits: N_CHAR ← ⍎answer_str
    →(N_CHAR < 8)/PwTooSmall
    answer ← 1
    →SpecialPrompt
 PwTooSmall: ⍞←⎕UCS 10  ⍝ me: extra newline needed here
    ⍞←'enter an integer number >= 8 or ''y'''
    →PwPromptLoop

 SpecialPrompt:
  WITH_SPECIAL_CHARS ← 1
  answer ← 0
 SpecialPromptLoop: →(answer ≠ 0)/SelectPattern
    ⍞←⎕UCS 10  ⍝ me: extra newline needed here
    p ← (⎕UCS 10), 'Do you want me to use special characters like .;,+*... ? ''y'' or ''n'': '
    ⊣p ⎕FIO[23] 1
    answer_str ← dltb read_line ''
    →(read_line_eof ∧ 0 = ⍴answer_str)/EofExit
    ⍝ is_y ← (1 = ⍴answer_str) ∧ ('y' = answer_str[1])  ⍝ inferior, original solution
    is_y ← (1 = ⍴answer_str) ∧ ∧/ 'y' = answer_str  ⍝ better solution to catch only [ENTER] from Muse Ember 1.1 solution
    →(is_y)/SpecialIsY
    WITH_SPECIAL_CHARS ← 0
    answer ← 1
    →SelectPattern
 SpecialIsY: answer ← 1
    →SelectPattern

 SelectPattern:
  alnum_re ← '[A-Za-z0-9]'
  print_re ← '[!-~]'
  pattern ← alnum_re
  →(WITH_SPECIAL_CHARS = 0)/PasswordLoop
  pattern ← print_re

 PasswordLoop:
  alph ← ⎕UCS ⍳256
  i ← 0
  j ← 1
  pw_chars ← ''
 PwLoop: →(i ≥ N_CHAR)/DonePw
    bin0 ← '01'[1 + 2 ⊤[16] x[j]]
    bin0_0 ← 8↑bin0
    bin0_1 ← 8↓bin0
    char0 ← alph[1 + 2⊥(('01' ⍳ bin0_0) - 1)]
    char1 ← alph[1 + 2⊥(('01' ⍳ bin0_1) - 1)]
    m ← pattern ⎕RE['g/'] , char0
    →(0 = m[1])/CheckChar1
    pw_chars ← pw_chars, char0
    i ← i + 1
 CheckChar1: →(i ≥ N_CHAR)/NextJ
    m ← pattern ⎕RE['g/'] , char1
    →(0 = m[1])/NextJ
    pw_chars ← pw_chars, char1
    i ← i + 1
 NextJ: j ← j + 1
    →PwLoop
 DonePw:
  ns ← ⍕N_CHAR
  ⍞←⎕UCS 10  ⍝ me: extra newline needed here
  p ← (⎕UCS 10), 'Your password of ', ns, ' characters is: ', pw_chars  ⍝ no trailing ⎕UCS 10: )OFF flushes the final newline
  ⊣p ⎕FIO[23] 1
  r ← 1
 EofExit: r ← 1
∇

⊣main ''
)OFF

⍝ end of random_bitstring_and_flexible_password_generator.apl
