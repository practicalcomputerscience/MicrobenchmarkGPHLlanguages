⍝ random_streams_for_perf_stats.apl
⍝
⍝ GNU APL transpilation of random_streams_for_perf_stats.ijs
⍝ https://www.aplwiki.com/wiki/GNU_APL
⍝ by OpenCode (v2.6.7), local Strata inference engine (v0.2.42, build 0.1.94; python 3.12.15) and
⍝ LLM Meta Muse-Glimmer 1.5 30B ("glimmer-gsq-rco-iq3_s") with a 64K context
⍝
⍝ 2026-12-25
⍝ 2026-12-29: only show the better run commands in this top comment block
⍝ 2027-01-02: safe exe speed optimization with vectorization by Google AI
⍝
⍝
⍝ run in Ubuntu 24 LTS:  $ apl -s --noSV -f ./random_streams_for_perf_stats.apl
⍝                        $ time apl -s --noSV -f ./random_streams_for_perf_stats.apl => real	0m0.090s <<<<<< with no compiler optimization flags on
⍝                        $ time apl -s --noSV -f ./random_streams_for_perf_stats.apl => real	0m0.093s <<<<<< with compiler optimization flags on
⍝                        $ --noSV: very important setting here to not start the APserver (usually at /usr/local/bin/APserver),
⍝                                  that's the Shared Variable Processor daemon, which may easily take 500 milliseconds to start,
⍝                                  if not already running! (Google AI idea)
⍝                                  APL Shared Variables: ⎕SVO, ⎕SVC, ⎕SVQ
⍝                          -s/--script is for scripting, which suppresses all non-application output on the console, but also stdin to stdout!
⍝                          -f to be followed by an APL script file name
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
⍝ me + Google AI: newline cosmetics two times at 'could not write to file: '


⍝ -----------------------------------------------------------------------------
⍝
⍝ user defined functions

⍝ ∇ is a function definition delimiter to mark the start and end of a traditional named function (Google AI):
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
  ⍝ structured control arrows →→ ... ←→ ... ←← are a GNU APL-specific extension, unlike →(cond)/Label, which is standard ISO/APL2 (Google AI)

  ⍝ write byte stream to disk
  ok ← bitsHexStrTotal write_to_file fileBitsHex
  ⍝ no trailing ⎕UCS 10 here: ⍞ flushes a final newline at )OFF
  ok →→ ⍞←'Byte stream has been written to disk under name: ', fileBitsHex ←→ ⍞←'could not write to file: ', fileBitsHex, ' ! -- ', (⎕FIO[2] ⎕FIO[1] '') ←←

  r ← 1
∇

⊣main ''
)OFF

⍝ end of random_streams_for_perf_stats.apl
