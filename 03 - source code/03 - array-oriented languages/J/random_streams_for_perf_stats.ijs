NB. random_streams_for_perf_stats.ijs
NB.
NB. This program is for the J programming language: https://www.jsoftware.com
NB.
NB. 2026-12-23
NB. 2026-12-25: fixing the random seeding; the AI solution was only working accidentally in Linux too!!
NB.
NB.
NB. run in Ubuntu 24 LTS: $ jconsole ./random_streams_for_perf_stats.ijs
NB.                       $ time jconsole ./random_streams_for_perf_stats.ijs => real	0m0.038s <<<<<<
NB.
NB.
NB. $ jconsole -version
NB. j9.7.1/j64avx2/linux/commercial/www.jsoftware.com/2026-04-06T04:03:13/clang-14-0-0/SLEEF=1
NB. $
NB.
NB.
NB. Almost completely transpiled from RandomStreamsForPerfStats.java by Google AI,
NB. only changing cosmetics and adding more comments, with one major aberration
NB. from all the other implementations of the microbenchmark program (already done by Google AI):
NB.   - here are no definitions of strings bitsXStr and bitsHexStr inside
NB.     a "masterloop", which just doesn't exist here!!
NB.   - I think that this a very idiomatic thing to do in J.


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

NB. end of user defined functions
NB.
NB. -----------------------------------------------------------------------------


main =: 3 : 0   NB. <-- Starts reading the multi-line body of 'main'
  END =. 62500  NB. 62500 for exactly 1M binary digits
  NB. END =. 10  NB. for testing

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

  exit 0
  NB. exit 0 closes jconsole cleanly instead of dropping into an interactive REPL prompt
)
NB. ) closes the '3 : 0' definition block

main ''

NB. end of random_streams_for_perf_stats.ijs
