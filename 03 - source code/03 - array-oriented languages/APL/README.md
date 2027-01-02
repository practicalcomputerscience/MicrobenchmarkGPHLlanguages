2027-01-02: work in progress

tbd's

# APL - "A Programming Language"

https://aplwiki.com/

https://aplwiki.com/wiki/APL

GNU APL:

- https://aplwiki.com/wiki/GNU_APL
- [GNU APL](https://www.gnu.org/software/apl/)
- [GNU APL Reference Manual](https://www.gnu.org/software/apl/apl.html) (**)
- GNU APL Reference Card, version 1.8 (2020) as a [PDF document](https://raw.githubusercontent.com/jpellegrini/gnu-apl-refcard/master/aplcard.pdf) (+)

Book [A Programming Language](https://aplwiki.com/wiki/A_Programming_Language) by Kenneth E. Iverson, and published in 1962, describes a mathematical notation for manipulating arrays. This notation later became the foundation of a programming language named after this book, and was usuable in 1966: [The first APL terminal session](https://dl.acm.org/doi/10.1145/138094.140933)

[ISO/IEC 13751:2001](https://www.iso.org/standard/22817.html): _...Programming language Extended APL_

LCG = Linear Congruential Generator

---

Table of contents:

- [Transpilations from J](#transpilations-from-j)
- [Installation tips](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/03%20-%20array-oriented%20languages/APL#installation-tips)
- [How to run GNU APL script random_streams_for_perf_stats.apl "properly"](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/03%20-%20array-oriented%20languages/APL#how-to-run-gnu-apl-script-random_streams_for_perf_statsapl-properly)
- [Shared Variables in APL](#shared-variables-in-apl)
- [Another low-level user defined function _read_line_](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/03%20-%20array-oriented%20languages/APL#another-low-level-user-defined-function-read_line)
- [System functions in GNU APL](#system-functions-in-gnu-apl)
- [Experiments with Dyalog APL](#experiments-with-dyalog-apl)

<br/>

---

## Transpilations from J

While I did the transpilation from [Java](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/01%20-%20imperative%20languages/Java/RandomStreamsForPerfStats.java) to [J](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/03%20-%20array-oriented%20languages/J/random_streams_for_perf_stats.ijs) still with conventional prompt coding with the help of "Big AI" ([Supervised transpilations from Java sources with prompt coding and agentic coding](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/03%20-%20array-oriented%20languages/J#supervised-transpilations-from-java-sources-with-prompt-coding-and-agentic-coding)), I gave local AI coding ([A little model benchmarking with the Strata-OpenCode combo](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/01%20-%20imperative%20languages/Tcl#a-little-model-benchmarking-with-the-strata-opencode-combo) (*)) another chance with a hot new model (as of December 2026), that is [Muse Glimmer 1.5](https://dev.meta.ai/models/muse-glimmer), and again local inference engine Strata together with the OpenCode agent: 

- this worked surprisingly well! (on the same desktop machine (*) with Ubuntu 26 LTS, a NVIDIA RTX 5060 Ti gpu with 16 GB of VRAM (DDR7), 32 GB of system RAM (DDR5), and an Intel Core Ultra 7 270K PLUS cpu)
- the "speed part" of the microbenchmark program, [random_streams_for_perf_stats.apl](./random_streams_for_perf_stats.apl), has been almost completely transpiled locally from the J version [random_streams_for_perf_stats.ijs](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/03%20-%20array-oriented%20languages/J/random_streams_for_perf_stats.ijs) within 30 minutes and with 27.6 tok/s
- the complete microbenchmark program, [random_bitstring_and_flexible_password_generator.apl](./random_bitstring_and_flexible_password_generator.apl), has also been almost completely transpiled locally from the J version [random_bitstring_and_flexible_password_generator_linux.ijs](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/03%20-%20array-oriented%20languages/J/random_bitstring_and_flexible_password_generator_linux.ijs) within another 9 minutes and with 32.5 tok/s, on the basis of an already working program _./random_streams_for_perf_stats.apl_, but I considered one corrective idea from an additional "Big AI" transpilation (again with Muse Ember 1.1 (when free) and OpenCode v2.7.0), and that was an "edge case" at the user dialogs when the user just pressed the [ENTER] key: _is_y ← (1 = ⍴answer_str) ∧ ∧/ 'y' = answer_str_

<br/>

## Installation tips

I built the GNU APL interpreter from sources, but first installed some potentially missing prerequisites:

```
$ sudo apt install build-essential wget \
libpcre2-dev libsqlite3-dev \
libgtk-3-dev libcairo2-dev libpng-dev \
libx11-dev libxcb1-dev libx11-xcb-dev
$ mkdir ~/scripts/APL  # make a language directory
$ cd ~/scripts/APL
$ wget https://ftp.gnu.org/gnu/apl/apl-2.0.tar.gz  # download latest GNU APL sources as of December 2026
$ tar -xzf apl-2.0.tar.gz  # unzip them
$ cd apl-2.0
```

Then, I configured the language building with some activated configuration flags, following Google AI suggestions, though this is not the real kicker, see below at [Shared Variables in APL](#shared-variables-in-apl) for that. Compiling with "optimization flags" was only shedding off about 12 milliseconds of execution time with a scalar LCG, and nothing(!) with a vectorized LCG on my testing system according to my tests:

```
$ ./configure \
CXXFLAGS="-O3 -march=native" \
CORE_COUNT_WANTED=0 \
ASSERT_LEVEL_WANTED=0 \
VALUE_CHECK_WANTED=no \
VALUE_HISTORY_WANTED=no
$ make
$ sudo make install
$
```

<br/>

Run _$ make distclean_ to clean an old build to then start all over again with another _$ ./configure ..._ command.

<br/>

You may check your complete configuration with this command:

```
$ apl --cfg

configurable options:
---------------------
    ASSERT_LEVEL_WANTED=0
    SECURITY_LEVEL_WANTED=0 (default)
    APSERVER_PATH=/tmp/GNU-APL/APserver (default)
    APSERVER_PORT=16366 (default)
    APSERVER_TRANSPORT=0 (default)
    CORE_COUNT_WANTED=0  (= sequential) (default)
    DYNAMIC_LOG_WANTED=no (default)
    MAX_RANK_WANTED=8 (default)
    RATIONAL_NUMBERS_WANTED=no (default)
    SHORT_VALUE_LENGTH_WANTED=12, therefore:
        sizeof(Value)       : 464 bytes
        sizeof(Cell)        :  24 bytes
        sizeof(Value header): 176 bytes

    VALUE_CHECK_WANTED=no (default)
    VALUE_HISTORY_WANTED=no (default)
    VF_TRACING_WANTED=no (default)
    VISIBLE_MARKERS_WANTED=no (default)

how ./configure was (probably) called:
--------------------------------------
    ./configure  'CXXFLAGS=-O3 -march=native' 'CORE_COUNT_WANTED=0' 'ASSERT_LEVEL_WANTED=0' 'VALUE_CHECK_WANTED=no' 'VALUE_HISTORY_WANTED=no'

BUILDTAG:
---------
    Project:        GNU APL
    Version / SVN:  2.0 / SVN: no-svnversion
    Build Date:     2026-12-26 01:10:38 CET
    Build OS:       Linux 7.0.0-56-generic x86_64
    config.status:  default ./configure options
    Archive SVN:   no-svn
$
```

<br/>

## How to run GNU APL script random_streams_for_perf_stats.apl "properly"

First, I think it's fair to demand to run the microbenchmark programs in their GNU APL implementation, that is the "speed part" and the complete microbenchmark program, in "script mode", and not like this in "non-script mode":

```
$ apl -f ./random_streams_for_perf_stats.apl

                    ______ _   __ __  __    ___     ____   __ 
                   / ____// | / // / / /   /   |   / __ \ / / 
                  / / __ /  |/ // / / /   / /| |  / /_/ // /  
                 / /_/ // /|  // /_/ /   / ___ | / ____// /___
                 \____//_/ |_/ \____/   /_/  |_|/_/    /_____/

              Welcome to GNU APL version 2.0 / SVN: no-svnversion

                 Copyright © 2008-2026  Dr. Jürgen Sauermann
                       Banner by FIGlet: www.figlet.org

                This program comes with ABSOLUTELY NO WARRANTY;
                          for details run: apl --gpl.

     This program is free software, and you are welcome to redistribute it
         according to the GNU Public License (GPL) version 3 or later.

      ⍝ random_streams_for_perf_stats.apl
      ⍝
      ⍝ I shortened here a lot!
      
      ∇ r ← main dummy
      
      ⊣main ''

generating a random bit stream...
Bit stream has been written to disk under name:  random_bitstring.bin
Byte stream has been written to disk under name: random_bitstring.byte      )OFF

Goodbye.
Session duration: 0.615861 seconds 
$
```

### Shared Variables in APL

But the real kicker for execution speed, and as suggested by Google AI, was to use the _--noSV_ switch. This alone brought down execution time by at least 500 milliseconds on my testing system! (with a scalar and also vectorized LCG)

This switch prevents the automatic start of the Shared Variable ("SV") Processor daemon (which I don't need in my programs), that is the _APserver_ which is usually located in directory _/usr/local/bin_:

> Shared Variables are a feature of the programming language APL which allows APL programs running on one processor to share information with another processor.[1]

from [Shared Variables](https://en.wikipedia.org/wiki/Shared_Variables).

For GNU APL Shared Variables you may also have a look into [The GNU APL Communication Cookbook](https://github.com/barak/gnu-apl/blob/debian/HOWTOs/APL-Communication-Cookbook.asciidoc#the-gnu-apl-communication-cookbook):

> GNU APL provides a number of communication mechanisms that allow it to control other programs or to be controlled by other programs. With these communication mechanisms one can construct larger systems in which GNU APL is only one component.

<br/>

Both GNU APL interpreter switches taken together, that is _-s_ and _--noSV_, makes a time measured program run to look like this in the terminal:

```
$ time apl -s --noSV -f ./random_streams_for_perf_stats.apl

generating a random bit stream...
Bit stream has been written to disk under name:  random_bitstring.bin
Byte stream has been written to disk under name: random_bitstring.byte

real	0m0.069s
...
$
```

<br/>

## Another low-level user defined function _read_line_

Same like in the J implementation ([Low-level user defined function _read_line_](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/03%20-%20array-oriented%20languages/J#low-level-user-defined-function-read_line)), also GNU APL needs a low-level solution for reading user input at the terminal into a string for the microbenchmark program, though for a different reason, and that is because of running a GNU APL script in "script mode" implies an activated _--noCIN_ switch:

> Do not echo stdin to stdout. Almost a must for scripting (unless you intend to troubleshoot a script).

from (**), December 4, 2026

Google AI says also this: _GNU APL's built-in line editor (⍞) clears the current line upon pressing Enter when --noCIN is active._

<br/>

## System functions in GNU APL

The APL implementation of the microbenchmark program uses a couple of GNU APL specific system functions (+), like:

for File Input Output ("FIO"), see at [2.37 ⎕FIO - File I/O Functions](https://www.gnu.org/software/apl/apl.html#g_t_2395FIO-_002d-File-I_002fO-Functions):

- _⎕FIO[1]_ to get the error number of last call (if available)
- _⎕FIO[2]_ to get the string of the last error
- _⎕FIO[3] filename_ to _fopen()_ a file named _filename_
- _⎕FIO[4] filehandle_ to _fclose()_ a file with _filehandle_, which is an integer > 0
- _⎕FIO[9] 0_ to _fgetc() of 1 byte_, that is 1 unsigned character, with filehandle 0, from the standard input stream and to advance the position indicator for that stream
- _⎕FIO[16] 1_ to _fflush()_, that is to clear, the output buffer with filehandle 1 and move the buffered data to the console
- _⎕FIO[23] filehandle_ to _fwrite()_ in utf8 encoding to file with this _filehandle_
- _⎕FIO[60] Bi_ to return a vector of _Bi_ random bytes

Generally, glyph _⎕_ denotes a standard output or evaluated input.

I'm also using:

- _⎕RE[X]_ to denote [regular expressions](https://www.gnu.org/software/apl/apl.html#g_t_2395RE-_002d-Regular-Expressions) in their long form with axis _X_, which is a string here
- _⎕RL_ to denote the (initial) state of the random number generator
- _⎕UCS_ to denote unicode characters, so _⎕UCS 10_ is the linefeed character for example

<br/>

### Experiments with Dyalog APL

For curiosity I also tested [Dyalog APL](https://www.dyalog.com/) (which is free to use for private endeavors), though on a different Linux platform ([Vanilla OS 3](https://vanillaos.org) with an Intel Core Ultra 245K cpu).

TL;DR: execution time results:

language implementation | LCG type | mean real time [milliseconds]  | standard deviation [milliseconds]
--- | --- | --- | ---
Dyalog APL  | scalar	    |  72 |  8
Dyalog APL  | vectorized	|  47 |  1 
GNU APL     | scalar	    | 111 | 13
GNU APL     | vectorized	|  49 |  1
J           | scalar        |  41 |  1

<br/>

Above execution times have been tallied from running these commands:

- _$ multitime -n 10 sh -c 'dyalogscript ./random_streams_for_perf_stats_dyalog.apls >/dev/null 2>&1'_
- _$ multitime -n 10 sh -c 'dyalogscript ./random_streams_for_perf_stats_dyalog_vectorized.apls >/dev/null 2>&1'_
- _$ multitime -n 10 sh -c 'apl -s --noSV -f ./random_streams_for_perf_stats.apl >/dev/null 2>&1'_
- _$ multitime -n 10 sh -c 'apl -s --noSV -f ./random_streams_for_perf_stats_vectorized.apl >/dev/null 2>&1'_
- _$ multitime -n 10 sh -c 'jconsole ./random_streams_for_perf_stats.ijs >/dev/null 2>&1'_

So, vectorization of the LCG (Linear Congruential Generator) reduces the mean execution time by about 35% in Dyalog APL and even 56% in GNU APL!

With vectorization, GNU APL is about as fast as Dyalog APL (in this microbenchmark program!); without it, Dyalog averages about 35% faster.

#### Why no potential vectorization of the J implementation?

I didn't explore possibilities to vectorize also my J implementation. Spinning up the _jconsole_ alone (on the same system as used above) takes about 32 milliseconds each time a J script is being executed. This can be simply tested by just running a sole _exit 0_ command (a Google AI idea):

```
$ multitime -n 20 jconsole -js "exit 0"
===> multitime results
1: jconsole -js "exit 0"
            Mean        Std.Dev.    Min         Median      Max
real        0.032       0.001       0.030       0.032       0.034       
user        0.013       0.005       0.005       0.013       0.021       
sys         0.018       0.005       0.011       0.018       0.028       
$
```

Which (theoretically) means that the content of J script [random_streams_for_perf_stats.ijs](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/03%20-%20array-oriented%20languages/J/random_streams_for_perf_stats.ijs) only takes about 9 milliseconds to execute (41 milliseconds - 32 milliseconds). This is not an execution time I try to optimize for an interpreted language.

<br/>

Fun fact: J script [random_streams_for_perf_stats.ijs](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/03%20-%20array-oriented%20languages/J/random_streams_for_perf_stats.ijs) runs a little bit faster on an (Intel) cpu which is 4 generations older:

cpu type | mean real time [milliseconds] | standard deviation [milliseconds]
--- | --- | ---
Intel Core i7-11700K  | 37 | 1
Intel Core Ultra 245K | 42 | 1

Both measurements have been done with the same _multitime_ executable with command: _$ multitime -n 100 sh -c 'jconsole ./random_streams_for_perf_stats.ijs >/dev/null 2>&1'_

So far, this has not been my usual experience, which was the "natural" opposite: newer (Intel) cpu => faster program execution. However, Google AI had an idea here (my editing):

> Causes are Linux kernel memory mapping and cold DRAM latency:
>
> 1. page fault & execve system call latency (sys: 25 ms; execve is the kernel operation that replaces the current process’s program with a new executable): Every single one of those 20 multitime runs (with _$ multitime -n 20 jconsole ./random_streams_for_perf_stats.ijs_) creates a fresh Linux process, maps libj.so into virtual memory, allocates zero-filled pages, and parses J's profile.ijs startup scripts.
>
> 2. Monolithic Die vs. Chiplet Interconnect: On the i7-11700K, the CPU cores sit on a single monolithic piece of silicon directly connected to DDR4 RAM (~45–55 ns latency). On the Core Ultra 245K, memory requests have to cross from the Compute Tile to the SoC (System on a Chip) Tile over a die-to-die fabric (~75–85+ ns latency), making thousands of tiny cold page faults and dynamic linker lookups measurably slower.

<br/>

#### Why vectorization?

When I first tried to run GNU APL script [random_streams_for_perf_stats.apl](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/03%20-%20array-oriented%20languages/APL/random_streams_for_perf_stats.apl) with a Dyalog installation, it didn't work ("of course!").

By the way: beware that APL code is evaluated from right to left!

So, I asked Google AI to modify it accordingly. Google AI saw the complete source code of this script, his own originally!, and discovered this **scalar algorithm** to generate pseudo-random integer numbers (here the original GNU APL version):

```
⍝ helper function step (Google AI):
∇ r ← step x
  r ← m | c + a × x
∇
...
  ⍝ Linear Congruential Generator (LCG): x[i] = (a * x[i-1] + c) mod m
  ⍝ Collect END values: x0 plus END-1 applications of step
  x ← END ⍴ 0
  x[1] ← x0
  i ← 2
Loop: x[i] ← step x[i-1] ◊ i ← i + 1 ◊ →(i ≤ END)/Loop
```

Though I didn't ask for it, Google AI also saw the good potential to speed up this "masterloop", that is without the continuous definitions of "little strings" _bitsXStr_ and _bitsHexStr_ (here with their Java names) inside it, by **vectorization**, with this final result, which works unmodified for **both** GNU APL and Dyalog APL:

```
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
```

<br/>

Though, there's one general risk with this algorithm in any programming language implementation, and that is leaving the range of _precise_ (positive) integer numbers too easily!

However, with the given LCG paramters of m = 65521 (= 2^16 - 15), a = 17364 and c = 0, all precisely calculated integer numbers stay safely under 9200000000000000000, that is the maximum precise integer number in GNU APL at least:

> GNU APL integers have a guaranteed range from -9200000000000000000 to 9200000000000000000, ...

from [3.1 System Limits](https://www.gnu.org/software/apl/apl.html#System-Limits).

Theoretically, the worst-case maximum number is (m - 1) * (m - 1) = 4,292,870,400 (< 2^32 = 4,294,967,296), which is safely under 9,200,000,000,000,000,000
(both loop terms, _v × step_pow_ and _step_pow × step_pow_, are subject to a modulo m = 65521 operation in each loop iteration).

<br/>

By the way: I'm only doing this kind of vectorization, that is an exponentiation by squaring, only in my APL implementations, so not even in my J implementation.

<br/>

##_end
