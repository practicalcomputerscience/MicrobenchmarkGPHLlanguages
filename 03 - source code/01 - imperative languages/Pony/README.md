# Pony

https://www.ponylang.io/ (*)

https://github.com/ponylang/ponyc

Wikipedia: https://en.wikipedia.org/wiki/Pony_(programming_language)

Original [language presentation](https://www.doc.ic.ac.uk/~scd/Pony-WG2.16.pdf) (PDF) from 2015.

---

Table of contents:

- [Pony, or how to master a difficult programming language in the age of _agentic coding_](#pony-or-how-to-master-a-difficult-programming-language-in-the-age-of-agentic-coding)
- [Installation tips](#installation-tips)
- [Reading user input from the keyboard into a string in Pony](#reading-user-input-from-the-keyboard-into-a-string-in-pony)
- [Pony is a bit on the slow side of compiled languages (out-of-the-box)](#pony-is-a-bit-on-the-slow-side-of-compiled-languages-out-of-the-box)
- [Building a better Pony compiler for potentially much faster executables](#building-a-better-pony-compiler-for-potentially-much-faster-executables)
- [Using a Do-It-Yourself (DIY) ponyc version on a different target system](#using-a-do-it-yourself-diy-ponyc-version-on-a-different-target-system)
- [The development of Pony has been influenced by Rust](#the-development-of-pony-has-been-influenced-by-rust)

</br>

---

## Pony, or how to master a difficult programming language in the age of _agentic coding_

At first, that was in May 2025, I had to give up further development of the microbenchmark program in Pony,
because I was not able to implement the user dialog at the terminal (console) as mentioned here: [Reading user input from the keyboard into a string.](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main#reading-user-input-from-the-keyboard-into-a-string)

I was not able to properly read a user input as a string (in the end) from the keyboard, even after having invested a decent amount of time with searching it's open source code and it's examples.
Back then, it was the only language I had to give up for maybe my own deficits.

But computer programming has dramatically changed since then. AI coding agents are now all around, and some of the "Big AI" corporations do advertising to use their "frontier models" for free to some extent at the moment, that is in December 2026.

At another little side-project I discovered Meta's [Muse Ember 1.1: Pushing the Intelligence-Efficiency Frontier](https://research.meta.ai/blog/muse-ember-1-1),
and was impressed by its capabilities (though for a much smaller program, then in fringe language [Goose](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/01%20-%20imperative%20languages/Goose#goose)).

So, I just took the [C++ sources](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/01%20-%20imperative%20languages/C%2B%2B/random_bitstring_and_flexible_password_generator.cpp) of the microbenchmark program, and with the help of [OpenCode](https://opencode.ai/) and [OpenRouter](https://openrouter.ai/) (with an account there),
I tried my luck with Muse Ember 1.1.

I took C++, and not [Groovy](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/01%20-%20imperative%20languages/Groovy/random_bitstring_and_flexible_password_generator.groovy) as my usual source language, because of Pony's history:

[Sean: Why did that not work?](https://www.ponylang.io/blog/2017/05/an-early-history-of-pony/#sean-why-did-that-not-work)

> Because C. And C++ too, of course - the application level code was generally written in C++. Over and over again, programmers ran into memory errors.

..and then I thought that this would be a good idea (which is probably not true).

</br>

This was my only prompt in OpenCode (v2.4.3) interactively, which I recommend for starting a project to see how it goes, with OpenCode being connected to Muse Ember 1.1, and the _ponyc_ compiler being installed locally to let the coding agent actually test and fix his generated source code:

> Transpile C++ program ./random_bitstring_and_flexible_password_generator.cpp into a Pony program.
> 
> See Pony language at: https://github.com/ponylang/ponyc
> 
> Keep the defined constants, variables and functions of the C++ program.
> 
> Keep the names of constants, variables and functions of the C++ program.
> 
> Compile the Pony source code with: ponyc --bin-name random_bitstring_and_flexible_password_generator_pony
> 
> Test the compiled executable ./random_bitstring_and_flexible_password_generator_pony

</br>

Muse Ember 1.1 and OpenCode have done this job in 9m 10s with 89081.4 tok/s, and in one run only.

Then I did some fine-tuning, also to make the source code more idiomatic (from my point of view), though the initially built executable worked correctly if compiled for good portability with this compiler switch: _$ ponyc --cpu x86-64-v3_

Using this switch doesn't hurt execution speed according to my (little) tests.

</br>

Sean T. Allen, a member of the Pony core team, apparently also had his own eureka moment recently in terms of agentic coding:

[Last Week in Pony - December 13, 2026](https://www.ponylang.io/blog/2026/12/last-week-in-pony---december-13-2026/)

> Not long back, I set loose a number of agents on the ponyc codebase with the mission “find bugs”. Many bugs were found. 

</br>

## Installation tips

Since I have been working in a restricted environment initially (a micro-virtual machine in Windows 11, that is the [HP Wolf for AI Community Edition (Debian based)](https://www.hpwolf.com/de/wolf-for-ai-community-edition/)), I just downloaded tarball file _ponyc-x86-64-unknown-linux-ubuntu26.04.tar.gz_ from here: https://github.com/ponylang/ponyc/releases/tag/0.78.2,
unzipped it, and expanded my _$PATH_ environment variable in config file _~/.bashrc_ to the _ponyc_ executable:

```
export PATH="$HOME/scripts/Pony/ponyc-x86-64-unknown-linux-ubuntu26.04/0.78.2-c7a0a04/bin:$PATH"
```

Activate the expanded configuration with _$ source ~/.bashrc_ before continuing.

However, the usual way is to follow official instructions from [Installing Pony](https://github.com/ponylang/ponyc/blob/main/INSTALL.md).

</br>

By the way: expect some higher compilation times (Pony is C++ based!) of your source code (even without the _--fat-lto_ optimization switch, which doesn't have an effect here according to my tests);
with program [random_bitstring_and_flexible_password_generator.pony](./random_bitstring_and_flexible_password_generator.pony) it's about 10 seconds on my testing system.

</br>

Also beware of chapter [Building a better Pony compiler for potentially much faster executables](#building-a-better-pony-compiler-for-potentially-much-faster-executables) below.

</br>

## Reading user input from the keyboard into a string in Pony

As as 2026-12-17, this is the final version of a re-usable **user defined function** to read user input at the terminal until he presses the [ENTER] key into a string for further processing. This function is called two times from the (one) _env_ Environment.

Later, Google AI did some modest simplification of an already simplified version of mine, based on OpenCodes's and Meta's Muse Ember 1.1 original version (which works fine!), and which I retained in a [block comment](./random_bitstring_and_flexible_password_generator.pony#L333):

```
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
```

Calling this function looks like this for example:

```
      env.out.write("\nPassword of " + n_char.string() + " printable chars OK? 'y' or another integer number >= 8: ")
      env.out.flush()  // this flushing is absolutely needed here!
      var answer_str: String val = read_line_as_string()  // safe stdin, like getline in C++ in its own user defined function
```

</br>

Without the help of AI coding, I would have never been able to find a working Pony implementation of the complete microbenchmark program!

</br>

### Pony is a bit on the slow side of compiled languages (out-of-the-box)

Pony has a bigger runtime, including garbage collection, which makes one run of the microbenchmark executable to last about 76 milliseconds on my testing system, also after some experimentation, including playing with [Runtime Options](https://www.ponylang.io/use/compiler/runtime-options/?h=runtime#runtime-options), which didn't yield a lower execution time.

See for example at [Pony’s Design Philosophy](https://www.ponylang.io/#ponys-design-philosophy):

> Correctness comes first. Incorrectness is simply not allowed. It’s pointless to get stuff done if you can’t guarantee the result is correct.
>
> Performance is second. Runtime speed is more important than everything except correctness.

</br>

So, I compiled and ran this official Pony microbenchmarking program (on a different Ubuntu 26 LTS-system), a program which is also available in Pony's sources under name _pony_bench.pony_: https://stdlib.ponylang.io/pony_bench--index/

```
$ mkdir pony_bench  # start a little Pony project here
$ cd pony_bench
<get source file pony_bench.pony ready in this directory>
$ ponyc --version  # have a version check
0.78.2-c7a0a04 [release]
Compiled with: LLVM 23.1.3 -- Clang-21.1.8-x86_64
Defaults: pic=true
$ ponyc --cpu x86-64-v3  # build the official microbenchmarking executable
...
$ ./pony_bench  # ..and run it
Benchmark results will have their mean and median adjusted for overhead.
You may disable this with --noadjust.

Benchmark                                   mean            median   deviation  iterations
Nothing                                     1 ns              1 ns      ±1.20%     5000000
_Fib(5)                                    19 ns             19 ns      ±0.27%     3000000
_Fib(10)                                  252 ns            252 ns      ±0.40%      500000
_Fib(20)                                35538 ns          35522 ns      ±0.12%        5000
_Timer (10000 ns)                        8189 ns           7712 ns     ±17.86%       10000
$
```

</br>

### Building a better Pony compiler for potentially much faster executables

> [!NOTE]
> Building the ponyc compiler from its sources is a demanding and memory hungry endeaver. I recommend to do this only on a (modern) (Linux) system with at least 32 GB of system memory.

Since Pony is advertised as a "high-performance programming language" (*), and 76 milliseconds looks anyway a bit lame for a compiled, imperative language (also garbage collected Go needs about 14.2 milliseconds as of May 2026), I tried my luck with building my own Pony compiler version with [Building ponyc from Source](https://www.ponylang.io/contribute/compiler/building-ponyc-from-source/).

I got this idea from here: [Build from source](https://www.ponylang.io/use/performance/pony-performance-cheat-sheet/#build-from-source):

> The pre-built Pony packages are quite conservative with the optimizations they apply. To get the best performance, you should build your compiler from source. By default, Pony will then take advantage of any features of your CPU like AVX/AVX2.

You may also have a view into GitHub page [Building ponyc from source](https://github.com/ponylang/ponyc/blob/main/BUILD.md).

</br>

I installed the clang compiler as the default package of Ubuntu 26 LTS on my other development system:

```
$ sudo apt install clang
...
$ clang --version
Ubuntu clang version 23.0.0 (++20260707081847+70646dd3eda3-1~exp1~20260707082012.1709)
Target: x86_64-pc-linux-gnu
Thread model: posix
InstalledDir: /usr/lib/llvm-23/bin
$ cmake --version
cmake version 4.2.3

CMake suite maintained and supported by Kitware (kitware.com/cmake).
$ python3 --version
Python 3.12.3
$ git --version  # have git ready to apply Pony’s LLVM patches
git version 2.53.0
$ 
```

Then I continued with downloading the _ponyc_ compiler sources of about 94 MB (as of 2026-12-17) into subdirectory _./ponyc_:

```
$ git clone https://github.com/ponylang/ponyc.git
...
$ cd ponyc  # change into the downloaded sources
$ ls lib/build-libs.cmake  # just check out this script, a script to build and install the vendored LLVM and support libraries
# 
# my cpu has 8 performance cores; I try to use all of these to do this big job fast
# I apply switch x86-64-v3 to make also the ponyc compiler, and not only my microbenchmark executable,
# fast and decently portable, plus I apply -O3 level optimizations (Google AI's ideas):
$ cmake -DJOBS=8 \
-DCMAKE_C_FLAGS="-O3 -march=x86-64-v3" \
-DCMAKE_CXX_FLAGS="-O3 -march=x86-64-v3" \
-P lib/build-libs.cmake
...
# configure ponyc and its runtime (libponyrt) for release and x86-64-v3 support:
$ cmake --preset release \
-DCMAKE_C_FLAGS="-O3 -march=x86-64-v3" \
-DCMAKE_CXX_FLAGS="-O3 -march=x86-64-v3"
...
# build the compiler on 8 (performance) cores (hopefully): 
$ cmake --build --preset release -j 8
...
# run the compiler, runtime, and standard library tests
# this will take some time (over 20 minutes on my Intel 270K PLUS/32 GB system),
# but I think it's beneficial to make sure that the compiler will really work:
$ ctest --preset release -L ci-core --output-on-failure
Test project ~/scripts/Pony/ponyc/build/build_release
      Start  1: check-version
 1/25 Test  #1: check-version ...............................   Passed    0.00 sec
      Start  2: libponyrt.tests
 2/25 Test  #2: libponyrt.tests .............................   Passed    5.78 sec
      Start  3: libponyc.tests
...
25/25 Test #42: tracing-tests ...............................   Passed   11.25 sec

100% tests passed, 0 tests failed out of 25

Label Time Summary:
ci-core     = 1381.58 sec*proc (25 tests)
frontend    = 307.22 sec*proc (1 test)
tracing     =  11.25 sec*proc (1 test)

Total Test time (real) = 1381.60 sec
$ sudo cmake --install build/build_release  # install ponyc system-wide
...
$
<in the ~/.bashrc file, retire the old ponyc path>
<close this terminal and re-open a new one to make sure that only the new, system-wide ponyc version is active from now on!>
$ which ponyc
/usr/local/bin/ponyc  # this is the new DIY version
$ ponyc --version
0.78.2-0c9724df1 [release]  # this is a different ponyc version!
Compiled with: LLVM 23.1.7 -- Clang-23.0.0-x86_64
Defaults: pic=true
$ 
```

My own microbenchmark, built with the precompiled ponyc version (on the 270K PLUS cpu development system with Ubuntu 26 LTS), runs like this:

```
$ time ./random_streams_for_perf_stats 

generating a random bit stream...
Bit stream has been written to disk under name:  random_bitstring.bin
Byte stream has been written to disk under name: random_bitstring.byte

real	0m0.073s
user	0m0.030s
sys	0m0.008s
$
```

Here's the same run, but the executable being built with my Do-It-Yourself (DIY) ponyc version (on the same Linux system of course; I do this now naively):

```
$ time ./random_streams_for_perf_stats_DIY 

generating a random bit stream...
Bit stream has been written to disk under name:  random_bitstring.bin
Byte stream has been written to disk under name: random_bitstring.byte

real	0m0.015s
user	0m0.028s
sys	0m0.009s
$
```

Bingo!

Now a test run of the official microbenchmark program _pony_bench.pony_, built with the DIY ponyc compiler:

```
$ ./pony_bench_DIY
Benchmark results will have their mean and median adjusted for overhead.
You may disable this with --noadjust.

Benchmark                                   mean            median   deviation  iterations
Nothing                                    -1 ns             -1 ns      ±0.36%     5000000
Warning: Adjustment for overhead has resulted in negative values.
_Fib(5)                                    18 ns             18 ns      ±0.19%     3000000
_Fib(10)                                  254 ns            256 ns      ±1.66%      500000
_Fib(20)                                35504 ns          35496 ns      ±0.07%        5000
_Timer (10000 ns)                        4791 ns           4883 ns      ±7.38%       30000
$
```

Here, the only visible effect to me is that the __Timer (10000 ns)_ time has been cut from 8189 nanoseconds to 4791 nanoseconds (for mean), so by around -41%.

</br>

### Using a Do-It-Yourself (DIY) ponyc version on a different target system

This question naturally comes up now:

- what about using the just built DIY ponyc version on a different target system?

It should be possible when copying a DIY ponyc compiler version from one (modern) Linux system to another. Do this:

- on the source machine, that is the development machine with the DIY compiled sources, compress the complete development subdirectory _./ponyc_
- I did this manually with the GUI and got a zip file named _ponyc.zip_ with a size of 3.1 GB
- after some experimentation, I noticed that an installation on a different target system needs resources from different locations of the original directory tree; so, I guess this is just the simplest way of copying and installation
- copy _ponyc.zip_ to the target machine (here my usual testing system), and there **replicate** the directory structure of the source machine; with me, it's the same target root directory: _$HOME/scripts/Pony/_
- there, unzip _ponyc.zip_ and change into newly created directory _$HOME/scripts/Pony/ponyc_ (or whatever your directory tree looks like..)
- from there, you could also run the (core) tests again to make sure that the DIY ponyc version also works on the new target system as expected:

```
$ ctest --preset release -L ci-core --output-on-failure
...
25/25 Test #42: tracing-tests ...............................   Passed   15.02 sec

100% tests passed, 0 tests failed out of 25

Label Time Summary:
ci-core     = 1830.55 sec*proc (25 tests)
frontend    = 411.72 sec*proc (1 test)
tracing     =  15.02 sec*proc (1 test)

Total Test time (real) = 1830.56 sec
$
```

Everything should now be ready for a system-wide installation (as the easiest way). Just repeat the instructions as given above:

```
$ sudo cmake --install build/build_release  # install ponyc system-wide
...
$
<in the ~/.bashrc file, retire the old ponyc path>
<close this terminal and re-open a new one to make sure that only the new, system-wide ponyc version is active from now on!>
$ which ponyc
/usr/local/bin/ponyc  # this is the new DIY version
$ ponyc --version
0.78.2-0c9724df1 [release]  # this is the right ponyc version
Compiled with: LLVM 23.1.7 -- Clang-23.0.0-x86_64
Defaults: pic=true
$ 
```

</br>

So, how much faster is my own microbenchmark executable, compiled with the DIY ponyc compiler version? It performs like this now: 

```
$ sudo perf stat -r 20 ./random_streams_for_perf_stats
...
generating a random bit stream...
Bit stream has been written to disk under name:  random_bitstring.bin
Byte stream has been written to disk under name: random_bitstring.byte

 Performance counter stats for './random_streams_for_perf_stats' (20 runs):

                82      context-switches                 #   3828.1 cs/sec  cs_per_second       ( +-  4.39% )
                 3      cpu-migrations                   #    140.1 migrations/sec  migrations_per_second  ( +- 28.73% )
             4,013      page-faults                      # 187342.9 faults/sec  page_faults_per_second  ( +-  0.01% )
             21.42 msec task-clock                       #      1.4 CPUs  CPUs_utilized         ( +-  3.74% )
            53,887      branch-misses                    #      0.1 %  branch_miss_rate         ( +-  3.99% )  (70.81%)
        39,474,819      branches                         #   1842.8 M/sec  branch_frequency     ( +-  5.09% )  (89.95%)
        95,408,004      cpu-cycles                       #      4.5 GHz  cycles_frequency       ( +-  3.81% )  (86.77%)
       203,086,277      instructions                     #      2.1 instructions  insn_per_cycle  ( +-  4.04% )  (91.19%)
                        TopdownL1                        #     13.8 %  tma_backend_bound      
                                                         #      9.3 %  tma_bad_speculation      ( +-  0.84% )  (88.19%)
                                                         #     29.3 %  tma_frontend_bound       ( +-  6.36% )  (91.31%)
                                                         #     47.6 %  tma_retiring             ( +-  4.01% )  (96.65%)

       0.014817600 +- 0.000192415 seconds time elapsed  ( +-  1.30% )

$
```

A new execution time of about 14.8 milliseconds (best out of three batches) means a reduction of about -80%!

</br>

### The development of Pony has been influenced by Rust

There are a couple of references to [Rust](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/01%20-%20imperative%20languages/Rust#rust) in Pony's official documentation:

> Occasionally, someone looking at Pony for the first time will be coming from a Rust background and wonder how the two languages compare. Thankfully, we have a few existing resources!

from [Community Resource Highlight](https://www.ponylang.io/blog/2023/12/last-week-in-pony---december-17-2023/?h=rust#community-resource-highlight), December 17, 2023

</br>

##_end
