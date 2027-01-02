GPHL = general purpose, high-level (programming language)


# Microbenchmark: a simple pseudo-random number generator with a user dialog for password generation in 60+ general purpose, high-level programming languages

2025-07-16: starting this work in progress

To-do:
- fix TBD's (this is a continous task)
- Haskell + Roc + OCaml: map coloring problem of Australia (as a constraint satisfaction problem), a task not possible within the means of Mercury 
- a **pure** Haskell program version of [random_streams_for_perf_stats.hs](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/02%20-%20functional%20languages/Haskell/random_streams_for_perf_stats.hs) with no "imperative tinkering"; compare with original version for exe speed
- Roc: still a "pure" version with updated Roc compiler from 2026/2027 as an updated, official version (because my source from 2025 is no longer working with compiler versions from 2026!!)
- TBD: a list of languages I used with a **sound type system**, at least at their core parts: Gleam (Erlang VM), OCaml, ReScript, Standard ML
- ___

<br/>

Table of contents:

- [What this repository is about](#what-this-repository-is-about)
- [Python environments](#python-environments)
- [User dialog](#user-dialog)
- [Reading user input from the keyboard into a string](#reading-user-input-from-the-keyboard-into-a-string)
- [In terms of execution times this is a string concatenation benchmark](#in-terms-of-execution-times-this-is-a-string-concatenation-benchmark)
- [This program is not bullet proof](#this-program-is-not-bullet-proof)
- [Motivation and orientation](#motivation-and-orientation)
- [Parameters for the LCG (linear congruential generator)](#parameters-for-the-lcg-linear-congruential-generator)
- [Other aspects of a computer programming language](#other-aspects-of-a-computer-programming-language)
- [On including lots of comments in my source code files](#on-including-lots-of-comments-in-my-source-code-files)
- [On debugging](#on-debugging)
- [On functional programming](#on-functional-programming)
- [Why the develoment of a new general purpose, high-level programming language is a risky business](#why-the-develoment-of-a-new-general-purpose-high-level-programming-language-is-a-risky-business)
- [On configuring building and execution environments](#on-configuring-building-and-execution-environments)
- [Error handling, exception handling and "Quality control"](#error-handling-exception-handling-and-quality-control)
- [Prompt engineering](#prompt-engineering)
- [AI experiments](#ai-experiments)
- [The 1 second execution time limit](#the-1-second-execution-time-limit)
- [Measuring program execution times](#measuring-program-execution-times)
- [Stopwatch in a programming language](#stopwatch-in-a-programming-language)

---

## What this repository is about

Starting in March 2025, this is an opionated project which has its origin in just implementing a simple pseudo-random number generator, here a Linear Congruential Generator (LCG), in my usual programming language [Python](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/01%20-%20imperative%20languages/Python/random_bitstring_and_flexible_password_generator.py).

It's core algorithm is this in Python:

```
x[i] = (a*x[i-1] + c) % m
```

This recursion is part of the so called "masterloop", which at the same time makes the core of the first part of the program. I call it the "speed part" because here I measure the execution time of a program, be it compiled or interpreted like in this case:

```import numpy as np
from io import StringIO

END = 62501  # 62501 for exactly 1M binary digits

m = 65521  # = 2^16 - 15
a = 17364
c = 0

file_bits_x   = "random_bitstring.bin"
file_bits_hex = "random_bitstring.byte"

x = [0 for i in range(0,END)]
x[0] = np.random.randint(1, m, size=1, dtype=int)[0]  # 2025-12-13: (0, m,.. --> (1, m,): m is exclusive

bits_x = StringIO()
bits_hex = StringIO()

print("\ngenerating a random bit stream...")
for i in range(1,END):  # masterloop
    x[i] = (a*x[i-1] + c) % m
    bits_x_str = format(x[i], '016b')
    bits_x.write(bits_x_str)

    bits_x_str = format(x[i], '04x')  # needed for program ENT
    bits_hex.write(bits_x_str)

try:
  with open(file_bits_x, "w", encoding="utf8") as f:
      f.write(bits_x.getvalue())
except Exception as e:
  print(f"could not write to file: {file_bits_x} ! -- {e}")
else:
  print(f"Bit stream has been written to disk under name:  {file_bits_x}")

try:
  with open(file_bits_hex, "w", encoding="utf8") as f:
      f.write(bits_hex.getvalue())
except Exception as e:
  print(f"could not write to file: {file_bits_hex} ! -- {e}")
else:
  print(f"Byte stream has been written to disk under name: {file_bits_hex}")
```

<br/>

### Python environments 

In Linux, but probably also increasingly in other environments like Windows too, it has become very important to work with **Python environments** to not mess up your default Python installation which automatically comes with your Linux distribution. I think this has become specifically important for Ubuntu (https://ubuntu.com/download), which I'm using here (as Ubuntu 24 LTS). ```$``` indicates the Bash shell in Linux (I've just chosen _prng_test_ as my environment name):

1. create environment: ```$ python3 -m venv ./prng_test```
2. activate environment: ```$ source ./prng_test/bin/activate```
3. change directory: ```(prng_test) $ cd ./prng_test```
4. install _numpy_ package: ```(prng_test) $ pip3 install numpy```
5. run the program: ```(prng_test) $ python3 ./random_streams_for_perf_stats.py```
6. simple execution time measurement: ```(prng_test) $ time python3 ./random_streams_for_perf_stats.py```
7. deactivate this environment after work: ```(prng_test) $ deactivate```
8. remove or delete an enviroment if desired: ```$ rm -rf ./prng_test```

<br/>

#### I'm using the Bash shell

2026-10-31: I, again, came to the conclusion that working with the [Bash](https://www.gnu.org/software/bash/) shell is the most effective way to do terminal/console work, independently of what Linux distribution I'm just testing (next to my ubiquitous Ubuntu 24 LTS distribution).

For example, I just changed the default [fish](https://fishshell.com/) shell to Bash (with command _> chsh -s /usr/bin/bash_) in the [CachyOS](https://cachyos.org/) distribution, which is based on Arch Linux, with the (default) [KDE Plasma desktop](https://kde.org/de/plasma-desktop/) - and things so far go just fine :relaxed:

<br/>

#### Console input and output:

```
(prng_test) $ time python3 ./random_streams_for_perf_stats.py

generating a random bit stream...
Bit stream has been written to disk under name:  random_bitstring.bin
Byte stream has been written to disk under name: random_bitstring.byte

real	0m0,148s  # this is the so called "wall clock" time. I focus on this time measurement.
user	0m1,201s
sys	0m0,017s
(prng_test) $
```

Check both files with generated strings:
```
(prng_test) $ ls -l *bitstring*
-rw-rw-r-- 1 ... ... 1000000 Jul 16 15:20 random_bitstring.bin
-rw-rw-r-- 1 ... ...  250000 Jul 16 15:20 random_bitstring.byte
(prng_test) $
```

<br/>

Then I check the quality of randomness of the random "bit stream" string at: https://mzsoltmolnar.github.io/random-bitstream-tester/

..where I manually copy and paste exactly 1,000,000 binary digits (with ASCII characters '0' and '1') into the "Manual bitstream input" with the target to pass all tests with no "Error" indication. Usually this is the case.

A second string with 250,000 random hexadecimal digits (with ASCII characters from '0' to 'f') is also generated as input for this program:

*ENT - A Pseudorandom Number Sequence Test Program*: https://www.fourmilab.ch/random/

..though I'm not sure what to make out of its test results.

<br/>

### User dialog

Out of the first random binary digits, this program - after some dialog with the user on the console - is creating a password of printable, random characters of the desired length:

```
import re
...  # see rest from above
answer = False
while answer is False:
    N_CHAR = 12  # base case; 2026-07-23: moved
    answer_str = input(f'\nPassword of {N_CHAR} printable chars OK? \
"y" or another integer number >= 8: ')
    if answer_str == 'y':
        answer = True
    else:
        try:
            N_CHAR = int(answer_str)
            if N_CHAR >= 8:
                answer = True
            else:
                print('enter an integer number >= 8 or "y"')
        except ValueError:
            print('enter an integer number >= 8 or "y"')

def binary_to_string(bits):
    return ''.join([chr(int(i, 2)) for i in bits])

WITH_SPECIAL_CHARS = True
answer = False
while answer is False:
    answer_str = input('\nDo you want me to use special characters like .;,+*... ? "y" or "n": ')
    if answer_str == 'y':
        answer = True
    else:
        WITH_SPECIAL_CHARS = False
        answer = True

print_re = re.compile(r"[!-~]+")        # 2026-05-24: new range solution, a bit more elegant
alnum_re = re.compile(r"[A-Za-z0-9]+")  # keep this solution
pattern = print_re if WITH_SPECIAL_CHARS else alnum_re  # 2026-06-18: using the ternary operator

i = 0  # char counter in password
j = 0  # counter in x[j]
pw_chars = []

while i < N_CHAR:
    bin0 = f'{x[j]:016b}'

    bin0_0 = bin0[0:8]   # position 8 is exclusive in Python!!
    bin0_1 = bin0[8:16]

    char0 = binary_to_string([bin0_0])
    char1 = binary_to_string([bin0_1])

    if pattern.fullmatch(char0) is not None:
        pw_chars.append(char0)
        i += 1

    if pattern.fullmatch(char1) is not None and i < N_CHAR:
        pw_chars.append(char1)
        i += 1

    j += 1

pw_string = ''.join(pw_chars)
print(f'\nYour password of {N_CHAR} characters is:', pw_string)  # 2026-01-03
```

Run the complete program like this:
```
$ source ./bin/activate
(prng_test) $ python3 ./random_bitstring_and_flexible_password_generator.py

generating a random bit stream...
Bit stream has been written to disk under name:  random_bitstring.bin
Byte stream has been written to disk under name: random_bitstring.byte

Password of 12 printable chars OK? "y" or another integer number >= 8: y

Do you want me to use special characters like .;,+*... ? "y" or "n": y

Your password of 12 characters is: {5mkkR""dmtC
(prng_test) $ deactivate
$
```

<br/>

### Reading user input from the keyboard into a string

It's amazing what you can learn about a new programming language when implementing - or trying to implement - a little dialog with the user on the console, that is reading user input from the keyboard into a string in the year 2025: [Reading user input from the keyboard into a string on the console](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/40%20-%20reading%20user%20input%20from%20the%20keyboard%20into%20a%20string%20on%20the%20console/README.md#reading-user-input-from-the-keyboard-into-a-string-on-the-console)

With one prominent language, that is Go, I'm still not sure if this allegedly little task is finally working like it should and actually does in almost all other programming languages: [A sobering experience: formatted I/O](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/01%20-%20imperative%20languages/Go#a-sobering-experience-formatted-io)

<br/>

By the way: there's some redundancy at the second question with the extra while-loop. Originally, I had a similar idea like at the first question, but dropped it later for simplicity. I saw no need to duplicate the idea of only accepting secure answers from the user like at the first question. So, every user input different from a clear 'y' is interpreted as not to use special characters:

```
WITH_SPECIAL_CHARS = True
answer = False
while answer is False:
    answer_str = input('\nDo you want me to use special characters like .;,+*... ? "y" or "n": ')
    if answer_str == 'y':
        answer = True
    else:
        WITH_SPECIAL_CHARS = False
        answer = True
```

I'm not willing to change it to this for example:

```
WITH_SPECIAL_CHARS = True
answer_str = input('\nDo you want me to use special characters like .;,+*... ? "y" or "n": ')
if answer_str != 'y':
    WITH_SPECIAL_CHARS = False
```

..because I don't want to change the source code in so many programs anymore. Hastly doing this is a risk for correctly working programs.

Ironically, I only noticed this when I (mostly manually) transpiled the [Dart program](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/05%20-%20web%20programming/05b%20-%20Dart%20on%20the%20Dart%20virtual%20machine/random_bitstring_and_flexible_password_generator.dart) into a [TypeScript program](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/05%20-%20web%20programming/05a%20-%20web%20languages%20on%20node.js%2C%20WebAssembly%20and%20Wasmtime/random_bitstring_and_flexible_password_generator.ts), with TypeScript (and JavaScript) following a rather verbose functional programming style with an arrow function for the reading of a line from the console functionality.

<br/>

### In terms of execution times this is a string concatenation benchmark

Though, it took me some programming languages to figure this out nonchalantly. 

Now when I test a new programming language, I usually still implement the naive solution first and if it feels not very speedy, I start to look for a string builder or similar concept: [String building](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/50%20-%20string%20building#string-building)

Often a string builder dramatically improves execution speed but not always, see here at the Scheme dialects for example:

> This measure also helped a lot to improve execution speed. So, it hasn't been my string handling alone that prevented good execution speeds.

from: [System limitations](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/02%20-%20functional%20languages/Scheme#system-limitations)

Another example is Standard ML, where the speed bottleneck of my initial and slow program was not my string handling: [String building with Standard ML](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/02%20-%20functional%20languages/Standard%20ML#string-building-with-standard-ml)

Though, there are some languages from my list which provide fast [String building](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/50%20-%20string%20building#string-building) capabilities with just naive string concatenation, like for example:

- [FreeBASIC](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/01%20-%20imperative%20languages/FreeBASIC/random_streams_for_perf_stats.bas)
- [Mojo](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/01%20-%20imperative%20languages/Mojo/random_streams_for_perf_stats.mojo)
- [Rust](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/01%20-%20imperative%20languages/Rust/random_streams_for_perf_stats.rs)

With some other programming languages, naive string concatenation has a good chance to represent the fastest from more than one alternative solutions, like for example:

- [Chapel](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/01%20-%20imperative%20languages/Chapel/random_streams_for_perf_stats.chpl)
- [Raku](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/01%20-%20imperative%20languages/Raku%20(Perl%206)/random_bitstring_and_flexible_password_generator.raku)

<br/>

#### Linux display server: use Wayland, not Xorg

Here a potentially very important hint:

> [!TIP]
> If possible, and at least on a Ubuntu system, use the (default) display server Wayland, not the very old _/usr/lib/xorg/Xorg_.

Search for it on your (Linux) system, if you are not sure if Xorg is running or not:

```
$ ps  -efl | grep xorg
```

The Xorg server may easily put too much load on the cpu, which can degrade the execution speed - all other things the same - of a compiled and fast executable in the sub-100 milliseconds range
by up to 40% according to my experience!

When you are running a slow script for interpretion, you may not notice this phenomenon for a while.

Note: with Ubuntu 26 LTS at least, Xorg only remains available in the repositories, though it's no longer installed by default! See at: [Ubuntu 25.10 drops support for GNOME on Xorg](https://discourse.ubuntu.com/t/ubuntu-25-10-drops-support-for-gnome-on-xorg/62538) from Jun 2025 (GDM = GNOME Display Manager).

By the way: the ambient temperature for my Ubuntu desktop PC also has a slight effect on program execution speeds, but according to my sporadic experience I estimate that at less than 5% usually.

<br/>

#### String padding

Integrated string padding on the left hand side of mandatory string variables _bits_x_str_ to 16 characters of '0' and '1' and _bits_hex_str_ (or similarly named)
to 4 characters of '0' to 'f' can also have a major effect on execution speed at some implementations.

For example, in the Haskell implementation this measure alone brought down program execution time by over 40%!

So, whenever implementing user defined functions _integer_to_bin_string()_ and/or _integer_to_hex_string()_ (or similarly named), try to avoid calling another used defined function like _padLeft()_. Instead, integrate this functionality into functions _integer_to_bin_string()_ and/or _integer_to_hex_string()_ for usually better execution speed.

However, my usual guideline also here was to first use (idiomatic) resources of a programming languages, and its (core) libraries, if available.

Of course, there are always some "hybrid cases", when for example a language offers the conversion of an integer number into its representation as a binary string,
but without padding on its left hand side. What to do then? Replacing the whole functionality with a user defined function, or only the padding, or using
the potentially inbuilt function for padding? I cannot remember anymore if I have tested all combinations for best execution speed in these cases.

However, when a language, and its core libraries, that are non-third party libraries, which I learned to avoid, do not offer a (basic) function to convert
an integer number into its representation as a binary and/or hexadecimal string, I systematically implemented user defined functions
_integer_to_bin_string()_ and/or _integer_to_hex_string()_ as "integrated solutions".

See page [Integer to string conversions](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/52%20-%20Integer%20to%20string%20conversions#integer-to-string-conversions) for more details.

<br/>

### This program is not bullet proof

It checks for a minimum number of 8 password characters, but usually not for an upper limit, except in its **Ada** (Ada is a language which is incentivizing to do things like this: https://alire.ada.dev/), **C**, **GNU COBOL**, **GNU Fortran**, **Modula-2** and **Oberon**, where the upper limit is 99 characters. Theoretically and in the other programming languages, a user could exhaust the generated random bitstream when asking for a super-long password. I've not tested this so far. See from source code above at chapter: [User dialog](#user-dialog)

The Zig program ([Zig source code](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/01%20-%20imperative%20languages/Zig/random_bitstring_and_flexible_password_generator.zig)) is an example of a non-bullet proof program: at both questions, the user, who is not aware of this, can only safely enter up to 99 characters as his answer (stored into an array of type u8):

```
var buf99: [99]u8 = undefined;
```

If he enters 100 characters or more, the program will go into exception and terminates.

<br/>

At the [Pony program](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/01%20-%20imperative%20languages/Pony/random_bitstring_and_flexible_password_generator.pony),
the AI coding agent (OpenCode) and the used model (Meta's Muse Ember 1.1) put in a second guard with _(j < upper_limit)_ to not exhaust the number of generated random numbers in array _x_:   

```
    while (i < n_char) and (j < upper_limit) do
      let x_j: USize = try x(j)? else 0 end
      ...
      j = j + 1  // take next generated random number
    end
```

A solution I just kept (without any further warning to the user potentially).

<br/>

With some language implementations, usually languages with only a small ecosystem, the random seed is just **not random enough** statistically. However, I kept it that way to not "artificially" increase the number of source lines of code in those implementations. However, with every program run _another_ random series will be produced (which can be easily checked to repeatedly ask for a password with the same structure).

<br/>

## Motivation and orientation

After improving my Python program here and there, I thought that this a good computer program for me to test new languages.

Though only in the middle of June 2025 I made further improvements to my original Python program because I learned that also Python has a concept for fast string concatenation: *StringIO*: https://docs.python.org/3/library/io.html#io.StringIO

This helped me to make the Python program running faster. In other words: I still revisit old programs to improve them, not only in terms of execution speed but also in terms of number of [Lines Of source Code (LOC)](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/10%20-%20Lines%20Of%20source%20Code%20(LOC)%3A%20verbosity#lines-of-source-code-loc-verbosity) or [memory leak detection](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/15%20-%20memory%20leak%20detection%20with%20Valgrind#memory-leak-detection-with-valgrind) after program exit, if feasible.

Though this is not meant to be project for benchmarking execution speeds, nor has it started as such, but I always take a deeper look into a program when I have the feeling that it's maybe unfairly on the slow side because of my deficits with using a new programming language.

However, measuring execution speeds is the easiest of all benchmarking:

> [!CAUTION]
> Even though most benchmarks aren’t worth the pixels they’re printed on, people seem to like them... 

from: https://wren.io/performance.html

True, but nevertheless they are fun and provide - across several microbenchmarks - orientation.

<br/>

**Go** (https://go.dev/) was the next general purpose, high-level programming language after Python. And then one (general purpose, high-level) programming language followed the other, sometimes chaotically, sometimes more systematically.

I'm aware of other (micro-)benchmarks like these for example:

- https://github.com/jinyus/related_post_gen

- https://programming-language-benchmarks.vercel.app/

- https://benchmarksgame-team.pages.debian.net/benchmarksgame/index.html

- https://freedium.cfd/https://medium.com/@codeperfect/we-tested-7-languages-under-extreme-load-and-only-one-didnt-crash-it-wasn-t-what-we-expected-67f84c79dc34

- https://eklausmeier.goip.de/blog/2023/03-25-performance-comparison-c-vs-java-vs-javascript-vs-php-vs-python-vs-cobol-dart/

- and also the **TIOBE Index** of popularity: https://www.tiobe.com/tiobe-index/

To some extent these sites have been a source of inspiration to test new languages. Often I become curious about a new language for me by reading about the background of the programming language I'm currently working with.


<br/>

### Parameters for the LCG (linear congruential generator)

Originally I tumbled into this web page: https://statmath.wu.ac.at/software/src/prng-3.0.2/doc/prng.html/Table_LCG.html from where I've chosen _modul p_ = 2^16 - 15 = 	65521, and which I usually name **m** or **M** in my programs, together with multiplicator _a_ = 17364, usually named **a** or **A** in my programs.

Increment parameter _c_ is 0 with this algorithm, which is named _b_ in the web page linked above. I've already forgotten why I changed the name from _b_ to _c_.

Here's the original source of this LCG: https://www.jstor.org/stable/2585108 : _Tables of Linear Congruential Generators of Different Sizes and Good Lattice Structure_, Pierre L'Ecuyer, Mathematics of Computation, Vol. 68, No. 225 (Jan., 1999), pp. 249-260 (12 pages), Published By: American Mathematical Society -- DOI: 10.1090/S0025-5718-99-00996-5

<br/>

The choice of 2^16 - 15 = 65521 was easy for me because it's the highest 16-bit modulus where the whole, recursive calculation can safely fit into 32 bits as _precise_ integer numbers. This makes this pseudo-random number generator easy to port from one platform to the other.

<br/>

### Other aspects of a computer programming language

The program is too short to explicitly test important aspects of general purpose, high-level programming languages, like for example:

- object orientation and

- concurreny

Though, in one instance I've made a derivative program of the "speed part" to see how concurrency works in Go. This was rather easy and as easy as advertised. However, I've no intention to do this with other programming languages with the exception of Chapel (https://chapel-lang.org/) maybe, where I _accidentally_ tumbled into its _foreach_ loop: https://chapel-lang.org/docs/technotes/foreach.html

<br/>

Many general purpose, high-level programming languages have been designed in the last 20 years or so from scratch to natively, that is without an extra framework, facilitate programming **concurrency** safely and conveniently, like for example Clojure, Go, Julia, Mojo, Rust, Scala, Swift, V and so on.

Once I collected these frameworks, which in one way or the other promote concurrent program execution:

- AMD ROCm / HIP: https://github.com/ROCm/HIP
- C++ Accelerated Massive Parallelism (C++ AMP): https://learn.microsoft.com/en-us/cpp/parallel/amp/cpp-amp-cpp-accelerated-massive-parallelism
- CUDA (Compute Unified Device Architecture by NVIDIA): https://developer.nvidia.com/cuda-zone
- Kokkos: https://performanceportability.org/perfport/frameworks/kokkos/
- Message Passing Interface (MPI): https://www.mpi-forum.org/
- oneAPI DPC++ (DPC++ = Data Parallel C++): https://intel.github.io/llvm/GetStartedGuide.html
- OpenACC: https://www.openacc.org/
- OpenCL: https://www.khronos.org/opencl/
- OpenMP: https://www.openmp.org/
- Open SYCL, now called AdaptiveCpp: https://github.com/AdaptiveCpp/AdaptiveCpp

These HPC (High Performance Computing) frameworks seem to share one feature of general purpose, high-level programming language: there's no guarantee that the framework of your choice will survive the next 20 years in well maintained shape!

<br/>

Another potentially important aspect of a computer programming language is its:

#### Garbage collection and memory management

..which I will only shortly mention here based on content from here: https://koka-lang.github.io/koka/doc/book.html#why-perceus

Examples for **manual memory management** for _best performance but at a significant programming burden_ at:

- Rust
- C
- C++

Examples for **automatic garbage collection**, which needs _a runtime system and pay a price in performance, memory usage, and unpredictable latencies_:

- C#
- Go (tricolor mark and sweep algorithm): can be tuned or switched off
- OCaml
- Python + Julia

<br/>

### On including lots of comments in my source code files

Usually lots of comments in source code files, potentially not following any strategy, is seen as bad: https://expertbeacon.com/putting-comments-in-code-the-good-the-bad-and-the-ugly/

However, I'm just doing this since ages. So, my comments may not even be helpful for myself after some time (see above at "I try to remember the language..." for example). Thus I'm also usually not putting any directives for later documentation into my source code files. I also don't use any documentation or versioning tools. My version control is the last date in the header comment block, manually set.

I just work with Notepad++ (https://notepad-plus-plus.org/) at a Windows 11 PC as my source code editor (but Ubuntu Linux is my testing environment). I also tested other editors only to drop them. I also use Notepad++ for configuration files of build tools for example. Thus, I'm also not using any IDE (Integrated development environment), though for Scala I installed IntelliJ IDEA (Community Edition for Windows: https://www.jetbrains.com/idea/download/?section=windows) to play around a bit with its numerous possibilities.

But I'm not here for an exercise in enterprise level software engineering.

<br/>

### On debugging

In no case so far I used an explicit debugging tool. My "debugger" are still print expressions in all languages, the "Poor man's debugger", which I finally comment. So, my source code is full of expressions like these, here from the Ada program:

```
   --  for testing:
   --  Put ("x (1) = "); Ada.Integer_Text_IO.Put (x (1)); New_Line;
```

The Crystal programming language (https://crystal-lang.org/) even features the _p!_ macro (https://crystal-lang.org/api/1.17.0/toplevel.html#p!(*exps)-macro) to be "Useful for print style debugging", for example like this:

```
# p! bits_x  # for testing
```

<br/>

2026-07-08: a good feature of this microbenchmark program is that it creates two files with random content. Thus, it's very easy, if the program works so far, to make a first verification check.

Just print the first characters of both files. With each program run there should be different patterns:

```
$ head -c 10 random_bitstring.bin
1011011111$ head -c 10 random_bitstring.byte
b7c310f97c$ 
```

Or print the last characters:

```
$ tail -c 10 random_bitstring.bin
0010101100$ tail -c 10 random_bitstring.byte
805aedbcac$
```

<br/>

### On functional programming

This project was the first time I deliberately came into contact with **functional programming languages**. At one point it made me to divide the programs into two sections:

- [imperative programming languages](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/01%20-%20imperative%20languages)  (I've not seen yet an Object-Oriented Programming (OOP) language which is not imperative "by nature") and

- [functional programming languages](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/02%20-%20functional%20languages), from "soft" like Common Lisp (https://lisp-lang.org/) to "harsh", or "pure" like it's officially called, with this microbenchmark program implemented in Roc: https://www.roc-lang.org/

The concepts of functional programming and concurrency are linked because:

> As I explained previously pure functions and immutable data make a program thread-safe. Hence your software becomes scalable.

From: https://medium.com/twodigits/advantages-and-disadvantages-of-functional-programming-52a81c8bf446

You may have to look at [A little exercise in Common Lisp](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/02%20-%20functional%20languages/Common%20Lisp/README.md#a-little-exercise-in-common-lisp) to understand why functional programming has (still) not taken over the world and also a look at:

- [So, who is mostly using functional programming?](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/02%20-%20functional%20languages#so-who-is-mostly-using-functional-programming)
- [What could have been the driver of the relative revival of Functional Programming (FP) in the last 20 years?](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/05%20-%20the%20world%20as%20processes%20and%20events#what-could-have-been-the-driver-of-the-relative-revival-of-functional-programming-fp-in-the-last-20-years)

<br/>

### Why the develoment of a new general purpose, high-level programming language is a risky business

See at: [Old computer programming languages learning new tricks](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/30%20-%20languages%20that%20didn't%20make%20it%20to%20my%20list/README.md#old-computer-programming-languages-learning-new-tricks)

<br/>

### On configuring building and execution environments

My testing environment is this as of 2025-12-19 + 2026-06-29:

- Operating system (OS): Ubuntu 24 LTS or with command: _$ cat /etc/os-release_ --> _...PRETTY_NAME="Ubuntu 24.04.3 LTS" ..._; see also the output of command: _$ lsb_release -a_
- Settings: Power: Power Mode set to "Performance"

My hardware from 2022 is this:

- CPU: 11th Gen Intel(R) Core(TM) i7-11700K @ 3.6GHz ("Rocket Lake-S", 14nm with Cypress Cove cores) in Stepping 1, which still has full **with AVX-512** support ([Is AVX-512 Fused Off on Alder Lake Client Products? ](https://www.intel.com/content/www/us/en/support/articles/000089918/processors.html))
- mainboard: Gigabyte Technology, Z590 GAMING X (AMI BIOS F11d 06/29/2026)
- RAM: 32GB of DDR4-3200 (2 x Corsair CMK32GX4M2E3200C16 DIMM's)
- SATA SSD: 512GB Crucial MX500, CT500MX500SSD1Z; from 2025-12-10 on: 1TB Crucial BX500, CT1000BX500SSD101, since I corrupted the Ubuntu file system during the [Oz](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/04%20-%20logic%20programming/Oz#oz) development

For the language versions see here: ![Language versions](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/20%20-%20language%20versions)

Some versions were already a bit outdated when I started this project; for example with Perl in version 5.38.2, which just came with Ubuntu 24 LTS. This is an example where I don't want to break things potentially. However, if possible and deemed safe, I built or installed the latest stable language versions and latest build tools when I started a new language. 

With some languages I use a related build tool, for example _sbt_ for Scala (https://www.scala-sbt.org/), _Dune_ for OCaml (https://dune.readthedocs.io/en/stable/quick-start.html), _Alire_ for Ada (https://alire.ada.dev/), or _Leiningen_ for Clojure (https://leiningen.org/).

Also mastering compiler switches, like in C for example, and mastering build tools has become an art in itself!

<br/>

### Error handling, exception handling and "Quality control"

I use the terms "error handling" and "exception handling" interchangeable, but in case of doubts I mean _exception handling_.

Functional programming has become significantly more relevant for the mainstream of computer programming in the last 20 years or so. Rust and Co. are heavily influenced by it. This is the real change in computer programming with general purpose, high-level programming languages for me in the last two decades.

And Error handling played a driving force here from my point of view, because the functional approach to error handling has slipped into languages that are imperative by nature and not functional. Traditionally, the imperative approach to error handling is the _try-catch_ block as shown above in the second source code box with Python code.

A _pure_ functional programming language like Haskell, or here Roc, is _forcing_ you to care about error handling. Well, hopefully.

I call this error handling "Quality control", the quality control of data and information returned from function calls. Even though in numerous cases, I just don't care about it - like in the "old days" - and suppress error handling, like here in Go with these (mandatory) _ = <_error value_> expressions:

```
...
  if WITH_SPECIAL_CHARS {
    pattern, reg_err = regexp.Compile("[[:graph:]]+")  // true case
    _ = reg_err  // get rid of the "declared and not used" error message
  } else {
    pattern, reg_err = regexp.Compile("[[:alnum:]]+")
    _ = reg_err
  }
...
```

from program [random_bitstring_and_flexible_password_generator.go](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/01%20-%20imperative%20languages/Go/random_bitstring_and_flexible_password_generator.go)

<br/>

Or you could potentially see how applying a **functional programming pattern** in your favorite imperative programming language can even make a faster program, while you thought you already tested all possibilities for higher execution speed: [A faster Python program with an idea from functional programming](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/01%20-%20imperative%20languages/Python#a-faster-python-program-with-an-idea-from-functional-programming)

<br/>

So, it's advisable to learn a little bit of functional programming nowadays:

![plot](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/02%20-%20functional%20languages/Why%20functional%20programming%20is%20different%20from%20the%20rest%2C%201%20slide.png)

<br/>

### Prompt engineering

It was already with the Go program, where I started to use MS Bing AI (Artificial intelligence) for writing me little functions. Later, with functional programming languages like OCaml and Clojure for example, and with enough sources around, my usage of MS Bing AI increased. However, in all cases I more or less translated the basic program manually from language to language. I tried to estimate the "hit rate" of my prompts (https://en.wikipedia.org/wiki/Prompt_engineering). I think it's somewhere between 5% and 25%. Because if a procedure is easy enough to write for me, even in a new programming language, where I often search in examples and GitHub repositories, it's faster for me to focus on writing the source code instead of trying to find better prompts.

I also consulted Stack Overflow (https://stackoverflow.com/questions) like in the "old times". From time to time, but not systematically, I added related reference notes in the source code files, also about my prompt coding.

2026-05: over the course of the last 14 months, I have got the vague feeling that the general quality of AI generated code has improved, but that may be only true for the "Top 50" programming languages.

<br/>

Then come the turn to **Standard ML** (https://smlfamily.github.io/), where I discovered the **LunarML** transpiler (https://github.com/minoki/LunarML), which by default transpiles Standard ML code into **Lua** code, but also, if desired, into **JavaScript** code. However, I noticed that the "Hello world!" example of LunarML in Standard ML with two lines of source code:

```
$ cat ./LunarML-0.2.1/example/hello.sml
val it = 1 + 2;
print "Hello world!\n";
$
```

..translates into 95 lines of Lua source code, Lua of all languages! (Lua is a language designed for simplicity: https://www.lua.org/about.html). The JavaScript translation of this "Hello world!" example has only 5 lines of source code:

```
$ lunarml compile --nodejs ./LunarML-0.2.1/example/hello.sml
$ cat ./LunarML-0.2.1/example/hello.mjs
import {stdout} from "node:process";
cont: {
stdout.write(Uint8Array.of(72, 101, 108, 108, 111, 32, 119, 111, 114, 108, 100, 33, 10));
break cont;
}
$
```

My Standard ML program with around 120 lines of source code (in one _~.sml_ file and one _~.mlb_ file) transpiled into 4,490 lines of Lua source code and 3,264 lines of JavaScript source code respectively! Apparently these source code files are not meant for the human reader, though both programs work correctly.

### AI experiments

Using the LunarML transpiler gave me the idea to test two of these AI based translation services in the web with free and limited trials. I entered my Perl and PowerShell versions with target language Lua. The resulting Lua source code files were not working. Then I helped with my Ada version with its user defined functions to help overcoming the problem of functions which are available in one language but not in the core of another. This helped. Both services generated working and concise Lua scipts, albeit both almost equally slow. My manually produced Lua script only needs a third of the execution time of the AI generated scripts.

However, this episode showed me how challenging such a translation task really can become. This task is not only about the cores of two programming languages, but in many practical cases also about standard and third party **libraries**! The true reason why my Ada program was so helpful was because of my incompetence! Originally, I wanted to use the _Strings Edit_ library: https://www.dmitry-kazakov.de/ada/strings_edit.htm, but I was not able to figure out within an acceptable amount of time how to use such a third party library for Ada. Consequently, my Ada program has the second most lines of source code as of 2026-02-11: [LOC ranking list](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/10%20-%20Lines%20Of%20source%20Code%20(LOC)%3A%20verbosity#loc-ranking-list)

The rise of AI-supported and AI-based computer programming is naturally helping also with the demands of Functional Programming (FP) in the years and decades to come. I now even assume that **the leverage of "AI coding" for FP is even higher than for OOP** (Object-Oriented Programming). See the "masterloop" in Clojure for example, which is based 1:1 in terms of concept on a MS Bing AI answer to this prompt: 

> Make a pseudo random number generator with an accumulator for n random numbers in Clojure

I copied the AI answer and enhanced it to work within the bigger program (correctly placing these enhancements was then the challenge for me): https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/74f7c17212c22e6965a180a185f37dfa36e384c2/03%20-%20source%20code/02%20-%20functional%20languages/Clojure/random_streams_for_perf_stats_core.clj#L70

<br/>

Bottom line for me: for convincingly translating whole programs from one arbitrary Top 50 language into another, this technology - even with all its massive success in a few years - still has to go some way. But for helping with writing a procedure here and there, based on "good" prompts, AI based coding is here to stay.

<br/>

Fast forward to November 2026: see little chapter [Could a language like SPARK be a really good idea in the age of AI coding?](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/01%20-%20imperative%20languages/Ada#could-a-language-like-spark-be-a-really-good-idea-in-the-age-of-ai-coding)

Fast forward to December 2026:

- see what is now possible with _agentic coding_: [Tcl is a demanding programming language for small, local LLM's, but doable in 2026 even on older hardware!](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/01%20-%20imperative%20languages/Tcl#tcl-is-a-demanding-programming-language-for-small-local-llms-but-doable-in-2026-even-on-older-hardware)

- but also see this: [Is unattended AI coding leading to unmaintainable and unreadable software?](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/04%20-%20logic%20programming/Lambda%20Prolog#is-unattended-ai-coding-leading-to-unmaintainable-and-unreadable-software)

<br/>

### The 1 second execution time limit

After implementing the microbenchmark program in some languages I noticed that **almost** all of them - often after some iterations of improvements - can run the "speed part" in about under 1 second:

![plot](./02%20-%20execution%20times/mean_stddev_err_whiskers%20--%20no%20GraalVM.png)

![plot](./02%20-%20execution%20times/mean_stddev_err_whiskers%20--%20no%20GraalVM2.png)

So far, I've got these languages where I was not able to bring down the execution time under 1 second: [Languages that were too slow](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/30%20-%20languages%20that%20didn't%20make%20it%20to%20my%20list#languages-that-were-too-slow)

This 1 second limit for my "official" listing is arbitrary, like so many things with benchmarks, but on the other side: most languages have no problem with this limit.

<br/>

### Measuring program execution times

With the first languages I put a stopwatch into the source code. But after doing so in the Mojo program, here like this:

```
from time import monotonic
...
    # stopwatch:
    var t0: UInt64
    t0 = monotonic()  # the current monotonic time in nanoseconds
    var t1:       UInt64
    var duration: UInt64
...
    t1 = monotonic()
    duration = (t1 - t0) / 1_000_000
    print("this took", duration, "ms to run")
...
```

..I got doubts about an acceptable level of correctness. So, I deleted source code like this and started to measure the execution time of a program only _externally_.

For slower programs, maybe with an execution time of 100 milliseconds and up, I first used a Bash shell script named _exe_times_statistics_for_one_test_case_in_cwd2_ or a variant named _...cwd2a_: ![Bash shell scripts to measure slower execution times](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/02%20-%20execution%20times/README.md#bash-shell-scripts-to-measure-slower-execution-times), like this for example for the PowerShell script:

```
$ ./exe_times_statistics_for_one_test_case_in_cwd2 pwsh random_streams_for_perf_stats.ps
```

However, I got doubts again, although in all cases where I compared both methods to measure execution times the results are fairly similar:

```
$ sudo perf stat -r 20 pwsh random_streams_for_perf_stats.ps
```

You may see [The Clojure example](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/02%20-%20execution%20times#the-clojure-example) for a direct comparison of both measurement methods. 

So, in the end I mostly used the _perf-stat_ program for Linux:

- https://linux.die.net/man/1/perf-stat
- https://commandmasters.com/commands/perf-linux/

..because this is the method which should also precisely measure the execution times of the faster programs. "Mostly" because _perf-stat_ wasn't working with all my programs. Then I still used the _exe_times_statistics_for_one_test_case_in_cwd2_ Bash script.

Later, I discovered the [multitime](https://manpages.ubuntu.com/manpages/noble/man1/multitime.1.html) program as an alternative to my Bash scripts. You may measure the execution time of a program or script without its terminal output but its statistics like this for example:

```
$ multitime -n 10 sh -c 'jconsole ./random_streams_for_perf_stats.ijs >/dev/null 2>&1'
===> multitime results
1: sh -c "jconsole ./random_streams_for_perf_stats.ijs >/dev/null 2>&1"
            Mean        Std.Dev.    Min         Median      Max
real        0.038       0.001       0.037       0.038       0.040
user        0.019       0.001       0.017       0.019       0.020
sys         0.019       0.001       0.017       0.019       0.022    
$
```

(Only much later, I built and installed _multitime_ from the same sources, in different Linux systems, here in latest version 1.5 (as of 2027-01-02): https://tratt.net/laurie/src/multitime/releases.html)

<br/>

However, also using _perf-stat_ is apparently not a guarantee for precise and repeatable execution time measurements. For example when running the C# program, results varied like this with three command runs (on 2025-12-21):

```
$ sudo perf stat -r 20 ./bin/Release/net8.0/linux-x64/random_streams_for_perf_stats
...
            0.05252 +- 0.00430 seconds time elapsed  ( +-  8.19% )

$ sudo perf stat -r 20 ./bin/Release/net8.0/linux-x64/random_streams_for_perf_stats
...
           0.048703 +- 0.000465 seconds time elapsed  ( +-  0.96% )

$ sudo perf stat -r 20 ./bin/Release/net8.0/linux-x64/random_streams_for_perf_stats
...
           0.048417 +- 0.000367 seconds time elapsed  ( +-  0.76% )

$
```

..where the mean and +- standard deviation values are printed at the last results.

This rather wide variance of execution times can be obeserved with (almost) all programming languages. With C for example, the mean execution times and their related standard deviations are located like this (on 2025-12-21):

```
$ sudo perf stat -r 20 ./random_streams_for_perf_stats_clang
...
          0.008794 +- 0.000737 seconds time elapsed  ( +-  8.38% )

$ sudo perf stat -r 20 ./random_streams_for_perf_stats_clang
...
          0.008113 +- 0.000286 seconds time elapsed  ( +-  3.53% )

$ sudo perf stat -r 20 ./random_streams_for_perf_stats_clang
...
          0.007992 +- 0.000103 seconds time elapsed  ( +-  1.29% )
$
```

So, I just took the best out of three _perf-stat_, Bash script or multitime runs in terms of their lowest mean value. You could call it a sloppy best out of 3 approach.

<br/>

#### Stopwatch in a programming language

Implementing a stopwatch in a new programming language is usually a learning experience and sometimes, in one or the other functional programming language, even a challenge like this in OCaml:

```
...
  let t10a = Mtime_clock.now_ns () in
  let t10b: int64 = Int64.div t10a 1_000_000L in
  let t10c: int = Int64.to_int t10b in
...
  let t11a = Mtime_clock.now_ns () in
  let t11b: int64 = Int64.div t11a 1_000_000L in
  let t11c: int = Int64.to_int t11b in
  let duration = t11c - t10c in
  Printf.printf "\nthis took %dms to run\n" duration;
  (* https://github.com/janestreet/core/blob/4e9e8cfb8d2e2016aef5f631a57ae9a936ba7b60/core/src/timezone.ml#L37 *)
...
```

So, I kept the old program versions to see how to read the operating system's monotonic clock.

<br/>

##_end
