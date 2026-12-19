# Inko

https://inko-lang.org/

https://github.com/inko-lang/inko

---

Table of contents:

- [Installation tips](#installation-tips)
- [LLVM's Polly loop optimizer](#llvms-polly-loop-optimizer)
- [Regular expressions in Inko](#regular-expressions-in-inko)
- [Progress at Inko](#progress-at-inko)

<br/>

---

## Installation tips

Things got much easier with Inko version 0.19.1 compared to the version that I used before in this language in the making, which was version 0.18.1.

I installed Inko version 0.22.0 like this (as of December 2026), leaning to chapter _**From source**_ and starting with the latest release tarball: https://docs.inko-lang.org/manual/latest/setup/installation/ (*)

Version numbers can be looked up from here (as of 2026-12-19): https://github.com/inko-lang/inko/tags, or in the [News](https://inko-lang.org/news/)

```
$ VER='0.22.0'
$ mkdir $VER
$ curl https://releases.inko-lang.org/$VER.tar.gz -o $VER.tar.gz
$ tar -C $VER -xf $VER.tar.gz
$ cd $VER
# this build job may terminate easily with an error if no suitable and complete version of LLVM, including development tools, can be found:
$ cargo build --release -v
...
$ make
...
$ sudo make install
...
$ inko --version
inko 0.22.0
$
```

This is the Rust version I've been using here ("Inko's native code compiler is written in Rust and uses LLVM as its backend." (*)):

```
$ rustc -V
rustc 1.92.0 (ded5c06cf 2025-12-08)
$
```

..and this the LLVM version:

```
$ llvm-config --version
21.1.8
$
```

<br/>

In a different, and somehow "clean" Ubuntu 26 LTS system, I installed LLVM version 21 like this from scratch (as of December 2026):

```
$ wget https://apt.llvm.org/llvm.sh
...
$ chmod +x llvm.sh
$ sudo ./llvm.sh 21  # installing LLVM version 21
...
$ llvm-config-21 --version  # use the version specific llvm-config command
21.1.8
# install version related and general development tools:
$ sudo apt-get install clang-21 llvm-21-dev libclang-common-21-dev libclang-21-dev libpolly-21-dev libzstd-dev
...
$
```

At this point, you should be able to continue with command _$ cargo build --release -v_, see from above.

In case of LLVM related troubles, you may also have a view at [LLVM compiler infrastructure](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/25%20-%20LLVM%20compiler%20infrastructure#llvm-compiler-infrastructure).

<br/>

### LLVM's Polly loop optimizer

When running command _$ cargo build --release -v_, it may happen that LLVM's Polly loop optimizer is missing:

```
$ cargo build --release -v
...
error: could not find native static library `Polly`, perhaps an -L flag is missing?
...
$
```

You can install the missing Polly library for the targeted LLVM version like this (in Ubuntu), here for LLVM version 21 or example:

```
$ sudo apt install libpolly-21-dev libclang-common-21-dev
...
$
```

> [!IMPORTANT]
> Essential before you restart the build: reset the Rust build which went wrong before!

```
$ cargo clean  # clear the cargo cache
     Removed 723 files, 219.0MiB total
$ cargo build --release -v  # restart the build
   Compiling libc v0.2.185
   Compiling cfg-if v1.0.4
   Compiling find-msvc-tools v0.1.9
...
   Compiling ureq v3.3.0
   Compiling inko v0.20.0 (~/scripts/Inko/0.20.0/inko)
    Finished `release` profile [optimized] target(s) in 8.21s
$
```

Now you should be able to restart the compilation of Inko from its sources (as shown above):

```
$ make
...
$ sudo make install
...
$ inko --version
inko 0.22.0
$
```

Voilà!

<br/>

Alternatively, and specifically in case of an existing and older Inko version, you may start with the ivm **first**, [The cross-platform Inko version manager](https://codeberg.org/inko-lang/ivm).

However, I was not able to use this tool successfully. I guess the reason is that I always installed the _inko_ compiler as root user: _$ sudo make install_, and when just installing the _ivm_ it apparently lacks root rights.

<br/>

I case of severe installation troubles, have a view on versions of this directory and file respectively:

- _/usr/lib/inko/_
- _/usr/bin/inko_

<br/>

#### Regular expressions in Inko

At the moment, Inko doesn't support natively regular expressions. There has been package: [Inko Regex](https://github.com/dusty-phillips/inko-regex/tree/main#inko-regex), which is also listed here (as of 2026-06-06): https://inko-lang.org/packages/

However, and at least with Inko version 0.20.0, I can't compile source code file [regex.inko](https://github.com/dusty-phillips/inko-regex/blob/main/src/regex.inko):

```
$ inko build regex.inko 
regex.inko:1:18 error(invalid-syntax): expected an identifier or keyword
$
```

Well, the _Inko Regex_ package hasn't been updated for 3 years now.

So, I will leave current program [random_bitstring_and_flexible_password_generator.inko](./random_bitstring_and_flexible_password_generator.inko) as it is now, and won't refactor it for using regular expressions.

<br/>

#### Progress at Inko

Inko apparently made real progress over the last 1 1/2 years:

```
$ time ./random_streams_for_perf_stats_v0.19.1

generating a random bit stream...
Bit stream has been written to disk under name:  random_bitstring.bin
Byte stream has been written to disk under name: random_bitstring.byte

real	0m0.079s
user	0m0.081s
sys	0m0.004s
$ time ./random_streams_for_perf_stats_v0.22.0

generating a random bit stream...
Bit stream has been written to disk under name:  random_bitstring.bin
Byte stream has been written to disk under name: random_bitstring.byte

real	0m0.060s
user	0m0.055s
sys	0m0.094s
$
```

So, I'm now officially listing Inko in version 0.22.0 (as of December 2026).

<br/>

##_end
