2026-12-25: work in progress

<br/>

# APL - "A Programming Language"

https://aplwiki.com/

https://aplwiki.com/wiki/APL

https://aplwiki.com/wiki/GNU_APL

[A Programming Language](https://aplwiki.com/wiki/A_Programming_Language)

<br/>

While I did the transpilation from Java
([RandomStreamsForPerfStats.java](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/01%20-%20imperative%20languages/Java/RandomStreamsForPerfStats.java)) to J ([random_streams_for_perf_stats.ijs](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/03%20-%20array-oriented%20languages/J/random_streams_for_perf_stats.ijs)) still with conventional prompt coding with the help of "Big AI",
I gave local AI coding ([A little model benchmarking with the Strata-OpenCode combo](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/01%20-%20imperative%20languages/Tcl#a-little-model-benchmarking-with-the-strata-opencode-combo) (*)) another chance with a hot new model, that is [Muse Glimmer 1.5](https://dev.meta.ai/models/muse-glimmer), and again local inference engine Strata together with the OpenCode agent.

To make it short: this worked surprisingly well! (on the same desktop machine (*) with Ubuntu 26 LTS, a NVIDIA RTX 5060 Ti gpu with 16 GB of VRAM (DDR7), 32 GB of system RAM (DDR5), and an Intel Core Ultra 7 270K PLUS cpu)

<br/>

## Installation tips

I built the GNU APL interpreter from sources, and first, installed potentially missing prerequisites:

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

Then, I configured language building with some activated optimization flags, following Google AI suggestions, though this is not the real kicker, see below! (tbd) Compiling "optimized" was only shedding off about 12 milliseconds of execution time on the testing system according to my tests!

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

Run _$ make distclean_ to clean an old build to start all over again with another _$ ./configure ..._ command.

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

tbd

<br/>

## How to run APL script random_streams_for_perf_stats.apl "properly"

First, I think it's fair to demand to run the GNU APL scripts for the microbenchmark programs in a "script mode", and not like this, that is in a "non-script mode":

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
      ⍝ I shortened this here a lot!
      
      ∇ r ← main dummy
      
      ⊣main ''

generating a random bit stream...
Bit stream has been written to disk under name:  random_bitstring.bin
Byte stream has been written to disk under name: random_bitstring.byte      )OFF

Goodbye.
Session duration: 0.715698 seconds 
$
```

<br/>

tbd: the _--noSV_ switch together with the "script mode" switch _-s_ (or _--script_): _$ apl -s --noSV -f ./random_streams_for_perf_stats.apl_

<br/>

## On AI transpilations of the complete microbenchmark program in J

According to my experience, it's not a good idea to ask a local AI coding system, or one of the "Big AI" LLM's (with the coding agent of your choice),
to transpile the complete microbenchmark in J, <tbd>, into a (GNU) APL version.

The reason is simply this:

- J's low-level, user defined function [read_line], started as a transpilation of _the equivalent of Java's Scanner.nextLine()_ 
of Java program [RandomBitstringAndFlexiblePasswordGenerator.java](tbd) by OpenCode, OpenRouter and Meta's Muse Ember's 1.1 (when free), will then
probably also be transpiled in a low-level, user defined function, this time for GNU APL. Such a solution will work, but will also generate unnecessary code, because GNU APL has an inbuilt solution for it:

For this reason, and for a change, I started with very **[original Python version](tbd)** of the (complete) microbenchmark program, and used my now state-of-the-art local AI coding system, that is tbd.

<tbd>

<br/>

##_end
