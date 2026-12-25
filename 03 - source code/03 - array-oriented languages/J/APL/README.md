2026-12-25: work in progress

<br/>

# APL - "A Programming Language"

https://aplwiki.com/

https://aplwiki.com/wiki/APL

https://aplwiki.com/wiki/GNU_APL

[A Programming Language](https://aplwiki.com/wiki/A_Programming_Language)

<br/>

While I did the transpilation from Java
([RandomStreamsForPerfStats.java](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/01%20-%20imperative%20languages/Java/RandomStreamsForPerfStats.java))
to J ([random_streams_for_perf_stats.ijs](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/03%20-%20array-oriented%20languages/J/random_streams_for_perf_stats.ijs))
still with conventional prompt coding with the help of "Big AI",
I gave local AI coding ([A little model benchmarking with the Strata-OpenCode combo](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/01%20-%20imperative%20languages/Tcl#a-little-model-benchmarking-with-the-strata-opencode-combo) (*)) another chance with a hot new model, that is [Muse Glimmer 1.5](https://dev.meta.ai/models/muse-glimmer), and local inference engine Strata.

To make it short: this worked surprisingly well! (on the same desktop machine (*) with Ubuntu 26 LTS, a NVIDIA RTX 5060 Ti gpu with 16 GB of VRAM (DDR7), 32 GB of system RAM (DDR5), and an Intel Core Ultra 7 270K PLUS cpu)

<br/>

I built the APL interpreter from sources with the aim to get some target machine optimizations for potentially faster APL code interpretation with **GNU APL**.
But first, I installed potentially missing prerequisites:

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

Then, I configured the language building with hopefully some effectful optimization flags like:

- _CXXFLAGS="-O3 -march=native"_ to speed up array operations, since the default is allegedly only _-g -O2_ according to Google AI
- _CORE_COUNT_WANTED=-3_ for OpenMP multicore vector acceleration; it adjusts the active core count dynamically inside APL, and starts at 1 core by default, so small scripts avoid thread-spawn overhead
- _ASSERT_LEVEL_WANTED=0_ disables internal _Assert()_ checks inside the interpreter's C++ hot paths (default is 1)

```
$ ./configure \
CXXFLAGS="-O3 -march=native" \
CORE_COUNT_WANTED=-3 \
ASSERT_LEVEL_WANTED=0 \
VALUE_CHECK_WANTED=no \
VALUE_HISTORY_WANTED=no
$ make -j$(nproc)  # compile
$ sudo make install
$ apl --version
BUILDTAG:
---------
    Project:        GNU APL
    Version / SVN:  2.0 / SVN: no-svnversion
    Build Date:     2026-12-25 22:43:39 CET
    Build OS:       Linux 7.0.0-56-generic x86_64
    config.status:  default ./configure options  ⍝ 'default' may be misleading; shows up always?!?
    Archive SVN:   no-svn
$
```

_no-svnversion_ means this APL version hasn't been done with GNU Savannah using Subversion.

You may check your complete configuration with command _$ apl --cfg_.

tbd

<br/>

##_end
