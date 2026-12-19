# Mojo

https://mojolang.org/

> [!WARNING]
> Beware that Mojo is a language still under heavy development!

I had a little and working Mojo program from October 2024 (which tapped into the _buffer_ package: https://docs.modular.com/mojo/stdlib/buffer/), which was no longer working with an upgraded Mojo version of March 2025!

2026-05-27: refactored for Mojo version >= 1.0.0: let's see how stable things have become...

2026-12-19: refactored for Mojo version 1.3.0, including an up-to-date installation guide: let's see how stable things have become...

---

Table of contents:

- [Idea of Mojo](#idea-of-mojo)
- [Error handling when writing to files](#error-handling-when-writing-to-files)
- [Mojo string builder](#mojo-string-builder)
- [Installation tips: Mojo as a Python package in a virtual Python environment](#tbd)
- [Upgrading the Mojo version](#upgrading-the-mojo-version)
- [Regular expressions in Mojo](#regular-expressions-in-mojo)

<br/>

---

## Idea of Mojo

Mojo originally started in 2023 to better support development efforts on their AI Engine than with traditional means:

> The AI Engine’s kernel generator generates hardware-specific optimized implementations of machine learning operators. Modular engineers initially wrote this code in MLIR directly but found it to be a productivity challenge.
> We decided things would be much more productive in a high-level language with Python-like usability and safety and predictability guarantees of systems programming languages like C and Rust. As such, Mojo was born to satisfy the needs of Modular’s internal development efforts on the AI Engine.

from: [How Mojo integrates with the AI Engine](https://www.modular.com/blog/whats-the-difference-between-the-ai-engine-and-mojo), July 11, 2023

MLIR = [Multi-Level Intermediate Representation Overview](https://mlir.llvm.org/)

<br/>

#### Error handling when writing to files

With version 1.0.0b2, the following behavior can no longer be observed by me, or stated differently: Mojo v.1.0.0 is now behaving like other programming languages. A code change here was not needed:

- the _write_ function of Mojo, when writing to files, works differently as far as I can tell from testing other programming languages so far:

```
    try:
      with open(file_bits_x, "w") as f:
          f.write(bits_x)
      print("Bit stream has been written to disk under name:", file_bits_x)
    except:
      print("could not write to file:", file_bits_x)
```

Even when the access permissions of target file named _file_bits_x_ have been set to "Read-Only", _f.write(bits_x)_ will create a new file with this name. In other words, an exception won't be triggered by this modification. Instead, set the access permissions of the whole directory to "Access Files". Normally, they are set to "Create and Delete Files". Now, testing Mojo's error handling should work as to be expected.

<br/>

## Mojo string builder

The unofficial _mojo-stringbuilder_ solution (https://github.com/maniartech/mojo-stringbuilder) doesn't work anymore in this fast changing language, which is a pitty because such a concept may push the program execution time down towards the execution time of the Rust program for example.

So, this Mojo program is just using plain string concatenation, which isn't so slow in this languages anyway.

<br/>

## Installation tips: Mojo as a Python package in a virtual Python environment

Same like [Swift](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/01%20-%20imperative%20languages/Swift#installation-tips),
the compiled program depends on one shared library (_libKGENCompilerRTShared_) at least, which is provided if Mojo is installed on the target machine. 

<br/>

Add-on, 2026-12-19, since things have really changed with Mojo in the last 1 1/2 years

In Linux, I recommend to start with installing the Pixi shell first: [Install Mojo](https://mojolang.org/install/)

```
$ curl -fsSL https://pixi.sh/install.sh | sh
...
$ source ~/.bashrc  # activate the pixi command
$ uv --version
uv 0.14.0 (x86_64-unknown-linux-gnu)
$ pixi init random_streams_for_perf_stats -c https://conda.modular.com/max/ -c conda-forge  # make a Mojo project in virtual Python environment
$ cd random_streams_for_perf_stats  # a ~.toml file should be present already in this Mojo project
$ pixi add mojo  # now install Mojo
✔ Added mojo >=1.3.0,<2  # as of December 2026
$ pixi run mojo --version  # just a version check
Mojo 1.3.0 (421b1046)
$ pixi shell  # now changing into a Pixi shell
(random_streams_for_perf_stats) <user>:~/scripts/Mojo/random_streams_for_perf_stats$ mojo build random_streams_for_perf_stats.mojo  # build the executable
$
```

<br/>

Here's the relationship of Pixi and Python:

- Pixi can install both Conda and PyPI (Python Package Index) dependencies
- Pixi's PyPI integration uses uv’s package-management technology

<br/>

#### Upgrading the Mojo version

In this still very young programming language, a language upgrade may be advisable from time to time. Do this in the Pixi shell:

```
$ pixi
$ pixi upgrade
...
  ~ C mojo            0.26.3.0.dev2026042305 release  ->  1.0.0b2.dev2026052706 release
  ~ C mojo-compiler   0.26.3.0.dev2026042305 release  ->  1.0.0b2.dev2026052706 release
  ~ C mojo-python     0.26.3.0.dev2026042305 release  ->  1.0.0b2.dev2026052706 release
$ pixi run mojo --version
Mojo 1.0.0b2.dev2026052706 (83444c6d)
$
```

<br/>

#### Regular expressions in Mojo

As of 2026-05-28, it looks like that Mojo (still) hasn't implemented its own regular‑expression engine. So for now, only 3rd party libraries, including [Python's re library](https://docs.python.org/3/library/re.html), can be used, like for example:

- [mojo‑regex](https://github.com/msaelices/mojo-regex), or
- experimental [EmberRegex](https://github.com/bgreni/EmberRegex)

However, and also after the [mojo-stringbuilder](#mojo-string-builder) experience, I've decided against using them, and still stick to this simple string based and proven solution:

```
    var char_set: String = ""
    if WITH_SPECIAL_CHARS == True:
        # add chars dec 33 .. dec 126:
        for i in range(33,127):
          char_set += chr(i)
    else:
        char_set = "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz"
```

<br/>

##_end
