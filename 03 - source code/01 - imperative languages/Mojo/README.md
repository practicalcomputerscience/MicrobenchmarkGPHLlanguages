# Mojo

https://mojolang.org/

> [!WARNING]
> Beware that Mojo is a language still under heavy development! (even as of December 2026)

I had a little and working Mojo program from October 2024 (which tapped into the _buffer_ package: https://docs.modular.com/mojo/stdlib/buffer/), which was no longer working with an upgraded Mojo version of March 2025!

2026-05-27: refactored for Mojo version >= 1.0.0

2026-12-19: refactored for Mojo version >= 1.3.0, including up-to-date installation and portability chapters. The executable from [random_streams_for_perf_stats.mojo](./random_streams_for_perf_stats.mojo) now runs substantially faster at around 12 milliseconds! (was around 22 ms before). You may have a look at [Library performance improvements](https://mojolang.org/releases/v1.3.0/#library-performance-improvements) in version 1.3.0 for example.

---

Table of contents:

- [Idea of Mojo](#idea-of-mojo)
- [Error handling when writing to files](#error-handling-when-writing-to-files)
- [Installation tips: Mojo as a Python package in a virtual Python environment](#installation-tips-mojo-as-a-pixi-package-in-a-virtual-pixi-environment)
- [Upgrading the Mojo version](#upgrading-the-mojo-version)
- [Regular expressions in Mojo](#regular-expressions-in-mojo)
- [Out of the box Mojo doesn't provide good portability](#out-of-the-box-mojo-doesnt-provide-good-portability)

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

## Installation tips: Mojo as a Pixi package in a virtual Pixi environment

Mojo executables usually depend on a couple of shared libraries, which are at best provided if Mojo is also installed on the target machine.

<br/>

Add-on, 2026-12-19, since things have really changed at Mojo in the last 1 1/2 years:

- in Linux, I recommend to start with installing the [Pixi shell](https://pixi.prefix.dev/latest/advanced/pixi_shell/) first: [Install Mojo](https://mojolang.org/install/)

```
$ curl -fsSL https://pixi.sh/install.sh | sh
...
$ source ~/.bashrc  # activate the pixi command
$ pixi --version
pixi 0.61.0
$ pixi init password_encryption -c https://conda.modular.com/max/ -c conda-forge  # make a Mojo project in a virtual Pixi environment
$ cd password_encryption  # a ~.toml config file should already be present in this Mojo project
$ pixi add mojo  # install the Mojo package
✔ Added mojo >=1.3.0,<2  # as of December 2026
$ pixi run mojo --version  # just a mojo version check
Mojo 1.3.0 (421b1046)
$ pixi shell  # change into a Pixi shell
# build the executable with switch --mcpu=x86-64-v3 for good portability (doesn't hurt execution speed here):
(password_encryption) <user>:~/scripts/Mojo/random_streams_for_perf_stats$ mojo build --mcpu=x86-64-v3 random_streams_for_perf_stats.mojo
...
(password_encryption) <user>:~/scripts/Mojo/random_streams_for_perf_stats$ exit  # leave the Pixi shell after project work
$
```

<br/>

Here's the relationship between Pixi and Python:

- Pixi can install both Conda and PyPI (Python Package Index) dependencies
- Pixi's PyPI integration uses [uv](https://docs.astral.sh/uv/)’s package-management technology

<br/>

#### Upgrading the Mojo version

In this still young programming language, a language upgrade may be advisable from time to time. Do this in the Pixi shell:

```
$ pixi shell  # change into a Pixi shell
... $ pixi upgrade  # do this only in a directory with an existing pixi.toml config file
...
  ~ C mojo            0.26.3.0.dev2026042305 release  ->  1.0.0b2.dev2026052706 release
  ~ C mojo-compiler   0.26.3.0.dev2026042305 release  ->  1.0.0b2.dev2026052706 release
  ~ C mojo-python     0.26.3.0.dev2026042305 release  ->  1.0.0b2.dev2026052706 release
... $ pixi run mojo --version
Mojo 1.0.0b2.dev2026052706 (83444c6d)
... $ exit  # leave the Pixi shell if you want
$
```

Beware that the content of the _**pixi.toml**_ configuration file of a Mojo project may put constraints on your upgrade path. So, you may first check and modify its content.

<br/>

#### Regular expressions in Mojo

As of 2026-05-28, it looks like that Mojo (still) hasn't implemented its own regular‑expression engine. So for now, only 3rd party libraries, including [Python's re library](https://docs.python.org/3/library/re.html), can be used, like for example:

- [mojo‑regex](https://github.com/msaelices/mojo-regex), or
- experimental [EmberRegex](https://github.com/bgreni/EmberRegex)

However, I've decided against using them to stay conservative here, and so I stick to this simple and proven string based solution:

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

#### Out of the box Mojo doesn't provide good portability

See for example the numerous shared libraries (_~.so_ files) for Mojo executable _random_bitstring_and_flexible_password_generator_, which are being stored in the hidden project directory
_./password_encryption/.pixi/envs/default/lib/_:

```
$ ldd ./random_bitstring_and_flexible_password_generator
	linux-vdso.so.1 (0x00007c5379d46000)
	libKGENCompilerRTShared.so => ~/scripts/Mojo/password_encryption/.pixi/envs/default/lib/libKGENCompilerRTShared.so (0x00007c5379bb8000)
	libc.so.6 => /lib/x86_64-linux-gnu/libc.so.6 (0x00007c5379800000)
	libm.so.6 => /lib/x86_64-linux-gnu/libm.so.6 (0x00007c5379ab4000)
	libstdc++.so.6 => ~/scripts/Mojo/password_encryption/.pixi/envs/default/lib/libstdc++.so.6 (0x00007c5379400000)
	libAsyncRTRuntimeGlobals.so => ~/scripts/Mojo/password_encryption/.pixi/envs/default/lib/libAsyncRTRuntimeGlobals.so (0x00007c5378800000)
	libMSupportGlobals.so => ~/scripts/Mojo/password_encryption/.pixi/envs/default/lib/libMSupportGlobals.so (0x00007c5379aad000)
	libLLVMSupport.so => ~/scripts/Mojo/password_encryption/.pixi/envs/default/lib/libLLVMSupport.so (0x00007c5378200000)
	libgcc_s.so.1 => ~/scripts/Mojo/password_encryption/.pixi/envs/default/lib/libgcc_s.so.1 (0x00007c5379a80000)
	/lib64/ld-linux-x86-64.so.2 (0x00007c5379d48000)
	libdl.so.2 => /lib/x86_64-linux-gnu/libdl.so.2 (0x00007c5379a79000)
$
```

However, Google AI was so friendly to make me a little script to pack everything together into one "shipping directory":

```
$ mkdir -p random_streams_for_perf_stats_dist/lib
$ cp random_streams_for_perf_stats random_streams_for_perf_stats_dist/
$ ldd random_streams_for_perf_stats_dist/random_streams_for_perf_stats \
 | awk '/=> \// {print $3}' | grep -vE '^/(lib|usr/lib)/' \
 | xargs -I '{}' cp -Lv '{}' random_streams_for_perf_stats_dist/lib/
...
# install if missing: sudo apt install patchelf
$ patchelf --set-rpath '$ORIGIN/lib' random_streams_for_perf_stats_dist/random_streams_for_perf_stats
$ ldd random_streams_for_perf_stats_dist/random_streams_for_perf_stats  # a little check before shipping
...
$
``` 

Now "shipping directory" _./random_streams_for_perf_stats_dist_ can be zipped and then more optimistically copied to another (modern) Linux system for execution.

<br/>

##_end
