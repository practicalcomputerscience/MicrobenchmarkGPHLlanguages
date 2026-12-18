# Rust

https://www.rust-lang.org/

---

Table of contents:

- [Installation tips](#installation-tips)
- [Static linking in Rust](#static-linking-in-rust)
- [Criticism of Rust](#criticism-of-rust)
- [Praise for Rust](#praise-for-rust)
- [Kani for program verification](#kani-for-program-verification)

<br/>

---

## Installation tips

I installed and shortly tested the Rust compiler version in Ubuntu 24 LTS like this:

```
$ curl --proto '=https' --tlsv1.2 -sSf https://sh.rustup.rs | sh  # download the Rust installer
...
$ source "$HOME/.cargo/env"  # activate the Rust environment in the current shell
$ rustc --version
rustc 1.92.0 (ded5c06cf 2025-12-08)
$
```

<br/>

## Static linking in Rust

Static linking in Rust is not too complicated.

At first, install target _x86_64-unknown-linux-musl_ in your project:

```
$ cd random_streams_for_perf_stats  # change into Rust project
$ rustup target add x86_64-unknown-linux-musl  # install this target
info: downloading component 'rust-std' for 'x86_64-unknown-linux-musl'
info: installing component 'rust-std' for 'x86_64-unknown-linux-musl'
 36.6 MiB /  36.6 MiB (100 %)  20.8 MiB/s in  1s
$ cargo build -r -v --target=x86_64-unknown-linux-musl
...
$ ldd ./target/x86_64-unknown-linux-musl/release/random_streams_for_perf_stats  # check dependencies
	statically linked
$ time ./target/x86_64-unknown-linux-musl/release/random_streams_for_perf_stats  # make a first exe speed check

generating a random bit stream...
Bit stream has been written to disk under name:  random_bitstring.bin
Byte stream has been written to disk under name: random_bitstring.byte

real	0m0.046s
...
$
```

46 milliseconds is a dud! (even at 31°C ambient temperature as of 2026-06-29!). Here's the established and dynamically linked version:

```
$ time ./target/release/random_streams_for_perf_stats

generating a random bit stream...
Bit stream has been written to disk under name:  random_bitstring.bin
Byte stream has been written to disk under name: random_bitstring.byte

real	0m0.010s
...
$
```

Both versions of executable _random_streams_for_perf_stats_ passed the portability test on a different target Linux system. The dynamically linked version doesn't depend on exotic shared objects:

```
$ ldd ./target/release/random_streams_for_perf_stats
	linux-vdso.so.1 (0x000077ff16804000)
	libc.so.6 => /lib/x86_64-linux-gnu/libc.so.6 (0x000077ff16400000)
	/lib64/ld-linux-x86-64.so.2 (0x000077ff16806000)
	libgcc_s.so.1 => /lib/x86_64-linux-gnu/libgcc_s.so.1 (0x000077ff16756000)
$
```

<br/>

## Criticism of Rust

Rust may not be well suitable for programming high-performance computer games, even though a couple of frameworks and engines exist:

**2024: Leaving Rust gamedev after 3 years**

https://loglog.games/blog/leaving-rust-gamedev/

<br/>

**2022: Minimalism in Programming Language Design**

https://pointersgonewild.com/2022/05/23/minimalism-in-programming-language-design/

> Both at the syntactic and semantic level, Rust is a very complex language. The syntax can get very verbose, and there's a lot to know, a lot of rules and unintuitive subtleties about what you can and can't do where. The learning curve is steep and the cognitive load is high.

<br/>

## Praise for Rust

**2026: Rewriting Bun in Rust**

https://bun.com/blog/bun-in-rust

> A large percentage of bugs from that list are use-after-free, double-free, and "forgot to free" in an error path. In safe Rust, these are compiler errors and RAII-like automatic cleanup with _Drop_.

RAII = Resource Acquisition Is Initialization

<br/>

## Kani for program verification

Add-on, 2026-12-18

Similar to good old [Spark](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/01%20-%20imperative%20languages/Ada#spark-for-deductive-formal-program-verification), also Rust has now a tool for program verification: [The Kani Rust Verifier](https://model-checking.github.io/kani/getting-started.html)

```
$ cargo install --locked kani-verifier
...
$ cargo kani setup
...
$ kani --version
Kani Rust Verifier 0.68.0 (standalone)
CBMC 6.11.0
$
```

Let's see naively how the "speed part" of the microbenchmark program is doing (with Kani default settings, and running on another system with newer version rustc 1.100.1 (20ddd0171 2026-11-25)):

```
$ cd ./random_streams_for_perf_stats  # run kani on the project, ..
$ cargo kani  # ..not the single source code file main.rs: https://model-checking.github.io/kani/usage.html
Kani Rust Verifier 0.68.0 (cargo plugin)
CBMC 6.11.0
   Compiling libc v0.2.191
   Compiling zerocopy v0.8.66
   Compiling getrandom v0.3.4
   Compiling cfg-if v1.0.5
warning: use of an unstable feature
...
Manual Harness Summary:
No proof harnesses (functions with #[kani::proof]) were found to verify.
$
```

The last line indicates that cargo compiled my project, but Kani did not verify anything, because my source code lacks things like these as shown in the official example:

```
// File: test.rs
#[kani::proof]
fn main() {
    assert!(1 == 2);
}
```

Actually, this is the end of this excursion, because working on source code file [random_streams_for_perf_stats.rs](./random_streams_for_perf_stats.rs) in a meaningful way would obviously mean to re-write it, something I won't do here.

So, it's a similar situation as with Ada and Spark:

> Since SPARK has additional aspects and does not support all Ada features, it's probably best practice to start a new project in SPARK, and not Ada, if using SPARK is anyway the final goal.

from [SPARK: No Dynamic Checks or Defensive Code](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/01%20-%20imperative%20languages/Ada#spark-no-dynamic-checks-or-defensive-code).

<br/>

##_end
