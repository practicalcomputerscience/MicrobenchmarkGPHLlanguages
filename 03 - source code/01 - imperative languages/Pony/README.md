2026-12-15: work in progress

tbd: toc

</br>

# Pony

https://www.ponylang.io/

https://github.com/ponylang/ponyc

---

Table of contents:

- [Pony, or how to master a difficult programming language in the age of _agentic coding_](#pony-or-how-to-master-a-difficult-programming-language-in-the-age-of-agentic-coding)
- [Installation tips](#installation-tips)
- [Reading user input from the keyboard into a string in Pony](#reading-user-input-from-the-keyboard-into-a-string-in-pony)

</br>

---

## Pony, or how to master a difficult programming language in the age of _agentic coding_

At first, that was in May 2025, I had to give up further development of the microbenchmark program in Pony,
because I was not able to implement the user dialog as mentioned here: [Reading user input from the keyboard into a string.](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main#reading-user-input-from-the-keyboard-into-a-string)

I was not able to properly read a user input as a string (in the end) from the keyboard, even after having invested a decent amount of time with searching it's open source code and it's examples.
Back then, it was the only language I had to give up for maybe my own deficits.

But computer programming has dramatically changed since then. AI coding agents are now all around, and some of the "Big AI" corporations allow access to their hyperscaler models even for free to some extent!

At another little side-project I discovered Meta's [Muse Ember 1.1: Pushing the Intelligence-Efficiency Frontier](https://research.meta.ai/blog/muse-ember-1-1),
and was impressed by its capabilities (though for a much smaller program, then in fringe language [Goose](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/01%20-%20imperative%20languages/Goose#goose)).

So, I just took the [C++ sources](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/01%20-%20imperative%20languages/C%2B%2B/random_bitstring_and_flexible_password_generator.cpp) of the microbenchmark program, and with the help of [OpenCode](https://opencode.ai/) and [OpenRouter](https://openrouter.ai/) (with an account there),
I tried my luck with Muse Ember 1.1.

I took C++, and not the usual [Groovy sources](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/01%20-%20imperative%20languages/Groovy/random_bitstring_and_flexible_password_generator.groovy) as a source language, because of Pony's history:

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

Then I did some fine-tuning, also to make the source code more idiomatic (from my point of view), though the initially built executable worked correctly if a Pony installation was present on the target system.

So, compile with _$ ponyc --cpu x86-64-v3_ for a wider range of modern cpu's. Using this compiler switch doesn't hurt execution speed according to my (little) tests.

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

However, the usual way is to follow official instruction from [Installing Pony](https://github.com/ponylang/ponyc/blob/main/INSTALL.md).

</br>

By the way: expect some higher compilation times of your source code (even without the _--fat-lto_ optimization switch, which doesn't have an effect here according to my tests);
with [random_bitstring_and_flexible_password_generator.pony](./random_bitstring_and_flexible_password_generator.pony) it's about 10 seconds on my testing system.

</br>

## Reading user input from the keyboard into a string in Pony

tbd

</br>

When doing execution time measurements, I noticed great variance between all three batches with command: _sudo perf stat -r 20 ./random_streams_for_perf_stats_

Result for the mean execution time could be for example 92, 76 and 88 milliseconds.

</br>

### Pony is a bit on the slower side of compiled languages

Pony has a bigger runtime, including garbage collection, which makes one executable run to last about 76 milliseconds, even after some experimentation, including playing with [Runtime Options](https://www.ponylang.io/use/compiler/runtime-options/?h=runtime#runtime-options).

See for example at [Pony’s Design Philosophy](https://www.ponylang.io/#ponys-design-philosophy):

> Correctness comes first. Incorrectness is simply not allowed. It’s pointless to get stuff done if you can’t guarantee the result is correct.
>
> Performance is second. Runtime speed is more important than everything except correctness.

</br>

### The development of Pony has been influence by Rust

There are a couple of references to [Rust](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/01%20-%20imperative%20languages/Rust#rust) in Pony's official documentation:

> Occasionally, someone looking at Pony for the first time will be coming from a Rust background and wonder how the two languages compare. Thankfully, we have a few existing resources!

from [Community Resource Highlight](https://www.ponylang.io/blog/2023/12/last-week-in-pony---december-17-2023/?h=rust#community-resource-highlight), December 17, 2023

</br>

##_end
