2026-02-03: work in progress

tbd: adding/to-do:

- PureScript, a **pure** functional programming language that transpiles to JavaScript: https://www.purescript.org/ --> do this only after a Haskell implementation
- a "core web programming execution speeds diagram" with only: 
  - TypeScript / node.js;0,065;0,001;2026-01-31
  - TypeScript / Deno run;0,045;0,001;2026-02-11
  - TypeScript / Bun run;0,023;0,001;2026-02-11
  - JavaScript / node.js;0,042;0,001;2026-01-31
  - ReScript to JS / node.js;0,045;0,002;2026-02-03
  - CoffeeScript to JS / node.js;0,040;0,002;2026-02-15
  - AssemblyScript on Wasmtime;0,028;0,001;2026-05-02
  - PureScript --> compiles to readable JavaScript --> Bun????

<br/>

- JS = JavaScript
- TS = TypeScript
- npm = package manager for [Node.js](https://nodejs.org/en): https://www.npmjs.com/package/npm

<br/>

# From "back-end" to "front-end" programming languages, and back

Table of contents:

- [Idea of this page](#idea-of-this-page)
- [Node.js](#nodejs)
- [TypeScript and JavaScript](#typescript-and-javascript)
- [Why is the TypeScript variant slower than the equivalent JavaScript variant?](#why-is-the-typescript-variant-slower-than-the-equivalent-javascript-variant)
- [The WebAssembly (Wasm) virtual machine](#the-webassembly-wasm-virtual-machine)
- [The Wasmtime runtime](#the-wasmtime-runtime)
- [Ahead-of-time (AOT) compiling with Wasmtime](#ahead-of-time-aot-compiling-with-wasmtime)
- [ReScript: OCaml's JavaScript](#rescript-ocamls-javascript)
- [CoffeeScript](#coffeescript)
- [AssemblyScript](#assemblyscript)
- [JS++](#js)
- [Complete execution speeds diagram](#complete-execution-speeds-diagram)
- [Transpiling from TypeScript into JavaScript with TypeScript compiler tsc](#transpiling-from-typescript-into-javascript-with-typescript-compiler-tsc)

<br/>

---

## Idea of this page

Originally, this page was only meant to show some quick implementations of the "speed part" of the microbenchmark program to be executed on [node.js](https://nodejs.org/en).
"Web programming" was not even on my long list of programming languages. However, this has changed then for two reasons:

- the transpilation from Standard ML to JavaScript with [LunarML](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/02%20-%20functional%20languages/Standard%20ML#transpiling-from-standard-ml-to-lua-and-javascript-with-lunarml), resulting in a monster file, which contains ES (ECMAScript) modules (~.mjs): [random_streams_for_perf_stats.mjs](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/02%20-%20functional%20languages/Standard%20ML/random_streams_for_perf_stats.mjs), and
- my [Groovy](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/01%20-%20imperative%20languages/Groovy#groovy) implementation, with Groovy often being described as a "scripting language for the Java Virtual Machine", and which "can largely be viewed as a superset of Java": [Introducing Groovy](https://www.oracle.com/technical-resources/articles/java/groovy.html)

<br/>

From that point on, it was only a small step to transpile Groovy program [random_streams_for_perf_stats.groovy](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/01%20-%20imperative%20languages/Groovy/random_streams_for_perf_stats.groovy), which is here type annotated for speedy, static compilation,
with the help of Duck.ai:

- first, into [TypeScript](./random_streams_for_perf_stats.ts) with its **unsound** type system, and
- then from there into [JavaScript](./random_streams_for_perf_stats.js) with its **unsound** type system, again with Duck.ai, because the [tsc compiler](https://manpages.debian.org/testing/node-typescript/tsc.1.en.html), here in version 5.9.3, tumbled over warnings at first; see below at [Transpiling from TypeScript into JavaScript with TypeScript compiler tsc](#transpiling-from-typescript-into-javascript-with-typescript-compiler-tsc).
- however, Big AI driven efforts to transpile (from Groovy) into [ReScript](./random-streams-for-perf-stats.res) have then been only a slow affair with ReScripts's **sound** type system:

[Everyday TypeScript: Type Soundness](https://www.executeprogram.com/courses/everyday-typescript/lessons/type-soundness)

- the same was true when trying to transpile TypeScript into JS++. I did that transpilation mostly manually.

<br/>

From the "old school combo" JavaScript and node.js, it was then again only a minor step into **WebAssembly**, and from there another, albeit bigger, step into **Wasmtime**.

With WebAssembly and specifically Wasmtime, where source code has a good chance to no longer "meet" some JavaScript code, the line between "back-end" and "front-end" programming languages
has even become more blurry in the last couple of years.

With the release of node.js (which natively runs JavaScript and WebAssembly on the [V8 engine](https://v8.dev/)) in 2009, JavaScript also became a back-end programming language: [The Origins of JavaScript: How It Became the Backbone of the Internet](https://medium.com/@Abhishek-Tiwari/the-origins-of-javascript-how-it-became-the-backbone-of-the-internet-2755b1efab1e)

By the way: The "V8 engine" is a stack-based virtual machine, processing bytecode: [Understanding V8’s Bytecode](https://medium.com/dailyjs/understanding-v8s-bytecode-317d46c94775)

<br/>

### Node.js

Sources on GitHub: https://github.com/nodejs/node

As of October 2026, with Deno joining Cloudflare and Bun having joined Anthropic, this question for me popped up: who is backing node.js nowadays? --> it's (still) the [OpenJS Foundation](https://openjsf.org/).

<br/>

## TypeScript and JavaScript

https://www.typescriptlang.org/

JavaScript is a "a dynamic just-in-time compiled language": https://www.assemblyscript.org/introduction.html#frequently-asked-questions

<br/>

The TypeScript script should work out of the box for node.js version 22.21.0 or higher (_$ node -v_). Node.js version 18.19.1, coming as default with Ubuntu 24 LTS for example, is too old for it.

In Linux you can upgrade the node.js version with the nvm command, that's the **Node Version Manager**, which allows a node.js installation per Linux user, like this and see from here: https://linux.how2shout.com/how-to-install-nvm-on-ubuntu-24-04-or-22-04-linux/:

```
$ sudo apt install curl build-essential libssl-dev -y
...
$ curl -o- https://raw.githubusercontent.com/nvm-sh/nvm/master/install.sh | bash
...
$ source ~/.bashrc  # re-activate your Bash shell configuration
$ nvm --version  # check nvm version
0.40.4
$ nvm install --lts  # install latest long term support version of node.js
...
$ nvm ls  # check all locally available versions, including the default version
...
$ node -v
v24.13.0  # this version is pretty modern (though, I'm still using v.22.21.0 for official benchmarking)
$ node ./random_streams_for_perf_stats.ts

generating a random bit stream...
Bit stream has been written to disk under name:  random_bitstring.bin
Byte stream has been written to disk under name: random_bitstring.byte
(node:9739) [MODULE_TYPELESS_PACKAGE_JSON] Warning: Module type of file:~/scripts/TypeScript/random_streams_for_perf_stats.ts is not specified and it doesn't parse as CommonJS.
Reparsing as ES module because module syntax was detected. This incurs a performance overhead.
To eliminate this warning, add "type": "module" to ~/scripts/TypeScript/package.json.
(Use `node --trace-warnings ...` to show where the warning was created)
$
```

I did exactly this to get rid off above warning message and modified my _package.json_ configuration file in the same directory to this (after I just upgraded my TypeScript version to 7.0.2
with command _$ npm install typescript_ on 2026-09-24):

```
{
  "type": "module",
  "dependencies": {
    "typescript": "^7.0.2"
  }
}
```

Then I repeated the program run:

```
$ node ./random_streams_for_perf_stats.ts

generating a random bit stream...
Bit stream has been written to disk under name:  random_bitstring.bin
Byte stream has been written to disk under name: random_bitstring.byte
$
```

Voilà!

I think this is the easiest way before getting into another version hell to make this little TypeScript script running in older node.js environments.

<br/>

This leaves this question to me: 

## Why is the TypeScript variant slower than the equivalent JavaScript variant?

![plot](./mean_stddev_err_whiskers%20--%20web%20programming,%20JS+TS.png)

My guess is that transpiling from TypeScript code into JavaScript code, even though with the transpiler being re-written in [Go](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/60%20-%20the%20future%20of%20transpiling#microsofts-efforts-with-transpilation) in 2026, comes with an overhead, which takes more time to process - even with this little example apparently.

By the way: you can switch to a specific node.js version like this:

```
$ nvm use 22.21.0
Now using node v22.21.0 (npm v10.9.4)
$ node -v
22.21.0
$
```

I checked both script versions with node.js versions 22.21.0, 24.13.0 and 25.5.0. Program execution times are about the same:

- JavaScript, mean in milliseconds (one batch with 20 runs): 42, 39, 41
- TypeScript, mean in milliseconds (one batch with 20 runs): 64, 64, 66

<br/>

Otherwise this should hold:

> While TypeScript introduces an additional compilation step, its impact on runtime performance is negligible, as both TypeScript and JavaScript execute similarly in modern engines.

from: Performance Benchmarking: TypeScript vs. JavaScript in Modern Web Development, Juliana George, Date: 03/20: https://www.researchgate.net/publication/389555848_Performance_Benchmarking_TypeScript_vs_JavaScript_in_Modern_Web_Development

<br/>

## The WebAssembly (Wasm) virtual machine

There's another (cheap) possibility to run the microbenchmark program on node.js, and that is compiling it into a WebAssembly binary file (~.wasm), which is then being called from a machine generated JavaScript file: [Node.js with WebAssembly](https://nodejs.org/en/learn/getting-started/nodejs-with-webassembly)

I took the [C version](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/01%20-%20imperative%20languages/C/random_streams_for_perf_stats.c) of the microbenchmark program ("speed part" only) **unchanged**, and compiled it to a WebAssembly binary file with the help of the [Emscripten](https://emscripten.org/) compiler toolchain, which is using the LLVM compiler infrastructure.

The Emscripten compiler is being called from the emcc (Emscripten Compiler Frontend), and "is effectively a drop-in replacement for a standard compiler like gcc or clang": [Emscripten Compiler Frontend (emcc)](https://emscripten.org/docs/tools_reference/emcc.html)

For convenience, I installed the Emscripten compiler with the Homebrew package manager (again):

```
$ brew install emscripten
...
$ emcc -v
emcc (Emscripten gcc/clang-like replacement + linker emulating GNU ld) 4.0.24-git
clang version 23.0.0git
Target: wasm32-unknown-emscripten
Thread model: posix
InstalledDir: /home/linuxbrew/.linuxbrew/Cellar/emscripten/5.0.0/libexec/llvm/bin
$
```

You may have a view at the [Emscripten Compiler Settings](https://emscripten.org/docs/tools_reference/settings_reference.html).

One of the settings is essential here according to my experiments, that is _-s STACK_SIZE=2048000_ (for example) to have a big enough stack size.

<br/>

Then, in the _~/.bashrc_ configuration file I commented out any possible paths to programs that have been installed with Homebrew, because they may block nvm (see above) from being found in your paths:

```
# eval "$(/home/linuxbrew/.linuxbrew/bin/brew shellenv)"
```

At this point, you may have to **re-start** the Bash shell to make the changed configuration becoming fully effective.

Now, emcc is not visible anymore, but I will call it with an absolute path (see below).

<br/>

With source code file [random_streams_for_perf_stats.c](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/01%20-%20imperative%20languages/C/random_streams_for_perf_stats.c) being located in a WebAssembly working directory, it can now be compiled like this, including clang compiler optimization switch _-O3_:

```
$ /home/linuxbrew/.linuxbrew/bin/emcc -O3 random_streams_for_perf_stats.c -s WASM=1 \
-o random_streams_for_perf_stats_wasm.js -s STACK_SIZE=2048000
...
$
```

This command has hopefully created two files:

- _random_streams_for_perf_stats_wasm.js_, and
- _random_streams_for_perf_stats_wasm.wasm_

(output file name _random_streams_for_perf_stats_wasm.js_ was just chosen here to not mix it with the native JavaScript microbenchmark program _random_streams_for_perf_stats.js_, see above)

Now, we can run this WebAssembly binary file, which is being called from the generated JavaScript file, which serves as the "glue" code:

```
$ node ./random_streams_for_perf_stats_wasm.js

generating a random bit stream...
Bit stream has been written to disk under name:  random_bitstring.bin
Byte stream has been written to disk under name: random_bitstring.byte
$ 
```

As seen in the diagram above, a compilation to a WebAssembly binary file can make a speedier program, but with an execution time of around 30 milliseconds it's not a quantum leap into the league of super-fast programming languages with this microbenchmark program.

A reason for this may be the fact that by default WebAssembly binary files are not ahead-of-time (AOT) compiled; see **Wasmtime** for compiling to "compiled wasm" (~.cwasm) files: https://docs.wasmtime.dev/cli-options.html#compile

<br/>

A WebAssembly binary file can also be compiled from other sources, like:

- C++, also with the emscripten compiler, or
- [Rust](https://rust-lang.org/what/wasm/), or
- [AssemblyScript](#assemblyscript)

<br/>

Actually, the "WebAssembly binary file" does not represent native, binary machine code (like compiled from C source code for example). It is a standardized bytecode format, which is being
executed on a stack-based virtual machine inside a web browser or a runtime environment like node.js: https://webassembly.org/

Though, WebAssembly apparently seems to avoid terms "bytecode" and "virtual machine", see for example at pages [Overview](https://webassembly.github.io/spec/core/intro/overview.html) and [Conventions](https://webassembly.github.io/spec/core/binary/conventions.html). This is apparently the same behavior as in the official documentation of Google's V8 engine: https://v8.dev/

<br/>

## The Wasmtime runtime

Since I mentioned [Wasmtime](https://wasmtime.dev/) above, this question emerged after some experimentation:

> Can this microbenchmark program be compiled into a WebAssembly binary file, which can then be executed in the Wasmtime runtime?

Yes!

But it took me a while to find a solution, and not with the emcc (Emscripten Compiler Frontend), but with LLVM's clang compiler directly and - again - a little source code change in the original C program.

<br/>

Here's a guide for compiling and running the speed part of the microbenchmark program in its adapted C version with Wasmtime:

First, make sure that the Homebrew installed programs and environments are available again (see above):

```
$ clang -v  # make sure that LLVM's clang compiler is accessible
Homebrew clang version 21.1.8
...
$
```

In the [modified C program](./random_streams_for_perf_stats_wasmtime.c) I had to use user-defined function _integer_to_bin_string()_ for the conversion of the random integer numbers into their binary representation as a string, same like in the [Checked C version](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/eb055d399cdd454982c7cb4b93c65c6e2e18f4ea/03%20-%20source%20code/01%20-%20imperative%20languages/C/random_streams_for_perf_stats.checked_c.c#L62).

It looks like that this funtionality, that is the notorious format specifier _"%016b"_, is not yet implemented in the WASI libc implementation for WebAssembly: https://github.com/WebAssembly/wasi-libc

```
    ...
    // sprintf(bits_x_str, "%016b", x[i]);  // this is not working (yet) for Wasmtime!
    ...
    integer_to_bin_string(x[i], bits_x_str);  // fixed version from random_streams_for_perf_stats.checked_c.c
    ...
```

<br/>

WASI = WebAssembly System Interface, a group of standards-track API specifications for software compiled to the WebAssembly standard: https://wasi.dev/

<br/>

Then install, or update, Wasmtime, WASI C-header files for LLVM and WASI runtimes for LLVM like this:

```
$ curl https://wasmtime.dev/install.sh -sSf | bash  # use this command also to update to the latest stable release
...
$ wasmtime -V  # just check version
wasmtime 41.0.1 (c30fce86b 2026-01-26)
$ brew install wasi-libc  # install WASI C-header files for LLVM
...
$ brew install wasi-runtimes  # install WASI runtimes for LLVM
...
$
```

With hopefully all pre-requisites being fulfilled by now, program [random_streams_for_perf_stats_wasmtime.c](./random_streams_for_perf_stats_wasmtime.c) is to be compiled into a WebAssembly binary file, here called _random_streams_for_perf_stats.wasm_:

```
$ clang -O3 --target=wasm32-wasi random_streams_for_perf_stats_wasmtime.c \
-o random_streams_for_perf_stats.wasm \
-Wl,--export=main -Wl,-z,stack-size=2048000
$
```

This resulting WebAssembly file can then be executed like this:

```
$ wasmtime --dir=. ./random_streams_for_perf_stats.wasm
```

..which brings down the execution time to around 11 milliseconds!

I discovered the essential _--dir=._ parameter in this page: [Executing in Wasmtime](https://github.com/bytecodealliance/wasmtime/blob/main/docs/WASI-tutorial.md#executing-in-wasmtime). It grants directory permissions to the guest environment, that is the current directory here.

<br/>

## Ahead-of-time (AOT) compiling with Wasmtime

Here I'm coming back to Wasmtime's capability of AOT compilation: https://docs.wasmtime.dev/cli-options.html#compile

With the wasm file, which has been just created with the clang compiler above, but not with the emcc compiled version, it is possible to AOT compile it into a ~.cwasm file, which can then be executed:

```
$ wasmtime compile random_streams_for_perf_stats.wasm  # this wasm file was compiled with clang
$ time wasmtime --allow-precompiled --dir=. ./random_streams_for_perf_stats.cwasm

generating a random bit stream...
Bit stream has been written to disk under name:  random_bitstring.bin
Byte stream has been written to disk under name: random_bitstring.byte

real	0m0.011s
...
$ 
```

So, these two commands, based on the same original C code, tally the same execution times:

```
$ time wasmtime --dir=. ./random_streams_for_perf_stats.wasm
$ time wasmtime --allow-precompiled --dir=. ./random_streams_for_perf_stats.cwasm
```

<br/>

## ReScript: OCaml's JavaScript

https://rescript-lang.org

There's another web programming language next to staple languages JavaScript and TypeScript, and that is ReScript, or like I call it: "OCaml's JavaScript" (though, the [OCaml](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/02%20-%20functional%20languages/OCaml#ocaml) traces are slowly vanashing from ReScript: Nov 25, 2025: [Announcing ReScript 12](https://rescript-lang.org/blog/release-12-0-0/))

Following [Installation](https://rescript-lang.org/docs/manual/installation), I created a ReScript project for the speed part of the microbenchmark program with the npm (package manager for [Node.js](https://nodejs.org/en/learn/getting-started/an-introduction-to-the-npm-package-manager)) like this:

```
$ npm create rescript-app@latest
```

Now enter these three project parameters for example:

- name of ReScript project: random-streams-for-perf-stats
- template: Basic
- ReScript version: 12.1.0

Then do: _$ cd random-streams-for-perf-stats_

Copy source code [random-streams-for-perf-stats.res](./random-streams-for-perf-stats.res) to directory _./random-streams-for-perf-stats/src_

Delete example file  _./random-streams-for-perf-stats/src/Demo.res_, and finally generate a JavaScript file with command: _$ npm run res:build_

The generated JavaScript file named _random-streams-for-perf.res.mjs_ can then be executed like this as usual:

```
$ node ./src/random-streams-for-perf.res.mjs

generating a random bit stream...
Bit stream has been written to disk under name:  random_bitstring.bin
Byte stream has been written to disk under name: random_bitstring.byte
$ 
```

<br/>

From my point of view, there's (still) one substantial weak point with this otherwise fine and statically-typed web programming language:

> [!NOTE]
> ReScript does not have official bindings for node.js!

There's a community-driven library called [rescript-nodejs](https://github.com/TheSpyder/rescript-nodejs#rescript-nodejs) for related tasks (which I haven't used in my implementation).

Here's a cookbook for this issue: [ReScript Bindings Cookbook](https://github.com/rescriptbr/rescript-bindings-cookbook?tab=readme-ov-file#rescript-bindings-cookbook):

> Writing ReScript bindings can be somewhere between an art and a science, taking some learning investment into both the JavaScript and ReScript type systems to get a proper feel for it.

I may add: initially, my biggest problem with writing bindings for node.js in my ReScript program was to find out:

- what is a JavaScript resource, and
- what is a ReScript resource, and
- what is actually a node.js resource?

"fs" for "file system" in [JavaScript](./random_streams_for_perf_stats.js) (_const fs = require('fs');_) is actually a node.js resource and can be handled like this for example in ReScript (there are other possibilities):

```
...
@module("fs")  // this is a resource of node.js!
external writeFileSync: (string, string) => unit = "writeFileSync"
...
module Random_streams_for_perf_stats = {  // 2025-02-15
  let main = () => {
    ...
    try {
      writeFileSync(file_bits_x, bits_x_str_total)
      Console.log("Bit stream has been written to disk under name:  " + file_bits_x)
    } catch {
      | JsExn(obj) =>
        // Use JsExn.message(obj) to safely handle the 'unknown' type
        switch JsExn.message(obj) {
          | Some(msg) => Console.log("could not write to file: " + file_bits_x + " -- " + msg)
          | None      => Console.log("Caught a JS error with no message")
        }
      | _ => Console.log("Caught a non-JS error")
    }
    ...
  }
}
...
```

Function, or _method_, _writeFileSync_ can thus be looked up from node.js: [Writing a file synchronously](https://nodejs.org/en/learn/manipulating-files/writing-files-with-nodejs#writing-a-file-synchronously)

<br/>

[External (Bind to Any JS Library)](https://rescript-lang.org/docs/manual/external/) 

> external is the primary ReScript feature for bringing in and using JavaScript values.
>
> external is like a let binding, but:
> - The right side of = isn't a value; it's the name of the JS value you're referring to.
> - The type for the binding is mandatory, since we need to know what the type of that JS value is.
> - Can only exist at the top level of a file or module.

<br/>

Handling JavaScript exceptions in ReScript (_JsExn(obj)_) is a ReScript resource: [JsExn](https://rescript-lang.org/docs/manual/api/stdlib/jsexn)

> Provide utilities for dealing with JS exceptions. JS exceptions can be of any type, even though they should be of type Error of one of its subclasses.

<br/>

Otherwise, ReScript is the result of a merger of "BuckleScript" and "Reason" in 2020: [BuckleScript & Reason Rebranding](https://rescript-lang.org/blog/bucklescript-is-rebranding/)

So, when you see "bs" in this environment, it may be the short form of BuckleScript.

<br/>

## CoffeeScript

CoffeeScript, in [version 2](https://coffeescript.org/#coffeescript-2) since 2017, is a viable alternative to TypeScript (and JavaScript)
with its "pythonic", [clean syntax ](https://coffeescript.org/announcing-coffeescript-2/) from my point of view:

 - the functional approach in TypeScript (and JavaScript) with its lambda functions, that are anonymous functions, in the "fat arrow notation" ("=>") for node.js resources increases the level of verbosity compared to CoffeeScript

Background: node.js heavily relies on asynchronous programming ([Asynchronous Programming in NodeJS](https://www.geeksforgeeks.org/node-js/asynchronous-patterns-in-node-js/)), to which functional programming is a safe and efficient fit:

- [Mastering Functional Programming: A Guide To Asynchronous Data Handling](https://peerdh.com/blogs/programming-insights/mastering-functional-programming-a-guide-to-asynchronous-data-handling)
- [How Functional Programming Helps With Asynchronous And Parallel Code](https://hamidmosalla.com/2018/05/09/how-functional-programming-helps-with-asynchronous-and-parallel-code/)

<br/>

[TypeScript](./random_bitstring_and_flexible_password_generator.ts) implementation of the first question to the user (as of 2026-06-18):

```
        let N_CHAR = 12;
        let answer = false;

        const rl = readline.createInterface({
            input: process.stdin,
            output: process.stdout
        });

        function is_all_digits(s: string): number | null {
            if (/^\d+$/.test(s)) return Number(s);
            return null; // reject "8.0", "8.", " 8", "8e0", etc.
        }

        const askPasswordLength = () => {
            rl.question(`\nPassword of ${N_CHAR} printable chars OK? 'y' or another integer number >= 8: `, (answerStr) => {
                if (answerStr === 'y') {
                    answer = true;
                    askSpecialCharsUsage();
                } else {
                    const N_CHAR_ = is_all_digits(answerStr);  // 2026-06-17: the strict test

                    if (N_CHAR_ !== null && Number(answerStr) >= 8) {
                        N_CHAR = Number(answerStr);
                        askSpecialCharsUsage();

                    } else {
                        console.log("enter an integer number >= 8 or 'y'");
                        askPasswordLength();
                    }
                }
            });
        };
```

[CoffeeScript](./random_bitstring_and_flexible_password_generator.coffee) implementation of the first question to the user  (as of 2026-06-18):

```
    N_CHAR = 12
    answer = false

    rl = readline.createInterface
      input: process.stdin
      output: process.stdout

    ask = (q) ->
      new Promise (resolve) ->
        rl.question q, (ans) -> resolve ans

    is_all_digits = (s) ->
      return Number(s) if /^\d+$/.test s
      null

    while not answer
      answerStr = await ask "\nPassword of #{N_CHAR} printable chars OK? 'y' or another integer >= 8: "

      if answerStr is 'y'
        answer = true
      else
        N_CHAR_ = is_all_digits(answerStr);  # 2026-06-17: the strict test

        if N_CHAR_ != null and (Number) answerStr >= 8
          N_CHAR = (Number) answerStr
          answer = true
        else
          console.log "enter an integer number >= 8 or 'y'"
```

That's 22 source lines of code versus 27.

CoffeeScript's succinctness is near to Python's: [LOC ranking list](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/10%20-%20Lines%20Of%20source%20Code%20(LOC)%3A%20verbosity#loc-ranking-list)

<br/>

## AssemblyScript

[AssemblyScript](https://www.assemblyscript.org/) is _A TypeScript-like language for WebAssembly_: https://github.com/AssemblyScript/assemblyscript, and is compiled statically ahead of time: [Strictly typed](https://www.assemblyscript.org/concepts.html).

Both source code files can be found in subdirectory [AssemblyScript](./AssemblyScript).

### How to start developing

I started with reading this [Introduction](https://www.assemblyscript.org/introduction.html#from-a-webassembly-perspective), only to find out that this didn't get me far.

So, I started to experiment, often with the help of Big AI, to get a configuration that works for me. Some words of warning:

- the following procedure is obviously not suitable for every use case, and if it's only for the fact that my AssemblyScript's are not connecting to Web API's as usual, but the WASI (WebAssembly System Interface)
- further, I'm only using one common project directory for both programs, and this directory is global in nature for my AssemblyScript configuration and Ubuntu user as far as I understand the situation

First, I just updated npm to the latest version (then), the package manager for Node.js:

```
$ npm install -g npm@11.13.0
...
$
```

It may be that also the node.js version needs an update. AssemblyScript recommends "a recent version of Node.js and its package manager npm (that comes with Node.js)": [Setting up a new project](https://www.assemblyscript.org/getting-started.html#setting-up-a-new-project). These older versions for example didn't do it for me (for the current Linux user):

```
$ node --version
v18.19.1
$ npm --version
9.2.0
$
```

From an error message, I got the information that versions have to be at least: _node: '>=20', npm: '>=10'_

See from above at [TypeScript and JavaScript](#typescript-and-javascript) how to use the NVM (Node Version Manager) to install or update a node.js version. Following these instructions, I got these sufficient versions: 

```
$ node --version
v24.13.0
$ npm --version
11.13.0
$ 
```

Now, a crucial step: installing the WASI Shim to utilize WASI imports:

```
$ npm install --save-dev @assemblyscript/wasi-shim

added 1 package in 643ms

1 package is looking for funding
  run `npm fund` for details
$
```

Here, I encountered problems during experimentation, and solved them with **removing any prior configuration files and directories in the project directory**, like directory _node_modules_. This command definitely must install new files and a full directory tree if done the first time and done correctly!

Another crucial step: make sure that directory _node_modules/as-wasi_ exists, if not, install it:

```
$ npm install as-wasi

added 1 package, and audited 3 packages in 574ms

1 package is looking for funding
  run `npm fund` for details

found 0 vulnerabilities
$ ls node_modules/as-wasi
assembly  bindings.json  index.d.ts  LICENSE  package.json  README.md  REFERENCE_API_DOCS.md
$
```

Hopefully, all configuration is complete and correct now, which means that an AssemblyScript source code file can be compiled to a WebAssembly file, which then can be executed in the Wasmtime runtime:

```
$ asc random_streams_for_perf_stats.ts --outFile random_streams_for_perf_stats.wasm --optimize --config node_modules/@assemblyscript/wasi-shim/asconfig.json
$ wasmtime --dir=. ./random_streams_for_perf_stats.wasm  # --dir=. to grant permissions to the current dir

generating a random bit stream...
Bit stream has been written to disk under name:  random_bitstring.bin
Byte stream has been written to disk under name: random_bitstring.byte
$
```

Voilà!

<br/>

The history of my AssemblyScript implementation is also a warning of using too much "AI coding" with a language which is still in rapid development:

> [!CAUTION]
> My original and working programs in AssemblyScript used more user defined functions than actually needed!

Only when doing some general refactoring work a few weeks later, I discovered that I could replace user defined function _padLeft()_ with an inbuilt method. Apparently, the "Big AI" systems missed this inbuilt method for whatever reason.

<br/>

## JS++

[JS++](https://www.onux.com/jspp/) claims this among other things: _JS++ was granted U.S. Patent #10,296,313 for the first sound, provably correct gradual type system. Find bugs before they occur, and bring your type errors down to zero._

So, JS++ would be the second web programming language in this list to feature a sound type system after ReScript.

However, I noticed that the **exception handling** with the try-catch construct is not working as it should be, and as it works (so far) with the other web programming languages, when trying to write the strings to files and a problem occures:

```
$ js++ ./random_streams_for_perf_stats.jspp  # compiles the JS++ program to a JavaScript program (which is not human readable)
Compiling: ~/JS++/random_streams_for_perf_stats.jspp
           -> ~/JS++/random_streams_for_perf_stats.jspp.js
 OK  (0) errors and (0) warnings
$ node ./random_streams_for_perf_stats.jspp.js
# also the JS++ version of the microbenchmark program is using node.js resources and thus cannot be directly executed with command: js++ -e ./random_streams_for_perf_stats.jspp

generating a random bit stream...
node:fs:2427
    return binding.writeFileUtf8(
                   ^

Error: EACCES: permission denied, open 'random_bitstring.bin'
    at Object.writeFileSync (node:fs:2427:20)
...
  errno: -13,
  code: 'EACCES',
  syscall: 'open',
  path: 'random_bitstring.bin'
}

Node.js v24.13.0
$
```

So, the generated JavaScript program exits immediately at an exception.

<br/>

Then I noticed that development of JS++, which is still in version 0.10.0, apparently stopped at the end of year 2021. At that time, the last news item has been published: https://www.onux.com/jspp/blog/ Also see at "Archives" on the same web page.

With the current limitations, I decided not to implement the whole program, but just to leave the otherwise working "speed part" here: [./random_streams_for_perf_stats.jspp](random_streams_for_perf_stats.jspp), and not to further consider JS++ in any benchmarking.

<br/>

## Complete execution speeds diagram

Here's the updated execution speeds diagram with additional results from ReScript, CoffeeScript, WebAssembly and Wasmtime, the last two concepts being competitively fast in comparison to other [natively compiled to machine code languages](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/02%20-%20execution%20times#master-diagram-with-most-program-environments):

![plot](./mean_stddev_err_whiskers%20--%20web%20programming,%20full.png)

"Standard ML to JS / node.js" = transpiled from Standard ML to JavaScript with the [LunarML transpiler](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/02%20-%20functional%20languages/Standard%20ML#transpiling-from-standard-ml-to-lua-and-javascript-with-lunarml), where the JavaScript code is then being executed and execution time measured on node.js

<br/>

---

#### Transpiling from TypeScript into JavaScript with TypeScript compiler tsc

Using the tsc command to compile TypeScript program [random_streams_for_perf_stats.ts](./random_streams_for_perf_stats.ts) into a JavaScript program throws an error:

```
$ tsc -v  # just an installation and version check
Version 5.9.3
$ tsc ./random_streams_for_perf_stats.ts
random_streams_for_perf_stats.ts:30:21 - error TS2307: Cannot find module 'node:fs' or its corresponding type declarations.

30 import * as fs from 'node:fs';  // node:fs is for deno, but OK for node.js + bun
                       ~~~~~~~~~

random_streams_for_perf_stats.ts:55:49 - error TS2550: Property 'padStart' does not exist on type 'string'. Do you need to change your target library? Try changing the 'lib' compiler option to 'es2017' or later.

55             const bits_x_str = x[i].toString(2).padStart(16, '0');
                                                   ~~~~~~~~

random_streams_for_perf_stats.ts:58:52 - error TS2550: Property 'padStart' does not exist on type 'string'. Do you need to change your target library? Try changing the 'lib' compiler option to 'es2017' or later.

58             const bits_hex_str = x[i].toString(16).padStart(4, '0');
                                                      ~~~~~~~~


Found 3 errors in the same file, starting at: random_streams_for_perf_stats.ts:30

$
```

The same is true when using the latest version of the now, as of July 2026, Go-based TypeScript compiler; see from here: [Announcing TypeScript 7.0](https://devblogs.microsoft.com/typescript/announcing-typescript-7-0/)

```
$ npx -v  # just an installation and version check; npx is for running a command from a local or remote npm package
11.8.0
$ npx tsc -v  # just an installation and version check
Version 7.0.2
$ npx tsc ./random_streams_for_perf_stats.ts
random_streams_for_perf_stats.ts:30:21 - error TS2591: Cannot find name 'node:fs'. Do you need to install type definitions for node? Try `npm i --save-dev @types/node` and then add 'node' to the types field in your tsconfig.

30 import * as fs from 'node:fs';  // node:fs is for deno, but OK for node.js + bun
                       ~~~~~~~~~

random_streams_for_perf_stats.ts:67:75 - error TS18046: 'ex' is of type 'unknown'.

67             console.error(`could not write to file: ${file_bits_x} ! -- ${ex.message}`);
                                                                             ~~

random_streams_for_perf_stats.ts:74:77 - error TS18046: 'ex' is of type 'unknown'.

74             console.error(`could not write to file: ${file_bits_hex} ! -- ${ex.message}`);
                                                                               ~~


Found 3 errors in the same file, starting at: random_streams_for_perf_stats.ts:30

$
```

So, I did as suggested:

```
$ npm i --save-dev @types/node

up to date, audited 7 packages in 464ms

found 0 vulnerabilities
$ 
```

I also fixed my _package.json_ configuration file to this:

```
{
  "type": "module",
  "dependencies": {
    "typescript": "^7.0.2"
  },
  "devDependencies": {
    "@types/node": "^26.6.2"
  }
}
```

..and tried a transpilation again just with old tsc version 5.9.3:

```
$ tsc ./random_streams_for_perf_stats.ts
$
```

Voilà!

However, the generated ~.js file needs to be interpreted as a CommonJS script:

```
$ mv random_streams_for_perf_stats.js random_streams_for_perf_stats.cjs
$ time node ./random_streams_for_perf_stats.cjs

generating a random bit stream...
Bit stream has been written to disk under name:  random_bitstring.bin
Byte stream has been written to disk under name: random_bitstring.byte

real	0m0.043s
user	0m0.039s
sys	0m0.006s
$ 
```

So, with an execution time of about 43 milliseconds, transpiled program [random_streams_for_perf_stats.cjs](./random_streams_for_perf_stats.cjs) (with only a new and manual comment block at the top) runs about the same time as my "officially" supported AI transpiled JavaScript program [random_streams_for_perf_stats.js](./random_streams_for_perf_stats.js).

I haven't used any extra _tsconfig.json_ configuration file as suggested at the error message above.

<br/>

By the way: transpiling with the original command from above, that is command _$ npx tsc ./random_streams_for_perf_stats.ts_, has still generated a working _random_streams_for_perf_stats.js_ script without the need to rename it into _random_streams_for_perf_stats.cjs_ first!

<br/>

#### Compiling JavaScript into a standalone executable with the QuickJS Javascript Engine

Since the [scriptc compiler](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/05%20-%20web%20programming/05d%20-%20TypeScript%20on%20Bun%20and%20Deno%20runtimes#scriptc-compiler) to compile from TypeScript into a standalone executable isn't really ready yet for showtime as of November 2026, I gave the _qjsc_ compiler from the [QuickJS Javascript Engine](https://bellard.org/quickjs/) a try.

For installation, I just downloaded its latest and zipped GitHub repository (https://github.com/bellard/quickjs), unzipped it, changed into its root directory, and installed it as described in the [official documentation](https://bellard.org/quickjs/quickjs.html#Installation): 

```
$ make
...
$ sudo make install
...
$ qjsc -o ./random_streams_for_perf_stats ./random_streams_for_perf_stats.js
$ ./random_streams_for_perf_stats
ReferenceError: 'require' is not defined
    at <eval> (./random_streams_for_perf_stats.js:23:12)
```

A similar problem occurs when trying to run the compiled ES (ECMAScript) module version as generated by LunarML from the Standard ML program version (see at the top at [Idea of this page](#idea-of-this-page)): 

```
$ qjsc -o ./random_streams_for_perf_stats ./random_streams_for_perf_stats.mjs
ReferenceError: could not load module filename 'node:process'

$
```

That was also the showstopper of my QuickJS experiments.

<br/>

##_end
