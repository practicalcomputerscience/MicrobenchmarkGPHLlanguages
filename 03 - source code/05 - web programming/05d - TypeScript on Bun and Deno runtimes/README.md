I discovered these rather new node.js competitors here: [Languages](https://github.com/bddicken/languages?tab=readme-ov-file#languages), and here: https://benjdd.com/languages2/

..and just wanted to compare their execution times with of one of [TypeScript](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/05%20-%20web%20programming/05a%20-%20web%20languages%20on%20node.js%2C%20WebAssembly%20and%20Wasmtime/random_streams_for_perf_stats.ts) on node.js: [Complete execution speeds diagram](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/05%20-%20web%20programming/05a%20-%20web%20languages%20on%20node.js%2C%20WebAssembly%20and%20Wasmtime#complete-execution-speeds-diagram)

<br/>

Table of contents:

- [Deno](#deno)
- [Bun](#bun)
- [Microbenchmark program in TypeScript: execution speeds on Bun, Deno and node.js](#microbenchmark-program-in-typescript-execution-speeds-on-bun-deno-and-nodejs)
- [scriptc compiler](#scriptc-compiler)

<br/>

---

## Deno

https://deno.com/, which uses [Safari browser's](https://www.apple.com/safari/) JavaScriptCore engine

I installed Deno with: _$ curl -fsSL https://deno.land/install.sh | sh_, and added to _~/.bashrc_ command: _. $HOME/.deno/env_

After a Bash restart, I can run the microbenchmark program ("speed part") in its TypeScript variant like this: _$ deno run --unstable-detect-cjs --allow-write ./random_streams_for_perf_stats.ts_

The script's execution time is about 45 milliseconds (_$ multitime -n 20 ..._), which is faster then running it on node.js: [Why is the TypeScript variant slower than the equivalent JavaScript variant?](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/05%20-%20web%20programming/05a%20-%20web%20languages%20on%20node.js%2C%20WebAssembly%20and%20Wasmtime#why-is-the-typescript-variant-slower-than-the-equivalent-javascript-variant)

As advertised, I can compile this TypeScript script into a standalone executable like this:

```
$ deno compile --unstable-detect-cjs --allow-write --no-check \
-o random_streams_for_perf_stats_ts_deno ./random_streams_for_perf_stats.ts
...
$ ./random_streams_for_perf_stats_ts_deno
...
$
```

Switch _--unstable-detect-cjs_ is needed to suppress this error:

```
error: Uncaught (in promise) ReferenceError: require is not defined
const fs = require('fs');
...
```

Switch _--allow-write_ is needed to automatically allow writing to files, and switch _--no-check_ is needed to suppress this error:

```
...
TS18046 [ERROR]: 'ex' is of type 'unknown'.
            console.error(`could not write to file: ${file_bits_x} ! -- ${ex.message}`);
...
```

As usual, this executable has numerous Linux dependencies, which may hinder good portability:

```
$ ldd ./random_streams_for_perf_stats_ts_deno
	linux-vdso.so.1 (0x000072b0cc8ec000)
	libdl.so.2 => /lib/x86_64-linux-gnu/libdl.so.2 (0x000072b0cc8ca000)
	libgcc_s.so.1 => /lib/x86_64-linux-gnu/libgcc_s.so.1 (0x000072b0cc89c000)
	librt.so.1 => /lib/x86_64-linux-gnu/librt.so.1 (0x000072b0cc897000)
	libpthread.so.0 => /lib/x86_64-linux-gnu/libpthread.so.0 (0x000072b0cc892000)
	libm.so.6 => /lib/x86_64-linux-gnu/libm.so.6 (0x000072b0c6f17000)
	libc.so.6 => /lib/x86_64-linux-gnu/libc.so.6 (0x000072b0c6c00000)
	/lib64/ld-linux-x86-64.so.2 (0x000072b0cc8ee000)
$ 
```

With around 43 milliseconds, the execution time of the standalone executable is a little bit faster compared to the _$ deno run_ command with around 45 milliseconds.

It's file size is big with 92,477,439 bytes.

<br/>

Update 2026-10-11: _Deno Joins Cloudflare As Deno Deploy Prepares To Close_

> The runtime has a longer runway, but its future is also changing. Deno promises another year of monthly releases with bug fixes and security updates. After that, its team will stop developing the runtime. It will remain open source, so other maintainers could continue the work, but that is not the same as a commitment that the current release cadence will continue indefinitely.

<br/>

## Bun

https://bun.com/ is using [Google's V8 JavaScript engine](https://v8.dev/), same like node.js

2025-10: [Bun is joining Anthropic](https://bun.com/blog/bun-joins-anthropic)

Let's do the same with Bun. Install like this: _$ curl -fsSL https://bun.sh/install | bash_, and add this to your _~/.bashrc_ configuration file (and restart the shell then):

```
export BUN_INSTALL="$HOME/.bun"
export PATH="$BUN_INSTALL/bin:$PATH"
```

Now, let's run the script on Bun: 

```
$ bun run ./random_streams_for_perf_stats.ts

generating a random bit stream...
Bit stream has been written to disk under name:  random_bitstring.bin
Byte stream has been written to disk under name: random_bitstring.byte
$
```

The script works out of the box! And execution time is excellent:

```
$ time bun run ./random_streams_for_perf_stats.ts
...
real	0m0.024s
...
$
```

But it's getting even better. I manually set output file _random_bitstring.bin_ to "read-only", and see how exception handling works here.

The error message is written in red color in the Bash shell:

$\textcolor{red}{could\ not\ write\ to\ file:\ random\\_bitstring.bin\ !\ --\ EACCES:\ permission\ denied,\ open\ 'random\\_bitstring.bin'}$

Deno is not doing this, node.js is not doing this, and none of the other programming languages I've tested so far!

Let's compile this script also into a standalone executable. See from: [Optimization -- Bytecode Caching](https://bun.com/docs/bundler/bytecode#with-standalone-executables), "Speed up JavaScript execution with bytecode caching in Bun’s bundler":

```
$ bun build ./random_streams_for_perf_stats.ts --compile --bytecode --outfile=random_streams_for_perf_stats_ts_bun
...
$ ./random_streams_for_perf_stats_ts_bun
...
$
```

There are some less dependencies:

```
$ ldd ./random_streams_for_perf_stats_ts_bun
	linux-vdso.so.1 (0x00007ffdae15c000)
	libc.so.6 => /lib/x86_64-linux-gnu/libc.so.6 (0x00007915fcc00000)
	/lib64/ld-linux-x86-64.so.2 (0x00007915fce89000)
	libpthread.so.0 => /lib/x86_64-linux-gnu/libpthread.so.0 (0x00007915fce70000)
	libdl.so.2 => /lib/x86_64-linux-gnu/libdl.so.2 (0x00007915fce6b000)
	libm.so.6 => /lib/x86_64-linux-gnu/libm.so.6 (0x00007915fcb17000)
$ 
```

With around 22 milliseconds, the execution time of the standalone executable is also a little bit faster compared to the _$ bun_ command with around 23 milliseconds.

It's file size is also big with 102,377,912 bytes.

<br/>

## Microbenchmark program in TypeScript: execution speeds on Bun, Deno and node.js

Above results, here also combined with the result of TypeScript on node.js from [Why is the TypeScript variant slower than the equivalent JavaScript variant?](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/05%20-%20web%20programming/05a%20-%20web%20languages%20on%20node.js%2C%20WebAssembly%20and%20Wasmtime#why-is-the-typescript-variant-slower-than-the-equivalent-javascript-variant):

![plot](./mean_stddev_err_whiskers%20--%20web%20programming%2C%20TypeScript.png)

<br/>

#### scriptc compiler

On 2026-11-24, I had a look into "TypeScript-to-Native Compiler" [scriptc](https://scriptc.dev/) (https://github.com/vercel-labs/scriptc).

Beware that:

> scriptc supports a subset of JavaScript, TypeScript, and the Node.js APIs.

from [Limitations](https://scriptc.dev/docs/limitations).

<br/>

However, script [random_streams_for_perf_stats.ts](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/05%20-%20web%20programming/05a%20-%20web%20languages%20on%20node.js%2C%20WebAssembly%20and%20Wasmtime/random_streams_for_perf_stats.ts) can't be compiled into a standalone executable, because of two issues:

- a simple type issue, where original line _console.error(`could not write to file: ${file_bits_x} ! -- ${ex.message}`);_ could be fixed into _console.error(`could not write to file: ${file_bits_x} ! -- ${(ex as Error).message}`);_ (which works on node.js, Bun and Deno), and

- a bigger issue because this line "cannot compile statically":

```
            const bits_x_str = x[i].toString(2).padStart(16, '0');
```

..with given _hint: use a supported API or rewrite this operation for native compilation_

However, I don't see a strong enough reason to do this, that is to replace the number into string conversions at _const bits_x_str_ and _const bits_hex_str_ with user defined functions, just to please the _scriptc_ compiler (in its current version).

While this is the end of this excursion, I discovered another potential possibility, that is using the [QuickJS Javascript Engine](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/05%20-%20web%20programming/05a%20-%20web%20languages%20on%20node.js%2C%20WebAssembly%20and%20Wasmtime#compiling-javascript-into-a-standalone-executable-with-the-quickjs-javascript-engine). However, QuickJS takes JavaScript source code only, not TypeScript.

<br/>

##_end
