# PureScript

https://www.purescript.org/

Sources in GitHub: https://github.com/purescript/purescript

Playground: https://try.purescript.org/

---

Table of contents:

- [Idea of PureScript](#installation-tips)
- [Installation tips](#idea-of-purescript)
- [Project specific configurations](#project-specific-configurations)
   
<br/>

---

## Idea of PureScript

> PureScript is a small, strongly, statically typed programming language with expressive types, written in and inspired by Haskell, and compiling to Javascript."

..from "the PureScript book": [PureScript By Example](https://book.purescript.org/#purescript-by-example), which could have more examples of **effectful** functions according to my taste.

Another quote from this book in chapter [Functions and Records](https://book.purescript.org/chapter3.html#functions-and-records):

> ..we prefer pure functions and immutable data where possible.

<br/>

> Unlike Haskell, PureScript is strictly evaluated.

..from: [Evaluation strategy](https://github.com/purescript/documentation/blob/master/language/Differences-from-Haskell.md#evaluation-strategy)

<br/>

## Installation tips

I started as officially advised at [Getting Started with PureScript](https://github.com/purescript/documentation/blob/master/guides/Getting-Started.md#getting-started-with-purescript):

```
$ npm install -g purescript  # globally install PureScript with the package manager for Node.js, npm

added 108 packages in 7s

20 packages are looking for funding
  run `npm fund` for details
npm notice
...
$ purs --version  # test the PureScript compiler
0.15.16
$ npm install -g spago  # installing the Spago package manager and build tool
npm warn deprecated glob@11.1.0: Old versions of glob are not supported, and contain widely publicized security vulnerabilities, which have been fixed in the current version. Please update. Support for old versions may be purchased (at exorbitant rates) by contacting i@izs.me

added 73 packages in 9s
npm warn install-scripts 2 packages have install scripts not yet covered by allowScripts:
npm warn install-scripts   ssh2@1.17.0 (install: node install.js)
npm warn install-scripts   cpu-features@0.0.10 (install: node buildcheck.js > buildcheck.gypi && node-gyp rebuild)
npm warn install-scripts
npm warn install-scripts Run `npm install -g --allow-scripts=ssh2,cpu-features` to allow these scripts once, or `npm config set allow-scripts=ssh2,cpu-features --location=user` to allow them for all global installs.
$ spago --version  # I ignored above suggestion to make those allowances (for now)
1.0.5
$ mkdir my-project  # make a test project
$ cd my-project
$ spago init
Refreshing the Registry Index...
...
Set up a new Spago project.
Try running `spago run`
$ spago build
Reading Spago workspace configuration...
...
Building...
[ 1 of 59] Compiling Type.Proxy
...
[59 of 59] Compiling Test.Main
           Src   Lib   All
Warnings     0     0     0
Errors       0     0     0

✓ Build succeeded.

$ spago test
Reading Spago workspace configuration...
...
✓ Test succeeded for package "my-project".

$
```

<br/>

**Globally** installing PureScript as a local user may not be the best idea. Then just install it for the current user like this:

```
$ mkdir -p ~/.local
$ npm config set prefix ~/.local
$ echo 'export PATH="$HOME/.local/bin:$PATH"' >> ~/.bashrc  # expand your environment
$ source ~/.bashrc  # activate the changed environment
$ npm install -g purescript  # now, globally install PureScript with the package manager for Node.js, npm
...
$ command -v purs  # verify this installation
~/.local/bin/purs
$ purs --version  # verify this installation
0.15.16
$
```

Now continue with installing the Spago package manager and build tool, like shown above:

```
$ npm install -g spago
...
$ spago --version
1.0.5
$
# continue like shown above...
```

<br/>

However, one part (at least) of this installation guide is no longer working, because running _$ spago bundle-app_ no longer works and the apparently new command _$ spago bundle_ also fails without any prerequisites!

As PureScript claims that it "compiles to JavaScript", my goal is to transpile a PureScript script into, at best, one JavaScript and run it on [node.js](https://nodejs.org/en).

I should note that a simple spago run works out of the box (and also produces some extra output in quiet mode):

```
$ spago run --quiet
           Src   Lib   All
Warnings     0     0     0
Errors       0     0     0
🍝
$
```

After some research I found out that the difficulty lies in the fact that an _esbuild_ executable must be found for _$ spago bundle_ to work.

This can be done at least locally for every project. I didn't try to find a more global solution:

```
$ npm install --save-dev esbuild
$ npm approve-scripts esbuild
$ PATH="$PWD/node_modules/.bin:$PATH" spago bundle --platform node  # expand PATH to the esbuild executable
$ node ./index.js  # run the JavaScript on node.js
🍝
$ 
```

<br/>

I noticed that npm command _approve-scripts_ may cause problems because of a too old npm version, or due to a suitable npm version which is shadowed by an older npm version.
Then fix the npm version to be 11 at least:

```
$ hash -r  # clear Bash’s cached paths for commands
$ npm install -g npm@11

changed 10 packages in 489ms

15 packages are looking for funding
  run `npm fund` for details
$ npm --version
11.21.3
$ npm approve-scripts esbuild  # now try again
npm warn Unknown global config "python". This will stop working in the next major version of npm. See `npm help npmrc` for supported config options.
Approved esbuild:
  added esbuild@0.28.2
$ PATH="$PWD/node_modules/.bin:$PATH" spago bundle --platform node
Reading Spago workspace configuration...

✓ Selecting package to build: my-project

Downloading dependencies...
Building...
           Src   Lib   All
Warnings     0     0     0
Errors       0     0     0

✓ Build succeeded.

Bundling...

  index.js  510b 

⚡ Done in 1ms

✓ Bundle succeeded.

$ node ./index.js 
🍝
(node:17323) [MODULE_TYPELESS_PACKAGE_JSON] Warning: Module type of file:///~/scripts/PureScript/my-project/index.js is not specified and it doesn't parse as CommonJS.
Reparsing as ES module because module syntax was detected. This incurs a performance overhead.
To eliminate this warning, add "type": "module" to ~/scripts/PureScript/my-project/package.json.
(Use `node --trace-warnings ...` to show where the warning was created)
$ 
```

<br/>

So, when you change the PureScript source code in _./\<project directory\>/src/Main.purs_, just run again:

```
$ PATH="$PWD/node_modules/.bin:$PATH" spago bundle --platform node
```

Switch _--platform node_ is needed for my PureScript programs, because their execution environment is node.js, not a web browser for example.

<br/>

So, start the [random_bitstring_and_flexible_password_generator.purs](./random_bitstring_and_flexible_password_generator.purs) project like this (for example):

```
$ mkdir random_bitstring_and_flexible_password_generator
$ cd random_bitstring_and_flexible_password_generator
$ spago init
$ spago test
$ npm install --save-dev esbuild  # for bundling the PureScript app into one JavaScript file index.js
$ npm approve-scripts esbuild
$
```

<br/>

## Project specific configurations

Another modification for my projects is to expand the project's configuration file _./package.json_ with top line _"type": "module",_ like this:

```
{
  "type": "module",
  "devDependencies": {
    "esbuild": "^0.28.2"
  },
  "allowScripts": {
    "esbuild@0.28.2": true
  }
}
```

..to make node.js to pars the source code file as an ES module, that is an [ECMAScript](https://ecma-international.org/publications-and-standards/standards/ecma-262/) module, and thus to avoid any performance overhead of testing it first as a CommonJS module.

<br/>

Install PureScript packages needed for both PureScript projects, _random_streams_for_perf_stats_ and _random_bitstring_and_flexible_password_generator_:

```
$ spago install random lists strings exceptions node-fs
```

<br/>

An extra [npm](https://www.npmjs.com/package/npm) package is needed for script [random_bitstring_and_flexible_password_generator.purs](./random_bitstring_and_flexible_password_generator.purs):

```
$ npm install readline-sync
```

JavaScript file [Main.js](./Main.js) is needed for the same project in its _./[random_bitstring_and_flexible_password_generator/src_ directory:

```
import readlineSync from "readline-sync";
export const askLine = prompt => () =>
  readlineSync.question(prompt);
```

<br/>

The last step is to make sure that source code file [random_bitstring_and_flexible_password_generator.purs](./random_bitstring_and_flexible_password_generator.purs) is
saved as file _./random_bitstring_and_flexible_password_generator/src/Main.purs_

So, directory _./random_bitstring_and_flexible_password_generator/src_ should now contain two sources (project _random_streams_for_perf_stats_ only _Main.purs_):

```
$ ls -1 ./random_bitstring_and_flexible_password_generator/src
Main.js
Main.purs
$
```

Now, everything should be ready in place to compile, build and run the _random_bitstring_and_flexible_password_generator_ application (in the project's root directory):

```
$ PATH="$PWD/node_modules/.bin:$PATH" spago bundle --platform node
Reading Spago workspace configuration...

✓ Selecting package to build: random-bitstring-and-flexible-password-generator

Downloading dependencies...
Building...
           Src   Lib   All
Warnings     0     0     0
Errors       0     0     0

✓ Build succeeded.

Bundling...

  index.js  77.4kb

⚡ Done in 28ms

✓ Bundle succeeded.

$ node ./index.js  # run the generated JavaScript on node.js

generating a random bit stream...
Bit stream has been written to disk under name:  random_bitstring.bin
Byte stream has been written to disk under name: random_bitstring.byte

Password of 12 printable chars OK? 'y' or another integer number >= 8: y

Do you want me to use special characters like .;,+*... ? 'y' or 'n': y

Your password of 12 characters is: +vun(ac:m=KV
$
```

<br/>

Program [random_bitstring_and_flexible_password_generator.purs](./random_bitstring_and_flexible_password_generator.purs) features an impressive list of imports (here in alphabetical order):

```
foreign import askLine :: String -> Effect String
import Data.Array as Array  -- Helper functions for working with immutable Javascript arrays.
import Data.Char (fromCharCode)
import Data.Either (Either(..))
import Data.Int (toStringAs, binary, hexadecimal, fromString, fromStringAs)
import Data.List as List  -- https://github.com/purescript/purescript-lists
import Data.Maybe (fromMaybe, isJust)  -- Maybe data type is for optional values
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Data.String.Regex (regex, test)
import Data.String.Regex.Flags (noFlags)
import Effect (Effect)
import Effect.Console (log)  -- log is an effectful function
import Effect.Exception (catchException)
import Effect.Random (randomInt)
import Node.Encoding (Encoding(..))
import Node.FS.Sync (writeTextFile)  -- Google AI
import Prelude
```

..which may be shortened, at least at the top of the source code, when using only _import Data_, _import Effect_, _import Node_ for example, maybe at the expensive of the readability of this script.

<br/>

Fun fact: generated JavaScript file _./random_bitstring_and_flexible_password_generator/index.js_ has 2,443 lines of source code, plus 3 more lines of JavaScript in [Main.js](./Main.js)!

The original PureScript [random_bitstring_and_flexible_password_generator.purs](./random_bitstring_and_flexible_password_generator.purs) only has 129 lines of source code (as of 2026-11-30); check with command: _$ cloc ./random_bitstring_and_flexible_password_generator/index.js_ for example.

---

<br/>

#### Cloc tool and npm's "python" warning

You may install the **cloc** tool also with npm:

```
$ npm install -g cloc
npm warn Unknown global config "python". This will stop working in the next major version of npm. See `npm help npmrc` for supported config options.

added 1 package in 273ms
$ cloc --version
2.12
$ cloc ./index.js
...
Language                     files          blank        comment           code
-------------------------------------------------------------------------------
JavaScript                       1             61            123           2443
-------------------------------------------------------------------------------
$
```

I got rid off this "python" warning by removing unsupported line _python=/usr/bin/python3_ in configuration file _/etc/npmrc_:

```
$ sudo cp /etc/npmrc /etc/npmrc.bak  # make a backup first
$ sudo sed -i '/^[[:space:]]*python[[:space:]]*=/d' /etc/npmrc  # remove the unsupported line
$
```

<br/>

##_end
