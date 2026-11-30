2026-11-11: work in progress

<br/>

# PureScript

https://www.purescript.org/

Sources in GitHub: https://github.com/purescript/purescript

Playground: https://try.purescript.org/

<br/>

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
$ npm install -g purescript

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
$ spago --version  # I ignored above suggestion to make these allowances (for now)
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

However, one part (at least) of this installation guide is no longer working, because running _$ spago bundle-app_ no longer works and the apparently new command _$ spago bundle_ also fails without any prerequisites!

As PureScript claims that it "compiles to JavaScript", my goal is to transpile a PureScript script into, at best, one JavaScript and run that on **node.js**.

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

So, when you change the PureScript source code in _./\<project directory\>/src/Main.purs_, just run _$ PATH="$PWD/node_modules/.bin:$PATH" spago bundle --platform node_ again.

Switch _--platform node_ is needed for my programs, because their execution environment is node.js, and not a web browser for example.

Another modification is to expand a project's configuration file _./package.json_ with line _"type": "module",_ like this:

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

..to make node.js to pars the source code file as an ES module and thus to avoid any performance overhead of testing it first as a CommonJS module.

Install these packages for each project, if not done yet:

```
$ spago install random lists strings exceptions node-fs
$ spago install xxxxxxxxxxxxxx tbd <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
```

<br/>

tbd: some words on: [Main.js](./Main.js) and compiling and building of [random_bitstring_and_flexible_password_generator.purs](./random_bitstring_and_flexible_password_generator.purs)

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

..which may be shortened when using only _import Data_, _import Effect_, _import Node_ for example, maybe at the expensive of the readability of this script.

tbd

<br/>

Fun fact: JavaScript _./random_bitstring_and_flexible_password_generator/index.js_, generated from PureScript [random_bitstring_and_flexible_password_generator.purs](./random_bitstring_and_flexible_password_generator.purs), has 2,443 lines of source code, (check with command: _$ cloc ./random_bitstring_and_flexible_password_generator/index.js_);
the underlying PureScript only 129 (as of 2026-11-30), plus 3 more lines of JavaScript in [Main.js](./Main.js).

<br/>

##_end
