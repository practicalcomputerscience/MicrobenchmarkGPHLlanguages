2027-01-02: work in progress

1 x tbd: SLOC GNU APL script

# J

[The J programming language](https://www.jsoftware.com) (+)

[J Wiki](https://code.jsoftware.com/wiki/Main_Page)

https://github.com/jsoftware/jsource

[Vocabulary ](https://www.jsoftware.com/help/dictionary/vocabul.htm)

---

Table of contents:

- [Motivation](#motivation)
- [J versus APL](#j-versus-apl)
- [Installation tips](#installation-tips)
- [JQt Labs](#jqt-labs)
- [Supervised transpilations from Java sources with prompt coding and agentic coding](#supervised-transpilations-from-java-sources-with-prompt-coding-and-agentic-coding)
- [Low-level user defined function _read_line_](#low-level-user-defined-function-read_line)
- [Again AI slop](#again-ai-slop)
- [J also in Windows](#j-also-in-windows)
- [The whole beauty of the complete microbenchmark program in J for Linux and Windows](#the-whole-beauty-of-the-complete-microbenchmark-program-in-j-for-linux-and-windows)

<br/>

---

## Motivation

At first, I have chosen J over [APL](https://aplwiki.com/) ("(A Programming Language)"), and other "truly" array-oriented languages, because of its usage of ASCII characters, and not because of J's distinctive features (like **tacit** (point-free) programming, where functions are composed without explicitly naming their arguments): [APL versus A versus J versus K?](https://stackoverflow.com/questions/3887521/apl-versus-a-versus-j-versus-k), 2011 - 2020.

Although, using only ASCII characters for the source code is not a free lunch, since APL's symbols ("glyphs") are more visually distinct than J's strings with ASCII characters.

Both languages, APL and J, have been invented by Kennet E. Iverson ([APL Wiki](https://www.aplwiki.com/wiki/Main_Page)), plus Roger Hui for J, with J, published in 1990 ([J (programming language)](https://en.wikipedia.org/wiki/J_(programming_language))), to turn then commercial APL into a version to use freely for teaching and education.

<br/>

### J versus APL

tbd: I also prefer J's succinctness (117 versus 145 lines of code for the complete microbenchmark program, see at [Lines Of source Code (LOC): verbosity](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/10%20-%20Lines%20Of%20source%20Code%20(LOC)%3A%20verbosity#lines-of-source-code-loc-verbosity)),
and the fact that J is (again) using control words like _if._, _do._, _else._, _end._ etc., and not APL2's _→(cond)/Label_ style for structured control.

Compare the second user dialog of the complete microbenchmark program for example:

GNU APL:

```
 SpecialPrompt:
  WITH_SPECIAL_CHARS ← 1
  answer ← 0
 SpecialPromptLoop: →(answer ≠ 0)/SelectPattern
    ⍞←⎕UCS 10  ⍝ me: extra newline needed here
    p ← (⎕UCS 10), 'Do you want me to use special characters like .;,+*... ? ''y'' or ''n'': '
    ⊣p ⎕FIO[23] 1
    answer_str ← dltb read_line ''  ⍝ read_line is a user defined function
    →(read_line_eof ∧ 0 = ⍴answer_str)/EofExit
    is_y ← (1 = ⍴answer_str) ∧ ∧/ 'y' = answer_str  ⍝ better solution to catch only [ENTER] from Muse Ember 1.1 solution
    →(is_y)/SpecialIsY
    WITH_SPECIAL_CHARS ← 0
    answer ← 1
    →SelectPattern
 SpecialIsY: answer ← 1
    →SelectPattern
```

J:

```
  WITH_SPECIAL_CHARS =. 1
  answer =. 0
  while. -. answer do.
    stdout LF , 'Do you want me to use special characters like .;,+*... ? ''y'' or ''n'': '
    answer_str =. dltb (read_line '')  NB. Google AI: dltb = delete leading and trailing blanks; read_line is a user defined function
    if. read_line_eof *. 0 = #answer_str do. exit 1 end.
    is_y =. (1 = #answer_str) *. */ 'y' = answer_str
    if. is_y do.
      answer =. 1
    else.
      WITH_SPECIAL_CHARS =. 0
      answer =. 1
    end.
  end.
```

Albeit I only learned about both properties _after_ I implemented the GNU APL programs:

> Though J shares many concepts with APL, in many respects it is radically different, and almost all APL constructions that are in J differ in some way.
>
> These differences can be a stumbling block to the newcomer who thinks that J is simply an ASCII version of APL..

from [J for the APL Programmer](https://www.jsoftware.com/papers/j4apl.htm).

<br/>

J combines low-level aspects (my wording) like this definition:

```
9!:1 seed
```

..with abstract ones like these definitions:

```
  x0 =. 1 + ? m - 1
  ...
  step =. m | c + a * ]
  x    =. step ^: (i. END) x0
```

_!:_ is a _**conjunction**_ ("a connection"), where integer scalar left and right arguments produce a verb (like in _9!:1 seed_), see at [Appendix A. Foreign Conjunction](https://www.jsoftware.com/help/dictionary/xmain.htm).

These conjunctions are used a lot in the J microbenchmark scripts.

<br/>

## Installation tips

I started with following the instructions given at [System/Installation/J9.7/Unix](https://code.jsoftware.com/wiki/System/Installation/J9.7/Unix) (*) somehow.

Since I'm still running the X11 Windowing System for the remote desktop system on my Ubuntu testing system, I **first** installed Xlib's libXcursor functions: 

```
$ sudo apt install libxcb-cursor0
...
$ curl -fsSL jsoftware.com/download/j9.7/jinstall.sh | sh -s  # this default installation takes some time!
...
$ 
```

Then, I expanded the _PATH_ environment variable in my _~/.bashrc_ config file with:

```
export PATH="$HOME/j9.7/bin:$PATH"
```

..in that order for _PATH_ to avoid conflicts with Java (_jconsole_ there is a graphical tool that monitors the performance and resource consumption of Java applications),
and activated it. Finally, make a version check to make sure what command _jconsole_ really opens:

```
$ source ~/.bashrc
$ jconsole -version
j9.7.1/j64avx2/linux/commercial/www.jsoftware.com/2026-04-06T04:03:13/clang-14-0-0/SLEEF=1
$
```

<br/>

The _jinstall.sh_ script also installed 4 desktop icons, which should be made executable by clicking "Allow Launching" at their right mouse button menus:

![plot](./J's%20allow%20launching%20at%20icons.png)

<br/>

Double-clicking on icon "jc9.7" opens the **J** **c**onsole (terminal), where I enter the _Running J_ example given at (*) from above:

```
   2 + 3
5
   exit ''  # this command closes the J console, or for simplicity: exit 0
```

<br/>

J code is to be scripted: [Guides/J Shell Script](https://code.jsoftware.com/wiki/Guides/J_Shell_Script)

Here's how I got the _sumsquares_ example running as a _~.ijs_ script file on the J console:

```
$ cat > sumsquares.ijs <<'EOF'
echo +/*:0".>,.2}.ARGV
exit''
EOF
$ jconsole ./sumsquares.ijs  1 2 3 4
30
$ 
```

> J definitions are stored in ASCII plain text files called scripts. J scripts usually have a filename suffix of ijs.

from [J System Overview](https://www.jsoftware.com/help/user/overview.htm).

_ijs_ stands for _Interpreted J Script_. Other extensions are:

- _~.ijx_: Interpreted J eXecution log (interactive session windows)
- _~.ijt_: Interpreted J Tutorial (interactive learning labs)

<br/>

It looks like that running the _jsoftware.com/download/j9.7/jinstall.sh_ script may rather easily hang up. This helped me out:

- press Ctrl+C in the terminal to stop the hung script
- then do these manual and individual installations, which are using the Linux distribution's native _**Qt6**_ libraries instead of downloading Jsoftware's bundled ones:

```
$ sudo apt update
$ sudo apt install qt6-base-dev libqt6websockets6 libqt6multimedia6 libqt6svg6 \
libqt6printsupport6 libqt6widgets6 libqt6gui6 libqt6core6t64 libqt6network6 \
libqt6openglwidgets6 qt6-qpa-plugins libqt6webenginewidgets6 libqt6webenginecore6 \
libqt6webchannel6 libqt6multimediawidgets6 libqt6core5compat6
$ ~/j9.7/bin/jqt  # this test will fall back automatically to your system's Qt6 libraries if J's local Qt folder isn't populated 
$ rm -rf /tmp/jtemp.*  # finally, remove a potentially leftover temporary folder at: /tmp/jtemp.XXXXXX 
```

Now run again: _$ jconsole_, and inside this J terminal run: _install 'qtide'_

<br/>

Inside the J terminal, running _install 'all'_ should now install the full set of addons that the _jinstall.sh_ script may not have reach yet.

Alternatively, if you don't want to pull in the heavy Chromium-based _WebEngine_ dependency, you can switch to the **slim JQt binary**, which skips _WebEngine_, by running _install 'slim'_ inside the J terminal.

<br/>

### JQt Labs

A good resource to learn some J language are the interactive tutorials called _Labs_: [Guides/StudioForExplorers](https://code.jsoftware.com/wiki/Guides/StudioForExplorers)

Access them with double-clicking on the "jqt9.7" icon on the desktop to open **JQt**, the Qt IDE (Integrated Development Environment)) for J. Then select _Help_ --> _Studio_ --> _Labs..._, and here _An Idiosyncratic Introduction to J_ for example:

![plot](./jqt%209.7.1%2C%20An%20Idiosyncratic%20Introduction%20to%20J.png)

<br/>

The source code for the demo's etc. is located in subdirectories of the _**~/j9.7/addons**_ directory.

<br/>

If the "jqt9.7" icon on the desktop is not working, fixing the _Exec_ line to this helped me out:

```
Exec=/home/\<current user name\>/j9.7/bin/jqt
```

<br/>

## Supervised transpilations from Java sources with prompt coding and agentic coding

Learning from [Unaltered transpilations from SWI Prolog with agentic coding, and how not to conduct AI coding](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/04%20-%20logic%20programming/Lambda%20Prolog#unaltered-transpilations-from-swi-prolog-with-agentic-coding-and-how-not-to-conduct-ai-coding)
and [Is unattended AI coding leading to unmaintainable and unreadable software?](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/04%20-%20logic%20programming/Lambda%20Prolog#is-unattended-ai-coding-leading-to-unmaintainable-and-unreadable-software) at the SWI Prolog to Lambda Prolog transpilations, I did the Java to J transpilations more carefully.

<br/>

So, I started only with prompt coding with Google AI to transpile a comment stripped version of [RandomStreamsForPerfStats.java](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/01%20-%20imperative%20languages/Java/RandomStreamsForPerfStats.java) into J version [random_streams_for_perf_stats.ijs](./random_streams_for_perf_stats.ijs):

> Can you transpile a Java program into one of programming language J (https://code.jsoftware.com/wiki/Main_Page)? (here follows an almost completely comment stripped version of RandomStreamsForPerfStats.java)

Why Java this time and not Groovy as my usual source language?

I thought that with an exotic target language like J, I would better use a more verbose and common, but also similar language like Java:

- 101 (Java) versus 95 (Groovy) source lines of code, see at [Lines Of source Code (LOC): verbosity](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/10%20-%20Lines%20Of%20source%20Code%20(LOC)%3A%20verbosity#lines-of-source-code-loc-verbosity)

Then I only changed cosmetics and added more comments at Google AI's program version to improve my own understanding.

Google AI itself, and without me asking for it, did not implement the definitions of strings _bitsXStr_ and _bitsHexStr_ inside some "masterloop", which just doesn't exist in the J implementation:

```
...
  step =. m | c + a * ]
  x    =. step ^: (i. END) x0

  bitsXStrTotal   =. , '01' {~ (16 # 2) #: x
  bitsHexStrTotal =. , '0123456789abcdef' {~ (4 # 16) #: x
...
```

This is a **major aberration** from all other implementations of the "speed part" of the microbenchmark program, and thus the complete microbenchmark program!
However, I think that this is a justified shortcut in order to get a very idiomatic J implementation of the microbenchmark program.

<br/>

Only then I turned to agentic coding, again with OpenCode, OpenRouter and Meta's Muse Ember's 1.1 (when Free), and asked for this job:

> J script (https://github.com/jsoftware/jsource) ./random_streams_for_perf_stats.ijs is the first part of transpiled Java program ./RandomBitstringAndFlexiblePasswordGenerator.java.
>
> Now the job is to transpile the rest of ./RandomBitstringAndFlexiblePasswordGenerator.java into a J script.
>
> So, script ./random_streams_for_perf_stats.ijs shall serve as a basis for this job.
>
> Keep the terminal output of the Java program faithfully and also its architecture and names, here for only positive outcomes for example:
>
> $ java RandomBitstringAndFlexiblePasswordGenerator.java
>
>   
>
> generating a random bit stream...
>
> Bit stream has been written to disk under name:  random_bitstring.bin
> 
> Byte stream has been written to disk under name: random_bitstring.byte
>
>
> Password of 12 printable chars OK? 'y' or another integer number >= 8: y
>
> 
> Do you want me to use special characters like .;,+*... ? 'y' or 'n': y
>
> Your password of 12 characters is: R~)3,FL2_[3N
> 
> $
>
> Run the J script like this:
>
> $ jconsole ./random_bitstring_and_flexible_password_generator.ijs

<br/>

After 6 minutes and a context of 121,560 tokens with 213.6 tok/s, I got a working J script, which needed one more prompt because of:

> J script ./random_bitstring_and_flexible_password_generator.ijs works, but it's not using regular expressions for alnum_re and print_re like in the original Java program ./RandomBitstringAndFlexiblePasswordGenerator.java
> 
> But the J language has a script which defines regular expression utilities at: https://github.com/jsoftware/jsource/blob/master/jlibrary/system/main/regex.ijs
> 
> So, could you please use these regular expression utilities to refactor these and their following definitions in the J script?
> 
>   alnum_re =. '0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz'
>
>   print_re =. (33 + i. 94) { a.
>
>   pattern  =. alnum_re
>
>   if. WITH_SPECIAL_CHARS do. pattern =. print_re end.

<br/>

After this prompt, I got a J script implementation I naively deemed to be OK. (It was not!)

Though, global definitions like for example:

```
  END =. 62500  NB. 62500 for exactly 1M binary digits
```

..should be located outside of the _main_ function like in other implementations if possible.
But since these definitions are only located inside a public class in Java (and thus Groovy), they have been consequently placed inside a _main_ function by the AI coding agent.
I didn't ask OpenCode to change this minor issue into something like this for example:

```
END =: 62500  NB. 62500 for exactly 1M binary digits; here a global END outside of main
```
  
<br/>

It's nice to see that also J can make use of the PCRE2 (Perl Compatible Regular Expressions, version 2) library at [regex.ijs](https://github.com/jsoftware/jsource/blob/master/jlibrary/system/main/regex.ijs).

<br/>

## Low-level user defined function _read_line_

After the Pony implementation at user defined function [read_line_as_string()](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/blob/main/03%20-%20source%20code/01%20-%20imperative%20languages/Pony/random_bitstring_and_flexible_password_generator.pony#L395), we see another low-level implementation of reading user input at the terminal into a string:

```
flush_stdout_spec =: (unxlib 'c') , ' fflush > i x'
read_stdin_spec   =: (unxlib 'c') , ' read x i *c i'
read_line_eof     =: 0

read_line =: 3 : 0
  flush_stdout_spec cd 0
  read_line_eof =: 0
  line =. ''
  while. 1 do.
    r =. read_stdin_spec cd 0 ; (1$' ') ; 1
    if. (>{. r) <: 0 do.
      read_line_eof =: 1
      break.
    end.
    ch =. > 2 {:: r
    if. ch = LF do. break. end.
    line =. line , ch
  end.
  line
)
```

Here's the explicit statement that conjunction _1!:1 1_ does not work within a script:

> 1 read from the keyboard (does not work within a script)

from [Files 1!:](https://www.jsoftware.com/help/dictionary/dx001.htm)

In the whole J sources, I didn't find any alternative script example on how to read user input at the terminal/console into a variable.
So, it looks like that above low-level solution, which is tapping into "UNIX" C sources with shared library [unxlib 'c'](https://code.jsoftware.com/wiki/Standard_Library/unxlib#unxlib), is the only viable solution at the moment.

<br/>

## Again AI slop

Only when documenting the random seeding in the J script at [Sources of a random seed](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/45%20-%20sources%20of%20a%20random%20seed#sources-of-a-random-seed), I slowly found out the original, AI based solution only accidentally worked in Linux and in Windows:

```
  NB. Seed RNG from /dev/urandom (8 bytes), falling back to session timer with 6!:1 on non-Unix systems:
  seed =. ([: 256&#. a. i. [: 1!:11 '/dev/urandom' ; 0 8"_ ) :: ([: <. 1000 * 6!:1) ''
```

This is now my working quality solution for Linux and for Windows. Nothing else needed to be changed in the J scripts:

```
  seed =. ([: 256&#. a. i. [: 2!:0 'head -c 6 /dev/urandom'"_) :: ([: <. 6!:9) ''
```

<br/>

Here's the partly commented development code, which hopefully got me the final solution as shown just above in the local _seed_ assignment:

```
  NB. Seed RNG from /dev/urandom (8 bytes), falling back to session timer with 6!:1 on non-Unix systems:
  NB. seed =. ([: 256&#. a. i. [: 1!:11 '/dev/urandom' ; 0 8"_ ) :: ([: <. 1000 * 6!:1) ''  NB. original AI solution
  NB. 2026-12-25, me: the first part is not working, but the seed assignment was saved by its second part!
  NB. => new solution by me:
  NB. seed =. <. 6!:9 ''  NB. this works in Linux too!
  NB. for example:           seed = 1798153530272868
  NB. and 1 sec sleep later: seed = 1798153531304847, so this is the microseconds value since the Unix Epoch
  NB.
  NB. Google AI:
  NB. seed =. ([: 256&#. a. i. [: 2!:0 'head -c 8 /dev/urandom'"_) ''
  NB. this works now, but numbers can be float, which doesn't work for later seeding at: 9!:1 seed
  NB. for example: seed = 3986008378099603860, seed = 1.52518e19, ...
  NB. next solution:
  NB. seed =. ([: 256&#. a. i. [: 2!:0 'head -c 6 /dev/urandom'"_) ''
  NB. => max value should be only ~256^6 = 281474976710656
  NB. alternative by Google AI for full integer range without a potential conversion into a float number:
  NB.   seed =. ([: _2&(3!:4) [: 2!:0 'head -c 8 /dev/urandom'"_) ''
  NB.
  NB. now both parts together, for Linux and Windows:
  seed =. ([: 256&#. a. i. [: 2!:0 'head -c 6 /dev/urandom'"_) :: ([: <. 6!:9) ''

  NB. for testing in Windows 11:
  NB. seed_win =. <. 6!:9 ''
  NB. Retrieves the current value of the performance counter, which is a high resolution (<1µs) time stamp
  NB. since the Windows 11 system started
  NB. https://learn.microsoft.com/en-us/windows/win32/api/profileapi/nf-profileapi-queryperformancecounter
  NB. echo 'seed_win = ', ": seed_win  NB. for testing
  NB. seed_win_1 =. <. 6!:8 ''  NB. for testing: returns the counter ticks per second, here: 10000000
  NB. for example: seed_win = 409646477673 => 409646477673 / 10000000 = ~40965 seconds since this Win11 system started
  NB. echo 'seed_win_1 = ', ": seed_win_1  NB. for testing
  NB. seed =. seed_win  NB. for testing

  echo 'seed = ', ": seed  NB. for testing

  9!:1 seed
```

<br/>

2026-12-30: when I asked for transpilations of the complete microbenchmark program from J into APL, doing it locally and also with the help of "Big AI", I found another bug in the J implementations:

- when the user (wrongly) entered '4' (characters) as his target password length, this number, or any other positive integer number lower than 8, was taken over as the new proposal when asked again:

```
...
Password of 12 printable chars OK? 'y' or another integer number >= 8: 4 
enter an integer number >= 8 or 'y'

Password of 4 printable chars OK? 'y' or another integer number >= 8: y

Do you want me to use special characters like .;,+*... ? 'y' or 'n': n

Your password of 4 characters is: Vrd4
$
```

I fixed this bug now manually to this:

```
  ...
  NB. N_CHAR =. 12  NB. 2026-12-30: redundant now
  answer =. 0
  while. -. answer do.
    N_CHAR =. 12  NB. 2026-12-30: always start with this default number
    stdout LF , 'Password of ' , (": N_CHAR) , ' printable chars OK? ''y'' or another integer number >= 8: '
    ...
```

I will now add invalid user input of only 4 characters for a password as a new test case in all existing language implementations!

<br/>

## J also in Windows

I also installed J version 9.7 on my Windows 11 PC (for my Windows user only) to see how that goes: [System/Installation/J9.7/AIO](https://code.jsoftware.com/wiki/System/Installation/J9.7/AIO), with AIO = All-in-One

J as an interpreted language should be portable, at least to some extent (+):

> J is written in portable C and is available for Windows, Linux, Mac, iOS, Android and Raspberry Pi.

J script [random_streams_for_perf_stats.ijs](./random_streams_for_perf_stats.ijs) just works in both operating systems (OS's), Linux and Windows unmodified.

<br/>

But until now, the complete microbenchmark program in J script didn't work in Windows because the user dialog was only low-level coded for Linux (see above), not Windows.

So, I asked Google AI to get me a version for both operating systems (OS's), Linux and Windows. After a couple of prompts I got a working solution:

```
read_line_eof =: 0

3 : 0 ''
if. IFWIN do.
  get_std_handle  =: 'kernel32 GetStdHandle > x i'
  flush_buf_spec  =: 'kernel32 FlushFileBuffers > i x'
  read_file_spec  =: 'kernel32 ReadFile i x *c i *i x'
  stdin_handle    =: get_std_handle cd _10  NB. STD_INPUT_HANDLE  = (DWORD)-10
  stdout_handle   =: get_std_handle cd _11  NB. STD_OUTPUT_HANDLE = (DWORD)-11
else.
  flush_stdout_spec =: (unxlib 'c') , ' fflush > i x'
  read_stdin_spec   =: (unxlib 'c') , ' read x i *c i'
end.
''
)

read_line =: 3 : 0
  read_line_eof =: 0
  line =. ''
  if. IFWIN do.
    flush_buf_spec cd stdout_handle
    while. 1 do.
      r =. read_file_spec cd stdin_handle ; (1$' ') ; 1 ; (,0) ; 0
      ok =. > 0 { r
      n  =. > 4 { r
      if. (ok = 0) +. (n <: 0) do.
        read_line_eof =: 1
        break.
      end.
      ch =. > 2 {:: r
      if. ch = CR do. continue. end.
      if. ch = LF do. break. end.
      line =. line , ch
    end.
  else.
    flush_stdout_spec cd 0
    while. 1 do.
      r =. read_stdin_spec cd 0 ; (1$' ') ; 1
      if. (>{. r) <: 0 do.
        read_line_eof =: 1
        break.
      end.
      ch =. > 2 {:: r
      if. ch = LF do. break. end.
      line =. line , ch
    end.
  end.
  line
)

...
    answer_str =. dltb (read_line '')  NB. Google AI: dltb = delete leading and trailing blanks, a standard lib verb
...    
```

<br/>

I didn't bother with JQt, and instead run both J scripts on the Windows version of the J console.

For efficiency, I opened a **PowerShell** (PS) in my Windows J project directory (which is not a JQt project directory), and ran there:

```
PS ...> C:\users\<my user>\appdata\local\programs\j9.7\bin\jconsole.exe .\random_streams_for_perf_stats.ijs

generating a random bit stream...
Bit stream has been written to disk under name:  random_bitstring.bin
Byte stream has been written to disk under name: random_bitstring.byte
PS ...> $s = Get-Content -Raw .\random_bitstring.byte; $s.Substring(0, [Math]::Min(10, $s.Length))
6c66255e20
PS ...> C:\users\<my user>\appdata\local\programs\j9.7\bin\jconsole.exe .\random_streams_for_perf_stats.ijs

generating a random bit stream...
Bit stream has been written to disk under name:  random_bitstring.bin
Byte stream has been written to disk under name: random_bitstring.byte
PS ...> $s = Get-Content -Raw .\random_bitstring.byte; $s.Substring(0, [Math]::Min(10, $s.Length))
c74d4b0311
PS ...> 
```

Apparently, the fallback possibility for a random seed is indeed working in a non-Linux OS, here Windows 11 (repeated runs yield a different, random byte stream).

<br/>

Remember that in case of a J script problem during its execution, just enter _**exit 0**_, or so, to  close the J Console cleanly.

<br/>

### The whole beauty of the complete microbenchmark program in J for Linux and Windows

![plot](./random_bitstring_and_flexible_password_generator_beautification%2C%20gruvbox-light%20c.png)

Made with https://hilite.me/ --> Language: J -->  Style: gruvbox-light

<br/>

##_end
