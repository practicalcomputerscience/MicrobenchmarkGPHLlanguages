> [!NOTE]
> This page got a bit out of control.
> 
> Everything after chapter "Installation and compilation tips" is about _agentic coding_, and not really about Tcl anymore. For me, the Tcl language has just become a good test case for agentic coding. Tcl is not really your "plain vanilla" programming language, though it's an "academically correct" language.

LLM = [Large Language Model](https://en.wikipedia.org/wiki/Large_language_model)

<br/>

# Tcl

https://www.tcl-lang.org/

---

Table of contents:

- [Idea of Tcl](#idea-of-tcl)
- [Installation and compilation tips](#installation-and-compilation-tips)
- [Tcl is a demanding programming language for small, local LLM's, but doable in 2026 even on older hardware!](#tcl-is-a-demanding-programming-language-for-small-local-llms-but-doable-in-2026-even-on-older-hardware)
- [Welcome to configuration hell: why the PowerShell transpilation job (initially) ran much better in the old RTX 3050 machine than in the new RTX 5060 machine](#welcome-to-configuration-hell-why-the-powershell-transpilation-job-initially-ran-much-better-in-the-old-rtx-3050-machine-than-in-the-new-rtx-5060-machine)
- ["Combo tuning" for the model + coding agent combination](#combo-tuning-for-the-model--coding-agent-combination)
- [Strata-OpenCode connectivity the easy way](#strata-opencode-connectivity-the-easy-way)
- [A little model benchmarking with the Strata-OpenCode combo](#a-little-model-benchmarking-with-the-strata-opencode-combo)

<br/>

---

## Idea of Tcl

TCL (originally "Tool Command Language") influenced the design of
[PHP](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/05%20-%20web%20programming/05c%20-%20PHP%20on%20the%20Zend%20Engine%20virtual%20machine#php)
and [PowerShell](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/01%20-%20imperative%20languages/PowerShell#powershell),
and thus should be included in my list of tested languages.

I think that Tcl is an interesting alternative to [Perl 5](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/01%20-%20imperative%20languages/Perl%205#perl-5) as a scripting language, and same like PowerShell, I think it's also an underrated language:

From [Features and Benefits](https://www.tcl-lang.org/about/features.html): 

> The most important reason why people use Tcl is that it gets their job done faster. In many cases you can implement applications 5-10x faster with Tcl than with other languages, especially if the application involves GUIs, string-handling, or integration.

<br/>

## Installation and compilation tips

I also tested latest version 9.0.3 (as of 2026-06-19), along with long term version 8.6, which ships with many Linux distributions out of the box.

I compiled this new version from sources (https://www.tcl-lang.org/software/tcltk/download.html) (on a different platform), only to notice that it's about 8% slower than established version 8.6
at the speed part of the microbenchmark program: [random_streams_for_perf_stats.tcl](./random_streams_for_perf_stats.tcl) (still with _set_ instead of _list_ for the random integer numbers)

Tcl version 9 looks like a significant step in language modernization: https://www.tcl-lang.org/software/tcltk/9.0.html

<br/>

---

Update 2026-12-05/.../08:

## Tcl is a demanding programming language for small, local LLM's, but doable in 2026 even on older hardware!

I had a **local** prompt coding job for open-weight models _qwen2.5-coder:7b_ and _qwen2.5-coder:14b_ (which are not producing better code on a RTX 5060 Ti graphics card (gpu) with 16 GB of Video RAM (VRAM) according to my experience), being run with local inference engine [Ollama](https://ollama.com/) (version 0.40.19).

By the way: the Qwen2 series, "comprising 0.5 to 72 billion parameter models", has been published in the second half of 2024: [Qwen2 Technical Report](https://huggingface.co/papers/2407.10671), so something like "really old" in December 2026 already.

The job was just to transpile this working PowerShell script named _exe_times_stats.ps_, itself being created by local prompt coding with _qwen2.5-coder:7b/14b_ with my cosmetic enhancements, into a Tcl script:

```
param (
    [Parameter(Mandatory=$true)]
    [int]$n,
    
    [Parameter(Mandatory=$true)]
    [string]$program
)

# Initialize arrays to store execution times
$executionTimes = @()

# Loop to run the program multiple times
for ($i = 0; $i -lt $n; $i++) {
    # Start the stopwatch
    $sw = [System.Diagnostics.Stopwatch]::StartNew()
    
    # Execute the program
    & $program
    
    # Stop the stopwatch
    $sw.Stop()
    
    # Store the execution time in milliseconds
    $executionTimes += $sw.Elapsed.TotalMilliseconds
}

# Calculate mean execution time
$meanTime = [math]::Round(($executionTimes | Measure-Object -Average).Average, 3)

# Calculate standard deviation
$stdDeviation = [math]::Round([math]::Sqrt(($executionTimes | Measure-Object -Sum { ($_ - $meanTime) * ($_ - $meanTime) }).Sum / $n), 3)

# Output the results
Write-Host "`n============================="  # me, 2026-12-05
Write-Host "Number of program runs: $n"       # me, 2026-12-05
Write-Host "Mean execution time: $meanTime ms"
Write-Host "Standard deviation: $stdDeviation ms"
```

Run this script like this for example:

```
$ pwsh ./exe_times_stats.ps -n 10 -program ./random-streams-for-perf-stats_Koka

generating a random bit stream...
Bit stream has been written to disk under name:  random_bitstring.bin
Byte stream has been written to disk under name: random_bitstring.byte
...

=============================
Number of program runs: 10
Mean execution time: 27.585 ms
Standard deviation: 3.755 ms
$
```

Long story short: using _qwen2.5-coder:7b_ or _qwen2.5-coder:14b_ (without any special configuration) could not do this tanspilation job within a reasonable amount of time. After iteration number 4 or so I gave up.

<br/>

But then I discovered the local [Strata](https://github.com/Niko1221/Strata/tree/main) inference engine!

It even allowed me to use my older NVIDIA RTX 3050 graphics card with only 6 GB of VRAM (DDR6) from February 2024 (*) in a system with 32 GB of RAM (DDR5) for _agentic coding_.

Although, Ollama is also usable for agentic coding, but with Ollama the model must completely fit into the VRAM (as of December 2026 and as I understand it); Strata allows to additionally use **system RAM**, which allows to run much bigger LLM's on local hardware:

```
$ sudo apt update  # if not done, get a compatible NVIDIA driver ready for the discrete graphics card
$ sudo ubuntu-drivers list
…
$ sudo ubuntu-drivers install
...  # this may take some time
$ sudo reboot
<rebooting your system>
```

After the reboot, or at least now otherwise, run this command to check the presence of a NVIDIA driver:

```
$ nvidia-smi
```

![plot](./local%20LLM%2C%20OpenCode%20with%20Strata%2C%202026-12-07%20--%20nvidia-smi.png)

```
$ strata update  # do this if Strata is already installed, but was missing a NVIDIA driver
...  # this may take a while
$ curl -fsSL --connect-timeout 15 --max-time 120 \  # download Strata
https://github.com/Niko1221/Strata/releases/latest/download/install.sh -o install.sh
$ sh install.sh  # install Strata
$ echo 'export PATH="$HOME/.local/bin:$PATH"' >> ~/.bashrc  # add the path to Strata
$ source ~/.bashrc  # activate expanded $PATH
$ strata launch --family inkling-2-mini --model sq-20 --context 32k  # download and start this model interactively in the TUI
...  # this download and installation of 20 GB may take a while
```

As shown in the hopefully now opened TUI (Terminal-based User Interface), the resources Strata is using right now should be indicated:

![plot](./local%20LLM%2C%20OpenCode%20with%20Strata%2C%202026-12-07%20--%20strata%20launch.png)

Here's the background of this very modern model: [Inkling 2 Mini Model Card](https://thinkingmachines.ai/model-card/inkling-2-mini/), just released in November 2026.

<br/>

Open a second terminal to allow Strata to monitor your system setup permanently at this TUI in the first terminal.
So, run these commands in the second terminal:

```
$ curl -fsSL https://opencode.ai/v2/install | bash  # install AI coding agent OpenCode
...
$ exec $SHELL # activate the updated $PATH environment variable
$ opencode --version  # just a version check
opencode v2.4.5
$
```

<br/>

Everything should be ready now for agentic coding, so give OpenCode this allegedly simple and clear task (~):

```
$ opencode run "Transpile Powershell script ./exe_times_stats.ps into a Tcl script with the same functionality." < /dev/null
...  # OpenCode is working...
$
```

The standard input redirection _< /dev/null_ at the end of this command prevents OpenCode from hanging while waiting for standard input,
because the very first run of OpenCode may take some time while it downloads its initial plugin (adapted from Google AI).

<br/>

Be aware that OpenCode is quite sophisticated already, almost too clever sometimes for my taste.
For example, while generating a new _exe_times_stats.tcl_ script, it may look around for **existing** _*.tcl_ scripts, and check also their content, even though you didn't ask for it!
And these potentially existing scripts may have an influence on the newly generated script.

<br/>

Two minutes later or so (I didn't stopwatch OpenCode's exact execution time, but it was decently low), OpenCode got me Tcl script _exe_times_stats.tcl_, including instructions how to run it flexibly:

```
...
Output matches the original's layout and formatting (only the measured timings differ, as expected). The port is complete and verified.

**Created `~/Local_LLM/exe_times_stats.tcl`** — a Tcl 8.6 port of `exe_times_stats.ps`.

Usage:

### bash  -- I replaced the triple backtick marks with ### characters, here and everywhere else in OpenCode's terminal output to show the intended ouput
./exe_times_stats.tcl <n> <program>
# or, matching the PowerShell parameters:
./exe_times_stats.tcl -n <n> -program <program>
###

Translation notes:

- **Timing**: replaced `System.Diagnostics.Stopwatch` with `clock microseconds`, then converts to milliseconds.
- **Execution**: `exec $program <@stdin >@stdout 2>@stderr` runs the program as a single command token (like `& $program`) with inherited streams, so child output appears on the console identically.
- **Statistics**: mean and standard deviation use the same formula (`sqrt(sum((x-mean)²)/n)`), rounded to 3 decimals. The original computes the deviation around the *already-rounded* mean; the port preserves that behavior.
- **Error handling**: a non-zero exit status is ignored (PowerShell doesn't treat it as an error there), while an unlaunchable program prints a warning and the loop continues, mirroring PowerShell's non-terminating error.
- **Output**: same leading blank line, separator, labels, and PowerShell-style number rendering (trailing zeros stripped, e.g. `12.5 ms`, `0 ms`).
- **Additions**: input validation (`n` must be a positive integer) and `-h/--help`.

The original `.ps` file was left untouched.
$
```

Let's test it:

```
$ tclsh ./exe_times_stats.tcl -n 10 -program ./random-streams-for-perf-stats_Koka

generating a random bit stream...
Bit stream has been written to disk under name:  random_bitstring.bin
Byte stream has been written to disk under name: random_bitstring.byte
...

=============================
Number of program runs: 10
Mean execution time: 25.189 ms
Standard deviation: 1.073 ms
$ 
```

Perfect.

<br/>

In case that there would have been a need to generate a Tcl script like this **from scratch**, my prompt for OpenCode would look like shown below.

But first, make OpenCode to "unlearn" everything it may have learned so far from prior sessions (this is totally my own, speculative idea) to see how it could handle the Tcl coding job from scratch. So, you may list prior sessions:

```
$ opencode session list
...
ses_db23227a4ffeldlZA4cX1RhOkr  Tcl execution time statistics   12/7/2026, 1:02:14 AM  # press [q] to quit
$ 
```

Delete them like this:

```
$ opencode session list --format json | jq -r '.[].id' | xargs -r -n1 opencode session delete
...
Session ses_db23227a4ffeldlZA4cX1RhOkr deleted
$
```

I close this terminal now and start with a new one, just to be sure (+):

```
$ opencode run "Make a Tcl script which measures the mean execution time of an executed program. \
Also calculate the standard deviation of measured execution times. \
Indicate measured times with three fractional digits. \
Indicate the number of program runs. \
The unit of shown time values is milliseconds. \
Run and test this script with tclsh and time measured program ./random_streams_for_perf_stats_Koka before finishing. \
A script run should look like this, where the user provides two arguments: \
tclsh exe_times_stats_scratch.tcl -n <number of program runs> -program <name of executed program>" < /dev/null
...
```

OpenCode got me Tcl script _exe_times_stats_scratch.tcl_, and even noticed an error in my prompt
(actually two, since it understood also this original typo with an extra space character correctly: _- program <name of executed program>_):

```
...
Created `~/Local_LLM/exe_times_stats_scratch.tcl`.

It:
- Accepts `-n <runs>` and `-program <program>`
- Executes the program the requested number of times
- Prints every measured time with exactly three fractional digits
- Reports the run count, mean, and standard deviation in milliseconds
- Exits with a clear error if the program cannot be run

Usage:

### bash
tclsh exe_times_stats_scratch.tcl -n <number of program runs> -program <program>
###

Tested with `tclsh` 8.6.17:

### text
$ tclsh exe_times_stats_scratch.tcl -n 5 -program ./random_streams_for_perf_stats_Koka

Run 1: 24.083 ms
Run 2: 23.790 ms
Run 3: 23.868 ms
Run 4: 23.516 ms
Run 5: 23.553 ms

=============================
Number of program runs: 5
Mean execution time: 23.762 ms
Standard deviation: 0.209 ms
###

Note: the existing binary was named `random-streams-for-perf-stats_Koka` (hyphens, not underscores). To make the requested command work literally, I created a symlink named `random_streams_for_perf_stats_Koka` pointing to it. Standard deviation uses the population formula `sqrt(sum((x - mean)^2) / n)`.
$
```

Let's test it:

```
$ tclsh exe_times_stats_scratch.tcl -n 5 -program ./random_streams_for_perf_stats_Koka

generating a random bit stream...
Bit stream has been written to disk under name:  random_bitstring.bin
Byte stream has been written to disk under name: random_bitstring.byte
Run 1: 24.456 ms

generating a random bit stream...
Bit stream has been written to disk under name:  random_bitstring.bin
Byte stream has been written to disk under name: random_bitstring.byte
Run 2: 24.586 ms
...

=============================
Number of program runs: 5
Mean execution time: 25.618 ms
Standard deviation: 1.332 ms
$
```

Different terminal output, but again perfect!

<br/>

## Welcome to configuration hell: why the PowerShell transpilation job (initially) ran much better in the old RTX 3050 machine than in the new RTX 5060 machine

Copying a Strata model from one machine to another with different hardware, or not, is desired with these big and bigger models.

I came to the conclusion that you can safely do this, but:

> [!NOTE]
> If things don't go well on the target machine, be it with different hardware or the same, with the same Strata and OpenCode combo with the same model, then something else is most probably wrong there.

<br/>

I spent a full day with experimenting, configuring and testing to try to find out why the quality of Tcl script generation on the new RTX 5060 target machine was so poor.

For hours, I could not replicate both success stories from the RTX 3050 machine, that is the Powershell script transpilation into a Tcl script (~) and writing a functionally equivalent Tcl script from scratch (+), see the prior chapter.

<br/>

At first, I was naively thinking that such a replication could only be a "walk in the park". Far from it!

The interaction between OpenCode and Strata is apparently very complex.

<br/>

In the end, it became clear to me (and Google AI), that the totally unacceptable outcomes from the RTX 5060 machine were rooted in its **bad configuration**,
even though I thought initially that I got everything right.

On the RTX 3050 machine, which I only configured after the RTX 5060 machine, I was just incredibly lucky to do installation and configuration of Strata and OpenCode right from start "correctly",
while on the RTX 5060 machine at first I had a messy, non-working setup, because I was naively installing the OpenCode AI coding agent with the npm package manager. So, be careful with Strata's
recommendations of what to do next potentially. These may not be the best configuration choices for your specific, local setup. It was then Google AI which finally helped me out with a solution for the Strata-OpenCode combo on the RTX 5060 machine.

<br/>

Google AI generally thought this about generating the Tcl script:

> Even on the exact same machine, running the exact same prompt twice with default temperature will sometimes produce the 165-line version with -n/-program flags and self-testing,
> and sometimes produce the shorter positional-argument version, unless your prompt explicitly specifies the exact requirements like -n/-program flags and tclsh verification.

These exact specifications are exactly the things I try to avoid. Because doing so is only moving the coding problem into a specification problem.

<br/>

This was then my solution (as of 2026-12-08) for both machines, with the RTX 3050 gpu and with the RTX 5060 gpu:

- having the same _opencode.json_ config file (made by Google AI, plus some modifications of mine) 
- having the same _AGENTS.md_ config file (made by Google AI, with a slight modification of mine),

..both located in hidden directory _~/.config/opencode_.

I had then an _opencode.json_ config file like this:

```
cat << 'EOF' > ~/.config/opencode/opencode.json
{
  "$schema": "https://opencode.ai/config.json",
  "model": "strata/qwen4-35b-a3b-ud-iq4_xs",
  "share": "disabled",
  "agent": {
    "build": {
      "tools": {
        "task": false
      }
    },
    "explore": {
      "steps": 3
    }
  },
  "providers": {
    "strata": {
      "package": "@opencode/ai/providers/openai-compatible",
      "settings": {
        "baseURL": "http://127.0.0.1:8080/v1",
        "apiKey": "strata-local"
      },
      "models": {
        "qwen3.8-flash-next-coder-iq1_m": {
          "name": "Qwen3.8-Flash-Next (Strata, local)",
          "type": "chat",
          "capabilities": {
            "tools": true,
            "input": [
              "text"
            ],
            "output": [
              "text"
            ],
            "reasoning": {
              "supported": true,
              "effort": [
                "low",
                "medium",
                "high"
              ],
              "toggle": true
            }
          },
          "compatibility": {
            "reasoningField": "reasoning_content"
          },
          "variants": [
            {
              "id": "none",
              "body": {
                "reasoning_effort": "none",
                "enable_thinking": false,
                "chat_template_kwargs": {
                  "enable_thinking": false
                },
                "temperature": 0.7,
                "top_p": 0.8,
                "top_k": 20,
                "presence_penalty": 1.5
              }
            },
            {
              "id": "low",
              "settings": {
                "reasoningEffort": "low"
              },
              "body": {
                "reasoning_budget_tokens": 512,
                "temperature": 0.6,
                "top_p": 0.95,
                "top_k": 20
              }
            }
          ],
          "limit": {
            "context": 32768,
            "input": 12288,
            "output": 4096
          }
        },
        "inkling-2-mini-sq-20": {
          "name": "Inkling 2 Mini SQv2-20 (Strata, local)",
          "tool_call": true,
          "reasoning": true,
          "interleaved": {
            "field": "reasoning_content"
          },
          "options": {
            "temperature": 0.15,
            "top_p": 0.9
          },
          "limit": {
            "context": 32768,
            "input": 98304,
            "output": 32768
          }
        },
        "inkling-2-mini-sq-15": {
          "name": "Inkling 2 Mini SQ-15 (Strata, local)",
          "tool_call": true,
          "reasoning": true,
          "interleaved": {
            "field": "reasoning_content"
          },
          "options": {
            "temperature": 0.15,
            "top_p": 0.9
          },
          "limit": {
            "context": 32768,
            "input": 98304,
            "output": 32768
          }
        },
        "qwen3.6-35b-a3b-ud-q4_k_xl": {
          "name": "Qwen3.6-35B-A3B (Strata, local)",
          "tool_call": true,
          "reasoning": true,
          "interleaved": {
            "field": "reasoning_content"
          },
          "options": {
            "temperature": 0.15,
            "top_p": 0.9
          },
          "limit": {
            "context": 32768,
            "input": 24576,
            "output": 8192
          }
        },
        "qwen4-35b-a3b-ud-iq4_xs": {
          "name": "Qwen4-35B-A3B (Strata, local)",
          "type": "chat",
          "capabilities": {
            "tools": true,
            "input": [
              "text"
            ],
            "output": [
              "text"
            ],
            "reasoning": {
              "supported": true,
              "effort": [
                "low",
                "medium",
                "high"
              ],
              "toggle": true
            }
          },
          "compatibility": {
            "reasoningField": "reasoning_content"
          },
          "variants": [
            {
              "id": "low",
              "settings": {
                "reasoningEffort": "low"
              },
              "body": {
                "reasoning_budget_tokens": 2048
              }
            },
            {
              "id": "none",
              "body": {
                "reasoning_effort": "none"
              }
            },
            {
              "id": "budget",
              "body": {
                "reasoning_budget_tokens": 4096
              }
            }
          ],
          "limit": {
            "context": 32768,
            "input": 28672,
            "output": 4096
          }
        }
      },
      "name": "Strata (local)"
    }
  },
  "compaction": {
    "auto": true,
    "buffer": 13672
  }
}
EOF
```

..and an _AGENTS.md_ config file like this:

```
cat << 'EOF' > ~/.config/opencode/AGENTS.md
- Always verify generated scripts or code by executing them in the shell before finishing.
- When wrapping or timing external CLI programs, inherit standard streams (`<@stdin >@stdout 2>@stderr`) so child console output is visible unless asked otherwise, and use high-resolution timers (`clock microseconds`) with floating-point arithmetic.
- Check the working directory for exact filenames if a referenced binary or file is not immediately found.
EOF
```

I think that this configuration file is not always considered; this may be model dependent.

<br/>

Finally, both machines, at least with the _Inkling-2-Mini-SQ-20_ model, and Strata in version 0.2.28 and OpenCode in version 2.4.5, should now show at many "not so big coding jobs" similar output behavior.

<br/>

### "Combo tuning" for the model + coding agent combination

I think there's definitely a need for some rough tuning at least (in _opencode.json_ for example) based on the **size of a coding job** and the available hardware.

For example: (1) to make efficient code generation for single file programs (in one language), the **context window** may not be set higher than 32k, at least with models _inkling-2-mini-sq-20_ and _qwen3.6-35b-a3b-ud-q4_k_xl_.

(2) you may additionally shut down or at least restrict **subagents**, which run the background jobs, here at _opencode.json_ (for the configuration of the OpenCode AI coding agent):

```
{
  ...
  "agent": {
    "build": {
      "tools": {
        "task": false
      }
    },
    "explore": {
      "steps": 3
    }
  },
  ...
}
```

<br/>

I'm convinced that those two settings, (1) and (2), were the real keys to success after lots of experimentation.

<br/>

### Strata-OpenCode connectivity the easy way

Theoretically and automatically setting up a successful connection between Strata and OpenCode should work like this (and succeeded with me at least once):

Start with downloading and installing a new model or with setting up an already existing model with the _strata_ command in Terminal #1:

```
$ strata launch <whatsoever or without to work interactively from start>
<change now to terminal #2 to keep the Strata TUI open at terminal #1>
$ strata connect opencode  # prints the proposed setup for ~/.config/opencode/opencode.json without changing it
$ strata connect opencode --write  # asks before saving and backs up anything it replaces
$ strata connect opencode --check  # tests a prompt and a tool call
…
Checking: one prompt and one tool call, sent the way this app sends them (this can take a minute).
PASS prompt: It answered: 'pong'. (1 s)
PASS tool call: It called get_weather with {"city": "Paris"}. (2 s)
$
```

The new or modified configuration should now be available at file _~/.config/opencode/opencode.json_

However, doing so is not a sure way to get acceptable code generation quality and swiftness according to my experience!

<br/>

So far, I did not follow Strata's advice (again) and did not install (again): _$ npm i -g opencode-ai_

<br/>

### A little model benchmarking with the Strata-OpenCode combo

<br/>

Language | model | wallclock time (1 run) | generated program or script working? | output quality of generated program or script: A=best
--- | --- | --- | --- | --- 
Tcl | inkling-2-mini-sq-20/32k context | 1m17.214s | yes | B (output of time measured program missing)
Tcl | qwen3.6-35b-a3b-ud-q4_k_xl/32k context | 0m49.680s | yes | B- (output of time measured program missing; mean value probably not calculated from microsecond values)
Tcl | qwen3.8-flash-next-coder-iq1_m/32k context | 5m54.662s | yes | A
Tcl | qwen4-35b-a3b-ud-iq4_xs/32k context | 2m8.351s | yes | A
Perl 5 | inkling-2-mini-sq-20/32k context | 0m32.412s | yes | A
Perl 5 | qwen3.6-35b-a3b-ud-q4_k_xl/32k context | 5m27.511s | yes | A 
Perl 5 | qwen3.8-flash-next-coder-iq1_m/32k context | 6m53.359s| no ("Missing $ on loop variable") | n.a.
Perl 5 | qwen4-35b-a3b-ud-iq4_xs/32k context | 0m12.485s | yes | A
Standard ML (Mlton) | inkling-2-mini-sq-20/32k context | 42m6.640s | yes | A
Standard ML (Mlton) | qwen3.6-35b-a3b-ud-q4_k_xl/32k context | 26m14.535s | yes | A
Standard ML (Mlton) | qwen3.8-flash-next-coder-iq1_m/32k context | 34m9.781s | no ("Error: Compaction summary reached the output token limit") | n.a.
Standard ML (Mlton) | qwen4-35b-a3b-ud-iq4_xs/32k context | 7m44.871s | yes | A

Development and testing happened on a desktop machine (with Ubuntu 26 LTS) with a NVIDIA RTX 5060 Ti gpu with 16 GB of VRAM (DDR7) and 32 GB of system RAM (DDR5) (with an Intel Core Ultra 7 270K PLUS cpu).

> [!CAUTION]
> Above wallclock times are only "indicative", since I (mostly) didn't do repeated code generation jobs of the same task! (Though, these time look plausible to me.)

<br/>

=> and the winner so far (as of 2026-12-09) is: **Qwen4-35B-A3B-UD-IQ4_XS** with a 32k context window (at Strata and _openconfig.json_) and about a size of **53 GB** (depending on configuration).

<br/>

Both models, Inkling 2 Mini Model and Qwen4-35B-A3B, are so called **Mixture of Experts** (MoE) models: [What Is Mixture of Experts? - Nvidia](https://www.nvidia.com/en-us/glossary/mixture-of-experts/)

The huge and also modern model _Qwen3.8-Flash-Next Coder IQ1_M_ (https://llm-bench.io/models/qwen3-8-flash-next-coder-iq1-m) was a dud on this system with its configuration, though I didn't tune it as initially offered by Strata (see below); I stopped using it.

<br/>

Here's a list of the results for the same coding jobs on my second and smaller "LLM" system (also with Ubuntu 26 LTS) with a NVIDIA RTX 3050 gpu with 6 GB of VRAM (DDR6) and 32 GB of system RAM (DDR5) (with an AMD Ryzen 5 9600X cpu):

Language | model | wallclock time (1 run) | generated program or script working? | output quality of generated program or script: A=best
--- | --- | --- | --- | --- 
Tcl | inkling-2-mini-sq-20/32k context | 3m25.723s | yes | B (output of time measured program missing)
Tcl | qwen4-35b-a3b-ud-iq4_xs/32k context | 2m20.430s | yes | B (output of time measured program missing)
Perl 5 | inkling-2-mini-sq-20/32k context | 2m46.300s | yes | A
Perl 5 | qwen4-35b-a3b-ud-iq4_xs/32k context | 0m55.752s | yes | A
Standard ML (Mlton) | inkling-2-mini-sq-20/32k context | 43m, then the Linux kernel killed Strata due to out-of-memory | yes | A
Standard ML (Mlton) | qwen4-35b-a3b-ud-iq4_xs/32k context | 15m14.478s | yes | A

Monolithic model _Qwen3.6-35B-A3B_ is already too big for the 6 GB of VRAM of a RTX 3050 card apparently, no matter in what configuration I tried.

<br/>

Notes: 

- for the scripts (Tcl and Perl 5), the coding task has been given like shown at prompt (+), including minor changes for another language than Tcl
- as a triple-check, all generated and working scripts and programs have also been tested successfully on a third, non-development Ubuntu 26 LTS machine
- model _Qwen3.8-Flash-Next Coder IQ1_M_ has not been tuned as offered by Strata (on both machines). Even the "fast tuning" would have cost another 20 minutes as predicted by Strata. I kept the parameter values in _opencode.json_ as mainly suggested by Google AI, and only set the context window also to 32k wide; this width seems to be like a sweet spot for short, single-file programs and scripts for this kind of desktop hardware and tools setup
- model _Qwen4-35B-A3B-UD-IQ4_XS_ was indicated by Strata as "fits" on both systems, and needs some decent preparation time after its initial loading; though I think it's worth this waiting; this procedure is only needed one time, so not even anymore after copying it to another system for example
- I also didn't tune model _Qwen4-35B-A3B-UD-IQ4_XS_ as suggested by Strata after its initially loading (on both machines)
- for the Standard ML (Mlton) program, the coding task has been provided like this (just change the model name when needed): 

```
opencode run --model strata/inkling-2-mini-sq-20 \
"Make a Standard ML program for the MLton compiler which measures the mean execution time of an executed program. \
Also calculate the standard deviation of measured execution times. \
Indicate measured times with three fractional digits. \
Indicate the number of program runs. \
The unit of shown time values is milliseconds. \
Run and test this program with time measured program ./random-streams-for-perf-stats_Koka before finishing. \
A program run should look like this, where the user provides two arguments: \
exe_times_stats_scratch_SML_MLton -n <number of program runs> -program <name of executed program> \
You may need to make a library file first, here named exe_times_stats_scratch_SML_MLton.mlb, \
to use functions inside a library of SML/NJ which are not automatically available to the MLton compiler: \
(* import libraries *) \
$(SML_LIB)/smlnj-lib/Util/smlnj-lib.mlb \
$(SML_LIB)/basis/basis.mlb  (* this order is important! *) \
(* program files *) \
./exe_times_stats_scratch_SML_MLton.sml" < /dev/null
```

<br/>

Some command beginnings (just for convenience):

```
$ opencode run --model strata/inkling-2-mini-sq-20 ...
$ opencode run --model strata/qwen3.6-35b-a3b-ud-q4_k_xl ...
$ opencode run --model strata/qwen3.8-flash-next-coder-iq1_m ...
$ opencode run --model strata/qwen4-35b-a3b-ud-iq4_xs ...
```

<br/>

<br/>

---

(*) how to find out the _exact_ version of a gpu in use?

A first command could be this:

```
$ nvidia-settings -q CUDACores -t
2304
$
```

The general gpu type can be read like this:

```
$ lspci -nn | grep -i -E 'vga|3d|display'
01:00.0 VGA compatible controller [0300]: NVIDIA Corporation GA107 [GeForce RTX 3050 6GB] [10de:2584] (rev a1)
0f:00.0 VGA compatible controller [0300]: Advanced Micro Devices, Inc. [AMD/ATI] Granite Ridge [Radeon Graphics] [1002:13c0] (rev c6)  # this is the cpu's internal gpu
$
```

Then there can be only one possibility, that is subtype _GA107-325-K2-A1_: [NVIDIA GA107](https://www.techpowerup.com/gpu-specs/nvidia-ga107.g988)

..which was released in February 2024: [NVIDIA GeForce RTX 3050 6 GB](https://www.techpowerup.com/gpu-specs/geforce-rtx-3050-6-gb.c4188)

<br/>

##_end
