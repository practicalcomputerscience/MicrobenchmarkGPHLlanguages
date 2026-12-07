2026-12-05: work in progress

# Tcl

https://www.tcl-lang.org/

TCL (originally "Tool Command Language") influenced the design of
[PHP](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/05%20-%20web%20programming/05c%20-%20PHP%20on%20the%20Zend%20Engine%20virtual%20machine#php)
and [PowerShell](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/01%20-%20imperative%20languages/PowerShell#powershell),
and thus should be included in my list of tested languages.

I also tested latest version 9.0.3 (as of 2026-06-19), along with long term version 8.6, which ships with many Linux distributions out of the box.

I compiled this new version from sources (https://www.tcl-lang.org/software/tcltk/download.html) (on a different platform), only to notice that it's about 8% slower than established version 8.6
at the speed part of the microbenchmark program: [random_streams_for_perf_stats.tcl](tbd) (still with _set_ instead of _list_ for the random integer numbers)

Tcl version 9 looks like a significant step in language modernization: https://www.tcl-lang.org/software/tcltk/9.0.html

<br/>

I think that Tcl is an interesting alternative to [Perl 5](https://github.com/practicalcomputerscience/MicrobenchmarkGPHLlanguages/tree/main/03%20-%20source%20code/01%20-%20imperative%20languages/Perl%205#perl-5) as a scripting language, and same like PowerShell, I think it's also an underrated language:

From [Features and Benefits](https://www.tcl-lang.org/about/features.html): 

> The most important reason why people use Tcl is that it gets their job done faster. In many cases you can implement applications 5-10x faster with Tcl than with other languages, especially if the application involves GUIs, string-handling, or integration.

<br/>

<br/>

Update 2026-12-05:

#### Tcl is a demanding programming language for small, local LLM's, but doable in 2026 even on older hardware!

I had a **local** prompt coding job for open-weight models _qwen2.5-coder:7b_ and _qwen2.5-coder:14b_ (which are not producing better code on a RTX 5060 Ti graphics card (gpu) with 16 GB of Video RAM (VRAM) according to my experience), being run with local inference engine [Ollama](https://ollama.com/) (version 0.40.19).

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

It even allowed me to use my older NVIDIA RTX 3050 graphics card with only 6 GB of VRAM (DDR6) in a system with 32 GB of RAM (DDR5) for _agentic coding_.

Although, Ollama is also usable for agentic coding, but with Ollama the model must completely fit into the VRAM; Strata allows to additionally use **system RAM**, which allows to run much bigger LLM's on local hardware:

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
$ strata launch --family inkling-2-mini --model sq-20  # download and start this model interactively in the TUI
...  # this download and installation of 20 GB may take a while
```

As shown in the hopefully now opened TUI (Terminal-based User Interface), the resources Strata is using right now should be indicated:

![plot](./local%20LLM%2C%20OpenCode%20with%20Strata%2C%202026-12-07%20--%20strata%20launch.png)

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

Everything should be ready now for agentic coding, so give OpenCode this allegedly simple and clear task:

```
$ opencode run "Transpile Powershell script ./exe_times_stats.ps into a Tcl script with the same functionality." < /dev/null
...
$
```

tbd: result?

The terminal standard input redirection _< /dev/null_ prevents opencode from hanging while waiting for standard input,
because the very first run of opencode may take some time while it downloads its initial plugin (adapted from Google AI).

tbd: possible already?

```
$ tclsh exe_times_stats.tcl -n 5 -program ./random-streams-for-perf-stats_Koka
<tbd>
$
```

tbd: result?

Needed?

```
$ opencode run "Transpile Powershell script ./exe_times_stats.ps into a Tcl script with the same functionality. \
Indicate measured times with three fractional digits. \
Indicate the number of program runs. \
Time measurements are shown in milliseconds. \
Run and test the Tcl script with tclsh and time measured program ./random-streams-for-perf-stats_Koka before finishing. \
A script run should look like this, where the user provides two arguments: \
tclsh exe_times_stats.tcl -n <number of program runs> -program <name of executed program>" < /dev/null
...
$
```

<br/>

##_end
