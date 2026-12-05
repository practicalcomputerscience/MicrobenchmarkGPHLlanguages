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

#### Tcl is not the favorite language of your (small) local LLM in 2026

Update 2026-12-05:

I had a **local** prompt coding job for open-weight models _qwen2.5-coder:7b_ and _qwen2.5-coder:14b_ (which is not better on a RTX 5060 Ti graphics card with 16 GB VRAM according to my experience),
being run with ollama (version 0.40.19).

The job was just to transpile this working PowerShell script, itself being created by local prompt coding with _qwen2.5-coder:7b/14b_ with my cosmetic enhancements, into a Tcl (8.6) script:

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
$ pwsh ./exe_times_stats_local_llm3.ps -n 10 -program ./random-streams-for-perf-stats_Koka

generating a random bit stream...
Bit stream has been written to disk under name:  random_bitstring.bin
Byte stream has been written to disk under name: random_bitstring.byte
...

=============================
Number of program runs: 10
Mean execution time: 30.315 ms
Standard deviation: 1.289 ms
$
```

Long story short: using _qwen2.5-coder:7b_ or _qwen2.5-coder:14b_ (without any special configuration) could not do this tanspilation job within a reasonable amount of time. After iteration number 4 or so I gave up. Asking Google AI gave me a cleanly working Tcl program right out of the box. But that was not the idea behind this transpilation test job.

<br/>

tbd: _$ ollama run qwen2.5-coder:14b-instruct-q8_0_

<br/>

##_end
