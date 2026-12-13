/*
random_streams_for_perf_stats.goose

2026-12-12
2026-12-13: final branching for exit(main_return_val) is redudant: deleted


build on Ubuntu 24 LTS: $ goose build random_streams_for_perf_stats.goose --stats

run on Ubuntu 24 LTS:   $ ./random_streams_for_perf_stats
                        $ time ./random_streams_for_perf_stats => real	0m0.003s

                        $ sudo perf stat -r 20 ./random_streams_for_perf_stats
                        => 0.003015122 +- 0.000066619 seconds time elapsed  ( +-  2.21% )  (best out of 3)

                        inspecting the compiler's bounds-check elimination pass:
                        $ goose check --bce-lines ./random_streams_for_perf_stats.goose


$ goose --version
goose v2026.6 (runtime 7dae532b125a)
$


mostly transpiled from random_streams_for_perf_stats.cpp with Google AI,
then manual fine-tuning.

*/


import std;
import os;

const END: i64 = 62501; // 62501 for exactly 1M binary digits; val is immutable
// const END: i64 = 10; // for testing
const M1: i64 = END * 16;
const K250: i64 = END * 4;

const m: u32 = 65521; // = 2^16 - 15
const a: u32 = 17364;
const c: u32 = 0;

const file_bits_x = "random_bitstring.bin";
const file_bits_hex = "random_bitstring.byte";

fn main() {
    var main_return_val: i32 = 0;

    // Grow-only array on the data stack (replaces std::vector<int>)
    var x: u32[>..] = [];
    // x, bits_x, and bits_hex live on compiler-managed virtual-memory data stacks,
    // so each .push() and .append() is a single pointer bump
    // with no malloc calls or destructors at exit (Google AI)

    // Google AI alternative, maybe a little bit faster, but not so idiomatic:
    // Fixed-size array (u32[END]): direct indexed writes with zero length updates
    // Note: END * 4 bytes = ~250 KB on the C call stack (well within Linux's 8 MB default stack)
    // var x: u32[END] = [0; END];  // => a bit slower!

    var r = rng { random_seed() };
    // https://github.com/aardappel/goose/blob/master/stdlib/os.goose#L84
    // extern fn random_seed() -> u64 = "gs_os_random_u64";
    var seed = r.rand_int(m-1) + 1;  // rand_int(): uniform in [0, n)
    x.push(seed as u32);

    // Fixed-capacity inline buffers (u8[..16] / u8[..4]) work directly with format_uint
    var bits_x: u8[>..] = [];
    var bits_x_str: u8[..16] = [];
    // bits_x_str (u8[..16]) stays inline on the call stack,
    // reusing the same 20 bytes across all iterations

    var bits_hex: u8[>..] = [];
    var bits_hex_str: u8[..4] = [];


    print("\ngenerating a random bit stream...");
    for i in 1..END {
        let x_now = ((a * x[i - 1]) + c) % m;
        x.push(x_now);

        // Equivalent to std::format_to(bits_x_str, "{:016b}", x[i])
        bits_x_str.clear();
        format_uint(bits_x_str, x_now, 2, 16, '0');
        bits_x.append(bits_x_str);

        // Equivalent to std::format_to(bits_hex_str, "{:04x}", x[i])
        bits_hex_str.clear();
        format_uint(bits_hex_str, x_now, 16, 4, '0');
        bits_hex.append(bits_hex_str);
    }

    // write_stdout(str("\nbits_x = ", bits_x));  // for testing
    // write_stdout(str("\nbits_hex = ", bits_hex, "\n\n"));  // for testing


    // Write bit stream to disk
    if !write_file(file_bits_x, bits_x) {
        write_stderr(str("could not write to file: ", file_bits_x, " !\n"));
        main_return_val = 1;
    } else {
        print("Bit stream has been written to disk under name:  ", file_bits_x);
    }

    // Write byte stream to disk
    if !write_file(file_bits_hex, bits_hex) {
        write_stderr(str("could not write to file: ", file_bits_hex, " !\n"));
        main_return_val = 1;
    } else {
        print("Byte stream has been written to disk under name: ", file_bits_hex);
    }

    exit(main_return_val);
}

// end of random_streams_for_perf_stats.goose
