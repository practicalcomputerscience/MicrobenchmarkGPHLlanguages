/*
random_bitstring_and_flexible_password_generator.goose

2026-12-13

build on Ubuntu 24 LTS: $ goose build random_bitstring_and_flexible_password_generator.goose --stats

run on Ubuntu 24 LTS:   $ ./random_bitstring_and_flexible_password_generator


$ goose --version
goose v2026.6 (runtime 7dae532b125a)
$


mostly transpiled from random_bitstring_and_flexible_password_generator.cpp with
Muse Ember 1.1 (free; Meta), OpenRouter and OpenCode, then manual fine-tuning.

*/


import std;
import os;
import regex;

const END: i64 = 62501; // 62501 for exactly 1M binary digits; val is immutable
// const END: i64 = 10; // for testing
const M1: i64 = END * 16;
const K250: i64 = END * 4;

const m: u32 = 65521; // = 2^16 - 15
const a: u32 = 17364;
const c: u32 = 0;

const file_bits_x = "random_bitstring.bin";
const file_bits_hex = "random_bitstring.byte";

// Goose's regex module has no POSIX classes, so the C++ patterns are spelled
// out with the equivalent byte ranges (for a single byte, [[:graph:]] is
// [!-~] and [[:alnum:]] is [0-9A-Za-z]):
// static const regex print_re("[[:graph:]]");  // 2026-06-17
// static const regex alnum_re("[[:alnum:]]");
var print_re = regex::compile("[!-~]");
var alnum_re = regex::compile("[A-Za-z0-9]");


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


    // make a password of N_CHAR printable chars: user input requested here
    var N_CHAR = 12;
    var answer = false;
    var answer_str: u8[>..] = [];
    // C++: char* endptr, tested as *endptr != '\0'. Goose's parse_int
    // returns a trailing bool with exactly that meaning (true iff the
    // whole string was consumed), kept here under the name endptr.
    var endptr = false;

    while !answer {
        N_CHAR = 12;
        write_stdout(str("\n\nPassword of ", N_CHAR, " printable chars OK? 'y' or another integer number >= 8: "));
        // flush_stdout();  // not needed acc. to my tests
        answer_str.clear();  // this is needed!
        read_line(answer_str);
        // Muse Ember 1.1:
        // End of input. C++ getline() fails here and the loop spins
        // forever re-asking; accepting the default of 12 instead
        // keeps the program from hanging on a closed stdin.

        if answer_str == "y" {
            answer = true;
        } else {
            // C++: N_CHAR = strtol(answer_str.c_str(), &endptr, 10);
            // trim_start matches strtol's leading-whitespace skip, and
            // parse_int still rejects any trailing junk, as *endptr did.
            let parsed, ok = parse_int(trim_start(answer_str));
            endptr = ok;
            if !endptr {
                write_stdout("enter an integer number >= 8 or 'y'");
            } else {
                N_CHAR = parsed;
                if N_CHAR < 8 {
                    write_stdout("enter an integer number >= 8 or 'y'");
                } else {
                    answer = true;
                }
            }
        }
    }
    // write_stdout(str("\nN_CHAR = ", N_CHAR));  // for testing

    var WITH_SPECIAL_CHARS = true;  // "true" default
    answer = false;
    while !answer {
        write_stdout("\nDo you want me to use special characters like .;,+*... ? 'y' or 'n': ");
        answer_str.clear();
        read_line(answer_str);

        if answer_str == "y" {
            answer = true;
        } else {
            WITH_SPECIAL_CHARS = false;
            answer = true;
        }
    }
    // write_stdout(str("\nWITH_SPECIAL_CHARS = ", WITH_SPECIAL_CHARS));  // for testing

    // C++: const regex& pattern = WITH_SPECIAL_CHARS ? print_re : alnum_re;
    // Goose binds the same choice as a reference, retargeted with `.=`.
    var pattern .= print_re;
    if !WITH_SPECIAL_CHARS { pattern .= alnum_re; }

    var pw_chars: u8[>..]  = [];
    var bin0:     u8[..17] = [];
    var bin0_0:   u8[..9]  = [];
    var bin0_1:   u8[..9]  = [];

    var i = 0;  // char counter for the password
    var j = 0;  // counter for x

    while i < N_CHAR {
        bin0.clear();
        format_int(bin0, x[j], 2, 16, '0');  // C++: format_to(bin0, "{:016b}", x[j]); bin0[16] = '\0'

        bin0_0.clear();
        bin0_0.append(bin0[..8]);  // C++: strncpy(bin0_0, bin0, 8); bin0_0[8] = '\0'
        bin0_1.clear();
        bin0_1.append(bin0[8..16]);  // C++: strncpy(bin0_1, bin0 + 8, 8); bin0_1[8] = '\0'

        let char0a, ok0 = parse_int(bin0_0, 2);  // C++: strtol(bin0_0, &endptr, 2); ok0 is always true here
        let char1a, ok1 = parse_int(bin0_1, 2);  // C++: strtol(bin0_1, &endptr, 2); ok1 is always true here

        var char0b = char0a as u8;  // C++: static_cast<char>(char0a)
        var char1b = char1a as u8;

        // C++ regex_match(char0c, pattern), with char0c a one-char string:
        var char0c: u8[..1] = [];
        char0c.push(char0b);
        var char1c: u8[..1] = [];
        char1c.push(char1b);

        if regex::matches(pattern, char0c) {
            pw_chars.push(char0b);
            i++;
        }

        if regex::matches(pattern, char1c) && i < N_CHAR {
            pw_chars.push(char1b);
            i++;
        }

        j++;
    }

    write_stdout(str("\nYour password of ", N_CHAR, " characters is: ", pw_chars, "\n"));

    exit(main_return_val);
}

// end of random_bitstring_and_flexible_password_generator.goose
