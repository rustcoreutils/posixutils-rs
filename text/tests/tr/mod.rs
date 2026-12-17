//
// Copyright (c) 2024 Jeff Garzik
// Copyright (c) 2024 Hemi Labs, Inc.
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

use plib::testing::{run_test, run_test_u8, TestPlan, TestPlanU8};

fn tr_test_binary(args: &[&str], test_data: &[u8], expected_output: &[u8]) {
    let str_args = args
        .iter()
        .map(|st| st.to_owned().to_owned())
        .collect::<Vec<_>>();

    run_test_u8(TestPlanU8 {
        cmd: "tr".to_owned(),
        args: str_args,
        stdin_data: test_data.to_owned(),
        expected_out: expected_output.to_owned(),
        expected_err: Vec::<u8>::new(),
        expected_exit_code: 0_i32,
    });
}

fn tr_test(args: &[&str], test_data: &str, expected_output: &str) {
    let str_args = args
        .iter()
        .map(|st| st.to_owned().to_owned())
        .collect::<Vec<_>>();

    run_test(TestPlan {
        cmd: "tr".to_owned(),
        args: str_args,
        stdin_data: test_data.to_owned(),
        expected_out: expected_output.to_owned(),
        expected_err: String::new(),
        expected_exit_code: 0_i32,
    });
}

fn tr_bad_arguments_failure_test(args: &[&str], expected_stderr: &str) {
    let str_args = args
        .iter()
        .map(|st| st.to_owned().to_owned())
        .collect::<Vec<_>>();

    run_test(TestPlan {
        cmd: "tr".to_owned(),
        args: str_args,
        stdin_data: String::new(),
        expected_out: String::new(),
        expected_err: expected_stderr.to_owned(),
        expected_exit_code: 1_i32,
    });
}

#[test]
fn test_tr_1() {
    tr_test(&["abcd", "[]*]"], "abcd", "]]]]");
}

#[test]
fn tr_2() {
    tr_test(&["abc", "[%*]xyz"], "abc", "xyz");
}

#[test]
fn tr_3() {
    tr_test(&["abcd", "xy"], "abcde", "xyyye");
}

#[test]
fn tr_4() {
    tr_test(&["abcd", "x[y*]"], "abcde", "xyyye");
}

#[test]
fn tr_5() {
    tr_test(&["-s", "a-p", "%[.*]$"], "abcdefghijklmnop", "%.$");
}

#[test]
fn tr_6() {
    tr_test(&["-s", "a-p", "[.*]$"], "abcdefghijklmnop", ".$");
}

#[test]
fn tr_7() {
    tr_test(&["-s", "a-p", "%[.*]"], "abcdefghijklmnop", "%.");
}

#[test]
fn tr_a() {
    tr_test(&["-s", "[a-z]"], "aabbcc", "abc");
}

#[test]
fn tr_b() {
    tr_test(&["-s", "[a-c]"], "aabbcc", "abc");
}

#[test]
fn tr_c() {
    tr_test(&["-s", "[a-b]"], "aabbcc", "abcc");
}

#[test]
fn tr_d() {
    tr_test(&["-s", "[b-c]"], "aabbcc", "aabc");
}

#[test]
fn tr_f() {
    tr_test(&["-d", "[=[=]"], "[[[[[[[[]]]]]]]]", "]]]]]]]]");
}

#[test]
fn tr_g() {
    tr_test(&["-d", "[=]=]"], "[[[[[[[[]]]]]]]]", "[[[[[[[[");
}

#[test]
fn tr_h() {
    tr_test(&["-d", "[:xdigit:]"], "0123456789acbdefABCDEF", "");
}

#[test]
fn tr_i() {
    tr_test(
        &["-d", "[:xdigit:]"],
        "w0x1y2z3456789acbdefABCDEFz",
        "wxyzz",
    );
}

#[test]
fn tr_j() {
    tr_test(&["-d", "[:digit:]"], "0123456789", "");
}

#[test]
fn tr_k() {
    tr_test(&["-d", "[:digit:]"], "a0b1c2d3e4f5g6h7i8j9k", "abcdefghijk");
}

#[test]
fn tr_l() {
    tr_test(&["-d", "[:lower:]"], "abcdefghijklmnopqrstuvwxyz", "");
}

#[test]
fn tr_m() {
    tr_test(&["-d", "[:upper:]"], "ABCDEFGHIJKLMNOPQRSTUVWXYZ", "");
}

#[test]
fn tr_n() {
    tr_test(
        &["-d", "[:lower:][:upper:]"],
        "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ",
        "",
    );
}

#[test]
fn tr_o() {
    tr_test(
        &["-d", "[:alpha:]"],
        "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ",
        "",
    );
}

#[test]
fn tr_p() {
    tr_test(
        &["-d", "[:alnum:]"],
        "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789",
        "",
    );
}

#[test]
fn tr_q() {
    tr_test(
        &["-d", "[:alnum:]"],
        ".abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789.",
        "..",
    );
}

#[test]
fn tr_r() {
    tr_test(
        &["-ds", "[:alnum:]", "."],
        ".abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789.",
        ".",
    );
}

#[test]
fn tr_s() {
    tr_test(
        &["-c", "[:alnum:]", "\n"],
        "The big black fox jumped over the fence.",
        "The\nbig\nblack\nfox\njumped\nover\nthe\nfence\n",
    );
}

#[test]
fn tr_t() {
    tr_test(
        &["-c", "[:alnum:]", "[\n*]"],
        "The big black fox jumped over the fence.",
        "The\nbig\nblack\nfox\njumped\nover\nthe\nfence\n",
    );
}

#[test]
fn tr_u() {
    tr_test(&["-ds", "b", "a"], "aabbaa", "a");
}

#[test]
fn tr_v() {
    tr_test(
        &["-ds", "[:xdigit:]", "Z"],
        "ZZ0123456789acbdefABCDEFZZ",
        "Z",
    );
}

#[test]
fn tr_w() {
    tr_test(
        &["-ds", "\u{350}", "\u{345}"],
        "\u{300}\u{301}\u{377}\u{345}\u{345}\u{350}\u{345}",
        "\u{300}\u{301}\u{377}\u{345}",
    );
}

#[test]
fn tr_x() {
    tr_test(
        &["-s", "abcdefghijklmn", "[:*016]"],
        "abcdefghijklmnop",
        ":op",
    );
}

#[test]
fn tr_y() {
    tr_test(&["-d", "a-z"], "abc $code", " $");
}

#[test]
fn tr_z() {
    tr_test(&["-ds", "a-z", "$."], "a.b.c $$$$code\\", ". $\\");
}

#[test]
fn tr_range_a_a() {
    tr_test(&["a-a", "z"], "abc", "zbc");
}

#[test]
fn tr_upcase() {
    tr_test(&["[:lower:]", "[:upper:]"], "abcxyzABCXYZ", "ABCXYZABCXYZ");
}

#[test]
fn tr_dncase() {
    tr_test(&["[:upper:]", "[:lower:]"], "abcxyzABCXYZ", "abcxyzabcxyz");
}

#[test]
fn tr_rep_2() {
    tr_test(&["a[b*512]c", "1[x*]2"], "abc", "1x2");
}

#[test]
fn tr_rep_3() {
    tr_test(&["a[b*513]c", "1[x*]2"], "abc", "1x2");
}

#[test]
fn tr_o_rep_2() {
    tr_test(&["[b*010]cd", "[a*7]BC[x*]"], "bcd", "BCx");
}

#[test]
fn tr_ross_1a() {
    tr_test(&["-cs", "[:upper:]", "[X*]"], "AMZamz123.-+AMZ", "AMZXAMZ");
}

#[test]
fn tr_ross_1b() {
    tr_test(&["-cs", "[:upper:][:digit:]", "[Z*]"], "", "");
}

#[test]
fn tr_ross_2() {
    // Modified expected output to match other implementations
    // "amzam" -> "amzamz"
    tr_test(
        &["-dcs", "[:lower:]", "n-rs-z"],
        "amzAMZ123.-+amz",
        "amzamz",
    );
}

#[test]
fn tr_ross_3() {
    tr_test(
        &["-ds", "[:xdigit:]", "[:alnum:]"],
        ".ZABCDEFzabcdefg.0123456788899.GG",
        ".Zzg..G",
    );
}

#[test]
fn tr_ross_4() {
    tr_test(&["-dcs", "[:alnum:]", "[:digit:]"], "", "");
}

#[test]
fn tr_ross_5() {
    tr_test(&["-dc", "[:lower:]"], "", "");
}

#[test]
fn tr_ross_6() {
    tr_test(&["-dc", "[:upper:]"], "", "");
}

#[test]
fn tr_repeat_0() {
    tr_test(&["abc", "[b*0]"], "abcd", "bbbd");
}

#[test]
fn tr_repeat_zeros() {
    tr_test(&["abc", "[b*00000000000000000000]"], "abcd", "bbbd");
}

#[test]
fn tr_repeat_compl() {
    tr_test(&["-c", "[a*65536]\n", "[b*]"], "abcd", "abbb");
}

#[test]
fn tr_repeat_xc() {
    tr_test(&["-C", "[a*65536]\n", "[b*]"], "abcd", "abbb");
}

#[test]
fn tr_no_abort_1() {
    tr_test(&["-c", "a", "[b*256]"], "abc", "abb");
}

#[test]
fn tr_d_space_n() {
    let input = "\
 54 68 69 73 20 69 73 20 61 20 73 75 69 74 65 20
 6f 66 20 52 75 73 74 2d 6e 61 74 69 76 65 20 63
 6f 72 65 20 63 6f 6d 6d 61 6e 64 20 6c 69 6e 65
 20 75 74 69 6c 74 69 65 73 20 28 63 70 2c 20 6d
 76 2c 0a 61 77 6b 2c 20 6d 61 6b 65 2c 20 76 69
 2c 20 2e 2e 2e 29 20 75 73 69 6e 67 20 50 4f 53
 49 58 2e 32 30 32 34 20 61 73 20 74 68 65 20 62
 61 73 65 6c 69 6e 65 20 73 70 65 63 69 66 69 63
 61 74 69 6f 6e 2e 0a
";

    let output = "\
546869732069732061207375697465206f6620527573742d6e617469766520636f726520636f6d6d616e64206c696e65207574696c74696573202863702c206d762c0a61776b2c206d616b652c2076692c202e2e2e29207573696e6720504f5349582e323032342061732074686520626173656c696e652073706563696669636174696f6e2e0a\
";

    tr_test(&["-d", r" \n"], input, output);
}

#[test]
fn tr_ignored_backslash() {
    tr_test(&["-d", r"\z"], "xyz", "xy");
}

#[test]
fn tr_escaped_backslash() {
    tr_test(&["-d", r"\\"], r"a\b\c", "abc");
}

#[test]
fn tr_octal_sequence() {
    tr_test(&["2", r"\44"], "123\n", "1$3\n");
}

#[test]
fn tr_octal_sequence_two() {
    tr_test(&["21", r"\44Z"], "123123\n", "Z$3Z$3\n");
}

#[test]
fn tr_reverse_order_simple() {
    tr_test(&["21", "AB"], "12\n", "BA\n");
}

#[test]
fn tr_duplicate_string1_character_precedence() {
    tr_test(&["AA", "CB"], "AAAA", "BBBB");
}

// Prevent regression to:
//
//    Error: Missing symbol after '['
#[test]
fn tr_left_square_bracket_literal() {
    tr_test(&["1", "["], "123", "[23");
}

// Prevent regression to:
//
//    Error: Missing '*' after '[' for symbol ':'
#[test]
fn tr_multiple_transformations() {
    tr_test(&["3[:lower:]", "![:upper:]"], "abc123", "ABC12!");
}

#[test]
fn tr_equiv_not_one_char() {
    tr_bad_arguments_failure_test(
        &["-d", "[=aa=]"],
        "tr: aa: equivalence class operand must be a single character\n",
    );
}

#[test]
fn tr_backwards_range_normal() {
    tr_bad_arguments_failure_test(
        &["-d", "b-a"],
        "tr: range-endpoints of 'b-a' are in reverse collating sequence order\n",
    );
}

#[test]
fn tr_backwards_range_backslash() {
    tr_bad_arguments_failure_test(
        &["-d", r"\t-\b"],
        r"tr: range-endpoints of '\t-\u{8}' are in reverse collating sequence order
",
    );
}

#[test]
fn tr_backwards_range_octal() {
    tr_bad_arguments_failure_test(
        &["-d", r"\045-\044"],
        "tr: range-endpoints of '%-$' are in reverse collating sequence order\n",
    );
}

#[test]
fn tr_backwards_range_mixed() {
    tr_bad_arguments_failure_test(
        &["-d", r"A-\t"],
        r"tr: range-endpoints of 'A-\t' are in reverse collating sequence order
",
    );
}

#[test]
fn tr_mixed_range() {
    tr_test(
        &["-d", r"\044-Z"],
        "$123456789ABCDEFGHIabcdefghi",
        "abcdefghi",
    );
}

#[test]
fn tr_two_ranges() {
    tr_test(&["ab12", r"\044-\045Y-Z"], "21ba", "ZY%$");
}

#[test]
fn tr_bad_octal_range() {
    tr_bad_arguments_failure_test(
        &["-d", r"\046-\048"],
        r"tr: range-endpoints of '&-\u{4}' are in reverse collating sequence order
",
    );
}

#[test]
fn tr_bad_x_n_construct_decimal() {
    tr_bad_arguments_failure_test(
        &["-d", "[a*100000000000000000000]"],
        "tr: invalid repeat count '100000000000000000000' in [c*n] construct\n",
    );
}

#[test]
fn tr_bad_x_n_construct_octal() {
    tr_bad_arguments_failure_test(
        &["-d", "[a*010000000000000000000000]"],
        "tr: invalid repeat count '010000000000000000000000' in [c*n] construct\n",
    );
}

#[test]
fn tr_bad_x_n_construct_non_decimal_non_octal() {
    tr_bad_arguments_failure_test(
        &["-d", "[a*a]"],
        "tr: invalid repeat count 'a' in [c*n] construct\n",
    );
}

#[test]
fn tr_trailing_hyphen() {
    tr_test(&["ab", "c-"], "abc123", "c-c123");
}

#[test]
fn tr_backslash_range() {
    tr_test(
        &["1-9", r"\b-\r"],
        r"\ 987654321 -",
        "\\ \x0D\x0D\x0D\x0D\x0C\x0B\x0A\x09\x08 -",
    );
}

#[test]
fn tr_fill_with_last_char() {
    tr_test(&["1-34-8", "A-C!"], "987654321", "9!!!!!CBA");
}

#[test]
fn tr_octal_above_one_byte_value() {
    let args = &["-d", r"\501"];

    let str_args = args
        .iter()
        .map(|st| st.to_owned().to_owned())
        .collect::<Vec<String>>();

    run_test(TestPlan {
        cmd: "tr".to_owned(),
        args: str_args,
        stdin_data: "(1Ł)".to_owned(),
        expected_out: "Ł)".to_owned(),
        expected_err: r"tr: warning: the ambiguous octal escape \501 is being interpreted as the 2-byte sequence \050, 1
".to_owned(),
        expected_exit_code: 0_i32,
    });
}

#[test]
fn tr_short_octal_with_non_octal_digits_after() {
    // Interpret as \004, '8', and the range from '1' through '3'
    tr_test(&["-d", r"\0481-3"], "A 123 \x04 456 789 Z", "A   456 79 Z");
}

#[test]
fn tr_octal_parsing_ambiguous() {
    // "If an ordinary digit (representing itself) is to follow an octal sequence, the octal sequence must use the full three digits to avoid ambiguity."
    // https://pubs.opengroup.org/onlinepubs/9799919799/utilities/tr.html
    // Interpret as \123, not \012 and '3'
    tr_test(
        &["-d", r"\123"],
        "321 \\ \x0A \x53 \x50 \x02 \x01 \\ CBA",
        "321 \\ \x0A  \x50 \x02 \x01 \\ CBA",
    );
}

#[test]
fn tr_octal_parsing_non_ambiguous() {
    // See above
    // Interpret as \012 and 'A'
    tr_test(
        &["-d", r"\12A"],
        "321 \\ \x0A \x53 \x50 \x02 \x01 \\ CBA",
        "321 \\  \x53 \x50 \x02 \x01 \\ CB",
    );
}

#[test]
fn tr_equiv_class_and_other_deletions() {
    tr_test(&["-d", "4[=a=]2"], "1 3 A a 2 4", "1 3 A   ");
}

#[test]
fn tr_string2_equiv_inappropriate() {
    tr_bad_arguments_failure_test(
        &["1", "[=a=]"],
        "tr: [=c=] expressions may not appear in string2 when translating\n",
    );
}

#[test]
fn tr_equivalence_class_low_priority() {
    const INPUT: &str = "aaa bbb ccc 123";
    const OUTPUT: &str = "YYY bbb ccc 123";

    tr_test(&["[=a=]a", "XY"], INPUT, OUTPUT);

    tr_test(&["a[=a=]", "XY"], INPUT, OUTPUT);
}

#[test]
fn tr_arguments_validation_error_message_format() {
    tr_bad_arguments_failure_test(
        &["a"],
        "tr: missing operand after 'a'. Two strings must be given when translating.\n",
    );
}

// POSIX does not specify how invalid backslash sequences are handled, so there is some flexibility here
// Still, something useful should be done (for instance, tr should not abort in this case)
#[test]
fn tr_ranges_with_invalid_escape_sequences() {
    const INPUT: &str = "abcdef ABCDEF -\\ \x07 -\\ 123456789";

    // "\7-\9" is:
    //     treated as a range from \007 through '9' by bsdutils and GNU Core Utilities
    //     treated as: 1) a range from \007 through '\', and 2) separately the character '9', by BusyBox
    tr_test(&["-d", r"\7-\9"], INPUT, r"abcdefABCDEF\\");

    // Similar to above
    tr_test(&["-d", r"\7-\A"], INPUT, r"abcdefBCDEF\\");
}

// Make sure state is persisted through multiple calls to `transform`
#[test]
fn tr_streaming_state() {
    let a_s = "a".repeat(16_usize * 1_024_usize);

    tr_test(&["-s", "a", "b"], &a_s, "b");
}

#[test]
fn tr_minimal_d_s() {
    tr_test(&["-d", "-s", "", "A"], "1AA", "1A");
}

#[test]
fn tr_missing_equiv() {
    tr_bad_arguments_failure_test(
        &["-d", "[==]"],
        "tr: input '[==]' is invalid: missing equivalence class character\n",
    );
}

#[test]
fn tr_missing_character_class() {
    tr_bad_arguments_failure_test(
        &["-d", "[::]"],
        "tr: input '[::]' is invalid: missing character class name\n",
    );
}

#[test]
fn tr_8_bit() {
    tr_test_binary(&[r"\377", "A"], b"\xFF", b"A");
}

#[test]
fn tr_multi_byte_utf_8() {
    tr_test(&["-d", "ᛆᚠ"], "ᛆᚠᛏᚢᛆᛘᚢᚦᛌᛏᚭᚿᛏᛆᚱᚢᚿᛆᛧᚦᛆᛧ", "ᛏᚢᛘᚢᚦᛌᛏᚭᚿᛏᚱᚢᚿᛧᚦᛧ");
}

#[test]
fn tr_c_d_s_squeeze_not_complemented() {
    tr_test(&["-c", "-d", "-s", "D", "D"], "DDD AAABBBCCC DDD", "D");
}

#[test]
fn tr_squeeze_independent_of_translation() {
    tr_test(&["-s", "1", "23"], "111 222 333", "2 2 3");
}

#[test]
fn tr_complemented_squeeze_independent_of_translation() {
    tr_test(&["-c", "-s", "1", "23"], "111 222 333", "1113");
}

#[test]
fn tr_c_s_as_many_as_needed() {
    tr_test(&["-c", "-s", "B", "[d*]"], "AAA BBB CCC", "dBBBd");
}

// Only BusyBox and uutils' coreutils handle this "correctly"
// bsdutils runs forever (or a very long time)
// GNU Core Utilities rejects this because of the "[d*] argument"
#[test]
fn tr_non_standard_d_s() {
    tr_test(&["-d", "-s", "B", "[C*]"], "AAA BBB CCC DDD", "AAA  C DDD");
}

// Different from bsdutils, but bsdutils doesn't handle 8-bit non-UTF-8 data
#[test]
fn tr_multi_byte_complement_translation() {
    tr_test(&["-c", "ᛏ", "A"], "ᛆᚠᛏ", "AAAAAAᛏ");
}

#[test]
fn tr_multi_byte_indexing_check() {
    tr_test(&["-c", "ᛏ", "B"], "ᛏA", "ᛏB");
}

// BusyBox does not parse escape backslash/escape sequences inside [x*n] constructs
// Other implementations do
#[test]
fn tr_slash_n_as_many_as_needed() {
    tr_test(
        &["b-c", r"[\n*]"],
        "The big black fox jumped over the fence",
        "\
The 
ig 
la
k fox jumped over the fen
e",
    );
}

#[test]
fn tr_slash_n_broken_x_n_construct() {
    tr_test(
        &["b-e", r"[\nZ]"],
        "The big black fox jumped over the fence",
        "\
Th] [ig [la
k fox jump]Z ov]r th] f]n
]",
    );
}

#[test]
fn tr_octal_in_as_many_as_needed() {
    tr_test(
        &["a-d", r"[\123*2]9"],
        "The big black fox jumped over the fence",
        "The Sig SlS9k fox jumpe9 over the fen9e",
    );
}

#[test]
fn tr_invalid_octal_in_as_many_as_needed() {
    tr_test(
        &["a-d", r"[\128*2]"],
        "The big black fox jumped over the fence",
        "\
The 
ig 
l[8k fox jumpe* over the fen8e",
    );
}

#[test]
fn tr_invalid_multi_byte_range() {
    tr_bad_arguments_failure_test(
        &["-d", "ᛆ-ᚦ"],
        r"tr: range-endpoints of '\u{16c6}-\u{16a6}' are in reverse collating sequence order
",
    );
}

#[test]
fn tr_multi_byte_range() {
    tr_test(
        &["-d", "ᚢ-ᛆ"],
        "A ᛆᚠᛏᚢᛆᛘᚢᚦᛌᛏᚭᚿᛏᛆᚱᚢᚿᛆᛧᚦᛆᛧ B",
        "\
A ᚠᛏᛘᛌᛏᛏᛧᛧ B",
    );
}

#[test]
fn tr_multi_byte_squeeze_translate() {
    tr_test(&["-s", "ᚢ", "A"], "123 ᚢᚢᚢᚢᚢᚢ 456", "123 A 456");
}

#[test]
fn tr_dash_d_two_strings() {
    tr_bad_arguments_failure_test(
        &["-d", "A", "B"],
        "\
tr: extra operand 'B'
Only one string may be given when deleting without squeezing repeats.
",
    );
}

#[test]
fn tr_repeat_construct_rejected_in_string1() {
    // The [c*] / [c*n] repeat construct may only appear in string2; in string1
    // it is an error (POSIX).
    run_test(TestPlan {
        cmd: "tr".to_owned(),
        args: vec!["[a*]".to_owned(), "x".to_owned()],
        stdin_data: "abc".to_owned(),
        expected_out: String::new(),
        expected_err: "tr: the [c*] repeat construct may not appear in string1\n".to_owned(),
        expected_exit_code: 1,
    });
}

// ---------------------------------------------------------------------------
// string2 character-class restrictions (POSIX tr, EXTENDED DESCRIPTION)
// ---------------------------------------------------------------------------

fn tr_expect_error(args: &[&str], stdin: &str) -> String {
    use std::io::Write;
    let mut child = std::process::Command::new(env!("CARGO_BIN_EXE_tr"))
        .args(args)
        .stdin(std::process::Stdio::piped())
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::piped())
        .spawn()
        .expect("spawn tr");
    // These invocations fail during argument validation, so tr may already have
    // exited by the time this write lands; a broken pipe is expected here, not
    // a test failure.
    let _ = child.stdin.as_mut().unwrap().write_all(stdin.as_bytes());
    let out = child.wait_with_output().expect("wait tr");
    assert_ne!(out.status.code(), Some(0), "expected a non-zero exit");
    String::from_utf8_lossy(&out.stderr).into_owned()
}

#[test]
fn tr_rejects_a_non_case_class_in_string2() {
    // "only character class names lower or upper are valid in string2".
    // This silently translated to "ABC" instead.
    let err = tr_expect_error(&["abc", "[:alpha:]"], "abc");
    assert!(err.contains("[:alpha:]"), "got {err:?}");
    for class in ["[:digit:]", "[:space:]", "[:punct:]"] {
        tr_expect_error(&["abc", class], "abc");
    }
}

#[test]
fn tr_rejects_a_case_class_without_its_converse_in_string1() {
    // "and then only if the corresponding character class (upper and lower,
    // respectively) is specified in the same relative position in string1".
    let err = tr_expect_error(&["abc", "[:upper:]"], "abc");
    assert!(err.contains("[:lower:]"), "got {err:?}");
    tr_expect_error(&["abc", "[:lower:]"], "abc");
}

#[test]
fn tr_allows_the_paired_case_conversion_forms() {
    tr_test(&["[:lower:]", "[:upper:]"], "aBc", "ABC");
    tr_test(&["[:upper:]", "[:lower:]"], "aBc", "abc");
}

#[test]
fn tr_allows_any_class_in_string2_with_both_d_and_s() {
    // "When both the -d and -s options are specified, any of the character
    // class names shall be accepted in string2."
    tr_test(&["-d", "-s", "a", "[:alpha:]"], "abbc", "bc");
}

#[test]
fn tr_empty_string1_and_string2() {
    // Both empty: POSIX leaves this undefined; pin what we do rather than
    // leaving it unspecified in the suite too.
    let err = tr_expect_error(&["abc", ""], "abc");
    assert!(err.contains("non-empty"), "got {err:?}");
}

// ---------------------------------------------------------------------------
// Locale-dependent behavior
//
// These pin the *current* behavior of four gaps the retired text/ audit
// recorded as MISSING, its #1, #2, #4 and #5 (`git log --follow --
// text/audit.md`): character classes, case mapping, equivalence classes and
// ranges are all ASCII/code-point based rather than driven by LC_CTYPE and
// LC_COLLATE. These tests are the standing record of that, the audit having
// gone once nothing in it was outstanding. Making them locale-aware is a substantial change to
// tr's parsing layer, so the tests document where the boundary is today and
// will fail loudly when it moves.
// ---------------------------------------------------------------------------

fn tr_locale(args: &[&str], stdin: &[u8], locale: &str) -> Vec<u8> {
    use std::io::Write;
    let mut child = std::process::Command::new(env!("CARGO_BIN_EXE_tr"))
        .args(args)
        .env("LC_ALL", locale)
        .stdin(std::process::Stdio::piped())
        .stdout(std::process::Stdio::piped())
        .spawn()
        .expect("spawn tr");
    let _ = child.stdin.as_mut().unwrap().write_all(stdin);
    child.wait_with_output().expect("wait tr").stdout
}

#[test]
fn tr_character_classes_follow_lc_ctype() {
    // POSIX tr, EXTENDED DESCRIPTION: a class represents the characters
    // belonging to it "as defined by the current setting of the LC_CTYPE locale
    // category". The classes used to be hardcoded ASCII, so U+00E9 survived a
    // delete of [:alpha:] in every locale.
    let Some(loc) = plib::testing::utf8_locale() else {
        return;
    };
    let out = tr_locale(&["-d", "[:alpha:]"], "a\u{e9}b\n".as_bytes(), &loc);
    assert_eq!(out, b"\n", "U+00E9 is a letter in a UTF-8 locale");

    // In the C locale it is not a letter, and must survive.
    let out = tr_locale(&["-d", "[:alpha:]"], "a\u{e9}b\n".as_bytes(), "C");
    assert_eq!(
        out,
        "\u{e9}\n".as_bytes(),
        "C locale has no non-ASCII letters"
    );
}

#[test]
fn tr_case_conversion_follows_the_locale() {
    // POSIX tr, EXTENDED DESCRIPTION: `[:lower:]` in string1 with `[:upper:]`
    // in string2 "shall be interpreted as a request for case conversion", using
    // the toupper mapping of the current LC_CTYPE. This used to work only by
    // accident — both ASCII classes expand to 26 characters in the same order,
    // so pairing them by index happened to line up — and so did nothing for
    // characters outside ASCII.
    let Some(loc) = plib::testing::utf8_locale() else {
        return;
    };
    assert_eq!(
        tr_locale(&["[:lower:]", "[:upper:]"], "\u{e9}\n".as_bytes(), &loc),
        "\u{c9}\n".as_bytes(),
        "U+00E9 uppercases to U+00C9"
    );
    assert_eq!(
        tr_locale(&["[:upper:]", "[:lower:]"], "\u{c9}\n".as_bytes(), &loc),
        "\u{e9}\n".as_bytes()
    );
    // ASCII conversion is unchanged, in any locale.
    assert_eq!(
        tr_locale(&["[:lower:]", "[:upper:]"], b"abc\n", &loc),
        b"ABC\n"
    );
    // The C locale has no case mapping for U+00E9, so it passes through.
    assert_eq!(
        tr_locale(&["[:lower:]", "[:upper:]"], "\u{e9}\n".as_bytes(), "C"),
        "\u{e9}\n".as_bytes()
    );
}

#[test]
fn tr_squeeze_uses_the_case_conversion_results() {
    // POSIX tr, EXTENDED DESCRIPTION: in a case conversion the last operand's
    // array holds only the *results* of the mapping, so `-s` squeezes those.
    let Some(loc) = plib::testing::utf8_locale() else {
        return;
    };
    assert_eq!(
        tr_locale(&["-s", "[:upper:]", "[:lower:]"], b"AABB\n", &loc),
        b"ab\n"
    );
}

#[test]
fn tr_equivalence_class_comes_from_the_locale() {
    // POSIX tr, EXTENDED DESCRIPTION: `[=c=]` represents the characters
    // "belonging to the same equivalence class as equiv, as defined by the
    // current setting of the LC_COLLATE locale category". There is no portable
    // call to enumerate one, so membership is asked of libc through a `[[=c=]]`
    // bracket expression rather than assumed to be the character itself.
    //
    // On glibc in a UTF-8 locale that class really is a singleton — its own
    // regex engine matches only `e` for `[[=e=]]` — so U+00E9 survives. That is
    // the platform's collation data, not an approximation on our side.
    let Some(loc) = plib::testing::utf8_locale() else {
        return;
    };
    assert_eq!(
        tr_locale(&["-d", "[=e=]"], "e\u{e9}\n".as_bytes(), &loc),
        "\u{e9}\n".as_bytes()
    );
    // The named character itself is always a member.
    assert_eq!(tr_locale(&["-d", "[=e=]"], b"beet\n", &loc), b"bt\n");
}

#[test]
fn tr_ranges_use_code_point_order() {
    // Conforming, not a gap. tr's `c-c` is defined "In the POSIX locale ... as
    // defined by the collation sequence" (EXTENDED DESCRIPTION), and XBD 9.3.5,
    // RE Bracket Expression, settles the rest: "In other locales, a range
    // expression has unspecified behavior". Code-point order *is* the collation
    // order in the POSIX locale, so `a-b` is exactly {a, b} everywhere.
    //
    // Following collation literally would be actively harmful: glibc's en_US
    // orders `a A á b B`, so `tr -d 'a-z'` would start deleting uppercase.
    let Some(loc) = plib::testing::utf8_locale() else {
        return;
    };
    assert_eq!(tr_locale(&["-d", "a-b"], b"aAbB\n", &loc), b"AB\n");
    assert_eq!(tr_locale(&["-d", "a-b"], b"aAbB\n", "C"), b"AB\n");
}

#[test]
fn tr_lowercase_c_complements_values_uppercase_c_complements_characters() {
    // POSIX tr, OPTIONS: `-c` complements "the set of values"; `-C`
    // complements "the set of characters ... as defined by LC_CTYPE". They were
    // collapsed into one flag under a literal "How are these different?".
    //
    // With a multi-byte member, the unit is what differs: `-c` replaces each
    // *byte* outside the set, `-C` each whole *character*.
    let Some(loc) = plib::testing::utf8_locale() else {
        return;
    };
    let input = "\u{16C6}\u{16A0}\u{16CF}".as_bytes(); // ᛆᚠᛏ, three 3-byte characters

    assert_eq!(
        tr_locale(&["-c", "\u{16CF}", "A"], input, &loc),
        "AAAAAA\u{16CF}".as_bytes(),
        "-c works on values: six bytes outside the set, six replacements"
    );
    assert_eq!(
        tr_locale(&["-C", "\u{16CF}", "A"], input, &loc),
        "AA\u{16CF}".as_bytes(),
        "-C works on characters: two characters outside the set"
    );
}

#[test]
fn tr_upper_c_deletes_whole_characters() {
    let Some(loc) = plib::testing::utf8_locale() else {
        return;
    };
    // Keep only ᛏ. Both spellings keep it whole; the difference is the unit
    // the *deletion* works on, which is not observable when everything else
    // vanishes either way.
    let input = "\u{16C6}\u{16CF}".as_bytes();
    assert_eq!(
        tr_locale(&["-d", "-C", "\u{16CF}"], input, &loc),
        "\u{16CF}".as_bytes()
    );
    assert_eq!(
        tr_locale(&["-d", "-c", "\u{16CF}"], input, &loc),
        "\u{16CF}".as_bytes()
    );
}

#[test]
fn tr_delete_keeps_multibyte_characters_whole() {
    // A kept multi-byte character used to be truncated to its lead byte: the
    // index advanced past the continuation bytes but only one was written.
    let Some(loc) = plib::testing::utf8_locale() else {
        return;
    };
    assert_eq!(
        tr_locale(&["-d", "x"], "a\u{16CF}b".as_bytes(), &loc),
        "a\u{16CF}b".as_bytes(),
        "a character matching nothing must survive intact"
    );
    assert_eq!(
        tr_locale(&["-d", "\u{16C6}"], "\u{16C6}\u{16CF}".as_bytes(), &loc),
        "\u{16CF}".as_bytes()
    );
}

#[test]
fn tr_case_class_must_be_at_the_same_relative_position() {
    // POSIX tr, EXTENDED DESCRIPTION: `[:upper:]` is valid in string2 "only if
    // the corresponding character class ... is specified in the same relative
    // position in string1". Only the class *names* were checked before, because
    // parsing had already flattened classes to characters and the operand list
    // no longer recorded where they came from.
    let err = tr_expect_error(&["x[:lower:]", "[:upper:]y"], "abc");
    assert!(err.contains("same relative position"), "got {err:?}");

    // Aligned, so accepted, and the conversion applies to the class position.
    tr_test(&["x[:lower:]", "y[:upper:]"], "aBc", "ABC");
    tr_test(&["x[:lower:]", "y[:upper:]"], "xbc", "yBC");
}

// ---------------------------------------------------------------------------
// Equivalence classes whose character is not a single byte
// ---------------------------------------------------------------------------

/// Run tr and return (exit code, stderr), asserting it did not panic.
///
/// `tr_expect_error` only checks the status is non-zero, which a Rust panic
/// (101, with no diagnostic) satisfies — so it cannot tell a refusal from a
/// crash. These cases used to crash.
fn tr_status_and_stderr(args: &[&str], stdin: &[u8]) -> (Option<i32>, String) {
    use std::io::Write;
    let mut child = std::process::Command::new(env!("CARGO_BIN_EXE_tr"))
        .args(args)
        .env("LC_ALL", "C")
        .stdin(std::process::Stdio::piped())
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::piped())
        .spawn()
        .expect("spawn tr");
    let _ = child.stdin.as_mut().unwrap().write_all(stdin);
    let out = child.wait_with_output().expect("wait tr");
    let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
    assert!(
        !stderr.contains("panicked"),
        "tr panicked instead of reporting: {stderr}"
    );
    assert_ne!(
        out.status.code(),
        Some(101),
        "tr exited 101 (panic): {stderr}"
    );
    (out.status.code(), stderr)
}

#[test]
fn tr_multibyte_equivalence_class_is_refused_not_a_panic() {
    // `parse_equiv` checked only that one character sat between the `=` signs,
    // never that it was representable in the byte tables. A multi-byte one
    // reached three `unreachable!()` arms, so every mode aborted with exit 101
    // and no diagnostic -- on pure-ASCII input, the class alone was enough.
    for args in [
        vec!["[=\u{e9}=]", "Y"],
        vec!["-d", "[=\u{e9}=]"],
        vec!["-c", "[=\u{e9}=]", "Y"],
        vec!["-s", "[=\u{e9}=]"],
    ] {
        let (code, stderr) = tr_status_and_stderr(&args, b"xyz");
        assert_eq!(code, Some(1), "args {args:?} must exit 1: {stderr}");
        assert!(
            stderr.starts_with("tr: "),
            "args {args:?} must name the utility: {stderr:?}"
        );
        assert!(
            !stderr.trim().is_empty(),
            "args {args:?} must say something: {stderr:?}"
        );
    }
}

#[test]
fn tr_single_byte_equivalence_class_still_works() {
    // The control: the byte-sized form is unaffected by the rejection above.
    tr_test(&["[=a=]", "Y"], "abc", "Ybc");
    tr_test(&["-d", "[=b=]"], "abc", "ac");
    tr_test(&["-s", "[=a=]"], "aaabc", "abc");
}

// ---------------------------------------------------------------------------
// -s combined with translation, over multi-byte characters
// ---------------------------------------------------------------------------

/// Asserts the output bytes exactly, and that they are valid UTF-8.
///
/// The UTF-8 check is the load-bearing half: the defect below produced an
/// orphaned continuation byte, which a length assertion at two characters
/// cannot see.
fn tr_bytes(args: &[&str], stdin: &[u8]) -> Vec<u8> {
    use std::io::Write;
    let mut child = std::process::Command::new(env!("CARGO_BIN_EXE_tr"))
        .args(args)
        .stdin(std::process::Stdio::piped())
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::piped())
        .spawn()
        .expect("spawn tr");
    child.stdin.as_mut().unwrap().write_all(stdin).unwrap();
    let out = child.wait_with_output().expect("wait tr");
    assert_eq!(out.status.code(), Some(0), "tr failed on {args:?}");
    out.stdout
}

#[test]
fn tr_squeeze_with_translation_keeps_multibyte_output_well_formed() {
    // `process_current_byte_with_window` advanced the *input* index by the
    // width of the *replacement* character on the squeeze-skip path, on top of
    // the lookahead it had already added. For a two-byte input character that
    // is 1 + 2 = 3 instead of 2, so the stream slipped one byte per squeezed
    // character and the output carried orphaned UTF-8 continuation bytes:
    // "ääää" came out as c3 b6 a4 c3 b6.
    for input in ["ää", "äää", "ääää", "ääääää"] {
        let got = tr_bytes(&["-s", "ä", "ö"], input.as_bytes());
        assert_eq!(
            got,
            "ö".as_bytes(),
            "input {input:?} squeezes to one ö, got {got:x?}"
        );
        assert!(
            std::str::from_utf8(&got).is_ok(),
            "output must be valid UTF-8, got {got:x?}"
        );
    }

    // Two distinct source characters mapping to the same replacement squeeze
    // together, which is the same path with the lookahead coming from a
    // different member of string1.
    let got = tr_bytes(&["-s", "äö", "öö"], "ääöö".as_bytes());
    assert_eq!(got, "ö".as_bytes(), "got {got:x?}");

    // The ASCII control, which never exercised the multi-byte lookahead.
    assert_eq!(tr_bytes(&["-s", "a", "b"], b"aaaa"), b"b");

    // Squeeze without translation, and translation without squeeze, both of
    // which take other paths through the same function.
    assert_eq!(tr_bytes(&["-s", "ä"], "äää".as_bytes()), "ä".as_bytes());
    assert_eq!(tr_bytes(&["ä", "ö"], "ääää".as_bytes()), "öööö".as_bytes());
}

/// A wall-clock bound for a test that pins a *cost* rather than an answer.
///
/// Scaled for the build: the same work measures about twelve times slower
/// unoptimised, and these tests run under `cargo test` either way. The bound
/// stays far below what the defect took -- the point is to separate constant
/// time from time proportional to a character class, and those are orders of
/// magnitude apart in both builds.
fn cost_bound(release_secs: u64) -> std::time::Duration {
    let secs = if cfg!(debug_assertions) {
        release_secs * 5
    } else {
        release_secs
    };
    std::time::Duration::from_secs(secs)
}

/// Run `tr` under a specific locale, returning stdout and the exit status.
///
/// The shared harness forces `LC_ALL=C`, which is the right default but hides
/// every question about `LC_CTYPE`. A locale that is not installed makes libc
/// fall back to C, so these callers assert only what holds either way, or skip.
fn tr_in_locale(locale: &str, args: &[&str], stdin: &[u8]) -> (Vec<u8>, i32) {
    use std::io::Write;
    let mut child = std::process::Command::new(env!("CARGO_BIN_EXE_tr"))
        .args(args)
        .env("LC_ALL", locale)
        .stdin(std::process::Stdio::piped())
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::piped())
        .spawn()
        .expect("spawn tr");
    // Write on another thread: with more than a pipe buffer of input, writing
    // it all before reading any output deadlocks -- the child blocks writing
    // stdout while this side blocks writing stdin.
    let mut sink = child.stdin.take().expect("stdin");
    let payload = stdin.to_vec();
    let writer = std::thread::spawn(move || match sink.write_all(&payload) {
        Ok(()) => {}
        // tr rejects a bad operand before it reads, which is a result.
        Err(e) if e.kind() == std::io::ErrorKind::BrokenPipe => {}
        Err(e) => panic!("writing tr's stdin: {e}"),
    });
    let out = child.wait_with_output().expect("wait tr");
    writer.join().expect("stdin writer");
    (out.stdout, out.status.code().unwrap_or(-1))
}

/// Is this locale actually installed? If libc fell back to C, `é` is not a
/// letter and there is nothing to assert.
fn utf8_locale_available() -> bool {
    let (out, code) = tr_in_locale("en_US.UTF-8", &["-d", "[:alpha:]"], "é".as_bytes());
    code == 0 && out.is_empty()
}

// POSIX EXAMPLES item 3: `tr "[=e=]" "[e*]"` strips diacritical marks.
//
// It exited 1 with "tr: Indexing failed" -- an equivalence class occupied a
// position in string1's array but was not counted in the length the string2
// padding was sized against, so the pairing walked off the end. Every padded
// string2 failed the same way, not just this one.
#[test]
fn tr_equivalence_class_does_not_break_string2_padding() {
    // The spec's own example. In a locale where `[=e=]` is a singleton this is
    // the identity, which is exactly what it must be -- not an error.
    tr_test(&["[=e=]", "[e*]"], "tree", "tree");

    // Every padding shape against an equivalence class.
    tr_test(&["ab[=c=]", "XY"], "abcde", "XYYde");
    tr_test(&["[=c=]ab", "XY"], "abcde", "YYXde");
    tr_test(&["ab[=c=]", "[X*]"], "abcde", "XXXde");
    tr_test(&["ab[=c=]", "X"], "abcde", "XXXde");
    // And with string2 long enough that no padding is needed, which worked.
    tr_test(&["ab[=c=]", "XYZ"], "abcde", "XYZde");
}

// A repeat count is a number, not that many elements.
//
// This pins a *cost*, not an answer: the old code printed `xxx` correctly, it
// just materialised four billion elements to do it -- 10.5 seconds and 33 GB
// for three characters. So the assertion is on elapsed time, with a bound
// three orders of magnitude above what the fix takes (0.01s) and below what
// materialising takes. A regression fails here in seconds rather than by
// exhausting the machine.
#[test]
fn tr_large_repeat_count_is_not_materialised() {
    let started = std::time::Instant::now();
    tr_test(&["abc", "[x*4294967296]"], "abc", "xxx");
    let elapsed = started.elapsed();
    assert!(
        elapsed < cost_bound(10),
        "a repeat count must not be materialised; took {elapsed:?}"
    );

    // Counts no machine could hold are answered from the run, not allocated.
    tr_test(&["abc", "[x*18446744073709551615]"], "abc", "xxx");
    tr_test(&["abc", "[x*999999999]"], "abcd", "xxxd");
    // The ordinary counts still place characters where they belong.
    tr_test(&["abcdef", "[x*2]yz"], "abcdef", "xxyzzz");
    tr_test(&["abcdef", "[x*]yz"], "abcdef", "xxxxyz");
    tr_test(&["abcdef", "y[x*]z"], "abcdef", "yxxxxz");
}

// One character class means one thing, whichever operation asks.
//
// `-d`, `-s` and case conversion decoded a character and asked `LC_CTYPE`;
// translation flattened the class into its ASCII members first, so `é` was a
// letter to three of them and not to the fourth.
#[test]
fn tr_class_membership_is_the_same_for_every_operation() {
    if !utf8_locale_available() {
        return;
    }
    const L: &str = "en_US.UTF-8";

    // `é` is alphabetic, so every operation must act on it.
    assert_eq!(
        tr_in_locale(L, &["-d", "[:alpha:]"], "abéc1".as_bytes()).0,
        b"1"
    );
    assert_eq!(
        tr_in_locale(L, &["[:alpha:]", "X"], "abéc1".as_bytes()).0,
        b"XXXX1"
    );
    assert_eq!(
        tr_in_locale(L, &["[:alpha:]", "[x*]"], "abéc1".as_bytes()).0,
        b"xxxx1"
    );
    assert_eq!(
        tr_in_locale(L, &["-s", "[:alpha:]"], "aaéébb".as_bytes()).0,
        "aéb".as_bytes()
    );

    // And the complement must agree that it is a letter, so `-C` leaves it.
    assert_eq!(
        tr_in_locale(L, &["-C", "[:alpha:]", "X"], "abéc1".as_bytes()).0,
        "abécX".as_bytes()
    );

    // Case conversion already followed the locale and must keep doing so.
    assert_eq!(
        tr_in_locale(L, &["[:lower:]", "[:upper:]"], "aéb".as_bytes()).0,
        "AÉB".as_bytes()
    );
}

// A `[:class:]` in string2 is valid only as the case-conversion counterpart of
// its converse in string1, at the same relative position (POSIX tr, EXTENDED
// DESCRIPTION). When that pairing does not hold, it is an error -- not a panic.
//
// `Replacements::build` asserted the case-conversion pass had removed every
// class before it, but that pass gives up when the two operand lists differ in
// length, and is not attempted at all under `-c`/`-C`. Both routes reached the
// assertion and aborted with exit 101.
#[test]
fn tr_unpaired_class_in_string2_is_an_error_not_a_panic() {
    for args in [
        // Lengths differ, so the case-conversion pairing is never extracted.
        vec!["[:lower:]x", "[:upper:]"],
        // Complement disables case conversion outright.
        vec!["-c", "[:lower:]", "[:upper:]"],
        vec!["-c", "[:upper:]", "[:lower:]"],
        vec!["-cs", "[:lower:]", "[:upper:]"],
    ] {
        let (out, code) = tr_in_locale("C", &args, b"abc");
        assert_eq!(code, 1, "tr {args:?} must fail cleanly, got {code}");
        assert!(out.is_empty(), "tr {args:?} wrote output: {out:x?}");
    }
}

// `[c*]` may not appear in string1 (it maps many characters to one, which only
// makes sense on the replacement side). The complement branch matched the
// character and discarded its repeat count, so `-c` accepted what plain `tr`
// rejects.
#[test]
fn tr_repeat_construct_in_string1_is_rejected_under_complement_too() {
    for args in [
        vec!["[a*]", "x"],
        vec!["-c", "[a*]", "x"],
        vec!["-C", "[a*]", "x"],
        vec!["-cs", "[a*]", "x"],
    ] {
        let (_, code) = tr_in_locale("C", &args, b"abc");
        assert_eq!(code, 1, "tr {args:?} must reject [c*] in string1");
    }
}

// Under a complement every non-member maps to *one* character, and when
// string2 has a `[c*]` fill that character is the fill -- not whatever happens
// to be written last. The fill is the construct that means "as many as needed",
// so it is the one that covers the complement.
#[test]
fn tr_complement_replacement_is_the_fill_when_there_is_one() {
    tr_test(&["-c", "a", "[x*]y"], "abc", "axx");
    tr_test(&["-c", "a", "[x*0]y"], "abc", "axx");
    tr_test(&["-cs", "a-e", "[y*0]z"], "abcxyz", "abcy");
    // With no fill, the last character stands, as before.
    tr_test(&["-c", "a", "xy"], "abc", "ayy");
    tr_test(&["-c", "a", "x"], "abc", "axx");
}

// A class in string1 whose members mostly map to one character must not put
// every member in the byte tables.
//
// When string2 is not uniform over the class, the members were enumerated and
// one entry per member pushed into a per-lead-byte vector that is scanned
// linearly for every input byte. With a locale-correct class that is tens of
// thousands of entries: 900 KB of CJK through `tr '[:alpha:]' '[a*]b'` took
// 0.61s, against 0.00s for the same input when string2 *is* uniform. Only the
// members that need a distinct replacement belong in the tables; the rest are
// the class rule.
#[test]
fn tr_class_spread_over_string2_does_not_fill_the_tables() {
    if !utf8_locale_available() {
        return;
    }
    // Sized so the unfixed code takes seconds: it was ~0.6s per 900 KB, and
    // this is roughly 4 MB. The fix runs it in hundredths.
    let cjk = "漢字テスト".repeat(280_000);

    let started = std::time::Instant::now();
    let (out, code) = tr_in_locale("en_US.UTF-8", &["[:alpha:]", "[a*]b"], cjk.as_bytes());
    let elapsed = started.elapsed();

    assert_eq!(code, 0);
    assert_eq!(
        out.len(),
        cjk.chars().count(),
        "one byte out per character in"
    );
    assert!(
        elapsed < cost_bound(2),
        "a class spread over string2 must not be enumerated into the tables; took {elapsed:?}"
    );
}

// A repeat count in *string1* is a number too. Only the positions before
// string2 goes constant can differ, so the loop that pairs them is bounded by
// that, not by the count: `tr '[x*18446744073709551615]y' 'ab'` ran the loop
// eighteen quintillion times and never returned. GNU rejects the count
// outright; there is no need to, once it is not being counted out.
#[test]
fn tr_large_repeat_count_in_string1_terminates() {
    // `x` fills every position but the last, so string2 -- padded with its
    // own last character -- gives `b` for both. GNU agrees for the counts it
    // accepts at all.
    let started = std::time::Instant::now();
    tr_test(&["[x*18446744073709551615]y", "ab"], "xy", "bb");
    tr_test(&["[x*4294967296]y", "ab"], "xy", "bb");
    assert!(
        started.elapsed() < cost_bound(10),
        "a string1 repeat count must not be counted out"
    );
}

// A write error on output that does not end in a <newline> is reported: that
// output sat in the line buffer until exit, where the error was lost.
#[test]
fn test_tr_reports_write_error_on_final_partial_line() {
    plib::testing::assert_write_error_on_full_device("tr", &["a", "b"], b"x", 1);
}

#[cfg(target_os = "linux")]
#[test]
fn tr_write_error_on_full_device() {
    // A failed write to standard output is "tr: write error: REASON",
    // with the system's text for the error and exit status 1.
    plib::testing::assert_write_error_message_on_full_device("tr", &["a", "b"], b"x\n", 1);
}

/// A failed read of standard input is reported with the system's text for
/// the error, without Rust's "(os error N)" suffix.
#[cfg(target_os = "linux")]
#[test]
fn test_tr_read_error_names_the_system_error() {
    let dir = plib::tmp::tempdir().unwrap();
    let read_error = plib::diag::io_error_text(&std::fs::read(dir.path()).unwrap_err());
    let out = std::process::Command::new(plib::testing::get_binary_path("tr"))
        .args(["a", "b"])
        .stdin(std::fs::File::open(dir.path()).unwrap())
        .output()
        .unwrap();
    assert_eq!(out.status.code(), Some(1));
    assert_eq!(
        String::from_utf8_lossy(&out.stderr),
        format!("tr: {read_error}\n")
    );
}
