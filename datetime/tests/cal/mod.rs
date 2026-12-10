//
// Copyright (c) 2024-2026 Hemi Labs, Inc.
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

use plib::testing::{run_test_with_checker_and_env, TestPlan};

// Pin name-asserting tests to the C locale so month/weekday names are
// deterministic regardless of the developer's or CI's environment locale.
const C_LOCALE: &[(&str, &str)] = &[("LC_ALL", "C"), ("LANG", "C")];

fn cal_test_error(args: &[&str]) {
    let str_args: Vec<String> = args.iter().map(|s| String::from(*s)).collect();

    run_test_with_checker_and_env(
        TestPlan {
            cmd: String::from("cal"),
            args: str_args,
            stdin_data: String::new(),
            expected_out: String::new(),
            expected_err: String::new(),
            expected_exit_code: 1,
        },
        C_LOCALE,
        |_, output| {
            assert!(!output.status.success(), "Expected command to fail");
        },
    );
}

fn cal_test_contains(args: &[&str], checks: &[&str]) {
    let str_args: Vec<String> = args.iter().map(|s| String::from(*s)).collect();

    run_test_with_checker_and_env(
        TestPlan {
            cmd: String::from("cal"),
            args: str_args,
            stdin_data: String::new(),
            expected_out: String::new(),
            expected_err: String::new(),
            expected_exit_code: 0,
        },
        C_LOCALE,
        |_, output| {
            assert!(output.status.success(), "Expected command to succeed");
            let stdout = String::from_utf8_lossy(&output.stdout);
            for check in checks {
                assert!(
                    stdout.contains(check),
                    "Expected output to contain '{}', got:\n{}",
                    check,
                    stdout
                );
            }
        },
    );
}

fn cal_test_not_contains(args: &[&str], checks: &[&str]) {
    let str_args: Vec<String> = args.iter().map(|s| String::from(*s)).collect();

    run_test_with_checker_and_env(
        TestPlan {
            cmd: String::from("cal"),
            args: str_args,
            stdin_data: String::new(),
            expected_out: String::new(),
            expected_err: String::new(),
            expected_exit_code: 0,
        },
        C_LOCALE,
        |_, output| {
            assert!(output.status.success(), "Expected command to succeed");
            let stdout = String::from_utf8_lossy(&output.stdout);
            for check in checks {
                assert!(
                    !stdout.contains(check),
                    "Expected output NOT to contain '{}', got:\n{}",
                    check,
                    stdout
                );
            }
        },
    );
}

// ============================================================================
// Basic functionality tests
// ============================================================================

#[test]
fn test_cal_basic_month_year() {
    // January 2024 - known Gregorian date
    cal_test_contains(&["1", "2024"], &["January 2024", "Su Mo Tu We Th Fr Sa"]);
}

#[test]
fn test_cal_full_year() {
    // Display full year
    cal_test_contains(&["2024"], &["2024", "January", "December"]);
}

#[test]
fn test_cal_output_header() {
    cal_test_contains(&["1", "2024"], &["Su Mo Tu We Th Fr Sa"]);
}

// ============================================================================
// September 1752 - the calendar transition (CRITICAL)
// ============================================================================

#[test]
fn test_cal_september_1752_has_gap() {
    // September 1752 should have days 1, 2, then 14-30
    // Days 3-13 do not exist
    cal_test_contains(
        &["9", "1752"],
        &["September 1752", " 1 ", " 2 ", "14", "30"],
    );
}

#[test]
fn test_cal_september_1752_exact() {
    // Days 3-13 never happened; 2 is a Wednesday and 14 the next day.
    cal_test_exact(
        &["9", "1752"],
        "   September 1752
Su Mo Tu We Th Fr Sa
       1  2 14 15 16
17 18 19 20 21 22 23
24 25 26 27 28 29 30
",
    );
}

// ============================================================================
// Julian calendar leap year tests (before September 1752)
// ============================================================================

#[test]
fn test_cal_feb_1700_julian_leap() {
    // February 1700 - Julian leap year (divisible by 4)
    // Under Gregorian rules 1700 would NOT be a leap year (div by 100, not 400)
    cal_test_contains(&["2", "1700"], &["29"]);
}

#[test]
fn test_cal_feb_100_julian_leap() {
    // February 100 - Julian leap year
    cal_test_contains(&["2", "100"], &["29"]);
}

#[test]
fn test_cal_feb_1600_julian_leap() {
    // February 1600 - Julian leap year (before transition)
    cal_test_contains(&["2", "1600"], &["29"]);
}

// ============================================================================
// Gregorian calendar leap year tests (after September 1752)
// ============================================================================

#[test]
fn test_cal_feb_1900_gregorian_no_leap() {
    // February 1900 - Gregorian non-leap (divisible by 100, not 400)
    cal_test_not_contains(&["2", "1900"], &["29"]);
}

#[test]
fn test_cal_feb_2000_gregorian_leap() {
    // February 2000 - Gregorian leap year (divisible by 400)
    cal_test_contains(&["2", "2000"], &["29"]);
}

#[test]
fn test_cal_feb_2024_gregorian_leap() {
    // February 2024 - Regular Gregorian leap year
    cal_test_contains(&["2", "2024"], &["29"]);
}

#[test]
fn test_cal_feb_2023_no_leap() {
    // February 2023 - Non-leap year
    cal_test_not_contains(&["2", "2023"], &["29"]);
}

// ============================================================================
// Day-of-week verification tests
// ============================================================================

// ============================================================================
// Day-of-week and exact layout
// ============================================================================

/// `cal ARGS` in the C locale must print exactly `expected`.
fn cal_test_exact(args: &[&str], expected: &str) {
    let args: Vec<String> = args.iter().map(|s| s.to_string()).collect();
    let output = plib::testing::run_test_base_with_env("cal", &args, b"", C_LOCALE);
    assert!(output.status.success(), "{output:?}");
    assert_eq!(String::from_utf8_lossy(&output.stdout), expected);
}

#[test]
fn test_cal_jan_1_year_1_saturday() {
    // The Julian calendar, proleptic back to year 1: 1 January 1 is a Saturday.
    cal_test_exact(
        &["1", "1"],
        "     January 1
Su Mo Tu We Th Fr Sa
                   1
 2  3  4  5  6  7  8
 9 10 11 12 13 14 15
16 17 18 19 20 21 22
23 24 25 26 27 28 29
30 31
",
    );
}

#[test]
fn test_cal_month_exact() {
    // The title centered over the 20 columns, no trailing blanks.
    cal_test_exact(
        &["2", "2026"],
        "   February 2026
Su Mo Tu We Th Fr Sa
 1  2  3  4  5  6  7
 8  9 10 11 12 13 14
15 16 17 18 19 20 21
22 23 24 25 26 27 28
",
    );
}

#[test]
fn test_cal_year_exact() {
    // Three months to a row under the centered year; a row is as tall as its
    // tallest month.
    cal_test_exact(&["2026"], include_str!("year2026.txt"));
}

#[test]
fn test_cal_small_lone_operand_is_a_year() {
    // POSIX APPLICATION USAGE: `cal 83` refers to A.D. 83.
    let args = vec!["12".to_string()];
    let output = plib::testing::run_test_base_with_env("cal", &args, b"", C_LOCALE);
    let out = String::from_utf8_lossy(&output.stdout);
    assert_eq!(out.lines().next().map(str::trim), Some("12"), "{out}");
    assert!(out.contains("December"), "{out}");
}

#[test]
fn test_cal_no_operands_is_the_current_month() {
    let output = plib::testing::run_test_base_with_env("cal", &[], b"", C_LOCALE);
    assert!(output.status.success(), "{output:?}");
    let out = String::from_utf8_lossy(&output.stdout);
    // This workspace's own date: the same clock and TZ rules on every host.
    let date = std::process::Command::new(plib::testing::get_binary_path("date"))
        .arg("+%B %Y")
        .env("LC_ALL", "C")
        .output()
        .expect("run date");
    let today = String::from_utf8_lossy(&date.stdout);
    // `date` and `cal` read the clock moments apart; a month boundary in
    // between is the only way these can differ.
    assert_eq!(
        out.lines().next().map(str::trim),
        Some(today.trim()),
        "{out}"
    );
}

#[test]
fn test_cal_write_error() {
    plib::testing::assert_write_error_on_full_device("cal", &["2026"], b"", 1);
}

// ============================================================================
// Error handling tests
// ============================================================================

#[test]
fn test_cal_invalid_month_13() {
    cal_test_error(&["13", "2024"]);
}

#[test]
fn test_cal_invalid_month_0() {
    cal_test_error(&["0", "2024"]);
}

#[test]
fn test_cal_invalid_year_0() {
    cal_test_error(&["1", "0"]);
}

#[test]
fn test_cal_invalid_year_10000() {
    cal_test_error(&["1", "10000"]);
}

#[test]
fn test_cal_non_numeric_month() {
    cal_test_error(&["abc", "2024"]);
}

#[test]
fn test_cal_non_numeric_year() {
    cal_test_error(&["1", "xyz"]);
}

// ============================================================================
// Boundary tests
// ============================================================================

#[test]
fn test_cal_year_1_minimum() {
    // Year 1 (minimum valid year)
    cal_test_contains(&["1"], &["January", "December"]);
}

#[test]
fn test_cal_year_9999_maximum() {
    // Year 9999 (maximum valid year)
    cal_test_contains(&["9999"], &["9999", "January", "December"]);
}

// ============================================================================
// Month name tests
// ============================================================================

#[test]
fn test_cal_all_month_names() {
    let months = [
        ("1", "January"),
        ("2", "February"),
        ("3", "March"),
        ("4", "April"),
        ("5", "May"),
        ("6", "June"),
        ("7", "July"),
        ("8", "August"),
        ("9", "September"),
        ("10", "October"),
        ("11", "November"),
        ("12", "December"),
    ];
    for (num, name) in months {
        cal_test_contains(&[num, "2024"], &[name]);
    }
}

// ============================================================================
// Days in month tests
// ============================================================================

#[test]
fn test_cal_31_day_months() {
    // January, March, May, July, August, October, December have 31 days
    for month in ["1", "3", "5", "7", "8", "10", "12"] {
        cal_test_contains(&[month, "2023"], &["31"]);
    }
}

#[test]
fn test_cal_30_day_months() {
    // April, June, September, November have 30 days
    for month in ["4", "6", "9", "11"] {
        cal_test_contains(&[month, "2023"], &["30"]);
        cal_test_not_contains(&[month, "2023"], &["31"]);
    }
}

#[test]
fn test_cal_february_non_leap() {
    // February in non-leap year has 28 days
    cal_test_contains(&["2", "2023"], &["28"]);
    cal_test_not_contains(&["2", "2023"], &["29"]);
}

#[test]
fn test_cal_february_leap() {
    // February in leap year has 29 days
    cal_test_contains(&["2", "2024"], &["29"]);
}

// ============================================================================
// LC_TIME localization (#C1) — best-effort: confirms the month name comes from
// the locale (not a hardcoded English array). Tolerant of the fr_FR locale not
// being installed, in which case setlocale falls back to C and the header
// stays "January".
// ============================================================================

#[test]
fn test_cal_lc_time_french_month_name() {
    run_test_with_checker_and_env(
        TestPlan {
            cmd: String::from("cal"),
            args: vec![String::from("1"), String::from("2024")],
            stdin_data: String::new(),
            expected_out: String::new(),
            expected_err: String::new(),
            expected_exit_code: 0,
        },
        &[("LC_ALL", "fr_FR.UTF-8"), ("LANG", "fr_FR.UTF-8")],
        |_, output| {
            assert!(output.status.success());
            let stdout = String::from_utf8_lossy(&output.stdout);
            assert!(
                stdout.contains("janvier") || stdout.contains("January"),
                "expected localized 'janvier' (fr_FR installed) or fallback 'January', got:\n{}",
                stdout
            );
        },
    );
}

// ============================================================================
// Non-UTF-8 LC_TIME: names are written in the locale's own encoding
// ============================================================================

/// `cal ARGS` under the French ISO-8859-1 locale, or `None` where the
/// platform has no POSIX locale names.
fn cal_latin1(args: &[&str]) -> Option<Vec<u8>> {
    let env = plib::testing::latin1_french_locale()?;
    let pairs: Vec<(&str, &str)> = env.iter().map(|(k, v)| (k.as_str(), v.as_str())).collect();
    let args: Vec<String> = args.iter().map(|s| s.to_string()).collect();
    let output = plib::testing::run_test_base_with_env("cal", &args, b"", &pairs);
    assert!(output.status.success(), "cal failed: {output:?}");
    Some(output.stdout)
}

fn contains(haystack: &[u8], needle: &[u8]) -> bool {
    haystack.windows(needle.len()).any(|w| w == needle)
}

#[test]
fn test_cal_latin1_year_grid_is_aligned() {
    // f\xe9vrier is seven columns in seven bytes: centered as such, and
    // every line of the year stays within 3 * 20 + 2 * 2 columns.
    let Some(out) = cal_latin1(&["2026"]) else {
        return;
    };
    for line in out.split(|&b| b == b'\n') {
        assert!(line.len() <= 64, "{:?}", String::from_utf8_lossy(line));
        assert!(!line.ends_with(b" "), "{:?}", String::from_utf8_lossy(line));
    }
    // Each name centered in 20 columns, a 2-column gutter between months.
    let titles = [
        &b"      janvier       "[..],
        b"  ",
        b"      f\xe9vrier       ",
        b"  ",
        b"        mars",
    ]
    .concat();
    assert!(
        contains(&out, &titles),
        "{:?}",
        String::from_utf8_lossy(&out)
    );
}

#[test]
fn test_cal_latin1_month_names_are_not_replaced_by_english() {
    for (month, name) in [
        ("2", &b"f\xe9vrier"[..]),
        ("8", b"ao\xfbt"),
        ("12", b"d\xe9cembre"),
    ] {
        let Some(out) = cal_latin1(&[month, "2026"]) else {
            return;
        };
        assert!(
            contains(&out, name),
            "month {month}: expected the Latin-1 name, got {:?}",
            String::from_utf8_lossy(&out)
        );
    }
}

// ============================================================================
// Operand diagnostics name the operand as POSIX reads it
// ============================================================================

fn cal_stderr(args: &[&str]) -> String {
    let args: Vec<String> = args.iter().map(|s| s.to_string()).collect();
    let output = plib::testing::run_test_base_with_env("cal", &args, b"", C_LOCALE);
    assert_eq!(output.status.code(), Some(1), "{output:?}");
    assert!(output.stdout.is_empty(), "{output:?}");
    String::from_utf8_lossy(&output.stderr).into_owned()
}

#[test]
fn test_cal_lone_operand_is_diagnosed_as_the_year() {
    for arg in ["0", "10000", "x"] {
        let err = cal_stderr(&[arg]);
        assert!(
            err.starts_with("cal: ") && err.contains("year") && !err.contains("MONTH"),
            "cal {arg}: {err}"
        );
    }
}

#[test]
fn test_cal_bad_month_and_year_operands_are_named() {
    assert!(cal_stderr(&["13", "2024"]).contains("month"));
    assert!(cal_stderr(&["abc", "2024"]).contains("month"));
    assert!(cal_stderr(&["1", "0"]).contains("year"));
    assert!(cal_stderr(&["1", "xyz"]).contains("year"));
}
