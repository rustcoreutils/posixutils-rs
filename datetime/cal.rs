//
// Copyright (c) 2024-2026 Hemi Labs, Inc.
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

use chrono::{Datelike, TimeZone, Utc};
use clap::Parser;
use gettextrs::gettext;
use plib::{diag, locale};
use std::io::{self, Write};
use std::process;

/// English fallback month names, used when the locale lookup fails.
const MONTH_NAMES: [&str; 12] = [
    "January",
    "February",
    "March",
    "April",
    "May",
    "June",
    "July",
    "August",
    "September",
    "October",
    "November",
    "December",
];

// Julian calendar JDN formula constants
const JDN_JULIAN_YEAR_FACTOR: i64 = 367;
const JDN_JULIAN_MONTH_FACTOR: i64 = 275;
const JDN_JULIAN_EPOCH_OFFSET: i64 = 1729777;

// Gregorian calendar JDN formula constants
const JDN_GREGORIAN_YEAR_BASE: i64 = 4800;
const JDN_GREGORIAN_MONTH_FACTOR: i64 = 153;
const JDN_GREGORIAN_EPOCH_OFFSET: i64 = 32045;

/// Determines if a date is in the Julian calendar era.
/// Julian calendar: January 1, year 1 through September 2, 1752
/// Gregorian calendar: September 14, 1752 through December 31, 9999
fn is_julian(year: u32, month: u32, day: u32) -> bool {
    if year < 1752 {
        return true;
    }
    if year > 1752 {
        return false;
    }
    // year == 1752
    if month < 9 {
        return true;
    }
    if month > 9 {
        return false;
    }
    // September 1752: days 1-2 are Julian, days 14-30 are Gregorian
    day <= 2
}

/// Calculate if a year is a leap year.
/// Julian: divisible by 4
/// Gregorian: divisible by 4, except centuries unless divisible by 400
fn is_leap_year(year: u32, use_julian: bool) -> bool {
    if use_julian {
        year.is_multiple_of(4)
    } else {
        year.is_multiple_of(4) && (!year.is_multiple_of(100) || year.is_multiple_of(400))
    }
}

/// Calculate the Julian Day Number for a given date.
/// Returns different values for Julian vs Gregorian calendar systems.
fn julian_day_number(year: u32, month: u32, day: u32) -> i64 {
    let y = year as i64;
    let m = month as i64;
    let d = day as i64;

    if is_julian(year, month, day) {
        // Julian calendar formula
        JDN_JULIAN_YEAR_FACTOR * y - (7 * (y + 5001 + (m - 9) / 7)) / 4
            + (JDN_JULIAN_MONTH_FACTOR * m) / 9
            + d
            + JDN_JULIAN_EPOCH_OFFSET
    } else {
        // Gregorian calendar formula
        let a = (14 - m) / 12;
        let y_adj = y + JDN_GREGORIAN_YEAR_BASE - a;
        let m_adj = m + 12 * a - 3;
        d + (JDN_GREGORIAN_MONTH_FACTOR * m_adj + 2) / 5 + 365 * y_adj + y_adj / 4 - y_adj / 100
            + y_adj / 400
            - JDN_GREGORIAN_EPOCH_OFFSET
    }
}

/// Calculate day of week (0 = Sunday, 6 = Saturday) for a given date.
fn day_of_week(year: u32, month: u32, day: u32) -> u32 {
    let jdn = julian_day_number(year, month, day);
    ((jdn + 1) % 7) as u32
}

/// Get the days in a month, accounting for the September 1752 gap.
/// September 1752 has only 19 days: 1, 2, then 14-30 (days 3-13 don't exist).
fn days_in_month(year: u32, month: u32) -> Vec<u32> {
    // Special case: September 1752 has only 19 days (1, 2, 14-30)
    if year == 1752 && month == 9 {
        let mut days = vec![1, 2];
        days.extend(14..=30);
        return days;
    }

    // Determine which calendar system to use for leap year calculation
    let use_julian = is_julian(year, month, 1);
    let leap = is_leap_year(year, use_julian);

    let count = match month {
        4 | 6 | 9 | 11 => 30,
        2 => {
            if leap {
                29
            } else {
                28
            }
        }
        _ => 31,
    };

    (1..=count).collect()
}

#[derive(Parser)]
#[command(version, about = gettext("cal - print a calendar"))]
struct Args {
    #[arg(help = gettext(
        "Specify the month to be displayed, represented as a decimal integer from 1 (January) to 12 (December)"
    ))]
    month: Option<String>,

    #[arg(help = gettext(
        "Specify the year for which the calendar is displayed, represented as a decimal integer from 1 to 9999"
    ))]
    year: Option<String>,
}

/// What to print: the operands, read as POSIX reads them.
enum Request {
    /// No operands: the current month, in the timezone `TZ` names.
    CurrentMonth,
    /// One operand: all twelve months of the year.
    Year(u32),
    /// Two operands: one month of one year.
    Month { month: u32, year: u32 },
}

/// A year operand, a decimal integer from 1 to 9999.
fn parse_year(text: &str) -> Result<u32, String> {
    match text.parse::<u32>() {
        Ok(n) if (1..=9999).contains(&n) => Ok(n),
        _ => Err(format!(
            "{} '{text}': {}",
            gettext("invalid year"),
            gettext("must be between 1 and 9999")
        )),
    }
}

/// A month operand, a decimal integer from 1 to 12.
fn parse_month(text: &str) -> Result<u32, String> {
    match text.parse::<u32>() {
        Ok(n) if (1..=12).contains(&n) => Ok(n),
        _ => Err(format!(
            "{} '{text}': {}",
            gettext("invalid month"),
            gettext("must be between 1 and 12")
        )),
    }
}

impl Request {
    /// The request the operands make; a lone operand is the year.
    fn from_args(args: Args) -> Result<Self, String> {
        Ok(match (args.month, args.year) {
            (None, _) => Request::CurrentMonth,
            (Some(year), None) => Request::Year(parse_year(&year)?),
            (Some(month), Some(year)) => Request::Month {
                month: parse_month(&month)?,
                year: parse_year(&year)?,
            },
        })
    }
}

/// Localized full month name (`%B`) for `month` (1–12), honoring `LC_TIME`,
/// in the locale's own encoding. The name is year-independent, so a fixed
/// safe date (the 15th at noon, where a timezone offset can never shift it
/// into an adjacent month) is used. Falls back to the English name on any
/// locale/format error.
fn month_name(month: u32) -> Vec<u8> {
    if let Some(dt) = Utc.with_ymd_and_hms(2001, month, 15, 12, 0, 0).single() {
        if let Ok(name) = locale::strftime_bytes("%B", dt.timestamp()) {
            if !name.is_empty() {
                return name;
            }
        }
    }
    MONTH_NAMES[(month - 1) as usize].as_bytes().to_vec()
}

/// Two-character weekday abbreviations, Sunday first, honoring `LC_TIME`
/// (e.g. `"Su Mo Tu We Th Fr Sa"` in the C locale), in the locale's own
/// encoding. The reference weekday is read back via `%w` so the alignment is
/// correct under any `TZ`. Falls back to the English header on any
/// locale/format error.
fn weekday_header() -> Vec<u8> {
    const FALLBACK: &[u8] = b"Su Mo Tu We Th Fr Sa";
    // A noon four weeks after the epoch; read its local weekday (0 = Sunday).
    let base: i64 = 28 * 86400 + 43200;
    let wd0 = match locale::strftime_bytes("%w", base)
        .ok()
        .and_then(|s| std::str::from_utf8(&s).ok()?.trim().parse::<i64>().ok())
    {
        Some(w) => w,
        None => return FALLBACK.to_vec(),
    };

    let mut header = Vec::new();
    for slot in 0..7 {
        let epoch = base + (slot - wd0).rem_euclid(7) * 86400;
        let abbr = match locale::strftime_bytes("%a", epoch) {
            Ok(name) => name,
            Err(_) => return FALLBACK.to_vec(),
        };
        if abbr.is_empty() {
            return FALLBACK.to_vec();
        }
        if slot > 0 {
            header.push(b' ');
        }
        for ch in locale::mb_char_slices(&abbr).into_iter().take(2) {
            header.extend_from_slice(ch);
        }
    }
    header
}

fn print_month(month: u32, year: u32) {
    let mut out = io::stdout();
    let mut head = b"    ".to_vec();
    head.extend_from_slice(&month_name(month));
    head.extend_from_slice(format!(" {year}\n").as_bytes());
    head.extend_from_slice(&weekday_header());
    head.push(b'\n');
    if let Err(e) = out.write_all(&head) {
        diag::write_error(&e);
        process::exit(1);
    }

    let days = days_in_month(year, month);
    let first_day = days[0];
    let start_weekday = day_of_week(year, month, first_day);

    // Print initial padding
    for _ in 0..start_weekday {
        print!("   ");
    }

    let mut current_weekday = start_weekday;
    for &day in &days {
        print!("{:2} ", day);
        current_weekday += 1;

        // Handle September 1752 gap: after day 2, next is day 14
        // We need to add padding for the missing days 3-13
        if year == 1752 && month == 9 && day == 2 {
            // After day 2 (Thursday), we jump to day 14 (Saturday)
            // Day 2 is at position 4 (Thursday), day 14 should be at position 6 (Saturday)
            // So we need to advance to Saturday position
            if current_weekday.is_multiple_of(7) {
                println!();
            }
            // Add padding to move from Friday (position 5) to Saturday (position 6)
            // Actually, we need to calculate where day 14 falls
            let day14_weekday = day_of_week(1752, 9, 14);
            while current_weekday % 7 != day14_weekday {
                print!("   ");
                current_weekday += 1;
                if current_weekday.is_multiple_of(7) {
                    println!();
                }
            }
            continue;
        }

        if current_weekday.is_multiple_of(7) {
            println!();
        }
    }

    // Final newline if we didn't end on a Sunday
    if !current_weekday.is_multiple_of(7) {
        println!();
    }
}

fn print_year(year: u32) {
    for month in 1..=12 {
        print_month(month, year);
        println!();
    }
}

fn main() {
    diag::init_locale("cal");

    let request = match Request::from_args(plib::optarg::parse::<Args>()) {
        Ok(request) => request,
        Err(msg) => {
            diag::error(&msg);
            process::exit(1);
        }
    };

    match request {
        Request::CurrentMonth => {
            let now = chrono::Local::now();
            // The current year is far inside 1..=9999.
            print_month(now.month(), now.year().unsigned_abs());
        }
        Request::Year(year) => print_year(year),
        Request::Month { month, year } => print_month(month, year),
    }
}
