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

/// The weekday header, Sunday first, honoring `LC_TIME` (e.g.
/// `"Su Mo Tu We Th Fr Sa"` in the C locale), in the locale's own encoding:
/// each abbreviation cut and padded to the two columns a day number takes.
/// The reference weekday is read back via `%w` so the alignment is correct
/// under any `TZ`. Falls back to the English header on any locale/format
/// error.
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
            Ok(name) if !name.is_empty() => name,
            _ => return FALLBACK.to_vec(),
        };
        if slot > 0 {
            header.push(b' ');
        }
        let (abbr, width) = truncate_to_width(&abbr, DAY_WIDTH);
        header.resize(header.len() + (DAY_WIDTH - width), b' ');
        header.extend_from_slice(&abbr);
    }
    header
}

/// Columns a day number takes.
const DAY_WIDTH: usize = 2;
/// Columns a month takes: seven days and the blanks between them.
const MONTH_WIDTH: usize = 7 * DAY_WIDTH + 6;
/// Blanks between the months of a row of the year calendar.
const GUTTER: usize = 2;
/// Months in a row of the year calendar.
const MONTHS_PER_ROW: usize = 3;

/// The longest prefix of `text` that fits in `width` columns, cut between
/// characters, and the columns it takes.
fn truncate_to_width(text: &[u8], width: usize) -> (Vec<u8>, usize) {
    let mut kept = Vec::with_capacity(text.len());
    let mut used = 0;
    for ch in locale::mb_char_slices(text) {
        let w = locale::display_width(ch);
        if used + w > width {
            break;
        }
        kept.extend_from_slice(ch);
        used += w;
    }
    (kept, used)
}

/// `text` centered in exactly `width` columns, cut to fit; any odd blank goes
/// on the right.
fn center(text: &[u8], width: usize) -> Vec<u8> {
    let (text, used) = truncate_to_width(text, width);
    let left = (width - used) / 2;
    let mut line = vec![b' '; left];
    line.extend_from_slice(&text);
    line.resize(line.len() + (width - used - left), b' ');
    line
}

/// The week rows of `month` in `year`, each exactly [`MONTH_WIDTH`]
/// columns: each day under its weekday, so the days September 1752 lacks
/// leave no hole.
fn week_rows(month: u32, year: u32) -> Vec<Vec<u8>> {
    let mut rows = Vec::new();
    let mut row = Vec::with_capacity(MONTH_WIDTH);
    for day in days_in_month(year, month) {
        let column = day_of_week(year, month, day) as usize;
        if column == 0 && !row.is_empty() {
            rows.push(std::mem::take(&mut row));
        }
        // Cell `column` starts at column * (DAY_WIDTH + 1).
        row.resize(column * (DAY_WIDTH + 1), b' ');
        row.extend_from_slice(format!("{day:>DAY_WIDTH$}").as_bytes());
    }
    rows.push(row);
    for row in &mut rows {
        row.resize(MONTH_WIDTH, b' ');
    }
    rows
}

/// The lines of one month: `title` centered, the weekday header, the weeks.
/// Every line is exactly [`MONTH_WIDTH`] columns.
fn month_block(month: u32, year: u32, title: &[u8], weekdays: &[u8]) -> Vec<Vec<u8>> {
    let mut lines = vec![center(title, MONTH_WIDTH), weekdays.to_vec()];
    lines.extend(week_rows(month, year));
    lines
}

/// Append `line` and a newline to `out`, without the trailing blanks the
/// fixed-width layout pads it with.
fn push_line(out: &mut Vec<u8>, line: &[u8]) {
    let end = line.iter().rposition(|&b| b != b' ').map_or(0, |i| i + 1);
    out.extend_from_slice(&line[..end]);
    out.push(b'\n');
}

/// One month, titled with its name and year.
fn render_month(month: u32, year: u32) -> Vec<u8> {
    let year_text = format!(" {year}");
    // Cut the name, not the year, if the title is too wide.
    let (mut title, _) = truncate_to_width(&month_name(month), MONTH_WIDTH - year_text.len());
    title.extend_from_slice(year_text.as_bytes());

    let mut out = Vec::new();
    for line in month_block(month, year, &title, &weekday_header()) {
        push_line(&mut out, &line);
    }
    out
}

/// All twelve months of `year`, three to a row under the year.
fn render_year(year: u32) -> Vec<u8> {
    let width = MONTHS_PER_ROW * MONTH_WIDTH + (MONTHS_PER_ROW - 1) * GUTTER;
    let weekdays = weekday_header();
    let mut out = Vec::new();
    push_line(&mut out, &center(year.to_string().as_bytes(), width));

    let months: Vec<u32> = (1..=12).collect();
    for row in months.chunks(MONTHS_PER_ROW) {
        out.push(b'\n');
        let blocks: Vec<Vec<Vec<u8>>> = row
            .iter()
            .map(|&m| month_block(m, year, &month_name(m), &weekdays))
            .collect();
        let height = blocks.iter().map(Vec::len).max().unwrap_or(0);
        for i in 0..height {
            let mut line = Vec::with_capacity(width);
            for (n, block) in blocks.iter().enumerate() {
                if n > 0 {
                    line.resize(line.len() + GUTTER, b' ');
                }
                match block.get(i) {
                    Some(text) => line.extend_from_slice(text),
                    None => line.resize(line.len() + MONTH_WIDTH, b' '),
                }
            }
            push_line(&mut out, &line);
        }
    }
    out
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

    let text = match request {
        Request::CurrentMonth => {
            let now = chrono::Local::now();
            // The current year is far inside 1..=9999.
            render_month(now.month(), now.year().unsigned_abs())
        }
        Request::Year(year) => render_year(year),
        Request::Month { month, year } => render_month(month, year),
    };
    if let Err(e) = io::stdout()
        .write_all(&text)
        .and_then(|()| io::stdout().flush())
    {
        diag::write_error(&e);
        process::exit(1);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    // The test process never calls setlocale, so these run in the C locale:
    // one column a byte, a byte above ASCII included.

    #[test]
    fn truncate_cuts_at_the_width() {
        assert_eq!(truncate_to_width(b"f\xe9vrier", 3), (b"f\xe9v".to_vec(), 3));
        assert_eq!(truncate_to_width(b"May", 20), (b"May".to_vec(), 3));
        assert_eq!(truncate_to_width(b"", 2), (Vec::new(), 0));
    }

    #[test]
    fn center_pads_to_exactly_the_width() {
        assert_eq!(center(b"abc", 6), b" abc  ");
        assert_eq!(center(b"abcdefgh", 4), b"abcd");
        assert_eq!(center(b"", 2), b"  ");
    }

    #[test]
    fn week_rows_are_month_width() {
        for (month, year) in [(9, 1752), (2, 2026), (1, 1), (12, 9999)] {
            for row in week_rows(month, year) {
                assert_eq!(row.len(), MONTH_WIDTH, "{month}/{year}");
            }
        }
    }
}
