//! `Date`, `Time` and `DateTime` text: parsing every accepted spelling, `Display` and the stored form.
//!
//! Dates are `Y-M-D`, `Y/M/D` or `D.M.Y` (year with up to 4 digits, month and day with 1 or 2). Times are
//! `H:M[:S[.fraction]]`; fraction digits beyond nanoseconds are dropped and a leap second `:60` becomes `:59`.
//! A date time is a date, then `T`, `t` or spaces, a time and an optional offset (`Z`, `+01:00`, `+0100`); no
//! offset means UTC and a date alone means midnight UTC. RFC 2822 (`Tue, 2 Jan 2024 03:04:05 +0100`) is read
//! as well.

use jiff::ZonedDateTime;
use jiff::civil::{Date, DateTime, Time};
use jiff::tz::{Offset, TimeZone};
use std::fmt::{Display, Formatter};
use std::time::Duration;

/// 1970-01-01, the default `Date`.
pub(crate) const UNIX_EPOCH_DATE: Date = Date::constant(1970, 1, 1);

/// Fraction digits kept; later ones are dropped.
const FRACTION_DIGITS_MAX: u32 = 9;

/// Largest offset from UTC accepted, `±23:59:59`.
const OFFSET_MAX: Duration = Duration::from_secs(23 * 3600 + 59 * 60 + 59);

/// Reads `s` (already trimmed) as a date.
pub(crate) fn parse_date(s: &str) -> Option<Date> {
    let mut c = Cursor::new(s);
    let date = c.date()?;
    c.at_end().then_some(date)
}

/// Reads `s` (already trimmed) as a time of day.
pub(crate) fn parse_time(s: &str) -> Option<Time> {
    let mut c = Cursor::new(s);
    let time = c.time()?;
    c.at_end().then_some(time)
}

/// Reads `s` (already trimmed) as a date and time with an offset.
pub(crate) fn parse_date_time(s: &str) -> Option<ZonedDateTime> {
    parse_iso_date_time(s).or_else(|| jiff::fmt::rfc2822::parse(s).ok())
}

/// Midnight UTC of `date`; `None` past the last instant jiff represents (9999-12-30T22:00:00Z).
pub(crate) fn midnight_utc(date: Date) -> Option<ZonedDateTime> {
    date.to_datetime(Time::MIN)
        .to_zoned_datetime(TimeZone::UTC)
        .ok()
}

fn parse_iso_date_time(s: &str) -> Option<ZonedDateTime> {
    let mut c = Cursor::new(s);
    let date = c.date()?;
    if c.at_end() {
        return midnight_utc(date);
    }
    if !(c.eat(b'T') || c.eat(b't') || c.spaces() > 0) {
        return None;
    }
    let time = c.time()?;
    c.spaces();
    let offset = if c.at_end() { Offset::UTC } else { c.offset()? };
    if !c.at_end() {
        return None;
    }
    let time_zone = if offset == Offset::UTC {
        TimeZone::UTC
    } else {
        TimeZone::fixed(offset)
    };
    DateTime::from_parts(date, time)
        .to_zoned_datetime(time_zone)
        .ok()
}

/// A position in ASCII input. Every read is bounded by the input length.
struct Cursor<'a> {
    s: &'a [u8],
    at: usize,
}

impl<'a> Cursor<'a> {
    fn new(s: &'a str) -> Self {
        Self {
            s: s.as_bytes(),
            at: 0,
        }
    }

    fn at_end(&self) -> bool {
        self.at == self.s.len()
    }

    fn peek(&self) -> Option<u8> {
        self.s.get(self.at).copied()
    }

    fn eat(&mut self, b: u8) -> bool {
        let found = self.peek() == Some(b);
        if found {
            self.at += 1;
        }
        found
    }

    fn spaces(&mut self) -> usize {
        let start = self.at;
        while self.peek().is_some_and(|b| b.is_ascii_whitespace()) {
            self.at += 1;
        }
        self.at - start
    }

    /// `min..=max` decimal digits as a number.
    fn number(&mut self, min: usize, max: usize) -> Option<i32> {
        let start = self.at;
        let mut value = 0i32;
        while self.at - start < max
            && let Some(b) = self.peek().filter(u8::is_ascii_digit)
        {
            value = value * 10 + i32::from(b - b'0');
            self.at += 1;
        }
        (self.at - start >= min).then_some(value)
    }

    fn date(&mut self) -> Option<Date> {
        let start = self.at;
        self.year_first().or_else(|| {
            self.at = start;
            self.day_first()
        })
    }

    /// `Y-M-D` or `Y/M/D`, with an optional sign on the year.
    fn year_first(&mut self) -> Option<Date> {
        let negative = self.eat(b'-');
        if !negative {
            self.eat(b'+');
        }
        let year = self.number(1, 4)?;
        let year = if negative { -year } else { year };
        let separator = self.peek().filter(|b| matches!(b, b'-' | b'/'))?;
        self.at += 1;
        let month = self.number(1, 2)?;
        if !self.eat(separator) {
            return None;
        }
        let day = self.number(1, 2)?;
        civil_date(year, month, day)
    }

    /// `D.M.Y`.
    fn day_first(&mut self) -> Option<Date> {
        let day = self.number(1, 2)?;
        if !self.eat(b'.') {
            return None;
        }
        let month = self.number(1, 2)?;
        if !self.eat(b'.') {
            return None;
        }
        let year = self.number(1, 4)?;
        civil_date(year, month, day)
    }

    /// `H:M[:S[.fraction]]`.
    fn time(&mut self) -> Option<Time> {
        let hour = self.number(1, 2)?;
        if !self.eat(b':') {
            return None;
        }
        let minute = self.number(1, 2)?;
        let mut second = 0;
        let mut nanos = 0;
        if self.eat(b':') {
            second = self.number(1, 2)?;
            if self.eat(b'.') {
                nanos = self.fraction()?;
            }
        }
        // jiff has no leap seconds: `:60` is the last second of the minute
        if second == 60 {
            second = 59;
        }
        Time::new(
            i8::try_from(hour).ok()?,
            i8::try_from(minute).ok()?,
            i8::try_from(second).ok()?,
            nanos,
        )
        .ok()
    }

    /// One or more digits after the decimal point as nanoseconds; digits past the ninth are dropped.
    fn fraction(&mut self) -> Option<i32> {
        let start = self.at;
        let mut nanos = 0i32;
        let mut digits = 0;
        while let Some(b) = self.peek().filter(u8::is_ascii_digit) {
            if digits < FRACTION_DIGITS_MAX {
                nanos = nanos * 10 + i32::from(b - b'0');
                digits += 1;
            }
            self.at += 1;
        }
        if self.at == start {
            return None;
        }
        Some(nanos * 10i32.pow(FRACTION_DIGITS_MAX - digits))
    }

    /// `Z`, `z`, `±HH:MM[:SS]` or `±HHMM`.
    fn offset(&mut self) -> Option<Offset> {
        if self.eat(b'Z') || self.eat(b'z') {
            return Some(Offset::UTC);
        }
        let sign = if self.eat(b'+') {
            1
        } else if self.eat(b'-') {
            -1
        } else {
            return None;
        };
        let hours = self.number(2, 2)?;
        let colon = self.eat(b':');
        let minutes = self.number(2, 2)?;
        let seconds = if colon && self.eat(b':') {
            self.number(2, 2)?
        } else {
            0
        };
        if minutes > 59 || seconds > 59 {
            return None;
        }
        let total = hours * 3600 + minutes * 60 + seconds;
        if u64::try_from(total).ok()? > OFFSET_MAX.as_secs() {
            return None;
        }
        Offset::from_seconds(sign * total).ok()
    }
}

fn civil_date(year: i32, month: i32, day: i32) -> Option<Date> {
    Date::new(
        i16::try_from(year).ok()?,
        i8::try_from(month).ok()?,
        i8::try_from(day).ok()?,
    )
    .ok()
}

/// `2024-01-02`; negative years as `-0001-01-02`.
pub(crate) struct DateText(pub(crate) Date);

impl Display for DateText {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        let d = self.0;
        let year = d.year();
        let sign = if year < 0 { "-" } else { "" };
        write!(
            f,
            "{sign}{:04}-{:02}-{:02}",
            year.unsigned_abs(),
            d.month(),
            d.day()
        )
    }
}

/// `13:04:05`, with `.123`, `.123456` or `.123456789` when there is a fraction.
pub(crate) struct TimeText(pub(crate) Time);

impl Display for TimeText {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        let t = self.0;
        write!(f, "{:02}:{:02}:{:02}", t.hour(), t.minute(), t.second())?;
        match t.subsec_nanosecond() {
            0 => Ok(()),
            n if n % 1_000_000 == 0 => write!(f, ".{:03}", n / 1_000_000),
            n if n % 1_000 == 0 => write!(f, ".{:06}", n / 1_000),
            n => write!(f, ".{n:09}"),
        }
    }
}

/// RFC 3339 in the value's own offset: `2024-01-02T03:04:05.250+01:00`, `Z` for UTC.
pub(crate) struct DateTimeText<'a>(pub(crate) &'a ZonedDateTime);

impl Display for DateTimeText<'_> {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        let dt = self.0;
        write!(f, "{}T{}", DateText(dt.date()), TimeText(dt.time()))?;
        let offset = dt.offset().seconds();
        if offset == 0 {
            return f.write_str("Z");
        }
        let sign = if offset < 0 { '-' } else { '+' };
        let offset = offset.unsigned_abs();
        write!(f, "{sign}{:02}:{:02}", offset / 3600, offset / 60 % 60)?;
        match offset % 60 {
            0 => Ok(()),
            s => write!(f, ":{s:02}"),
        }
    }
}

/// Stored as the `Display` text, read back with the same parser as `try_from_str`.
#[cfg(feature = "serde")]
pub(crate) mod serde_text {
    use super::*;
    use serde::de::Error as _;
    use serde::{Deserialize, Deserializer, Serializer};

    pub(crate) mod date {
        use super::*;

        pub(crate) fn serialize<S: Serializer>(d: &Date, s: S) -> Result<S::Ok, S::Error> {
            s.collect_str(&DateText(*d))
        }

        pub(crate) fn deserialize<'de, D: Deserializer<'de>>(d: D) -> Result<Date, D::Error> {
            let text = String::deserialize(d)?;
            parse_date(text.trim())
                .ok_or_else(|| D::Error::custom(format!("{text:?} is not a date")))
        }
    }

    pub(crate) mod time {
        use super::*;

        pub(crate) fn serialize<S: Serializer>(t: &Time, s: S) -> Result<S::Ok, S::Error> {
            s.collect_str(&TimeText(*t))
        }

        pub(crate) fn deserialize<'de, D: Deserializer<'de>>(d: D) -> Result<Time, D::Error> {
            let text = String::deserialize(d)?;
            parse_time(text.trim())
                .ok_or_else(|| D::Error::custom(format!("{text:?} is not a time")))
        }
    }

    pub(crate) mod date_time {
        use super::*;

        pub(crate) fn serialize<S: Serializer>(
            dt: &ZonedDateTime,
            s: S,
        ) -> Result<S::Ok, S::Error> {
            s.collect_str(&DateTimeText(dt))
        }

        pub(crate) fn deserialize<'de, D: Deserializer<'de>>(
            d: D,
        ) -> Result<ZonedDateTime, D::Error> {
            let text = String::deserialize(d)?;
            parse_date_time(text.trim())
                .ok_or_else(|| D::Error::custom(format!("{text:?} is not a date time")))
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn fraction_digits() {
        let t = |s| parse_time(s).map(|t| t.subsec_nanosecond());
        assert_eq!(t("00:00:00.1"), Some(100_000_000));
        assert_eq!(t("00:00:00.000000001"), Some(1));
        assert_eq!(t("00:00:00.0000000019"), Some(1));
        assert_eq!(t("00:00:00."), None);
    }

    #[test]
    fn offset_with_seconds_round_trips() {
        let dt = parse_date_time("2024-01-02T03:04:05+00:09:21").unwrap();
        assert_eq!(dt.offset().seconds(), 9 * 60 + 21);
        assert_eq!(
            DateTimeText(&dt).to_string(),
            "2024-01-02T03:04:05+00:09:21"
        );
    }
}
