//! `Variant::try_from_str(v.to_string(), &v.ty()) == v` and `default_of` invariants.
//!
//! Exceptions (documented):
//! * `StrList` elements containing `,` `;` or tab, or with surrounding whitespace;
//! * `List` / `Map` elements of kinds other than Empty/Bool/Number/Str/List/Map come back as `Str`,
//!   and number types are normalized to I64 / F64;
//! * `Str` is always returned verbatim.
use rvariant::jiff::Timestamp;
use rvariant::jiff::civil::{date, time};
use rvariant::si_dynamic::{BaseUnit, Prefix, Unit, UnitExpr};
use rvariant::*;

fn samples() -> Vec<Variant> {
    let kohm = Unit {
        prefix: Prefix::Kilo,
        base: BaseUnit::Ohm,
        exp: 1,
    };
    let uf = Unit {
        prefix: Prefix::Micro,
        base: BaseUnit::Farad,
        exp: 1,
    };
    let km2 = Unit {
        prefix: Prefix::Kilo,
        base: BaseUnit::Meter,
        exp: 2,
    };
    let variants: Vec<String> = vec!["Red".into(), "Green".into(), "Blue".into()];
    vec![
        Variant::Empty,
        Variant::Bool(true),
        Variant::Bool(false),
        Variant::str("hello, world"),
        Variant::str(""),
        Variant::StrList(vec!["a".into(), "".into(), "b c".into()]),
        Variant::StrList(vec![]),
        Variant::Number(Number::I8(-128)),
        Variant::Number(Number::I16(i16::MAX)),
        Variant::i32(-42),
        Variant::i64(i64::MIN),
        Variant::Number(Number::I128(i128::MIN)),
        Variant::Number(Number::U8(255)),
        Variant::Number(Number::U16(0)),
        Variant::u32(u32::MAX),
        Variant::u64(u64::MAX),
        Variant::Number(Number::U128(u128::MAX)),
        Variant::f32(0.1),
        Variant::f32(-1e-30),
        Variant::f32(f32::MAX),
        Variant::f64(0.1 + 0.2),
        Variant::f64(f64::MIN_POSITIVE),
        Variant::f64(f64::INFINITY),
        Variant::f64(f64::NEG_INFINITY),
        Variant::si(F32(4.7), kohm.clone()),
        Variant::si(F64(0.1), uf.clone()),
        Variant::si(-3i32, Unit::base(BaseUnit::Volt)),
        Variant::si(F32(25.0), Unit::base(BaseUnit::DegreeCelsius)),
        Variant::si(F64(2.5), km2),
        Variant::si(F32(3.0), Unit::one()),
        Variant::SIRange {
            start: Number::F32((-40.0).into()),
            start_inclusive: true,
            end: Number::F32(85.0.into()),
            end_inclusive: false,
            unit: BaseUnit::DegreeCelsius.into(),
        },
        Variant::SIRange {
            start: Number::I32(1),
            start_inclusive: false,
            end: Number::I32(10),
            end_inclusive: true,
            unit: uf.into(),
        },
        Variant::enumeration("Color", "Green", variants.clone()),
        Variant::MultiSelectionEnum {
            name: "Color".into(),
            selected: vec!["Red".into(), "Blue".into()],
            variants: variants.clone().into(),
        },
        Variant::MultiSelectionEnum {
            name: "Color".into(),
            selected: vec![],
            variants: variants.into(),
        },
        Variant::Binary(vec![0, 1, 0xfe, 0xff]),
        Variant::Binary(vec![]),
        Variant::List(vec![
            Variant::i64(1),
            Variant::f64(2.0),
            Variant::str("x\ny \"z\" \\"),
            Variant::Bool(false),
            Variant::Empty,
            Variant::List(vec![]),
        ]),
        Variant::Map(
            [
                (Variant::str("a"), Variant::i64(1)),
                (Variant::i64(2), Variant::List(vec![Variant::f64(0.5)])),
            ]
            .into_iter()
            .collect(),
        ),
        Variant::Date(date(2024, 12, 31)),
        Variant::Date(date(-9999, 1, 1)),
        Variant::Time(time(23, 59, 1, 123_456_000)),
        Variant::Time(time(0, 0, 0, 0)),
        Variant::from(Timestamp::from_second(1_704_164_645).unwrap()),
        Variant::try_from_str("2024-01-02T03:04:05.123+05:30", &VariantTy::DateTime).unwrap(),
        Variant::Instant(NanoSeconds(0)),
        Variant::Instant(NanoSeconds(999)),
        Variant::Instant(NanoSeconds(1_500)),
        Variant::Instant(NanoSeconds(-2_000_001)),
        Variant::Instant(NanoSeconds(i64::MAX)),
        Variant::Instant(NanoSeconds(i64::MIN)),
        Variant::money("EUR", 2, 123456789012),
        Variant::money("$", 4, -1),
        Variant::money("", 0, i64::MAX),
        Variant::money("BTC", 18, i64::MIN),
        Variant::Tolerance {
            min: Number::F32((-5.0).into()),
            min_unit: percent(),
            max: Number::F32(5.0.into()),
            max_unit: percent(),
        },
        Variant::Tolerance {
            min: Number::I32(-10),
            min_unit: percent(),
            max: Number::I32(20),
            max_unit: percent(),
        },
        Variant::Tolerance {
            min: Number::F64((-0.1).into()),
            min_unit: UnitExpr::one(),
            max: Number::F64(0.2.into()),
            max_unit: percent(),
        },
        Variant::Tolerance {
            min: Number::F32((-0.25).into()),
            min_unit: Unit::new(Prefix::Pico, BaseUnit::Farad, 1).into(),
            max: Number::F32(0.25.into()),
            max_unit: Unit::new(Prefix::Pico, BaseUnit::Farad, 1).into(),
        },
        Variant::Tolerance {
            min: Number::I32(-50),
            min_unit: UnitExpr::from(Unit::new(Prefix::Micro, BaseUnit::Ratio, 1))
                / UnitExpr::from(BaseUnit::DegreeCelsius),
            max: Number::I32(50),
            max_unit: UnitExpr::from(Unit::new(Prefix::Micro, BaseUnit::Ratio, 1))
                / UnitExpr::from(BaseUnit::DegreeCelsius),
        },
    ]
}

#[test]
fn display_parse_roundtrip() {
    for v in samples() {
        let ty = v.ty();
        let s = v.to_string();
        if v == Variant::Empty {
            assert_eq!(s, "");
            continue;
        }
        let back = Variant::try_from_str(&s, &ty);
        assert_eq!(back.as_ref(), Ok(&v), "{v:?} displayed as {s:?}");
    }
}

#[test]
fn convert_to_str_and_back() {
    for v in samples() {
        if v == Variant::Empty {
            continue;
        }
        let ty = v.ty();
        let s = v.clone().convert_to(&VariantTy::Str).unwrap();
        assert_eq!(s.convert_to(&ty), Ok(v));
    }
}

#[test]
fn default_of_has_requested_type() {
    for v in samples() {
        let ty = v.ty();
        assert_eq!(Variant::default_of(&ty).ty(), ty);
    }
}

#[cfg(feature = "serde")]
#[test]
fn serde_json_roundtrip() {
    for v in samples() {
        // JSON cannot represent infinity
        if let Variant::Number(Number::F64(f)) = &v
            && !f.0.is_finite()
        {
            continue;
        }
        // Enum values store only the selection and get the rest back from their type (SER-3)
        let ty = v.ty();
        let json = serde_json::to_string(&v).unwrap();
        let back: Variant = serde_json::from_str(&json).unwrap();
        assert_eq!(back.restore(&ty), Ok(v), "{json}");
        let json = serde_json::to_string(&ty).unwrap();
        assert_eq!(serde_json::from_str::<VariantTy>(&json).unwrap(), ty);
    }
}

fn percent() -> UnitExpr {
    Unit::new(Prefix::Centi, BaseUnit::Ratio, 1).into()
}

/// Every accepted spelling of `Date`, `Time` and `DateTime` and the `Display` it parses to (PARSE-8).
const DATE_TIME_INPUTS: &[(VariantTy, &str, &str)] = &[
    (VariantTy::Date, "2024-01-02", "2024-01-02"),
    (VariantTy::Date, " 2024-01-02 ", "2024-01-02"),
    (VariantTy::Date, "2024/01/02", "2024-01-02"),
    (VariantTy::Date, "02.01.2024", "2024-01-02"),
    (VariantTy::Date, "2.1.2024", "2024-01-02"),
    (VariantTy::Date, "2024-1-2", "2024-01-02"),
    (VariantTy::Date, "2024/1/2", "2024-01-02"),
    (VariantTy::Date, "24-01-02", "0024-01-02"),
    (VariantTy::Date, "02.01.24", "0024-01-02"),
    (VariantTy::Date, "0000-01-01", "0000-01-01"),
    (VariantTy::Date, "-0001-01-01", "-0001-01-01"),
    (VariantTy::Date, "9999-12-31", "9999-12-31"),
    (VariantTy::Date, "2024-02-29", "2024-02-29"),
    (VariantTy::Time, "12:30", "12:30:00"),
    (VariantTy::Time, "12:30 ", "12:30:00"),
    (VariantTy::Time, "1:2", "01:02:00"),
    (VariantTy::Time, "12:30:45", "12:30:45"),
    (VariantTy::Time, "12:30:45.1", "12:30:45.100"),
    (VariantTy::Time, "12:30:45.123", "12:30:45.123"),
    (VariantTy::Time, "12:30:45.1234", "12:30:45.123400"),
    (VariantTy::Time, "12:30:45.123456", "12:30:45.123456"),
    (VariantTy::Time, "12:30:45.1234567", "12:30:45.123456700"),
    (VariantTy::Time, "12:30:45.123456789", "12:30:45.123456789"),
    (VariantTy::Time, "12:30:45.1234567891", "12:30:45.123456789"),
    // RFC 3339
    (
        VariantTy::DateTime,
        "2024-01-02T03:04:05+01:00",
        "2024-01-02T03:04:05+01:00",
    ),
    (
        VariantTy::DateTime,
        "2024-01-02T03:04:05Z",
        "2024-01-02T03:04:05Z",
    ),
    (
        VariantTy::DateTime,
        "2024-01-02t03:04:05z",
        "2024-01-02T03:04:05Z",
    ),
    (
        VariantTy::DateTime,
        "2024-01-02 03:04:05Z",
        "2024-01-02T03:04:05Z",
    ),
    (
        VariantTy::DateTime,
        "2024-01-02T03:04:05+00:00",
        "2024-01-02T03:04:05Z",
    ),
    (
        VariantTy::DateTime,
        "2024-01-02T03:04:05-00:00",
        "2024-01-02T03:04:05Z",
    ),
    (
        VariantTy::DateTime,
        "2024-01-02T03:04:05.123+05:30",
        "2024-01-02T03:04:05.123+05:30",
    ),
    (
        VariantTy::DateTime,
        "2024-01-02T03:04:05.5Z",
        "2024-01-02T03:04:05.500Z",
    ),
    (
        VariantTy::DateTime,
        "2024-01-02T03:04:05.123456789-08:00",
        "2024-01-02T03:04:05.123456789-08:00",
    ),
    (
        VariantTy::DateTime,
        "2024-01-02T03:04:05.1234567891Z",
        "2024-01-02T03:04:05.123456789Z",
    ),
    (
        VariantTy::DateTime,
        "2024-01-02T03:04:05+23:59",
        "2024-01-02T03:04:05+23:59",
    ),
    (
        VariantTy::DateTime,
        "0000-01-01T00:00:00+01:00",
        "0000-01-01T00:00:00+01:00",
    ),
    (
        VariantTy::DateTime,
        "9999-12-30T21:59:59.999999999Z",
        "9999-12-30T21:59:59.999999999Z",
    ),
    (
        VariantTy::DateTime,
        "-9999-01-02T02:00:00Z",
        "-9999-01-02T02:00:00Z",
    ),
    (
        VariantTy::DateTime,
        "1969-12-31T23:59:59.999999999Z",
        "1969-12-31T23:59:59.999999999Z",
    ),
    // chrono's `Display` of a `DateTime<FixedOffset>` and its variants
    (
        VariantTy::DateTime,
        "2024-01-02 03:04:05 +01:00",
        "2024-01-02T03:04:05+01:00",
    ),
    (
        VariantTy::DateTime,
        "2024-01-02 03:04:05.5 +01:00",
        "2024-01-02T03:04:05.500+01:00",
    ),
    (
        VariantTy::DateTime,
        "2024-01-02 03:04:05+01:00",
        "2024-01-02T03:04:05+01:00",
    ),
    (
        VariantTy::DateTime,
        "2024-01-02 03:04:05.25+01:00",
        "2024-01-02T03:04:05.250+01:00",
    ),
    (
        VariantTy::DateTime,
        "2024-01-02 03:04:05 +0100",
        "2024-01-02T03:04:05+01:00",
    ),
    // RFC 2822
    (
        VariantTy::DateTime,
        "Tue, 2 Jan 2024 03:04:05 +0100",
        "2024-01-02T03:04:05+01:00",
    ),
    (
        VariantTy::DateTime,
        "tue, 2 jan 2024 03:04:05 +0100",
        "2024-01-02T03:04:05+01:00",
    ),
    (
        VariantTy::DateTime,
        "2 Jan 2024 03:04:05 +0100",
        "2024-01-02T03:04:05+01:00",
    ),
    (
        VariantTy::DateTime,
        "Tue, 2 Jan 2024 03:04 +0100",
        "2024-01-02T03:04:00+01:00",
    ),
    (
        VariantTy::DateTime,
        "Tue, 2 Jan 24 03:04:05 +0100",
        "2024-01-02T03:04:05+01:00",
    ),
    (
        VariantTy::DateTime,
        "Tue, 02 Jan 2024 03:04:05 GMT",
        "2024-01-02T03:04:05Z",
    ),
    (
        VariantTy::DateTime,
        "Tue, 2 Jan 2024 03:04:05 Z",
        "2024-01-02T03:04:05Z",
    ),
    (
        VariantTy::DateTime,
        "Tue, 2 Jan 2024 03:04:05 -0000",
        "2024-01-02T03:04:05Z",
    ),
    (
        VariantTy::DateTime,
        "Tue, 2 Jan 2024 03:04:05 EST",
        "2024-01-02T03:04:05-05:00",
    ),
    (
        VariantTy::DateTime,
        "Tue, 2 Jan 2024 03:04:05 PST",
        "2024-01-02T03:04:05-08:00",
    ),
    (
        VariantTy::DateTime,
        "Tue, 2 Jan 2024 03:04:05 A",
        "2024-01-02T03:04:05Z",
    ),
    // accepted since the move to jiff
    (
        VariantTy::DateTime,
        "2024-01-02T03:04:05+0100",
        "2024-01-02T03:04:05+01:00",
    ),
    (
        VariantTy::DateTime,
        "2024-01-02T03:04+01:00",
        "2024-01-02T03:04:00+01:00",
    ),
    (
        VariantTy::DateTime,
        "2024-01-02T03:04:05+00:09:21",
        "2024-01-02T03:04:05+00:09:21",
    ),
    (
        VariantTy::DateTime,
        "2024/01/02 03:04",
        "2024-01-02T03:04:00Z",
    ),
    (
        VariantTy::DateTime,
        "02.01.2024 03:04",
        "2024-01-02T03:04:00Z",
    ),
    (VariantTy::DateTime, "-0001-01-01", "-0001-01-01T00:00:00Z"),
    // jiff has no leap seconds: `:60` is the last second of the minute
    (VariantTy::Time, "23:59:60", "23:59:59"),
    (VariantTy::Time, "23:59:60.5", "23:59:59.500"),
    (
        VariantTy::DateTime,
        "2024-01-02T23:59:60Z",
        "2024-01-02T23:59:59Z",
    ),
    // no offset: UTC
    (
        VariantTy::DateTime,
        "2024-01-02 03:04:05",
        "2024-01-02T03:04:05Z",
    ),
    (
        VariantTy::DateTime,
        "2024-01-02T03:04:05",
        "2024-01-02T03:04:05Z",
    ),
    (
        VariantTy::DateTime,
        "2024-01-02 03:04",
        "2024-01-02T03:04:00Z",
    ),
    (
        VariantTy::DateTime,
        "2024-01-02T03:04",
        "2024-01-02T03:04:00Z",
    ),
    (
        VariantTy::DateTime,
        "2024-01-02 3:04",
        "2024-01-02T03:04:00Z",
    ),
    (
        VariantTy::DateTime,
        "2024-01-02  03:04",
        "2024-01-02T03:04:00Z",
    ),
    (
        VariantTy::DateTime,
        "2024-01-02 03:04:05.123456",
        "2024-01-02T03:04:05.123456Z",
    ),
    (
        VariantTy::DateTime,
        "2024-01-02T03:04:05.5",
        "2024-01-02T03:04:05.500Z",
    ),
    // date only: midnight UTC
    (VariantTy::DateTime, "2024-01-02", "2024-01-02T00:00:00Z"),
    (VariantTy::DateTime, " 2024/1/2 ", "2024-01-02T00:00:00Z"),
    (VariantTy::DateTime, "2.1.2024", "2024-01-02T00:00:00Z"),
    (VariantTy::DateTime, "02.01.24", "0024-01-02T00:00:00Z"),
];

/// Spellings `Date`, `Time` and `DateTime` reject.
const DATE_TIME_REJECTED: &[(VariantTy, &str)] = &[
    (VariantTy::Date, ""),
    (VariantTy::Date, "x"),
    (VariantTy::Date, "2024-02-30"),
    (VariantTy::Date, "2023-02-29"),
    (VariantTy::Date, "20240102"),
    (VariantTy::Date, "2024-01-02x"),
    (VariantTy::Date, "01/02/2024"),
    (VariantTy::Date, "2024-W01-1"),
    (VariantTy::Date, "2024-002"),
    (VariantTy::Date, "2024-01-02T03:04:05Z"),
    (VariantTy::Time, ""),
    (VariantTy::Time, "24:00"),
    (VariantTy::Time, "12:60"),
    (VariantTy::Time, "12:30:61"),
    (VariantTy::Time, "12:30:45,5"),
    (VariantTy::Time, "123045"),
    (VariantTy::Time, "12h30"),
    (VariantTy::Time, "12:30:45Z"),
    (VariantTy::Time, "12:30:45+01:00"),
    (VariantTy::DateTime, ""),
    (VariantTy::DateTime, "now"),
    (VariantTy::DateTime, "2024-01-02T03:04:05,5Z"),
    (VariantTy::DateTime, "2024-01-02T03:04:05+01"),
    (VariantTy::DateTime, "2024-01-02T03:04:05+24:00"),
    (VariantTy::DateTime, "2024-01-02T03:04:05[+01:00]"),
    (
        VariantTy::DateTime,
        "2024-01-02T03:04:05+01:00[Europe/Paris]",
    ),
    (VariantTy::DateTime, "2024-01-02 03:04:05 UTC"),
    (VariantTy::DateTime, "Wed, 2 Jan 2024 03:04:05 +0100"),
    // years beyond ±9999, and instants past jiff's range (9999-12-30T22:00:00Z)
    (VariantTy::Date, "+10000-01-01"),
    (VariantTy::Date, "10000-01-01"),
    (VariantTy::DateTime, "+10000-01-01T00:00:00Z"),
    (VariantTy::DateTime, "9999-12-31T23:59:59-01:00"),
    (VariantTy::DateTime, "9999-12-31"),
];

#[test]
fn date_time_spellings() {
    for (ty, input, shown) in DATE_TIME_INPUTS {
        let v = Variant::try_from_str(input, ty).unwrap_or_else(|e| panic!("{input:?}: {e}"));
        assert_eq!(v.to_string(), *shown, "{input:?}");
        assert_eq!(Variant::try_from_str(shown, ty), Ok(v.clone()), "{input:?}");
        assert_eq!(Variant::str(*input).convert_to(ty), Ok(v), "{input:?}");
    }
    for (ty, input) in DATE_TIME_REJECTED {
        assert!(Variant::try_from_str(input, ty).is_err(), "{ty} {input:?}");
    }
}

/// `DateTime` keeps the offset it was given, and equality compares the instant.
#[test]
fn date_time_offset_and_equality() {
    let ty = VariantTy::DateTime;
    let plus_one = Variant::try_from_str("2024-01-02T03:04:05+01:00", &ty).unwrap();
    let utc = Variant::try_from_str("2024-01-02T02:04:05Z", &ty).unwrap();
    assert_eq!(plus_one, utc);
    assert_eq!(plus_one.to_string(), "2024-01-02T03:04:05+01:00");
    assert_eq!(utc.to_string(), "2024-01-02T02:04:05Z");
}

#[test]
fn date_time_conversions() {
    let dt = Variant::try_from_str("2024-01-02T23:04:05.5-08:00", &VariantTy::DateTime).unwrap();
    // the date and time as written, in the value's own offset
    assert_eq!(
        dt.clone().convert_to(&VariantTy::Date).unwrap().to_string(),
        "2024-01-02"
    );
    assert_eq!(
        dt.clone().convert_to(&VariantTy::Time).unwrap().to_string(),
        "23:04:05.500"
    );
    assert_eq!(
        dt.convert_to(&VariantTy::Str).unwrap(),
        Variant::str("2024-01-02T23:04:05.500-08:00")
    );
    let date = Variant::try_from_str("2024-01-02", &VariantTy::Date).unwrap();
    assert_eq!(
        date.convert_to(&VariantTy::DateTime).unwrap().to_string(),
        "2024-01-02T00:00:00Z"
    );
    // midnight UTC of the last day is past the last instant jiff holds (9999-12-30T22:00:00Z)
    let last_day = Variant::try_from_str("9999-12-31", &VariantTy::Date).unwrap();
    assert!(matches!(
        last_day.convert_to(&VariantTy::DateTime),
        Err(Error::OutOfRange { .. })
    ));
    let time = Variant::try_from_str("12:30", &VariantTy::Time).unwrap();
    assert!(time.clone().convert_to(&VariantTy::Date).is_err());
    assert!(time.convert_to(&VariantTy::DateTime).is_err());
    assert_eq!(
        Variant::default_of(&VariantTy::Date).to_string(),
        "1970-01-01"
    );
    assert_eq!(
        Variant::default_of(&VariantTy::Time).to_string(),
        "00:00:00"
    );
    assert_eq!(
        Variant::default_of(&VariantTy::DateTime).to_string(),
        "1970-01-01T00:00:00Z"
    );
}
