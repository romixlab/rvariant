//! Dynamically typed value ([`Variant`]) together with a parameterized type descriptor
//! ([`VariantTy`]), inspired by Qt's `QVariant`.
//!
//! Main operations:
//! * [`Variant::try_from_str`] - parse user input / CSV cells as a given type;
//! * [`Variant::convert_to`] / [`Variant::convert_lossy`] - convert between types;
//! * [`Display`](std::fmt::Display) - human-readable form, which [`Variant::try_from_str`] parses back
//!   (`parse(v.to_string(), v.ty()) == v` for all kinds, see `tests/roundtrip.rs` for the exact
//!   guarantees);
//! * [`Variant::parse_vendor`] - read vendor text (`13.7 kOhms`, `0.063W, 1/16W`, `2pF @ 0V, 1MHz`) with its
//!   conditions and warnings;
//! * typed accessors (`as_u32`, `as_date_time`, ...) and `From` / `TryFrom` impls.

mod convert;
#[cfg(feature = "corpus")]
pub mod corpus;
mod date_time;
mod decimal;
mod display;
mod error;
mod literal;
mod map;
mod number;
mod parse;
#[cfg(feature = "serde")]
mod seed;
mod si;
pub mod util;
mod vendor;

pub use crate::error::Error;
pub use crate::map::Map;
pub use crate::number::{F32, F64, Number, NumberTy};
#[cfg(feature = "serde")]
pub use crate::seed::VariantSeed;
pub use crate::vendor::{MAX_VENDOR_LEN, VendorValue, VendorWarning};
pub use jiff;
use jiff::ZonedDateTime;
use jiff::civil::{Date, Time};
pub use si_dynamic;
use si_dynamic::UnitExpr;
use std::sync::Arc;
use strum::{AsRefStr, EnumDiscriminants, EnumIter};

#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord, Hash, Default)]
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
pub enum Variant {
    #[default]
    Empty,
    Bool(bool),
    Str(String),
    StrList(Vec<String>),
    Number(Number),
    /// Physical quantity, `value` is expressed in `unit` (including its prefix).
    SI {
        value: Number,
        unit: UnitExpr,
    },
    SIRange {
        start: Number,
        start_inclusive: bool,
        end: Number,
        end_inclusive: bool,
        unit: UnitExpr,
    },

    /// With `serde` only `selected` is stored: `name` and `variants` belong to the type, not to the
    /// value, and come back from the [`VariantTy`] with [`Variant::restore`] (or [`VariantSeed`]).
    Enum {
        #[cfg_attr(feature = "serde", serde(skip))]
        name: Arc<str>,
        selected: String,
        #[cfg_attr(feature = "serde", serde(skip))]
        variants: Arc<[String]>,
    },
    /// Stored like [`Variant::Enum`]: only `selected`.
    MultiSelectionEnum {
        #[cfg_attr(feature = "serde", serde(skip))]
        name: Arc<str>,
        selected: Vec<String>,
        #[cfg_attr(feature = "serde", serde(skip))]
        variants: Arc<[String]>,
    },

    Binary(Vec<u8>),
    List(Vec<Variant>),
    Map(Map),

    Date(#[cfg_attr(feature = "serde", serde(with = "crate::date_time::serde_text::date"))] Date),
    Time(#[cfg_attr(feature = "serde", serde(with = "crate::date_time::serde_text::time"))] Time),
    /// Date and time with the offset it was given in; equal values are the same instant.
    DateTime(
        #[cfg_attr(
            feature = "serde",
            serde(with = "crate::date_time::serde_text::date_time")
        )]
        ZonedDateTime,
    ),
    /// Point in time in nanoseconds, relative to some epoch (e.g. start of a capture).
    Instant(NanoSeconds),

    /// Fixed point amount: `value / 10^precision` units of `currency`.
    Money {
        currency: Arc<str>,
        precision: u8,
        value: i64,
    },

    /// Signed deviations from a nominal value, each in its own unit: `±5%` is `min: -5, max: 5`, both
    /// in `%` (centi + [`BaseUnit::Ratio`](si_dynamic::BaseUnit::Ratio)), `±0.25pF` is in `pF`,
    /// `±50ppm/°C` in `ppm/°C`. A bare number has [`UnitExpr::one`]: absolute, in the nominal's unit.
    Tolerance {
        min: Number,
        min_unit: UnitExpr,
        max: Number,
        max_unit: UnitExpr,
    },
}

#[derive(Clone, Debug, Default, PartialEq, Eq, Hash, EnumDiscriminants)]
#[strum_discriminants(derive(EnumIter, AsRefStr))]
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
pub enum VariantTy {
    Empty,
    Bool,
    #[default]
    Str,
    StrList,
    Number(NumberTy),
    SI {
        number_ty: NumberTy,
        unit: UnitExpr,
    },
    SIRange {
        number_ty: NumberTy,
        start_inclusive: bool,
        end_inclusive: bool,
        unit: UnitExpr,
    },

    Enum {
        name: Arc<str>,
        variants: Arc<[String]>,
    },
    MultiSelectionEnum {
        name: Arc<str>,
        variants: Arc<[String]>,
    },

    Binary,
    List,
    Map,

    Date,
    Time,
    DateTime,
    Instant,

    Money {
        currency: Arc<str>,
        precision: u8,
    },

    Tolerance(NumberTy),
}

#[derive(Copy, Clone, Debug, Default, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
pub struct NanoSeconds(pub i64);

impl From<&Variant> for VariantTy {
    fn from(value: &Variant) -> Self {
        match value {
            Variant::Empty => VariantTy::Empty,
            Variant::Bool(_) => VariantTy::Bool,
            Variant::Str(_) => VariantTy::Str,
            Variant::StrList(_) => VariantTy::StrList,
            Variant::Number(n) => VariantTy::Number(n.into()),
            Variant::SI { value, unit } => VariantTy::SI {
                number_ty: value.into(),
                unit: unit.clone(),
            },
            Variant::SIRange {
                start,
                start_inclusive,
                end_inclusive,
                unit,
                ..
            } => VariantTy::SIRange {
                number_ty: start.into(),
                start_inclusive: *start_inclusive,
                end_inclusive: *end_inclusive,
                unit: unit.clone(),
            },

            Variant::Enum { name, variants, .. } => VariantTy::Enum {
                name: name.clone(),
                variants: variants.clone(),
            },
            Variant::MultiSelectionEnum { name, variants, .. } => VariantTy::MultiSelectionEnum {
                name: name.clone(),
                variants: variants.clone(),
            },

            Variant::Binary(_) => VariantTy::Binary,
            Variant::List(_) => VariantTy::List,
            Variant::Map(_) => VariantTy::Map,

            Variant::Date(_) => VariantTy::Date,
            Variant::Time(_) => VariantTy::Time,
            Variant::DateTime(_) => VariantTy::DateTime,
            Variant::Instant(_) => VariantTy::Instant,

            Variant::Money {
                currency,
                precision,
                ..
            } => VariantTy::Money {
                currency: currency.clone(),
                precision: *precision,
            },

            Variant::Tolerance { min, .. } => VariantTy::Tolerance(min.into()),
        }
    }
}

impl From<Variant> for VariantTy {
    fn from(value: Variant) -> Self {
        VariantTy::from(&value)
    }
}

impl Variant {
    /// Type of this value.
    pub fn ty(&self) -> VariantTy {
        self.into()
    }

    pub fn is_empty(&self) -> bool {
        match self {
            Variant::Empty => true,
            Variant::Str(s) => s.is_empty(),
            Variant::StrList(l) => l.is_empty(),
            Variant::MultiSelectionEnum { selected, .. } => selected.is_empty(),
            Variant::Binary(b) => b.is_empty(),
            Variant::List(l) => l.is_empty(),
            Variant::Map(m) => m.0.is_empty(),
            _ => false,
        }
    }

    /// Default value of a type, `VariantTy::from(&Variant::default_of(ty)) == ty` always holds.
    pub fn default_of(ty: &VariantTy) -> Variant {
        match ty {
            VariantTy::Empty => Variant::Empty,
            VariantTy::Bool => Variant::Bool(false),
            VariantTy::Str => Variant::Str(String::new()),
            VariantTy::StrList => Variant::StrList(Vec::new()),
            VariantTy::Number(ty) => Variant::Number(Number::default_of(*ty)),
            VariantTy::SI { number_ty, unit } => Variant::SI {
                value: Number::default_of(*number_ty),
                unit: unit.clone(),
            },
            VariantTy::SIRange {
                number_ty,
                start_inclusive,
                end_inclusive,
                unit,
            } => Variant::SIRange {
                start: Number::default_of(*number_ty),
                start_inclusive: *start_inclusive,
                end: Number::default_of(*number_ty),
                end_inclusive: *end_inclusive,
                unit: unit.clone(),
            },
            VariantTy::Enum { name, variants } => Variant::Enum {
                name: name.clone(),
                selected: variants.first().cloned().unwrap_or_default(),
                variants: variants.clone(),
            },
            VariantTy::MultiSelectionEnum { name, variants } => Variant::MultiSelectionEnum {
                name: name.clone(),
                selected: Vec::new(),
                variants: variants.clone(),
            },
            VariantTy::Binary => Variant::Binary(Vec::new()),
            VariantTy::List => Variant::List(Vec::new()),
            VariantTy::Map => Variant::Map(Map::default()),
            VariantTy::Date => Variant::Date(crate::date_time::UNIX_EPOCH_DATE),
            VariantTy::Time => Variant::Time(Time::MIN),
            VariantTy::DateTime => Variant::DateTime(ZonedDateTime::UNIX_EPOCH),
            VariantTy::Instant => Variant::Instant(NanoSeconds(0)),
            VariantTy::Money {
                currency,
                precision,
            } => Variant::Money {
                currency: currency.clone(),
                precision: *precision,
                value: 0,
            },
            VariantTy::Tolerance(ty) => Variant::Tolerance {
                min: Number::default_of(*ty),
                min_unit: UnitExpr::one(),
                max: Number::default_of(*ty),
                max_unit: UnitExpr::one(),
            },
        }
    }

    /// Gives an `Enum` / `MultiSelectionEnum` value its name and variants back from `ty`.
    ///
    /// With `serde` these values store only their selection (the variants belong to the type), so a
    /// loaded one has an empty name and no variants until it is restored. The selection must name
    /// variants of `ty` (case-insensitive, the result uses the spelling of `ty`), otherwise
    /// [`Error::WrongEnumVariantName`]; an enum value and an enum type of the other kind convert as in
    /// [`Variant::convert_to`]. Every other value, and an enum value for a type that is not an enum,
    /// comes back unchanged: a stored value is never reinterpreted by a later change of its type.
    /// Values nested in `List` / `Map` have no type to restore from and stay as loaded.
    pub fn restore(self, ty: &VariantTy) -> Result<Variant, Error> {
        match (&self, ty) {
            (
                Variant::Enum { .. } | Variant::MultiSelectionEnum { .. },
                VariantTy::Enum { .. } | VariantTy::MultiSelectionEnum { .. },
            ) => self.convert_to(ty),
            _ => Ok(self),
        }
    }

    pub fn str<S: AsRef<str>>(s: S) -> Variant {
        Variant::Str(s.as_ref().to_string())
    }

    pub fn i32(x: i32) -> Variant {
        Variant::Number(Number::I32(x))
    }

    pub fn i64(x: i64) -> Variant {
        Variant::Number(Number::I64(x))
    }

    pub fn u32(x: u32) -> Variant {
        Variant::Number(Number::U32(x))
    }

    pub fn u64(x: u64) -> Variant {
        Variant::Number(Number::U64(x))
    }

    pub fn f32(x: f32) -> Variant {
        Variant::Number(Number::F32(F32(x)))
    }

    pub fn f64(x: f64) -> Variant {
        Variant::Number(Number::F64(F64(x)))
    }

    pub fn si(value: impl Into<Number>, unit: impl Into<UnitExpr>) -> Variant {
        Variant::SI {
            value: value.into(),
            unit: unit.into(),
        }
    }

    pub fn enumeration(
        name: impl Into<Arc<str>>,
        selected: impl Into<String>,
        variants: impl Into<Arc<[String]>>,
    ) -> Variant {
        Variant::Enum {
            name: name.into(),
            selected: selected.into(),
            variants: variants.into(),
        }
    }

    pub fn money(currency: impl Into<Arc<str>>, precision: u8, value: i64) -> Variant {
        Variant::Money {
            currency: currency.into(),
            precision,
            value,
        }
    }
}

impl VariantTy {
    pub const fn i8() -> Self {
        VariantTy::Number(NumberTy::I8)
    }

    pub const fn i16() -> Self {
        VariantTy::Number(NumberTy::I16)
    }

    pub const fn i32() -> Self {
        VariantTy::Number(NumberTy::I32)
    }

    pub const fn i64() -> Self {
        VariantTy::Number(NumberTy::I64)
    }

    pub const fn u8() -> Self {
        VariantTy::Number(NumberTy::U8)
    }

    pub const fn u16() -> Self {
        VariantTy::Number(NumberTy::U16)
    }

    pub const fn u32() -> Self {
        VariantTy::Number(NumberTy::U32)
    }

    pub const fn u64() -> Self {
        VariantTy::Number(NumberTy::U64)
    }

    pub const fn f32() -> Self {
        VariantTy::Number(NumberTy::F32)
    }

    pub const fn f64() -> Self {
        VariantTy::Number(NumberTy::F64)
    }

    pub fn si(number_ty: NumberTy, unit: impl Into<UnitExpr>) -> Self {
        VariantTy::SI {
            number_ty,
            unit: unit.into(),
        }
    }

    pub fn enumeration(name: impl Into<Arc<str>>, variants: impl Into<Arc<[String]>>) -> Self {
        VariantTy::Enum {
            name: name.into(),
            variants: variants.into(),
        }
    }

    pub fn money(currency: impl Into<Arc<str>>, precision: u8) -> Self {
        VariantTy::Money {
            currency: currency.into(),
            precision,
        }
    }

    /// Default value of this type, see [`Variant::default_of`].
    pub fn default_value(&self) -> Variant {
        Variant::default_of(self)
    }
}
