//! Fixed-point numbers of the TrueType interpreter.

/// A 26.6 fixed-point number, which counts 1/64 pixel.
#[derive(Copy, Clone, Debug, Default, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct F26Dot6(pub i32);

impl F26Dot6 {
    /// The value 0.
    pub const ZERO: F26Dot6 = F26Dot6(0);
    /// The value 1, which is one pixel.
    pub const ONE: F26Dot6 = F26Dot6(64);

    /// Creates a number from a whole number of pixels.
    #[inline]
    pub fn from_i32(v: i32) -> Self {
        F26Dot6(v << 6)
    }

    /// Creates a number from its raw bits.
    #[inline]
    pub fn from_bits(v: i32) -> Self {
        F26Dot6(v)
    }

    /// Returns the raw bits.
    #[inline]
    pub fn to_bits(self) -> i32 {
        self.0
    }

    /// Returns the whole pixels, rounded down.
    #[inline]
    pub fn to_i32(self) -> i32 {
        self.0 >> 6
    }

    /// Returns the value in pixels.
    #[inline]
    pub fn to_f64(self) -> f64 {
        self.0 as f64 / 64.0
    }

    /// Creates a number from a value in pixels. The result is truncated toward zero.
    #[inline]
    pub fn from_f64(v: f64) -> Self {
        F26Dot6((v * 64.0) as i32)
    }

    /// Scales a distance in font units to pixels with the factor of [`compute_scale`].
    ///
    /// Halves are rounded away from zero.
    #[inline]
    pub fn from_funits(funits: i32, scale: i64) -> Self {
        // The magnitudes are rounded, so that a value and its negative round the same way.
        let magnitude = (i64::from(funits).abs() * scale.abs() + 0x8000) >> 16;
        let negative = (funits < 0) != (scale < 0);
        F26Dot6((if negative { -magnitude } else { magnitude }) as i32)
    }

    /// Rounds down to a whole number of pixels.
    #[inline]
    pub fn floor(self) -> Self {
        F26Dot6(self.0 & !63)
    }

    /// Rounds up to a whole number of pixels.
    #[inline]
    pub fn ceil(self) -> Self {
        F26Dot6(self.0.saturating_add(63) & !63)
    }

    /// Rounds to the nearest whole number of pixels, with halves up.
    #[inline]
    pub fn round(self) -> Self {
        F26Dot6(self.0.saturating_add(32) & !63)
    }

    /// Returns the absolute value. The smallest number gives the largest.
    #[inline]
    pub fn abs(self) -> Self {
        F26Dot6(self.0.saturating_abs())
    }
}

impl std::ops::Add for F26Dot6 {
    type Output = Self;

    #[inline]
    fn add(self, rhs: Self) -> Self {
        F26Dot6(self.0 + rhs.0)
    }
}

impl std::ops::Sub for F26Dot6 {
    type Output = Self;

    #[inline]
    fn sub(self, rhs: Self) -> Self {
        F26Dot6(self.0 - rhs.0)
    }
}

impl std::ops::Neg for F26Dot6 {
    type Output = Self;

    #[inline]
    fn neg(self) -> Self {
        F26Dot6(-self.0)
    }
}

impl std::ops::AddAssign for F26Dot6 {
    #[inline]
    fn add_assign(&mut self, rhs: Self) {
        self.0 += rhs.0;
    }
}

impl std::ops::SubAssign for F26Dot6 {
    #[inline]
    fn sub_assign(&mut self, rhs: Self) {
        self.0 -= rhs.0;
    }
}

/// A 2.14 fixed-point number, where `0x4000` is 1.0.
///
/// This is not the 16-bit [`crate::tables::F2Dot14`]. It is stored in an `i32` so that products fit.
#[derive(Copy, Clone, Debug, Default, PartialEq, Eq)]
pub struct F2Dot14(pub i32);

impl F2Dot14 {
    /// The value 0.
    pub const ZERO: F2Dot14 = F2Dot14(0);
    /// The value 1.
    pub const ONE: F2Dot14 = F2Dot14(0x4000);

    /// Returns the value as a floating point number.
    #[inline]
    pub fn to_f64(self) -> f64 {
        self.0 as f64 / 16384.0
    }

    /// Creates a number from a float, truncated toward zero.
    #[inline]
    pub fn from_f64(v: f64) -> Self {
        F2Dot14((v * 16384.0) as i32)
    }

    /// Creates a number from its raw bits.
    #[inline]
    pub fn from_bits(v: i32) -> Self {
        F2Dot14(v)
    }

    /// Returns the raw bits.
    #[inline]
    pub fn to_bits(self) -> i32 {
        self.0
    }
}

/// Multiplies two [`F2Dot14`] numbers.
#[inline]
pub fn mul_2dot14(a: F2Dot14, b: F2Dot14) -> F2Dot14 {
    F2Dot14(((i64::from(a.0) * i64::from(b.0) + 0x2000) >> 14) as i32)
}

/// Multiplies an [`F26Dot6`] number by an [`F2Dot14`] number.
#[inline]
pub fn mul_f26dot6_by_f2dot14(a: F26Dot6, b: F2Dot14) -> F26Dot6 {
    F26Dot6(((i64::from(a.0) * i64::from(b.0) + 0x2000) >> 14) as i32)
}

/// Returns the length of the vector `(x, y)`.
pub fn vec_length(x: F2Dot14, y: F2Dot14) -> F2Dot14 {
    let x = x.to_f64();
    let y = y.to_f64();
    F2Dot14::from_f64((x * x + y * y).sqrt())
}

/// Returns the factor from font units to [`F26Dot6`] pixels at a size in pixels per em.
///
/// The factor is `ppem * 64 / units_per_em` as a 16.16 number, or 0 if `units_per_em` is 0.
pub fn compute_scale(ppem: u16, units_per_em: u16) -> i64 {
    if units_per_em == 0 {
        return 0;
    }
    // ppem * 64 * 65536 / units_per_em, rounded to the nearest value
    let upem = i64::from(units_per_em);
    ((i64::from(ppem) << 22) + (upem >> 1)) / upem
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn conversions_between_pixels_and_bits() {
        assert_eq!(F26Dot6::from_i32(3).to_bits(), 192);
        assert_eq!(F26Dot6::from_bits(200).to_i32(), 3);
        assert_eq!(F26Dot6::from_bits(-1).to_i32(), -1, "rounds down");
        assert_eq!(F26Dot6::from_f64(1.5).to_bits(), 96);
        assert_eq!(F26Dot6::from_f64(-1.5).to_bits(), -96);
        assert_eq!(F26Dot6::from_bits(96).to_f64(), 1.5);
        assert_eq!(F26Dot6::ONE, F26Dot6::from_i32(1));
    }

    #[test]
    fn rounding_to_whole_pixels() {
        let cases = [
            // (bits, floor, ceil, round)
            (0, 0, 0, 0),
            (1, 0, 64, 0),
            (31, 0, 64, 0),
            (32, 0, 64, 64),
            (63, 0, 64, 64),
            (64, 64, 64, 64),
            (-1, -64, 0, 0),
            (-32, -64, 0, 0),
            (-33, -64, 0, -64),
        ];
        for (bits, floor, ceil, round) in cases {
            let value = F26Dot6::from_bits(bits);
            assert_eq!(value.floor().to_bits(), floor, "floor {bits}");
            assert_eq!(value.ceil().to_bits(), ceil, "ceil {bits}");
            assert_eq!(value.round().to_bits(), round, "round {bits}");
        }
    }

    #[test]
    fn arithmetic() {
        let a = F26Dot6::from_bits(100);
        let b = F26Dot6::from_bits(30);
        assert_eq!((a + b).to_bits(), 130);
        assert_eq!((a - b).to_bits(), 70);
        assert_eq!((-a).to_bits(), -100);
        assert_eq!((-a).abs(), a);
        let mut c = a;
        c += b;
        c -= F26Dot6::ONE;
        assert_eq!(c.to_bits(), 66);
    }

    #[test]
    fn scale_of_a_2048_unit_em() {
        // At 16 ppem the factor is 16 * 64 / 2048 = 0.5.
        let scale = compute_scale(16, 2048);
        assert_eq!(scale, 0x8000);
        assert_eq!(F26Dot6::from_funits(2048, scale).to_bits(), 1024);
        assert_eq!(compute_scale(16, 0), 0);
    }

    #[test]
    fn scaling_rounds_away_from_zero_at_halves() {
        // At a scale of 0.5, 1 font unit is half of 1/64 pixel.
        let scale = 0x8000;
        assert_eq!(F26Dot6::from_funits(1, scale).to_bits(), 1);
        assert_eq!(F26Dot6::from_funits(-1, scale).to_bits(), -1);
        assert_eq!(F26Dot6::from_funits(3, scale).to_bits(), 2);
        assert_eq!(F26Dot6::from_funits(-3, scale).to_bits(), -2);
        assert_eq!(F26Dot6::from_funits(0, scale).to_bits(), 0);
    }

    #[test]
    fn unit_vector_numbers() {
        assert_eq!(F2Dot14::ONE.to_bits(), 0x4000);
        assert_eq!(F2Dot14::from_f64(0.5).to_bits(), 0x2000);
        assert_eq!(F2Dot14::from_bits(-0x2000).to_f64(), -0.5);
        assert_eq!(
            mul_2dot14(F2Dot14::from_f64(0.5), F2Dot14::from_f64(0.5)).to_bits(),
            0x1000
        );
        assert_eq!(
            mul_f26dot6_by_f2dot14(F26Dot6::from_bits(128), F2Dot14::from_f64(0.5)).to_bits(),
            64
        );
        assert_eq!(vec_length(F2Dot14::ONE, F2Dot14::ZERO), F2Dot14::ONE);
        let diagonal = F2Dot14::from_f64(std::f64::consts::FRAC_1_SQRT_2);
        assert!((vec_length(diagonal, diagonal).to_bits() - 0x4000).abs() <= 2);
    }
}
