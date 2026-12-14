//! The graphics state of the TrueType interpreter.

use super::f26dot6::{F26Dot6, F2Dot14};

/// The rounding mode of the interpreter.
#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub enum RoundState {
    /// Round to the nearest `n + 0.5` pixel.
    HalfGrid,
    /// Round to the nearest pixel boundary.
    Grid,
    /// Round to the nearest multiple of a half pixel.
    DoubleGrid,
    /// Round down to a pixel boundary.
    DownToGrid,
    /// Round up to a pixel boundary.
    UpToGrid,
    /// Do not round.
    Off,
    /// Round with the period, phase and threshold of `SROUND`.
    Super,
    /// Round with the period, phase and threshold of `S45ROUND`.
    Super45,
}

/// The graphics state of the TrueType interpreter.
///
/// `prep` can change it. The state it leaves is the start of every glyph program.
#[derive(Clone, Debug)]
pub struct GraphicsState {
    /// The freedom vector. Points move along this direction.
    pub freedom_vector: (F2Dot14, F2Dot14),
    /// The projection vector. Distances are measured along this direction.
    pub projection_vector: (F2Dot14, F2Dot14),
    /// The dual projection vector. It measures distances between original positions.
    pub dual_projection_vector: (F2Dot14, F2Dot14),
    /// Reference point 0.
    pub rp0: u32,
    /// Reference point 1.
    pub rp1: u32,
    /// Reference point 2.
    pub rp2: u32,
    /// Zone pointer 0. A value of 0 is the twilight zone and 1 is the glyph zone.
    pub zp0: u32,
    /// Zone pointer 1.
    pub zp1: u32,
    /// Zone pointer 2.
    pub zp2: u32,
    /// The number of times that instructions such as `SHP` and `IP` repeat.
    pub loop_value: u32,
    /// The current rounding mode.
    pub round_state: RoundState,
    /// The smallest distance for instructions with the minimum distance flag.
    pub minimum_distance: F26Dot6,
    /// The largest difference to a control value that is still replaced by it.
    pub control_value_cut_in: F26Dot6,
    /// The largest difference to the single width value that is still replaced by it.
    pub single_width_cut_in: F26Dot6,
    /// The single width value.
    pub single_width_value: F26Dot6,
    /// Whether `MIRP` flips the sign of a control value to match the outline.
    pub auto_flip: bool,
    /// The size in pixels per em where the first delta instruction applies.
    pub delta_base: u16,
    /// The number of bits that a delta step is shifted by.
    pub delta_shift: u16,
    /// The flags set by `INSTCTRL`.
    pub instruct_control: u8,
    /// The value set by `SCANCTRL`.
    pub scan_control: u32,
    /// The value set by `SCANTYPE`.
    pub scan_type: i32,
    /// The period of `SROUND` and `S45ROUND`.
    pub super_round_period: F26Dot6,
    /// The phase of `SROUND` and `S45ROUND`.
    pub super_round_phase: F26Dot6,
    /// The threshold of `SROUND` and `S45ROUND`.
    pub super_round_threshold: F26Dot6,
}

impl Default for GraphicsState {
    fn default() -> Self {
        GraphicsState {
            freedom_vector: (F2Dot14::ONE, F2Dot14::ZERO),
            projection_vector: (F2Dot14::ONE, F2Dot14::ZERO),
            dual_projection_vector: (F2Dot14::ONE, F2Dot14::ZERO),
            rp0: 0,
            rp1: 0,
            rp2: 0,
            // The glyph zone
            zp0: 1,
            zp1: 1,
            zp2: 1,
            loop_value: 1,
            round_state: RoundState::Grid,
            minimum_distance: F26Dot6::ONE,
            // 17/16 pixel
            control_value_cut_in: F26Dot6(68),
            single_width_cut_in: F26Dot6::ZERO,
            single_width_value: F26Dot6::ZERO,
            auto_flip: true,
            delta_base: 9,
            delta_shift: 3,
            instruct_control: 0,
            scan_control: 0,
            scan_type: 0,
            super_round_period: F26Dot6::ONE,
            super_round_phase: F26Dot6::ZERO,
            super_round_threshold: F26Dot6(32),
        }
    }
}

impl GraphicsState {
    /// Rounds a distance according to the current rounding mode.
    ///
    /// The magnitude of the distance is rounded and the sign is kept.
    pub fn round(&self, distance: F26Dot6) -> F26Dot6 {
        let sign = if distance.0 >= 0 { 1 } else { -1 };
        let magnitude = distance.abs();

        let rounded = match self.round_state {
            RoundState::Off => return distance,
            RoundState::Grid => magnitude.round(),
            RoundState::HalfGrid => F26Dot6(magnitude.floor().0.saturating_add(32)),
            RoundState::DoubleGrid => F26Dot6(magnitude.0.saturating_add(16) & !31),
            RoundState::DownToGrid => magnitude.floor(),
            RoundState::UpToGrid => magnitude.ceil(),
            RoundState::Super | RoundState::Super45 => self.super_round(magnitude),
        };

        F26Dot6(rounded.0.wrapping_mul(sign))
    }

    /// Rounds a distance that is not negative.
    fn super_round(&self, magnitude: F26Dot6) -> F26Dot6 {
        let period = self.super_round_period.0;
        let phase = self.super_round_phase.0;
        let threshold = self.super_round_threshold.0;
        if period <= 0 {
            return magnitude;
        }

        let shifted = magnitude.0.wrapping_sub(phase).wrapping_add(threshold);
        let multiple = if self.round_state == RoundState::Super45 {
            // A period of 45 degrees is not a power of two.
            shifted / period * period
        } else {
            // Masking rounds down to a multiple of the period, also for a negative number.
            shifted & -period
        };
        F26Dot6(multiple.wrapping_add(phase).max(phase))
    }

    /// Sets the period, phase and threshold from the argument of `SROUND` or `S45ROUND`.
    ///
    /// Bits 7-6 select the period, bits 5-4 the phase and bits 3-0 the threshold. The values have 14
    /// fractional bits and are converted to 26.6. `is_45` uses a grid period of `sqrt(2) / 2`.
    pub fn set_super_round(&mut self, n: u32, is_45: bool) {
        let grid_period: i32 = if is_45 { 0x2D41 } else { 0x4000 };
        let period = match (n >> 6) & 3 {
            0 => grid_period / 2,
            2 => grid_period * 2,
            // 1, and 3, which is reserved
            _ => grid_period,
        };
        let phase = match (n >> 4) & 3 {
            0 => 0,
            1 => period / 4,
            2 => period / 2,
            _ => period * 3 / 4,
        };
        let threshold = match n & 0x0F {
            0 => period - 1,
            t => (t as i32 - 4) * period / 8,
        };

        self.super_round_period = F26Dot6(period >> 8);
        self.super_round_phase = F26Dot6(phase >> 8);
        self.super_round_threshold = F26Dot6(threshold >> 8);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Rounds `bits` in the rounding mode `mode`.
    fn round_with(mode: RoundState, bits: i32) -> i32 {
        let state = GraphicsState {
            round_state: mode,
            ..GraphicsState::default()
        };
        state.round(F26Dot6::from_bits(bits)).to_bits()
    }

    #[test]
    fn default_state_is_the_state_of_a_new_glyph_program() {
        let state = GraphicsState::default();
        assert_eq!(state.round_state, RoundState::Grid);
        assert_eq!((state.zp0, state.zp1, state.zp2), (1, 1, 1));
        assert_eq!(state.loop_value, 1);
        assert_eq!(state.minimum_distance, F26Dot6::ONE);
        assert_eq!(state.control_value_cut_in.to_bits(), 68);
        assert_eq!((state.delta_base, state.delta_shift), (9, 3));
        assert!(state.auto_flip);
        assert_eq!(state.projection_vector, (F2Dot14::ONE, F2Dot14::ZERO));
        assert_eq!(state.freedom_vector, state.projection_vector);
    }

    #[test]
    fn rounding_modes_round_the_magnitude_and_keep_the_sign() {
        const INPUT: [i32; 13] = [0, 31, 32, 33, 63, 64, 95, 96, -31, -32, -33, -63, -64];
        const TO_GRID: [i32; 13] = [0, 0, 64, 64, 64, 64, 64, 128, 0, -64, -64, -64, -64];
        const TO_HALF_GRID: [i32; 13] = [32, 32, 32, 32, 32, 96, 96, 96, -32, -32, -32, -32, -96];
        const TO_DOUBLE_GRID: [i32; 13] = [0, 32, 32, 32, 64, 64, 96, 96, -32, -32, -32, -64, -64];
        const DOWN_TO_GRID: [i32; 13] = [0, 0, 0, 0, 0, 64, 64, 64, 0, 0, 0, 0, -64];
        const UP_TO_GRID: [i32; 13] = [0, 64, 64, 64, 64, 64, 128, 128, -64, -64, -64, -64, -64];

        let cases: [(RoundState, &[i32; 13]); 6] = [
            (RoundState::Grid, &TO_GRID),
            (RoundState::HalfGrid, &TO_HALF_GRID),
            (RoundState::DoubleGrid, &TO_DOUBLE_GRID),
            (RoundState::DownToGrid, &DOWN_TO_GRID),
            (RoundState::UpToGrid, &UP_TO_GRID),
            (RoundState::Off, &INPUT),
        ];
        for (mode, expected) in cases {
            for (input, expected) in INPUT.iter().zip(expected) {
                assert_eq!(round_with(mode, *input), *expected, "{mode:?} {input}");
            }
        }
    }

    #[test]
    fn sround_period_phase_and_threshold() {
        // The argument has period (7-6), phase (5-4) and threshold (3-0).
        let decode = |n: u32| {
            let mut state = GraphicsState::default();
            state.set_super_round(n, false);
            (
                state.super_round_period.to_bits(),
                state.super_round_phase.to_bits(),
                state.super_round_threshold.to_bits(),
            )
        };

        // A period of one pixel, a phase of a quarter and the threshold 0 (period - 1).
        assert_eq!(decode(0x50), (64, 16, 63));
        // The phase is a fraction of the period.
        assert_eq!(decode(0x90), (128, 32, 127));
        assert_eq!(decode(0xA0), (128, 64, 127));
        assert_eq!(decode(0xB0), (128, 96, 127));
        assert_eq!(decode(0x10), (32, 8, 31));
        // The reserved period 3 is a period of one pixel.
        assert_eq!(decode(0xC0), (64, 0, 63));
        // The threshold is (t - 4) / 8 of the period for t from 1 to 15.
        assert_eq!(decode(0x41), (64, 0, -24));
        assert_eq!(decode(0x44), (64, 0, 0));
        assert_eq!(decode(0x4F), (64, 0, 88));
    }

    #[test]
    fn s45round_uses_a_grid_period_of_sqrt_2_over_2() {
        let decode = |n: u32| {
            let mut state = GraphicsState::default();
            state.set_super_round(n, true);
            (
                state.super_round_period.to_bits(),
                state.super_round_phase.to_bits(),
                state.super_round_threshold.to_bits(),
            )
        };

        // 0x2D41 is 0.7071 with 14 bits. That is 45.25 in 26.6, which is cut to 45.
        assert_eq!(decode(0x40), (45, 0, 45));
        // Half of the period is 22.6, which is cut to 22.
        assert_eq!(decode(0x00), (22, 0, 22));
        assert_eq!(decode(0x80), (90, 0, 90));
        assert_eq!(decode(0x50).1, 11);
    }

    #[test]
    fn super_round_rounds_to_the_period_around_the_phase() {
        let round = |n: u32, is_45: bool, bits: i32| {
            let mut state = GraphicsState {
                round_state: if is_45 {
                    RoundState::Super45
                } else {
                    RoundState::Super
                },
                ..GraphicsState::default()
            };
            state.set_super_round(n, is_45);
            state.round(F26Dot6::from_bits(bits)).to_bits()
        };

        // One pixel, no phase and a threshold of half a pixel is round to grid.
        for bits in [0, 10, 31, 32, 33, 64, 100, -10, -33, -100] {
            assert_eq!(round(0x48, false, bits), round_with(RoundState::Grid, bits));
        }
        // One pixel, a phase of half a pixel and a threshold of half a pixel.
        assert_eq!(round(0x68, false, 0), 32);
        assert_eq!(round(0x68, false, 40), 32);
        assert_eq!(round(0x68, false, 70), 96);
        assert_eq!(round(0x68, false, -70), -96);
        // The argument 0x71 gives a phase of 48 and a threshold of -24. A result below the phase is
        // the phase.
        assert_eq!(round(0x71, false, 0), 48);
        // A threshold of 15 is larger than the period. 10 - 32 + 88 = 66 rounds down to 64, so the
        // result is 64 + 32 = 96.
        assert_eq!(round(0x6F, false, 10), 96);
        // S45ROUND has the period 45 and the threshold 22: (100 + 22) / 45 = 2 and (140 + 22) / 45 = 3.
        assert_eq!(round(0x48, true, 100), 90);
        assert_eq!(round(0x48, true, 140), 135);
    }
}
