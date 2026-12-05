//! TrueType hinting, which fits glyph outlines to the pixel grid with the programs of a font.
//!
//! [`HintInstance`] runs the `fpgm` program once, the `prep` program for each size and the
//! instructions of each glyph. See
//! <https://learn.microsoft.com/en-us/typography/opentype/spec/tt_instructions>.
//!
//! ```no_run
//! use allsorts::binary::read::ReadScope;
//! use allsorts::font_data::FontData;
//! use allsorts::hinting::HintInstance;
//!
//! # fn main() -> Result<(), Box<dyn std::error::Error>> {
//! let buffer = std::fs::read("font.ttf")?;
//! let font_file = ReadScope::new(&buffer).read::<FontData<'_>>()?;
//! let provider = font_file.table_provider(0)?;
//! if let Some(mut hinting) = HintInstance::new(&provider)? {
//!     hinting.set_ppem(16, 16.0)?;
//!     // The points are in 26.6 pixels. The program is the glyph instructions from `glyf`.
//!     let points = [(0, 0), (64, 0), (64, 128)];
//!     let hinted = hinting.hint_glyph(&points, &[true; 3], &[2], &[], 100)?;
//!     assert_eq!(hinted.len(), 3);
//! }
//! # Ok(())
//! # }
//! ```

#![deny(missing_docs)]

pub mod f26dot6;
pub mod graphics_state;
pub mod interpreter;

pub use f26dot6::{F26Dot6, F2Dot14};
pub use interpreter::{HintError, Interpreter, Point, Zone};

use crate::binary::read::ReadScope;
use crate::tables::{CvtTable, FontTableProvider, MaxpTable};
use crate::tag;
use interpreter::PointFlag;

/// The hinted points of a glyph and, for each point, whether it is on the curve.
pub type HintedOutline = (Vec<(i32, i32)>, Vec<bool>);

/// The phantom points are the origin, the advance, the top and the bottom.
const PHANTOM_POINTS: usize = 4;

/// The hinting state of a font. Set a size with [`HintInstance::set_ppem`] before hinting glyphs.
pub struct HintInstance {
    /// The interpreter.
    pub interpreter: Interpreter,
    fpgm_executed: bool,
    prep_bytecode: Vec<u8>,
    cvt_funits: Vec<i16>,
    current_ppem: Option<u16>,
}

/// The points given to the interpreter for a glyph.
struct GlyphInput {
    points: Vec<Point>,
    on_curve: Vec<bool>,
    orus: Option<Vec<Point>>,
}

impl GlyphInput {
    /// Adds the four phantom points to the points of a glyph.
    fn new(
        points: &[(i32, i32)],
        raw_points_funits: Option<&[(i16, i16)]>,
        on_curve: &[bool],
        origin_x: i32,
        advance_width: i32,
        top_y: i32,
        bottom_y: i32,
    ) -> Self {
        let mut zone_points: Vec<Point> = points.iter().map(|&(x, y)| Point { x, y }).collect();
        zone_points.push(Point { x: origin_x, y: 0 });
        zone_points.push(Point {
            x: origin_x + advance_width,
            y: 0,
        });
        zone_points.push(Point { x: 0, y: top_y });
        zone_points.push(Point { x: 0, y: bottom_y });

        let mut on_curve_ext = on_curve.to_vec();
        on_curve_ext.extend_from_slice(&[true; PHANTOM_POINTS]);

        let orus = raw_points_funits.map(|raw| {
            let mut orus: Vec<Point> = raw
                .iter()
                .map(|&(x, y)| Point {
                    x: i32::from(x),
                    y: i32::from(y),
                })
                .collect();
            orus.extend_from_slice(&[Point::default(); PHANTOM_POINTS]);
            orus
        });

        GlyphInput {
            points: zone_points,
            on_curve: on_curve_ext,
            orus,
        }
    }
}

impl HintInstance {
    /// Creates the hinting state of a font and runs its `fpgm` program.
    ///
    /// Returns `None` if the font has no TrueType hinting data, for example a CFF font. A font whose
    /// `fpgm` fails is created but does not hint glyphs.
    pub fn new(provider: &dyn FontTableProvider) -> Result<Option<Self>, HintError> {
        let maxp = match provider.table_data(tag::MAXP) {
            Ok(Some(data)) => match ReadScope::new(&data).read::<MaxpTable>() {
                Ok(maxp) => maxp,
                Err(_) => return Ok(None),
            },
            _ => return Ok(None),
        };
        // A font without the version 1 `maxp` table has no TrueType outlines.
        let maxp_v1 = match &maxp.version1_sub_table {
            Some(v1) => v1,
            None => return Ok(None),
        };

        let cvt_funits: Vec<i16> = match provider.table_data(tag::CVT) {
            Ok(Some(data)) => {
                let len = data.len() as u32;
                match ReadScope::new(&data).ctxt().read_dep::<CvtTable<'_>>(len) {
                    Ok(cvt) => (0..cvt.values.len())
                        .filter_map(|i| cvt.values.get_item(i))
                        .collect(),
                    Err(_) => Vec::new(),
                }
            }
            _ => Vec::new(),
        };

        let fpgm_bytecode: Vec<u8> = match provider.table_data(tag::FPGM) {
            Ok(Some(data)) => data.into_owned(),
            _ => Vec::new(),
        };
        let prep_bytecode: Vec<u8> = match provider.table_data(tag::PREP) {
            Ok(Some(data)) => data.into_owned(),
            _ => Vec::new(),
        };

        let mut interpreter = Interpreter::new(
            maxp_v1.max_stack_elements,
            maxp_v1.max_storage,
            maxp_v1.max_function_defs,
            maxp_v1.max_instruction_defs,
            maxp_v1.max_twilight_points,
            0,
        );

        // The units per em are at offset 18 of the `head` table.
        if let Ok(Some(head_data)) = provider.table_data(tag::HEAD) {
            if head_data.len() >= 20 {
                interpreter.units_per_em = u16::from_be_bytes([head_data[18], head_data[19]]);
            }
        }

        // A failing `fpgm` means no hinting. A missing `fpgm` is fine.
        let fpgm_executed =
            fpgm_bytecode.is_empty() || interpreter.execute_fpgm(&fpgm_bytecode).is_ok();

        Ok(Some(HintInstance {
            interpreter,
            fpgm_executed,
            prep_bytecode,
            cvt_funits,
            current_ppem: None,
        }))
    }

    /// Prepares the font for a size in points and dots per inch.
    pub fn set_size(&mut self, point_size: f64, dpi: u16) -> Result<(), HintError> {
        let ppem = ((point_size * f64::from(dpi)) / 72.0).round() as u16;
        self.set_ppem(ppem, point_size)
    }

    /// Prepares the font for a size in pixels per em by running `prep`.
    ///
    /// An error of `prep` is ignored, as some fonts have a failing `prep`. `point_size` is the value
    /// of `MPS`.
    pub fn set_ppem(&mut self, ppem: u16, point_size: f64) -> Result<(), HintError> {
        if self.current_ppem == Some(ppem) {
            return Ok(());
        }

        self.interpreter.ppem = ppem;
        self.interpreter.scale = f26dot6::compute_scale(ppem, self.interpreter.units_per_em);
        self.interpreter.scale_cvt(&self.cvt_funits);

        if !self.prep_bytecode.is_empty() && self.fpgm_executed {
            let _ = self
                .interpreter
                .execute_prep(&self.prep_bytecode, ppem, point_size);
        }

        self.current_ppem = Some(ppem);
        Ok(())
    }

    /// Hints a glyph and returns its points in 26.6 pixels.
    ///
    /// `contour_ends` has the last point of each contour and `instructions` the program of the glyph.
    /// A glyph without instructions is returned unchanged.
    pub fn hint_glyph(
        &mut self,
        points: &[(i32, i32)],
        on_curve: &[bool],
        contour_ends: &[u16],
        instructions: &[u8],
        advance_width: i32,
    ) -> Result<Vec<(i32, i32)>, HintError> {
        self.hint_glyph_with_orus(
            points,
            None,
            on_curve,
            contour_ends,
            instructions,
            advance_width,
        )
    }

    /// Like [`HintInstance::hint_glyph`], with the points in font units, which `IUP` uses.
    pub fn hint_glyph_with_orus(
        &mut self,
        points: &[(i32, i32)],
        raw_points_funits: Option<&[(i16, i16)]>,
        on_curve: &[bool],
        contour_ends: &[u16],
        instructions: &[u8],
        advance_width: i32,
    ) -> Result<Vec<(i32, i32)>, HintError> {
        self.hint_glyph_full(
            points,
            raw_points_funits,
            on_curve,
            contour_ends,
            instructions,
            advance_width,
            None,
            None,
        )
    }

    /// Like [`HintInstance::hint_glyph_with_orus`], with the y coordinates of the top and the bottom
    /// phantom point. They are 0 if `None`.
    #[allow(clippy::too_many_arguments)]
    pub fn hint_glyph_full(
        &mut self,
        points: &[(i32, i32)],
        raw_points_funits: Option<&[(i16, i16)]>,
        on_curve: &[bool],
        contour_ends: &[u16],
        instructions: &[u8],
        advance_width: i32,
        phantom_top_y: Option<i32>,
        phantom_bottom_y: Option<i32>,
    ) -> Result<Vec<(i32, i32)>, HintError> {
        if instructions.is_empty() || !self.fpgm_executed {
            return Ok(points.to_vec());
        }

        let input = GlyphInput::new(
            points,
            raw_points_funits,
            on_curve,
            0,
            advance_width,
            phantom_top_y.unwrap_or(0),
            phantom_bottom_y.unwrap_or(0),
        );
        self.interpreter.hint_glyph_with_orus(
            &input.points,
            input.orus.as_deref(),
            &input.on_curve,
            contour_ends,
            instructions,
        )?;

        Ok(self.interpreter.zones[1]
            .current
            .iter()
            .take(points.len())
            .map(|p| (p.x, p.y))
            .collect())
    }

    /// Hints a glyph and returns the x coordinate of the advance phantom point.
    pub fn hinted_advance_f26dot6(
        &mut self,
        points: &[(i32, i32)],
        raw_points_funits: Option<&[(i16, i16)]>,
        on_curve: &[bool],
        contour_ends: &[u16],
        instructions: &[u8],
        advance_width: i32,
    ) -> Result<i32, HintError> {
        if instructions.is_empty() || !self.fpgm_executed {
            return Ok(advance_width);
        }

        let input = GlyphInput::new(points, raw_points_funits, on_curve, 0, advance_width, 0, 0);
        self.interpreter.hint_glyph_with_orus(
            &input.points,
            input.orus.as_deref(),
            &input.on_curve,
            contour_ends,
            instructions,
        )?;

        // The advance point follows the points and the origin.
        Ok(self.interpreter.zones[1]
            .current
            .get(points.len() + 1)
            .map_or(advance_width, |p| p.x))
    }

    /// Like [`HintInstance::hint_glyph`], and also returns whether each point is on the curve.
    /// The flip instructions change that.
    pub fn hint_glyph_with_flags(
        &mut self,
        points: &[(i32, i32)],
        on_curve: &[bool],
        contour_ends: &[u16],
        instructions: &[u8],
        advance_width: i32,
    ) -> Result<HintedOutline, HintError> {
        self.hint_glyph_with_flags_pp1(
            points,
            on_curve,
            contour_ends,
            instructions,
            advance_width,
            0,
        )
    }

    /// Like [`HintInstance::hint_glyph_with_flags`], with the origin phantom point at `phantom_pp1_x`.
    /// It is `xMin - lsb` in 26.6 pixels.
    pub fn hint_glyph_with_flags_pp1(
        &mut self,
        points: &[(i32, i32)],
        on_curve: &[bool],
        contour_ends: &[u16],
        instructions: &[u8],
        advance_width: i32,
        phantom_pp1_x: i32,
    ) -> Result<HintedOutline, HintError> {
        if instructions.is_empty() || !self.fpgm_executed {
            return Ok((points.to_vec(), on_curve.to_vec()));
        }

        let input = GlyphInput::new(points, None, on_curve, phantom_pp1_x, advance_width, 0, 0);
        self.interpreter
            .hint_glyph(&input.points, &input.on_curve, contour_ends, instructions)?;

        let zone = &self.interpreter.zones[1];
        let coordinates = zone
            .current
            .iter()
            .take(points.len())
            .map(|p| (p.x, p.y))
            .collect();
        let flags = zone
            .flags
            .iter()
            .take(points.len())
            .map(|flags| flags.contains(PointFlag::OnCurve))
            .collect();
        Ok((coordinates, flags))
    }

    /// Returns the `prep` program.
    pub fn prep_bytecode(&self) -> &[u8] {
        &self.prep_bytecode
    }

    /// Returns the control values in font units.
    pub fn cvt_funits(&self) -> &[i16] {
        &self.cvt_funits
    }

    /// Returns true if the `fpgm` program ran without an error.
    pub fn fpgm_executed(&self) -> bool {
        self.fpgm_executed
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::font::{Font, MatchingPresentation};
    use crate::font_data::FontData;
    use crate::tables::glyf::{Glyph, LocaGlyf, SimpleGlyph, SimpleGlyphFlag};
    use crate::tests::read_fixture;

    const OPEN_SANS: &str = "tests/fonts/opentype/OpenSans-Regular.ttf";
    const UNITS_PER_EM: u16 = 2048;

    /// The simple glyph of a character in Open Sans.
    fn glyph_of(ch: char) -> SimpleGlyph {
        let buffer = read_fixture(OPEN_SANS);
        let font_file = ReadScope::new(&buffer).read::<FontData<'_>>().unwrap();
        let provider = font_file.table_provider(0).unwrap();
        let mut loca_glyf = LocaGlyf::load(&provider).unwrap();
        let mut font = Font::new(provider).unwrap();
        let (glyph_id, _) = font.lookup_glyph_index(ch, MatchingPresentation::NotRequired, None);
        match &*loca_glyf.glyph(glyph_id).unwrap() {
            Glyph::Simple(simple) => simple.clone(),
            _ => panic!("expected a simple glyph"),
        }
    }

    /// The points of a glyph scaled to `ppem`, in 26.6 fixed-point pixels.
    fn scaled_points(glyph: &SimpleGlyph, ppem: u16) -> Vec<(i32, i32)> {
        let scale = f26dot6::compute_scale(ppem, UNITS_PER_EM);
        glyph
            .coordinates
            .iter()
            .map(|(_, point)| {
                (
                    F26Dot6::from_funits(i32::from(point.0), scale).to_bits(),
                    F26Dot6::from_funits(i32::from(point.1), scale).to_bits(),
                )
            })
            .collect()
    }

    fn on_curve(glyph: &SimpleGlyph) -> Vec<bool> {
        glyph
            .coordinates
            .iter()
            .map(|(flags, _)| flags.contains(SimpleGlyphFlag::ON_CURVE_POINT))
            .collect()
    }

    fn raw_points(glyph: &SimpleGlyph) -> Vec<(i16, i16)> {
        glyph
            .coordinates
            .iter()
            .map(|(_, point)| (point.0, point.1))
            .collect()
    }

    fn open_sans_hinting() -> HintInstance {
        let buffer = read_fixture(OPEN_SANS);
        let font_file = ReadScope::new(&buffer).read::<FontData<'_>>().unwrap();
        let provider = font_file.table_provider(0).unwrap();
        HintInstance::new(&provider)
            .unwrap()
            .expect("a hinted font")
    }

    #[test]
    fn a_hinted_font_runs_its_font_program() {
        let hinting = open_sans_hinting();
        assert!(hinting.fpgm_executed());
        assert!(!hinting.prep_bytecode().is_empty());
        assert_eq!(hinting.cvt_funits().len(), 81);
        assert_eq!(hinting.interpreter.units_per_em(), UNITS_PER_EM);
    }

    #[test]
    fn a_font_with_cff_outlines_has_no_hinting() {
        let buffer = read_fixture("tests/fonts/opentype/SourceCodePro-Regular.otf");
        let font_file = ReadScope::new(&buffer).read::<FontData<'_>>().unwrap();
        let provider = font_file.table_provider(0).unwrap();
        assert!(HintInstance::new(&provider).unwrap().is_none());
    }

    #[test]
    fn set_size_converts_points_to_pixels_per_em() {
        let mut hinting = open_sans_hinting();
        // 12 points at 96 dots per inch is 16 pixels per em.
        hinting.set_size(12.0, 96).unwrap();
        assert_eq!(hinting.interpreter.ppem(), 16);
    }

    #[test]
    fn the_stems_of_an_h_are_on_whole_pixels_after_hinting() {
        let glyph = glyph_of('H');
        let on_curve = on_curve(&glyph);
        let raw = raw_points(&glyph);
        let mut hinting = open_sans_hinting();

        for ppem in [11, 16, 24] {
            hinting.set_ppem(ppem, f64::from(ppem)).unwrap();
            let points = scaled_points(&glyph, ppem);
            let hinted = hinting
                .hint_glyph_with_orus(
                    &points,
                    Some(&raw),
                    &on_curve,
                    &glyph.end_pts_of_contours,
                    &glyph.instructions,
                    1000,
                )
                .unwrap();

            assert_eq!(hinted.len(), points.len());
            // The baseline, the bar and the cap height are on whole pixels after hinting, not before.
            assert!(
                hinted.iter().all(|&(_, y)| y % 64 == 0),
                "ppem {ppem}: {hinted:?}"
            );
            assert!(points.iter().any(|&(_, y)| y % 64 != 0), "ppem {ppem}");
            // The baseline stays at 0.
            assert_eq!(hinted.iter().map(|p| p.1).min(), Some(0));
        }
    }

    #[test]
    fn hinting_gives_the_same_points_with_all_entry_points() {
        let glyph = glyph_of('H');
        let on_curve = on_curve(&glyph);
        let raw = raw_points(&glyph);
        let mut hinting = open_sans_hinting();
        hinting.set_ppem(16, 16.0).unwrap();
        let points = scaled_points(&glyph, 16);
        let ends = &glyph.end_pts_of_contours;
        let instructions = &glyph.instructions;

        let with_orus = hinting
            .hint_glyph_with_orus(&points, Some(&raw), &on_curve, ends, instructions, 1000)
            .unwrap();
        let full = hinting
            .hint_glyph_full(
                &points,
                Some(&raw),
                &on_curve,
                ends,
                instructions,
                1000,
                None,
                None,
            )
            .unwrap();
        assert_eq!(with_orus, full);

        // Without font units, `IUP` can differ by rounding.
        let plain = hinting
            .hint_glyph(&points, &on_curve, ends, instructions, 1000)
            .unwrap();
        let (with_flags, flags) = hinting
            .hint_glyph_with_flags(&points, &on_curve, ends, instructions, 1000)
            .unwrap();
        assert_eq!(plain, with_flags);
        assert_eq!(flags.len(), points.len());
        assert_ne!(plain, points);
    }

    #[test]
    fn the_origin_phantom_point_can_be_moved() {
        let glyph = glyph_of('H');
        let on_curve = on_curve(&glyph);
        let mut hinting = open_sans_hinting();
        hinting.set_ppem(16, 16.0).unwrap();
        let points = scaled_points(&glyph, 16);

        // No instruction of this font moves the advance point.
        let advance = hinting
            .hinted_advance_f26dot6(
                &points,
                None,
                &on_curve,
                &glyph.end_pts_of_contours,
                &glyph.instructions,
                700,
            )
            .unwrap();
        assert_eq!(advance, 700);

        let (moved, _) = hinting
            .hint_glyph_with_flags_pp1(
                &points,
                &on_curve,
                &glyph.end_pts_of_contours,
                &glyph.instructions,
                700,
                64,
            )
            .unwrap();
        assert_eq!(moved.len(), points.len());
    }

    #[test]
    fn a_glyph_without_instructions_is_returned_as_it_is() {
        let mut hinting = open_sans_hinting();
        hinting.set_ppem(16, 16.0).unwrap();
        let points = [(10, 20), (30, 40), (50, 60)];
        let on_curve = [true; 3];

        assert_eq!(
            hinting
                .hint_glyph(&points, &on_curve, &[2], &[], 100)
                .unwrap(),
            points
        );
        assert_eq!(
            hinting
                .hint_glyph_with_flags(&points, &on_curve, &[2], &[], 100)
                .unwrap(),
            (points.to_vec(), on_curve.to_vec())
        );
        assert_eq!(
            hinting
                .hinted_advance_f26dot6(&points, None, &on_curve, &[2], &[], 100)
                .unwrap(),
            100
        );
    }

    #[test]
    fn a_program_that_fails_is_an_error_and_not_a_panic() {
        let mut hinting = open_sans_hinting();
        hinting.set_ppem(16, 16.0).unwrap();
        // SRP0 with an empty stack
        let result = hinting.hint_glyph(&[(0, 0)], &[true], &[0], &[0x10], 100);
        assert_eq!(result, Err(HintError::StackUnderflow));
    }
}
