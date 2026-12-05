//! Reading of the `gasp` table, which says at which sizes to grid-fit and to smooth glyphs.
//!
//! See <https://learn.microsoft.com/en-us/typography/opentype/spec/gasp>.

#![deny(missing_docs)]

use crate::binary::read::{ReadBinary, ReadCtxt};
use crate::error::ParseError;

/// The rendering behavior flags of a range of sizes.
#[derive(Copy, Clone, Debug, Default, PartialEq, Eq)]
pub struct GaspBehavior {
    /// The flags as stored in the table.
    pub flags: u16,
}

impl GaspBehavior {
    /// Apply grid-fitting.
    pub const GRIDFIT: u16 = 0x0001;
    /// Smooth the glyph with gray levels.
    pub const DOGRAY: u16 = 0x0002;
    /// Apply grid-fitting for ClearType symmetric rendering.
    pub const SYMMETRIC_GRIDFIT: u16 = 0x0004;
    /// Smooth the glyph in more than one direction.
    pub const SYMMETRIC_SMOOTHING: u16 = 0x0008;

    /// Returns true if the glyph should be grid-fitted.
    pub fn should_gridfit(self) -> bool {
        self.flags & Self::GRIDFIT != 0
    }

    /// Returns true if the glyph should be anti-aliased with gray levels.
    pub fn should_antialias(self) -> bool {
        self.flags & Self::DOGRAY != 0
    }

    /// Returns true if the glyph should be grid-fitted for ClearType.
    pub fn should_symmetric_gridfit(self) -> bool {
        self.flags & Self::SYMMETRIC_GRIDFIT != 0
    }

    /// Returns true if the glyph should be smoothed in more than one direction.
    pub fn should_symmetric_smoothing(self) -> bool {
        self.flags & Self::SYMMETRIC_SMOOTHING != 0
    }
}

/// One range of sizes in the `gasp` table.
#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub struct GaspRange {
    /// The largest size in pixels per em that this range covers.
    pub range_max_ppem: u16,
    /// The behavior for sizes in this range.
    pub behavior: GaspBehavior,
}

/// The `gasp` table.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct GaspTable {
    /// The version of the table. It is 0 or 1.
    pub version: u16,
    /// The ranges, sorted by `range_max_ppem`.
    pub ranges: Vec<GaspRange>,
}

impl GaspTable {
    /// Returns the behavior of the first range that covers `ppem`, or grid-fitting with gray levels
    /// if there is none.
    pub fn rendering_flags(&self, ppem: u16) -> GaspBehavior {
        self.ranges
            .iter()
            .find(|range| ppem <= range.range_max_ppem)
            .map(|range| range.behavior)
            .unwrap_or(GaspBehavior {
                flags: GaspBehavior::GRIDFIT | GaspBehavior::DOGRAY,
            })
    }
}

impl ReadBinary for GaspTable {
    type HostType<'a> = GaspTable;

    fn read<'a>(ctxt: &mut ReadCtxt<'a>) -> Result<Self::HostType<'a>, ParseError> {
        let version = ctxt.read_u16be()?;
        ctxt.check(version <= 1)?;
        let num_ranges = usize::from(ctxt.read_u16be()?);
        let mut ranges = Vec::with_capacity(num_ranges);
        for _ in 0..num_ranges {
            let range_max_ppem = ctxt.read_u16be()?;
            let flags = ctxt.read_u16be()?;
            ranges.push(GaspRange {
                range_max_ppem,
                behavior: GaspBehavior { flags },
            });
        }
        Ok(GaspTable { version, ranges })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::binary::read::ReadScope;
    use crate::font_data::FontData;
    use crate::tables::FontTableProvider;
    use crate::tag;
    use crate::tests::read_fixture;

    /// A version 1 table with three ranges.
    const TABLE: &[u8] = &[
        0, 1, // version
        0, 3, // numRanges
        0, 8, 0, 2, // up to 8 ppem: gray levels
        0, 16, 0, 1, // up to 16 ppem: grid-fitting
        0xFF, 0xFF, 0, 0x0F, // all other sizes: everything
    ];

    #[test]
    fn read_table() {
        let table = ReadScope::new(TABLE).read::<GaspTable>().unwrap();
        assert_eq!(table.version, 1);
        assert_eq!(table.ranges.len(), 3);
        assert_eq!(table.ranges[1].range_max_ppem, 16);
        assert_eq!(table.ranges[1].behavior.flags, GaspBehavior::GRIDFIT);
    }

    #[test]
    fn rendering_flags_pick_the_first_range_that_covers_the_size() {
        let table = ReadScope::new(TABLE).read::<GaspTable>().unwrap();

        let small = table.rendering_flags(8);
        assert!(!small.should_gridfit());
        assert!(small.should_antialias());

        let medium = table.rendering_flags(9);
        assert!(medium.should_gridfit());
        assert!(!medium.should_antialias());
        assert_eq!(table.rendering_flags(16), medium);

        let large = table.rendering_flags(17);
        assert!(large.should_gridfit());
        assert!(large.should_antialias());
        assert!(large.should_symmetric_gridfit());
        assert!(large.should_symmetric_smoothing());
        assert_eq!(table.rendering_flags(u16::MAX), large);
    }

    #[test]
    fn rendering_flags_without_a_matching_range() {
        let table = GaspTable {
            version: 0,
            ranges: vec![GaspRange {
                range_max_ppem: 8,
                behavior: GaspBehavior::default(),
            }],
        };
        assert_eq!(table.rendering_flags(8), GaspBehavior::default());
        let behavior = table.rendering_flags(9);
        assert!(behavior.should_gridfit());
        assert!(behavior.should_antialias());
        assert!(!behavior.should_symmetric_gridfit());
    }

    #[test]
    fn unknown_version_is_an_error() {
        let data = [0, 2, 0, 0];
        assert!(ReadScope::new(&data).read::<GaspTable>().is_err());
    }

    #[test]
    fn truncated_table_is_an_error() {
        // The table claims three ranges but holds one.
        assert!(ReadScope::new(&TABLE[..8]).read::<GaspTable>().is_err());
    }

    #[test]
    fn read_the_table_of_a_font() {
        let buffer = read_fixture("tests/fonts/opentype/OpenSans-Regular.ttf");
        let font_file = ReadScope::new(&buffer).read::<FontData<'_>>().unwrap();
        let provider = font_file.table_provider(0).unwrap();
        let data = provider.read_table_data(tag::GASP).unwrap();
        let table = ReadScope::new(&data).read::<GaspTable>().unwrap();

        assert_eq!(table.version, 1);
        let ranges: Vec<_> = table
            .ranges
            .iter()
            .map(|range| (range.range_max_ppem, range.behavior.flags))
            .collect();
        assert_eq!(ranges, [(8, 10), (13, 7), (65535, 15)]);
        // Up to 8 ppem the glyphs are smoothed. From 9 to 13 ppem they are grid-fitted and smoothed.
        assert!(!table.rendering_flags(8).should_gridfit());
        assert!(table.rendering_flags(8).should_symmetric_smoothing());
        assert!(table.rendering_flags(13).should_gridfit());
        assert!(table.rendering_flags(13).should_symmetric_gridfit());
        assert!(!table.rendering_flags(13).should_symmetric_smoothing());
    }
}
