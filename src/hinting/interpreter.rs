//! The TrueType bytecode interpreter.
//!
//! It runs the `fpgm` and `prep` programs and the instructions of glyphs. Zone 0 is the twilight
//! zone, which `prep` fills with reference points. Zone 1 holds the points of the glyph and four
//! phantom points.
//!
//! See <https://learn.microsoft.com/en-us/typography/opentype/spec/tt_instructions>.

use std::fmt;

use enumflags2::BitFlags;

use super::f26dot6::{compute_scale, F26Dot6, F2Dot14};
use super::graphics_state::{GraphicsState, RoundState};

/// An error that stops a program.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum HintError {
    /// The stack is full.
    StackOverflow,
    /// The stack has too few values.
    StackUnderflow,
    /// An opcode is not defined.
    InvalidOpcode(u8),
    /// A function is not defined. The value is its number.
    UndefinedFunction(u32),
    /// Function calls are nested too deeply.
    CallStackOverflow,
    /// A point is not in its zone. The value is its number.
    InvalidPointIndex(u32),
    /// A control value index is outside of the table.
    InvalidCvtIndex(u32),
    /// A storage index is outside of the storage area.
    InvalidStorageIndex(u32),
    /// A zone number is not 0 or 1.
    InvalidZone(u32),
    /// A division by zero.
    DivideByZero,
    /// The bytecode ends inside an instruction or block.
    UnexpectedEndOfBytecode,
    /// A jump leaves the program.
    InvalidJump,
    /// The program runs too many instructions.
    ExceededMaxInstructions,
    /// The font program did not run.
    FontNotReady,
}

impl fmt::Display for HintError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            HintError::StackOverflow => write!(f, "hinting: stack overflow"),
            HintError::StackUnderflow => write!(f, "hinting: stack underflow"),
            HintError::InvalidOpcode(op) => write!(f, "hinting: invalid opcode 0x{:02X}", op),
            HintError::UndefinedFunction(id) => {
                write!(f, "hinting: undefined function {}", id)
            }
            HintError::CallStackOverflow => write!(f, "hinting: call stack overflow"),
            HintError::InvalidPointIndex(i) => {
                write!(f, "hinting: invalid point index {}", i)
            }
            HintError::InvalidCvtIndex(i) => write!(f, "hinting: invalid CVT index {}", i),
            HintError::InvalidStorageIndex(i) => {
                write!(f, "hinting: invalid storage index {}", i)
            }
            HintError::InvalidZone(z) => write!(f, "hinting: invalid zone {}", z),
            HintError::DivideByZero => write!(f, "hinting: divide by zero"),
            HintError::UnexpectedEndOfBytecode => {
                write!(f, "hinting: unexpected end of bytecode")
            }
            HintError::InvalidJump => write!(f, "hinting: invalid jump target"),
            HintError::ExceededMaxInstructions => {
                write!(f, "hinting: exceeded maximum instruction count")
            }
            HintError::FontNotReady => write!(f, "hinting: font not ready (fpgm not executed)"),
        }
    }
}

impl std::error::Error for HintError {}

/// Returns `a * b / c`, rounded to the nearest value with halves away from zero.
///
/// Returns 0 if `c` is 0.
#[inline]
fn mul_div(a: i64, b: i64, c: i64) -> i64 {
    if c == 0 {
        return 0;
    }
    let magnitude = (a.abs() * b.abs() + (c.abs() >> 1)) / c.abs();
    if (a < 0) ^ (b < 0) ^ (c < 0) {
        -magnitude
    } else {
        magnitude
    }
}

/// Like [`mul_div`], with 128-bit numbers.
fn mul_div_wide(a: i128, b: i128, c: i128) -> i128 {
    if c == 0 {
        return 0;
    }
    let magnitude = (a.abs() * b.abs() + (c.abs() >> 1)) / c.abs();
    if (a < 0) ^ (b < 0) ^ (c < 0) {
        -magnitude
    } else {
        magnitude
    }
}

/// Returns `(a << 16) / b` as a 16.16 number, rounded like [`mul_div`].
///
/// Returns `0x7FFFFFFF` if `b` is 0.
#[inline]
fn div_fix(a: i64, b: i64) -> i64 {
    if b == 0 {
        return 0x7FFFFFFF;
    }
    let magnitude = ((a.abs() << 16) + (b.abs() >> 1)) / b.abs();
    if (a < 0) != (b < 0) {
        -magnitude
    } else {
        magnitude
    }
}

/// Returns `a * b` for a 16.16 number `b`, rounded like [`mul_div`].
#[inline]
fn mul_fix(a: i64, b: i64) -> i64 {
    let magnitude = (a.abs() * b.abs() + 0x8000) >> 16;
    if (a < 0) != (b < 0) {
        -magnitude
    } else {
        magnitude
    }
}

/// A point of a zone, in [`F26Dot6`] pixels.
#[derive(Copy, Clone, Debug, Default)]
pub struct Point {
    /// The x coordinate.
    pub x: i32,
    /// The y coordinate.
    pub y: i32,
}

impl Point {
    /// Returns the vector from `other` to this point, with wrapping arithmetic.
    #[inline]
    fn delta(self, other: Point) -> Point {
        Point {
            x: self.x.wrapping_sub(other.x),
            y: self.y.wrapping_sub(other.y),
        }
    }
}

/// A flag of a point.
#[enumflags2::bitflags]
#[repr(u8)]
#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub enum PointFlag {
    /// The point was moved along x.
    TouchedX = 1 << 0,
    /// The point was moved along y.
    TouchedY = 1 << 1,
    /// The point is on the curve.
    OnCurve = 1 << 2,
}

/// The flags of a point.
pub type PointFlags = BitFlags<PointFlag>;

/// A zone of points.
#[derive(Clone, Debug)]
pub struct Zone {
    /// The positions before any instruction ran.
    pub original: Vec<Point>,
    /// The positions after the instructions.
    pub current: Vec<Point>,
    /// The positions in font units, which `IUP` uses.
    pub orus: Vec<Point>,
    /// The flags of each point.
    pub flags: Vec<PointFlags>,
    /// The index of the last point of each contour.
    pub contour_ends: Vec<u16>,
}

impl Zone {
    /// Creates a zone of `n_points` points at the origin.
    pub fn new(n_points: usize) -> Self {
        Zone {
            original: vec![Point::default(); n_points],
            current: vec![Point::default(); n_points],
            orus: vec![Point::default(); n_points],
            flags: vec![PointFlags::empty(); n_points],
            contour_ends: Vec::new(),
        }
    }

    /// Returns the number of points.
    pub fn len(&self) -> usize {
        self.current.len()
    }

    /// Returns true if the zone has no points.
    pub fn is_empty(&self) -> bool {
        self.current.is_empty()
    }

    /// Changes the number of points. New points are at the origin.
    pub fn resize(&mut self, n: usize) {
        self.original.resize(n, Point::default());
        self.current.resize(n, Point::default());
        self.orus.resize(n, Point::default());
        self.flags.resize(n, PointFlags::empty());
    }

    /// Grows the zone to `n` points, or fails if `n` is above the limit.
    #[inline]
    pub fn ensure_capacity(&mut self, n: usize) -> Result<(), HintError> {
        if n > self.current.len() {
            if n > MAX_ZONE_POINTS {
                return Err(HintError::InvalidPointIndex(n.saturating_sub(1) as u32));
            }
            self.resize(n);
        }
        Ok(())
    }
}

/// A function or instruction definition.
#[derive(Clone, Debug)]
pub struct FuncDef {
    /// The body without the final `ENDF`.
    pub bytecode: Vec<u8>,
}

/// The most instructions that a program may run.
const MAX_INSTRUCTIONS: u64 = 1_000_000;

/// The deepest nesting of function calls.
const MAX_CALL_DEPTH: u32 = 64;

/// The most points that a zone grows to, so that a corrupt index cannot allocate a lot.
const MAX_ZONE_POINTS: usize = 10_000;

/// The most entries that storage and the control value table grow to.
const MAX_GROWN_INDEX: usize = 10_000;

/// The most repeats of a `LOOPCALL`.
const MAX_LOOPCALL_COUNT: u32 = 10_000;

/// The interpreter of TrueType instructions.
#[derive(Clone, Debug)]
pub struct Interpreter {
    pub(crate) stack: Vec<i32>,
    max_stack: usize,

    /// The control value table in [`F26Dot6`] pixels.
    pub(crate) cvt: Vec<i32>,

    /// The storage area.
    pub(crate) storage: Vec<i32>,

    pub(crate) fdefs: Vec<Option<FuncDef>>,
    pub(crate) idefs: Vec<Option<FuncDef>>,

    pub(crate) gs: GraphicsState,
    /// The graphics state after `prep`, which glyph programs start from.
    pub(crate) default_gs: GraphicsState,

    /// The twilight zone (0) and the glyph zone (1).
    pub(crate) zones: [Zone; 2],

    pub(crate) ppem: u16,
    /// The point size in [`F26Dot6`].
    pub(crate) point_size: i32,
    pub(crate) units_per_em: u16,
    /// The scale from font units to pixels.
    pub(crate) scale: i64,

    instruction_count: u64,
    call_depth: u32,
}

impl Interpreter {
    /// Creates an interpreter with the limits of the `maxp` table.
    pub fn new(
        max_stack_elements: u16,
        max_storage: u16,
        max_function_defs: u16,
        max_instruction_defs: u16,
        max_twilight_points: u16,
        units_per_em: u16,
    ) -> Self {
        // Some fonts need more stack than `maxp` declares.
        let max_stack = max_stack_elements as usize + 32;
        Interpreter {
            stack: Vec::with_capacity(max_stack),
            max_stack,
            cvt: Vec::new(),
            storage: vec![0i32; max_storage as usize],
            fdefs: vec![None; max_function_defs as usize],
            idefs: vec![None; max_instruction_defs as usize],
            gs: GraphicsState::default(),
            default_gs: GraphicsState::default(),
            zones: [
                Zone::new(max_twilight_points as usize),
                // The glyph zone is resized for each glyph.
                Zone::new(0),
            ],
            ppem: 0,
            point_size: 0,
            units_per_em,
            scale: 0,
            instruction_count: 0,
            call_depth: 0,
        }
    }

    /// Returns the control value table in [`F26Dot6`] pixels.
    pub fn cvt(&self) -> &[i32] {
        &self.cvt
    }

    /// Returns the size of the stack.
    pub fn max_stack(&self) -> usize {
        self.max_stack
    }

    /// Returns the graphics state.
    pub fn graphics_state(&self) -> &GraphicsState {
        &self.gs
    }

    /// Returns the number of storage entries.
    pub fn storage_len(&self) -> usize {
        self.storage.len()
    }

    /// Returns a storage entry, or `None` if the index is outside of the storage area.
    pub fn read_storage(&self, idx: usize) -> Option<i32> {
        self.storage.get(idx).copied()
    }

    /// Returns the number of function slots.
    pub fn fdef_count(&self) -> usize {
        self.fdefs.len()
    }

    /// Returns the number of points in the twilight zone.
    pub fn twilight_point_count(&self) -> usize {
        self.zones[0].original.len()
    }

    /// Returns the size in pixels per em.
    pub fn ppem(&self) -> u16 {
        self.ppem
    }

    /// Returns the scale from font units to pixels, see [`compute_scale`].
    pub fn scale(&self) -> i64 {
        self.scale
    }

    /// Returns the number of font units per em.
    pub fn units_per_em(&self) -> u16 {
        self.units_per_em
    }

    /// Runs the font program (`fpgm`).
    pub fn execute_fpgm(&mut self, fpgm: &[u8]) -> Result<(), HintError> {
        self.stack.clear();
        self.gs = GraphicsState::default();
        self.instruction_count = 0;
        self.call_depth = 0;
        self.execute(fpgm)
    }

    /// Sets the size and runs the control value program (`prep`).
    ///
    /// Call [`Interpreter::scale_cvt`] first. The resulting graphics state is the start of every glyph
    /// program.
    pub fn execute_prep(
        &mut self,
        prep: &[u8],
        ppem: u16,
        point_size: f64,
    ) -> Result<(), HintError> {
        self.ppem = ppem;
        self.point_size = F26Dot6::from_f64(point_size).to_bits();
        self.scale = compute_scale(ppem, self.units_per_em);

        self.stack.clear();
        self.gs = GraphicsState::default();
        // The storage area is not cleared between sizes. The program sets what it needs.
        self.instruction_count = 0;
        self.call_depth = 0;
        self.execute(prep)?;

        self.default_gs = self.gs.clone();
        Ok(())
    }

    /// Scales the control values to pixels with the scale of [`Interpreter::execute_prep`].
    pub fn scale_cvt(&mut self, cvt_funits: &[i16]) {
        self.cvt.clear();
        self.cvt.reserve(cvt_funits.len());
        for &funit in cvt_funits {
            self.cvt
                .push(F26Dot6::from_funits(funit as i32, self.scale).to_bits());
        }
    }

    /// Runs the instructions of a glyph.
    ///
    /// `points` are in [`F26Dot6`] pixels and end with the four phantom points. The result is in
    /// `zones[1].current`.
    pub fn hint_glyph(
        &mut self,
        points: &[Point],
        on_curve: &[bool],
        contour_ends: &[u16],
        instructions: &[u8],
    ) -> Result<(), HintError> {
        self.hint_glyph_with_orus(points, None, on_curve, contour_ends, instructions)
    }

    /// Like [`Interpreter::hint_glyph`], with the unscaled positions `orus` that `IUP` uses.
    pub fn hint_glyph_with_orus(
        &mut self,
        points: &[Point],
        orus: Option<&[Point]>,
        on_curve: &[bool],
        contour_ends: &[u16],
        instructions: &[u8],
    ) -> Result<(), HintError> {
        let n = points.len();
        let zone = &mut self.zones[1];
        zone.resize(n);
        for (i, &point) in points.iter().enumerate() {
            zone.original[i] = point;
            zone.current[i] = point;
            zone.orus[i] = match orus {
                Some(orus) => orus.get(i).copied().unwrap_or(point),
                None => point,
            };
            let mut flags = PointFlags::empty();
            if on_curve.get(i).copied().unwrap_or(false) {
                flags |= PointFlag::OnCurve;
            }
            zone.flags[i] = flags;
        }
        zone.contour_ends = contour_ends.to_vec();

        // Start from the state after `prep`. The vectors, reference points, loop count, zone pointers
        // and rounding mode are reset for each glyph.
        self.gs = self.default_gs.clone();
        self.gs.projection_vector = (F2Dot14::ONE, F2Dot14::ZERO);
        self.gs.freedom_vector = (F2Dot14::ONE, F2Dot14::ZERO);
        self.gs.dual_projection_vector = (F2Dot14::ONE, F2Dot14::ZERO);
        self.gs.rp0 = 0;
        self.gs.rp1 = 0;
        self.gs.rp2 = 0;
        self.gs.loop_value = 1;
        self.gs.zp0 = 1;
        self.gs.zp1 = 1;
        self.gs.zp2 = 1;
        self.gs.round_state = RoundState::Grid;

        self.stack.clear();
        self.instruction_count = 0;
        self.call_depth = 0;

        self.execute(instructions)
    }

    /// Runs a program until it ends or fails.
    fn execute(&mut self, bytecode: &[u8]) -> Result<(), HintError> {
        let mut ip: usize = 0;
        while ip < bytecode.len() {
            self.instruction_count += 1;
            if self.instruction_count > MAX_INSTRUCTIONS {
                return Err(HintError::ExceededMaxInstructions);
            }

            let opcode = bytecode[ip];
            ip += 1;

            self.dispatch(opcode, bytecode, &mut ip)?;
        }
        Ok(())
    }

    /// Runs one instruction. `ip` points behind the opcode.
    fn dispatch(&mut self, opcode: u8, bytecode: &[u8], ip: &mut usize) -> Result<(), HintError> {
        match opcode {
            // Vector setting
            0x00 => {
                // SVTCA[y]
                self.gs.projection_vector = (F2Dot14::ZERO, F2Dot14::ONE);
                self.gs.freedom_vector = (F2Dot14::ZERO, F2Dot14::ONE);
                self.gs.dual_projection_vector = (F2Dot14::ZERO, F2Dot14::ONE);
            }
            0x01 => {
                // SVTCA[x]
                self.gs.projection_vector = (F2Dot14::ONE, F2Dot14::ZERO);
                self.gs.freedom_vector = (F2Dot14::ONE, F2Dot14::ZERO);
                self.gs.dual_projection_vector = (F2Dot14::ONE, F2Dot14::ZERO);
            }
            0x02 => {
                // SPVTCA[y]
                self.gs.projection_vector = (F2Dot14::ZERO, F2Dot14::ONE);
                self.gs.dual_projection_vector = (F2Dot14::ZERO, F2Dot14::ONE);
            }
            0x03 => {
                // SPVTCA[x]
                self.gs.projection_vector = (F2Dot14::ONE, F2Dot14::ZERO);
                self.gs.dual_projection_vector = (F2Dot14::ONE, F2Dot14::ZERO);
            }
            0x04 => {
                // SFVTCA[y]
                self.gs.freedom_vector = (F2Dot14::ZERO, F2Dot14::ONE);
            }
            0x05 => {
                // SFVTCA[x]
                self.gs.freedom_vector = (F2Dot14::ONE, F2Dot14::ZERO);
            }
            0x06..=0x07 => {
                // SPVTL[a]
                let a = opcode & 1;
                self.op_spvtl(a != 0)?;
            }
            0x08..=0x09 => {
                // SFVTL[a]
                let a = opcode & 1;
                self.op_sfvtl(a != 0)?;
            }
            0x0A => {
                // SPVFS
                let y = self.pop()? as i16 as i32;
                let x = self.pop()? as i16 as i32;
                self.gs.projection_vector = (F2Dot14::from_bits(x), F2Dot14::from_bits(y));
                self.gs.dual_projection_vector = self.gs.projection_vector;
            }
            0x0B => {
                // SFVFS
                let y = self.pop()? as i16 as i32;
                let x = self.pop()? as i16 as i32;
                self.gs.freedom_vector = (F2Dot14::from_bits(x), F2Dot14::from_bits(y));
            }
            0x0C => {
                // GPV
                self.push(self.gs.projection_vector.0.to_bits())?;
                self.push(self.gs.projection_vector.1.to_bits())?;
            }
            0x0D => {
                // GFV
                self.push(self.gs.freedom_vector.0.to_bits())?;
                self.push(self.gs.freedom_vector.1.to_bits())?;
            }
            0x0E => {
                // SFVTPV
                self.gs.freedom_vector = self.gs.projection_vector;
            }
            0x0F => {
                // ISECT
                self.op_isect()?;
            }

            // Reference point / zone setting
            0x10 => {
                // SRP0
                self.gs.rp0 = self.pop()? as u32;
            }
            0x11 => {
                // SRP1
                self.gs.rp1 = self.pop()? as u32;
            }
            0x12 => {
                // SRP2
                self.gs.rp2 = self.pop()? as u32;
            }
            0x13 => {
                // SZP0
                let zone = self.pop()? as u32;
                if zone > 1 {
                    return Err(HintError::InvalidZone(zone));
                }
                self.gs.zp0 = zone;
            }
            0x14 => {
                // SZP1
                let zone = self.pop()? as u32;
                if zone > 1 {
                    return Err(HintError::InvalidZone(zone));
                }
                self.gs.zp1 = zone;
            }
            0x15 => {
                // SZP2
                let zone = self.pop()? as u32;
                if zone > 1 {
                    return Err(HintError::InvalidZone(zone));
                }
                self.gs.zp2 = zone;
            }
            0x16 => {
                // SZPS
                let zone = self.pop()? as u32;
                if zone > 1 {
                    return Err(HintError::InvalidZone(zone));
                }
                self.gs.zp0 = zone;
                self.gs.zp1 = zone;
                self.gs.zp2 = zone;
            }
            0x17 => {
                // SLOOP
                let n = self.pop()?;
                self.gs.loop_value = n.max(1) as u32;
            }

            // Rounding mode
            0x18 => {
                // RTG
                self.gs.round_state = RoundState::Grid;
            }
            0x19 => {
                // RTHG
                self.gs.round_state = RoundState::HalfGrid;
            }

            // Distances
            0x1A => {
                // SMD
                let d = self.pop()?;
                self.gs.minimum_distance = F26Dot6::from_bits(d);
            }

            // Control flow
            0x1B => {
                // ELSE
                self.skip_else(bytecode, ip)?;
            }
            0x1C => {
                // JMPR
                let offset = self.pop()?;
                let opcode_pos = *ip as i64 - 1;
                let new_ip = opcode_pos + offset as i64;
                if new_ip < 0 || new_ip > bytecode.len() as i64 {
                    return Err(HintError::InvalidJump);
                }
                *ip = new_ip as usize;
            }
            0x1D => {
                // SCVTCI
                let v = self.pop()?;
                self.gs.control_value_cut_in = F26Dot6::from_bits(v);
            }
            0x1E => {
                // SSWCI
                let v = self.pop()?;
                self.gs.single_width_cut_in = F26Dot6::from_bits(v);
            }
            0x1F => {
                // SSW
                let v = self.pop()?;
                self.gs.single_width_value = F26Dot6::from_funits(v, self.scale);
            }

            // Stack manipulation
            0x20 => {
                // DUP
                let v = self.peek()?;
                self.push(v)?;
            }
            0x21 => {
                // POP
                self.pop()?;
            }
            0x22 => {
                // CLEAR
                self.stack.clear();
            }
            0x23 => {
                // SWAP
                let len = self.stack.len();
                if len < 2 {
                    return Err(HintError::StackUnderflow);
                }
                self.stack.swap(len - 1, len - 2);
            }
            0x24 => {
                // DEPTH
                let d = self.stack.len() as i32;
                self.push(d)?;
            }
            0x25 => {
                // CINDEX
                let idx = self.pop()? as usize;
                let len = self.stack.len();
                if idx == 0 || idx > len {
                    return Err(HintError::StackUnderflow);
                }
                let v = self.stack[len - idx];
                self.push(v)?;
            }
            0x26 => {
                // MINDEX
                let idx = self.pop()? as usize;
                let len = self.stack.len();
                if idx == 0 || idx > len {
                    return Err(HintError::StackUnderflow);
                }
                let pos = len - idx;
                let v = self.stack.remove(pos);
                self.stack.push(v);
            }

            // Point alignment
            0x27 => {
                // ALIGNPTS
                self.op_alignpts()?;
            }

            0x29 => {
                // UTP
                let p = self.pop()? as u32;
                let zp0 = self.gs.zp0 as usize;
                if let Some(flags) = self.zones[zp0].flags.get_mut(p as usize) {
                    // Untouch on the axes of the freedom vector.
                    if self.gs.freedom_vector.0.to_bits() != 0 {
                        flags.remove(PointFlag::TouchedX);
                    }
                    if self.gs.freedom_vector.1.to_bits() != 0 {
                        flags.remove(PointFlag::TouchedY);
                    }
                }
            }

            // Function calls
            0x2A => {
                // LOOPCALL
                let fn_id = self.pop()? as u32;
                let count = self.pop()? as u32;
                if self.call_depth >= MAX_CALL_DEPTH {
                    return Err(HintError::CallStackOverflow);
                }
                if count > MAX_LOOPCALL_COUNT {
                    return Err(HintError::ExceededMaxInstructions);
                }
                let func = self
                    .fdefs
                    .get(fn_id as usize)
                    .and_then(|f| f.as_ref())
                    .ok_or(HintError::UndefinedFunction(fn_id))?
                    .bytecode
                    .clone();
                for _ in 0..count {
                    self.call_depth += 1;
                    self.execute(&func)?;
                    self.call_depth -= 1;
                }
            }
            0x2B => {
                // CALL
                let fn_id = self.pop()? as u32;
                if self.call_depth >= MAX_CALL_DEPTH {
                    return Err(HintError::CallStackOverflow);
                }
                let func = self
                    .fdefs
                    .get(fn_id as usize)
                    .and_then(|f| f.as_ref())
                    .ok_or(HintError::UndefinedFunction(fn_id))?
                    .bytecode
                    .clone();
                self.call_depth += 1;
                self.execute(&func)?;
                self.call_depth -= 1;
            }
            0x2C => {
                // FDEF
                let fn_id = self.pop()? as u32;
                let start = *ip;
                // Find the matching ENDF.
                let end = self.find_endf(bytecode, ip)?;
                let func_bytecode = bytecode[start..end].to_vec();
                if (fn_id as usize) < self.fdefs.len() {
                    self.fdefs[fn_id as usize] = Some(FuncDef {
                        bytecode: func_bytecode,
                    });
                }
            }
            0x2D => {
                // ENDF
                return Ok(());
            }

            // Point movement
            0x2E..=0x2F => {
                // MDAP[r]
                let round = opcode & 1 != 0;
                self.op_mdap(round)?;
            }
            0x30..=0x31 => {
                // IUP[a]
                let axis = opcode & 1; // 0 = y, 1 = x
                self.op_iup(axis)?;
            }
            0x32..=0x33 => {
                // SHP[a]
                // SHP[0] (0x32) uses rp2/zp1, SHP[1] (0x33) uses rp1/zp0
                let use_rp1 = opcode & 1 != 0;
                self.op_shp(use_rp1)?;
            }
            0x34..=0x35 => {
                // SHC[a]
                // SHC[0] (0x34) uses rp2/zp1, SHC[1] (0x35) uses rp1/zp0
                let use_rp1 = opcode & 1 != 0;
                self.op_shc(use_rp1)?;
            }
            0x36..=0x37 => {
                // SHZ[a]
                // SHZ[0] (0x36) uses rp2/zp1, SHZ[1] (0x37) uses rp1/zp0
                let use_rp1 = opcode & 1 != 0;
                self.op_shz(use_rp1)?;
            }
            0x38 => {
                // SHPIX
                self.op_shpix()?;
            }
            0x39 => {
                // IP
                self.op_ip()?;
            }
            0x3A..=0x3B => {
                // MSIRP[a]
                let set_rp0 = opcode & 1 != 0;
                self.op_msirp(set_rp0)?;
            }
            0x3C => {
                // ALIGNRP
                self.op_alignrp()?;
            }
            0x3D => {
                // RTDG
                self.gs.round_state = RoundState::DoubleGrid;
            }
            0x3E..=0x3F => {
                // MIAP[r]
                let round = opcode & 1 != 0;
                self.op_miap(round)?;
            }

            // Push instructions
            0x40 => {
                // NPUSHB
                if *ip >= bytecode.len() {
                    return Err(HintError::UnexpectedEndOfBytecode);
                }
                let n = bytecode[*ip] as usize;
                *ip += 1;
                if *ip + n > bytecode.len() {
                    return Err(HintError::UnexpectedEndOfBytecode);
                }
                for i in 0..n {
                    self.push(bytecode[*ip + i] as i32)?;
                }
                *ip += n;
            }
            0x41 => {
                // NPUSHW
                if *ip >= bytecode.len() {
                    return Err(HintError::UnexpectedEndOfBytecode);
                }
                let n = bytecode[*ip] as usize;
                *ip += 1;
                if *ip + n * 2 > bytecode.len() {
                    return Err(HintError::UnexpectedEndOfBytecode);
                }
                for i in 0..n {
                    // The high byte is signed.
                    let hi = bytecode[*ip + i * 2] as i8;
                    let lo = bytecode[*ip + i * 2 + 1];
                    let val = ((hi as i32) << 8) | (lo as i32);
                    self.push(val)?;
                }
                *ip += n * 2;
            }

            // Storage / CVT
            0x42 => {
                // WS
                let val = self.pop()?;
                let idx = self.pop()? as u32;
                let i = idx as usize;
                // Storage grows if needed, because some fonts exceed the limit of `maxp`.
                if i >= self.storage.len() {
                    if i > MAX_GROWN_INDEX {
                        return Err(HintError::InvalidStorageIndex(idx));
                    }
                    self.storage.resize(i + 1, 0);
                }
                self.storage[i] = val;
            }
            0x43 => {
                // RS
                let idx = self.pop()? as u32;
                let i = idx as usize;
                // Storage grows if needed. New entries are 0.
                if i >= self.storage.len() {
                    if i > MAX_GROWN_INDEX {
                        return Err(HintError::InvalidStorageIndex(idx));
                    }
                    self.storage.resize(i + 1, 0);
                }
                self.push(self.storage[i])?;
            }
            0x44 => {
                // WCVTP
                let val = self.pop()?;
                let idx = self.pop()? as u32;
                let i = idx as usize;
                if i >= self.cvt.len() {
                    // An index far outside of the table is an error, not a huge allocation.
                    if i > MAX_GROWN_INDEX {
                        return Err(HintError::InvalidCvtIndex(idx));
                    }
                    self.cvt.resize(i + 1, 0);
                }
                self.cvt[i] = val;
            }
            0x45 => {
                // RCVT
                let idx = self.pop()? as u32;
                let val = self.read_cvt(idx)?;
                self.push(val)?;
            }
            0x46..=0x47 => {
                // GC[a]
                let use_original = opcode & 1 != 0;
                self.op_gc(use_original)?;
            }
            0x48 => {
                // SCFS
                self.op_scfs()?;
            }
            0x49..=0x4A => {
                // MD[a]
                // 0x49 = MD[0]: use current (grid-fitted) positions
                // 0x4A = MD[1]: use original (unhinted) positions
                let use_original = opcode == 0x4A;
                self.op_md(use_original)?;
            }
            0x4B => {
                // MPPEM
                self.push(self.ppem as i32)?;
            }
            0x4C => {
                // MPS
                self.push(self.point_size)?;
            }

            // Boolean / flip
            0x4D => {
                // FLIPON
                self.gs.auto_flip = true;
            }
            0x4E => {
                // FLIPOFF
                self.gs.auto_flip = false;
            }
            0x4F => {
                // DEBUG
            }

            // Comparison
            0x50 => {
                // LT
                let b = self.pop()?;
                let a = self.pop()?;
                self.push(if a < b { 1 } else { 0 })?;
            }
            0x51 => {
                // LTEQ
                let b = self.pop()?;
                let a = self.pop()?;
                self.push(if a <= b { 1 } else { 0 })?;
            }
            0x52 => {
                // GT
                let b = self.pop()?;
                let a = self.pop()?;
                self.push(if a > b { 1 } else { 0 })?;
            }
            0x53 => {
                // GTEQ
                let b = self.pop()?;
                let a = self.pop()?;
                self.push(if a >= b { 1 } else { 0 })?;
            }
            0x54 => {
                // EQ
                let b = self.pop()?;
                let a = self.pop()?;
                self.push(if a == b { 1 } else { 0 })?;
            }
            0x55 => {
                // NEQ
                let b = self.pop()?;
                let a = self.pop()?;
                self.push(if a != b { 1 } else { 0 })?;
            }
            0x56 => {
                // ODD
                let v = self.pop()?;
                let rounded = self.gs.round(F26Dot6::from_bits(v));
                self.push(if (rounded.to_i32() & 1) != 0 { 1 } else { 0 })?;
            }
            0x57 => {
                // EVEN
                let v = self.pop()?;
                let rounded = self.gs.round(F26Dot6::from_bits(v));
                self.push(if (rounded.to_i32() & 1) == 0 { 1 } else { 0 })?;
            }

            // IF / ELSE / EIF
            0x58 => {
                // IF
                let cond = self.pop()?;
                if cond == 0 {
                    self.skip_to_else_or_eif(bytecode, ip)?;
                }
            }
            0x59 => {
                // EIF
            }

            // Logic
            0x5A => {
                // AND
                let b = self.pop()?;
                let a = self.pop()?;
                self.push(if a != 0 && b != 0 { 1 } else { 0 })?;
            }
            0x5B => {
                // OR
                let b = self.pop()?;
                let a = self.pop()?;
                self.push(if a != 0 || b != 0 { 1 } else { 0 })?;
            }
            0x5C => {
                // NOT
                let v = self.pop()?;
                self.push(if v == 0 { 1 } else { 0 })?;
            }

            // Delta instructions
            0x5D => self.op_deltap(1)?, // DELTAP1
            0x5E => {
                // SDB
                let new_base = self.pop()? as u16;
                self.gs.delta_base = new_base;
            }
            0x5F => {
                // SDS
                self.gs.delta_shift = self.pop()? as u16;
            }

            // Arithmetic
            0x60 => {
                // ADD
                let b = self.pop()?;
                let a = self.pop()?;
                self.push(a.wrapping_add(b))?;
            }
            0x61 => {
                // SUB
                let b = self.pop()?;
                let a = self.pop()?;
                self.push(a.wrapping_sub(b))?;
            }
            0x62 => {
                // DIV
                let b = self.pop()?;
                if b == 0 {
                    return Err(HintError::DivideByZero);
                }
                let a = self.pop()?;
                // a * 64 / b
                let result = mul_div(a as i64, 64, b as i64);
                self.push(result as i32)?;
            }
            0x63 => {
                // MUL
                let b = self.pop()?;
                let a = self.pop()?;
                // a * b / 64
                let result = mul_div(a as i64, b as i64, 64);
                self.push(result as i32)?;
            }
            0x64 => {
                // ABS
                let v = self.pop()?;
                self.push(v.wrapping_abs())?;
            }
            0x65 => {
                // NEG
                let v = self.pop()?;
                self.push(v.wrapping_neg())?;
            }
            0x66 => {
                // FLOOR
                let v = self.pop()?;
                self.push(v & !63)?;
            }
            0x67 => {
                // CEILING
                let v = self.pop()?;
                self.push(v.wrapping_add(63) & !63)?;
            }

            // ROUND / NROUND
            0x68..=0x6B => {
                // ROUND[ab]
                let v = self.pop()?;
                let result = self.gs.round(F26Dot6::from_bits(v));
                self.push(result.to_bits())?;
            }
            0x6C..=0x6F => {
                // NROUND[ab]
            }

            // More CVT / Delta
            0x70 => {
                // WCVTF
                let val = self.pop()?; // value in FUnits
                let idx = self.pop()? as u32;
                let scaled = F26Dot6::from_funits(val, self.scale).to_bits();
                let i = idx as usize;
                if i >= self.cvt.len() {
                    if i > MAX_GROWN_INDEX {
                        return Err(HintError::InvalidCvtIndex(idx));
                    }
                    self.cvt.resize(i + 1, 0);
                }
                self.cvt[i] = scaled;
            }
            0x71 => self.op_deltap(2)?, // DELTAP2
            0x72 => self.op_deltap(3)?, // DELTAP3
            0x73 => self.op_deltac(1)?, // DELTAC1
            0x74 => self.op_deltac(2)?, // DELTAC2
            0x75 => self.op_deltac(3)?, // DELTAC3

            // Super rounding
            0x76 => {
                // SROUND
                let n = self.pop()? as u32;
                self.gs.set_super_round(n, false);
                self.gs.round_state = RoundState::Super;
            }
            0x77 => {
                // S45ROUND
                let n = self.pop()? as u32;
                self.gs.set_super_round(n, true);
                self.gs.round_state = RoundState::Super45;
            }

            // Conditional jumps
            0x78 => {
                // JROT
                let cond = self.pop()?;
                let offset = self.pop()?;
                if cond != 0 {
                    let opcode_pos = *ip as i64 - 1;
                    let new_ip = opcode_pos + offset as i64;
                    if new_ip < 0 || new_ip > bytecode.len() as i64 {
                        return Err(HintError::InvalidJump);
                    }
                    *ip = new_ip as usize;
                }
            }
            0x79 => {
                // JROF
                let cond = self.pop()?;
                let offset = self.pop()?;
                if cond == 0 {
                    let opcode_pos = *ip as i64 - 1;
                    let new_ip = opcode_pos + offset as i64;
                    if new_ip < 0 || new_ip > bytecode.len() as i64 {
                        return Err(HintError::InvalidJump);
                    }
                    *ip = new_ip as usize;
                }
            }

            0x7A => {
                // ROFF
                self.gs.round_state = RoundState::Off;
            }

            0x7C => {
                // RUTG
                self.gs.round_state = RoundState::UpToGrid;
            }
            0x7D => {
                // RDTG
                self.gs.round_state = RoundState::DownToGrid;
            }
            0x7E => {
                // SANGW (obsolete) - no-op
                self.pop()?;
            }
            0x7F => {
                // AA (obsolete) - no-op
                self.pop()?;
            }

            // Flip instructions
            0x80 => {
                // FLIPPT
                self.op_flippt()?;
            }
            0x81 => {
                // FLIPRGON
                let hi = self.pop()? as usize;
                let lo = self.pop()? as usize;
                // Clamp the range to the zone so that a huge index cannot loop for long.
                let len = self.zones[1].flags.len();
                if lo < len {
                    let hi = hi.min(len - 1);
                    for i in lo..=hi {
                        self.zones[1].flags[i].insert(PointFlag::OnCurve);
                    }
                }
            }
            0x82 => {
                // FLIPRGOFF
                let hi = self.pop()? as usize;
                let lo = self.pop()? as usize;
                let len = self.zones[1].flags.len();
                if lo < len {
                    let hi = hi.min(len - 1);
                    for i in lo..=hi {
                        self.zones[1].flags[i].remove(PointFlag::OnCurve);
                    }
                }
            }

            0x85 => {
                // SCANCTRL
                self.gs.scan_control = self.pop()? as u32;
            }
            0x86..=0x87 => {
                // SDPVTL[a]
                let a = opcode & 1;
                self.op_sdpvtl(a != 0)?;
            }
            0x88 => {
                // GETINFO
                self.op_getinfo()?;
            }
            0x89 => {
                // IDEF
                let instr_id = self.pop()? as u32;
                let start = *ip;
                let end = self.find_endf(bytecode, ip)?;
                let func_bytecode = bytecode[start..end].to_vec();
                if (instr_id as usize) < self.idefs.len() {
                    self.idefs[instr_id as usize] = Some(FuncDef {
                        bytecode: func_bytecode,
                    });
                }
            }
            0x8A => {
                // ROLL
                let len = self.stack.len();
                if len < 3 {
                    return Err(HintError::StackUnderflow);
                }
                let top = self.stack[len - 1];
                let second = self.stack[len - 2];
                let third = self.stack[len - 3];
                self.stack[len - 1] = third;
                self.stack[len - 2] = top;
                self.stack[len - 3] = second;
            }
            0x8B => {
                // MAX
                let b = self.pop()?;
                let a = self.pop()?;
                self.push(a.max(b))?;
            }
            0x8C => {
                // MIN
                let b = self.pop()?;
                let a = self.pop()?;
                self.push(a.min(b))?;
            }
            0x8D => {
                // SCANTYPE
                self.gs.scan_type = self.pop()?;
            }
            0x8E => {
                // INSTCTRL
                let s = self.pop()? as u32;
                let v = self.pop()? as u32;
                if (1..=3).contains(&s) {
                    let mask = 1u8 << (s - 1);
                    if v != 0 {
                        self.gs.instruct_control |= mask;
                    } else {
                        self.gs.instruct_control &= !mask;
                    }
                }
            }

            // PUSHB / PUSHW
            0xB0..=0xB7 => {
                // PUSHB[n]
                let count = (opcode - 0xB0 + 1) as usize;
                if *ip + count > bytecode.len() {
                    return Err(HintError::UnexpectedEndOfBytecode);
                }
                for i in 0..count {
                    self.push(bytecode[*ip + i] as i32)?;
                }
                *ip += count;
            }
            0xB8..=0xBF => {
                // PUSHW[n]
                let count = (opcode - 0xB8 + 1) as usize;
                if *ip + count * 2 > bytecode.len() {
                    return Err(HintError::UnexpectedEndOfBytecode);
                }
                for i in 0..count {
                    let hi = bytecode[*ip + i * 2] as i8;
                    let lo = bytecode[*ip + i * 2 + 1];
                    let val = ((hi as i32) << 8) | (lo as i32);
                    self.push(val)?;
                }
                *ip += count * 2;
            }

            // MDRP
            0xC0..=0xDF => {
                // MDRP[abcde]
                self.op_mdrp(opcode)?;
            }

            // MIRP
            0xE0..=0xFF => {
                // MIRP[abcde]
                self.op_mirp(opcode)?;
            }

            // Unused / reserved opcodes
            _ => {
                // An IDEF can define the opcode.
                if let Some(Some(idef)) = self.idefs.get(opcode as usize) {
                    let func = idef.bytecode.clone();
                    self.call_depth += 1;
                    self.execute(&func)?;
                    self.call_depth -= 1;
                }
                // Other opcodes are ignored.
            }
        }
        Ok(())
    }

    fn push(&mut self, val: i32) -> Result<(), HintError> {
        if self.stack.len() >= self.max_stack {
            return Err(HintError::StackOverflow);
        }
        self.stack.push(val);
        Ok(())
    }

    fn pop(&mut self) -> Result<i32, HintError> {
        self.stack.pop().ok_or(HintError::StackUnderflow)
    }

    fn peek(&self) -> Result<i32, HintError> {
        self.stack.last().copied().ok_or(HintError::StackUnderflow)
    }

    fn read_cvt(&self, idx: u32) -> Result<i32, HintError> {
        self.cvt
            .get(idx as usize)
            .copied()
            .ok_or(HintError::InvalidCvtIndex(idx))
    }

    /// Moves `ip` behind the data of a push instruction, if `op` is one.
    fn skip_push_data(op: u8, bytecode: &[u8], ip: &mut usize) -> Result<(), HintError> {
        match op {
            // NPUSHB and NPUSHW: a count, then that many bytes or words
            0x40 | 0x41 => {
                let n = *bytecode
                    .get(*ip)
                    .ok_or(HintError::UnexpectedEndOfBytecode)? as usize;
                let size = if op == 0x40 { 1 } else { 2 };
                *ip += 1 + n * size;
            }
            // PUSHB[n]: n + 1 bytes
            0xB0..=0xB7 => *ip += usize::from(op - 0xB0) + 1,
            // PUSHW[n]: n + 1 words
            0xB8..=0xBF => *ip += (usize::from(op - 0xB8) + 1) * 2,
            _ => {}
        }
        Ok(())
    }

    /// Skips to the ELSE or EIF of an IF with a false condition.
    fn skip_to_else_or_eif(&self, bytecode: &[u8], ip: &mut usize) -> Result<(), HintError> {
        let mut depth = 1u32;
        while *ip < bytecode.len() {
            let op = bytecode[*ip];
            *ip += 1;
            match op {
                // A nested IF
                0x58 => depth += 1,
                // EIF
                0x59 => {
                    depth -= 1;
                    if depth == 0 {
                        return Ok(());
                    }
                }
                // ELSE of this IF
                0x1B if depth == 1 => return Ok(()),
                _ => Self::skip_push_data(op, bytecode, ip)?,
            }
        }
        Err(HintError::UnexpectedEndOfBytecode)
    }

    /// Skips from an ELSE to its EIF.
    fn skip_else(&self, bytecode: &[u8], ip: &mut usize) -> Result<(), HintError> {
        let mut depth = 1u32;
        while *ip < bytecode.len() {
            let op = bytecode[*ip];
            *ip += 1;
            match op {
                // A nested IF
                0x58 => depth += 1,
                // EIF
                0x59 => {
                    depth -= 1;
                    if depth == 0 {
                        return Ok(());
                    }
                }
                _ => Self::skip_push_data(op, bytecode, ip)?,
            }
        }
        Err(HintError::UnexpectedEndOfBytecode)
    }

    /// Finds the ENDF that closes a definition and moves `ip` behind it. Returns its position.
    fn find_endf(&self, bytecode: &[u8], ip: &mut usize) -> Result<usize, HintError> {
        let mut depth = 1u32;
        while *ip < bytecode.len() {
            let op = bytecode[*ip];
            *ip += 1;
            match op {
                // A nested FDEF or IDEF
                0x2C | 0x89 => depth += 1,
                // ENDF
                0x2D => {
                    depth -= 1;
                    if depth == 0 {
                        return Ok(*ip - 1);
                    }
                }
                _ => Self::skip_push_data(op, bytecode, ip)?,
            }
        }
        Err(HintError::UnexpectedEndOfBytecode)
    }

    /// Projects a point onto the projection vector.
    fn project(&self, p: Point) -> i32 {
        let (px, py) = self.gs.projection_vector;
        ((p.x as i64 * px.to_bits() as i64 + p.y as i64 * py.to_bits() as i64 + 0x2000) >> 14)
            as i32
    }

    /// Projects a point onto the dual projection vector.
    fn dual_project(&self, p: Point) -> i32 {
        let (px, py) = self.gs.dual_projection_vector;
        ((p.x as i64 * px.to_bits() as i64 + p.y as i64 * py.to_bits() as i64 + 0x2000) >> 14)
            as i32
    }

    /// Returns the dot product of the freedom and projection vectors, or 1.0 if they are
    /// perpendicular.
    fn freedom_dot_projection(&self) -> i64 {
        let (fx, fy) = self.gs.freedom_vector;
        let (px, py) = self.gs.projection_vector;
        let dot = (i64::from(fx.to_bits()) * i64::from(px.to_bits())
            + i64::from(fy.to_bits()) * i64::from(py.to_bits())
            + 0x2000)
            >> 14;
        if dot == 0 {
            0x4000
        } else {
            dot
        }
    }

    /// Moves a point along the freedom vector so that its projection changes by `distance`.
    fn move_point(&mut self, zone: usize, point: usize, distance: i32) {
        // The zone grows up to a limit.
        if point >= self.zones[zone].current.len() {
            if point > MAX_ZONE_POINTS {
                // A number beyond the limit is ignored.
                return;
            }
            self.zones[zone].resize(point + 1);
        }

        let (fx, fy) = self.gs.freedom_vector;
        let dot = self.freedom_dot_projection();

        // The movement is `distance * freedom_vector / dot`.
        let dx = mul_div(distance as i64, fx.to_bits() as i64, dot) as i32;
        let dy = mul_div(distance as i64, fy.to_bits() as i64, dot) as i32;

        let moved = &mut self.zones[zone].current[point];
        moved.x = moved.x.wrapping_add(dx);
        moved.y = moved.y.wrapping_add(dy);

        if fx.to_bits() != 0 {
            self.zones[zone].flags[point].insert(PointFlag::TouchedX);
        }
        if fy.to_bits() != 0 {
            self.zones[zone].flags[point].insert(PointFlag::TouchedY);
        }
    }

    /// Returns the current position of a point.
    fn get_point(&mut self, zone: usize, index: u32) -> Result<Point, HintError> {
        let z = self
            .zones
            .get_mut(zone)
            .ok_or(HintError::InvalidPointIndex(index))?;
        let i = index as usize;
        // The zone grows up to a limit, as the twilight zone can exceed `maxp`.
        if i >= z.current.len() {
            if i > MAX_ZONE_POINTS {
                return Err(HintError::InvalidPointIndex(index));
            }
            z.resize(i + 1);
        }
        Ok(z.current[i])
    }

    /// Returns the original position of a point.
    fn get_original_point(&mut self, zone: usize, index: u32) -> Result<Point, HintError> {
        let z = self
            .zones
            .get_mut(zone)
            .ok_or(HintError::InvalidPointIndex(index))?;
        let i = index as usize;
        if i >= z.original.len() {
            if i > MAX_ZONE_POINTS {
                return Err(HintError::InvalidPointIndex(index));
            }
            z.resize(i + 1);
        }
        Ok(z.original[i])
    }

    /// SPVTL[a]: sets the projection vector to the line through two points, or its perpendicular.
    fn op_spvtl(&mut self, perpendicular: bool) -> Result<(), HintError> {
        // p1 is on top of the stack, in zp2. p2 is next, in zp1. The vector runs from p1 to p2.
        let p1_idx = self.pop()? as u32; // top of stack
        let p2_idx = self.pop()? as u32; // second
        let p2 = self.get_point(self.gs.zp1 as usize, p2_idx)?;
        let p1 = self.get_point(self.gs.zp2 as usize, p1_idx)?;
        let v = self.compute_vector_from_line(p1, p2, perpendicular);
        self.gs.projection_vector = v;
        self.gs.dual_projection_vector = v;
        Ok(())
    }

    /// SFVTL[a]: sets the freedom vector to the line through two points, or its perpendicular.
    fn op_sfvtl(&mut self, perpendicular: bool) -> Result<(), HintError> {
        // The points are chosen as for SPVTL.
        let p1_idx = self.pop()? as u32;
        let p2_idx = self.pop()? as u32;
        let p2 = self.get_point(self.gs.zp1 as usize, p2_idx)?;
        let p1 = self.get_point(self.gs.zp2 as usize, p1_idx)?;
        self.gs.freedom_vector = self.compute_vector_from_line(p1, p2, perpendicular);
        Ok(())
    }

    /// SDPVTL[a]: sets the projection vector from the current points and the dual one from the
    /// original points.
    fn op_sdpvtl(&mut self, perpendicular: bool) -> Result<(), HintError> {
        // The points are chosen as for SPVTL.
        let p1_idx = self.pop()? as u32;
        let p2_idx = self.pop()? as u32;

        // The projection vector follows the current points.
        let p2 = self.get_point(self.gs.zp1 as usize, p2_idx)?;
        let p1 = self.get_point(self.gs.zp2 as usize, p1_idx)?;
        self.gs.projection_vector = self.compute_vector_from_line(p1, p2, perpendicular);

        // The dual projection vector follows the original points.
        let op2 = self.get_original_point(self.gs.zp1 as usize, p2_idx)?;
        let op1 = self.get_original_point(self.gs.zp2 as usize, p1_idx)?;
        self.gs.dual_projection_vector = self.compute_vector_from_line(op1, op2, perpendicular);

        Ok(())
    }

    /// Returns the unit vector from `p1` to `p2`, or its perpendicular.
    fn compute_vector_from_line(
        &self,
        p1: Point,
        p2: Point,
        perpendicular: bool,
    ) -> (F2Dot14, F2Dot14) {
        let delta = p2.delta(p1);
        let dx = f64::from(delta.x);
        let dy = f64::from(delta.y);
        let len = (dx * dx + dy * dy).sqrt();
        if len < 1.0e-10 {
            return (F2Dot14::ONE, F2Dot14::ZERO);
        }
        let (nx, ny) = if perpendicular {
            (-dy / len, dx / len)
        } else {
            (dx / len, dy / len)
        };
        (F2Dot14::from_f64(nx), F2Dot14::from_f64(ny))
    }

    /// MDAP[a]: moves a point of zp0 to the grid, and rounds it if `round` is set.
    ///
    /// The original position is not changed, as fonts made with ttfautohint read it from twilight points.
    fn op_mdap(&mut self, round: bool) -> Result<(), HintError> {
        let p = self.pop()? as u32;
        let zp0 = self.gs.zp0 as usize;

        let point = self.get_point(zp0, p)?;
        let cur_dist = self.project(point);

        let distance = if round {
            let rounded = self.gs.round(F26Dot6::from_bits(cur_dist));
            rounded.to_bits().wrapping_sub(cur_dist)
        } else {
            0
        };

        self.move_point(zp0, p as usize, distance);
        self.gs.rp0 = p;
        self.gs.rp1 = p;
        Ok(())
    }

    /// MIAP[a]: moves a point of zp0 to a control value, which is rounded if `round` is set.
    ///
    /// A twilight point first gets the control value as its original and current position.
    fn op_miap(&mut self, round: bool) -> Result<(), HintError> {
        let cvt_idx = self.pop()? as u32;
        let p = self.pop()? as u32;
        let zp0 = self.gs.zp0 as usize;

        let cvt_val = self.read_cvt(cvt_idx)?;

        if zp0 == 0 {
            let (px, py) = self.gs.projection_vector;
            let i = p as usize;
            self.zones[0].ensure_capacity(i + 1)?;
            let ox = mul_div(cvt_val as i64, px.to_bits() as i64, 0x4000) as i32;
            let oy = mul_div(cvt_val as i64, py.to_bits() as i64, 0x4000) as i32;
            self.zones[0].original[i] = Point { x: ox, y: oy };
            self.zones[0].current[i] = Point { x: ox, y: oy };
        }

        let point = self.get_point(zp0, p)?;
        let cur_dist = self.project(point);

        let distance = if round {
            let diff = (i64::from(cvt_val) - i64::from(cur_dist)).abs();
            let target = if diff <= i64::from(self.gs.control_value_cut_in.to_bits()) {
                cvt_val
            } else {
                cur_dist
            };
            let rounded = self.gs.round(F26Dot6::from_bits(target));
            rounded.to_bits().wrapping_sub(cur_dist)
        } else {
            cvt_val.wrapping_sub(cur_dist)
        };

        self.move_point(zp0, p as usize, distance);
        self.gs.rp0 = p;
        self.gs.rp1 = p;
        Ok(())
    }

    /// Replaces a distance near the single width value by that value, keeping the sign.
    fn apply_single_width(&self, dist: i32) -> i32 {
        let width = self.gs.single_width_value.to_bits();
        let cut_in = self.gs.single_width_cut_in.to_bits();
        if width != 0 && (i64::from(dist) - i64::from(width)).abs() < i64::from(cut_in) {
            if dist >= 0 {
                width
            } else {
                -width
            }
        } else {
            dist
        }
    }

    /// Raises a distance to the minimum distance. A distance of 0 takes the direction of `orig_dist`.
    fn apply_minimum_distance(&self, dist: i32, orig_dist: i32) -> i32 {
        let min_dist = self.gs.minimum_distance.to_bits();
        if dist >= 0 {
            if dist >= min_dist {
                dist
            } else if dist == 0 && orig_dist < 0 {
                -min_dist
            } else {
                min_dist
            }
        } else if dist > -min_dist {
            -min_dist
        } else {
            dist
        }
    }

    /// MDRP[abcde]: moves a point of zp1 relative to rp0, by the original distance.
    fn op_mdrp(&mut self, opcode: u8) -> Result<(), HintError> {
        let p = self.pop()? as u32;
        let zp0 = self.gs.zp0 as usize;
        let zp1 = self.gs.zp1 as usize;

        // The flags are bits of the opcode: set rp0 (4), minimum distance (3), round (2).
        let set_rp0 = (opcode >> 4) & 1 != 0;
        let respect_min_dist = (opcode >> 3) & 1 != 0;
        let do_round = (opcode >> 2) & 1 != 0;

        let rp0_orig = self.get_original_point(zp0, self.gs.rp0)?;
        let p_orig = self.get_original_point(zp1, p)?;
        let orig_dist = self.dual_project(p_orig.delta(rp0_orig));
        let mut dist = orig_dist;

        dist = self.apply_single_width(dist);

        if do_round {
            dist = self.gs.round(F26Dot6::from_bits(dist)).to_bits();
        }

        if respect_min_dist {
            dist = self.apply_minimum_distance(dist, orig_dist);
        }

        let rp0_cur = self.get_point(zp0, self.gs.rp0)?;
        let p_cur = self.get_point(zp1, p)?;
        let cur_dist = self.project(p_cur.delta(rp0_cur));

        self.move_point(zp1, p as usize, dist.wrapping_sub(cur_dist));

        self.gs.rp1 = self.gs.rp0;
        self.gs.rp2 = p;
        if set_rp0 {
            self.gs.rp0 = p;
        }
        Ok(())
    }

    /// MIRP[abcde]: moves a point of zp1 relative to rp0, by a control value.
    ///
    /// A twilight point first starts at rp0 plus the control value.
    fn op_mirp(&mut self, opcode: u8) -> Result<(), HintError> {
        let cvt_idx = self.pop()? as u32;
        let p = self.pop()? as u32;
        let zp0 = self.gs.zp0 as usize;
        let zp1 = self.gs.zp1 as usize;

        let set_rp0 = (opcode >> 4) & 1 != 0;
        let respect_min_dist = (opcode >> 3) & 1 != 0;
        let do_round = (opcode >> 2) & 1 != 0;

        let cvt_val = if cvt_idx < self.cvt.len() as u32 {
            self.cvt[cvt_idx as usize]
        } else {
            0
        };

        if zp1 == 0 {
            let (px, py) = self.gs.projection_vector;
            let rp0_orig = self.get_original_point(zp0, self.gs.rp0)?;
            let i = p as usize;
            self.zones[0].ensure_capacity(i + 1)?;
            let ox = rp0_orig
                .x
                .wrapping_add(mul_div(cvt_val as i64, px.to_bits() as i64, 0x4000) as i32);
            let oy = rp0_orig
                .y
                .wrapping_add(mul_div(cvt_val as i64, py.to_bits() as i64, 0x4000) as i32);
            self.zones[0].original[i] = Point { x: ox, y: oy };
            self.zones[0].current[i] = Point { x: ox, y: oy };
        }

        let rp0_orig = self.get_original_point(zp0, self.gs.rp0)?;
        let p_orig = self.get_original_point(zp1, p)?;
        let orig_dist = self.dual_project(p_orig.delta(rp0_orig));

        let mut dist = cvt_val;

        // Auto flip makes the control value point in the direction of the original distance.
        if self.gs.auto_flip && (orig_dist >= 0) != (dist >= 0) {
            dist = dist.wrapping_neg();
        }

        dist = self.apply_single_width(dist);

        // The control value cut-in applies with and without rounding, if rp0 and the point share a zone.
        let cut_in = self.gs.control_value_cut_in.to_bits();
        if zp0 == zp1 && (i64::from(dist) - i64::from(orig_dist)).abs() > i64::from(cut_in) {
            dist = orig_dist;
        }

        if do_round {
            dist = self.gs.round(F26Dot6::from_bits(dist)).to_bits();
        }

        if respect_min_dist {
            dist = self.apply_minimum_distance(dist, orig_dist);
        }

        let rp0_cur = self.get_point(zp0, self.gs.rp0)?;
        let p_cur = self.get_point(zp1, p)?;
        let cur_dist = self.project(p_cur.delta(rp0_cur));

        self.move_point(zp1, p as usize, dist.wrapping_sub(cur_dist));

        self.gs.rp1 = self.gs.rp0;
        self.gs.rp2 = p;
        if set_rp0 {
            self.gs.rp0 = p;
        }
        Ok(())
    }

    /// MSIRP[a]: moves a point of zp1 to a distance from rp0 that comes from the stack.
    fn op_msirp(&mut self, set_rp0: bool) -> Result<(), HintError> {
        let dist = self.pop()?;
        let p = self.pop()? as u32;
        let zp0 = self.gs.zp0 as usize;
        let zp1 = self.gs.zp1 as usize;

        if zp1 == 0 {
            let (px, py) = self.gs.projection_vector;
            let rp0_orig = self.get_original_point(zp0, self.gs.rp0)?;
            let i = p as usize;
            self.zones[0].ensure_capacity(i + 1)?;
            let ox = rp0_orig
                .x
                .wrapping_add(mul_div(dist as i64, px.to_bits() as i64, 0x4000) as i32);
            let oy = rp0_orig
                .y
                .wrapping_add(mul_div(dist as i64, py.to_bits() as i64, 0x4000) as i32);
            self.zones[0].original[i] = Point { x: ox, y: oy };
            self.zones[0].current[i] = Point { x: ox, y: oy };
        }

        let rp0_cur = self.get_point(zp0, self.gs.rp0)?;
        let p_cur = self.get_point(zp1, p)?;
        let cur_dist = self.project(p_cur.delta(rp0_cur));

        self.move_point(zp1, p as usize, dist.wrapping_sub(cur_dist));

        self.gs.rp1 = self.gs.rp0;
        self.gs.rp2 = p;
        if set_rp0 {
            self.gs.rp0 = p;
        }
        Ok(())
    }

    /// ALIGNRP: moves points so that their distance to rp0 along the projection vector is 0.
    fn op_alignrp(&mut self) -> Result<(), HintError> {
        let loop_count = self.gs.loop_value;
        self.gs.loop_value = 1;

        let zp0 = self.gs.zp0 as usize;
        let zp1 = self.gs.zp1 as usize;
        let rp0 = self.gs.rp0;

        for _ in 0..loop_count {
            let p = self.pop()? as u32;
            let rp0_cur = self.get_point(zp0, rp0)?;
            let p_cur = self.get_point(zp1, p)?;
            let cur_dist = self.project(p_cur.delta(rp0_cur));
            self.move_point(zp1, p as usize, cur_dist.wrapping_neg());
        }
        Ok(())
    }

    /// ALIGNPTS: moves two points to the middle between them along the projection vector.
    fn op_alignpts(&mut self) -> Result<(), HintError> {
        let p2 = self.pop()? as u32;
        let p1 = self.pop()? as u32;
        let zp0 = self.gs.zp0 as usize;
        let zp1 = self.gs.zp1 as usize;

        let p1_cur = self.get_point(zp1, p1)?;
        let p2_cur = self.get_point(zp0, p2)?;
        let dist = self.project(p2_cur.delta(p1_cur));

        let half = dist / 2;
        self.move_point(zp1, p1 as usize, half);
        self.move_point(zp0, p2 as usize, -half);
        Ok(())
    }

    /// SHP[a]: moves points by the displacement of a reference point (rp1 in zp0, or rp2 in zp1).
    fn op_shp(&mut self, use_rp1: bool) -> Result<(), HintError> {
        let loop_count = self.gs.loop_value;
        self.gs.loop_value = 1;

        let (rp, rp_zone) = if use_rp1 {
            (self.gs.rp1, self.gs.zp0 as usize)
        } else {
            (self.gs.rp2, self.gs.zp1 as usize)
        };
        let zp2 = self.gs.zp2 as usize;

        let rp_cur = self.get_point(rp_zone, rp)?;
        let rp_orig = self.get_original_point(rp_zone, rp)?;
        let displacement = self.project(rp_cur.delta(rp_orig));

        for _ in 0..loop_count {
            let p = self.pop()? as u32;
            self.move_point(zp2, p as usize, displacement);
        }
        Ok(())
    }

    /// SHC[a]: moves the points of a contour by the displacement of a reference point.
    fn op_shc(&mut self, use_rp1: bool) -> Result<(), HintError> {
        let contour = self.pop()? as usize;

        let (rp, rp_zone) = if use_rp1 {
            (self.gs.rp1, self.gs.zp0 as usize)
        } else {
            (self.gs.rp2, self.gs.zp1 as usize)
        };
        let zp2 = self.gs.zp2 as usize;

        let rp_cur = self.get_point(rp_zone, rp)?;
        let rp_orig = self.get_original_point(rp_zone, rp)?;
        let displacement = self.project(rp_cur.delta(rp_orig));

        let start = if contour == 0 {
            0
        } else {
            self.zones[zp2]
                .contour_ends
                .get(contour - 1)
                .map(|&e| e as usize + 1)
                .unwrap_or(0)
        };
        let end = self.zones[zp2]
            .contour_ends
            .get(contour)
            .map(|&e| e as usize + 1)
            .unwrap_or(self.zones[zp2].len());

        for i in start..end {
            if i as u32 != rp {
                self.move_point(zp2, i, displacement);
            }
        }
        Ok(())
    }

    /// SHZ[a]: moves all points of a zone by the displacement of a reference point.
    fn op_shz(&mut self, use_rp1: bool) -> Result<(), HintError> {
        let zone_idx = self.pop()? as u32;
        if zone_idx > 1 {
            return Err(HintError::InvalidZone(zone_idx));
        }

        let (rp, rp_zone) = if use_rp1 {
            (self.gs.rp1, self.gs.zp0 as usize)
        } else {
            (self.gs.rp2, self.gs.zp1 as usize)
        };

        let rp_cur = self.get_point(rp_zone, rp)?;
        let rp_orig = self.get_original_point(rp_zone, rp)?;
        let displacement = self.project(rp_cur.delta(rp_orig));

        // The points are not touched, so a later IUP still interpolates them.
        let (fx, fy) = self.gs.freedom_vector;
        let dot = self.freedom_dot_projection();
        let dx = mul_div(displacement as i64, fx.to_bits() as i64, dot) as i32;
        let dy = mul_div(displacement as i64, fy.to_bits() as i64, dot) as i32;

        let z = zone_idx as usize;
        let n = self.zones[z].len();
        for i in 0..n {
            let moved = &mut self.zones[z].current[i];
            moved.x = moved.x.wrapping_add(dx);
            moved.y = moved.y.wrapping_add(dy);
        }
        Ok(())
    }

    /// SHPIX: moves points along the freedom vector by a distance from the stack.
    fn op_shpix(&mut self) -> Result<(), HintError> {
        let dist = self.pop()?;
        let loop_count = self.gs.loop_value;
        self.gs.loop_value = 1;

        let zp2 = self.gs.zp2 as usize;
        let (fx, fy) = self.gs.freedom_vector;

        for _ in 0..loop_count {
            let p = self.pop()? as u32;
            let i = p as usize;
            self.zones[zp2].ensure_capacity(i + 1)?;
            let dx = mul_div(dist as i64, fx.to_bits() as i64, 0x4000) as i32;
            let dy = mul_div(dist as i64, fy.to_bits() as i64, 0x4000) as i32;
            let moved = &mut self.zones[zp2].current[i];
            moved.x = moved.x.wrapping_add(dx);
            moved.y = moved.y.wrapping_add(dy);

            if fx.to_bits() != 0 {
                self.zones[zp2].flags[i].insert(PointFlag::TouchedX);
            }
            if fy.to_bits() != 0 {
                self.zones[zp2].flags[i].insert(PointFlag::TouchedY);
            }
        }
        Ok(())
    }

    /// IP: moves points to keep their relative position between rp1 and rp2.
    fn op_ip(&mut self) -> Result<(), HintError> {
        let loop_count = self.gs.loop_value;
        self.gs.loop_value = 1;

        let zp0 = self.gs.zp0 as usize;
        let zp1 = self.gs.zp1 as usize;
        let zp2 = self.gs.zp2 as usize;

        let rp1_orig = self.get_original_point(zp0, self.gs.rp1)?;
        let rp2_orig = self.get_original_point(zp1, self.gs.rp2)?;
        let rp1_cur = self.get_point(zp0, self.gs.rp1)?;
        let rp2_cur = self.get_point(zp1, self.gs.rp2)?;

        let orig_range = self.dual_project(rp2_orig.delta(rp1_orig));
        let cur_range = self.project(rp2_cur.delta(rp1_cur));

        for _ in 0..loop_count {
            let p = self.pop()? as u32;
            let p_orig = self.get_original_point(zp2, p)?;
            let p_cur = self.get_point(zp2, p)?;

            let orig_dist = self.dual_project(p_orig.delta(rp1_orig));

            let new_dist = if orig_range != 0 {
                mul_div(cur_range as i64, orig_dist as i64, orig_range as i64) as i32
            } else {
                orig_dist
            };

            let cur_dist = self.project(p_cur.delta(rp1_cur));

            self.move_point(zp2, p as usize, new_dist.wrapping_sub(cur_dist));
        }
        Ok(())
    }

    /// IUP[a]: interpolates the points that no instruction touched on an axis.
    ///
    /// The factors come from the positions in font units.
    fn op_iup(&mut self, axis: u8) -> Result<(), HintError> {
        let n_points = self.zones[1].len();
        if n_points == 0 {
            return Ok(());
        }

        let touched_flag = if axis == 1 {
            PointFlag::TouchedX
        } else {
            PointFlag::TouchedY
        };

        // Collect the touched points first to avoid borrowing the zone.
        let mut work: Vec<(usize, usize, Vec<usize>)> = Vec::new();
        let mut contour_start = 0usize;
        let contour_ends: Vec<u16> = self.zones[1].contour_ends.clone();

        for &contour_end_u16 in &contour_ends {
            let contour_end = contour_end_u16 as usize;
            if contour_end >= n_points {
                break;
            }

            let mut touched_points: Vec<usize> = Vec::new();
            for i in contour_start..=contour_end {
                if self.zones[1].flags[i].contains(touched_flag) {
                    touched_points.push(i);
                }
            }

            if !touched_points.is_empty() {
                work.push((contour_start, contour_end, touched_points));
            }
            contour_start = contour_end + 1;
        }

        for (contour_start, contour_end, touched_points) in &work {
            let n_touched = touched_points.len();
            for t in 0..n_touched {
                let t1_idx = touched_points[t];
                let t2_idx = touched_points[(t + 1) % n_touched];
                self.iup_interp(*contour_start, *contour_end, t1_idx, t2_idx, axis);
            }
        }
        Ok(())
    }

    /// Interpolates the points of a contour between two touched points on one axis.
    fn iup_interp(
        &mut self,
        contour_start: usize,
        contour_end: usize,
        t1_idx: usize,
        t2_idx: usize,
        axis: u8,
    ) {
        let touched_flag = if axis == 1 {
            PointFlag::TouchedX
        } else {
            PointFlag::TouchedY
        };

        let contour_len = contour_end - contour_start + 1;

        let get_coord = |p: &Point| -> i32 {
            if axis == 1 {
                p.x
            } else {
                p.y
            }
        };

        let t1_orus = get_coord(&self.zones[1].orus[t1_idx]);
        let t1_cur = get_coord(&self.zones[1].current[t1_idx]);
        let t2_orus = get_coord(&self.zones[1].orus[t2_idx]);
        let t2_cur = get_coord(&self.zones[1].current[t2_idx]);
        let t1_orig = get_coord(&self.zones[1].original[t1_idx]);
        let t2_orig = get_coord(&self.zones[1].original[t2_idx]);

        let delta1 = t1_cur.wrapping_sub(t1_orig);
        let delta2 = t2_cur.wrapping_sub(t2_orig);

        if contour_len <= 1 {
            return;
        }

        let mut i = t1_idx;
        loop {
            // The next point, wrapping around the contour.
            i = if i == contour_end {
                contour_start
            } else {
                i + 1
            };

            if i == t2_idx {
                break;
            }

            if self.zones[1].flags[i].contains(touched_flag) {
                continue;
            }

            let orus_i = get_coord(&self.zones[1].orus[i]);

            let new_coord = if t1_orus == t2_orus {
                // Both reference points are at the same position: shift
                let cur = get_coord(&self.zones[1].current[i]);
                cur.wrapping_add(delta1)
            } else {
                let lo_orus = t1_orus.min(t2_orus);
                let hi_orus = t1_orus.max(t2_orus);
                let lo_cur = if t1_orus < t2_orus { t1_cur } else { t2_cur };
                let hi_cur = if t1_orus < t2_orus { t2_cur } else { t1_cur };
                let lo_delta = if t1_orus < t2_orus { delta1 } else { delta2 };
                let hi_delta = if t1_orus < t2_orus { delta2 } else { delta1 };

                if orus_i <= lo_orus {
                    let orig = get_coord(&self.zones[1].original[i]);
                    orig.wrapping_add(lo_delta)
                } else if orus_i >= hi_orus {
                    let orig = get_coord(&self.zones[1].original[i]);
                    orig.wrapping_add(hi_delta)
                } else {
                    let range = i64::from(hi_orus) - i64::from(lo_orus);
                    let factor = i64::from(orus_i) - i64::from(lo_orus);
                    let scale = div_fix(i64::from(hi_cur) - i64::from(lo_cur), range);
                    lo_cur.wrapping_add(mul_fix(factor, scale) as i32)
                }
            };

            if axis == 1 {
                self.zones[1].current[i].x = new_coord;
            } else {
                self.zones[1].current[i].y = new_coord;
            }
        }
    }

    /// GC[a]: pushes the coordinate of a point, from its original position if `use_original`.
    fn op_gc(&mut self, use_original: bool) -> Result<(), HintError> {
        let p = self.pop()? as u32;
        let zp2 = self.gs.zp2 as usize;
        let point = if use_original {
            self.get_original_point(zp2, p)?
        } else {
            self.get_point(zp2, p)?
        };
        let val = self.project(point);
        self.push(val)?;
        Ok(())
    }

    /// SCFS: moves a point of zp2 to a coordinate along the projection vector.
    fn op_scfs(&mut self) -> Result<(), HintError> {
        let val = self.pop()?;
        let p = self.pop()? as u32;
        let zp2 = self.gs.zp2 as usize;

        let point = self.get_point(zp2, p)?;
        let cur = self.project(point);
        self.move_point(zp2, p as usize, val.wrapping_sub(cur));
        // A twilight point has no outline. SCFS also sets its original position.
        if zp2 == 0 {
            let i = p as usize;
            self.zones[0].ensure_capacity(i + 1)?;
            self.zones[0].original[i] = self.zones[0].current[i];
        }
        Ok(())
    }

    /// MD[a]: pushes the coordinate of p2 minus the coordinate of p1.
    ///
    /// p1 is popped first and is in zp1. p2 is in zp0. `use_original` measures the original positions.
    fn op_md(&mut self, use_original: bool) -> Result<(), HintError> {
        let p1 = self.pop()? as u32;
        let p2 = self.pop()? as u32;

        let dist = if use_original {
            let p2_pt = self.get_original_point(self.gs.zp0 as usize, p2)?;
            let p1_pt = self.get_original_point(self.gs.zp1 as usize, p1)?;
            self.dual_project(p2_pt.delta(p1_pt))
        } else {
            let p2_pt = self.get_point(self.gs.zp0 as usize, p2)?;
            let p1_pt = self.get_point(self.gs.zp1 as usize, p1)?;
            self.project(p2_pt.delta(p1_pt))
        };

        self.push(dist)?;
        Ok(())
    }

    /// ISECT: moves a point to the intersection of line A (`a0`, `a1` in zp1) and line B (`b0`, `b1`
    /// in zp0).
    ///
    /// Lines that are almost parallel give the middle of the four points.
    fn op_isect(&mut self) -> Result<(), HintError> {
        let b1 = self.pop()? as u32;
        let b0 = self.pop()? as u32;
        let a1 = self.pop()? as u32;
        let a0 = self.pop()? as u32;
        let p = self.pop()? as u32;

        let pa0 = self.get_point(self.gs.zp1 as usize, a0)?;
        let pa1 = self.get_point(self.gs.zp1 as usize, a1)?;
        let pb0 = self.get_point(self.gs.zp0 as usize, b0)?;
        let pb1 = self.get_point(self.gs.zp0 as usize, b1)?;

        // The products can exceed 64 bits, so the arithmetic uses 128 bits.
        let difference = |to: i32, from: i32| i128::from(to) - i128::from(from);
        let product = |a: i128, b: i128| mul_div_wide(a, b, 64);
        let dax = difference(pa1.x, pa0.x);
        let day = difference(pa1.y, pa0.y);
        let dbx = difference(pb1.x, pb0.x);
        let dby = difference(pb1.y, pb0.y);
        let dx = difference(pb0.x, pa0.x);
        let dy = difference(pb0.y, pa0.y);

        // A tangent below 1/19 (about 3 degrees) means that the lines are almost parallel.
        let discriminant = product(dax, -dby) + product(day, dbx);
        let dotproduct = product(dax, dbx) + product(day, dby);

        let zp2 = self.gs.zp2 as usize;
        let i = p as usize;
        self.zones[zp2].ensure_capacity(i + 1)?;

        if 19 * discriminant.abs() > dotproduct.abs() {
            let val = product(dx, -dby) + product(dy, dbx);
            let rx = mul_div_wide(val, dax, discriminant);
            let ry = mul_div_wide(val, day, discriminant);
            self.zones[zp2].current[i].x = pa0.x.wrapping_add(rx as i32);
            self.zones[zp2].current[i].y = pa0.y.wrapping_add(ry as i32);
        } else {
            // Take the middle of the four points.
            let sum_x =
                i128::from(pa0.x) + i128::from(pa1.x) + i128::from(pb0.x) + i128::from(pb1.x);
            let sum_y =
                i128::from(pa0.y) + i128::from(pa1.y) + i128::from(pb0.y) + i128::from(pb1.y);
            self.zones[zp2].current[i].x = (sum_x / 4) as i32;
            self.zones[zp2].current[i].y = (sum_y / 4) as i32;
        }

        self.zones[zp2].flags[i].insert(PointFlag::TouchedX | PointFlag::TouchedY);
        Ok(())
    }

    /// FLIPPT: toggles whether points of the glyph zone are on the curve.
    fn op_flippt(&mut self) -> Result<(), HintError> {
        let loop_count = self.gs.loop_value;
        self.gs.loop_value = 1;

        for _ in 0..loop_count {
            let p = self.pop()? as usize;
            if let Some(flags) = self.zones[1].flags.get_mut(p) {
                flags.toggle(PointFlag::OnCurve);
            }
        }
        Ok(())
    }

    /// Returns the movement of a delta argument at the current size in 1/64 pixel, or `None` for
    /// another size.
    ///
    /// The high 4 bits are the size, counted from the delta base and 16 sizes further for each `range`.
    /// The low 4 bits give -8 to -1 or +1 to +8 steps of `1 / 2^delta_shift` pixel.
    fn delta_step(&self, range: u8, arg: u32) -> Option<i32> {
        let first_ppem = i32::from(self.gs.delta_base) + 16 * i32::from(range - 1);
        let ppem = first_ppem + ((arg >> 4) & 0x0F) as i32;
        if ppem != i32::from(self.ppem) {
            return None;
        }
        let magnitude = (arg & 0x0F) as i32;
        let steps = if magnitude < 8 {
            magnitude - 8
        } else {
            magnitude - 7
        };
        // A shift above 16 gives 0 for every number of steps.
        Some(steps * 64 / (1i32 << self.gs.delta_shift.min(16)))
    }

    /// DELTAP1 to DELTAP3: move points of zp0 at some sizes. The point is popped before the argument.
    fn op_deltap(&mut self, range: u8) -> Result<(), HintError> {
        let n = self.pop()? as u32;
        let zp0 = self.gs.zp0 as usize;

        for _ in 0..n {
            let point = self.pop()? as u32;
            let arg = self.pop()? as u32;
            if let Some(step) = self.delta_step(range, arg) {
                self.move_point(zp0, point as usize, step);
            }
        }
        Ok(())
    }

    /// DELTAC1 to DELTAC3: change control values at some sizes. An index outside of the table is skipped.
    fn op_deltac(&mut self, range: u8) -> Result<(), HintError> {
        let n = self.pop()? as u32;

        for _ in 0..n {
            let cvt_idx = self.pop()? as usize;
            let arg = self.pop()? as u32;
            if let Some(step) = self.delta_step(range, arg) {
                if let Some(value) = self.cvt.get_mut(cvt_idx) {
                    *value = value.wrapping_add(step);
                }
            }
        }
        Ok(())
    }

    /// GETINFO: pushes the version 40, and reports gray scale (bit 12) and ClearType (bit 13) as on.
    fn op_getinfo(&mut self) -> Result<(), HintError> {
        let selector = self.pop()? as u32;
        let mut result = 0u32;

        if selector & 1 != 0 {
            result |= 40;
        }
        if selector & (1 << 5) != 0 {
            result |= 1 << 12;
        }
        if selector & (1 << 6) != 0 {
            result |= 1 << 13;
        }

        self.push(result as i32)?;
        Ok(())
    }
}

#[cfg(test)]
mod tests;
