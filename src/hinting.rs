//! TrueType hinting, which fits glyph outlines to the pixel grid with the programs of a font.

#![deny(missing_docs)]

pub mod f26dot6;
pub mod graphics_state;
pub mod interpreter;

pub use f26dot6::{F26Dot6, F2Dot14};
pub use interpreter::{HintError, Interpreter, Point, Zone};
