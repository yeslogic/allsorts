//! Vectors, rectangles and transforms in two dimensions.
//!
//! These types have the names and methods of the `pathfinder_geometry` types that Allsorts uses.
//! A rectangle keeps its corners as given, so a bounding box needs the smaller corner first.

#![deny(missing_docs)]

use std::ops::{Add, AddAssign, Div, Mul, Sub};

/// A two-dimensional vector of `f32`.
#[derive(Debug, Default, Copy, Clone, PartialEq)]
pub struct Vector2F {
    x: f32,
    y: f32,
}

impl Vector2F {
    /// Creates a vector from its two components.
    #[inline]
    pub const fn new(x: f32, y: f32) -> Self {
        Vector2F { x, y }
    }

    /// Creates a vector with the same value in both components.
    #[inline]
    pub const fn splat(s: f32) -> Self {
        Vector2F { x: s, y: s }
    }

    /// Returns the vector `(0, 0)`.
    #[inline]
    pub const fn zero() -> Self {
        Vector2F { x: 0.0, y: 0.0 }
    }

    /// Returns the x component.
    #[inline]
    pub fn x(self) -> f32 {
        self.x
    }

    /// Returns the y component.
    #[inline]
    pub fn y(self) -> f32 {
        self.y
    }

    /// Returns the smaller value of each component.
    #[inline]
    pub fn min(self, other: Self) -> Self {
        Vector2F {
            x: self.x.min(other.x),
            y: self.y.min(other.y),
        }
    }

    /// Returns the larger value of each component.
    #[inline]
    pub fn max(self, other: Self) -> Self {
        Vector2F {
            x: self.x.max(other.x),
            y: self.y.max(other.y),
        }
    }

    /// Limits each component to the range between the components of `min` and `max`.
    #[inline]
    pub fn clamp(self, min: Self, max: Self) -> Self {
        self.max(min).min(max)
    }

    /// Rounds each component to the nearest whole number, with halves to even.
    #[inline]
    pub fn round(self) -> Self {
        Vector2F {
            x: self.x.round_ties_even(),
            y: self.y.round_ties_even(),
        }
    }

    /// Converts each component to the nearest `i32`, with halves to even.
    #[inline]
    pub fn to_i32(self) -> Vector2I {
        Vector2I {
            x: self.x.round_ties_even() as i32,
            y: self.y.round_ties_even() as i32,
        }
    }

    /// Returns the point at `t` on the line from `self` to `other`.
    #[inline]
    pub fn lerp(self, other: Self, t: f32) -> Self {
        self + (other - self) * t
    }
}

/// Creates a [`Vector2F`] from its two components.
#[inline]
pub fn vec2f(x: f32, y: f32) -> Vector2F {
    Vector2F::new(x, y)
}

impl From<f32> for Vector2F {
    /// Creates a vector with the same value in both components.
    #[inline]
    fn from(s: f32) -> Self {
        Vector2F::splat(s)
    }
}

impl Add for Vector2F {
    type Output = Vector2F;

    #[inline]
    fn add(self, rhs: Self) -> Self {
        Vector2F::new(self.x + rhs.x, self.y + rhs.y)
    }
}

impl Sub for Vector2F {
    type Output = Vector2F;

    #[inline]
    fn sub(self, rhs: Self) -> Self {
        Vector2F::new(self.x - rhs.x, self.y - rhs.y)
    }
}

impl Mul for Vector2F {
    type Output = Vector2F;

    /// Multiplies each component by the component of `rhs`.
    #[inline]
    fn mul(self, rhs: Self) -> Self {
        Vector2F::new(self.x * rhs.x, self.y * rhs.y)
    }
}

impl Mul<f32> for Vector2F {
    type Output = Vector2F;

    /// Multiplies both components by a number.
    #[inline]
    fn mul(self, rhs: f32) -> Self {
        Vector2F::new(self.x * rhs, self.y * rhs)
    }
}

impl Div for Vector2F {
    type Output = Vector2F;

    /// Divides each component by the component of `rhs`.
    #[inline]
    fn div(self, rhs: Self) -> Self {
        Vector2F::new(self.x / rhs.x, self.y / rhs.y)
    }
}

impl AddAssign for Vector2F {
    #[inline]
    fn add_assign(&mut self, rhs: Self) {
        self.x += rhs.x;
        self.y += rhs.y;
    }
}

/// A two-dimensional vector of `i32`.
#[derive(Debug, Default, Copy, Clone, PartialEq, Eq)]
pub struct Vector2I {
    x: i32,
    y: i32,
}

impl Vector2I {
    /// Creates a vector from its two components.
    #[inline]
    pub const fn new(x: i32, y: i32) -> Self {
        Vector2I { x, y }
    }

    /// Returns the vector `(0, 0)`.
    #[inline]
    pub const fn zero() -> Self {
        Vector2I { x: 0, y: 0 }
    }

    /// Returns the x component.
    #[inline]
    pub fn x(self) -> i32 {
        self.x
    }

    /// Returns the y component.
    #[inline]
    pub fn y(self) -> i32 {
        self.y
    }

    /// Returns the smaller value of each component.
    #[inline]
    pub fn min(self, other: Self) -> Self {
        Vector2I {
            x: self.x.min(other.x),
            y: self.y.min(other.y),
        }
    }

    /// Returns the larger value of each component.
    #[inline]
    pub fn max(self, other: Self) -> Self {
        Vector2I {
            x: self.x.max(other.x),
            y: self.y.max(other.y),
        }
    }
}

/// Creates a [`Vector2I`] from its two components.
#[inline]
pub fn vec2i(x: i32, y: i32) -> Vector2I {
    Vector2I::new(x, y)
}

/// An axis-aligned rectangle with `f32` coordinates.
#[derive(Debug, Default, Copy, Clone, PartialEq)]
pub struct RectF {
    origin: Vector2F,
    lower_right: Vector2F,
}

impl RectF {
    /// Creates a rectangle from two corners, which are not reordered.
    #[inline]
    pub fn from_points(origin: Vector2F, lower_right: Vector2F) -> Self {
        RectF {
            origin,
            lower_right,
        }
    }

    /// Returns the smallest x coordinate.
    #[inline]
    pub fn min_x(self) -> f32 {
        self.origin.x
    }

    /// Returns the smallest y coordinate.
    #[inline]
    pub fn min_y(self) -> f32 {
        self.origin.y
    }

    /// Returns the largest x coordinate.
    #[inline]
    pub fn max_x(self) -> f32 {
        self.lower_right.x
    }

    /// Returns the largest y coordinate.
    #[inline]
    pub fn max_y(self) -> f32 {
        self.lower_right.y
    }

    /// Returns true if `point` is inside the rectangle or on its edge.
    #[inline]
    pub fn contains_point(self, point: Vector2F) -> bool {
        point.x >= self.origin.x
            && point.y >= self.origin.y
            && point.x <= self.lower_right.x
            && point.y <= self.lower_right.y
    }

    /// Returns the smallest rectangle with whole number corners that contains this rectangle.
    #[inline]
    pub fn round_out(self) -> RectF {
        RectF::from_points(
            Vector2F::new(self.origin.x.floor(), self.origin.y.floor()),
            Vector2F::new(self.lower_right.x.ceil(), self.lower_right.y.ceil()),
        )
    }

    /// Returns the smallest rectangle that contains this rectangle and `point`.
    #[inline]
    pub fn union_point(self, point: Vector2F) -> RectF {
        RectF::from_points(self.origin.min(point), self.lower_right.max(point))
    }

    /// Returns the smallest rectangle that contains this rectangle and `other`.
    #[inline]
    pub fn union_rect(self, other: RectF) -> RectF {
        RectF::from_points(
            self.origin.min(other.origin),
            self.lower_right.max(other.lower_right),
        )
    }

    /// Converts both corners to the nearest `i32`, as [`Vector2F::to_i32`] does.
    #[inline]
    pub fn to_i32(self) -> RectI {
        RectI::from_points(self.origin.to_i32(), self.lower_right.to_i32())
    }

    /// Returns the x coordinate of the origin. This is the same as [`RectF::min_x`].
    #[inline]
    pub fn origin_x(self) -> f32 {
        self.origin.x
    }

    /// Returns the y coordinate of the origin. This is the same as [`RectF::min_y`].
    #[inline]
    pub fn origin_y(self) -> f32 {
        self.origin.y
    }

    /// Returns `max_x - min_x`. It is negative for a rectangle that is not normalized.
    #[inline]
    pub fn width(self) -> f32 {
        self.lower_right.x - self.origin.x
    }

    /// Returns `max_y - min_y`. It is negative for a rectangle that is not normalized.
    #[inline]
    pub fn height(self) -> f32 {
        self.lower_right.y - self.origin.y
    }
}

impl Add<Vector2F> for RectF {
    type Output = RectF;

    /// Moves the rectangle by a vector.
    #[inline]
    fn add(self, v: Vector2F) -> RectF {
        RectF::from_points(self.origin + v, self.lower_right + v)
    }
}

/// An axis-aligned rectangle with `i32` coordinates.
#[derive(Debug, Default, Copy, Clone, PartialEq, Eq)]
pub struct RectI {
    origin: Vector2I,
    lower_right: Vector2I,
}

impl RectI {
    /// Creates a rectangle from two corners, which are not reordered.
    #[inline]
    pub fn from_points(origin: Vector2I, lower_right: Vector2I) -> Self {
        RectI {
            origin,
            lower_right,
        }
    }

    /// Returns the smallest x coordinate.
    #[inline]
    pub fn min_x(self) -> i32 {
        self.origin.x
    }

    /// Returns the smallest y coordinate.
    #[inline]
    pub fn min_y(self) -> i32 {
        self.origin.y
    }

    /// Returns the largest x coordinate.
    #[inline]
    pub fn max_x(self) -> i32 {
        self.lower_right.x
    }

    /// Returns the largest y coordinate.
    #[inline]
    pub fn max_y(self) -> i32 {
        self.lower_right.y
    }

    /// Returns the first corner.
    #[inline]
    pub fn origin(self) -> Vector2I {
        self.origin
    }

    /// Returns the second corner.
    #[inline]
    pub fn lower_right(self) -> Vector2I {
        self.lower_right
    }
}

/// A line segment, which a cubic curve uses for its two control points.
#[derive(Debug, Default, Copy, Clone, PartialEq)]
pub struct LineSegment2F {
    from: Vector2F,
    to: Vector2F,
}

impl LineSegment2F {
    /// Creates a segment from its two end points.
    #[inline]
    pub fn new(from: Vector2F, to: Vector2F) -> Self {
        LineSegment2F { from, to }
    }

    /// Returns the first point.
    #[inline]
    pub fn from(self) -> Vector2F {
        self.from
    }

    /// Returns the second point.
    #[inline]
    pub fn to(self) -> Vector2F {
        self.to
    }

    /// Returns the x coordinate of the first point.
    #[inline]
    pub fn from_x(self) -> f32 {
        self.from.x
    }

    /// Returns the y coordinate of the first point.
    #[inline]
    pub fn from_y(self) -> f32 {
        self.from.y
    }

    /// Returns the x coordinate of the second point.
    #[inline]
    pub fn to_x(self) -> f32 {
        self.to.x
    }

    /// Returns the y coordinate of the second point.
    #[inline]
    pub fn to_y(self) -> f32 {
        self.to.y
    }
}

/// A 2 by 2 matrix in row-major order. The default is the identity.
#[derive(Debug, Copy, Clone, PartialEq)]
pub struct Matrix2x2F {
    /// The element in the first row and the first column.
    pub m11: f32,
    /// The element in the first row and the second column.
    pub m12: f32,
    /// The element in the second row and the first column.
    pub m21: f32,
    /// The element in the second row and the second column.
    pub m22: f32,
}

impl Default for Matrix2x2F {
    fn default() -> Self {
        Matrix2x2F::row_major(1.0, 0.0, 0.0, 1.0)
    }
}

impl Matrix2x2F {
    /// Creates a matrix from its elements in row-major order.
    #[inline]
    pub const fn row_major(m11: f32, m12: f32, m21: f32, m22: f32) -> Self {
        Matrix2x2F { m11, m12, m21, m22 }
    }

    /// Creates a matrix that scales by a number or by a vector.
    #[inline]
    pub fn from_scale<S: Into<Vector2F>>(scale: S) -> Self {
        let s = scale.into();
        Matrix2x2F::row_major(s.x(), 0.0, 0.0, s.y())
    }
}

impl Mul<Matrix2x2F> for Matrix2x2F {
    type Output = Matrix2x2F;

    /// Returns the matrix that first applies `rhs` and then `self`.
    #[inline]
    fn mul(self, rhs: Matrix2x2F) -> Matrix2x2F {
        Matrix2x2F::row_major(
            self.m11 * rhs.m11 + self.m12 * rhs.m21,
            self.m11 * rhs.m12 + self.m12 * rhs.m22,
            self.m21 * rhs.m11 + self.m22 * rhs.m21,
            self.m21 * rhs.m12 + self.m22 * rhs.m22,
        )
    }
}

impl Mul<Vector2F> for Matrix2x2F {
    type Output = Vector2F;

    #[inline]
    fn mul(self, v: Vector2F) -> Vector2F {
        Vector2F::new(
            self.m11 * v.x + self.m12 * v.y,
            self.m21 * v.x + self.m22 * v.y,
        )
    }
}

/// An affine transform that maps `p` to `matrix * p + vector`. The default is the identity.
#[derive(Debug, Copy, Clone, PartialEq)]
pub struct Transform2F {
    /// The matrix, which is applied first.
    pub matrix: Matrix2x2F,
    /// The translation, which is added after the matrix.
    pub vector: Vector2F,
}

impl Default for Transform2F {
    fn default() -> Self {
        Transform2F {
            matrix: Matrix2x2F::default(),
            vector: Vector2F::zero(),
        }
    }
}

impl Transform2F {
    /// Creates a transform from the matrix elements in row-major order and the translation.
    #[inline]
    pub const fn row_major(m11: f32, m12: f32, m21: f32, m22: f32, m31: f32, m32: f32) -> Self {
        Transform2F {
            matrix: Matrix2x2F::row_major(m11, m12, m21, m22),
            vector: Vector2F::new(m31, m32),
        }
    }
}

impl Mul<Vector2F> for Transform2F {
    type Output = Vector2F;

    /// Applies the transform to a point.
    #[inline]
    fn mul(self, v: Vector2F) -> Vector2F {
        self.matrix * v + self.vector
    }
}

impl Mul<Transform2F> for Transform2F {
    type Output = Transform2F;

    /// Returns the transform that first applies `rhs` and then `self`.
    #[inline]
    fn mul(self, rhs: Transform2F) -> Transform2F {
        Transform2F {
            matrix: self.matrix * rhs.matrix,
            vector: self * rhs.vector,
        }
    }
}

impl Mul<RectF> for Transform2F {
    type Output = RectF;

    /// Returns the smallest rectangle that contains the transformed corners.
    #[inline]
    fn mul(self, r: RectF) -> RectF {
        let p0 = self * Vector2F::new(r.min_x(), r.min_y());
        let p1 = self * Vector2F::new(r.max_x(), r.min_y());
        let p2 = self * Vector2F::new(r.min_x(), r.max_y());
        let p3 = self * Vector2F::new(r.max_x(), r.max_y());
        RectF::from_points(p0.min(p1).min(p2).min(p3), p0.max(p1).max(p2).max(p3))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn vector_arithmetic() {
        let a = Vector2F::new(1.0, 2.0);
        let b = Vector2F::new(3.0, 4.0);
        assert_eq!(a + b, Vector2F::new(4.0, 6.0));
        assert_eq!(b - a, Vector2F::new(2.0, 2.0));
        assert_eq!(a * b, Vector2F::new(3.0, 8.0));
        assert_eq!(b / a, Vector2F::new(3.0, 2.0));
        assert_eq!(a * 2.0, Vector2F::new(2.0, 4.0));
        assert_eq!(a.min(b), a);
        assert_eq!(a.max(b), b);
        assert_eq!(
            Vector2F::new(5.0, -1.0).clamp(a, b),
            Vector2F::new(3.0, 2.0)
        );
        let mut c = a;
        c += b;
        assert_eq!(c, Vector2F::new(4.0, 6.0));
    }

    #[test]
    fn vector_rounding_and_conversion() {
        let v = vec2f(2.5, -3.5);
        assert_eq!(v.round(), vec2f(2.0, -4.0));
        assert_eq!(v.to_i32(), vec2i(2, -4));
        assert_eq!(vec2f(1.4, -1.6).round(), vec2f(1.0, -2.0));
        assert_eq!(vec2f(1.4, -1.6).to_i32(), vec2i(1, -2));
        assert_eq!(
            vec2f(0.0, 10.0).lerp(vec2f(10.0, 20.0), 0.25),
            vec2f(2.5, 12.5)
        );
        assert_eq!(Vector2F::from(3.0), vec2f(3.0, 3.0));
        assert_eq!(vec2i(1, 5).min(vec2i(3, 2)), vec2i(1, 2));
        assert_eq!(vec2i(1, 5).max(vec2i(3, 2)), vec2i(3, 5));
    }

    #[test]
    fn rect_round_out_and_union() {
        let r = RectF::from_points(vec2f(0.5, 1.2), vec2f(2.7, 3.1));
        let r2 = r.round_out();
        assert_eq!(r2.min_x(), 0.0);
        assert_eq!(r2.min_y(), 1.0);
        assert_eq!(r2.max_x(), 3.0);
        assert_eq!(r2.max_y(), 4.0);

        let u = r.union_point(vec2f(-1.0, 5.0));
        assert_eq!(u.min_x(), -1.0);
        assert_eq!(u.max_y(), 5.0);

        let other = RectF::from_points(vec2f(2.0, 0.0), vec2f(4.0, 1.5));
        let u2 = r.union_rect(other);
        assert_eq!(u2.min_x(), 0.5);
        assert_eq!(u2.min_y(), 0.0);
        assert_eq!(u2.max_x(), 4.0);
        assert_eq!(u2.max_y(), 3.1);
    }

    #[test]
    fn rect_contains_point_and_translate() {
        let r = RectF::from_points(vec2f(0.0, 0.0), vec2f(10.0, 10.0));
        assert!(r.contains_point(vec2f(5.0, 5.0)));
        // The edges are part of the rectangle.
        assert!(r.contains_point(vec2f(10.0, 5.0)));
        assert!(r.contains_point(vec2f(0.0, 0.0)));
        assert!(!r.contains_point(vec2f(10.5, 5.0)));
        assert!(!r.contains_point(vec2f(5.0, -0.5)));

        let t = r + vec2f(2.0, 3.0);
        assert_eq!(t.min_x(), 2.0);
        assert_eq!(t.max_y(), 13.0);
        assert_eq!((t.width(), t.height()), (10.0, 10.0));
        assert_eq!((t.origin_x(), t.origin_y()), (2.0, 3.0));
    }

    #[test]
    fn rect_is_not_normalized() {
        let r = RectF::from_points(vec2f(5.0, 5.0), vec2f(1.0, 2.0));
        assert_eq!((r.min_x(), r.max_x()), (5.0, 1.0));
        assert_eq!((r.width(), r.height()), (-4.0, -3.0));
        let i = RectF::from_points(vec2f(1.9, -1.9), vec2f(3.9, 0.5)).to_i32();
        assert_eq!((i.origin(), i.lower_right()), (vec2i(2, -2), vec2i(4, 0)));
        assert_eq!((i.min_x(), i.min_y(), i.max_x(), i.max_y()), (2, -2, 4, 0));
    }

    #[test]
    fn line_segment_accessors() {
        let s = LineSegment2F::new(vec2f(1.0, 2.0), vec2f(3.0, 4.0));
        assert_eq!((s.from(), s.to()), (vec2f(1.0, 2.0), vec2f(3.0, 4.0)));
        assert_eq!(
            (s.from_x(), s.from_y(), s.to_x(), s.to_y()),
            (1.0, 2.0, 3.0, 4.0)
        );
    }

    #[test]
    fn transform_applies_matrix_then_translation() {
        // Pure translation
        let t = Transform2F::row_major(1.0, 0.0, 0.0, 1.0, 5.0, 7.0);
        assert_eq!(t * vec2f(2.0, 3.0), vec2f(7.0, 10.0));

        // Pure scale
        let s = Transform2F {
            matrix: Matrix2x2F::from_scale(vec2f(2.0, 3.0)),
            vector: Vector2F::zero(),
        };
        assert_eq!(s * vec2f(4.0, 5.0), vec2f(8.0, 15.0));

        // Scale then translate
        let st = Transform2F {
            matrix: Matrix2x2F::from_scale(vec2f(2.0, 3.0)),
            vector: vec2f(1.0, 1.0),
        };
        assert_eq!(st * vec2f(4.0, 5.0), vec2f(9.0, 16.0));

        // A rotation by 90 degrees maps (x, y) to (-y, x).
        let r = Transform2F::row_major(0.0, -1.0, 1.0, 0.0, 0.0, 0.0);
        assert_eq!(r * vec2f(1.0, 0.0), vec2f(0.0, 1.0));
    }

    #[test]
    fn default_transform_does_not_change_a_point() {
        assert_eq!(Transform2F::default() * vec2f(3.0, -4.0), vec2f(3.0, -4.0));
        assert_eq!(Matrix2x2F::default(), Matrix2x2F::from_scale(1.0));
    }

    #[test]
    fn product_of_transforms_applies_the_right_one_first() {
        let scale = Transform2F {
            matrix: Matrix2x2F::from_scale(2.0),
            vector: vec2f(1.0, 0.0),
        };
        let shift = Transform2F::row_major(1.0, 0.0, 0.0, 1.0, 10.0, 20.0);
        let point = vec2f(3.0, 4.0);

        assert_eq!((scale * shift) * point, vec2f(27.0, 48.0));
        assert_eq!((scale * shift) * point, scale * (shift * point));
        assert_eq!((shift * scale) * point, vec2f(17.0, 28.0));
        assert_eq!(Transform2F::default() * scale, scale);
        assert_eq!(scale * Transform2F::default(), scale);
    }

    #[test]
    fn transform_of_rect_is_aabb_of_corners() {
        // A rotation by 90 degrees around the origin
        let rot = Transform2F::row_major(0.0, -1.0, 1.0, 0.0, 0.0, 0.0);
        let r = RectF::from_points(vec2f(1.0, 2.0), vec2f(3.0, 4.0));
        let out = rot * r;
        assert_eq!(out.min_x(), -4.0);
        assert_eq!(out.min_y(), 1.0);
        assert_eq!(out.max_x(), -2.0);
        assert_eq!(out.max_y(), 3.0);
    }

    #[test]
    fn matrix_from_scalar_or_vector_scale() {
        let a = Matrix2x2F::from_scale(2.0);
        assert_eq!(a, Matrix2x2F::row_major(2.0, 0.0, 0.0, 2.0));
        let b = Matrix2x2F::from_scale(vec2f(2.0, 3.0));
        assert_eq!(b, Matrix2x2F::row_major(2.0, 0.0, 0.0, 3.0));
        assert_eq!(a * b, Matrix2x2F::row_major(4.0, 0.0, 0.0, 6.0));
        assert_eq!(b * vec2f(1.0, 1.0), vec2f(2.0, 3.0));
    }
}
