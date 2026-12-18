/// An interval representing the possible range of an integer value.
///
/// Used by the array bounds checker for abstract interpretation.
/// The interval `[min, max]` represents all integers `x` where `min <= x <= max`.
#[derive(Copy, Clone, Debug, PartialEq, Eq, Hash)]
pub struct IndexInterval {
    pub min: i64,
    pub max: i64,
    /// True if the value is known to be non-zero.
    pub non_zero: bool,
}

impl std::ops::Add<IndexInterval> for IndexInterval {
    type Output = IndexInterval;

    fn add(self, rhs: IndexInterval) -> IndexInterval {
        // Check for overflow in min calculation
        let min = if let Some(result) = self.min.checked_add(rhs.min) {
            result
        } else {
            // Overflow occurred, return saturated value
            if self.min > 0 && rhs.min > 0 {
                i64::MAX
            } else {
                i64::MIN
            }
        };

        // Check for overflow in max calculation
        let max = if let Some(result) = self.max.checked_add(rhs.max) {
            result
        } else {
            // Overflow occurred, return saturated value
            if self.max > 0 && rhs.max > 0 {
                i64::MAX
            } else {
                i64::MIN
            }
        };

        IndexInterval {
            min,
            max,
            non_zero: min > 0 || max < 0,
        }
    }
}

impl std::ops::Sub<IndexInterval> for IndexInterval {
    type Output = IndexInterval;

    fn sub(self, rhs: IndexInterval) -> IndexInterval {
        // For subtraction: [a, b] - [c, d] = [a - d, b - c]
        // The minimum result is self.min - rhs.max
        // The maximum result is self.max - rhs.min
        let min = if let Some(result) = self.min.checked_sub(rhs.max) {
            result
        } else {
            // Overflow occurred, return saturated value
            if self.min < 0 && rhs.max > 0 {
                i64::MIN
            } else {
                i64::MAX
            }
        };

        let max = if let Some(result) = self.max.checked_sub(rhs.min) {
            result
        } else {
            // Overflow occurred, return saturated value
            if self.max > 0 && rhs.min < 0 {
                i64::MAX
            } else {
                i64::MIN
            }
        };

        IndexInterval {
            min,
            max,
            non_zero: min > 0 || max < 0,
        }
    }
}

impl std::ops::Mul<IndexInterval> for IndexInterval {
    type Output = IndexInterval;

    fn mul(self, rhs: IndexInterval) -> IndexInterval {
        // For multiplication: [a, b] * [c, d]
        // We need to consider all four products and take min/max
        // because signs matter: e.g., [-2, 3] * [1, 4] = [-8, 12]
        let products = [
            self.min.saturating_mul(rhs.min),
            self.min.saturating_mul(rhs.max),
            self.max.saturating_mul(rhs.min),
            self.max.saturating_mul(rhs.max),
        ];

        let min = *products.iter().min().unwrap();
        let max = *products.iter().max().unwrap();
        IndexInterval {
            min,
            max,
            non_zero: min > 0 || max < 0,
        }
    }
}

impl IndexInterval {
    /// The interval `[min, max]`, non-zero when it excludes zero.
    pub fn new(min: i64, max: i64) -> IndexInterval {
        IndexInterval {
            min,
            max,
            non_zero: min > 0 || max < 0,
        }
    }

    /// Returns true if this interval provably excludes zero.
    pub fn excludes_zero(&self) -> bool {
        self.non_zero || self.min > 0 || self.max < 0
    }

    /// Intersects with `[lo, hi]`, the values the expression's type can
    /// hold. Doing this before arithmetic keeps an unknown bound from
    /// reaching the result just because the i64 interval can't say that an
    /// i32 is at least `i32::MIN`.
    pub fn clamp_to(self, lo: i64, hi: i64) -> IndexInterval {
        let min = self.min.max(lo);
        let max = self.max.min(hi);
        if min > max {
            // Contradictory facts: the code is unreachable, so any interval
            // is sound. Use the full range rather than an empty one.
            return IndexInterval::new(lo, hi);
        }
        IndexInterval {
            min,
            max,
            non_zero: self.non_zero || min > 0 || max < 0,
        }
    }

    /// The result of an integer operation whose exact (unwrapped) value lies
    /// in `self`, for a type holding `[lo, hi]`. Integer arithmetic wraps to
    /// the type's width, so a result that can leave `[lo, hi]` can be any
    /// value of the type: widen it to the full range.
    ///
    /// The wrapped value is still non-zero if no exact value is a multiple
    /// of the type's modulus, so `x + 1` with `x >= 0` can still be a
    /// divisor even though `i32::MAX + 1` wraps.
    pub fn wrap_to(self, lo: i64, hi: i64) -> IndexInterval {
        if self.min >= lo && self.max <= hi {
            return self;
        }
        let modulus = hi - lo + 1;
        // A bound this far out may have saturated, so it can't be trusted to
        // say which multiples of the modulus the exact values miss.
        let saturated = self.min <= i64::MIN / 2 || self.max >= i64::MAX / 2;
        let non_zero = !saturated && {
            let first_multiple = self.min.div_euclid(modulus) * modulus;
            let first_multiple = if first_multiple < self.min {
                first_multiple + modulus
            } else {
                first_multiple
            };
            first_multiple > self.max
        };
        IndexInterval {
            min: lo,
            max: hi,
            non_zero,
        }
    }

    /// Truncating division `self / rhs`, for a divisor that excludes zero.
    ///
    /// The quotient is monotonic in each operand while the divisor keeps its
    /// sign, so its extremes are at the corners. A divisor interval that
    /// spans zero (known non-zero from `d != 0`) is split into its negative
    /// and positive parts, since `x / -1` and `x / 1` lie inside it and
    /// aren't corners.
    pub fn div(self, rhs: IndexInterval) -> IndexInterval {
        let mut parts = Vec::new();
        if rhs.min <= -1 {
            parts.push((rhs.min, rhs.max.min(-1)));
        }
        if rhs.max >= 1 {
            parts.push((rhs.min.max(1), rhs.max));
        }
        let mut min = i64::MAX;
        let mut max = i64::MIN;
        for (d_lo, d_hi) in parts {
            for n in [self.min, self.max] {
                for d in [d_lo, d_hi] {
                    match n.checked_div(d) {
                        Some(q) => {
                            min = min.min(q);
                            max = max.max(q);
                        }
                        None => return IndexInterval::default(),
                    }
                }
            }
        }
        if min > max {
            // No divisor value is possible (e.g. `[0, 0]` known non-zero).
            return IndexInterval::default();
        }
        IndexInterval::new(min, max)
    }

    /// Truncating remainder `self % rhs`, for a divisor that excludes zero.
    ///
    /// The result takes the dividend's sign and is smaller in magnitude than
    /// both the dividend and the divisor.
    pub fn rem(self, rhs: IndexInterval) -> IndexInterval {
        let (Some(a), Some(b)) = (rhs.min.checked_abs(), rhs.max.checked_abs()) else {
            return IndexInterval::default();
        };
        let bound = a.max(b) - 1;
        let min = if self.min >= 0 {
            0
        } else {
            self.min.max(-bound)
        };
        let max = if self.max <= 0 {
            0
        } else {
            self.max.min(bound)
        };
        IndexInterval {
            min,
            max,
            non_zero: false,
        }
    }
}

impl Default for IndexInterval {
    fn default() -> IndexInterval {
        IndexInterval {
            min: i64::MIN,
            max: i64::MAX,
            non_zero: false,
        }
    }
}

/// Encloses two index intervals, returning the smallest interval that contains both.
pub fn enclose(a: IndexInterval, b: IndexInterval) -> IndexInterval {
    IndexInterval {
        min: a.min.min(b.min),
        max: a.max.max(b.max),
        non_zero: a.non_zero && b.non_zero,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_index_interval_add() {
        let a = IndexInterval {
            min: 0,
            max: 10,
            non_zero: false,
        };
        let b = IndexInterval {
            min: 5,
            max: 15,
            non_zero: false,
        };
        let c = a + b;
        assert_eq!(c.min, 5);
        assert_eq!(c.max, 25);

        let d = IndexInterval::default();
        let e = a + d;
        assert_eq!(e.min, i64::MIN);
        assert_eq!(e.max, i64::MAX);
    }

    #[test]
    fn test_index_interval_sub() {
        // [0, 10] - [5, 15] = [0 - 15, 10 - 5] = [-15, 5]
        let a = IndexInterval {
            min: 0,
            max: 10,
            non_zero: false,
        };
        let b = IndexInterval {
            min: 5,
            max: 15,
            non_zero: false,
        };
        let c = a - b;
        assert_eq!(c.min, -15);
        assert_eq!(c.max, 5);

        // [10, 20] - [2, 3] = [10 - 3, 20 - 2] = [7, 18]
        let d = IndexInterval {
            min: 10,
            max: 20,
            non_zero: false,
        };
        let e = IndexInterval {
            min: 2,
            max: 3,
            non_zero: false,
        };
        let f = d - e;
        assert_eq!(f.min, 7);
        assert_eq!(f.max, 18);
    }

    #[test]
    fn test_index_interval_mul() {
        // [2, 3] * [4, 5] = [8, 15]
        let a = IndexInterval {
            min: 2,
            max: 3,
            non_zero: false,
        };
        let b = IndexInterval {
            min: 4,
            max: 5,
            non_zero: false,
        };
        let c = a * b;
        assert_eq!(c.min, 8);
        assert_eq!(c.max, 15);

        // [-2, 3] * [1, 4] = [-8, 12]
        let d = IndexInterval {
            min: -2,
            max: 3,
            non_zero: false,
        };
        let e = IndexInterval {
            min: 1,
            max: 4,
            non_zero: false,
        };
        let f = d * e;
        assert_eq!(f.min, -8);
        assert_eq!(f.max, 12);

        // [-3, -1] * [-2, 4] = [-12, 6]
        let g = IndexInterval {
            min: -3,
            max: -1,
            non_zero: false,
        };
        let h = IndexInterval {
            min: -2,
            max: 4,
            non_zero: false,
        };
        let i = g * h;
        assert_eq!(i.min, -12);
        assert_eq!(i.max, 6);
    }

    const I32: (i64, i64) = (i32::MIN as i64, i32::MAX as i64);

    #[test]
    fn test_wrap_to() {
        // In range: unchanged.
        let a = IndexInterval::new(-5, 5);
        assert_eq!(a.wrap_to(I32.0, I32.1), a);

        // Out of range: the full i32 range.
        let b = IndexInterval::new(-2147483657, -2147483648).wrap_to(I32.0, I32.1);
        assert_eq!((b.min, b.max), I32);

        // [1, i32::MAX + 1] wraps but never to 0.
        let c = IndexInterval::new(1, i32::MAX as i64 + 1).wrap_to(I32.0, I32.1);
        assert_eq!((c.min, c.max), I32);
        assert!(c.non_zero);

        // [1, 2^32] includes 2^32, which wraps to 0.
        let d = IndexInterval::new(1, 1 << 32).wrap_to(I32.0, I32.1);
        assert!(!d.non_zero);

        // A saturated bound says nothing about which values are hit.
        let e = IndexInterval::new(i64::MAX, i64::MAX).wrap_to(0, u32::MAX as i64);
        assert!(!e.non_zero);
    }

    #[test]
    fn test_clamp_to() {
        let a = IndexInterval::default().clamp_to(I32.0, I32.1);
        assert_eq!((a.min, a.max), I32);
        let b = IndexInterval::new(-3, 100).clamp_to(0, 255);
        assert_eq!((b.min, b.max), (0, 100));
    }

    #[test]
    fn test_div() {
        let n = IndexInterval::new(0, 100);
        let q = n.div(IndexInterval::new(3, 10));
        assert_eq!((q.min, q.max), (0, 33));

        // [-3, 2] known non-zero contains -1 and 1.
        let d = IndexInterval {
            min: -3,
            max: 2,
            non_zero: true,
        };
        let q = IndexInterval::new(6, 6).div(d);
        assert_eq!((q.min, q.max), (-6, 6));

        // i32::MIN / -1 is exact here; the caller's wrap_to widens it.
        let q = IndexInterval::new(I32.0, I32.0).div(IndexInterval::new(-1, -1));
        assert_eq!((q.min, q.max), (1 << 31, 1 << 31));
    }

    #[test]
    fn test_rem() {
        // [0, 5] % 100 is [0, 5], not the quotient range [0, 0].
        let r = IndexInterval::new(0, 5).rem(IndexInterval::new(100, 100));
        assert_eq!((r.min, r.max), (0, 5));

        let r = IndexInterval::new(0, 1000).rem(IndexInterval::new(10, 10));
        assert_eq!((r.min, r.max), (0, 9));

        // The sign follows the dividend, the magnitude is below |divisor|.
        let r = IndexInterval::new(-1000, 3).rem(IndexInterval::new(-10, -7));
        assert_eq!((r.min, r.max), (-9, 3));
    }

    #[test]
    fn test_enclose() {
        let a = IndexInterval {
            min: 0,
            max: 10,
            non_zero: false,
        };
        let b = IndexInterval {
            min: 5,
            max: 15,
            non_zero: false,
        };
        let c = enclose(a, b);
        assert_eq!(c.min, 0);
        assert_eq!(c.max, 15);
    }
}
