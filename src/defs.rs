use crate::*;
use internment::Intern;

use std::fmt;
use std::hash::Hash;
use std::ops::Deref;

#[derive(Clone, Copy, Hash, Eq, PartialEq, Debug)]
pub enum IntLiteralSuffix {
    I32,
    U32,
}

impl fmt::Display for IntLiteralSuffix {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            IntLiteralSuffix::I32 => write!(f, "i32"),
            IntLiteralSuffix::U32 => write!(f, "u32"),
        }
    }
}

#[derive(Clone, Copy, Hash, Eq, PartialEq, Debug)]
pub enum FloatLiteralSuffix {
    F32,
    F64,
}

impl fmt::Display for FloatLiteralSuffix {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            FloatLiteralSuffix::F32 => write!(f, "f32"),
            FloatLiteralSuffix::F64 => write!(f, "f64"),
        }
    }
}

/// An interned string.
#[derive(Clone, Copy, Hash, Eq, PartialEq, Ord, PartialOrd)]
pub struct Name(Intern<String>);

impl Name {
    pub fn new(s: String) -> Self {
        Self(Intern::new(s))
    }

    pub fn str(s: &str) -> Self {
        Self(Intern::new(s.into()))
    }
}

impl Deref for Name {
    type Target = String;

    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

impl fmt::Debug for Name {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{:?}", *self.0)
    }
}

impl fmt::Display for Name {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", *self.0)
    }
}

/// Source code location.
///
/// Should this be a span instead?
#[derive(Clone, Copy, Hash, Eq, PartialEq, Debug)]
pub struct Loc {
    pub file: Name,
    pub line: u32,
    pub col: u32,
}

pub fn test_loc() -> Loc {
    Loc {
        file: Name::new("".into()),
        line: 0,
        col: 0,
    }
}

/// Prints an error message with source context showing the exact location.
///
/// Output format:
/// ```text
/// ❌ file.lyte:10:5: error message
///     source line content
///     ^
/// ```
/// Formats an error message as `file:line:col: message`.
pub fn format_error(loc: Loc, message: &str) -> String {
    format!("{}:{}:{}: {}", loc.file, loc.line, loc.col, message)
}

pub fn print_error_with_context(loc: Loc, message: &str) {
    println!("❌ {}:{}:{}: {}", loc.file, loc.line, loc.col, message);

    // Try to read the source file and display the relevant line
    if let Ok(contents) = std::fs::read_to_string(&*loc.file) {
        if let Some(line) = contents.lines().nth(loc.line as usize - 1) {
            println!("    {}", line);
            // Print caret at the right column (col is 1-indexed)
            let spaces = " ".repeat(loc.col as usize - 1 + 4); // +4 for the leading indent
            println!("{}^", spaces);
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, Hash)]
pub enum Unop {
    Neg,
    Not,
    /// Bitwise complement: `~x`.
    BitNot,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, Hash)]
pub enum Binop {
    Assign,
    Plus,
    Minus,
    Mult,
    Div,
    Mod,
    Pow,
    Equal,
    NotEqual,
    Less,
    Greater,
    Leq,
    Geq,
    And,
    Or,
    /// Bitwise and: `a & b`.
    BitAnd,
    /// Bitwise or: `a | b`.
    BitOr,
    /// Bitwise exclusive or: `a ~ b` (`^` is power).
    BitXor,
    /// Shift left: `a << b`.
    Shl,
    /// Shift right: `a >> b` (arithmetic for i32, logical for u32).
    Shr,
}

impl Binop {
    pub fn equality(self) -> bool {
        self == Binop::Equal || self == Binop::NotEqual
    }

    pub fn relational(self) -> bool {
        self == Binop::Less || self == Binop::Greater || self == Binop::Leq || self == Binop::Geq
    }

    pub fn arithmetic(self) -> bool {
        self == Binop::Plus
            || self == Binop::Minus
            || self == Binop::Mult
            || self == Binop::Div
            || self == Binop::Mod
    }

    /// Bitwise operators, shifts included. Integer-only built-ins, but
    /// overloadable for named types like the arithmetic operators.
    pub fn bitwise(self) -> bool {
        self == Binop::BitAnd
            || self == Binop::BitOr
            || self == Binop::BitXor
            || self == Binop::Shl
            || self == Binop::Shr
    }

    pub fn shift(self) -> bool {
        self == Binop::Shl || self == Binop::Shr
    }

    pub fn overload_name(self) -> &'static str {
        match self {
            Binop::Plus => "__add",
            Binop::Minus => "__sub",
            Binop::Mult => "__mul",
            Binop::Div => "__div",
            Binop::Mod => "__mod",
            Binop::BitAnd => "__and",
            Binop::BitOr => "__or",
            Binop::BitXor => "__xor",
            Binop::Shl => "__shl",
            Binop::Shr => "__shr",
            _ => panic!(),
        }
    }
}

/// Index of an expression in an ExprArena.
pub type ExprID = usize;

#[derive(Clone, Debug, Eq, PartialEq, Hash)]
pub struct ParseError {
    pub location: Loc,
    pub message: String,
}

#[derive(Debug, Eq, PartialEq, Hash, Clone)]
pub struct ExprArena {
    pub exprs: Vec<Expr>,
    pub locs: Vec<Loc>,
}

impl ExprArena {
    pub fn new() -> Self {
        Self {
            exprs: vec![],
            locs: vec![],
        }
    }

    /// Appends an expression and returns an ID for that expression.
    pub fn add(&mut self, expr: Expr, loc: Loc) -> ExprID {
        let id = self.exprs.len();
        self.exprs.push(expr);
        self.locs.push(loc);
        id
    }
}

impl ExprArena {
    /// Whether `expr` can be evaluated where the program wouldn't evaluate
    /// it, with no observable difference: it can't trap, access memory out
    /// of bounds, have side effects or (in LLVM) produce poison. It reads
    /// variables and fields, compares, and does wrapping `+ - *`, float `/`
    /// and logic. `types` are the solved types of the arena's expressions.
    ///
    /// Backends evaluate the right operand of `&&` and `||` eagerly, without
    /// a branch, only when it's speculatable: `a && b` must not evaluate `b`
    /// when `a` is false, and the safety checker relies on that.
    pub fn is_speculatable(&self, types: &[TypeID], expr: ExprID) -> bool {
        let is_float = |id: ExprID| {
            types
                .get(id)
                .is_some_and(|t| matches!(**t, Type::Float32 | Type::Float64))
        };
        match &self.exprs[expr] {
            Expr::Id(_) | Expr::Int(..) | Expr::Real(..) | Expr::True | Expr::False => true,
            Expr::Field(base, _) => self.is_speculatable(types, *base),
            Expr::Unop(Unop::Neg | Unop::Not | Unop::BitNot, arg) => {
                self.is_speculatable(types, *arg)
            }
            Expr::Binop(op, lhs, rhs) => {
                let op_ok = match op {
                    Binop::Plus
                    | Binop::Minus
                    | Binop::Mult
                    | Binop::Equal
                    | Binop::NotEqual
                    | Binop::Less
                    | Binop::Greater
                    | Binop::Leq
                    | Binop::Geq
                    | Binop::And
                    | Binop::Or
                    | Binop::BitAnd
                    | Binop::BitOr
                    | Binop::BitXor => true,
                    Binop::Div => is_float(expr),
                    // Assignment has effects, integer `/` and `%` can trap,
                    // and an oversized shift is poison in LLVM.
                    Binop::Assign | Binop::Mod | Binop::Pow | Binop::Shl | Binop::Shr => false,
                };
                op_ok && self.is_speculatable(types, *lhs) && self.is_speculatable(types, *rhs)
            }
            _ => false,
        }
    }
}

impl Default for ExprArena {
    fn default() -> Self {
        Self::new()
    }
}
