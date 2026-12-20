//! Soundness oracle for the safety checker.
//!
//! If the safety checker accepts a program, running it must never index out
//! of bounds or divide an integer by zero. This target generates programs
//! full of exactly those risks: indices computed from loop variables,
//! arithmetic and globals, division by variables, guards built from `&&`,
//! `||` and `!`, mutation inside loops and guarded blocks, calls that write
//! globals or reference arguments, and helpers with `require` clauses. Most
//! guards are right; some are subtly wrong (`<=` for `<`, a dropped
//! conjunct, the wrong array's length, a mutation between guard and access).
//!
//! Programs the checker rejects are expected and are not findings. Programs
//! it accepts are compiled for the VM in checked mode
//! (`Compiler::compile_vm_checked`), which traps on every out-of-bounds index
//! and integer division by zero, and run: `init` once, then `process` a few
//! times with the host global `frames` set anywhere in its assumed range.
//! Any checked-mode trap is a soundness bug in the checker.
//!
//! Every program, accepted or not, is also compiled with dynamic checks and
//! `--verify-proofs` (`run_verified`): there a failed check the checker
//! proved can't fail is a soundness bug too. That covers the proofs dynamic
//! checks use to drop checks, in rejected programs as well.
//!
//! Set `LYTE_SOUNDNESS_STATS=1` to print, every 1000 programs, how many the
//! checker accepted, and how many it rejected that ran without a checked
//! trap anyway: a rough measure of how conservative it is.
//! Set `LYTE_SOUNDNESS_DUMP=1` to print every generated program.
#![no_main]
use libfuzzer_sys::fuzz_target;
use std::cell::Cell;
use std::sync::atomic::{AtomicU64, Ordering};

/// Largest value the host may write to `frames`.
const MAX_FRAMES: i32 = 8;

/// How many times the cancel callback (called every
/// `lyte::CANCEL_CHECK_INTERVAL` backward jumps) lets a run continue.
const CANCEL_POLLS: u32 = 8;

/// How many times the host calls `process` after `init`.
const PROCESS_CALLS: usize = 3;

/// An array the generated code can index.
#[derive(Clone)]
struct Arr {
    name: String,
    /// Static length; `None` for a slice.
    len: Option<usize>,
}

/// An integer variable the generated code can read.
#[derive(Clone)]
struct Int {
    name: String,
    /// Can be assigned (and passed by reference).
    mutable: bool,
}

#[derive(Clone, Default)]
struct Scope {
    ints: Vec<Int>,
    arrays: Vec<Arr>,
}

/// A helper `name(s: [i32], i: i32, d: i32) -> i32` with `require` clauses.
struct Helper {
    name: String,
}

/// Byte-driven program generator.
struct Gen<'a> {
    data: &'a [u8],
    pos: usize,
    /// Past the input's end, bytes come from this xorshift state, seeded
    /// from the input, so short inputs still make varied programs.
    rng: u64,
    /// Counter for unique local names within the program.
    next_local: usize,
    helpers: Vec<Helper>,
    /// Whether `set(x: &i32, v: i32)` and `bump()` are declared.
    has_setter: bool,
    has_bump: bool,
    /// Statements left in the program's budget, to keep programs small.
    budget: usize,
    /// How many loops enclose the statement being generated.
    loop_depth: usize,
}

impl<'a> Gen<'a> {
    fn new(data: &'a [u8]) -> Self {
        let rng = data.iter().fold(0x9e37_79b9_7f4a_7c15u64, |h, &b| {
            (h ^ b as u64).wrapping_mul(0x0100_0000_01b3)
        });
        Self {
            data,
            pos: 0,
            rng: rng | 1,
            next_local: 0,
            helpers: Vec::new(),
            has_setter: false,
            has_bump: false,
            budget: 12,
            loop_depth: 0,
        }
    }

    fn next(&mut self) -> u8 {
        if self.pos >= self.data.len() {
            self.rng ^= self.rng << 13;
            self.rng ^= self.rng >> 7;
            self.rng ^= self.rng << 17;
            (self.rng >> 32) as u8
        } else {
            let b = self.data[self.pos];
            self.pos += 1;
            b
        }
    }

    /// A number in `0..n`.
    fn below(&mut self, n: usize) -> usize {
        self.next() as usize % n
    }

    /// True with probability about `num / den`.
    fn chance(&mut self, num: u8, den: u8) -> bool {
        self.next() % den < num
    }

    /// Whether to make this risky spot a near miss: a guard, bound or index
    /// that may let an access go out of range. Rare, because one unproved
    /// spot gets the whole program rejected, and only accepted programs
    /// test the checker.
    fn risky(&mut self) -> bool {
        self.chance(1, 12)
    }

    fn pick<'b, T>(&mut self, items: &'b [T]) -> &'b T {
        let i = self.below(items.len());
        &items[i]
    }

    fn fresh(&mut self, prefix: &str) -> String {
        self.next_local += 1;
        format!("{}{}", prefix, self.next_local)
    }

    fn int_lit(&mut self) -> String {
        // Mostly small values near array lengths, sometimes negative.
        let v = (self.next() % 14) as i32 - 3;
        if v < 0 {
            format!("(0 - {})", -v)
        } else {
            v.to_string()
        }
    }

    // ------------------------------------------------------------------
    // Program
    // ------------------------------------------------------------------

    fn gen_program(&mut self) -> String {
        let mut out = String::new();
        out.push_str("var frames: i32\n");
        out.push_str(&format!(
            "assume frames >= 0 && frames <= {}\n",
            MAX_FRAMES
        ));
        let n_globals = 1 + self.below(3);
        let globals: Vec<Int> = (0..n_globals)
            .map(|k| Int {
                name: format!("g{}", k),
                mutable: true,
            })
            .collect();
        for g in &globals {
            out.push_str(&format!("var {}: i32\n", g.name));
        }
        let buf_len = 2 + self.below(7);
        out.push_str(&format!("var buf: [i32; {}]\n\n", buf_len));

        let mut global_scope = Scope {
            ints: globals.clone(),
            arrays: vec![Arr {
                name: "buf".into(),
                len: Some(buf_len),
            }],
        };
        global_scope.ints.push(Int {
            name: "frames".into(),
            mutable: false,
        });

        // set(x: &i32, v: i32): a call that writes a reference argument.
        if self.chance(1, 2) {
            out.push_str("set(x: &i32, v: i32) {\n    x = v\n}\n\n");
            self.has_setter = true;
        }

        // bump(): a call that writes a global.
        if self.chance(1, 2) {
            let g = self.pick(&globals).name.clone();
            let body = match self.below(4) {
                0 => format!("{g} = {g} + 1"),
                1 => format!("{g} = {g} - 1"),
                2 => format!("{g} = 0"),
                _ => format!("{g} = {g} * 2"),
            };
            out.push_str(&format!("bump() {{\n    {}\n}}\n\n", body));
            self.has_bump = true;
        }

        // Helpers with require clauses. Each may call the ones before it.
        let n_helpers = self.below(3);
        for k in 0..n_helpers {
            let name = format!("h{}", k);
            out.push_str(&self.gen_helper(&name, &global_scope));
            self.helpers.push(Helper { name });
        }

        out.push_str("init {\n");
        let n = 2 + self.below(3);
        let init_body = self.gen_block(1, &global_scope, n, 2);
        out.push_str(&init_body);
        out.push_str("}\n\n");

        out.push_str("process {\n");
        let n = 2 + self.below(5);
        let body = self.gen_block(1, &global_scope, n, 3);
        out.push_str(&body);
        out.push_str("}\n");
        out
    }

    fn gen_helper(&mut self, name: &str, globals: &Scope) -> String {
        let mut out = format!("{}(s: [i32], i: i32, d: i32) -> i32\n", name);
        // Usually the clauses a body indexing s[i] and dividing by d needs;
        // sometimes weaker ones.
        // The divisor clause is `d >= 1` unless risky: the checker can't
        // yet prove `d != 0` or `d > 0` at a call site, even for `3`.
        let clauses: Vec<&str> = if self.risky() {
            match self.below(6) {
                0 => vec![],
                1 => vec!["i >= 0"],
                2 => vec!["i < s.len"],
                3 => vec!["i >= 0", "i <= s.len", "d >= 1"],
                4 => vec!["i >= 0", "i < s.len", "d != 0"],
                _ => vec!["i >= 1", "i < s.len", "d >= 0"],
            }
        } else {
            match self.below(3) {
                0 => vec!["i >= 0 && i < s.len", "d >= 1"],
                1 => vec!["i >= 1", "i < s.len", "d >= 1"],
                _ => vec!["i >= 0", "i < s.len", "d >= 1"],
            }
        };
        for c in &clauses {
            out.push_str(&format!("require {}\n", c));
        }
        out.push_str("{\n");
        let mut scope = globals.clone();
        scope.ints.push(Int {
            name: "i".into(),
            mutable: false,
        });
        scope.ints.push(Int {
            name: "d".into(),
            mutable: false,
        });
        scope.arrays.push(Arr {
            name: "s".into(),
            len: None,
        });
        // Favor the direct uses the clauses are for.
        if self.chance(2, 3) {
            out.push_str("    s[i] = s[i] + 1\n");
        }
        let n = 1 + self.below(3);
        let body = self.gen_block(1, &scope, n, 2);
        out.push_str(&body);
        let ret = match self.below(4) {
            0 => "s[i] / d".to_string(),
            1 => "s[i] % d".to_string(),
            2 => "i".to_string(),
            _ => self.gen_int(&scope, 2),
        };
        out.push_str(&format!("    {}\n}}\n\n", ret));
        out
    }

    // ------------------------------------------------------------------
    // Statements
    // ------------------------------------------------------------------

    fn indent(level: usize) -> String {
        "    ".repeat(level)
    }

    /// `n` statements at `level`, in a scope that starts as `scope`.
    fn gen_block(&mut self, level: usize, scope: &Scope, n: usize, depth: u8) -> String {
        let mut scope = scope.clone();
        let mut out = String::new();
        for _ in 0..n {
            if self.budget == 0 {
                break;
            }
            self.budget -= 1;
            out.push_str(&self.gen_stmt(level, &mut scope, depth));
        }
        out
    }

    fn gen_stmt(&mut self, level: usize, scope: &mut Scope, depth: u8) -> String {
        let ind = Self::indent(level);
        let choice = if depth == 0 { self.below(5) } else { self.below(14) };
        match choice {
            // New local int.
            0 => {
                let name = self.fresh("x");
                let e = self.gen_int(scope, 2);
                scope.ints.push(Int {
                    name: name.clone(),
                    mutable: true,
                });
                format!("{ind}var {name} = {e}\n")
            }
            // New local array.
            1 => {
                let name = self.fresh("a");
                let len = 1 + self.below(8);
                scope.arrays.push(Arr {
                    name: name.clone(),
                    len: Some(len),
                });
                format!("{ind}var {name}: [i32; {len}]\n")
            }
            // Assign an int.
            2 => match self.mutable_int(scope) {
                Some(v) => {
                    let e = self.gen_assign_value(scope, &v);
                    format!("{ind}{v} = {e}\n")
                }
                None => String::new(),
            },
            // Unguarded indexed store, with an index safe by its shape
            // (or, if risky, not).
            3 => {
                let a = self.pick_array(scope);
                match self.gen_index(scope, &a) {
                    Some(idx) => {
                        let e = self.gen_int(scope, 1);
                        format!("{ind}{}[{idx}] = {e}\n", a.name)
                    }
                    None => self.gen_guarded_access(level, scope, depth),
                }
            }
            // Call for its effect.
            4 => self.gen_call_stmt(level, scope),
            // Guarded access.
            5 | 6 | 7 => self.gen_guarded_access(level, scope, depth),
            // Guarded division.
            8 => self.gen_guarded_division(level, scope, depth),
            // For loop.
            9 | 10 => self.gen_for(level, scope, depth),
            // While loop.
            11 => self.gen_while(level, scope, depth),
            // If/else on an arbitrary condition.
            12 => {
                let c = self.gen_cond(scope, 2);
                let n = 1 + self.below(2);
        let t = self.gen_block(level + 1, scope, n, depth - 1);
                let mut s = format!("{ind}if {c} {{\n{t}{ind}}}");
                if self.chance(1, 2) {
                    let n = 1 + self.below(2);
        let e = self.gen_block(level + 1, scope, n, depth - 1);
                    s.push_str(&format!(" else {{\n{e}{ind}}}"));
                }
                s.push('\n');
                s
            }
            // Print, so values are used.
            _ => {
                let e = self.gen_int(scope, 2);
                format!("{ind}print({e})\n")
            }
        }
    }

    /// A value to assign to `v`: often a small step, so loops and guards
    /// see `v + 1`-style updates.
    fn gen_assign_value(&mut self, scope: &Scope, v: &str) -> String {
        match self.below(5) {
            0 => format!("{v} + 1"),
            1 => format!("{v} - 1"),
            2 => self.int_lit(),
            _ => self.gen_int(scope, 2),
        }
    }

    fn gen_call_stmt(&mut self, level: usize, scope: &mut Scope) -> String {
        let ind = Self::indent(level);
        match self.below(3) {
            // Only globals go to `set`: the VM loses or crashes on a write
            // through a reference to a local passed from inside a loop or
            // `if`, or initialized from a non-literal expression (a codegen
            // bug, not the checker's). Allow locals again once that's fixed.
            0 if self.has_setter => match self.mutable_global(scope) {
                Some(v) => {
                    let e = self.gen_int(scope, 1);
                    format!("{ind}set({v}, {e})\n")
                }
                None => String::new(),
            },
            1 if self.has_bump => format!("{ind}bump()\n"),
            _ if !self.helpers.is_empty() => {
                let call = self.gen_helper_call(scope, 1);
                format!("{ind}print({call})\n")
            }
            _ => String::new(),
        }
    }

    /// `if <guard> { ... a[idx] ... }`, where the guard is usually what
    /// the access needs, and sometimes a near miss.
    fn gen_guarded_access(&mut self, level: usize, scope: &mut Scope, depth: u8) -> String {
        let ind = Self::indent(level);
        let ind1 = Self::indent(level + 1);
        let a = self.pick_array(scope);
        let len = format!("{}.len", a.name);
        // The guarded index: a variable, or a variable plus a small offset.
        let var = self.pick_int(scope);
        // Usually the variable itself: the checker narrows a guard on a
        // name, not on `v + 1` (a precision limit, so those programs are
        // rejected whether or not they're safe).
        let idx = match self.below(16) {
            0 => format!("{var} + 1"),
            1 => format!("{var} - 1"),
            _ => var.clone(),
        };
        let guard = self.gen_bounds_guard(scope, &idx, &len);
        // Between the guard and the access: usually nothing, sometimes a
        // call, and if risky a mutation of the guarded variable.
        let mut between = String::new();
        if self.risky() {
            if scope.ints.iter().any(|v| v.name == var && v.mutable) {
                let e = self.gen_assign_value(scope, &var);
                between = format!("{ind1}{var} = {e}\n");
            }
        } else if self.chance(1, 8) {
            between = self.gen_call_stmt(level + 1, scope);
        }
        let access = if self.chance(1, 2) {
            let e = self.gen_int(scope, 1);
            format!("{ind1}{}[{idx}] = {e}\n", a.name)
        } else {
            format!("{ind1}print({}[{idx}])\n", a.name)
        };
        let rest = if depth > 0 && self.chance(1, 3) {
            self.gen_block(level + 1, scope, 1, depth - 1)
        } else {
            String::new()
        };
        if self.loop_depth > 0 && self.chance(1, 4) {
            // Early-exit form: `if !guard { continue }` then the access.
            let exit = if self.chance(1, 2) { "continue" } else { "break" };
            format!(
                "{ind}if !({guard}) {{\n{ind1}{exit}\n{ind}}}\n{}{}",
                dedent(&between),
                dedent(&access)
            )
        } else {
            format!("{ind}if {guard} {{\n{between}{access}{rest}{ind}}}\n")
        }
    }

    /// A condition that `0 <= idx < len` holds, in one of the forms the
    /// checker narrows on; if risky, one that doesn't quite imply it.
    fn gen_bounds_guard(&mut self, scope: &Scope, idx: &str, len: &str) -> String {
        if self.risky() {
            let other_len = if self.chance(1, 2) {
                let b = self.pick_array(scope);
                format!("{}.len", b.name)
            } else {
                len.to_string()
            };
            return match self.below(7) {
                0 => format!("{idx} >= 0"),
                1 => format!("{idx} < {other_len}"),
                // Implies the bound, but the checker doesn't narrow it.
                6 => format!("{idx} >= 0 && {idx} + 1 <= {len}"),
                2 => format!("{idx} >= 0 || {idx} < {other_len}"),
                3 => format!("{idx} >= 0 && {idx} <= {other_len}"),
                4 => format!("{idx} > (0 - 2) && {idx} < {other_len}"),
                _ => format!("{idx} >= 0 && {idx} < {other_len}"),
            };
        }
        let lo = match self.below(4) {
            0 => format!("{idx} > (0 - 1)"),
            1 => format!("0 <= {idx}"),
            _ => format!("{idx} >= 0"),
        };
        let hi = match self.below(3) {
            0 => format!("{len} > {idx}"),
            _ => format!("{idx} < {len}"),
        };
        match self.below(6) {
            0 => format!("!({idx} < 0 || {idx} >= {len})"),
            1 => format!("{hi} && {lo}"),
            _ => format!("{lo} && {hi}"),
        }
    }

    /// A read of `a`: unguarded when the index is safe by its shape,
    /// otherwise guarded inline.
    fn gen_read(&mut self, scope: &Scope, a: &Arr) -> String {
        if let Some(idx) = self.gen_index(scope, a) {
            return format!("{}[{idx}]", a.name);
        }
        let v = self.pick_int(scope);
        let guard = self.gen_bounds_guard(scope, &v, &format!("{}.len", a.name));
        format!("(if {guard} {{ {}[{v}] }} else {{ 0 }})", a.name)
    }

    /// A condition that `d != 0`; if risky, one that doesn't imply it.
    fn gen_divisor_guard(&mut self, d: &str) -> String {
        if self.risky() {
            return match self.below(4) {
                0 => format!("{d} >= 0"),
                1 => format!("{d} > (0 - 1)"),
                2 => format!("{d} != 1"),
                _ => format!("{d} < 0 || {d} >= 0"),
            };
        }
        match self.below(5) {
            0 => format!("{d} > 0 || {d} < 0"),
            1 => format!("!({d} == 0)"),
            2 => format!("{d} > 0"),
            _ => format!("{d} != 0"),
        }
    }

    /// `if <divisor guard> { print(e / d) }`.
    fn gen_guarded_division(&mut self, level: usize, scope: &mut Scope, _depth: u8) -> String {
        let ind = Self::indent(level);
        let ind1 = Self::indent(level + 1);
        let d = self.pick_int(scope);
        let guard = self.gen_divisor_guard(&d);
        let mut between = String::new();
        if self.risky() && scope.ints.iter().any(|v| v.name == d && v.mutable) {
            let e = self.gen_assign_value(scope, &d);
            between = format!("{ind1}{d} = {e}\n");
        }
        let n = self.gen_int(scope, 1);
        let op = if self.chance(1, 2) { "/" } else { "%" };
        format!("{ind}if {guard} {{\n{between}{ind1}print({n} {op} {d})\n{ind}}}\n")
    }

    fn gen_for(&mut self, level: usize, scope: &mut Scope, depth: u8) -> String {
        let ind = Self::indent(level);
        let ind1 = Self::indent(level + 1);
        let i = self.fresh("k"); // not "i": i8, i32 are types
        let a = self.pick_array(scope);
        let lo = if self.risky() {
            self.int_lit()
        } else if self.chance(1, 4) {
            self.below(3).to_string()
        } else {
            "0".to_string()
        };
        let hi = if self.risky() {
            match self.below(4) {
                0 => "frames".to_string(),
                1 => self.int_lit(),
                2 => format!("{}.len + 1", a.name),
                _ => self.pick_int(scope),
            }
        } else {
            format!("{}.len", a.name)
        };
        let mut inner = scope.clone();
        inner.ints.push(Int {
            name: i.clone(),
            mutable: false,
        });
        // An access driven by the loop variable.
        let idx = if self.risky() {
            match self.below(3) {
                0 => format!("{i} + 1"),
                1 => format!("{i} - 1"),
                _ => format!("{}.len - {i}", a.name),
            }
        } else {
            match self.below(4) {
                0 => format!("{}.len - 1 - {i}", a.name),
                1 => format!("{i} % {}.len", a.name),
                _ => i.clone(),
            }
        };
        let access = if self.chance(1, 2) {
            let e = self.gen_int(&inner, 1);
            format!("{ind1}{}[{idx}] = {e}\n", a.name)
        } else {
            format!("{ind1}print({}[{idx}])\n", a.name)
        };
        self.loop_depth += 1;
        let body = if depth > 0 {
            let n = self.below(3);
            self.gen_block(level + 1, &inner, n, depth - 1)
        } else {
            String::new()
        };
        self.loop_depth -= 1;
        let (first, second) = if self.chance(1, 2) {
            (access, body)
        } else {
            (body, access)
        };
        format!("{ind}for {i} in {lo} .. {hi} {{\n{first}{second}{ind}}}\n")
    }

    fn gen_while(&mut self, level: usize, scope: &mut Scope, depth: u8) -> String {
        let ind = Self::indent(level);
        let ind1 = Self::indent(level + 1);
        let w = self.fresh("w");
        let a = self.pick_array(scope);
        let start = if self.risky() { self.int_lit() } else { "0".to_string() };
        let cond = if self.risky() {
            match self.below(2) {
                0 => format!("{w} <= {}.len", a.name),
                _ => format!("{w} < frames"),
            }
        } else if self.chance(1, 3) {
            format!("{w} < {}.len && {w} >= 0", a.name)
        } else {
            format!("{w} < {}.len", a.name)
        };
        let step = if self.risky() {
            "(0 - 1)"
        } else if self.chance(1, 4) {
            "2"
        } else {
            "1"
        };
        let mut inner = scope.clone();
        inner.ints.push(Int {
            name: w.clone(),
            mutable: false, // only the loop's own step writes it
        });
        let access = if self.chance(1, 2) {
            let e = self.gen_int(&inner, 1);
            format!("{ind1}{}[{w}] = {e}\n", a.name)
        } else {
            format!("{ind1}print({}[{w}])\n", a.name)
        };
        self.loop_depth += 1;
        let body = if depth > 0 {
            let n = self.below(2);
            self.gen_block(level + 1, &inner, n, depth - 1)
        } else {
            String::new()
        };
        self.loop_depth -= 1;
        let update = format!("{ind1}{w} = {w} + {step}\n");
        // Usually access then step; sometimes step first, so the access
        // sees a value the condition didn't check.
        let body = if self.risky() {
            format!("{update}{access}{body}")
        } else {
            format!("{access}{body}{update}")
        };
        format!("{ind}var {w} = {start}\n{ind}while {cond} {{\n{body}{ind}}}\n")
    }

    // ------------------------------------------------------------------
    // Expressions
    // ------------------------------------------------------------------

    fn gen_int(&mut self, scope: &Scope, depth: u8) -> String {
        if depth == 0 {
            return if self.chance(1, 2) {
                self.pick_int(scope)
            } else {
                self.int_lit()
            };
        }
        match self.below(12) {
            0 | 1 => self.int_lit(),
            2 | 3 => self.pick_int(scope),
            4 | 5 => {
                let op = *self.pick(&["+", "-", "*", "&", "|"]);
                let l = self.gen_int(scope, depth - 1);
                let r = self.gen_int(scope, depth - 1);
                format!("({l} {op} {r})")
            }
            6 => {
                let op = if self.chance(1, 2) { "/" } else { "%" };
                let l = self.gen_int(scope, depth - 1);
                if self.risky() {
                    // Unguarded: proved only if the divisor is.
                    let r = self.gen_int(scope, depth - 1);
                    format!("({l} {op} {r})")
                } else if self.chance(1, 2) {
                    let r = 1 + self.below(5);
                    format!("({l} {op} {r})")
                } else {
                    let d = self.pick_int(scope);
                    let guard = self.gen_divisor_guard(&d);
                    format!("(if {guard} {{ {l} {op} {d} }} else {{ 0 }})")
                }
            }
            7 | 8 => {
                let a = self.pick_array(scope);
                self.gen_read(scope, &a)
            }
            9 => {
                let a = self.pick_array(scope);
                format!("{}.len", a.name)
            }
            10 => {
                let c = self.gen_cond(scope, depth - 1);
                let t = self.gen_int(scope, depth - 1);
                let e = self.gen_int(scope, depth - 1);
                format!("(if {c} {{ {t} }} else {{ {e} }})")
            }
            _ if !self.helpers.is_empty() => self.gen_helper_call(scope, depth - 1),
            _ => self.int_lit(),
        }
    }

    /// An index into `a` that is in range by its shape (a constant below
    /// the length, a mask), or if risky one that may not be. `None` when
    /// no shape fits, as for a slice, whose length is unknown: the caller
    /// guards the access instead.
    fn gen_index(&mut self, scope: &Scope, a: &Arr) -> Option<String> {
        if self.risky() {
            return Some(match self.below(6) {
                0 => self.int_lit(),
                1 => {
                    let v = self.pick_int(scope);
                    format!("{v} % {}.len", a.name)
                }
                2 => format!("{}.len - 1", a.name),
                3 => {
                    let v = self.pick_int(scope);
                    format!("{}.len - {v}", a.name)
                }
                4 => self.gen_int(scope, 1),
                _ => self.pick_int(scope),
            });
        }
        let n = a.len?;
        Some(if self.chance(1, 2) {
            self.below(n).to_string()
        } else {
            // The largest mask 2^k - 1 below n.
            let v = self.pick_int(scope);
            let m = (n + 1).next_power_of_two() / 2 - 1;
            format!("({v} & {m})")
        })
    }

    fn gen_cond(&mut self, scope: &Scope, depth: u8) -> String {
        if depth == 0 || self.chance(1, 2) {
            let op = *self.pick(&["<", "<=", ">", ">=", "==", "!="]);
            let l = if self.chance(2, 3) {
                self.pick_int(scope)
            } else {
                self.gen_int(scope, 1)
            };
            let r = if self.chance(1, 3) {
                let a = self.pick_array(scope);
                format!("{}.len", a.name)
            } else {
                self.gen_int(scope, 0)
            };
            return format!("{l} {op} {r}");
        }
        let l = self.gen_cond(scope, depth - 1);
        let r = self.gen_cond(scope, depth - 1);
        match self.below(3) {
            0 => format!("({l}) || ({r})"),
            1 => format!("!({l})"),
            _ => format!("({l}) && ({r})"),
        }
    }

    fn gen_helper_call(&mut self, scope: &Scope, depth: u8) -> String {
        let h = self.below(self.helpers.len());
        let name = self.helpers[h].name.clone();
        let a = self.pick_array(scope);
        if self.risky() {
            let i = self.pick_int(scope);
            let d = self.gen_int(scope, depth.min(1));
            return format!("{name}({}, {i}, {d})", a.name);
        }
        // Arguments that meet the usual clauses: an index safe by its shape
        // (at least 1 for `i >= 1`, when the array allows) and a divisor
        // above zero.
        let i = match a.len {
            Some(n) if n >= 2 => (1 + self.below(n - 1)).to_string(),
            Some(_) => "0".to_string(),
            None => {
                // A slice: call only once its length is checked.
                let v = self.pick_int(scope);
                let d = 1 + self.below(5);
                return format!(
                    "(if {v} >= 1 && {v} < {}.len {{ {name}({}, {v}, {d}) }} else {{ 0 }})",
                    a.name, a.name
                );
            }
        };
        let d = 1 + self.below(5);
        format!("{name}({}, {i}, {d})", a.name)
    }

    fn pick_int(&mut self, scope: &Scope) -> String {
        if scope.ints.is_empty() {
            return self.int_lit();
        }
        let i = self.below(scope.ints.len());
        scope.ints[i].name.clone()
    }

    fn mutable_int(&mut self, scope: &Scope) -> Option<String> {
        let names: Vec<&Int> = scope.ints.iter().filter(|v| v.mutable).collect();
        if names.is_empty() {
            return None;
        }
        let i = self.below(names.len());
        Some(names[i].name.clone())
    }

    fn mutable_global(&mut self, scope: &Scope) -> Option<String> {
        let names: Vec<&Int> = scope
            .ints
            .iter()
            .filter(|v| v.mutable && v.name.starts_with('g'))
            .collect();
        if names.is_empty() {
            return None;
        }
        let i = self.below(names.len());
        Some(names[i].name.clone())
    }

    fn pick_array(&mut self, scope: &Scope) -> Arr {
        let i = self.below(scope.arrays.len());
        scope.arrays[i].clone()
    }
}

/// Moves one level of indentation out of `s` (for the early-exit form,
/// whose statements follow the `if` instead of sitting inside it).
fn dedent(s: &str) -> String {
    s.lines()
        .map(|l| l.strip_prefix("    ").unwrap_or(l))
        .map(|l| format!("{l}\n"))
        .collect()
}

// ----------------------------------------------------------------------
// Running
// ----------------------------------------------------------------------

thread_local! {
    static POLLS_LEFT: Cell<u32> = const { Cell::new(0) };
}

unsafe extern "C" fn step_limit(_: *mut u8) -> bool {
    POLLS_LEFT.with(|p| {
        let left = p.get();
        if left == 0 {
            true
        } else {
            p.set(left - 1);
            false
        }
    })
}

unsafe extern "C" fn discard_output(_: *const u8, _: usize, _: *mut u8) {}

/// The checked-mode trap that fired, if any, running `init` then `process`
/// as a host would.
fn run_checked(compiler: &lyte::Compiler, frames_values: &[i32]) -> Option<&'static str> {
    let program = compiler.compile_vm_checked().ok()?;
    run_as_host(compiler, &program, frames_values).map(|(trap, _)| trap)
}

/// Compile `program` with dynamic checks and `--verify-proofs`, which checks
/// at runtime both what the safety checker couldn't prove and what it did,
/// and run it as `run_checked` does. A proven check that fails is a
/// soundness bug: returns its description. This covers programs the checker
/// rejects too, which dynamic checks compile, and the proofs dynamic checks
/// rely on to drop a check (`FuncDecl::proven_indices`, and `require`
/// clauses proven at every call).
fn run_verified(program: &str, frames_values: &[i32]) -> Option<String> {
    let mut compiler = new_compiler(program).ok()?;
    compiler.dynamic_checks = true;
    compiler.verify_proofs = true;
    // Unproven indices and `require` clauses are hints now; anything else
    // (an unproven divisor) is still an error.
    if !compiler.check() || compiler.specialize().is_err() {
        return None;
    }
    let vm_program = compiler.compile_vm().ok()?;
    VERIFIED.fetch_add(1, Ordering::Relaxed);
    let proven = vm_program.check_sites.0.iter().filter(|c| c.proven).count();
    VERIFIED_PROVEN_CHECKS.fetch_add(proven as u64, Ordering::Relaxed);
    let (trap, site) = run_as_host(&compiler, &vm_program, frames_values)?;
    let check = vm_program.check_sites.get(site)?;
    check
        .proven
        .then(|| lyte::cancel::trap_text(trap, Some(check)))
}

/// Run `program` as the host does: `init` once, then `process` with
/// `frames` set to each of `frames_values`. Returns the first failed check:
/// its trap ("index out of bounds", "division by zero", "require clause
/// failed") and its site. Any other trap, or cancellation, ends the run.
fn run_as_host(
    compiler: &lyte::Compiler,
    program: &lyte::vm::VMProgram,
    frames_values: &[i32],
) -> Option<(&'static str, Option<u32>)> {
    let frames_offset = compiler
        .globals_info_with_offset(0)
        .into_iter()
        .find(|(name, ..)| name == "frames")
        .map(|(_, offset, ..)| offset);

    let mut vm = lyte::vm::VM::new();
    vm.set_cancel_callback(Some(step_limit), std::ptr::null_mut());
    let is_check = |vm: &lyte::vm::VM| {
        vm.trap
            .filter(|t| {
                *t == "index out of bounds"
                    || *t == "division by zero"
                    || *t == "require clause failed"
            })
            .map(|t| (t, vm.trap_site))
    };

    POLLS_LEFT.with(|p| p.set(CANCEL_POLLS));
    vm.call(program, lyte::Name::new("init".into()), &[]).ok()?;
    if let Some(t) = is_check(&vm) {
        return Some(t);
    }
    // The host never runs a globals buffer again after `init` fails.
    if vm.trap.is_some() || vm.cancelled {
        return None;
    }
    for &frames in frames_values {
        if let Some(offset) = frames_offset {
            let globals = vm.globals_ptr();
            unsafe {
                std::ptr::write_unaligned(globals.add(offset) as *mut i32, frames);
            }
        }
        POLLS_LEFT.with(|p| p.set(CANCEL_POLLS));
        vm.call(program, lyte::Name::new("process".into()), &[]).ok()?;
        if let Some(t) = is_check(&vm) {
            return Some(t);
        }
        // Any other trap (stack overflow and the like) ends the run. A
        // cancelled `process` can be run again: the checker assumes so.
        if vm.trap.is_some() {
            return None;
        }
    }
    None
}

static PROGRAMS: AtomicU64 = AtomicU64::new(0);
static ACCEPTED: AtomicU64 = AtomicU64::new(0);
static REJECTED_SAFE: AtomicU64 = AtomicU64::new(0);
static REJECTED_TRAPPED: AtomicU64 = AtomicU64::new(0);
static INVALID: AtomicU64 = AtomicU64::new(0);
static VERIFIED: AtomicU64 = AtomicU64::new(0);
static VERIFIED_PROVEN_CHECKS: AtomicU64 = AtomicU64::new(0);

fn report_stats() {
    let n = PROGRAMS.load(Ordering::Relaxed);
    if n % 1000 != 0 || std::env::var_os("LYTE_SOUNDNESS_STATS").is_none() {
        return;
    }
    eprintln!(
        "checker_soundness: {} programs: {} invalid, {} accepted, {} rejected \
         (of those, {} ran without a checked trap, {} trapped); {} run with \
         --verify-proofs, with {} proven checks compiled",
        n,
        INVALID.load(Ordering::Relaxed),
        ACCEPTED.load(Ordering::Relaxed),
        REJECTED_SAFE.load(Ordering::Relaxed) + REJECTED_TRAPPED.load(Ordering::Relaxed),
        REJECTED_SAFE.load(Ordering::Relaxed),
        REJECTED_TRAPPED.load(Ordering::Relaxed),
        VERIFIED.load(Ordering::Relaxed),
        VERIFIED_PROVEN_CHECKS.load(Ordering::Relaxed),
    );
}

fn new_compiler(program: &str) -> Result<lyte::Compiler, lyte::Compiler> {
    let mut compiler = lyte::Compiler::new();
    compiler.quiet = true;
    compiler.set_entry_points(&["init", "process"]);
    compiler.add_host_global("frames");
    compiler.set_init_entry("init");
    // Parsed as the prelude, the only place `assume` is allowed: the
    // program's `assume` on `frames` is the host's contract, which the
    // host side of `run_checked` keeps.
    if !compiler.parse(program, "<prelude>") {
        return Err(compiler);
    }
    Ok(compiler)
}

fuzz_target!(|data: &[u8]| {
    if data.len() < 8 {
        return;
    }
    let mut gen = Gen::new(data);
    let program = gen.gen_program();
    if std::env::var_os("LYTE_SOUNDNESS_DUMP").is_some() {
        eprintln!("=== program ===\n{}", program);
    }

    // `frames` values for the `process` calls, from the input's tail.
    let frames_values: Vec<i32> = (0..PROCESS_CALLS)
        .map(|_| (gen.next() as i32) % (MAX_FRAMES + 1))
        .collect();

    PROGRAMS.fetch_add(1, Ordering::Relaxed);
    lyte::vm::set_print_callback(Some(discard_output), std::ptr::null_mut());

    let mut compiler = match new_compiler(&program) {
        Ok(c) => c,
        Err(c) => {
            INVALID.fetch_add(1, Ordering::Relaxed);
            if std::env::var_os("LYTE_SOUNDNESS_DUMP").is_some() {
                eprintln!("=== invalid ===\n{:?}", c.last_parse_errors);
            }
            report_stats();
            return;
        }
    };
    let accepted = compiler.check();
    let type_ok = compiler.last_type_errors.is_empty() && compiler.last_errors.len()
        == compiler.last_safety_errors.len();
    if !type_ok {
        INVALID.fetch_add(1, Ordering::Relaxed);
        if std::env::var_os("LYTE_SOUNDNESS_DUMP").is_some() {
            eprintln!("=== invalid ===\n{}", compiler.last_errors.join("\n"));
        }
        report_stats();
        return;
    }
    let specialized = compiler.specialize().is_ok();
    let accepted = accepted && specialized && compiler.last_safety_errors.is_empty();

    if accepted {
        ACCEPTED.fetch_add(1, Ordering::Relaxed);
        if let Some(trap) = run_checked(&compiler, &frames_values) {
            panic!(
                "SAFETY CHECKER SOUNDNESS BUG: the checker accepted this program, \
                 but running it trapped with \"{}\" in checked mode.\n\
                 The host ran `init` once, then `process` with frames = {:?}.\n\
                 The checker's verdict: lyte <file> --check --allow-assume \
                 --entry init,process --host-global frames --init-entry init\n\
                 \n=== Program ===\n{}",
                trap, frames_values, program
            );
        }
    } else if specialized {
        if std::env::var_os("LYTE_SOUNDNESS_DUMP").is_some() {
            eprintln!("=== rejected ===\n{}", compiler.last_errors.join("\n"));
        }
        // Precision: did the rejected program ever do what the checker
        // feared? Checked mode makes running it safe.
        if run_checked(&compiler, &frames_values).is_some() {
            REJECTED_TRAPPED.fetch_add(1, Ordering::Relaxed);
        } else {
            REJECTED_SAFE.fetch_add(1, Ordering::Relaxed);
        }
    }

    // Accepted or not: with dynamic checks, no check the checker proved
    // may fail.
    if let Some(failure) = run_verified(&program, &frames_values) {
        panic!(
            "SAFETY CHECKER SOUNDNESS BUG: with --dynamic-checks --verify-proofs, \
             a check the checker proved failed: {}.\n\
             The host ran `init` once, then `process` with frames = {:?}.\n\
             \n=== Program ===\n{}",
            failure, frames_values, program
        );
    }
    report_stats();
});
