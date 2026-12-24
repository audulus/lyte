use crate::*;
use std::collections::HashMap;

impl std::ops::Index<ExprID> for ExprArena {
    type Output = Expr;

    fn index(&self, index: ExprID) -> &Self::Output {
        &self.exprs[index]
    }
}

/// Deepest nesting the parser accepts: brackets (`(`, `[`, `{`, `⟨`) open
/// around a construct, plus chained unary operators and lambdas. The parser and every
/// later pass (checker, safety checker, code generators) recurse once per
/// level, so unbounded nesting would overflow the native stack and crash.
/// Like C compilers' bracket-depth limit (Clang's default is also 256),
/// going past it is a located error. Flat operator chains like `a + b + c`
/// are parsed in a loop and count toward `MAX_OPERATOR_CHAIN` instead.
pub const MAX_NESTING_DEPTH: u32 = 256;

/// Most `else if`s the parser accepts around any point. A chain is stored as
/// nested `If` nodes, one level deeper per `else if`, and the parser and
/// every later pass recurse once per level, so a long enough chain would
/// overflow the native stack. They aren't brackets, so they don't count
/// toward `MAX_NESTING_DEPTH`; this separate, larger limit keeps chains of
/// generated dispatch code working while bounding the recursion. It counts
/// every `else if` being parsed, so a chain nested in the last branch of
/// another adds to it.
///
/// This and `MAX_NESTING_DEPTH` are checked per parsed body, but macros are
/// expanded into their call sites afterwards, so macros that invoke each
/// other inside chains or brackets could compose a tree deeper than either
/// limit. `decl::check_expanded_nesting` measures each expanded function the
/// way the parser counts and enforces both limits (and
/// `MAX_OPERATOR_CHAIN`) again.
pub const MAX_ELSE_IF_CHAIN: u32 = 1024;

/// Most operator and postfix links the parser accepts along any path from
/// an expression's root to a leaf. The parser builds `a + b + c` and
/// `x.a.b`, `f()()`, `x[i][j]`, `x as T as U` in loops (assignment `=` is
/// a binary operator too), but each link is
/// one more level in a left-deep tree, and every later pass (checker,
/// safety checker, monomorphization, the code generators, the AST printer)
/// recurses once per level, so a long enough chain would overflow the
/// native stack. Links are counted through any nesting, so a chain inside
/// an operand, argument or block of another adds to it, and the recursion
/// stays bounded along any path. This is a stopgap for walking chains
/// without recursing in those passes (issue #105).
///
/// Like the other two limits, it's checked per parsed body and enforced
/// again after macro expansion by `decl::check_expanded_nesting`, since
/// macros that invoke each other inside chains can compose longer ones.
pub const MAX_OPERATOR_CHAIN: u32 = 1024;

struct ParseContext<'a> {
    pub lex: &'a mut Lexer,
    pub errors: &'a mut Vec<ParseError>,
    pub consts: HashMap<Name, i64>,
    /// Brackets opened and not yet closed by the tokens consumed so far.
    bracket_depth: u32,
    /// Nesting that recurses without brackets: unary operators (`- - x`),
    /// lambdas (`|| || x`), reference types (`& & T`) and generic type
    /// arguments (`A<A<T>>`) being parsed, one level each.
    unbracketed_depth: u32,
    /// `else if`s being parsed (see `MAX_ELSE_IF_CHAIN`).
    else_if_depth: u32,
    /// Whether the too-long chain error was already reported.
    reported_long_chain: bool,
    /// For each expression of the arena being parsed, the most operator
    /// links along any path below it (see `MAX_OPERATOR_CHAIN`). Indexed by
    /// `ExprID`; filled in lazily, since children are always added before
    /// their parents. Cleared when a new arena starts.
    chain_depths: Vec<u32>,
    /// Whether the too-long operator chain error was already reported in
    /// this arena.
    reported_long_operator_chain: bool,
    /// Whether the too-deep error was already reported, so one deep
    /// construct produces one error.
    reported_too_deep: bool,
}

impl<'a> ParseContext<'a> {
    fn new(lex: &'a mut Lexer, errors: &'a mut Vec<ParseError>) -> Self {
        ParseContext {
            lex,
            errors,
            consts: HashMap::new(),
            bracket_depth: 0,
            unbracketed_depth: 0,
            reported_too_deep: false,
            else_if_depth: 0,
            reported_long_chain: false,
            chain_depths: vec![],
            reported_long_operator_chain: false,
        }
    }

    pub fn next(&mut self) {
        match self.lex.tok {
            Token::Lparen | Token::Lbracket | Token::Lbrace | Token::Lmath => {
                self.bracket_depth += 1
            }
            Token::Rparen | Token::Rbracket | Token::Rbrace | Token::Rmath => {
                self.bracket_depth = self.bracket_depth.saturating_sub(1)
            }
            _ => {}
        }
        self.lex.next()
    }

    /// Checks the nesting limit at a point where the parser is about to
    /// recurse. Past `MAX_NESTING_DEPTH` it reports the error (once), skips
    /// the construct starting here without recursing, and returns true: the
    /// caller should return an error placeholder.
    fn too_deep(&mut self) -> bool {
        if !self.past_limit() {
            return false;
        }
        self.skip_nested();
        true
    }

    /// Like `too_deep`, but reports without skipping anything.
    fn past_limit(&mut self) -> bool {
        if self.bracket_depth + self.unbracketed_depth <= MAX_NESTING_DEPTH {
            return false;
        }
        if !self.reported_too_deep {
            self.reported_too_deep = true;
            self.err(format!(
                "nesting is too deep (more than {} levels)",
                MAX_NESTING_DEPTH
            ));
        }
        true
    }

    /// Skips a type argument list starting at its `<`, through its closing
    /// `>`, without recursing. A `>>` that closes this list and the enclosing
    /// one is split like `expect_close_angle` does, leaving one `>` pending.
    /// Stops early at a token that belongs to an enclosing construct.
    fn skip_angle_list(&mut self) {
        let start = self.bracket_depth;
        let mut angles = 0u32;
        loop {
            match self.lex.tok {
                Token::End => return,
                Token::Rparen | Token::Rbracket | Token::Rbrace | Token::Rmath
                    if self.bracket_depth == start =>
                {
                    return;
                }
                Token::Semi | Token::Endl if self.bracket_depth == start => return,
                Token::Less => angles += 1,
                Token::Greater if angles <= 1 => {
                    self.next();
                    return;
                }
                Token::Greater => angles -= 1,
                Token::Rshift if angles == 1 => {
                    self.lex.tok = Token::Greater;
                    return;
                }
                Token::Rshift if angles == 2 => {
                    self.next();
                    return;
                }
                Token::Rshift => angles -= 2,
                _ => {}
            }
            self.next();
        }
    }

    /// Skips the construct starting at the current token: a balanced
    /// bracket group, or the tokens up to the enclosing construct's closing
    /// bracket, separator or end of line.
    fn skip_nested(&mut self) {
        let start = self.bracket_depth;
        loop {
            match self.lex.tok {
                Token::End => return,
                Token::Rparen | Token::Rbracket | Token::Rbrace | Token::Rmath
                    if self.bracket_depth == start =>
                {
                    return; // belongs to the enclosing construct
                }
                Token::Comma | Token::Semi | Token::Endl if self.bracket_depth == start => return,
                _ => {}
            }
            let closes_group = matches!(
                self.lex.tok,
                Token::Rparen | Token::Rbracket | Token::Rbrace | Token::Rmath
            ) && self.bracket_depth == start + 1;
            self.next();
            if closes_group {
                return;
            }
        }
    }

    /// Most chain links below any of `e`'s children.
    fn chain_depth_below(&self, e: &Expr) -> u32 {
        e.subexprs()
            .iter()
            .map(|&c| self.chain_depths.get(c).copied().unwrap_or(0))
            .max()
            .unwrap_or(0)
    }

    /// Records chain depths for the expressions added to `arena` since the
    /// last call. A link (see `is_chain_link`) adds one to the deepest of
    /// its children.
    fn update_chain_depths(&mut self, arena: &ExprArena) {
        for id in self.chain_depths.len()..arena.exprs.len() {
            let e = &arena.exprs[id];
            let depth = self.chain_depth_below(e) + is_chain_link(e) as u32;
            self.chain_depths.push(depth);
        }
    }

    /// Adds a chain link (see `is_chain_link`), or past `MAX_OPERATOR_CHAIN`
    /// reports the error (once) and adds an error placeholder instead. The
    /// placeholder has no children, so a chain continuing from it starts
    /// over and the tree stays shallow.
    fn add_link(&mut self, arena: &mut ExprArena, expr: Expr, loc: Loc) -> ExprID {
        debug_assert!(is_chain_link(&expr));
        self.update_chain_depths(arena);
        if self.chain_depth_below(&expr) + 1 > MAX_OPERATOR_CHAIN {
            if !self.reported_long_operator_chain {
                self.reported_long_operator_chain = true;
                self.err_at(
                    loc,
                    format!(
                        "operator chain is too long (more than {MAX_OPERATOR_CHAIN} operators, counting enclosing chains)"
                    ),
                );
            }
            return arena.add(Expr::Error, loc);
        }
        arena.add(expr, loc)
    }

    /// Starts a new arena: chain depths are per arena, and each function
    /// reports its own too-long chain.
    fn start_arena(&mut self) {
        self.chain_depths.clear();
        self.reported_long_operator_chain = false;
    }

    pub fn err(&mut self, message: String) {
        self.err_at(self.lex.loc, message)
    }

    pub fn err_at(&mut self, location: Loc, message: String) {
        self.errors.push(ParseError { location, message })
    }
}

/// Expressions the parser builds in a loop, one tree level per operator:
/// binary operators and postfix calls, struct literals, fields, indexing
/// and casts. See `MAX_OPERATOR_CHAIN`.
pub(crate) fn is_chain_link(e: &Expr) -> bool {
    matches!(
        e,
        Expr::Binop(..)
            | Expr::Call(..)
            | Expr::StructLit(..)
            | Expr::Field(..)
            | Expr::ArrayIndex(..)
            | Expr::AsTy(..)
    )
}

fn expect(tok: Token, cx: &mut ParseContext) {
    if cx.lex.tok == tok {
        cx.next();
    } else {
        let message = format!("expected {tok:?}, got {:?}", cx.lex.tok);
        cx.err(message)
    }
}

fn expect_id(cx: &mut ParseContext) -> Name {
    if let Token::Id(name) = cx.lex.tok {
        cx.next();
        name
    } else {
        let message = format!("expected identifier, got {:?}", cx.lex.tok);
        cx.err(message);
        cx.next();
        Name::new("".to_string())
    }
}

fn parse_typelist(typevars: &[Name], cx: &mut ParseContext) -> Vec<TypeID> {
    let mut r = vec![];
    expect(Token::Less, cx);

    loop {
        r.push(parse_basic_type(typevars, cx));

        if cx.lex.tok != Token::Comma {
            break;
        }

        cx.next();
    }

    expect_close_angle(cx);

    r
}

/// Consumes the `>` that closes a type or typevar list. The lexer turns the
/// tail of a nested `Foo<Bar<T>>` into a single `>>` shift token, so split
/// that back into two `>`: consume one here and leave the other pending.
fn expect_close_angle(cx: &mut ParseContext) {
    if cx.lex.tok == Token::Rshift {
        cx.lex.tok = Token::Greater;
    } else {
        expect(Token::Greater, cx);
    }
}

fn parse_basic_type(typevars: &[Name], cx: &mut ParseContext) -> TypeID {
    if cx.too_deep() {
        return mk_type(Type::Void);
    }
    mk_type(match cx.lex.tok {
        Token::Void => {
            cx.next();
            Type::Void
        }
        Token::Bool => {
            cx.next();
            Type::Bool
        }
        Token::Int8 => {
            cx.next();
            Type::Int8
        }
        Token::UInt8 => {
            cx.next();
            Type::UInt8
        }
        Token::Int32 => {
            cx.next();
            Type::Int32
        }
        Token::UInt32 => {
            cx.next();
            Type::UInt32
        }
        Token::Float32 => {
            cx.next();
            Type::Float32
        }
        Token::Float64 => {
            cx.next();
            Type::Float64
        }
        Token::Float32x4 => {
            cx.next();
            Type::Float32x4
        }
        Token::Lmath => {
            cx.next();
            let name = expect_id(cx);
            expect(Token::Rmath, cx);
            return typevar(&name);
        }
        Token::Typevar => {
            cx.next();
            let name = expect_id(cx);
            return typevar(&name);
        }
        Token::Lbracket => {
            cx.next();
            let r = parse_type(typevars, cx);
            if cx.lex.tok == Token::Semi {
                cx.next();
                if let Token::Integer(n, suffix) = cx.lex.tok {
                    if suffix.is_some() {
                        cx.err(String::from("array size integer cannot have a suffix"));
                    }
                    if n == 0 {
                        cx.err(String::from("array size must be greater than 0"));
                    } else if n > i32::MAX as i64 {
                        // Sizes are i32; `n as i32` would silently wrap.
                        cx.err(format!("array size {n} is out of range for i32"));
                    }
                    cx.next();
                    expect(Token::Rbracket, cx);
                    Type::Array(r, ArraySize::Known(n.clamp(0, i32::MAX as i64) as i32))
                } else if let Token::IntegerTooLarge(digits) = cx.lex.tok {
                    cx.err(format!("integer literal {} is too large", digits));
                    cx.next();
                    expect(Token::Rbracket, cx);
                    Type::Array(r, ArraySize::Known(0))
                } else if let Token::Id(name) = cx.lex.tok {
                    if let Some(&value) = cx.consts.get(&name) {
                        if value <= 0 {
                            cx.err(String::from("array size must be greater than 0"));
                        }
                        cx.next();
                        expect(Token::Rbracket, cx);
                        // Out-of-range consts were reported at their declaration.
                        Type::Array(r, ArraySize::Known(value.clamp(0, i32::MAX as i64) as i32))
                    } else if typevars.contains(&name) {
                        cx.next();
                        expect(Token::Rbracket, cx);
                        Type::Array(r, ArraySize::Var(name))
                    } else {
                        cx.err(format!(
                            "Expected integer array size or size parameter, got {}",
                            name
                        ));
                        Type::Array(r, ArraySize::Known(0))
                    }
                } else {
                    cx.err(String::from("Expected integer array size"));
                    Type::Array(r, ArraySize::Known(0))
                }
            } else {
                expect(Token::Rbracket, cx);
                Type::Slice(r)
            }
        }
        Token::Ampersand => {
            // `&` recurses without a bracket, so count it as a level.
            cx.next();
            cx.unbracketed_depth += 1;
            let r = parse_basic_type(typevars, cx);
            cx.unbracketed_depth -= 1;
            Type::Reference(r)
        }
        Token::Id(name) => {
            cx.next();

            // Do typevar substitutions here for
            // efficiency.
            if typevars.contains(&name) {
                return mk_type(Type::Var(name));
            }

            let mut args = vec![];
            if cx.lex.tok == Token::Less {
                // `<` isn't a bracket, so count the type list as a level.
                cx.unbracketed_depth += 1;
                if cx.past_limit() {
                    cx.skip_angle_list();
                } else {
                    args = parse_typelist(typevars, cx);
                }
                cx.unbracketed_depth -= 1;
            }
            return mk_type(Type::Name(name, args));
        }
        Token::Lparen => {
            cx.next();
            let t = parse_type(typevars, cx);
            if cx.lex.tok == Token::Comma {
                // Tuple type: (T1, T2, ...)
                let mut types = vec![t];
                while cx.lex.tok == Token::Comma {
                    cx.next();
                    types.push(parse_type(typevars, cx));
                }
                expect(Token::Rparen, cx);
                return mk_type(Type::Tuple(types));
            }
            expect(Token::Rparen, cx);
            return t;
        }
        _ => {
            cx.next();
            cx.err(String::from("Expected type"));
            Type::Void
        }
    })
}

fn parse_type(typevars: &[Name], cx: &mut ParseContext) -> TypeID {
    let mut lhs = parse_basic_type(typevars, cx);

    while cx.lex.tok == Token::Arrow {
        cx.next();
        let rhs = parse_basic_type(typevars, cx);

        // Ensure we're always calling with a tuple; void means no args (empty tuple).
        if let Type::Void = *lhs {
            lhs = mk_type(Type::Func(mk_type(Type::Tuple(vec![])), rhs));
        } else if let Type::Tuple(_) = *lhs {
            lhs = mk_type(Type::Func(lhs, rhs));
        } else {
            let args = mk_type(Type::Tuple(vec![lhs]));
            lhs = mk_type(Type::Func(args, rhs));
        }
    }

    lhs
}

fn parse_paramlist(typevars: &[Name], cx: &mut ParseContext) -> Vec<Param> {
    let mut r = vec![];

    loop {
        if let Token::Id(name) = cx.lex.tok {
            cx.next();

            // In the case of lambdas, we can omit the types.
            let ty = if cx.lex.tok == Token::Colon {
                cx.next();
                Some(parse_type(typevars, cx))
            } else {
                None
            };

            r.push(Param { name: name, ty })
        }

        if cx.lex.tok != Token::Comma {
            break;
        }

        cx.next();

        skip_newlines(cx.lex);
    }

    r
}

fn binop(tok: &Token, lhs: ExprID, rhs: ExprID) -> Expr {
    let op = match tok {
        Token::Assign => Binop::Assign,
        Token::Plus => Binop::Plus,
        Token::Minus => Binop::Minus,
        Token::Mult => Binop::Mult,
        Token::Div => Binop::Div,
        Token::TokMod => Binop::Mod,
        Token::Leq => Binop::Leq,
        Token::Geq => Binop::Geq,
        Token::Less => Binop::Less,
        Token::Greater => Binop::Greater,
        Token::Equal => Binop::Equal,
        Token::NotEqual => Binop::NotEqual,
        Token::Power => Binop::Pow,
        Token::Or => Binop::Or,
        Token::And => Binop::And,
        Token::Ampersand => Binop::BitAnd,
        Token::Pipe => Binop::BitOr,
        Token::Tilde => Binop::BitXor,
        Token::Lshift => Binop::Shl,
        Token::Rshift => Binop::Shr,
        _ => {
            unreachable!("expected binary operator token, got {:?}", tok)
        }
    };

    Expr::Binop(op, lhs, rhs)
}

fn parse_lambda(arena: &mut ExprArena, typevars: &[Name], cx: &mut ParseContext) -> ExprID {
    if !matches!(cx.lex.tok, Token::Or | Token::Pipe) {
        return parse_expr(arena, typevars, cx);
    }
    // A lambda's body may itself be a lambda (`|| || x`), which recurses
    // without brackets, so each lambda counts as a nesting level.
    cx.unbracketed_depth += 1;
    let loc = cx.lex.loc;
    let e = if cx.too_deep() {
        arena.add(Expr::Error, loc)
    } else {
        parse_lambda_inner(arena, typevars, cx)
    };
    cx.unbracketed_depth -= 1;
    e
}

fn parse_lambda_inner(arena: &mut ExprArena, typevars: &[Name], cx: &mut ParseContext) -> ExprID {
    // A lambda's location is its opening `|` (or `||`), not the end of its
    // body, so errors about the lambda point at its parameter list.
    let loc = cx.lex.loc;
    if cx.lex.tok == Token::Or {
        // || is a zero-arg lambda
        cx.next();
        let body = parse_lambda(arena, typevars, cx);
        arena.add(
            Expr::Lambda {
                params: vec![],
                body,
            },
            loc,
        )
    } else if cx.lex.tok == Token::Pipe {
        cx.next();
        let params = parse_paramlist(typevars, cx);
        expect(Token::Pipe, cx);

        let body = parse_lambda(arena, typevars, cx);

        arena.add(Expr::Lambda { params, body }, loc)
    } else {
        parse_expr(arena, typevars, cx)
    }
}

fn parse_if(arena: &mut ExprArena, typevars: &[Name], cx: &mut ParseContext) -> ExprID {
    let cond = parse_expr(arena, typevars, cx);
    let then = parse_block(arena, typevars, cx);

    let els = if cx.lex.tok == Token::Else {
        cx.next();
        if cx.lex.tok == Token::If {
            let loc = cx.lex.loc;
            cx.next();
            cx.else_if_depth += 1;
            let e = if cx.else_if_depth > MAX_ELSE_IF_CHAIN {
                if !cx.reported_long_chain {
                    cx.reported_long_chain = true;
                    cx.errors.push(ParseError {
                        location: loc,
                        message: format!(
                            "else-if chain is too long (more than {MAX_ELSE_IF_CHAIN} `else if`s, counting enclosing chains)"
                        ),
                    });
                }
                // Skip the rest of the chain without recursing. Each branch is
                // a condition and a `{ }` body joined by `else` / `else if`,
                // but a condition can hold groups of its own (`(|| { x })()`),
                // so skip group by group until the chain ends: at the end of
                // the line (`else` must follow `}` on the same line) or at
                // the enclosing construct's separator or closing bracket.
                loop {
                    cx.skip_nested();
                    match cx.lex.tok {
                        Token::Else => {
                            cx.next();
                            if cx.lex.tok == Token::If {
                                cx.next();
                            }
                        }
                        Token::End
                        | Token::Endl
                        | Token::Comma
                        | Token::Semi
                        | Token::Rparen
                        | Token::Rbracket
                        | Token::Rbrace
                        | Token::Rmath => break,
                        _ => {}
                    }
                }
                arena.add(Expr::Error, loc)
            } else {
                parse_if(arena, typevars, cx)
            };
            cx.else_if_depth -= 1;
            Some(e)
        } else {
            Some(parse_block(arena, typevars, cx))
        }
    } else {
        None
    };

    arena.add(Expr::If(cond, then, els), cx.lex.loc)
}

fn parse_expr(arena: &mut ExprArena, typevars: &[Name], cx: &mut ParseContext) -> ExprID {
    let loc = cx.lex.loc;
    if cx.too_deep() {
        return arena.add(Expr::Error, loc);
    }
    if cx.lex.tok == Token::If {
        cx.next();
        parse_if(arena, typevars, cx)
    } else {
        parse_assign(arena, typevars, cx)
    }
}

fn parse_assign(arena: &mut ExprArena, typevars: &[Name], cx: &mut ParseContext) -> ExprID {
    let mut lhs = parse_logic(arena, typevars, cx);

    while cx.lex.tok == Token::Assign {
        let t = cx.lex.tok.clone();
        let loc = cx.lex.loc;
        cx.next();
        let rhs = parse_logic(arena, typevars, cx);

        lhs = cx.add_link(arena, binop(&t, lhs, rhs), loc)
    }

    lhs
}

fn parse_logic(arena: &mut ExprArena, typevars: &[Name], cx: &mut ParseContext) -> ExprID {
    let mut lhs = parse_eq(arena, typevars, cx);

    while cx.lex.tok == Token::Or || cx.lex.tok == Token::And {
        let t = cx.lex.tok.clone();
        let loc = cx.lex.loc;
        cx.next();
        let rhs = parse_eq(arena, typevars, cx);

        lhs = cx.add_link(arena, binop(&t, lhs, rhs), loc)
    }

    lhs
}

fn parse_eq(arena: &mut ExprArena, typevars: &[Name], cx: &mut ParseContext) -> ExprID {
    let mut lhs = parse_rel(arena, typevars, cx);

    while cx.lex.tok == Token::Equal || cx.lex.tok == Token::NotEqual {
        let t = cx.lex.tok.clone();
        let loc = cx.lex.loc;
        cx.next();
        let rhs = parse_rel(arena, typevars, cx);

        lhs = cx.add_link(arena, binop(&t, lhs, rhs), loc)
    }

    lhs
}

fn parse_rel(arena: &mut ExprArena, typevars: &[Name], cx: &mut ParseContext) -> ExprID {
    let mut lhs = parse_bitor(arena, typevars, cx);

    while cx.lex.tok == Token::Leq
        || cx.lex.tok == Token::Geq
        || cx.lex.tok == Token::Less
        || cx.lex.tok == Token::Greater
    {
        let t = cx.lex.tok.clone();
        let loc = cx.lex.loc;
        cx.next();
        let rhs = parse_bitor(arena, typevars, cx);

        lhs = cx.add_link(arena, binop(&t, lhs, rhs), loc)
    }

    lhs
}

// Bitwise operators sit between the comparisons and the arithmetic, as in
// Rust and Lua: `a & b == 0` is `(a & b) == 0`, and `x << 2 + 1` is
// `x << (2 + 1)`. Lowest to highest: `|`, `~`, `&`, `<<` `>>`.
fn parse_bitor(arena: &mut ExprArena, typevars: &[Name], cx: &mut ParseContext) -> ExprID {
    parse_left_assoc(arena, typevars, cx, &[Token::Pipe], parse_bitxor)
}

fn parse_bitxor(arena: &mut ExprArena, typevars: &[Name], cx: &mut ParseContext) -> ExprID {
    parse_left_assoc(arena, typevars, cx, &[Token::Tilde], parse_bitand)
}

fn parse_bitand(arena: &mut ExprArena, typevars: &[Name], cx: &mut ParseContext) -> ExprID {
    parse_left_assoc(arena, typevars, cx, &[Token::Ampersand], parse_shift)
}

fn parse_shift(arena: &mut ExprArena, typevars: &[Name], cx: &mut ParseContext) -> ExprID {
    parse_left_assoc(
        arena,
        typevars,
        cx,
        &[Token::Lshift, Token::Rshift],
        parse_sum,
    )
}

/// One left-associative precedence level: `next { op next }` for any of `ops`.
fn parse_left_assoc(
    arena: &mut ExprArena,
    typevars: &[Name],
    cx: &mut ParseContext,
    ops: &[Token],
    next: fn(&mut ExprArena, &[Name], &mut ParseContext) -> ExprID,
) -> ExprID {
    let mut lhs = next(arena, typevars, cx);

    while token_in(&cx.lex.tok, ops) {
        let t = cx.lex.tok.clone();
        let loc = cx.lex.loc;
        cx.next();
        let rhs = next(arena, typevars, cx);

        lhs = cx.add_link(arena, binop(&t, lhs, rhs), loc)
    }

    lhs
}

fn parse_sum(arena: &mut ExprArena, typevars: &[Name], cx: &mut ParseContext) -> ExprID {
    let mut lhs = parse_term(arena, typevars, cx);

    while cx.lex.tok == Token::Plus || cx.lex.tok == Token::Minus {
        let t = cx.lex.tok.clone();
        let loc = cx.lex.loc;
        cx.next();
        let rhs = parse_term(arena, typevars, cx);

        lhs = cx.add_link(arena, binop(&t, lhs, rhs), loc)
    }

    lhs
}

fn parse_term(arena: &mut ExprArena, typevars: &[Name], cx: &mut ParseContext) -> ExprID {
    let mut lhs = parse_exp(arena, typevars, cx);

    while cx.lex.tok == Token::Mult || cx.lex.tok == Token::Div || cx.lex.tok == Token::TokMod {
        let t = cx.lex.tok.clone();
        let loc = cx.lex.loc;
        cx.next();
        let rhs = parse_exp(arena, typevars, cx);

        lhs = cx.add_link(arena, binop(&t, lhs, rhs), loc)
    }

    lhs
}

fn parse_exp(arena: &mut ExprArena, typevars: &[Name], cx: &mut ParseContext) -> ExprID {
    let mut lhs = parse_factor(arena, typevars, cx);

    while cx.lex.tok == Token::Power {
        let loc = cx.lex.loc;
        cx.next();

        let rhs = parse_factor(arena, typevars, cx);

        lhs = cx.add_link(arena, binop(&Token::Power, lhs, rhs), loc)
    }

    lhs
}

fn parse_factor(arena: &mut ExprArena, typevars: &[Name], cx: &mut ParseContext) -> ExprID {
    // Unary operators recurse once per operator, without brackets.
    if matches!(cx.lex.tok, Token::Minus | Token::Plus | Token::Not | Token::Tilde) {
        cx.unbracketed_depth += 1;
        let loc = cx.lex.loc;
        let e = if cx.too_deep() {
            arena.add(Expr::Error, loc)
        } else {
            parse_unary(arena, typevars, cx)
        };
        cx.unbracketed_depth -= 1;
        return e;
    }
    parse_postfix(arena, typevars, cx)
}

fn parse_unary(arena: &mut ExprArena, typevars: &[Name], cx: &mut ParseContext) -> ExprID {
    match &cx.lex.tok {
        Token::Minus => {
            cx.next();
            let e = parse_factor(arena, typevars, cx);
            arena.add(Expr::Unop(Unop::Neg, e), cx.lex.loc)
        }
        Token::Plus => {
            cx.next();
            parse_factor(arena, typevars, cx)
        }
        Token::Not => {
            cx.next();
            let e = parse_factor(arena, typevars, cx);
            arena.add(Expr::Unop(Unop::Not, e), cx.lex.loc)
        }
        Token::Tilde => {
            // Report at the operator, not past the end of the operand.
            let loc = cx.lex.loc;
            cx.next();
            let e = parse_factor(arena, typevars, cx);
            arena.add(Expr::Unop(Unop::BitNot, e), loc)
        }
        _ => parse_postfix(arena, typevars, cx),
    }
}

fn parse_postfix(arena: &mut ExprArena, typevars: &[Name], cx: &mut ParseContext) -> ExprID {
    let mut e = parse_atom(arena, typevars, cx);

    loop {
        match cx.lex.tok {
            Token::Lparen => {
                let call_loc = arena.locs[e];
                cx.next();
                if cx.lex.tok == Token::Rparen {
                    // Empty parens: function call with no args.
                    cx.next();
                    e = cx.add_link(arena, Expr::Call(e, vec![]), call_loc);
                } else if let Token::Id(first_name) = cx.lex.tok {
                    // Peek ahead: if Id followed by Colon, parse as struct literal.
                    let saved_i = cx.lex.i;
                    let saved_line_start = cx.lex.line_start;
                    let saved_tok = cx.lex.tok.clone();
                    let saved_loc = cx.lex.loc;
                    let saved_pending_lines = cx.lex.pending_lines;
                    let saved_bracket_depth = cx.bracket_depth;
                    cx.next();
                    if cx.lex.tok == Token::Colon {
                        // Struct literal: Name(field: value, ...)
                        cx.next();
                        let struct_name = if let Expr::Id(name) = &arena.exprs[e] {
                            *name
                        } else {
                            cx.err("struct literal requires a name".into());
                            Name::new(String::new())
                        };
                        let first_val = parse_lambda(arena, typevars, cx);
                        let mut fields = vec![(first_name, first_val)];
                        while cx.lex.tok == Token::Comma {
                            cx.next();
                            if cx.lex.tok == Token::Rparen {
                                break;
                            }
                            let fname = expect_id(cx);
                            expect(Token::Colon, cx);
                            let fval = parse_lambda(arena, typevars, cx);
                            fields.push((fname, fval));
                        }
                        expect(Token::Rparen, cx);
                        e = cx.add_link(arena, Expr::StructLit(struct_name, fields), call_loc);
                    } else {
                        // Not a struct literal — restore and parse as function call.
                        cx.lex.i = saved_i;
                        cx.lex.line_start = saved_line_start;
                        cx.lex.tok = saved_tok;
                        cx.lex.loc = saved_loc;
                        cx.lex.pending_lines = saved_pending_lines;
                        cx.bracket_depth = saved_bracket_depth;
                        let args = parse_exprlist(arena, typevars, cx);
                        expect(Token::Rparen, cx);
                        e = cx.add_link(arena, Expr::Call(e, args), call_loc);
                    }
                } else {
                    let args = parse_exprlist(arena, typevars, cx);
                    expect(Token::Rparen, cx);
                    e = cx.add_link(arena, Expr::Call(e, args), call_loc);
                }
            }
            Token::Lbracket => {
                let index_loc = arena.locs[e];
                cx.next();
                let idx = parse_expr(arena, typevars, cx);
                expect(Token::Rbracket, cx);
                e = cx.add_link(arena, Expr::ArrayIndex(e, idx), index_loc);
            }
            Token::Dot => {
                let dot_loc = cx.lex.loc;
                cx.next();
                // Support both named fields (x.foo) and tuple indices (x.0, x.1)
                let field = if let Token::Integer(n, suffix) = cx.lex.tok {
                    if suffix.is_some() {
                        cx.err(String::from("tuple field index cannot have a suffix"));
                    }
                    // Like integer literals, tuple indexes must fit an i32.
                    // The checker still range-checks smaller ones.
                    if n > i32::MAX as i64 {
                        cx.err(format!("tuple index {} is too large", n));
                    }
                    cx.next();
                    Name::new(n.to_string())
                } else if let Token::IntegerTooLarge(digits) = cx.lex.tok {
                    cx.err(format!("tuple index {} is too large", digits));
                    cx.next();
                    digits
                } else {
                    expect_id(cx)
                };
                e = cx.add_link(arena, Expr::Field(e, field), dot_loc);
            }
            Token::As => {
                let loc = cx.lex.loc;
                cx.next();
                let ty = parse_type(typevars, cx);
                e = cx.add_link(arena, Expr::AsTy(e, ty), loc);
            }
            _ => {
                return e;
            }
        }
    }
}

fn parse_atom(arena: &mut ExprArena, typevars: &[Name], cx: &mut ParseContext) -> ExprID {
    match cx.lex.tok {
        Token::Id(id) => {
            let loc = cx.lex.loc;
            cx.next();
            // Check for explicit type arguments: name⟨i32⟩
            if cx.lex.tok == Token::Lmath {
                cx.next();
                let mut type_args = vec![parse_type(typevars, cx)];
                while cx.lex.tok == Token::Comma {
                    cx.next();
                    type_args.push(parse_type(typevars, cx));
                }
                expect(Token::Rmath, cx);
                arena.add(Expr::TypeApp(id, type_args), loc)
            } else if let Some(&value) = cx.consts.get(&id) {
                arena.add(Expr::Int(value, None), loc)
            } else {
                arena.add(Expr::Id(id), loc)
            }
        }
        Token::Float32x4 => {
            // In expression position, treat as a function call identifier.
            let loc = cx.lex.loc;
            cx.next();
            arena.add(Expr::Id(Name::new("f32x4".into())), loc)
        }
        Token::True => {
            let loc = cx.lex.loc;
            cx.next();
            arena.add(Expr::True, loc)
        }
        Token::False => {
            let loc = cx.lex.loc;
            cx.next();
            arena.add(Expr::False, loc)
        }
        Token::Dot => {
            cx.next();
            let name = expect_id(cx);
            arena.add(Expr::Enum(name), cx.lex.loc)
        }
        Token::Integer(x, suffix) => {
            let e = Expr::Int(x, suffix);
            let loc = cx.lex.loc;
            cx.next();
            arena.add(e, loc)
        }
        Token::Real(x, suffix) => {
            let e = Expr::Real(x.to_string(), suffix);
            let loc = cx.lex.loc;
            cx.next();
            arena.add(e, loc)
        }
        Token::InvalidNumberSuffix(suffix) => {
            let loc = cx.lex.loc;
            cx.err(format!("invalid numeric literal suffix '{}'", suffix));
            cx.next();
            arena.add(Expr::Error, loc)
        }
        Token::IntegerTooLarge(digits) => {
            let loc = cx.lex.loc;
            cx.err(format!("integer literal {} is too large", digits));
            cx.next();
            arena.add(Expr::Error, loc)
        }
        Token::String(s) => {
            let e = Expr::String(s.to_string());
            let loc = cx.lex.loc;
            cx.next();
            arena.add(e, loc)
        }
        Token::Char(c) => {
            let e = Expr::Char(c);
            let loc = cx.lex.loc;
            cx.next();
            arena.add(e, loc)
        }
        Token::Lparen => {
            cx.next();

            let mut tup = vec![];
            loop {
                let start = cx.lex.i;
                let rr = parse_lambda(arena, typevars, cx);
                tup.push(rr);
                if cx.lex.tok == Token::Rparen || cx.lex.tok == Token::End {
                    cx.next();
                    break;
                }
                if cx.lex.i == start {
                    // The element consumed nothing: the current token
                    // belongs to an enclosing construct (say a `}` left
                    // after the nesting limit skipped this element).
                    // Looping would report the same error forever.
                    expect(Token::Rparen, cx);
                    break;
                }
                expect(Token::Comma, cx);
            }

            if tup.len() > 1 {
                let e = Expr::Tuple(tup);
                arena.add(e, cx.lex.loc)
            } else {
                tup[0]
            }
        }
        Token::Lbrace => parse_block(arena, typevars, cx),
        Token::Lbracket => parse_array_literal(arena, typevars, cx),
        Token::At => {
            // macro invocations
            let loc = cx.lex.loc;
            cx.next();

            let name = expect_id(cx);

            expect(Token::Lparen, cx);
            let params = parse_exprlist(arena, typevars, cx);
            expect(Token::Rparen, cx);

            let e = Expr::Macro(name, params);
            arena.add(e, loc)
        }
        _ => {
            cx.next();
            cx.err(String::from("Expected expression"));
            arena.add(Expr::Tuple(vec![]), cx.lex.loc)
        }
    }
}

fn parse_exprlist(arena: &mut ExprArena, typevars: &[Name], cx: &mut ParseContext) -> Vec<ExprID> {
    let mut r = vec![];

    loop {
        r.push(parse_lambda(arena, typevars, cx));

        if cx.lex.tok != Token::Comma {
            break;
        }

        cx.next();
    }

    r
}

fn parse_array_literal(arena: &mut ExprArena, typevars: &[Name], cx: &mut ParseContext) -> ExprID {
    let loc = cx.lex.loc;
    expect(Token::Lbracket, cx);
    let mut r = vec![];

    while cx.lex.tok != Token::Rbracket && cx.lex.tok != Token::End {
        r.push(parse_lambda(arena, typevars, cx));

        if cx.lex.tok == Token::Comma {
            cx.next();
        } else if cx.lex.tok == Token::Semi {
            cx.next();
            let count = parse_expr(arena, typevars, cx);
            let e = Expr::Array(r[0], count);
            expect(Token::Rbracket, cx);
            return arena.add(e, loc);
        } else if cx.lex.tok == Token::Rbracket {
            break;
        } else {
            cx.err(String::from("Expected comma or semicolon in array literal"));
            cx.next();
        }
    }

    cx.next();

    arena.add(Expr::ArrayLiteral(r), loc)
}

/// Skip past a reserved keyword and any following braced block.
fn skip_reserved(cx: &mut ParseContext) {
    cx.next();
    let mut depth = 0;
    loop {
        match cx.lex.tok {
            Token::Lbrace => {
                depth += 1;
                cx.next();
            }
            Token::Rbrace if depth > 0 => {
                depth -= 1;
                cx.next();
                if depth == 0 {
                    break;
                }
            }
            Token::Endl | Token::End if depth == 0 => break,
            Token::End => break,
            _ => cx.next(),
        }
    }
}

fn parse_stmt(arena: &mut ExprArena, typevars: &[Name], cx: &mut ParseContext) -> ExprID {
    let loc = cx.lex.loc;
    if cx.too_deep() {
        return arena.add(Expr::Error, loc);
    }
    match &cx.lex.tok {
        Token::Var => {
            // Capture the location of the `var` keyword: cx.lex.loc has moved
            // past the initializer by the time the expression is added, which
            // would anchor diagnostics to the following line.
            let loc = cx.lex.loc;
            cx.next();
            let name = expect_id(cx);

            if cx.lex.tok == Token::Assign {
                cx.next();
                let e = parse_lambda(arena, typevars, cx);
                arena.add(Expr::Var(name, Some(e), None), loc)
            } else if cx.lex.tok == Token::Colon {
                cx.next();
                let t = parse_type(typevars, cx);
                arena.add(Expr::Var(name, None, Some(t)), loc)
            } else {
                cx.err(String::from("expected assignment or type"));
                arena.add(Expr::Var(name, None, None), loc)
            }
        }
        Token::Let => {
            let loc = cx.lex.loc;
            cx.next();
            let name = expect_id(cx);

            if cx.lex.tok == Token::Assign {
                cx.next();
                let e = parse_lambda(arena, typevars, cx);
                arena.add(Expr::Let(name, e, None), loc)
            } else {
                cx.err(String::from("expected assignment or type"));
                arena.add(Expr::Error, loc)
            }
        }
        Token::Arena => {
            cx.err(String::from("arena is reserved for future use"));
            skip_reserved(cx);
            arena.add(Expr::Error, cx.lex.loc)
        }
        Token::While => {
            cx.next();
            let cond = parse_expr(arena, typevars, cx);
            let body = parse_block(arena, typevars, cx);
            arena.add(Expr::While(cond, body), cx.lex.loc)
        }
        Token::Return => {
            let loc = cx.lex.loc;
            cx.next();
            // A bare `return` returns an empty block, which has type void, so
            // later passes don't need a separate case for it.
            let e = match cx.lex.tok {
                Token::Endl | Token::Semi | Token::Rbrace | Token::End => {
                    arena.add(Expr::Block(vec![]), loc)
                }
                _ => parse_expr(arena, typevars, cx),
            };
            arena.add(Expr::Return(e), loc)
        }
        Token::Break => {
            let loc = cx.lex.loc;
            cx.next();
            arena.add(Expr::Break, loc)
        }
        Token::Continue => {
            let loc = cx.lex.loc;
            cx.next();
            arena.add(Expr::Continue, loc)
        }
        Token::Assume => {
            let loc = cx.lex.loc;
            let file = loc.file.as_str();
            if file != "<stdlib>" && file != "<prelude>" {
                cx.err(String::from(
                    "assume is only allowed in the standard library or prelude",
                ));
            }
            cx.next();
            let cond = parse_expr(arena, typevars, cx);
            arena.add(Expr::Assume(cond), loc)
        }
        Token::Defer => {
            cx.err(String::from("defer is reserved for future use"));
            skip_reserved(cx);
            arena.add(Expr::Error, cx.lex.loc)
        }
        Token::Atomic => {
            cx.err(String::from("atomic is reserved for future use"));
            skip_reserved(cx);
            arena.add(Expr::Error, cx.lex.loc)
        }
        Token::For => {
            cx.next();
            let var = expect_id(cx);
            expect(Token::In, cx);
            let start = parse_expr(arena, typevars, cx);
            expect(Token::Range, cx);
            let end = parse_expr(arena, typevars, cx);
            let body = parse_block(arena, typevars, cx);
            arena.add(
                Expr::For {
                    var,
                    start,
                    end,
                    body,
                },
                cx.lex.loc,
            )
        }
        _ => parse_expr(arena, typevars, cx),
    }
}

fn parse_block(arena: &mut ExprArena, typevars: &[Name], cx: &mut ParseContext) -> ExprID {
    let loc = cx.lex.loc;
    if cx.too_deep() {
        return arena.add(Expr::Error, loc);
    }
    let mut r = vec![];
    expect(Token::Lbrace, cx);

    loop {
        skip_newlines(cx.lex);

        if cx.lex.tok == Token::Rbrace {
            break;
        }

        r.push(parse_stmt(arena, typevars, cx));

        // Statements are separated by newlines or semicolons. Semicolons let
        // multiple statements share a line.
        if cx.lex.tok != Token::Endl && cx.lex.tok != Token::Semi {
            break;
        }

        cx.next();
    }

    cx.next();

    arena.add(Expr::Block(r), loc)
}

fn parse_fieldlist(typevars: &[Name], cx: &mut ParseContext) -> Vec<Field> {
    let mut r = vec![];

    skip_newlines(cx.lex);

    while cx.lex.tok != Token::Rbrace && cx.lex.tok != Token::End {
        skip_newlines(cx.lex);

        let loc = cx.lex.loc;
        let name = expect_id(cx);

        expect(Token::Colon, cx);

        let ty = parse_type(typevars, cx);
        r.push(Field { name, ty, loc });

        skip_newlines(cx.lex);

        if cx.lex.tok != Token::Comma {
            break;
        }

        cx.next();
    }

    r
}

fn parse_caselist(cx: &mut ParseContext) -> Vec<Name> {
    let mut r = vec![];

    loop {
        if let Token::Id(name) = cx.lex.tok {
            cx.next();
            r.push(name);
        }

        if cx.lex.tok != Token::Comma {
            break;
        }

        cx.next();

        skip_newlines(cx.lex);
    }

    r
}

fn parse_typevar_list(cx: &mut ParseContext) -> Vec<Name> {
    let mut r = vec![];
    expect(Token::Less, cx);

    loop {
        let name = expect_id(cx);
        r.push(name);

        if cx.lex.tok != Token::Comma {
            break;
        }

        cx.next();
    }

    expect_close_angle(cx);

    r
}

fn token_in(tok: &Token, set: &[Token]) -> bool {
    set.iter().any(|x| x == tok)
}

/// Collect all size-variable names from a type by scanning for ArraySize::Var.
fn collect_size_vars_in_type(ty: TypeID, out: &mut Vec<Name>) {
    match &*ty {
        Type::Array(elem, ArraySize::Var(name)) => {
            if !out.contains(name) {
                out.push(*name);
            }
            collect_size_vars_in_type(*elem, out);
        }
        Type::Array(elem, _) | Type::Reference(elem) => collect_size_vars_in_type(*elem, out),
        Type::Tuple(vs) => vs.iter().for_each(|t| collect_size_vars_in_type(*t, out)),
        Type::Func(a, b) => {
            collect_size_vars_in_type(*a, out);
            collect_size_vars_in_type(*b, out);
        }
        Type::Name(_, ps) => ps.iter().for_each(|t| collect_size_vars_in_type(*t, out)),
        _ => {}
    }
}

fn parse_func_decl(name: Name, cx: &mut ParseContext) -> FuncDecl {
    let mut params = vec![];
    let mut all_vars = vec![];
    let mut constraints = vec![];
    let mut requires = vec![];
    let loc = cx.lex.loc;
    let mut arena = ExprArena::new();
    cx.start_arena();

    if cx.lex.tok == Token::Less {
        all_vars = parse_typevar_list(cx);
    }

    if cx.lex.tok == Token::Lparen {
        expect(Token::Lparen, cx);
        params = parse_paramlist(&all_vars, cx);
        expect(Token::Rparen, cx);
    }

    skip_newlines(cx.lex);

    let mut ret = mk_type(Type::Void);
    if cx.lex.tok == Token::Arrow {
        cx.next();
        ret = parse_type(&all_vars, cx);
    }

    skip_newlines(cx.lex);

    if cx.lex.tok == Token::Where {
        cx.next();

        while !token_in(
            &cx.lex.tok,
            &[Token::Lbrace, Token::Rbrace, Token::Endl, Token::End],
        ) {
            let interface_name = expect_id(cx);
            let typevars = parse_typevar_list(cx);
            constraints.push(InterfaceConstraint {
                interface_name,
                typevars,
            })
        }
    }

    skip_newlines(cx.lex);

    // Parse zero or more `require <expr>` clauses.
    while cx.lex.tok == Token::Require {
        cx.next();
        let cond = parse_expr(&mut arena, &all_vars, cx);
        requires.push(cond);
        skip_newlines(cx.lex);
    }

    // Separate size vars (used as array sizes) from type vars.
    let mut size_vars: Vec<Name> = vec![];
    for param in &params {
        if let Some(ty) = param.ty {
            collect_size_vars_in_type(ty, &mut size_vars);
        }
    }
    collect_size_vars_in_type(ret, &mut size_vars);
    let typevars: Vec<Name> = all_vars
        .iter()
        .filter(|n| !size_vars.contains(n))
        .cloned()
        .collect();

    let mut body = None;
    if cx.lex.tok == Token::Lbrace {
        body = Some(parse_block(&mut arena, &all_vars, cx));
    }

    skip_newlines(cx.lex);

    FuncDecl {
        name,
        typevars,
        size_vars,
        params,
        body,
        ret,
        constraints,
        requires,
        loc,
        arena,
        types: vec![],
        closure_vars: vec![],
        proven_indices: Vec::new(),
        checked_requires: Vec::new(),
        is_extern: false,
    }
}

fn parse_interface(cx: &mut ParseContext) -> Decl {
    let loc = cx.lex.loc;
    cx.next();

    let name = expect_id(cx);

    skip_newlines(cx.lex);

    let mut typevars = vec![];

    if cx.lex.tok == Token::Less {
        typevars = parse_typevar_list(cx);
    }

    expect(Token::Lbrace, cx);

    skip_newlines(cx.lex);

    let mut funcs = vec![];

    while cx.lex.tok != Token::Rbrace && cx.lex.tok != Token::End {
        let name = expect_id(cx);
        funcs.push(parse_func_decl(name, cx));
        skip_newlines(cx.lex);
    }

    cx.next();

    let mut iface = Interface {
        name,
        typevars,
        funcs,
        loc,
    };

    iface.subst_typevars();

    Decl::Interface(iface)
}

fn parse_decl(cx: &mut ParseContext) -> Option<Decl> {
    Some(match cx.lex.tok.clone() {
        Token::Extern => {
            // Extern function declaration: extern fn name(params) -> ret
            cx.next();
            expect(Token::Fn, cx);
            let name = expect_id(cx);
            let mut decl = parse_func_decl(name, cx);
            if decl.body.is_some() {
                cx.err("extern functions cannot have a body".to_string());
            }
            decl.body = None;
            decl.is_extern = true;
            Decl::Func(decl)
        }
        Token::Fn => {
            // Function declaration with optional `fn` keyword.
            cx.next();
            let name = expect_id(cx);
            Decl::Func(parse_func_decl(name, cx))
        }
        Token::Id(name) => {
            // Function declaration.
            cx.next();
            Decl::Func(parse_func_decl(name, cx))
        }
        Token::Macro => {
            // Macro declaration.
            cx.next();

            let name = expect_id(cx);

            Decl::Macro(parse_func_decl(name, cx))
        }
        Token::Struct => {
            // Struct delcaration.
            cx.next();

            let name = expect_id(cx);

            let mut typevars = vec![];
            if cx.lex.tok == Token::Less {
                typevars = parse_typevar_list(cx);
            }

            expect(Token::Lbrace, cx);
            let fields = parse_fieldlist(&typevars, cx);
            expect(Token::Rbrace, cx);

            Decl::Struct(StructDecl {
                name,
                typevars,
                fields,
            })
        }
        Token::Enum => {
            cx.next();

            let name = expect_id(cx);

            expect(Token::Lbrace, cx);
            let cases = parse_caselist(cx);
            expect(Token::Rbrace, cx);

            Decl::Enum { name, cases }
        }
        Token::Var => {
            let loc = cx.lex.loc;
            cx.next();

            let name = expect_id(cx);

            let mut typevars = vec![];
            if cx.lex.tok == Token::Less {
                typevars = parse_typevar_list(cx);
            }

            expect(Token::Colon, cx);

            let ty = parse_type(&typevars, cx);

            // Which globals the host writes is set later, from what the host
            // tells the compiler; until then assume the worst.
            Decl::Global {
                name,
                typevars,
                ty,
                loc,
                host_written: true,
            }
        }
        Token::Assume => {
            let loc = cx.lex.loc;
            let file = loc.file.as_str();
            if file != "<stdlib>" && file != "<prelude>" {
                cx.err(String::from(
                    "assume is only allowed in the standard library or prelude",
                ));
            }
            cx.next();
            let mut arena = ExprArena::new();
            cx.start_arena();
            let cond = parse_expr(&mut arena, &[], cx);
            Decl::Assume { arena, cond }
        }
        Token::Const => {
            cx.next();
            let name = expect_id(cx);
            expect(Token::Assign, cx);
            let value_loc = cx.lex.loc;
            let value = match cx.lex.tok {
                Token::Integer(n, None) => {
                    cx.next();
                    n
                }
                Token::Integer(_, Some(_)) => {
                    cx.err(String::from("integer const cannot have a suffix"));
                    cx.next();
                    0
                }
                Token::IntegerTooLarge(digits) => {
                    cx.err(format!("integer literal {} is too large", digits));
                    cx.next();
                    0
                }
                Token::Minus => {
                    cx.next();
                    if let Token::Integer(n, None) = cx.lex.tok {
                        cx.next();
                        -n
                    } else if let Token::Integer(_, Some(_)) = cx.lex.tok {
                        cx.err(String::from("integer const cannot have a suffix"));
                        cx.next();
                        0
                    } else if let Token::IntegerTooLarge(digits) = cx.lex.tok {
                        cx.err(format!("integer literal {} is too large", digits));
                        cx.next();
                        0
                    } else {
                        cx.err(String::from("Expected integer value for const"));
                        0
                    }
                }
                _ => {
                    cx.err(String::from("Expected integer value for const"));
                    cx.next();
                    0
                }
            };
            // Consts are substituted as i32 literals, so check the range here,
            // once, rather than let each use wrap.
            if value < i32::MIN as i64 || value > i32::MAX as i64 {
                cx.err_at(value_loc, format!("const {name} = {value} is out of range for i32"));
            }
            cx.consts.insert(name, value);
            Decl::Const { name, value }
        }
        Token::Interface => parse_interface(cx),
        Token::Defer | Token::Arena | Token::Atomic => {
            let name = match cx.lex.tok {
                Token::Defer => "defer",
                Token::Arena => "arena",
                _ => "atomic",
            };
            cx.err(format!("{} is reserved for future use", name));
            skip_reserved(cx);
            return None;
        }
        _ => {
            cx.err(format!("Expected declaration, got {:?}", cx.lex.tok));
            cx.next();
            return None;
        }
    })
}

fn skip_newlines(lexer: &mut Lexer) {
    while lexer.tok == Token::Endl {
        lexer.next();
    }
}

/// Parser entry point for a single file.
///
/// Note that parsing is only incremental on file-granularity, but salsa is
/// smart enough to avoid invoking type-checking for everything in the file
/// in most cases.
pub fn parse_program(lex: &mut Lexer, errors: &mut Vec<ParseError>) -> Vec<Decl> {
    parse_program_with_directives(lex, errors).0
}

/// File-level settings a script asks for with directives: lines like
/// `@dynamic_checks` before its first declaration.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Hash)]
pub struct Directives {
    /// `@dynamic_checks`: compile with dynamic checks
    /// (`Compiler::dynamic_checks`, docs/CHECKED_INDEXING.md).
    pub dynamic_checks: bool,
}

impl Directives {
    /// The directive lines that set these, as a script would write them.
    pub fn pretty_print(&self) -> Vec<&'static str> {
        let mut lines = vec![];
        if self.dynamic_checks {
            lines.push("@dynamic_checks");
        }
        lines
    }
}

/// Like `parse_program`, also returning the file's directives. A directive
/// is `@name` alone on a line, before any declaration (comments and blank
/// lines may come first). One after a declaration, or with an unknown name,
/// is a parse error and has no effect.
pub fn parse_program_with_directives(
    lex: &mut Lexer,
    errors: &mut Vec<ParseError>,
) -> (Vec<Decl>, Directives) {
    let mut decls = vec![];
    let mut directives = Directives::default();

    let mut cx = ParseContext::new(lex, errors);

    skip_newlines(cx.lex);

    while cx.lex.tok == Token::At {
        parse_directive(&mut cx, Some(&mut directives));
        skip_newlines(cx.lex);
    }

    while cx.lex.tok != Token::End {
        if cx.lex.tok == Token::At {
            cx.err("directives must come before any declaration".to_string());
            parse_directive(&mut cx, None);
        } else if let Some(decl) = parse_decl(&mut cx) {
            decls.push(decl);
        }
        skip_newlines(cx.lex);
    }

    (decls, directives)
}

/// Parses `@name` and the end of its line, recording it in `directives`
/// (if given) when the name is known.
fn parse_directive(cx: &mut ParseContext, directives: Option<&mut Directives>) {
    cx.next(); // `@`
    match cx.lex.tok {
        Token::Id(name) => {
            if &*name == "dynamic_checks" {
                if let Some(d) = directives {
                    d.dynamic_checks = true;
                }
            } else {
                cx.err(format!("unknown directive @{name}"));
            }
            cx.next();
        }
        _ => cx.err(format!("expected directive name after @, got {:?}", cx.lex.tok)),
    }
    if cx.lex.tok != Token::Endl && cx.lex.tok != Token::End {
        cx.err(format!("expected end of line after directive, got {:?}", cx.lex.tok));
    }
}

pub fn parse_program_str(str: &str, errors: &mut Vec<ParseError>) -> Vec<Decl> {
    let mut lexer = Lexer::new(str, "parse_program_str");
    lexer.next();
    parse_program(&mut lexer, errors)
}

#[cfg(test)]
mod tests {

    use super::*;

    fn type_parser(string: &str) -> TypeID {
        let mut lexer = Lexer::new(string, "parser tests");
        let mut errors = vec![];
        let mut cx = ParseContext::new(&mut lexer, &mut errors);
        cx.next();

        let t = parse_type(&[], &mut cx);
        assert!(errors.is_empty());
        t
    }

    fn test_type(string: &str, ty: TypeID) {
        assert_eq!(type_parser(string), ty);
    }

    #[test]
    fn test_parse_type() {
        let int8 = mk_type(Type::Int8);
        let int32 = mk_type(Type::Int32);
        let tup = mk_type(Type::Tuple(vec![int8]));
        let func = mk_type(Type::Func(tup, int8));
        test_type("void", mk_type(Type::Void));
        test_type("i8", int8);
        test_type("u8", mk_type(Type::UInt8));
        test_type("i32", int32);
        test_type("⟨T⟩", typevar("T"));
        test_type("typevar T", typevar("T"));
        test_type("[i32]", mk_type(Type::Slice(int32)));
        test_type("&i32", mk_type(Type::Reference(int32)));
        test_type("[i32; 4]", mk_type(Type::Array(int32, ArraySize::Known(4))));
        test_type("i8 -> i8", func);
        test_type("(i32)", int32);
        test_type("(i8 -> i8)", func);
        test_type("[i8 -> i8]", mk_type(Type::Slice(func)));
    }

    fn parse_fn<T: std::fmt::Debug>(
        string: &str,
        arena: &mut ExprArena,
        errors: &mut Vec<ParseError>,
        f: fn(arena: &mut ExprArena, typevars: &[Name], cx: &mut ParseContext) -> T,
    ) -> Result<T, ParseError> {
        println!("parsing: {}", string);
        let mut lexer = Lexer::new(&String::from(string), "parser tests");

        let mut cx = ParseContext::new(&mut lexer, errors);
        cx.next();

        let r = f(arena, &[], &mut cx);
        println!("{} ==> {:?}, arena: {:?}", string, r, arena);
        expect(Token::End, &mut cx);
        assert!(errors.is_empty());
        Ok(r)
    }

    fn test<T: std::fmt::Debug>(
        string: &str,
        f: fn(&mut ExprArena, &[Name], &mut ParseContext) -> T,
    ) {
        let mut arena = ExprArena::new();
        let mut errors = vec![];
        assert!(parse_fn(string, &mut arena, &mut errors, f).is_ok());
    }

    fn test_strings<T: std::fmt::Debug>(
        f: fn(&mut ExprArena, &[Name], cx: &mut ParseContext) -> T,
        strings: &[&str],
    ) {
        for string in strings {
            let mut arena = ExprArena::new();
            let mut errors = vec![];
            assert!(parse_fn(string, &mut arena, &mut errors, f).is_ok());
        }
    }

    #[test]
    fn test_parse() {
        test("x*y", parse_term);
        test("x+y", parse_sum);
        test("x-y", parse_sum);
        test("f()", parse_expr);
        test("f(x)", parse_expr);
        test("f(x, y)", parse_expr);
        test("f(x) + g(x)", parse_expr);
        test("x || y", parse_expr);
        test("| | x", parse_lambda);
        test("|x: i8| x", parse_lambda);
        test("|x| x", parse_lambda);
    }

    #[test]
    fn test_parse_atom() {
        test_strings(
            parse_atom,
            &[
                "x",
                "(x)",
                "42",
                "42u",
                "3.14159",
                ".something",
                "(1,2,3)",
                "'a'",
                "'\\n'",
                "[1,2,3]",
                "@my_macro(a,b)",
                "[0; x]",
            ],
        );
    }

    #[test]
    fn test_parse_stmt() {
        test_strings(
            parse_stmt,
            &[
                "x = y",
                "f(x)",
                "var x = y",
                "var x:i32",
                "let x = y",
                "let x = | | x",
                "let x = if x { a } else { b }",
                "let x = if x { a+b } else { b }",
                "if x { }",
                "if x { } else { }",
                "x",
                "{ x }",
                "return x",
                "assert(outer)",
                "a + 5",
                "f(a + 5)",
                "a == 5",
                "f(a == 5)",
                "assert(outer == 42)",
                "x[0]",
                "x.y",
                "x.0",
                "x.1",
                "(1,2).0",
                "a.array[0] = 'x'",
                "var t = true",
                "!x",
                "@my_macro(a,b)",
                "var b = [0; a.len]",
                "a = -b",
                "-a.y",
                "x as i8",
                "for x in 0 .. 5 { }",
            ],
        );
    }

    #[test]
    fn test_parse_block() {
        test_strings(
            parse_block,
            &[
                "{}",
                "{ }",
                "{ \n }",
                "{ x }",
                "{ x\n x }",
                "{ x \n x }",
                "{ x \n\n x }",
                "{ x = y }",
                "{ f(x) }",
                "{ x = y\n z = w }",
                "{ f(x)\n g(y) }",
                "{ var x = y\n var z = w }",
                "{ x; y }",
                "{ x; }",
                "{ x;\n y }",
                "{ x = y; z = w }",
                "{ var x = y; var z = w; f(x) }",
                "{ while x { y; z }; w }",
            ],
        );
    }

    #[test]
    fn test_parse_decl() {
        test_strings(
            |_arena, _, cx| parse_decl(cx),
            &[
                "f(){}",
                "f(x: i8) { g(x) }",
                "f(x: i8) -> i8 { g(x) }",
                "f(x: i8) -> (i8 -> i8) { }",
                "f(x: i8, y: i8) { g(x) }",
                "f(x: i8,\n y: i8) { g(x) }",
                "f(x: i8 -> i8) { }",
                "f<T>() { }",
                "f<T>() where MyInterface<T> { }",
                "f<T>() where MyInterface<T> AnotherInterface<T> { }",
                "f<T0, T1>() where MyInterface<T0, T1> { }",
                "f<T0, T1>(a: T0, b: T1) where MyInterface<T0, T1> { }",
                "f<T>() -> i8 where MyInterface<T> { }",
                "test {}",
                "f()",
                "struct x { }",
                "struct x { \n }",
                "struct x { x: i8 }",
                "struct x { x: i8\n }",
                "struct x { x: i8, y: i8 }",
                "struct x { x: i8\n, y: i8 }",
                "struct x<T> { }",
                "struct x { y: typevar T }",
                "enum x { }",
                "enum x { a, b, c }",
                "enum x { a,\nb }",
                "fn f(){}",
                "fn f(x: i8) { g(x) }",
                "fn f(x: i8) -> i8 { g(x) }",
                "fn f<T>() { }",
                "macro m() { }",
                "interface x { }",
                "interface x { f(x: i8) }",
                "interface Compare {
                    cmp(lhs: typevar A, rhs: typevar A) -> i32
                }",
                "interface Compare<A> {
                    cmp(lhs: typevar A, rhs: typevar A) -> i32
                }",
            ],
        );
    }

    fn directives_of(src: &str) -> (Directives, usize) {
        let mut lexer = Lexer::new(src, "directive tests");
        lexer.next();
        let mut errors = vec![];
        let (_, d) = parse_program_with_directives(&mut lexer, &mut errors);
        (d, errors.len())
    }

    #[test]
    fn test_directives() {
        let on = Directives { dynamic_checks: true };
        assert_eq!(directives_of("main { }"), (Directives::default(), 0));
        assert_eq!(directives_of("@dynamic_checks\nmain { }"), (on, 0));
        assert_eq!(directives_of("// c\n\n@dynamic_checks\n\nmain { }"), (on, 0));
        assert_eq!(directives_of("@dynamic_checks"), (on, 0));
        // After a declaration: an error, and ignored.
        assert_eq!(
            directives_of("main { }\n@dynamic_checks\n"),
            (Directives::default(), 1)
        );
        assert_eq!(on.pretty_print(), vec!["@dynamic_checks"]);
        assert!(Directives::default().pretty_print().is_empty());
        assert_eq!(directives_of("@bogus\nmain { }").1, 1);
        assert_eq!(directives_of("@\nmain { }").1, 1);
        assert_eq!(directives_of("@ 3\nmain { }").1 > 0, true);
    }

    #[test]
    fn test_parse_program() {
        test_strings(
            |_, _, cx| parse_program(cx.lex, cx.errors),
            &["", "\n", "\nf()", "f(){} g(){}", "f(){}\n g(){}", "f()\n{}"],
        );
    }

    // --- Round-trip tests: parse → pretty-print → re-parse → pretty-print, compare ---

    /// Parse source, pretty-print, re-parse, pretty-print again, assert equal.
    fn assert_round_trip(src: &str) {
        // First parse.
        let mut errors1 = vec![];
        let decls1 = parse_program_str(src, &mut errors1);
        assert!(errors1.is_empty(), "first parse failed: {:?}", errors1);

        // Pretty-print.
        let printed1: String = decls1
            .iter()
            .map(|d| d.pretty_print())
            .collect::<Vec<_>>()
            .join("\n");

        // Re-parse the pretty-printed output.
        let mut errors2 = vec![];
        let decls2 = parse_program_str(&printed1, &mut errors2);
        assert!(
            errors2.is_empty(),
            "re-parse of pretty-printed output failed: {:?}\n--- pretty-printed ---\n{}",
            errors2,
            printed1
        );

        // Pretty-print the second parse.
        let printed2: String = decls2
            .iter()
            .map(|d| d.pretty_print())
            .collect::<Vec<_>>()
            .join("\n");

        // The two pretty-printed forms must be identical (idempotent).
        assert_eq!(
            printed1, printed2,
            "round-trip not idempotent:\n--- first ---\n{}\n--- second ---\n{}",
            printed1, printed2
        );
    }

    #[test]
    fn round_trip_functions() {
        assert_round_trip("f() {}");
        assert_round_trip("f(x: i32) { x }");
        assert_round_trip("f(x: i32) → i32 { x + 1 }");
        assert_round_trip("f(x: i32, y: i32) → i32 { x + y }");
    }

    #[test]
    fn round_trip_generics() {
        assert_round_trip("f<T>() {}");
        assert_round_trip("f<T>(x: ⟨T⟩) → ⟨T⟩ { x }");
        assert_round_trip("f<T>() where MyInterface<T> {}");
    }

    #[test]
    fn round_trip_structs() {
        assert_round_trip("struct Point { x: i32, y: i32 }");
        assert_round_trip("struct Empty {}");
        assert_round_trip("struct Wrapper<T> { val: ⟨T⟩ }");
    }

    #[test]
    fn round_trip_enums() {
        assert_round_trip("enum Color { Red, Green, Blue }");
        assert_round_trip("enum Empty {}");
    }

    #[test]
    fn round_trip_interfaces() {
        assert_round_trip("interface Eq<A> {\n    eq(a: ⟨A⟩, b: ⟨A⟩) → bool\n}");
    }

    #[test]
    fn round_trip_expressions() {
        assert_round_trip("f() {\n    let x = 42\n    var y: i32\n    y = x + 1\n}");
        assert_round_trip(
            "f(x: i32) {\n    if x > 0 {\n        x\n    } else {\n        0\n    }\n}",
        );
        assert_round_trip(
            "f() {\n    var a: [i32; 10]\n    for i in 0 .. 10 {\n        a[i] = i\n    }\n}",
        );
        assert_round_trip("f() {\n    var i = 0\n    while i < 10 {\n        i = i + 1\n    }\n}");
    }

    #[test]
    fn round_trip_lambdas() {
        assert_round_trip("f() {\n    let g = |x: i32| x + 1\n}");
    }

    #[test]
    fn round_trip_strings_and_chars() {
        assert_round_trip("f() {\n    let s = \"hello\"\n    let c = 'a'\n}");
    }

    #[test]
    fn round_trip_array_literals() {
        assert_round_trip("f() {\n    let a = [1, 2, 3]\n}");
    }

    #[test]
    fn round_trip_return() {
        assert_round_trip("f(x: i32) → i32 {\n    return x + 1\n}");
    }

    #[test]
    fn round_trip_globals() {
        assert_round_trip("var g: i32");
    }

    #[test]
    fn round_trip_multi_decl() {
        assert_round_trip(
            "struct Point {\n    x: f32,\n    y: f32\n}\ndist(a: Point, b: Point) → f32 {\n    0.0\n}",
        );
    }

    #[test]
    fn round_trip_const() {
        assert_round_trip("const SIZE = 4");
    }

    #[test]
    fn round_trip_const_with_array() {
        assert_round_trip("const N = 10\nfn fill(a: [i32; 10]) → i32 {\n    a[0]\n}");
    }

    #[test]
    fn tuple_stops_at_enclosing_bracket_past_nesting_limit() {
        // Past the nesting limit, an element of `(` that starts at the
        // enclosing block's `}` is skipped without consuming anything. The
        // tuple loop used to report "expected Comma" forever there
        // (fuzz/regressions/parser/tuple-past-nesting-limit).
        // The `(` opens level MAX_NESTING_DEPTH + 1 (counting f's braces),
        // so its element is the first thing past the limit.
        let depth = MAX_NESTING_DEPTH as usize;
        let src = format!("fn f() {}({}", "{".repeat(depth), "}".repeat(depth));
        // The parser recurses once per level: give it the large stack the
        // compiler entry points do.
        let errors = std::thread::Builder::new()
            .stack_size(64 << 20)
            .spawn(move || {
                let mut errors = vec![];
                parse_program_str(&src, &mut errors);
                errors
            })
            .unwrap()
            .join()
            .unwrap();
        assert!(!errors.is_empty());
        assert!(errors.len() < 10, "{} errors: {:?}", errors.len(), &errors[..10]);
    }

    #[test]
    fn test_parse_const() {
        test_strings(
            |_arena, _, cx| parse_decl(cx),
            &["const N = 42", "const SIZE = 1024", "const NEG = -1"],
        );
    }
}
