use crate::defs::*;

#[derive(Clone, Copy, PartialEq, Debug)]
pub enum Token {
    Id(Name),
    Integer(i64, Option<IntLiteralSuffix>),
    Real(Name, Option<FloatLiteralSuffix>),
    InvalidNumberSuffix(Name),
    /// An integer literal too large for 64 bits (its digits).
    IntegerTooLarge(Name),
    Lparen,
    Rparen,
    Lbrace,
    Rbrace,
    Lbracket,
    Rbracket,
    Comma,
    Plus,
    Minus,
    Mult,
    Div,
    Power,
    Less,
    Leq,
    Greater,
    Geq,
    Lshift,
    Rshift,
    Cond,
    Colon,
    Semi,
    Equal,
    NotEqual,
    Assign,
    Dot,
    Range,
    Arrow,
    TokMod,
    Lmath,
    Rmath,
    If,
    Else,
    While,
    Var,
    Let,
    Defer,
    Atomic,
    Return,
    Break,
    Continue,
    Len,
    Struct,
    Enum,
    Macro,
    Void,
    Bool,
    Int8,
    UInt8,
    Int32,
    UInt32,
    Int64,
    Float32,
    Float64,
    Float32x4,
    Any,
    Arena,
    Ref,
    True,
    False,
    And,
    Or,
    Not,
    As,
    Char(char),
    String(Name),
    Pipe,
    At,
    Typevar,
    Interface,
    Where,
    Fn,
    Underscore,
    Ampersand,
    Tilde,
    Endl,
    For,
    In,
    Assume,
    Const,
    Extern,
    Require,
    End,
    Error,
}

/// Traditional-style lexer which operates on
/// a string and produces a stream of tokens.
#[derive(Debug)]
pub struct Lexer {
    /// The code string we're analyzing.
    code: String,

    /// Current index in code.
    pub i: usize,

    /// Index where the current line starts (for computing column).
    pub line_start: usize,

    /// Current token.
    pub tok: Token,

    /// Newlines consumed while lexing the current token (the newline of an
    /// `Endl`, or raw newlines inside a string literal). Applied to `loc.line`
    /// when the next token is lexed, so the current token keeps the line it
    /// started on.
    pub pending_lines: u32,

    /// Location of the current token.
    pub loc: Loc,
}

fn id_byte(b: u8) -> bool {
    b.is_ascii_alphanumeric() || b == b'_'
}

impl Lexer {
    pub fn new(code: &str, file: &str) -> Self {
        Lexer {
            code: String::from(code),
            i: 0,
            line_start: 0,
            tok: Token::Error,
            pending_lines: 0,
            loc: Loc {
                file: Name::new(file.into()),
                line: 1,
                col: 1,
            },
        }
    }

    /// Handle a newline. The resulting `Endl` token is located at the newline
    /// itself, on the line it terminates, so errors like "expected Rparen,
    /// got Endl" point at the end of the offending line. The line counter is
    /// advanced when the token after the `Endl` is lexed.
    fn handle_newline(&mut self) {
        self.loc.col = (self.i - self.line_start + 1) as u32;
        self.i += 1;
        self.line_start = self.i;
        self.pending_lines = 1;
    }

    fn _next(&mut self) -> Token {
        let bytes = self.code.as_bytes();
        let n = bytes.len();

        // The previous token consumed newlines: move on to the next line.
        if self.pending_lines > 0 {
            self.loc.line += self.pending_lines;
            self.loc.col = 1;
            self.pending_lines = 0;
        }

        // Skip whitespace.
        while self.i < n && bytes[self.i].is_ascii_whitespace() {
            if bytes[self.i] == b'\n' {
                self.handle_newline();
                return Token::Endl;
            }
            self.i += 1;
        }

        // Comments.
        if self.i + 1 < n && bytes[self.i] == b'/' && bytes[self.i + 1] == b'/' {
            self.i += 2;
            while self.i < n {
                if bytes[self.i] == b'\n' {
                    self.handle_newline();
                    return Token::Endl;
                }
                self.i += 1
            }
        }

        // End of string.
        if self.i == bytes.len() {
            return Token::End;
        }

        // Update column to reflect where this token starts.
        self.loc.col = (self.i - self.line_start + 1) as u32;

        // Identifier.
        if bytes[self.i].is_ascii_alphabetic() || bytes[self.i] == b'_' {
            let mut id = String::new();
            while self.i < n && id_byte(bytes[self.i]) {
                id.push(bytes[self.i] as char);
                self.i += 1;
            }

            // Check against keywords.
            return match id.as_str() {
                "if" => Token::If,
                "else" => Token::Else,
                "while" => Token::While,
                "void" => Token::Void,
                "i8" => Token::Int8,
                "u8" => Token::UInt8,
                "i32" => Token::Int32,
                "u32" => Token::UInt32,
                "f32" => Token::Float32,
                "f64" => Token::Float64,
                "f32x4" => Token::Float32x4,
                "var" => Token::Var,
                "let" => Token::Let,
                "return" => Token::Return,
                "break" => Token::Break,
                "continue" => Token::Continue,
                "struct" => Token::Struct,
                "enum" => Token::Enum,
                "arena" => Token::Arena,
                "bool" => Token::Bool,
                "true" => Token::True,
                "false" => Token::False,
                "macro" => Token::Macro,
                "typevar" => Token::Typevar,
                "interface" => Token::Interface,
                "where" => Token::Where,
                "as" => Token::As,
                "fn" => Token::Fn,
                "_" => Token::Underscore,
                "defer" => Token::Defer,
                "atomic" => Token::Atomic,
                "for" => Token::For,
                "in" => Token::In,
                "assume" => Token::Assume,
                "const" => Token::Const,
                "extern" => Token::Extern,
                "require" => Token::Require,
                _ => Token::Id(Name::str(&id)),
            };
        }

        // Numbers (must start with a digit, not a dot, to support tuple.0 indexing).
        if bytes[self.i].is_ascii_digit() {
            let start = self.i;
            let mut fraction = false;

            while self.i < n {
                if bytes[self.i] == b'.' {
                    if fraction {
                        break;
                    }
                    fraction = true
                } else if !bytes[self.i].is_ascii_digit() {
                    break;
                }

                self.i += 1;
            }

            let number_end = self.i;

            if self.i < n && bytes[self.i].is_ascii_alphabetic() {
                let suffix_start = self.i;
                while self.i < n && id_byte(bytes[self.i]) {
                    self.i += 1;
                }

                let suffix = &self.code[suffix_start..self.i];
                return if fraction {
                    match suffix {
                        "f32" => Token::Real(
                            Name::new(self.code[start..number_end].into()),
                            Some(FloatLiteralSuffix::F32),
                        ),
                        "f64" => Token::Real(
                            Name::new(self.code[start..number_end].into()),
                            Some(FloatLiteralSuffix::F64),
                        ),
                        _ => Token::InvalidNumberSuffix(Name::str(suffix)),
                    }
                } else {
                    match suffix {
                        "i32" => match self.code[start..number_end].parse() {
                            Ok(value) => Token::Integer(value, Some(IntLiteralSuffix::I32)),
                            Err(_) => Token::IntegerTooLarge(Name::str(&self.code[start..number_end])),
                        },
                        // `u` is accepted as a normalized alias for `u32`.
                        "u" | "u32" => match self.code[start..number_end].parse() {
                            Ok(value) => Token::Integer(value, Some(IntLiteralSuffix::U32)),
                            Err(_) => Token::IntegerTooLarge(Name::str(&self.code[start..number_end])),
                        },
                        _ => Token::InvalidNumberSuffix(Name::str(suffix)),
                    }
                };
            }

            return if fraction {
                Token::Real(Name::new(self.code[start..self.i].into()), None)
            } else if let Ok(int_value) = self.code[start..self.i].parse() {
                Token::Integer(int_value, None)
            } else {
                Token::IntegerTooLarge(Name::str(&self.code[start..self.i]))
            };
        }

        // Strings.
        if bytes[self.i] == b'"' {
            self.i += 1;
            let mut s = String::new();
            while self.i < n && bytes[self.i] != b'"' {
                if bytes[self.i] == b'\\' {
                    self.i += 1;
                    if self.i >= n {
                        return Token::Error;
                    }
                    match bytes[self.i] {
                        b'\\' => s.push('\\'),
                        b'n' => s.push('\n'),
                        b't' => s.push('\t'),
                        b'r' => s.push('\r'),
                        b'0' => s.push('\0'),
                        b'"' => s.push('"'),
                        _ => return Token::Error,
                    }
                } else {
                    if bytes[self.i] == b'\n' {
                        self.pending_lines += 1;
                        self.line_start = self.i + 1;
                    }
                    s.push(bytes[self.i] as char);
                }
                self.i += 1;
            }

            if self.i == n {
                return Token::Error;
            }

            self.i += 1;

            return Token::String(Name::new(s));
        }

        if bytes[self.i] == b'\'' {
            let mut tok = Token::Error;
            self.i += 1;

            if self.i + 1 >= n {
                return Token::Error;
            }

            if bytes[self.i] == b'\\' {
                self.i += 1;
                match bytes[self.i] {
                    b'\\' => tok = Token::Char('\\'),
                    b'n' => tok = Token::Char('\n'),
                    b't' => tok = Token::Char('\t'),
                    b'r' => tok = Token::Char('\r'),
                    b'0' => tok = Token::Char('\0'),
                    b'\'' => tok = Token::Char('\''),
                    _ => {}
                }
            } else {
                tok = Token::Char(bytes[self.i] as char);
            }

            self.i += 1;

            if self.i < n && bytes[self.i] == b'\'' {
                self.i += 1;
                return tok;
            } else {
                return Token::Error;
            }
        }

        let c = bytes[self.i] as char;
        self.i += 1;
        match c {
            '(' => Token::Lparen,
            ')' => Token::Rparen,
            '[' => Token::Lbracket,
            ']' => Token::Rbracket,
            '{' => Token::Lbrace,
            '}' => Token::Rbrace,
            ',' => Token::Comma,
            '+' => Token::Plus,
            '-' => {
                if self.i < n && bytes[self.i] == b'>' {
                    self.i += 1;
                    Token::Arrow
                } else {
                    Token::Minus
                }
            }
            '*' => Token::Mult,
            '/' => Token::Div,
            '%' => Token::TokMod,
            '^' => Token::Power,
            '?' => Token::Cond,
            ':' => Token::Colon,
            ';' => Token::Semi,
            '.' => {
                if self.i < n && bytes[self.i] == b'.' {
                    self.i += 1;
                    Token::Range
                } else {
                    Token::Dot
                }
            }
            '|' => {
                if self.i < n && bytes[self.i] == b'|' {
                    self.i += 1;
                    Token::Or
                } else {
                    Token::Pipe
                }
            }
            '&' => {
                if self.i < n && bytes[self.i] == b'&' {
                    self.i += 1;
                    Token::And
                } else {
                    Token::Ampersand
                }
            }
            '@' => Token::At,
            '~' => Token::Tilde,
            '<' => {
                if self.i < n && bytes[self.i] == b'=' {
                    self.i += 1;
                    Token::Leq
                } else if self.i < n && bytes[self.i] == b'<' {
                    self.i += 1;
                    Token::Lshift
                } else {
                    Token::Less
                }
            }
            '>' => {
                if self.i < n && bytes[self.i] == b'=' {
                    self.i += 1;
                    Token::Geq
                } else if self.i < n && bytes[self.i] == b'>' {
                    self.i += 1;
                    Token::Rshift
                } else {
                    Token::Greater
                }
            }
            '=' => {
                if self.i < n && bytes[self.i] == b'=' {
                    self.i += 1;
                    Token::Equal
                } else {
                    Token::Assign
                }
            }
            '!' => {
                if self.i < n && bytes[self.i] == b'=' {
                    self.i += 1;
                    Token::NotEqual
                } else {
                    Token::Not
                }
            }
            '\u{e2}' => {
                // Do we have enough?
                if self.i + 1 >= n {
                    return Token::Error;
                }

                if bytes[self.i] == 159 {
                    if bytes[self.i + 1] == 168 {
                        self.i += 2;
                        Token::Lmath
                    } else if bytes[self.i + 1] == 169 {
                        self.i += 2;
                        Token::Rmath
                    } else {
                        Token::Error
                    }
                } else if bytes[self.i] == 134 {
                    if bytes[self.i + 1] == 146 {
                        self.i += 2;
                        Token::Arrow
                    } else {
                        Token::Error
                    }
                } else if bytes[self.i] == 139 {
                    if bytes[self.i + 1] == 133 {
                        self.i += 2;
                        Token::Mult
                    } else {
                        Token::Error
                    }
                } else {
                    Token::Error
                }
            }
            _ => Token::Error,
        }
    }

    /// Advance the lexer to the next token.
    pub fn next(&mut self) {
        self.tok = self._next();
    }
}

#[cfg(test)]
mod tests {

    use super::*;

    fn tokens(expr: &str) -> Vec<Token> {
        let mut lex = Lexer::new(&String::from(expr), "test_lexer");

        let mut toks = vec![];
        lex.next();
        while lex.tok != Token::End {
            toks.push(lex.tok.clone());
            lex.next();
        }
        toks
    }

    fn id(s: &str) -> Token {
        Token::Id(Name::new(s.into()))
    }

    /// Lexes `code` and returns each token with its (line, col).
    fn located(code: &str) -> Vec<(Token, u32, u32)> {
        let mut lex = Lexer::new(code, "test_lexer");
        let mut out = vec![];
        lex.next();
        while lex.tok != Token::End {
            out.push((lex.tok.clone(), lex.loc.line, lex.loc.col));
            lex.next();
        }
        out
    }

    #[test]
    fn test_token_locations() {
        use Token::*;

        // Endl sits at the newline on the line it ends; the line advances
        // for the following token.
        assert_eq!(
            located("foo(\n  x"),
            vec![
                (id("foo"), 1, 1),
                (Lparen, 1, 4),
                (Endl, 1, 5),
                (id("x"), 2, 3)
            ]
        );

        // Consecutive newlines, including blank lines with whitespace.
        assert_eq!(
            located("a\n\n  \nb"),
            vec![
                (id("a"), 1, 1),
                (Endl, 1, 2),
                (Endl, 2, 1),
                (Endl, 3, 3),
                (id("b"), 4, 1)
            ]
        );

        // A comment ends with its newline on the comment's line.
        assert_eq!(
            located("x // note\ny"),
            vec![(id("x"), 1, 1), (Endl, 1, 10), (id("y"), 2, 1)]
        );

        // Raw newlines inside a string literal advance the line for the
        // tokens that follow; the string itself keeps its opening line.
        assert_eq!(
            located("\"a\nbc\" x\n y"),
            vec![
                (String(Name::str("a\nbc")), 1, 1),
                (id("x"), 2, 5),
                (Endl, 2, 6),
                (id("y"), 3, 2),
            ]
        );

        // End right after a newline is on the new line.
        let mut lex = Lexer::new("x\n", "test_lexer");
        lex.next();
        lex.next();
        assert_eq!((lex.tok, lex.loc.line, lex.loc.col), (Endl, 1, 2));
        lex.next();
        assert_eq!((lex.tok, lex.loc.line, lex.loc.col), (End, 2, 1));
    }

    #[test]
    fn test_lexer() {
        use Token::*;
        assert_eq!(tokens(""), vec![]);
        assert_eq!(tokens(" "), vec![]);
        assert_eq!(tokens("\n"), vec![Endl]);
        assert_eq!(tokens("\n    \n"), vec![Endl, Endl]);
        assert_eq!(tokens("x"), vec![id("x")]);
        assert_eq!(tokens(" x "), vec![id("x")]);
        assert_eq!(tokens("_x"), vec![id("_x")]);
        assert_eq!(tokens("42"), vec![Integer(42, None)]);
        assert_eq!(tokens("42.0"), vec![Real(Name::str("42.0"), None)]);
        assert_eq!(tokens(".5"), vec![Dot, Integer(5, None)]);
        assert_eq!(
            tokens("42u"),
            vec![Integer(42, Some(IntLiteralSuffix::U32))]
        );
        assert_eq!(
            tokens("42u32"),
            vec![Integer(42, Some(IntLiteralSuffix::U32))]
        );
        assert_eq!(
            tokens("42i32"),
            vec![Integer(42, Some(IntLiteralSuffix::I32))]
        );
        assert_eq!(
            tokens("42.0f32"),
            vec![Real(Name::str("42.0"), Some(FloatLiteralSuffix::F32))]
        );
        assert_eq!(
            tokens("42.0f64"),
            vec![Real(Name::str("42.0"), Some(FloatLiteralSuffix::F64))]
        );
        assert_eq!(
            tokens("2 + 2"),
            vec![Integer(2, None), Plus, Integer(2, None)]
        );
        assert_eq!(
            tokens("2u + 2u"),
            vec![
                Integer(2, Some(IntLiteralSuffix::U32)),
                Plus,
                Integer(2, Some(IntLiteralSuffix::U32))
            ]
        );
        assert_eq!(tokens("foo()"), vec![id("foo"), Lparen, Rparen]);
        assert_eq!(tokens("x <= y"), vec![id("x"), Leq, id("y")]);
        assert_eq!(tokens("x >= y"), vec![id("x"), Geq, id("y")]);
        assert_eq!(tokens("x != y"), vec![id("x"), NotEqual, id("y")]);
        assert_eq!(tokens("."), vec![Dot]);
        assert_eq!(
            tokens("((x))"),
            vec![Lparen, Lparen, id("x"), Rparen, Rparen]
        );
        assert_eq!(tokens("1x"), vec![InvalidNumberSuffix(Name::str("x"))]);
        assert_eq!(
            tokens("99999999999999999999"),
            vec![IntegerTooLarge(Name::str("99999999999999999999"))]
        );
        assert_eq!(
            tokens("99999999999999999999u32"),
            vec![IntegerTooLarge(Name::str("99999999999999999999"))]
        );
        assert_eq!(tokens("1i8"), vec![InvalidNumberSuffix(Name::str("i8"))]);
        assert_eq!(tokens("1u8"), vec![InvalidNumberSuffix(Name::str("u8"))]);
        assert_eq!(tokens("1i64"), vec![InvalidNumberSuffix(Name::str("i64"))]);
        assert_eq!(tokens("1f64"), vec![InvalidNumberSuffix(Name::str("f64"))]);
        assert_eq!(tokens("1.0u"), vec![InvalidNumberSuffix(Name::str("u"))]);
        assert_eq!(tokens("void"), vec![Void]);
        assert_eq!(tokens("i8"), vec![Int8]);
        assert_eq!(tokens("u8"), vec![UInt8]);
        assert_eq!(tokens("i32"), vec![Int32]);
        assert_eq!(tokens("⟨"), vec![Lmath]);
        assert_eq!(tokens("⟩"), vec![Rmath]);
        assert_eq!(tokens("-"), vec![Minus]);
        assert_eq!(tokens("->"), vec![Arrow]);
        assert_eq!(tokens("→"), vec![Arrow]);
        assert_eq!(tokens("|"), vec![Pipe]);
        assert_eq!(tokens("return"), vec![Return]);
        assert_eq!(tokens("struct"), vec![Struct]);
        assert_eq!(tokens("macro"), vec![Macro]);
        assert_eq!(tokens("\"test\""), vec![Token::String(Name::str("test"))]);
        assert_eq!(
            tokens("\"test\" \n"),
            vec![Token::String(Name::str("test")), Endl]
        );
        assert_eq!(
            tokens("\"hello\\nworld\""),
            vec![Token::String(Name::str("hello\nworld"))]
        );
        assert_eq!(
            tokens("\"tab\\there\""),
            vec![Token::String(Name::str("tab\there"))]
        );
        assert_eq!(
            tokens("\"cr\\rhere\""),
            vec![Token::String(Name::str("cr\rhere"))]
        );
        assert_eq!(
            tokens("\"null\\0here\""),
            vec![Token::String(Name::str("null\0here"))]
        );
        assert_eq!(
            tokens("\"escaped\\\\backslash\""),
            vec![Token::String(Name::str("escaped\\backslash"))]
        );
        assert_eq!(
            tokens("\"escaped\\\"quote\""),
            vec![Token::String(Name::str("escaped\"quote"))]
        );
        assert_eq!(tokens("\"bad\\x\"")[0], Token::Error);
        assert_eq!(tokens(".name"), vec![Dot, id("name")]);
        assert_eq!(tokens("snake_case"), vec![id("snake_case")]);
        assert_eq!(tokens("fn"), vec![Fn]);
        assert_eq!(tokens("arena"), vec![Arena]);
        assert_eq!(tokens("atomic"), vec![Atomic]);
        assert_eq!(tokens("true"), vec![True]);
        assert_eq!(tokens("false"), vec![False]);
        assert_eq!(tokens("bool"), vec![Bool]);
        assert_eq!(tokens("⋅"), vec![Mult]);
        assert_eq!(tokens("'x'"), vec![Char('x')]);
        assert_eq!(tokens("'\\n'"), vec![Char('\n')]);
        assert_eq!(tokens("'\\t'"), vec![Char('\t')]);
        assert_eq!(tokens("'\\r'"), vec![Char('\r')]);
        assert_eq!(tokens("'\\0'"), vec![Char('\0')]);
        assert_eq!(tokens("'\\''"), vec![Char('\'')]);
        assert_eq!(tokens("'\\\\'"), vec![Char('\\')]);
        assert_eq!(tokens("!"), vec![Not]);
        assert_eq!(tokens("const"), vec![Const]);
        assert_eq!(tokens("x // comment"), vec![id("x")]);
        assert_eq!(tokens("// comment"), vec![]);
        tokens("]VV)y<)'");
        tokens("<qVyA]V<");
        tokens("'\\B");
        tokens("trueA[1|7777777777777777777777");
    }
}
