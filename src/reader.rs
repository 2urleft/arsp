use crate::sexp::{Kind, Sexp, Span};
use std::{iter::Peekable, str::Chars};

pub fn parse(src: &str) -> Result<Vec<Sexp>, String> {
    let mut p = Parser { chars: src.chars().peekable(), line: 1, col: 1 };
    let mut out = Vec::new();
    loop {
        p.skip_ws();
        if p.peek().is_none() {
            break;
        }
        out.push(p.expr()?);
    }
    Ok(out)
}

struct Parser<'a> {
    chars: Peekable<Chars<'a>>,
    line: u32,
    col: u32,
}

impl<'a> Parser<'a> {
    fn peek(&mut self) -> Option<char> {
        self.chars.peek().copied()
    }

    // consume one char and keep line/col up to date
    fn bump(&mut self) -> Option<char> {
        let c = self.chars.next()?;
        if c == '\n' {
            self.line += 1;
            self.col = 1;
        } else {
            self.col += 1;
        }
        Some(c)
    }

    fn span(&self) -> Span {
        Span { line: self.line, col: self.col }
    }

    fn err<T>(&self, msg: impl Into<String>) -> Result<T, String> {
        Err(format!("{}:{}: {}", self.line, self.col, msg.into()))
    }

    fn skip_ws(&mut self) {
        while let Some(c) = self.peek() {
            if c.is_whitespace() {
                self.bump();
            } else if c == ';' {
                while let Some(c) = self.bump() {
                    if c == '\n' { break; }
                }
            } else {
                break;
            }
        }
    }

    fn expr(&mut self) -> Result<Sexp, String> {
        self.skip_ws();
        let span = self.span();
        let kind = match self.peek() {
            None => return self.err("unexpected end of input"),
            Some('(') => { self.bump(); Kind::List(self.seq(')', span)?) }
            Some('[') => { self.bump(); Kind::Array(self.seq(']', span)?) }
            Some('{') => { self.bump(); Kind::Tuple(self.seq('}', span)?) }
            Some(c @ (')' | ']' | '}')) => return self.err(format!("unexpected '{c}'")),
            Some('"') => self.string()?,
            Some(_) => self.atom(),
        };
        Ok(Sexp { kind, span })
    }

    fn seq(&mut self, close: char, open: Span) -> Result<Vec<Sexp>, String> {
        let mut items = Vec::new();
        loop {
            self.skip_ws();
            match self.peek() {
                None => {
                    return Err(format!("{}:{}: missing '{close}' to close the bracket opened here", open.line, open.col));
                }
                Some(c) if c == close => { self.bump(); return Ok(items); }
                _ => items.push(self.expr()?),
            }
        }
    }

    fn string(&mut self) -> Result<Kind, String> {
        let start = self.span();
        self.bump(); // opening quote
        let mut s = String::new();
        while let Some(c) = self.bump() {
            match c {
                '"' => return Ok(Kind::Str(s)),
                '\\' => match self.bump() {
                    Some('n') => s.push('\n'),
                    Some('t') => s.push('\t'),
                    Some('r') => s.push('\r'),
                    Some('0') => s.push('\0'),
                    Some('\\') => s.push('\\'),
                    Some('"') => s.push('"'),
                    Some('u') => {
                        // \u{1F600}: a character by its Unicode number
                        if self.bump() != Some('{') {
                            return self.err("expected '{' after \\u, like \\u{e9}");
                        }
                        let mut hex = String::new();
                        loop {
                            match self.bump() {
                                Some('}') => break,
                                Some(h) if h.is_ascii_hexdigit() && hex.len() < 6 => hex.push(h),
                                _ => return self.err("bad \\u{...} escape"),
                            }
                        }
                        match u32::from_str_radix(&hex, 16).ok().and_then(char::from_u32) {
                            Some(ch) => s.push(ch),
                            None => return self.err("not a valid character in \\u{...}"),
                        }
                    }
                    Some(other) => {
                        return self.err(format!("unknown escape '\\{other}' (the escapes are \\n \\t \\r \\0 \\\\ \\\" and \\u{{...}})"));
                    }
                    None => break,
                },
                _ => s.push(c),
            }
        }
        Err(format!("{}:{}: unterminated string (it starts here)", start.line, start.col))
    }

    fn atom(&mut self) -> Kind {
        let mut s = String::new();
        while let Some(c) = self.peek() {
            if c.is_whitespace() || "()[]{}\";".contains(c) { break; }
            s.push(c);
            self.bump();
        }
        if let Ok(i) = s.parse::<i128>() {
            Kind::Int(i)
        } else if s.bytes().any(|b| b.is_ascii_digit()) {
            // the digit check stops symbols like `inf` or `nan` becoming floats
            match s.parse::<f64>() {
                Ok(f) => Kind::Float(f),
                Err(_) => Kind::Sym(s),
            }
        } else {
            Kind::Sym(s)
        }
    }
}