#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Span {
    pub line: u32,
    pub col: u32,
}

#[derive(Debug, Clone, PartialEq)]
pub enum Kind {
    Int(i128),
    Float(f64),
    Str(String),
    Sym(String),
    List(Vec<Sexp>),  // ( ... )  calls and forms
    Array(Vec<Sexp>), // [ ... ]
    Tuple(Vec<Sexp>), // { ... }
}

#[derive(Debug, Clone, PartialEq)]
pub struct Sexp {
    pub kind: Kind,
    pub span: Span,
}