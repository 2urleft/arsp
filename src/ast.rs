use crate::sexp::Span;
use std::collections::HashMap;
use std::fmt;

#[derive(Debug, Clone, PartialEq)]
pub enum Ty {
    I8, I16, I32, I64,
    U8, U16, U32, U64,
    F32, F64, Bool,
    Array(Box<Ty>),
    Tuple(Vec<Ty>),
    /// text: a run of bytes, normally UTF-8
    Str,
    /// (Option T): either (Some value) or None
    Option(Box<Ty>),
    /// a struct or enum declared with (struct ...) or (enum ...)
    Named(String),
    /// "the type of an expression that already had an error"; matches
    /// everything so one mistake doesn't cause a pile of follow-up errors
    Error,
}

impl Ty {
    pub fn is_int(&self) -> bool {
        matches!(self, Ty::I8 | Ty::I16 | Ty::I32 | Ty::I64 | Ty::U8 | Ty::U16 | Ty::U32 | Ty::U64)
    }

    pub fn is_float(&self) -> bool {
        matches!(self, Ty::F32 | Ty::F64)
    }

    pub fn is_numeric(&self) -> bool {
        self.is_int() || self.is_float()
    }

    /// smallest and largest value of an integer type (only meaningful if is_int)
    pub fn range(&self) -> (i128, i128) {
        match self {
            Ty::I8 => (i8::MIN as i128, i8::MAX as i128),
            Ty::I16 => (i16::MIN as i128, i16::MAX as i128),
            Ty::I32 => (i32::MIN as i128, i32::MAX as i128),
            Ty::I64 => (i64::MIN as i128, i64::MAX as i128),
            Ty::U8 => (0, u8::MAX as i128),
            Ty::U16 => (0, u16::MAX as i128),
            Ty::U32 => (0, u32::MAX as i128),
            Ty::U64 => (0, u64::MAX as i128),
            _ => (0, 0),
        }
    }
}

impl fmt::Display for Ty {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self {
            Ty::I8 => write!(f, "i8"),
            Ty::I16 => write!(f, "i16"),
            Ty::I32 => write!(f, "i32"),
            Ty::I64 => write!(f, "i64"),
            Ty::U8 => write!(f, "u8"),
            Ty::U16 => write!(f, "u16"),
            Ty::U32 => write!(f, "u32"),
            Ty::U64 => write!(f, "u64"),
            Ty::F32 => write!(f, "f32"),
            Ty::F64 => write!(f, "f64"),
            Ty::Bool => write!(f, "bool"),
            Ty::Str => write!(f, "str"),
            Ty::Named(n) => write!(f, "{n}"),
            Ty::Option(t) => write!(f, "(Option {t})"),
            Ty::Error => write!(f, "?"),
            Ty::Array(t) => write!(f, "[{t}]"),
            Ty::Tuple(ts) => {
                write!(f, "{{")?;
                for (i, t) in ts.iter().enumerate() {
                    if i > 0 {
                        write!(f, " ")?;
                    }
                    write!(f, "{t}")?;
                }
                write!(f, "}}")
            }
        }
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct Program {
    pub fns: Vec<FnDef>,
    pub structs: Vec<StructDef>,
    pub enums: Vec<EnumDef>,
}

/// (struct Point ((x : f64) (y : f64)))
#[derive(Debug, Clone, PartialEq)]
pub struct StructDef {
    pub name: String,
    pub fields: Vec<(String, Ty)>,
    pub span: Span,
}

/// (enum Shape (Circle f64) (Rect f64 f64) Empty)
#[derive(Debug, Clone, PartialEq)]
pub struct EnumDef {
    pub name: String,
    pub variants: Vec<Variant>,
    pub span: Span,
}

#[derive(Debug, Clone, PartialEq)]
pub struct Variant {
    pub name: String,
    pub fields: Vec<Ty>,
    pub span: Span,
}

/// Every struct, enum and variant in the program, looked up by name.
#[derive(Debug, Clone, Default)]
pub struct TypeDefs {
    pub structs: HashMap<String, StructDef>,
    pub enums: HashMap<String, EnumDef>,
    /// variant name -> (the enum it belongs to, its position in that enum)
    pub variants: HashMap<String, (String, usize)>,
}

impl TypeDefs {
    /// If a name is defined twice, the first definition wins (the checker reports the second).
    pub fn new(p: &Program) -> TypeDefs {
        let mut d = TypeDefs::default();
        for s in &p.structs {
            d.structs.entry(s.name.clone()).or_insert_with(|| s.clone());
        }
        for e in &p.enums {
            if d.enums.contains_key(&e.name) {
                continue;
            }
            for (i, v) in e.variants.iter().enumerate() {
                d.variants.entry(v.name.clone()).or_insert((e.name.clone(), i));
            }
            d.enums.insert(e.name.clone(), e.clone());
        }
        d
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct FnDef {
    pub name: String,
    pub params: Vec<Param>,
    pub ret: Ty,
    pub body: Expr,
    pub span: Span,
}

#[derive(Debug, Clone, PartialEq)]
pub struct Param {
    pub name: String,
    pub ty: Ty,
    pub span: Span,
}

#[derive(Debug, Clone, PartialEq)]
pub struct Expr {
    pub kind: ExprKind,
    pub span: Span,
    /// filled in by the type checker; None straight after lowering
    pub ty: Option<Ty>,
}

#[derive(Debug, Clone, PartialEq)]
pub enum ExprKind {
    Int(i128),
    Float(f64),
    Bool(bool),
    Var(String),
    Array(Vec<Expr>),
    Tuple(Vec<Expr>),
    Call { func: String, args: Vec<Expr> },
    Cast { ty: Ty, expr: Box<Expr> },
    Let { name: String, ty: Option<Ty>, value: Box<Expr>, body: Box<Expr> },
    If { cond: Box<Expr>, then: Box<Expr>, els: Box<Expr> },
    Match { scrutinee: Box<Expr>, arms: Vec<Arm> },
    /// (do a b c): evaluate in order, the value is the last one
    Seq(Vec<Expr>),
    /// (map (x xs) body): a new array holding body's value for each element
    Map { var: String, src: Box<Expr>, body: Box<Expr> },
    /// (filter (x xs) test): the elements for which test is true
    Filter { var: String, src: Box<Expr>, pred: Box<Expr> },
    /// (fold (acc init) (x xs) body): carry an accumulator through the array
    Fold { acc: String, acc_ty: Option<Ty>, init: Box<Expr>, var: String, src: Box<Expr>, body: Box<Expr> },
    /// a string literal
    Str(String),
    /// (Some x)
    Some(Box<Expr>),
    /// None
    None,
    /// (find (x xs) test): (Some first-match) or None, stopping at the first match
    Find { var: String, src: Box<Expr>, pred: Box<Expr> },    /// p.x or (. expr x): read a struct's field
    Field { expr: Box<Expr>, name: String },
    /// (with p (x 9.0)): a copy of a struct with some fields replaced
    With { base: Box<Expr>, updates: Vec<(String, Expr)> },
}

#[derive(Debug, Clone, PartialEq)]
pub struct Arm {
    pub pat: Pattern,
    pub body: Expr,
}

#[derive(Debug, Clone, PartialEq)]
pub struct Pattern {
    pub kind: PatKind,
    pub span: Span,
}

#[derive(Debug, Clone, PartialEq)]
pub enum PatKind {
    Wild,
    Int(i128),
    Bool(bool),
    Bind(String),
    Tuple(Vec<Pattern>),
    Str(String),
    Some(Box<Pattern>),
    None,    /// a struct pattern (Point x y), or an enum variant (Circle r) / Empty
    Ctor { name: String, args: Vec<Pattern> },
}