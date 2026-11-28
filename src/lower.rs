use crate::ast::*;
use crate::sexp::{Kind, Sexp, Span};
use std::collections::HashSet;

type Res<T> = Result<T, String>;

/// What the lowering step needs to know about the whole file: which names are
/// types (structs and enums), and which can build values (structs and variants).
struct Ctx {
    types: HashSet<String>,
    ctors: HashSet<String>,
}

/// Read ahead through the top-level forms for declared struct, enum and variant names,
/// so a type can be used before the line that declares it.
fn prescan(forms: &[Sexp]) -> Ctx {
    let mut cx = Ctx { types: HashSet::new(), ctors: HashSet::new() };
    for f in forms {
        let Kind::List(items) = &f.kind else { continue };
        let (Some(head), Some(name)) = (items.first(), items.get(1)) else { continue };
        let (Kind::Sym(h), Kind::Sym(n)) = (&head.kind, &name.kind) else { continue };
        match h.as_str() {
            "struct" => {
                cx.types.insert(n.clone());
                cx.ctors.insert(n.clone());
            }
            "enum" => {
                cx.types.insert(n.clone());
                for v in &items[2..] {
                    match &v.kind {
                        Kind::Sym(vn) => {
                            cx.ctors.insert(vn.clone());
                        }
                        Kind::List(parts) => {
                            if let Some(Kind::Sym(vn)) = parts.first().map(|p| &p.kind) {
                                cx.ctors.insert(vn.clone());
                            }
                        }
                        _ => {}
                    }
                }
            }
            _ => {}
        }
    }
    cx
}

const RESERVED: &[&str] = &[
    "fn", "let", "if", "match", "as", "do", "map", "filter", "fold", "find", "with", "struct", "enum", "Some", "None",
    "Option", "true", "false", "_", ":", ".",
];

fn err<T>(span: Span, msg: impl Into<String>) -> Res<T> {
    Err(format!("{}:{}: {}", span.line, span.col, msg.into()))
}

// ---------- small helpers ----------

fn as_list<'a>(s: &'a Sexp, what: &str) -> Res<&'a [Sexp]> {
    match &s.kind {
        Kind::List(items) => Ok(items),
        _ => err(s.span, format!("expected {what}")),
    }
}

fn as_sym<'a>(s: &'a Sexp, what: &str) -> Res<&'a str> {
    match &s.kind {
        Kind::Sym(n) => Ok(n),
        _ => err(s.span, format!("expected {what}")),
    }
}

fn as_name(s: &Sexp, what: &str) -> Res<String> {
    let n = as_sym(s, what)?;
    if RESERVED.contains(&n) {
        return err(s.span, format!("'{n}' is reserved and can't be a {what}"));
    }
    if n.contains('.') {
        return err(s.span, format!("a {what} can't contain '.' (a dot reads a field, like p.x)"));
    }
    Ok(n.to_string())
}

/// A struct, enum or variant name: must start with a capital letter.
fn as_type_name(s: &Sexp, what: &str) -> Res<String> {
    let n = as_sym(s, what)?;
    if RESERVED.contains(&n) {
        return err(s.span, format!("'{n}' is reserved and can't be a {what}"));
    }
    if !n.chars().next().map_or(false, |c| c.is_ascii_uppercase()) {
        return err(s.span, format!("a {what} must start with a capital letter, like Point"));
    }
    if n.contains('.') {
        return err(s.span, format!("a {what} can't contain '.'"));
    }
    Ok(n.to_string())
}

fn expect_colon(s: &Sexp) -> Res<()> {
    match &s.kind {
        Kind::Sym(n) if n == ":" => Ok(()),
        _ => err(s.span, "expected ':'"),
    }
}

// ---------- top level ----------

/// Lower every top-level form; a mistake in one doesn't hide mistakes in the
/// others (but each form reports only its first).
pub fn lower_program(forms: &[Sexp]) -> Result<Program, Vec<String>> {
    let cx = prescan(forms);
    let mut fns = Vec::new();
    let mut structs = Vec::new();
    let mut enums = Vec::new();
    let mut errors = Vec::new();
    for f in forms {
        let head = match &f.kind {
            Kind::List(items) => match items.first().map(|h| &h.kind) {
                Some(Kind::Sym(h)) => h.as_str(),
                _ => "",
            },
            _ => "",
        };
        let items: &[Sexp] = if let Kind::List(items) = &f.kind { items } else { &[] };
        match head {
            "fn" => match lower_fn(&cx, f) {
                Ok(def) => fns.push(def),
                Err(e) => errors.push(e),
            },
            "struct" => match lower_struct(&cx, f, items) {
                Ok(def) => structs.push(def),
                Err(e) => errors.push(e),
            },
            "enum" => match lower_enum(&cx, f, items) {
                Ok(def) => enums.push(def),
                Err(e) => errors.push(e),
            },
            _ => errors.push(format!(
                "{}:{}: top-level forms must be (fn ...), (struct ...) or (enum ...)",
                f.span.line, f.span.col
            )),
        }
    }
    if errors.is_empty() {
        Ok(Program { fns, structs, enums })
    } else {
        Err(errors)
    }
}

// (struct Point ((x : f64) (y : f64)))
fn lower_struct(cx: &Ctx, s: &Sexp, items: &[Sexp]) -> Res<StructDef> {
    if items.len() != 3 {
        return err(s.span, "struct looks like (struct Name ((field : type) ...))");
    }
    let name = as_type_name(&items[1], "struct name")?;
    let mut fields = Vec::new();
    for f in as_list(&items[2], "a field list like ((x : f64) (y : f64))")? {
        let parts = as_list(f, "a field like (name : type)")?;
        if parts.len() != 3 {
            return err(f.span, "a field looks like (name : type)");
        }
        expect_colon(&parts[1])?;
        fields.push((as_name(&parts[0], "field name")?, lower_ty(cx, &parts[2])?));
    }
    Ok(StructDef { name, fields, span: s.span })
}

// (enum Shape (Circle f64) (Rect f64 f64) Empty)
fn lower_enum(cx: &Ctx, s: &Sexp, items: &[Sexp]) -> Res<EnumDef> {
    if items.len() < 3 {
        return err(s.span, "enum looks like (enum Name Variant (Variant type ...) ...)");
    }
    let name = as_type_name(&items[1], "enum name")?;
    let mut variants = Vec::new();
    for v in &items[2..] {
        match &v.kind {
            Kind::Sym(_) => {
                variants.push(Variant { name: as_type_name(v, "variant name")?, fields: Vec::new(), span: v.span });
            }
            Kind::List(parts) if !parts.is_empty() => {
                let vname = as_type_name(&parts[0], "variant name")?;
                let fields = parts[1..].iter().map(|t| lower_ty(cx, t)).collect::<Res<Vec<_>>>()?;
                variants.push(Variant { name: vname, fields, span: v.span });
            }
            _ => return err(v.span, "a variant is a name like Empty, or (Name type ...) if it holds values"),
        }
    }
    Ok(EnumDef { name, variants, span: s.span })
}

// (fn name ((a : T) ...) : RET body)
fn lower_fn(cx: &Ctx, s: &Sexp) -> Res<FnDef> {
    let items = as_list(s, "a top-level form like (fn ...)")?;
    match items.first().map(|h| &h.kind) {
        Some(Kind::Sym(h)) if h == "fn" => {}
        _ => return err(s.span, "top-level forms must be (fn ...)"),
    }
    if items.len() != 6 {
        return err(s.span, "fn looks like (fn name ((a : type) ...) : type body)");
    }
    let name = as_name(&items[1], "function name")?;
    let params = as_list(&items[2], "a parameter list")?
        .iter()
        .map(|x| lower_param(cx, x))
        .collect::<Res<Vec<_>>>()?;
    expect_colon(&items[3])?;
    let ret = lower_ty(cx, &items[4])?;
    let body = lower_expr(cx, &items[5])?;
    Ok(FnDef { name, params, ret, body, span: s.span })
}

fn lower_param(cx: &Ctx, s: &Sexp) -> Res<Param> {
    let it = as_list(s, "a parameter like (name : type)")?;
    if it.len() != 3 {
        return err(s.span, "parameter must look like (name : type)");
    }
    expect_colon(&it[1])?;
    Ok(Param {
        name: as_name(&it[0], "parameter name")?,
        ty: lower_ty(cx, &it[2])?,
        span: s.span,
    })
}

// ---------- types ----------

fn lower_ty(cx: &Ctx, s: &Sexp) -> Res<Ty> {
    match &s.kind {
        Kind::Sym(n) => match n.as_str() {
            "i8" => Ok(Ty::I8),
            "i16" => Ok(Ty::I16),
            "i32" => Ok(Ty::I32),
            "i64" => Ok(Ty::I64),
            "u8" => Ok(Ty::U8),
            "u16" => Ok(Ty::U16),
            "u32" => Ok(Ty::U32),
            "u64" => Ok(Ty::U64),
            "f32" => Ok(Ty::F32),
            "f64" => Ok(Ty::F64),
            "bool" => Ok(Ty::Bool),
            "str" => Ok(Ty::Str),
            _ if cx.types.contains(n.as_str()) => Ok(Ty::Named(n.clone())),
            _ => err(s.span, format!("unknown type '{n}'")),
        },
        Kind::Array(items) if items.len() == 1 => Ok(Ty::Array(Box::new(lower_ty(cx, &items[0])?))),
        Kind::Array(_) => err(s.span, "an array type is [T] with exactly one element type"),
        Kind::Tuple(items) => Ok(Ty::Tuple(items.iter().map(|x| lower_ty(cx, x)).collect::<Res<_>>()?)),
        Kind::List(items) => match items.as_slice() {
            [head, t] if matches!(&head.kind, Kind::Sym(n) if n == "Option") => Ok(Ty::Option(Box::new(lower_ty(cx, t)?))),
            _ => err(s.span, "expected a type; the only type written with parentheses is (Option T)"),
        },
        _ => err(s.span, "expected a type"),
    }
}

// ---------- expressions ----------

fn lower_all(cx: &Ctx, items: &[Sexp]) -> Res<Vec<Expr>> {
    items.iter().map(|x| lower_expr(cx, x)).collect()
}

fn lower_expr(cx: &Ctx, s: &Sexp) -> Res<Expr> {
    let span = s.span;
    let kind = match &s.kind {
        Kind::Int(i) => ExprKind::Int(*i),
        Kind::Float(f) => ExprKind::Float(*f),
        Kind::Str(text) => ExprKind::Str(text.clone()),
        Kind::Sym(n) => match n.as_str() {
            "true" => ExprKind::Bool(true),
            "false" => ExprKind::Bool(false),
            "None" => ExprKind::None,
            "Some" => return err(span, "Some needs a value: (Some x)"),
            _ if RESERVED.contains(&n.as_str()) => {
                return err(span, format!("'{n}' can't be used as a value"));
            }
            _ if n.contains('.') => return lower_dotted(span, n),
            _ => ExprKind::Var(n.clone()),
        },
        Kind::Array(items) => ExprKind::Array(lower_all(cx, items)?),
        Kind::Tuple(items) => ExprKind::Tuple(lower_all(cx, items)?),
        Kind::List(items) => return lower_form(cx, s, items),
    };
    Ok(Expr { kind, span, ty: None })
}

// anything written with ( ... ): let / if / match / as / a call
fn lower_form(cx: &Ctx, s: &Sexp, items: &[Sexp]) -> Res<Expr> {
    let span = s.span;
    let Some(head) = items.first() else {
        return err(span, "empty () — for an empty tuple write {}");
    };
    let kind = match &head.kind {
        Kind::Sym(h) if h == "let" => lower_let(cx, s, items)?,
        Kind::Sym(h) if h == "match" => lower_match(cx, s, items)?,
        Kind::Sym(h) if h == "if" => {
            if items.len() != 4 {
                return err(span, "if looks like (if cond then else)");
            }
            ExprKind::If {
                cond: Box::new(lower_expr(cx, &items[1])?),
                then: Box::new(lower_expr(cx, &items[2])?),
                els: Box::new(lower_expr(cx, &items[3])?),
            }
        }
        Kind::Sym(h) if h == "as" => {
            if items.len() != 3 {
                return err(span, "as looks like (as type value)");
            }
            ExprKind::Cast {
                ty: lower_ty(cx, &items[1])?,
                expr: Box::new(lower_expr(cx, &items[2])?),
            }
        }
        Kind::Sym(h) if h == "Some" => {
            if items.len() != 2 {
                return err(span, "Some takes exactly one value: (Some x)");
            }
            ExprKind::Some(Box::new(lower_expr(cx, &items[1])?))
        }
        Kind::Sym(h) if h == "find" => lower_find(cx, s, items)?,
        Kind::Sym(h) if h == "." => {
            if items.len() != 3 {
                return err(span, "reading a field looks like (. value field)");
            }
            ExprKind::Field { expr: Box::new(lower_expr(cx, &items[1])?), name: as_name(&items[2], "field name")? }
        }
        Kind::Sym(h) if h == "with" => lower_with(cx, s, items)?,
        Kind::Sym(h) if h == "map" => lower_map_filter(cx, s, items, false)?,
        Kind::Sym(h) if h == "filter" => lower_map_filter(cx, s, items, true)?,
        Kind::Sym(h) if h == "fold" => lower_fold(cx, s, items)?,
        Kind::Sym(h) if h == "do" => {
            if items.len() < 2 {
                return err(span, "do needs at least one expression: (do a b ...)");
            }
            ExprKind::Seq(lower_all(cx, &items[1..])?)
        }
        Kind::Sym(h) if h == "fn" => return err(head.span, "fn is only allowed at top level"),
        Kind::Sym(f) if !RESERVED.contains(&f.as_str()) => ExprKind::Call {
            func: f.clone(),
            args: lower_all(cx, &items[1..])?,
        },
        _ => return err(head.span, "can only call a named function"),
    };
    Ok(Expr { kind, span, ty: None })
}

// (let (name value) body)  or  (let ((name : T) value) body)
fn lower_let(cx: &Ctx, s: &Sexp, items: &[Sexp]) -> Res<ExprKind> {
    if items.len() != 3 {
        return err(s.span, "let looks like (let (name value) body)");
    }
    let bind = as_list(&items[1], "a binding like (name value)")?;
    if bind.len() != 2 {
        return err(items[1].span, "a binding is exactly a name and a value");
    }
    let (name, ty) = match &bind[0].kind {
        Kind::Sym(_) => (as_name(&bind[0], "variable name")?, None),
        Kind::List(parts) if parts.len() == 3 => {
            expect_colon(&parts[1])?;
            (as_name(&parts[0], "variable name")?, Some(lower_ty(cx, &parts[2])?))
        }
        _ => return err(bind[0].span, "expected a name or (name : type)"),
    };
    Ok(ExprKind::Let {
        name,
        ty,
        value: Box::new(lower_expr(cx, &bind[1])?),
        body: Box::new(lower_expr(cx, &items[2])?),
    })
}

// (match value (pattern body) ...)
fn lower_match(cx: &Ctx, s: &Sexp, items: &[Sexp]) -> Res<ExprKind> {
    if items.len() < 3 {
        return err(s.span, "match needs a value and at least one arm: (match x (pattern body) ...)");
    }
    let scrutinee = Box::new(lower_expr(cx, &items[1])?);
    let mut arms = Vec::new();
    for a in &items[2..] {
        let parts = as_list(a, "a match arm like (pattern body)")?;
        if parts.len() != 2 {
            return err(a.span, "an arm is exactly (pattern body)");
        }
        arms.push(Arm { pat: lower_pat(cx, &parts[0])?, body: lower_expr(cx, &parts[1])? });
    }
    Ok(ExprKind::Match { scrutinee, arms })
}

fn lower_pat(cx: &Ctx, s: &Sexp) -> Res<Pattern> {
    let kind = match &s.kind {
        Kind::Int(i) => PatKind::Int(*i),
        Kind::Sym(n) => match n.as_str() {
            "_" => PatKind::Wild,
            "true" => PatKind::Bool(true),
            "false" => PatKind::Bool(false),
            "None" => PatKind::None,
            _ if cx.ctors.contains(n.as_str()) => PatKind::Ctor { name: n.clone(), args: Vec::new() },
            _ => PatKind::Bind(as_name(s, "pattern variable")?),
        },
        Kind::Tuple(items) => PatKind::Tuple(items.iter().map(|x| lower_pat(cx, x)).collect::<Res<_>>()?),
        Kind::Str(text) => PatKind::Str(text.clone()),
        Kind::List(items) => match items.as_slice() {
            [head, inner] if matches!(&head.kind, Kind::Sym(n) if n == "Some") => PatKind::Some(Box::new(lower_pat(cx, inner)?)),
            [head, rest @ ..] if matches!(&head.kind, Kind::Sym(n) if cx.ctors.contains(n.as_str())) => {
                let Kind::Sym(name) = &head.kind else { unreachable!() };
                let args = rest.iter().map(|p| lower_pat(cx, p)).collect::<Res<Vec<_>>>()?;
                PatKind::Ctor { name: name.clone(), args }
            }
            _ => return err(s.span, "a pattern written with parentheses is (Some p), or a struct / variant name followed by patterns"),
        },
        _ => return err(s.span, "not a valid pattern (use a literal, _, a name, {a b}, None or (Some p))"),
    };
    Ok(Pattern { kind, span: s.span })
}

// ---------- array forms ----------

// (name expr): the "(x array)" part of map, filter and fold
fn lower_binder(cx: &Ctx, s: &Sexp, what: &str) -> Res<(String, Expr)> {
    let parts = as_list(s, what)?;
    if parts.len() != 2 {
        return err(s.span, format!("{what} is exactly a name and an array"));
    }
    Ok((as_name(&parts[0], "variable name")?, lower_expr(cx, &parts[1])?))
}

// (map (x xs) body)  or  (filter (x xs) test)
fn lower_map_filter(cx: &Ctx, s: &Sexp, items: &[Sexp], is_filter: bool) -> Res<ExprKind> {
    let form = if is_filter { "filter" } else { "map" };
    if items.len() != 3 {
        let last = if is_filter { "test" } else { "body" };
        return err(s.span, format!("{form} looks like ({form} (x array) {last})"));
    }
    let (var, src) = lower_binder(cx, &items[1], "(x array)")?;
    let body = Box::new(lower_expr(cx, &items[2])?);
    let src = Box::new(src);
    Ok(if is_filter {
        ExprKind::Filter { var, src, pred: body }
    } else {
        ExprKind::Map { var, src, body }
    })
}

// (fold (acc init) (x xs) body)  or  (fold ((acc : T) init) (x xs) body)
fn lower_fold(cx: &Ctx, s: &Sexp, items: &[Sexp]) -> Res<ExprKind> {
    if items.len() != 4 {
        return err(s.span, "fold looks like (fold (acc start) (x array) body)");
    }
    let first = as_list(&items[1], "(acc start)")?;
    if first.len() != 2 {
        return err(items[1].span, "(acc start) is exactly a name and a starting value");
    }
    let (acc, acc_ty) = match &first[0].kind {
        Kind::Sym(_) => (as_name(&first[0], "accumulator name")?, None),
        Kind::List(parts) if parts.len() == 3 => {
            expect_colon(&parts[1])?;
            (as_name(&parts[0], "accumulator name")?, Some(lower_ty(cx, &parts[2])?))
        }
        _ => return err(first[0].span, "expected a name or (name : type)"),
    };
    let init = Box::new(lower_expr(cx, &first[1])?);
    let (var, src) = lower_binder(cx, &items[2], "(x array)")?;
    if var == acc {
        return err(items[2].span, "the accumulator and the element need different names");
    }
    let body = Box::new(lower_expr(cx, &items[3])?);
    Ok(ExprKind::Fold { acc, acc_ty, init, var, src: Box::new(src), body })
}

// (find (x xs) test)
fn lower_find(cx: &Ctx, s: &Sexp, items: &[Sexp]) -> Res<ExprKind> {
    if items.len() != 3 {
        return err(s.span, "find looks like (find (x array) test)");
    }
    let (var, src) = lower_binder(cx, &items[1], "(x array)")?;
    let pred = Box::new(lower_expr(cx, &items[2])?);
    Ok(ExprKind::Find { var, src: Box::new(src), pred })
}

// p.x or a.b.c: read a field of a variable, or a field of a field
fn lower_dotted(span: Span, text: &str) -> Res<Expr> {
    let parts: Vec<&str> = text.split('.').collect();
    if parts.iter().any(|p| p.is_empty()) {
        return err(span, format!("'{text}' isn't a valid field access; write variable.field"));
    }
    let mut cur = Expr { kind: ExprKind::Var(parts[0].to_string()), span, ty: None };
    for field in &parts[1..] {
        cur = Expr { kind: ExprKind::Field { expr: Box::new(cur), name: field.to_string() }, span, ty: None };
    }
    Ok(cur)
}

// (with p (x 9.0) (y 2.0))
fn lower_with(cx: &Ctx, s: &Sexp, items: &[Sexp]) -> Res<ExprKind> {
    if items.len() < 3 {
        return err(s.span, "with looks like (with value (field new-value) ...)");
    }
    let base = Box::new(lower_expr(cx, &items[1])?);
    let mut updates = Vec::new();
    for u in &items[2..] {
        let parts = as_list(u, "(field new-value)")?;
        if parts.len() != 2 {
            return err(u.span, "an update is exactly a field name and a new value: (x 9.0)");
        }
        updates.push((as_name(&parts[0], "field name")?, lower_expr(cx, &parts[1])?));
    }
    Ok(ExprKind::With { base, updates })
}