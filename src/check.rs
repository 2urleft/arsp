use crate::ast::*;
use crate::sexp::Span;
use std::collections::{HashMap, HashSet};

/// An error that belongs to one expression: where it is, and what's wrong.
type Res<T> = Result<T, (Span, String)>;

const ARITH: &[&str] = &["+", "-", "*", "/", "%"];
const CMP: &[&str] = &["<", "<=", ">", ">=", "==", "!="];
const OTHER: &[&str] = &[
    "and", "or", "not", "len", "get", "print", "range", "sum", "concat", "show", "bytes", "str", "unwrap",
    "unwrap-or", "try-get", "checked-div", "checked-rem",
];

fn is_builtin(name: &str) -> bool {
    ARITH.contains(&name) || CMP.contains(&name) || OTHER.contains(&name)
}

fn err<T>(span: Span, msg: impl Into<String>) -> Res<T> {
    Err((span, msg.into()))
}

// ---------- "flexible" expressions ----------
// A bare number (or arithmetic made only of bare numbers), a `None`, or an empty
// array `[]` has no type of its own: it takes whatever type its surroundings
// need. `flexible` finds those.

fn flexible(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Int(_) | ExprKind::Float(_) | ExprKind::None => true,
        ExprKind::Array(items) if items.is_empty() => true,
        ExprKind::Call { func, args } if ARITH.contains(&func.as_str()) => args.iter().all(flexible),
        _ => false,
    }
}

fn has_float(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Float(_) => true,
        ExprKind::Call { args, .. } => args.iter().any(has_float),
        _ => false,
    }
}

// ---------- patterns, simplified for the exhaustiveness check ----------

#[derive(Clone)]
enum P {
    Wild,
    Lit, // an integer or string: only a catch-all covers all of them
    Bool(bool),
    Tuple(Vec<P>),
    None,
    Some(Box<P>),
    Ctor(String, Vec<P>), // a struct or enum variant, with patterns for what it holds
}

fn simp(p: &Pattern) -> P {
    match &p.kind {
        PatKind::Wild | PatKind::Bind(_) => P::Wild,
        PatKind::Int(_) | PatKind::Str(_) => P::Lit,
        PatKind::Bool(b) => P::Bool(*b),
        PatKind::Tuple(ps) => P::Tuple(ps.iter().map(simp).collect()),
        PatKind::None => P::None,
        PatKind::Some(p) => P::Some(Box::new(simp(p))),
        PatKind::Ctor { name, args } => P::Ctor(name.clone(), args.iter().map(simp).collect()),
    }
}

/// Make a list of sub-patterns exactly `k` long. A pattern with the wrong number of
/// parts has already been reported as an error; this just keeps the coverage check
/// from falling over on it.
fn fit(mut parts: Vec<P>, k: usize) -> Vec<P> {
    parts.truncate(k);
    while parts.len() < k {
        parts.push(P::Wild);
    }
    parts
}

/// Does this table of patterns cover every possible value of `tys`?
/// Each row is one match arm (one pattern per column).
fn exhaustive(rows: &[Vec<P>], tys: &[Ty], defs: &TypeDefs) -> bool {
    let Some((ty, rest_tys)) = tys.split_first() else {
        return !rows.is_empty();
    };
    match ty {
        // a tuple has exactly one shape: split its column into one per part
        Ty::Tuple(parts) => {
            let n = parts.len();
            let new_rows: Vec<Vec<P>> = rows
                .iter()
                .map(|row| {
                    let mut r = match &row[0] {
                        P::Tuple(ps) => fit(ps.clone(), n),
                        _ => vec![P::Wild; n],
                    };
                    r.extend_from_slice(&row[1..]);
                    r
                })
                .collect();
            let mut new_tys = parts.clone();
            new_tys.extend_from_slice(rest_tys);
            exhaustive(&new_rows, &new_tys, defs)
        }
        // a struct has exactly one shape, like a tuple; an enum has one per variant
        Ty::Named(n) => {
            if let Some(sd) = defs.structs.get(n) {
                let k = sd.fields.len();
                let new_rows: Vec<Vec<P>> = rows
                    .iter()
                    .map(|row| {
                        let mut r = match &row[0] {
                            P::Ctor(_, ps) => fit(ps.clone(), k),
                            _ => vec![P::Wild; k],
                        };
                        r.extend_from_slice(&row[1..]);
                        r
                    })
                    .collect();
                let mut new_tys: Vec<Ty> = sd.fields.iter().map(|(_, t)| t.clone()).collect();
                new_tys.extend_from_slice(rest_tys);
                exhaustive(&new_rows, &new_tys, defs)
            } else if let Some(ed) = defs.enums.get(n) {
                ed.variants.iter().all(|v| {
                    let k = v.fields.len();
                    let sub: Vec<Vec<P>> = rows
                        .iter()
                        .filter_map(|row| {
                            let mut r = match &row[0] {
                                P::Wild => vec![P::Wild; k],
                                P::Ctor(c, ps) if *c == v.name => fit(ps.clone(), k),
                                _ => return None,
                            };
                            r.extend_from_slice(&row[1..]);
                            Some(r)
                        })
                        .collect();
                    let mut tys2 = v.fields.clone();
                    tys2.extend_from_slice(rest_tys);
                    exhaustive(&sub, &tys2, defs)
                })
            } else {
                false
            }
        }
        // an Option has two shapes, None and (Some inner): both must be covered
        Ty::Option(inner) => {
            let none_rows: Vec<Vec<P>> = rows
                .iter()
                .filter(|row| matches!(&row[0], P::Wild | P::None))
                .map(|row| row[1..].to_vec())
                .collect();
            if !exhaustive(&none_rows, rest_tys, defs) {
                return false;
            }
            let some_rows: Vec<Vec<P>> = rows
                .iter()
                .filter_map(|row| {
                    let first = match &row[0] {
                        P::Wild => P::Wild,
                        P::Some(p) => (**p).clone(),
                        _ => return None,
                    };
                    let mut r = vec![first];
                    r.extend_from_slice(&row[1..]);
                    Some(r)
                })
                .collect();
            let mut some_tys = vec![(**inner).clone()];
            some_tys.extend_from_slice(rest_tys);
            exhaustive(&some_rows, &some_tys, defs)
        }
        // bool has two shapes: both must be covered
        Ty::Bool => [true, false].iter().all(|&b| {
            let sub: Vec<Vec<P>> = rows
                .iter()
                .filter(|row| matches!(&row[0], P::Wild) || matches!(&row[0], P::Bool(x) if *x == b))
                .map(|row| row[1..].to_vec())
                .collect();
            exhaustive(&sub, rest_tys, defs)
        }),
        // anything else (integers, floats, arrays) has too many values to list,
        // so only a catch-all pattern covers it
        _ => {
            let sub: Vec<Vec<P>> = rows
                .iter()
                .filter(|row| matches!(&row[0], P::Wild))
                .map(|row| row[1..].to_vec())
                .collect();
            exhaustive(&sub, rest_tys, defs)
        }
    }
}

// ---------- the checker ----------
//
// Errors don't stop the check. When an expression is wrong, the checker
// records the error, gives that expression the type `Ty::Error`, and carries
// on; `Ty::Error` matches everything, so a single mistake is reported once.

struct Sig {
    params: Vec<Ty>,
    ret: Ty,
}

struct Checker {
    defs: TypeDefs,
    fns: HashMap<String, Sig>,
    scope: Vec<(String, Ty)>, // local variables, innermost last
    errors: Vec<(Span, String)>,
}

/// Type-check every function. On failure, returns all errors in source order.
pub fn check_program(p: &mut Program) -> Result<(), Vec<String>> {
    let mut c = Checker { defs: TypeDefs::new(p), fns: HashMap::new(), scope: Vec::new(), errors: Vec::new() };
    c.check_type_defs(p);

    for f in &p.fns {
        if is_builtin(&f.name) {
            c.error(f.span, format!("'{}' is a built-in and can't be redefined", f.name));
        } else if c.defs.structs.contains_key(&f.name) || c.defs.enums.contains_key(&f.name) || c.defs.variants.contains_key(&f.name) {
            c.error(f.span, format!("'{}' is already the name of a type or variant", f.name));
        } else if c.fns.contains_key(&f.name) {
            c.error(f.span, format!("function '{}' is defined twice", f.name));
        } else {
            let sig = Sig { params: f.params.iter().map(|x| x.ty.clone()).collect(), ret: f.ret.clone() };
            c.fns.insert(f.name.clone(), sig);
        }
    }

    for f in &mut p.fns {
        c.scope.clear();
        for prm in &f.params {
            if c.scope.iter().any(|(n, _)| n == &prm.name) {
                c.error(prm.span, format!("parameter '{}' appears twice", prm.name));
            }
            c.scope.push((prm.name.clone(), prm.ty.clone()));
        }
        let ret = f.ret.clone();
        c.expect(&mut f.body, &ret);
    }

    if c.errors.is_empty() {
        return Ok(());
    }
    c.errors.sort_by_key(|(s, _)| (s.line, s.col));
    Err(c.errors.iter().map(|(s, m)| format!("{}:{}: {}", s.line, s.col, m)).collect())
}

impl Checker {
    /// Check the struct and enum declarations: names are unique, fields are unique,
    /// and no type contains itself directly (that would make it infinitely big).
    fn check_type_defs(&mut self, p: &Program) {
        let mut seen: HashSet<String> = HashSet::new();
        let mut claim = |c: &mut Checker, name: &str, span: Span| {
            if is_builtin(name) {
                c.error(span, format!("'{name}' is a built-in name"));
            } else if !seen.insert(name.to_string()) {
                c.error(span, format!("the name '{name}' is defined more than once (types and variants share their names with each other and with functions)"));
            }
        };
        for s in &p.structs {
            claim(self, &s.name, s.span);
            let mut names: HashSet<&str> = HashSet::new();
            for (f, _) in &s.fields {
                if !names.insert(f.as_str()) {
                    self.error(s.span, format!("struct {} has two fields named '{f}'", s.name));
                }
            }
        }
        for e in &p.enums {
            claim(self, &e.name, e.span);
            for v in &e.variants {
                claim(self, &v.name, v.span);
            }
        }
        // a type that holds itself directly, not through an array, has no finite size
        let names: Vec<(String, Span)> = p
            .structs
            .iter()
            .map(|s| (s.name.clone(), s.span))
            .chain(p.enums.iter().map(|e| (e.name.clone(), e.span)))
            .collect();
        for (name, span) in names {
            if self.holds_itself(&name) {
                self.error(
                    span,
                    format!("type {name} contains itself, so it would be infinitely big; put the recursive part inside an array, like [{name}]"),
                );
            }
        }
    }

    /// Names of the types stored directly inside a value of type `ty`
    /// (arrays and strings only point at their contents, so they stop the search).
    fn inline_types(ty: &Ty, out: &mut Vec<String>) {
        match ty {
            Ty::Named(n) => out.push(n.clone()),
            Ty::Tuple(ts) => ts.iter().for_each(|t| Checker::inline_types(t, out)),
            Ty::Option(t) => Checker::inline_types(t, out),
            _ => {}
        }
    }

    fn holds_itself(&self, start: &str) -> bool {
        let mut stack = vec![start.to_string()];
        let mut visited: HashSet<String> = HashSet::new();
        let mut first = true;
        while let Some(name) = stack.pop() {
            if !first && name == start {
                return true;
            }
            first = false;
            if !visited.insert(name.clone()) {
                continue;
            }
            let mut inside = Vec::new();
            if let Some(sd) = self.defs.structs.get(&name) {
                sd.fields.iter().for_each(|(_, t)| Checker::inline_types(t, &mut inside));
            } else if let Some(ed) = self.defs.enums.get(&name) {
                ed.variants.iter().flat_map(|v| &v.fields).for_each(|t| Checker::inline_types(t, &mut inside));
            }
            stack.extend(inside);
        }
        false
    }

    fn error(&mut self, span: Span, msg: impl Into<String>) {
        self.errors.push((span, msg.into()));
    }

    fn lookup(&self, name: &str) -> Option<&Ty> {
        self.scope.iter().rev().find(|(n, _)| n == name).map(|(_, t)| t)
    }

    /// check `e` and require it to have exactly type `want`
    fn expect(&mut self, e: &mut Expr, want: &Ty) {
        let got = self.check(e, Some(want));
        if got != Ty::Error && *want != Ty::Error && got != *want {
            self.error(e.span, format!("expected {want}, found {got}"));
        }
    }

    /// Work out the type of `e`, record it in `e.ty`, and return it.
    /// `expect` is only a hint (it decides what a bare number becomes);
    /// callers that need an exact type use `expect()` above.
    fn check(&mut self, e: &mut Expr, expect: Option<&Ty>) -> Ty {
        let ty = match self.check_inner(e, expect) {
            Ok(t) => t,
            Err((span, msg)) => {
                self.error(span, msg);
                Ty::Error
            }
        };
        e.ty = Some(ty.clone());
        ty
    }

    fn check_inner(&mut self, e: &mut Expr, expect: Option<&Ty>) -> Res<Ty> {
        let span = e.span;
        match &mut e.kind {
            ExprKind::Int(i) => {
                let t = match expect {
                    Some(Ty::Error) => return Ok(Ty::Error),
                    Some(t) if t.is_int() => t.clone(),
                    Some(t) if t.is_float() => {
                        return err(span, format!("an integer literal can't be {t}; write {i}.0 instead"));
                    }
                    _ => Ty::I32,
                };
                let (lo, hi) = t.range();
                if *i < lo || *i > hi {
                    return err(span, format!("literal {i} doesn't fit in {t}"));
                }
                Ok(t)
            }
            ExprKind::Float(_) => Ok(match expect {
                Some(Ty::Error) => Ty::Error,
                Some(t) if t.is_float() => t.clone(),
                _ => Ty::F64,
            }),
            ExprKind::Bool(_) => Ok(Ty::Bool),
            ExprKind::Var(name) => match self.lookup(name) {
                Some(t) => Ok(t.clone()),
                None if self.defs.variants.contains_key(name.as_str()) => {
                    let (en, idx) = self.defs.variants[name.as_str()].clone();
                    if self.defs.enums[&en].variants[idx].fields.is_empty() {
                        Ok(Ty::Named(en))
                    } else {
                        err(span, format!("{name} holds values; write it like ({name} ...)"))
                    }
                }
                None if self.defs.structs.contains_key(name.as_str()) => {
                    err(span, format!("{name} is a struct; build one like ({name} field-values ...)"))
                }
                None if self.fns.contains_key(name.as_str()) => {
                    err(span, format!("'{name}' is a function; functions can't be used as values yet"))
                }
                None => err(span, format!("unknown variable '{name}'")),
            },
            ExprKind::Array(items) => {
                let hint = match expect {
                    Some(Ty::Array(t)) => Some((**t).clone()),
                    _ => None,
                };
                if items.is_empty() {
                    return match (hint, expect) {
                        (Some(t), _) => Ok(Ty::Array(Box::new(t))),
                        (None, Some(Ty::Error)) => Ok(Ty::Error),
                        (None, _) => err(
                            span,
                            "can't tell what an empty array holds; add a type, like (let ((xs : [i32]) []) ...)",
                        ),
                    };
                }
                let mut refs: Vec<&mut Expr> = items.iter_mut().collect();
                let elem = self.unify(&mut refs, hint.as_ref());
                Ok(if elem == Ty::Error { Ty::Error } else { Ty::Array(Box::new(elem)) })
            }
            ExprKind::Tuple(items) => {
                let hints: Option<&Vec<Ty>> = match expect {
                    Some(Ty::Tuple(ts)) if ts.len() == items.len() => Some(ts),
                    _ => None,
                };
                let mut tys = Vec::new();
                for (i, it) in items.iter_mut().enumerate() {
                    tys.push(self.check(it, hints.map(|h| &h[i])));
                }
                Ok(if tys.contains(&Ty::Error) { Ty::Error } else { Ty::Tuple(tys) })
            }
            ExprKind::Call { func, args } => self.check_call(span, func.as_str(), args, expect),
            ExprKind::Cast { ty, expr } => {
                // a bare literal being cast adopts the target type, so
                // (as u8 300) is caught as "doesn't fit" instead of silently wrapping
                let hint = match (&expr.kind, ty.is_int(), ty.is_float()) {
                    (ExprKind::Int(_), true, _) | (ExprKind::Float(_), _, true) => Some(&*ty),
                    _ => None,
                };
                let from = self.check(expr, hint);
                if from == Ty::Error {
                    return Ok(ty.clone());
                }
                let ok = (from.is_numeric() && ty.is_numeric()) || (from == Ty::Bool && ty.is_int());
                if !ok {
                    self.error(span, format!("can't convert {from} to {ty}"));
                }
                Ok(ty.clone())
            }
            ExprKind::Let { name, ty, value, body } => {
                let vt = match ty.clone() {
                    Some(t) => {
                        self.expect(value, &t);
                        t
                    }
                    None => self.check(value, None),
                };
                *ty = Some(vt.clone()); // remember the type for the code generator
                self.scope.push((name.clone(), vt));
                let r = self.check(body, expect);
                self.scope.pop();
                Ok(r)
            }
            ExprKind::If { cond, then, els } => {
                self.expect(cond, &Ty::Bool);
                let mut branches = [&mut **then, &mut **els];
                Ok(self.unify(&mut branches, expect))
            }
            ExprKind::Match { scrutinee, arms } => Ok(self.check_match(span, scrutinee, arms, expect)),
            ExprKind::Field { expr, name } => {
                let t = self.check(expr, None);
                match &t {
                    Ty::Error => Ok(Ty::Error),
                    Ty::Named(n) if self.defs.structs.contains_key(n) => {
                        match self.defs.structs[n].fields.iter().find(|(f, _)| f == name) {
                            Some((_, ft)) => Ok(ft.clone()),
                            None => err(span, format!("struct {n} has no field '{name}'")),
                        }
                    }
                    other => err(span, format!("can't read field '{name}' of a value of type {other}, which isn't a struct")),
                }
            }
            ExprKind::With { base, updates } => {
                let t = self.check(base, None);
                let sd = match &t {
                    Ty::Named(n) => self.defs.structs.get(n).cloned(),
                    _ => None,
                };
                match sd {
                    Some(sd) => {
                        for (fname, fexpr) in updates.iter_mut() {
                            match sd.fields.iter().find(|(f, _)| f == fname) {
                                Some((_, fty)) => self.expect(fexpr, fty),
                                None => {
                                    self.error(fexpr.span, format!("struct {} has no field '{fname}'", sd.name));
                                    self.check(fexpr, None);
                                }
                            }
                        }
                        Ok(t)
                    }
                    None => {
                        if t != Ty::Error {
                            self.error(base.span, format!("with needs a struct, but got {t}"));
                        }
                        for (_, fexpr) in updates.iter_mut() {
                            self.check(fexpr, None);
                        }
                        Ok(Ty::Error)
                    }
                }
            }
            ExprKind::Str(_) => Ok(Ty::Str),
            ExprKind::Some(inner) => {
                let hint = match expect {
                    Some(Ty::Option(t)) => Some((**t).clone()),
                    _ => None,
                };
                let t = self.check(inner, hint.as_ref());
                Ok(if t == Ty::Error { Ty::Error } else { Ty::Option(Box::new(t)) })
            }
            ExprKind::None => match expect {
                Some(Ty::Option(t)) => Ok(Ty::Option(t.clone())),
                Some(Ty::Error) => Ok(Ty::Error),
                _ => err(
                    span,
                    "can't tell what type this None holds; use it where an (Option T) is expected, or give the variable a type",
                ),
            },
            ExprKind::Find { var, src, pred } => {
                let (_, elem) = self.check_source(src, "find");
                self.scope.push((var.clone(), elem.clone()));
                self.expect(pred, &Ty::Bool);
                self.scope.pop();
                Ok(if elem == Ty::Error { Ty::Error } else { Ty::Option(Box::new(elem)) })
            }
            ExprKind::Map { var, src, body } => {
                let (_, elem) = self.check_source(src, "map");
                let hint = match expect {
                    Some(Ty::Array(t)) => Some((**t).clone()),
                    _ => None,
                };
                self.scope.push((var.clone(), elem));
                let bt = self.check(body, hint.as_ref());
                self.scope.pop();
                Ok(if bt == Ty::Error { Ty::Error } else { Ty::Array(Box::new(bt)) })
            }
            ExprKind::Filter { var, src, pred } => {
                let (whole, elem) = self.check_source(src, "filter");
                self.scope.push((var.clone(), elem));
                self.expect(pred, &Ty::Bool);
                self.scope.pop();
                Ok(whole)
            }
            ExprKind::Fold { acc, acc_ty, init, var, src, body } => {
                let (_, elem) = self.check_source(src, "fold");
                // the accumulator's type: written down, or taken from the start value
                let t = match acc_ty.clone() {
                    Some(t) => {
                        self.expect(init, &t);
                        t
                    }
                    None => {
                        // a bare number as the start value adopts the type of what the
                        // fold must produce, or else the array's element type
                        let guess = match expect {
                            Some(t) if t.is_numeric() => Some(t.clone()),
                            _ if flexible(init) && has_float(init) && elem.is_float() => Some(elem.clone()),
                            _ if flexible(init) && !has_float(init) && elem.is_int() => Some(elem.clone()),
                            _ => None,
                        };
                        match guess {
                            Some(t) if flexible(init) => {
                                self.expect(init, &t);
                                t
                            }
                            _ => self.check(init, expect),
                        }
                    }
                };
                *acc_ty = Some(t.clone()); // remember the type for the code generator
                let base = self.scope.len();
                self.scope.push((acc.clone(), t.clone()));
                self.scope.push((var.clone(), elem));
                self.expect(body, &t);
                self.scope.truncate(base);
                Ok(t)
            }
            ExprKind::Seq(items) => {
                // every expression but the last is run only for its effects
                let last = items.len() - 1;
                for it in items[..last].iter_mut() {
                    self.check(it, None);
                }
                Ok(self.check(&mut items[last], expect))
            }
        }
    }

    /// Give all of `es` one common type, with bare numbers adapting to the rest.
    fn unify(&mut self, es: &mut [&mut Expr], hint: Option<&Ty>) -> Ty {
        let mut found: Option<Ty> = None;
        let mut poisoned = false;
        // first the expressions that already know their type...
        for e in es.iter_mut() {
            if flexible(e) {
                continue;
            }
            let t = {
                let h = found.as_ref().or(hint);
                self.check(e, h)
            };
            if t == Ty::Error {
                poisoned = true;
                continue;
            }
            match &found {
                None => found = Some(t),
                Some(f) if *f == t => {}
                Some(f) => {
                    let msg = format!("expected {f}, found {t}");
                    self.error(e.span, msg);
                }
            }
        }
        // ...then let the bare numbers take that type
        let target = match found {
            Some(t) => t,
            None if poisoned => Ty::Error,
            None => match hint {
                Some(t) => t.clone(),
                None if es.iter().any(|e| has_float(e)) => Ty::F64,
                None => Ty::I32,
            },
        };
        for e in es.iter_mut() {
            if flexible(e) {
                self.expect(e, &target);
            }
        }
        target
    }

    /// Check the array that map / filter / fold goes through.
    /// Returns its type and its element type (both `Ty::Error` if it isn't an array).
    fn check_source(&mut self, src: &mut Expr, form: &str) -> (Ty, Ty) {
        let t = self.check(src, None);
        match &t {
            Ty::Array(el) => {
                let el = (**el).clone();
                (t, el)
            }
            Ty::Error => (Ty::Error, Ty::Error),
            other => {
                self.error(src.span, format!("{form} needs an array to go through, but got {other}"));
                (Ty::Error, Ty::Error)
            }
        }
    }

    /// Reports a wrong argument count (still checking the arguments themselves,
    /// so their own mistakes show up too). Returns true if the count is right.
    fn check_arity(&mut self, span: Span, func: &str, args: &mut [Expr], want: usize) -> bool {
        if args.len() == want {
            return true;
        }
        let s = if want == 1 { "" } else { "s" };
        self.error(span, format!("'{func}' takes {want} argument{s}, but got {}", args.len()));
        for a in args.iter_mut() {
            self.check(a, None);
        }
        false
    }

    fn check_call(&mut self, span: Span, func: &str, args: &mut [Expr], expect: Option<&Ty>) -> Res<Ty> {
        if ARITH.contains(&func) {
            if !self.check_arity(span, func, args, 2) {
                return Ok(Ty::Error);
            }
            let hint = expect.filter(|t| t.is_numeric());
            let mut refs: Vec<&mut Expr> = args.iter_mut().collect();
            let t = self.unify(&mut refs, hint);
            if t == Ty::Error {
                return Ok(Ty::Error);
            }
            if !t.is_numeric() {
                return err(span, format!("'{func}' needs numbers, but got {t}"));
            }
            if func == "%" && !t.is_int() {
                return err(span, "'%' only works on integers");
            }
            return Ok(t);
        }
        if CMP.contains(&func) {
            if !self.check_arity(span, func, args, 2) {
                return Ok(Ty::Bool);
            }
            let mut refs: Vec<&mut Expr> = args.iter_mut().collect();
            let t = self.unify(&mut refs, None);
            let eq = func == "==" || func == "!=";
            if t != Ty::Error && !(t.is_numeric() || (eq && (t == Ty::Bool || t == Ty::Str))) {
                self.error(span, format!("'{func}' can't compare values of type {t}"));
            }
            return Ok(Ty::Bool);
        }
        match func {
            "and" | "or" => {
                if !self.check_arity(span, func, args, 2) {
                    return Ok(Ty::Bool);
                }
                for a in args.iter_mut() {
                    self.expect(a, &Ty::Bool);
                }
                Ok(Ty::Bool)
            }
            "not" => {
                if !self.check_arity(span, func, args, 1) {
                    return Ok(Ty::Bool);
                }
                self.expect(&mut args[0], &Ty::Bool);
                Ok(Ty::Bool)
            }
            "len" => {
                if !self.check_arity(span, func, args, 1) {
                    return Ok(Ty::U64);
                }
                let t = self.check(&mut args[0], None);
                if t != Ty::Error && !matches!(t, Ty::Array(_) | Ty::Str) {
                    self.error(args[0].span, format!("len needs an array or a string, but got {t}"));
                }
                Ok(Ty::U64)
            }
            // (concat a b): two arrays of the same type, or two strings, joined into a new one
            "concat" => {
                if !self.check_arity(span, func, args, 2) {
                    return Ok(Ty::Error);
                }
                let mut refs: Vec<&mut Expr> = args.iter_mut().collect();
                let t = self.unify(&mut refs, expect);
                if t != Ty::Error && !matches!(t, Ty::Array(_) | Ty::Str) {
                    self.error(span, format!("concat joins two arrays or two strings, but got {t}"));
                    return Ok(Ty::Error);
                }
                Ok(t)
            }
            // (show x): any value as text, the same text print would show
            "show" => {
                if self.check_arity(span, func, args, 1) {
                    self.check(&mut args[0], None);
                }
                Ok(Ty::Str)
            }
            // (bytes s) / (str xs): view text as an array of u8, and back
            "bytes" => {
                if self.check_arity(span, func, args, 1) {
                    self.expect(&mut args[0], &Ty::Str);
                }
                Ok(Ty::Array(Box::new(Ty::U8)))
            }
            "str" => {
                if self.check_arity(span, func, args, 1) {
                    self.expect(&mut args[0], &Ty::Array(Box::new(Ty::U8)));
                }
                Ok(Ty::Str)
            }
            // (unwrap o): the value inside (Some v); stops the program on None
            "unwrap" => {
                if !self.check_arity(span, func, args, 1) {
                    return Ok(Ty::Error);
                }
                let hint = expect.map(|t| Ty::Option(Box::new(t.clone())));
                let t = self.check(&mut args[0], hint.as_ref());
                match t {
                    Ty::Option(inner) => Ok(*inner),
                    Ty::Error => Ok(Ty::Error),
                    other => {
                        self.error(args[0].span, format!("unwrap needs an Option, but got {other}"));
                        Ok(Ty::Error)
                    }
                }
            }
            // (unwrap-or o fallback): the value inside (Some v), or the fallback for None
            "unwrap-or" => {
                if !self.check_arity(span, func, args, 2) {
                    return Ok(Ty::Error);
                }
                if flexible(&args[0]) {
                    // a bare None: the fallback tells us what it holds
                    let td = self.check(&mut args[1], expect);
                    self.expect(&mut args[0], &Ty::Option(Box::new(td.clone())));
                    return Ok(td);
                }
                let hint = expect.map(|t| Ty::Option(Box::new(t.clone())));
                let t = self.check(&mut args[0], hint.as_ref());
                match t {
                    Ty::Option(inner) => {
                        self.expect(&mut args[1], &inner);
                        Ok(*inner)
                    }
                    Ty::Error => {
                        self.check(&mut args[1], None);
                        Ok(Ty::Error)
                    }
                    other => {
                        self.error(args[0].span, format!("unwrap-or needs an Option, but got {other}"));
                        self.check(&mut args[1], None);
                        Ok(Ty::Error)
                    }
                }
            }
            // (try-get xs i): (Some element), or None if i is out of range
            "try-get" => {
                if !self.check_arity(span, func, args, 2) {
                    return Ok(Ty::Error);
                }
                let t = self.check(&mut args[0], None);
                self.expect(&mut args[1], &Ty::U64);
                match t {
                    Ty::Array(elem) => Ok(Ty::Option(elem)),
                    Ty::Str => Ok(Ty::Option(Box::new(Ty::U8))),
                    Ty::Error => Ok(Ty::Error),
                    other => {
                        self.error(args[0].span, format!("try-get needs an array or a string, but got {other}"));
                        Ok(Ty::Error)
                    }
                }
            }
            // (checked-div a b) / (checked-rem a b): None instead of stopping when b is 0
            "checked-div" | "checked-rem" => {
                if !self.check_arity(span, func, args, 2) {
                    return Ok(Ty::Error);
                }
                let hint = match expect {
                    Some(Ty::Option(t)) if t.is_int() => Some((**t).clone()),
                    _ => None,
                };
                let mut refs: Vec<&mut Expr> = args.iter_mut().collect();
                let t = self.unify(&mut refs, hint.as_ref());
                if t == Ty::Error {
                    return Ok(Ty::Error);
                }
                if !t.is_int() {
                    return err(span, format!("{func} needs integers, but got {t}"));
                }
                Ok(Ty::Option(Box::new(t)))
            }
            // (range n): the array 0, 1, ... n-1, with the same integer type as n
            "range" => {
                if !self.check_arity(span, func, args, 1) {
                    return Ok(Ty::Error);
                }
                let hint = match expect {
                    Some(Ty::Array(t)) if t.is_int() => Some((**t).clone()),
                    _ => None,
                };
                let t = self.check(&mut args[0], hint.as_ref());
                if t == Ty::Error {
                    return Ok(Ty::Error);
                }
                if !t.is_int() {
                    self.error(args[0].span, format!("range needs an integer length, but got {t}"));
                    return Ok(Ty::Error);
                }
                Ok(Ty::Array(Box::new(t)))
            }
            // (sum xs): add up an array of numbers (0 for an empty array)
            "sum" => {
                if !self.check_arity(span, func, args, 1) {
                    return Ok(Ty::Error);
                }
                let hint = expect.filter(|t| t.is_numeric()).map(|t| Ty::Array(Box::new(t.clone())));
                let t = self.check(&mut args[0], hint.as_ref());
                match t {
                    Ty::Array(el) if el.is_numeric() => Ok(*el),
                    Ty::Error => Ok(Ty::Error),
                    other => {
                        self.error(args[0].span, format!("sum needs an array of numbers, but got {other}"));
                        Ok(Ty::Error)
                    }
                }
            }
            // (print value): shows any value, then a newline; the result is the empty tuple {}
            "print" => {
                if self.check_arity(span, func, args, 1) {
                    self.check(&mut args[0], None);
                }
                Ok(Ty::Tuple(Vec::new()))
            }
            // (get array index): bounds-checked at run time, index is a u64
            "get" => {
                if !self.check_arity(span, func, args, 2) {
                    return Ok(Ty::Error);
                }
                let t = self.check(&mut args[0], None);
                self.expect(&mut args[1], &Ty::U64);
                match t {
                    Ty::Array(elem) => Ok(*elem),
                    Ty::Str => Ok(Ty::U8),
                    Ty::Error => Ok(Ty::Error),
                    other => {
                        self.error(args[0].span, format!("get needs an array or a string, but got {other}"));
                        Ok(Ty::Error)
                    }
                }
            }
            _ if self.defs.structs.contains_key(func) || self.defs.variants.contains_key(func) => {
                // building a struct, or an enum variant that holds values
                let (result, field_tys): (Ty, Vec<Ty>) = if let Some(sd) = self.defs.structs.get(func) {
                    (Ty::Named(sd.name.clone()), sd.fields.iter().map(|(_, t)| t.clone()).collect())
                } else {
                    let (en, idx) = self.defs.variants[func].clone();
                    (Ty::Named(en.clone()), self.defs.enums[&en].variants[idx].fields.clone())
                };
                if field_tys.is_empty() && !self.defs.structs.contains_key(func) {
                    // an enum variant that holds nothing is written bare: Empty, not (Empty)
                    self.error(span, format!("{func} holds no values; write it without parentheses"));
                    for a in args.iter_mut() {
                        self.check(a, None);
                    }
                    return Ok(result);
                }
                if !self.check_arity(span, func, args, field_tys.len()) {
                    return Ok(result);
                }
                for (a, ft) in args.iter_mut().zip(&field_tys) {
                    self.expect(a, ft);
                }
                Ok(result)
            }
            _ => {
                let sig = self.fns.get(func).map(|s| (s.params.clone(), s.ret.clone()));
                let Some((params, ret)) = sig else {
                    for a in args.iter_mut() {
                        self.check(a, None);
                    }
                    return err(span, format!("unknown function '{func}'"));
                };
                if !self.check_arity(span, func, args, params.len()) {
                    return Ok(ret);
                }
                for (a, p) in args.iter_mut().zip(&params) {
                    self.expect(a, p);
                }
                Ok(ret)
            }
        }
    }

    fn check_match(&mut self, span: Span, scrutinee: &mut Expr, arms: &mut [Arm], expect: Option<&Ty>) -> Ty {
        let st = self.check(scrutinee, None);
        let mut result: Option<Ty> = None;
        // pass 0: arms whose result type is already known; pass 1: bare-number arms
        for pass in 0..2 {
            if pass == 1 {
                let target = match &result {
                    Some(t) => t.clone(),
                    None => match expect {
                        Some(t) => t.clone(),
                        None if arms.iter().any(|a| has_float(&a.body)) => Ty::F64,
                        None => Ty::I32,
                    },
                };
                result = Some(target);
            }
            for arm in arms.iter_mut() {
                if (pass == 0) == flexible(&arm.body) {
                    continue;
                }
                let base = self.scope.len();
                self.bind_pattern(&arm.pat, &st);
                let dup = {
                    let added = &self.scope[base..];
                    added
                        .iter()
                        .enumerate()
                        .find(|(i, (n, _))| added[..*i].iter().any(|(m, _)| m == n))
                        .map(|(_, (n, _))| n.clone())
                };
                if let Some(n) = dup {
                    self.error(arm.pat.span, format!("'{n}' is bound twice in one pattern"));
                }
                if pass == 0 {
                    let want = match &result {
                        Some(t) if *t != Ty::Error => Some(t.clone()),
                        _ => expect.cloned(),
                    };
                    let t = self.check(&mut arm.body, want.as_ref());
                    if let Some(w) = &want {
                        if t != Ty::Error && *w != Ty::Error && t != *w {
                            self.error(
                                arm.body.span,
                                format!("match arms must all have the same type: expected {w}, found {t}"),
                            );
                        }
                    }
                    let replace = match &result {
                        None => true,
                        Some(Ty::Error) => t != Ty::Error,
                        _ => false,
                    };
                    if replace {
                        result = Some(t);
                    }
                } else {
                    let target = result.clone().unwrap();
                    self.expect(&mut arm.body, &target);
                }
                self.scope.truncate(base);
            }
        }
        if st != Ty::Error {
            let rows: Vec<Vec<P>> = arms.iter().map(|a| vec![simp(&a.pat)]).collect();
            if !exhaustive(&rows, &[st], &self.defs) {
                self.error(span, "this match doesn't cover every case; add a last arm like (_ ...)");
            }
        }
        result.unwrap()
    }

    /// check that pattern `p` fits a value of type `ty`, and add its names to scope
    fn bind_pattern(&mut self, p: &Pattern, ty: &Ty) {
        let unknown = *ty == Ty::Error;
        match &p.kind {
            PatKind::Wild => {}
            PatKind::Bind(n) => self.scope.push((n.clone(), ty.clone())),
            PatKind::Int(i) => {
                if unknown {
                    return;
                }
                if !ty.is_int() {
                    self.error(p.span, format!("an integer pattern can't match a value of type {ty}"));
                    return;
                }
                let (lo, hi) = ty.range();
                if *i < lo || *i > hi {
                    self.error(p.span, format!("pattern {i} doesn't fit in {ty}"));
                }
            }
            PatKind::Bool(_) => {
                if !unknown && *ty != Ty::Bool {
                    self.error(p.span, format!("true/false can't match a value of type {ty}"));
                }
            }
            PatKind::Ctor { name, args } => {
                // which struct or variant is this, and what does it hold?
                let (owner, field_tys): (Ty, Vec<Ty>) = if let Some(sd) = self.defs.structs.get(name) {
                    (Ty::Named(name.clone()), sd.fields.iter().map(|(_, t)| t.clone()).collect())
                } else {
                    let (en, idx) = self.defs.variants[name.as_str()].clone();
                    (Ty::Named(en.clone()), self.defs.enums[&en].variants[idx].fields.clone())
                };
                if !unknown && *ty != owner {
                    self.error(p.span, format!("{name} makes a {owner}, but this value is a {ty}"));
                }
                if args.len() != field_tys.len() {
                    self.error(p.span, format!("{name} holds {} value(s), but the pattern has {}", field_tys.len(), args.len()));
                    for sub in args {
                        self.bind_pattern(sub, &Ty::Error);
                    }
                } else {
                    for (sub, ft) in args.iter().zip(&field_tys) {
                        self.bind_pattern(sub, ft);
                    }
                }
            }
            PatKind::Str(_) => {
                if !unknown && *ty != Ty::Str {
                    self.error(p.span, format!("a string pattern can't match a value of type {ty}"));
                }
            }
            PatKind::None => {
                if !unknown && !matches!(ty, Ty::Option(_)) {
                    self.error(p.span, format!("None can't match a value of type {ty}"));
                }
            }
            PatKind::Some(sub) => match ty {
                Ty::Option(inner) => self.bind_pattern(sub, inner),
                _ => {
                    if !unknown {
                        self.error(p.span, format!("(Some ...) can't match a value of type {ty}"));
                    }
                    self.bind_pattern(sub, &Ty::Error);
                }
            },
            PatKind::Tuple(ps) => match ty {
                Ty::Tuple(ts) if ts.len() == ps.len() => {
                    for (sub, t) in ps.iter().zip(ts) {
                        self.bind_pattern(sub, t);
                    }
                }
                _ => {
                    if !unknown {
                        self.error(
                            p.span,
                            format!("a tuple pattern with {} parts can't match a value of type {ty}", ps.len()),
                        );
                    }
                    // still bind the names so they don't cause "unknown variable" errors
                    for sub in ps {
                        self.bind_pattern(sub, &Ty::Error);
                    }
                }
            },
        }
    }
}