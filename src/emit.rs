//! The C code generator: turns a type-checked `Program` into one C file.
//!
//! Every expression is compiled into plain C statements that store their
//! result in a temporary variable; `expr()` hands back the name of that
//! variable (or a literal). That keeps the generated C portable (no compiler
//! extensions) and makes `if` / `match` easy: they become C `if` chains.
//!
//! Tail calls: when a function calls *itself* as the very last thing it does,
//! the call becomes "assign the parameters, jump back to the top" instead of a
//! real call, so such recursion runs as a loop and never grows the stack.

use crate::ast::*;
use std::collections::{HashMap, HashSet};
use std::fmt::Write as _;

const RUNTIME: &str = include_str!("runtime.h");

const MAIN_WRAPPER: &str = "
int main(void) {
    arsp_arena root = { NULL, 0 };
    int32_t code = arsp_fn_main(&root);
    arsp_arena_free(&root);
    return (int)code;
}
";

// ---------- names ----------

/// Make any Arsp name safe to use inside a C identifier:
/// letters and digits stay, everything else becomes _xx (its byte in hex).
fn mangle(name: &str) -> String {
    let mut s = String::new();
    for c in name.chars() {
        if c.is_ascii_alphanumeric() {
            s.push(c);
        } else {
            let mut buf = [0u8; 4];
            for b in c.encode_utf8(&mut buf).bytes() {
                let _ = write!(s, "_{b:02x}");
            }
        }
    }
    s
}

fn fn_cname(name: &str) -> String {
    format!("arsp_fn_{}", mangle(name))
}

// ---------- types ----------

fn prim_ctype(ty: &Ty) -> &'static str {
    match ty {
        Ty::I8 => "int8_t",
        Ty::I16 => "int16_t",
        Ty::I32 => "int32_t",
        Ty::I64 => "int64_t",
        Ty::U8 => "uint8_t",
        Ty::U16 => "uint16_t",
        Ty::U32 => "uint32_t",
        Ty::U64 => "uint64_t",
        Ty::F32 => "float",
        Ty::F64 => "double",
        Ty::Bool => "bool",
        _ => unreachable!("not a primitive type: {ty}"),
    }
}

fn bits(ty: &Ty) -> u32 {
    match ty {
        Ty::I8 | Ty::U8 => 8,
        Ty::I16 | Ty::U16 => 16,
        Ty::I32 | Ty::U32 => 32,
        _ => 64,
    }
}

/// Does a value of this type point into an arena (an array, a string, or a
/// struct / enum / tuple / Option holding one)?
fn has_array(ty: &Ty, defs: &TypeDefs) -> bool {
    match ty {
        Ty::Array(_) | Ty::Str => true,
        Ty::Tuple(ts) => ts.iter().any(|t| has_array(t, defs)),
        Ty::Option(t) => has_array(t, defs),
        Ty::Named(n) => {
            if let Some(sd) = defs.structs.get(n) {
                sd.fields.iter().any(|(_, t)| has_array(t, defs))
            } else if let Some(ed) = defs.enums.get(n) {
                ed.variants.iter().flat_map(|v| &v.fields).any(|t| has_array(t, defs))
            } else {
                false
            }
        }
        _ => false,
    }
}

/// Hands out a C type for every Arsp type, writing a `typedef` the first time
/// an array or tuple type is seen. Also writes the C function that prints
/// values of each array / tuple type.
struct Types {
    /// the program's structs and enums
    defs: TypeDefs,
    /// forward declarations (`typedef struct X X;`), so types can refer to each other through arrays
    fwd: String,
    named_done: HashSet<String>,
    /// the C text of every array / tuple / Option / struct / enum type
    type_defs: String,
    names: HashMap<String, String>,
    next: usize,
    print_protos: String,
    print_defs: String,
    print_names: HashMap<String, String>,
    print_next: usize,
}

impl Types {
    fn new(defs: TypeDefs) -> Types {
        Types {
            defs,
            fwd: String::new(),
            named_done: HashSet::new(),
            type_defs: String::new(),
            names: HashMap::new(),
            next: 0,
            print_protos: String::new(),
            print_defs: String::new(),
            print_names: HashMap::new(),
            print_next: 0,
        }
    }

    fn ctype(&mut self, ty: &Ty) -> String {
        match ty {
            Ty::Array(elem) => {
                let key = ty.to_string();
                if let Some(n) = self.names.get(&key) {
                    return n.clone();
                }
                let elem_c = self.ctype(elem);
                let name = format!("arsp_arr{}", self.next);
                self.next += 1;
                let _ = writeln!(self.type_defs, "typedef struct {{ {elem_c} *data; uint64_t len; }} {name}; /* {key} */");
                self.names.insert(key, name.clone());
                name
            }
            Ty::Tuple(parts) => {
                let key = ty.to_string();
                if let Some(n) = self.names.get(&key) {
                    return n.clone();
                }
                let part_cs: Vec<String> = parts.iter().map(|p| self.ctype(p)).collect();
                let name = format!("arsp_tup{}", self.next);
                self.next += 1;
                let mut fields = String::new();
                for (i, c) in part_cs.iter().enumerate() {
                    let _ = write!(fields, "{c} f{i}; ");
                }
                if fields.is_empty() {
                    fields.push_str("char unused; "); // C has no empty structs
                }
                let _ = writeln!(self.type_defs, "typedef struct {{ {fields}}} {name}; /* {key} */");
                self.names.insert(key, name.clone());
                name
            }
            Ty::Str => "arsp_str".to_string(),
            Ty::Named(n) => {
                let cname = format!("arsp_s_{}", mangle(n));
                // mark it first: a type can mention itself through an array
                if !self.named_done.insert(n.clone()) {
                    return cname;
                }
                let _ = writeln!(self.fwd, "typedef struct {cname} {cname};");
                if let Some(sd) = self.defs.structs.get(n).cloned() {
                    let mut fields = String::new();
                    for (i, (_, t)) in sd.fields.iter().enumerate() {
                        let c = self.ctype(t);
                        let _ = write!(fields, "{c} f{i}; ");
                    }
                    if fields.is_empty() {
                        fields.push_str("char unused; "); // C has no empty structs
                    }
                    let _ = writeln!(self.type_defs, "struct {cname} {{ {fields}}};");
                } else if let Some(ed) = self.defs.enums.get(n).cloned() {
                    // a tag saying which variant, plus a union of what each variant holds
                    let mut members = String::new();
                    for (k, v) in ed.variants.iter().enumerate() {
                        if v.fields.is_empty() {
                            continue;
                        }
                        let mut fields = String::new();
                        for (i, t) in v.fields.iter().enumerate() {
                            let c = self.ctype(t);
                            let _ = write!(fields, "{c} f{i}; ");
                        }
                        let _ = write!(members, "struct {{ {fields}}} v{k}; ");
                    }
                    let union = if members.is_empty() { String::new() } else { format!(" union {{ {members}}} u;") };
                    let _ = writeln!(self.type_defs, "struct {cname} {{ int tag;{union} }};");
                }
                cname
            }
            Ty::Option(inner) => {
                let key = ty.to_string();
                if let Some(n) = self.names.get(&key) {
                    return n.clone();
                }
                let inner_c = self.ctype(inner);
                let name = format!("arsp_opt{}", self.next);
                self.next += 1;
                let _ = writeln!(self.type_defs, "typedef struct {{ bool is_some; {inner_c} value; }} {name}; /* {key} */");
                self.names.insert(key, name.clone());
                name
            }
            Ty::Error => unreachable!("type errors are reported before code generation"),
            prim => prim_ctype(prim).to_string(),
        }
    }

    /// Name of the C function that writes a value of type `ty` to an `arsp_out`.
    /// `nested` is true for values inside arrays, tuples and Options, where a
    /// string is shown in quotes instead of as plain text.
    fn print_fn(&mut self, ty: &Ty, nested: bool) -> String {
        match ty {
            Ty::Str => (if nested { "arsp_put_str_q" } else { "arsp_put_str" }).to_string(),
            Ty::Array(elem) => {
                let key = ty.to_string();
                if let Some(n) = self.print_names.get(&key) {
                    return n.clone();
                }
                let elem_fn = self.print_fn(elem, true);
                let c = self.ctype(ty);
                let name = format!("arsp_put_t{}", self.print_next);
                self.print_next += 1;
                let _ = writeln!(
                    self.print_defs,
                    "static void {name}(arsp_out *o, {c} v) {{\n    uint64_t i;\n    arsp_out_char(o, '[');\n    for (i = 0; i < v.len; i++) {{\n        if (i > 0) arsp_out_char(o, ' ');\n        {elem_fn}(o, v.data[i]);\n    }}\n    arsp_out_char(o, ']');\n}}\n"
                );
                self.print_names.insert(key, name.clone());
                name
            }
            Ty::Tuple(parts) => {
                let key = ty.to_string();
                if let Some(n) = self.print_names.get(&key) {
                    return n.clone();
                }
                let part_fns: Vec<String> = parts.iter().map(|p| self.print_fn(p, true)).collect();
                let c = self.ctype(ty);
                let name = format!("arsp_put_t{}", self.print_next);
                self.print_next += 1;
                let mut body = String::from("    (void)v;\n    arsp_out_char(o, '{');\n");
                for (i, f) in part_fns.iter().enumerate() {
                    if i > 0 {
                        body.push_str("    arsp_out_char(o, ' ');\n");
                    }
                    let _ = writeln!(body, "    {f}(o, v.f{i});");
                }
                body.push_str("    arsp_out_char(o, '}');\n");
                let _ = writeln!(self.print_defs, "static void {name}(arsp_out *o, {c} v) {{\n{body}}}\n");
                self.print_names.insert(key, name.clone());
                name
            }
            Ty::Named(n) => {
                if let Some(name) = self.print_names.get(n) {
                    return name.clone();
                }
                let name = format!("arsp_put_t{}", self.print_next);
                self.print_next += 1;
                // reserve the name before looking inside: the type may contain itself
                self.print_names.insert(n.clone(), name.clone());
                let c = self.ctype(ty);
                let _ = writeln!(self.print_protos, "static void {name}(arsp_out *o, {c} v);");
                let mut body = String::new();
                if let Some(sd) = self.defs.structs.get(n).cloned() {
                    let _ = writeln!(body, "    arsp_out_cstr(o, \"({n}\");");
                    for (i, (_, t)) in sd.fields.iter().enumerate() {
                        let f = self.print_fn(t, true);
                        let _ = writeln!(body, "    arsp_out_char(o, ' ');\n    {f}(o, v.f{i});");
                    }
                    body.push_str("    arsp_out_char(o, ')');\n");
                } else if let Some(ed) = self.defs.enums.get(n).cloned() {
                    for (k, v) in ed.variants.iter().enumerate() {
                        let _ = writeln!(body, "    {}if (v.tag == {k}) {{", if k > 0 { "else " } else { "" });
                        if v.fields.is_empty() {
                            let _ = writeln!(body, "        arsp_out_cstr(o, \"{}\");", v.name);
                        } else {
                            let _ = writeln!(body, "        arsp_out_cstr(o, \"({}\");", v.name);
                            for (i, t) in v.fields.iter().enumerate() {
                                let f = self.print_fn(t, true);
                                let _ = writeln!(body, "        arsp_out_char(o, ' ');\n        {f}(o, v.u.v{k}.f{i});");
                            }
                            body.push_str("        arsp_out_char(o, ')');\n");
                        }
                        body.push_str("    }\n");
                    }
                }
                let _ = writeln!(self.print_defs, "static void {name}(arsp_out *o, {c} v) {{\n    (void)v;\n{body}}}\n");
                name
            }
            Ty::Option(inner) => {
                let key = ty.to_string();
                if let Some(n) = self.print_names.get(&key) {
                    return n.clone();
                }
                let inner_fn = self.print_fn(inner, true);
                let c = self.ctype(ty);
                let name = format!("arsp_put_t{}", self.print_next);
                self.print_next += 1;
                let _ = writeln!(
                    self.print_defs,
                    "static void {name}(arsp_out *o, {c} v) {{\n    if (v.is_some) {{\n        arsp_out_cstr(o, \"(Some \");\n        {inner_fn}(o, v.value);\n        arsp_out_char(o, ')');\n    }} else {{\n        arsp_out_cstr(o, \"None\");\n    }}\n}}\n"
                );
                self.print_names.insert(key, name.clone());
                name
            }
            Ty::Error => unreachable!("type errors are reported before code generation"),
            prim => format!("arsp_put_{prim}"),
        }
    }
}

// ---------- literals ----------

fn int_lit(i: i128, ty: &Ty) -> String {
    match ty {
        Ty::I64 if i == i64::MIN as i128 => "INT64_MIN".to_string(),
        Ty::I64 => format!("INT64_C({i})"),
        Ty::U64 => format!("UINT64_C({i})"),
        _ => {
            let c = prim_ctype(ty);
            if i < 0 {
                format!("(({c})({i}))")
            } else {
                format!("(({c}){i})")
            }
        }
    }
}

fn float_lit(f: f64, ty: &Ty) -> String {
    let is32 = *ty == Ty::F32;
    if f.is_infinite() {
        let inf = if f > 0.0 { "(1.0/0.0)" } else { "(-1.0/0.0)" };
        return if is32 { format!("((float){inf})") } else { inf.to_string() };
    }
    let s = format!("{f:?}"); // "1.5", "100.0", "1e-7": all valid C
    if is32 {
        format!("{s}f")
    } else {
        s
    }
}

// ---------- patterns ----------

/// What a pattern needs: a list of C conditions that must all hold, and the
/// names it binds (name, type, C expression that reads the value).
fn pat_test(p: &Pattern, ty: &Ty, access: &str, conds: &mut Vec<String>, binds: &mut Vec<(String, Ty, String)>, defs: &TypeDefs) {
    match &p.kind {
        PatKind::Wild => {}
        PatKind::Bind(n) => binds.push((n.clone(), ty.clone(), access.to_string())),
        PatKind::Int(i) => conds.push(format!("{access} == {}", int_lit(*i, ty))),
        PatKind::Bool(true) => conds.push(access.to_string()),
        PatKind::Bool(false) => conds.push(format!("!{access}")),
        PatKind::Str(s) => {
            // compare against the text's bytes, every one written as a \xHH escape
            let hex: String = s.bytes().map(|b| format!("\\x{b:02x}")).collect();
            conds.push(format!("arsp_str_is({access}, \"{hex}\", {})", s.len()));
        }
        PatKind::None => conds.push(format!("!{access}.is_some")),
        PatKind::Ctor { name, args } => {
            if let Some(sd) = defs.structs.get(name) {
                for (k, (sub, (_, fty))) in args.iter().zip(&sd.fields).enumerate() {
                    pat_test(sub, fty, &format!("{access}.f{k}"), conds, binds, defs);
                }
            } else if let Some((en, idx)) = defs.variants.get(name) {
                // the tag is tested first; && stops before looking inside the wrong variant
                conds.push(format!("{access}.tag == {idx}"));
                for (k, (sub, fty)) in args.iter().zip(&defs.enums[en].variants[*idx].fields).enumerate() {
                    pat_test(sub, fty, &format!("{access}.u.v{idx}.f{k}"), conds, binds, defs);
                }
            }
        }
        PatKind::Some(sub) => {
            conds.push(format!("{access}.is_some"));
            if let Ty::Option(inner) = ty {
                pat_test(sub, inner, &format!("{access}.value"), conds, binds, defs);
            }
        }
        PatKind::Tuple(ps) => {
            if let Ty::Tuple(ts) = ty {
                for (k, (sub, t)) in ps.iter().zip(ts).enumerate() {
                    pat_test(sub, t, &format!("{access}.f{k}"), conds, binds, defs);
                }
            }
        }
    }
}

// ---------- tail calls ----------

/// Does `e` call function `name` in tail position (as the last thing it does)?
fn tail_calls_self(e: &Expr, name: &str) -> bool {
    match &e.kind {
        ExprKind::Call { func, .. } => func == name,
        ExprKind::If { then, els, .. } => tail_calls_self(then, name) || tail_calls_self(els, name),
        ExprKind::Match { arms, .. } => arms.iter().any(|a| tail_calls_self(&a.body, name)),
        ExprKind::Let { body, .. } => tail_calls_self(body, name),
        ExprKind::Seq(items) => items.last().map_or(false, |l| tail_calls_self(l, name)),
        _ => false,
    }
}

// ---------- fused array pipelines ----------
//
// `(sum (map (x (range n)) (* x x)))` does not build an array of n squares and
// then add it up. The steps (range, map, filter) are peeled apart and run as
// ONE loop; each element goes through every step and into the final consumer
// (sum, fold, or the output array) before the next element is looked at.

/// One step of a pipeline: a `map` or a `filter`.
struct Stage<'e> {
    is_filter: bool,
    var: &'e str,   // the name the step's lambda gives each element
    body: &'e Expr, // the map body, or the filter test
}

/// Peel nested map / filter forms off `e`. Returns the array expression at the
/// very bottom (the source) and pushes the steps, outermost first.
fn flatten<'e>(e: &'e Expr, stages: &mut Vec<Stage<'e>>) -> &'e Expr {
    match &e.kind {
        ExprKind::Map { var, src, body } => {
            stages.push(Stage { is_filter: false, var, body });
            flatten(src, stages)
        }
        ExprKind::Filter { var, src, pred } => {
            stages.push(Stage { is_filter: true, var, body: pred });
            flatten(src, stages)
        }
        _ => e,
    }
}

/// Where a pipeline's elements come from, already evaluated.
enum Leaf {
    Range { n: String, ty: Ty },
    Array { a: String, elem: Ty },
}

// ---------- one function body ----------

struct FnEmit<'a> {
    types: &'a mut Types,
    out: String,
    indent: usize,
    tmp: usize,
    env: Vec<(String, String)>, // Arsp variable name -> C variable name
    fn_name: String,
    params: Vec<(String, Ty)>, // C name and type of each parameter
    tail_loop: bool,           // does this function loop on tail calls to itself?
    reset_arena: bool,         // may its private arena be emptied on each trip around the loop?
}

impl<'a> FnEmit<'a> {
    fn line(&mut self, s: impl AsRef<str>) {
        for _ in 0..self.indent {
            self.out.push_str("    ");
        }
        self.out.push_str(s.as_ref());
        self.out.push('\n');
    }

    fn fresh_var(&mut self, name: &str) -> String {
        self.tmp += 1;
        format!("v_{}_{}", mangle(name), self.tmp)
    }

    /// `T tN = init;` and return `tN`
    fn temp(&mut self, ty: &Ty, init: &str) -> String {
        let c = self.types.ctype(ty);
        let t = format!("t{}", self.tmp);
        self.tmp += 1;
        self.line(format!("{c} {t} = {init};"));
        t
    }

    /// `T tN;` (assigned later by the branches of an if / match)
    fn declare(&mut self, ty: &Ty) -> String {
        let c = self.types.ctype(ty);
        let t = format!("t{}", self.tmp);
        self.tmp += 1;
        self.line(format!("{c} {t};"));
        t
    }

    /// Emit code for `e` and return a C expression for its value.
    /// `tail` says `e` is the last thing the function does. An empty string
    /// means "this code jumped back to the top of the function, so there is
    /// no value" (only a tail call to itself does that).
    fn expr(&mut self, e: &Expr, tail: bool) -> String {
        let ty = e.ty.clone().expect("the type checker gives every expression a type");
        match &e.kind {
            ExprKind::Int(i) => int_lit(*i, &ty),
            ExprKind::Float(f) => float_lit(*f, &ty),
            ExprKind::Bool(b) => b.to_string(),
            ExprKind::Var(n) => match self.env.iter().rev().find(|(s, _)| s == n) {
                Some((_, c)) => c.clone(),
                None => {
                    // not a variable, so it's an enum variant that holds no values
                    let (_, idx) = self.types.defs.variants.get(n).cloned().expect("the type checker rejects unknown names");
                    self.temp(&ty, &format!("{{ .tag = {idx} }}"))
                }
            },
            ExprKind::Field { expr, name } => {
                let v = self.expr(expr, false);
                let Some(Ty::Named(sn)) = &expr.ty else { unreachable!("fields belong to structs") };
                let idx = self.types.defs.structs[sn].fields.iter().position(|(f, _)| f == name).expect("checked");
                self.temp(&ty, &format!("{v}.f{idx}"))
            }
            ExprKind::With { base, updates } => {
                let v = self.expr(base, false);
                let Some(Ty::Named(sn)) = &base.ty else { unreachable!("with updates structs") };
                let sn = sn.clone();
                let copy = self.temp(&ty, &v);
                for (fname, fexpr) in updates {
                    let val = self.expr(fexpr, false);
                    let idx = self.types.defs.structs[&sn].fields.iter().position(|(f, _)| f == fname).expect("checked");
                    self.line(format!("{copy}.f{idx} = {val};"));
                }
                copy
            }
            ExprKind::Array(items) => {
                let vals: Vec<String> = items.iter().map(|i| self.expr(i, false)).collect();
                let Ty::Array(elem) = &ty else { unreachable!() };
                let elem_c = self.types.ctype(elem);
                let arr_c = self.types.ctype(&ty);
                let id = self.tmp;
                self.tmp += 1;
                if vals.is_empty() {
                    self.line(format!("{arr_c} t{id} = {{ NULL, 0 }};"));
                } else {
                    self.line(format!("{elem_c} *d{id} = ({elem_c} *)arsp_alloc(ar, {} * sizeof({elem_c}));", vals.len()));
                    for (i, v) in vals.iter().enumerate() {
                        self.line(format!("d{id}[{i}] = {v};"));
                    }
                    self.line(format!("{arr_c} t{id} = {{ d{id}, {} }};", vals.len()));
                }
                format!("t{id}")
            }
            ExprKind::Tuple(items) => {
                let vals: Vec<String> = items.iter().map(|i| self.expr(i, false)).collect();
                let init = if vals.is_empty() { "{ 0 }".to_string() } else { format!("{{ {} }}", vals.join(", ")) };
                self.temp(&ty, &init)
            }
            ExprKind::Call { func, args } => self.call(e, &ty, func, args, tail),
            ExprKind::Cast { ty: to, expr } => {
                let v = self.expr(expr, false);
                let from = expr.ty.clone().expect("typed");
                if from == *to {
                    return v;
                }
                let init = if from.is_float() && to.is_int() {
                    format!("arsp_f2i_{to}((double){v})")
                } else {
                    format!("({}){v}", prim_ctype(to))
                };
                self.temp(to, &init)
            }
            ExprKind::Let { name, ty: var_ty, value, body } => {
                let v = self.expr(value, false);
                let vt = var_ty.clone().expect("typed");
                let ct = self.types.ctype(&vt);
                let c = self.fresh_var(name);
                self.line(format!("{ct} {c} = {v};"));
                self.env.push((name.clone(), c));
                let r = self.expr(body, tail);
                self.env.pop();
                r
            }
            ExprKind::Str(s) => {
                let id = self.tmp;
                self.tmp += 1;
                let bytes = s.as_bytes();
                if bytes.is_empty() {
                    self.line(format!("arsp_str t{id} = {{ NULL, 0 }};"));
                } else {
                    let list: Vec<String> = bytes.iter().map(|b| b.to_string()).collect();
                    self.line(format!("static const uint8_t s{id}[] = {{ {} }};", list.join(", ")));
                    self.line(format!("arsp_str t{id} = {{ (uint8_t *)s{id}, {} }};", bytes.len()));
                }
                format!("t{id}")
            }
            ExprKind::Some(inner) => {
                let v = self.expr(inner, false);
                self.temp(&ty, &format!("{{ true, {v} }}"))
            }
            ExprKind::None => self.temp(&ty, "{ .is_some = false }"),
            ExprKind::Find { var, src, pred } => {
                // like a fold that stops at the first element passing the test
                let id = self.tmp;
                self.tmp += 1;
                let oc = self.types.ctype(&ty);
                self.line(format!("{oc} t{id} = {{ .is_some = false }};"));
                let mut stages = Vec::new();
                let leaf_e = flatten(src, &mut stages);
                stages.reverse();
                let leaf = self.eval_leaf(leaf_e);
                self.loop_over(&leaf, &stages, &mut |s, cur, cur_ty| {
                    let base = s.env.len();
                    let xc = s.types.ctype(cur_ty);
                    let xv = s.fresh_var(var);
                    s.line(format!("{xc} {xv} = {cur};"));
                    s.env.push((var.clone(), xv.clone()));
                    let p = s.expr(pred, false);
                    s.line(format!("if ({p}) {{"));
                    s.indent += 1;
                    s.line(format!("t{id}.is_some = true;"));
                    s.line(format!("t{id}.value = {xv};"));
                    s.line("break;");
                    s.indent -= 1;
                    s.line("}");
                    s.env.truncate(base);
                });
                format!("t{id}")
            }
            ExprKind::Map { .. } | ExprKind::Filter { .. } => self.materialize(e, &ty),
            ExprKind::Fold { acc, acc_ty, init, var, src, body } => {
                let t = acc_ty.clone().expect("typed");
                let init_v = self.expr(init, false);
                let accv = self.fresh_var(acc);
                let ct = self.types.ctype(&t);
                self.line(format!("{ct} {accv} = {init_v};"));
                let mut stages = Vec::new();
                let leaf_e = flatten(src, &mut stages);
                stages.reverse();
                let leaf = self.eval_leaf(leaf_e);
                self.loop_over(&leaf, &stages, &mut |s, cur, cur_ty| {
                    let base = s.env.len();
                    s.env.push((acc.clone(), accv.clone()));
                    let xc = s.types.ctype(cur_ty);
                    let xv = s.fresh_var(var);
                    s.line(format!("{xc} {xv} = {cur};"));
                    s.env.push((var.clone(), xv));
                    let r = s.expr(body, false);
                    s.line(format!("{accv} = {r};"));
                    s.env.truncate(base);
                });
                accv
            }
            ExprKind::Seq(items) => {
                let (last, init) = items.split_last().expect("do has at least one expression");
                for it in init {
                    self.expr(it, false);
                }
                self.expr(last, tail)
            }
            ExprKind::If { cond, then, els } => {
                let c = self.expr(cond, false);
                let r = self.declare(&ty);
                let mut has_value = false;
                self.line(format!("if ({c}) {{"));
                self.indent += 1;
                let a = self.expr(then, tail);
                if !a.is_empty() {
                    self.line(format!("{r} = {a};"));
                    has_value = true;
                }
                self.indent -= 1;
                self.line("} else {");
                self.indent += 1;
                let b = self.expr(els, tail);
                if !b.is_empty() {
                    self.line(format!("{r} = {b};"));
                    has_value = true;
                }
                self.indent -= 1;
                self.line("}");
                if has_value { r } else { String::new() }
            }
            ExprKind::Match { scrutinee, arms } => {
                let s = self.expr(scrutinee, false);
                let st = scrutinee.ty.clone().expect("typed");
                let r = self.declare(&ty);
                let n = arms.len();
                let mut has_value = false;
                for (i, arm) in arms.iter().enumerate() {
                    let mut conds = Vec::new();
                    let mut binds = Vec::new();
                    pat_test(&arm.pat, &st, &s, &mut conds, &mut binds, &self.types.defs);
                    let cond = if conds.is_empty() { "1".to_string() } else { conds.join(" && ") };
                    // the checker proved the arms cover every case, so the last
                    // arm needs no test: it runs when all the others didn't
                    let header = match (i, i + 1 == n) {
                        (0, true) => "{".to_string(),
                        (0, false) => format!("if ({cond}) {{"),
                        (_, true) => "} else {".to_string(),
                        _ => format!("}} else if ({cond}) {{"),
                    };
                    self.line(header);
                    self.indent += 1;
                    let env_len = self.env.len();
                    for (name, bty, access) in binds {
                        let ct = self.types.ctype(&bty);
                        let c = self.fresh_var(&name);
                        self.line(format!("{ct} {c} = {access};"));
                        self.env.push((name, c));
                    }
                    let b = self.expr(&arm.body, tail);
                    if !b.is_empty() {
                        self.line(format!("{r} = {b};"));
                        has_value = true;
                    }
                    self.env.truncate(env_len);
                    self.indent -= 1;
                }
                self.line("}");
                if has_value { r } else { String::new() }
            }
        }
    }

    /// Evaluate the bottom of a pipeline: a `(range n)` or any array expression.
    fn eval_leaf(&mut self, leaf: &Expr) -> Leaf {
        if let ExprKind::Call { func, args } = &leaf.kind {
            if func == "range" {
                let n = self.expr(&args[0], false);
                return Leaf::Range { n, ty: args[0].ty.clone().expect("typed") };
            }
        }
        let a = self.expr(leaf, false);
        let Some(Ty::Array(elem)) = &leaf.ty else { unreachable!("pipeline sources are arrays") };
        Leaf::Array { a, elem: (**elem).clone() }
    }

    /// C expression for how many elements the source holds (an upper bound on
    /// how many a pipeline built from it can produce).
    fn leaf_len(&mut self, leaf: &Leaf) -> String {
        match leaf {
            Leaf::Range { n, .. } => self.temp(&Ty::U64, &format!("({n} > 0) ? (uint64_t){n} : 0")),
            Leaf::Array { a, .. } => format!("{a}.len"),
        }
    }

    /// Emit one C loop over the source, pass each element through `stages`,
    /// and give whatever comes out to `sink` (which emits the consuming code).
    fn loop_over(&mut self, leaf: &Leaf, stages: &[Stage], sink: &mut dyn FnMut(&mut FnEmit<'a>, &str, &Ty)) {
        let id = self.tmp;
        self.tmp += 1;
        let mut cur: String;
        let mut cur_ty: Ty;
        match leaf {
            Leaf::Range { n, ty } => {
                let c = prim_ctype(ty);
                self.line(format!("for ({c} i{id} = 0; i{id} < {n}; i{id}++) {{"));
                self.indent += 1;
                cur = format!("i{id}");
                cur_ty = ty.clone();
            }
            Leaf::Array { a, elem } => {
                self.line(format!("for (uint64_t i{id} = 0; i{id} < {a}.len; i{id}++) {{"));
                self.indent += 1;
                let ec = self.types.ctype(elem);
                self.line(format!("{ec} e{id} = {a}.data[i{id}];"));
                cur = format!("e{id}");
                cur_ty = elem.clone();
            }
        }
        let mut open_ifs = 0;
        for st in stages {
            // the step's variable exists only inside its own lambda
            let base = self.env.len();
            let xc = self.types.ctype(&cur_ty);
            let xv = self.fresh_var(st.var);
            self.line(format!("{xc} {xv} = {cur};"));
            self.env.push((st.var.to_string(), xv));
            if st.is_filter {
                let p = self.expr(st.body, false);
                self.line(format!("if ({p}) {{"));
                self.indent += 1;
                open_ifs += 1;
            } else {
                cur = self.expr(st.body, false);
                cur_ty = st.body.ty.clone().expect("typed");
            }
            self.env.truncate(base);
        }
        sink(self, &cur, &cur_ty);
        for _ in 0..open_ifs {
            self.indent -= 1;
            self.line("}");
        }
        self.indent -= 1;
        self.line("}");
    }

    /// A pipeline whose result is used as an array: allocate room for as many
    /// elements as the source has, run the loop, and keep the count that got through.
    fn materialize(&mut self, e: &Expr, ty: &Ty) -> String {
        let mut stages = Vec::new();
        let leaf_e = flatten(e, &mut stages);
        stages.reverse();
        let leaf = self.eval_leaf(leaf_e);
        let Ty::Array(elem) = ty else { unreachable!() };
        let elem_c = self.types.ctype(elem);
        let arr_c = self.types.ctype(ty);
        let (line, col) = (e.span.line, e.span.col);
        let id = self.tmp;
        self.tmp += 1;
        let cap = self.leaf_len(&leaf);
        self.line(format!("{elem_c} *d{id} = ({elem_c} *)arsp_alloc_array(ar, {cap}, sizeof({elem_c}), {line}, {col});"));
        self.line(format!("uint64_t n{id} = 0;"));
        self.loop_over(&leaf, &stages, &mut |s, cur, _| {
            s.line(format!("d{id}[n{id}++] = {cur};"));
        });
        self.line(format!("{arr_c} t{id} = {{ d{id}, n{id} }};"));
        format!("t{id}")
    }

    /// `(sum xs)`: add the elements up as they come out of the pipeline.
    fn sum(&mut self, src: &Expr, ty: &Ty) -> String {
        let mut stages = Vec::new();
        let leaf_e = flatten(src, &mut stages);
        stages.reverse();
        let leaf = self.eval_leaf(leaf_e);
        let acc = self.temp(ty, "0");
        let ct = prim_ctype(ty);
        let ut = if bits(ty) <= 32 { "uint32_t" } else { "uint64_t" };
        let float = ty.is_float();
        self.loop_over(&leaf, &stages, &mut |s, cur, _| {
            if float {
                s.line(format!("{acc} = ({ct})({acc} + {cur});"));
            } else {
                // in unsigned types, where overflow wraps around
                s.line(format!("{acc} = ({ct})(({ut}){acc} + ({ut}){cur});"));
            }
        });
        acc
    }

    fn call(&mut self, e: &Expr, ty: &Ty, func: &str, args: &[Expr], tail: bool) -> String {
        let (line, col) = (e.span.line, e.span.col);

        // pipelines evaluate their own arguments, inside their loop
        if func == "range" {
            return self.materialize(e, ty);
        }
        if func == "sum" {
            return self.sum(&args[0], ty);
        }

        // `and` / `or` must not evaluate their right side unless needed
        if func == "and" || func == "or" {
            let a = self.expr(&args[0], false);
            let r = self.temp(&Ty::Bool, &a);
            let test = if func == "and" { r.clone() } else { format!("!{r}") };
            self.line(format!("if ({test}) {{"));
            self.indent += 1;
            let b = self.expr(&args[1], false);
            self.line(format!("{r} = {b};"));
            self.indent -= 1;
            self.line("}");
            return r;
        }

        let a: Vec<String> = args.iter().map(|x| self.expr(x, false)).collect();
        match func {
            "+" | "-" | "*" => {
                let ct = prim_ctype(ty);
                let init = if ty.is_float() {
                    format!("({ct})({} {func} {})", a[0], a[1])
                } else {
                    // do the math in unsigned types, where overflow wraps around
                    let ut = if bits(ty) <= 32 { "uint32_t" } else { "uint64_t" };
                    format!("({ct})(({ut}){} {func} ({ut}){})", a[0], a[1])
                };
                self.temp(ty, &init)
            }
            "/" | "%" => {
                let init = if ty.is_float() {
                    format!("({})({} / {})", prim_ctype(ty), a[0], a[1])
                } else {
                    let which = if func == "/" { "div" } else { "rem" };
                    format!("arsp_{which}_{ty}({}, {}, {line}, {col})", a[0], a[1])
                };
                self.temp(ty, &init)
            }
            "==" | "!=" if args[0].ty == Some(Ty::Str) => {
                let same = format!("arsp_str_eq({}, {})", a[0], a[1]);
                self.temp(&Ty::Bool, &if func == "==" { same } else { format!("!{same}") })
            }
            "<" | "<=" | ">" | ">=" | "==" | "!=" => self.temp(&Ty::Bool, &format!("{} {func} {}", a[0], a[1])),
            "not" => self.temp(&Ty::Bool, &format!("!{}", a[0])),
            "len" => self.temp(&Ty::U64, &format!("{}.len", a[0])),
            "get" => {
                let (xs, i) = (&a[0], &a[1]);
                self.line(format!("if ({i} >= {xs}.len) arsp_panic_bounds({i}, {xs}.len, {line}, {col});"));
                self.temp(ty, &format!("{xs}.data[{i}]"))
            }
            "print" => {
                let f = self.types.print_fn(args[0].ty.as_ref().expect("typed"), false);
                let id = self.tmp;
                self.tmp += 1;
                self.line(format!("arsp_out o{id} = {{ stdout, NULL, NULL, 0, 0 }};"));
                self.line(format!("{f}(&o{id}, {});", a[0]));
                self.line(format!("arsp_out_char(&o{id}, '\\n');"));
                let c = self.types.ctype(ty);
                format!("({c}){{ 0 }}")
            }
            "show" => {
                // the same text print would write, collected into a new string
                let f = self.types.print_fn(args[0].ty.as_ref().expect("typed"), false);
                let id = self.tmp;
                self.tmp += 1;
                self.line(format!("arsp_out o{id} = {{ NULL, ar, NULL, 0, 0 }};"));
                self.line(format!("{f}(&o{id}, {});", a[0]));
                self.line(format!("arsp_str t{id} = {{ o{id}.data, o{id}.len }};"));
                format!("t{id}")
            }
            "bytes" | "str" => self.temp(ty, &format!("{{ {0}.data, {0}.len }}", a[0])),
            "concat" => {
                let (xs, ys) = (&a[0], &a[1]);
                let elem_c = match ty {
                    Ty::Str => "uint8_t".to_string(),
                    Ty::Array(el) => self.types.ctype(el),
                    _ => unreachable!("the checker only allows arrays and strings here"),
                };
                let c = self.types.ctype(ty);
                let id = self.tmp;
                self.tmp += 1;
                self.line(format!("uint64_t n{id} = {xs}.len + {ys}.len;"));
                self.line(format!("if (n{id} < {xs}.len) arsp_panic(\"array too large\", {line}, {col});"));
                self.line(format!("{elem_c} *d{id} = ({elem_c} *)arsp_alloc_array(ar, n{id}, sizeof({elem_c}), {line}, {col});"));
                self.line(format!("if ({xs}.len > 0) memcpy(d{id}, {xs}.data, (size_t){xs}.len * sizeof({elem_c}));"));
                self.line(format!("if ({ys}.len > 0) memcpy(d{id} + {xs}.len, {ys}.data, (size_t){ys}.len * sizeof({elem_c}));"));
                self.line(format!("{c} t{id} = {{ d{id}, n{id} }};"));
                format!("t{id}")
            }
            "unwrap" => {
                let o = &a[0];
                self.line(format!("if (!{o}.is_some) arsp_panic(\"called unwrap on None\", {line}, {col});"));
                self.temp(ty, &format!("{o}.value"))
            }
            "unwrap-or" => {
                let (o, d) = (&a[0], &a[1]);
                self.temp(ty, &format!("{o}.is_some ? {o}.value : {d}"))
            }
            "try-get" => {
                let (xs, i) = (&a[0], &a[1]);
                let c = self.types.ctype(ty);
                let id = self.tmp;
                self.tmp += 1;
                self.line(format!("{c} t{id} = {{ .is_some = false }};"));
                self.line(format!("if ({i} < {xs}.len) {{ t{id}.is_some = true; t{id}.value = {xs}.data[{i}]; }}"));
                format!("t{id}")
            }
            "checked-div" | "checked-rem" => {
                let (x, y) = (&a[0], &a[1]);
                let Ty::Option(inner) = ty else { unreachable!() };
                let which = if func == "checked-div" { "div" } else { "rem" };
                let c = self.types.ctype(ty);
                let id = self.tmp;
                self.tmp += 1;
                self.line(format!("{c} t{id} = {{ .is_some = false }};"));
                self.line(format!(
                    "if ({y} != 0) {{ t{id}.is_some = true; t{id}.value = arsp_{which}_{inner}({x}, {y}, {line}, {col}); }}"
                ));
                format!("t{id}")
            }
            _ if self.types.defs.structs.contains_key(func) => {
                let init = if a.is_empty() { "{ 0 }".to_string() } else { format!("{{ {} }}", a.join(", ")) };
                self.temp(ty, &init)
            }
            _ if self.types.defs.variants.contains_key(func) => {
                let idx = self.types.defs.variants[func].1;
                self.temp(ty, &format!("{{ .tag = {idx}, .u.v{idx} = {{ {} }} }}", a.join(", ")))
            }
            _ => {
                if tail && self.tail_loop && func == self.fn_name {
                    return self.tail_call(a);
                }
                let mut cargs = a;
                cargs.push("ar".to_string());
                self.temp(ty, &format!("{}({})", fn_cname(func), cargs.join(", ")))
            }
        }
    }

    /// A call to the current function as its last act: instead of calling,
    /// overwrite the parameters with the new values and go back to the top.
    fn tail_call(&mut self, new_args: Vec<String>) -> String {
        let params = self.params.clone();
        // copy the new values first: they may read the very parameters
        // we are about to overwrite (think (f b a) swapping two parameters)
        let temps: Vec<String> = new_args.iter().zip(&params).map(|(v, (_, t))| self.temp(t, v)).collect();
        if self.reset_arena {
            self.line("arsp_arena_reset(&local);");
        }
        for ((p, _), t) in params.iter().zip(&temps) {
            self.line(format!("{p} = {t};"));
        }
        self.line("continue;");
        String::new()
    }
}

// ---------- whole program ----------

/// Returns (prototype, definition) for one function.
fn emit_fn(types: &mut Types, f: &FnDef) -> (String, String) {
    let ret_c = types.ctype(&f.ret);
    // A function whose result contains no array can't leak arena memory to its
    // caller, so everything it allocates goes in a private arena that is freed
    // when it returns. A function that returns arrays allocates in the arena
    // its caller handed it, so the result outlives the call.
    let scratch = !has_array(&f.ret, &types.defs);
    let tail_loop = tail_calls_self(&f.body, &f.name);
    // When such a function loops, nothing from one trip around the loop can be
    // needed on the next one unless an array is passed along, so (if no
    // parameter holds an array) the private arena can be emptied every trip.
    let reset_arena = scratch && tail_loop && !f.params.iter().any(|p| has_array(&p.ty, &types.defs));

    let mut em = FnEmit {
        types,
        out: String::new(),
        indent: 1,
        tmp: 0,
        env: Vec::new(),
        fn_name: f.name.clone(),
        params: Vec::new(),
        tail_loop,
        reset_arena,
    };
    let mut params = Vec::new();
    for p in &f.params {
        let c = em.fresh_var(&p.name);
        let ct = em.types.ctype(&p.ty);
        params.push(format!("{ct} {c}"));
        em.env.push((p.name.clone(), c.clone()));
        em.params.push((c, p.ty.clone()));
    }
    params.push("arsp_arena *ar_in".to_string());
    let sig = format!("static ARSP_UNUSED {ret_c} {}({})", fn_cname(&f.name), params.join(", "));

    if scratch {
        em.line("arsp_arena local = { NULL, 0 };");
        em.line("arsp_arena *ar = &local;");
        em.line("(void)ar_in;");
    } else {
        em.line("arsp_arena *ar = ar_in;");
    }
    em.line("(void)ar;");
    if tail_loop {
        em.line("for (;;) {");
        em.indent += 1;
    }
    let result = em.expr(&f.body, true);
    if !result.is_empty() {
        if scratch {
            em.line("arsp_arena_free(&local);");
        }
        em.line(format!("return {result};"));
    }
    if tail_loop {
        em.indent -= 1;
        em.line("}");
    }

    let proto = format!("{sig};\n");
    let def = format!("/* (fn {}) */\n{sig} {{\n{}}}\n\n", f.name, em.out);
    (proto, def)
}

pub fn emit_program(p: &Program) -> Result<String, String> {
    match p.fns.iter().find(|f| f.name == "main") {
        None => return Err("the program has no main function; add one like (fn main () : i32 ...)".to_string()),
        Some(m) if !m.params.is_empty() || m.ret != Ty::I32 => {
            return Err(format!("{}:{}: main must be declared as (fn main () : i32 ...)", m.span.line, m.span.col));
        }
        Some(_) => {}
    }

    let mut types = Types::new(TypeDefs::new(p));
    let mut protos = String::new();
    let mut bodies = String::new();
    for f in &p.fns {
        let (proto, body) = emit_fn(&mut types, f);
        protos.push_str(&proto);
        bodies.push_str(&body);
    }

    let mut out = String::new();
    out.push_str("/* generated by arsp */\n");
    out.push_str(RUNTIME);
    out.push_str("\n/* ---- types ---- */\n");
    out.push_str(&types.fwd);
    out.push_str(&types.type_defs);
    out.push_str("\n/* ---- printing ---- */\n");
    out.push_str(&types.print_protos);
    out.push_str(&types.print_defs);
    out.push_str("\n/* ---- function prototypes ---- */\n");
    out.push_str(&protos);
    out.push_str("\n/* ---- functions ---- */\n");
    out.push_str(&bodies);
    out.push_str(MAIN_WRAPPER);
    Ok(out)
}