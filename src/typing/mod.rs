use core::fmt;
use std::{collections::HashMap, fmt::Display};

use crate::{
    ast::{Expr, Func, Module, Path, Span, Stmt, Type, TypeKind},
    typing::{
        env::{Global, Local, Scope},
        infer::check_expr,
        sig::build_sig,
    },
};

pub mod env;
mod infer;
mod pattern;
pub use pattern::{ArmKind, classify_arm};
mod sig;
mod solve;
pub mod sub;

#[allow(dead_code)]
#[derive(Debug)]
pub enum Error {
    UnknownName(String, Span),
    TypeMismatch(Type, Type, Span),
    YieldOutsideCor(Span),
    AwaitOutsideCor(Span),
    BadAwait(Type, Span),
    NeedsTypeAnnotation(Expr, Span),
    BadLValue(Expr, Span),
    BadArraySize(usize, Span),
    BadTupleIndex(String, Span),
    BadPatternArity(usize, usize, Span),
    DuplicateBinding(String, Span),
    BadInt(Type, Span),
    UnconstrainedType(Span),
    UnknownPath(Path),
    CantUnifyAcrossOpen(Type, Span),
    BadOpen(Expr, Span),
    Private(String, Span),
    BadBuiltin(Span),
    RefutablePattern(Span),
}

impl Error {
    pub fn span(&self) -> Span {
        match self {
            Error::UnknownName(_, span)
            | Error::TypeMismatch(_, _, span)
            | Error::YieldOutsideCor(span)
            | Error::AwaitOutsideCor(span)
            | Error::BadAwait(_, span)
            | Error::NeedsTypeAnnotation(_, span)
            | Error::BadLValue(_, span)
            | Error::BadArraySize(_, span)
            | Error::BadTupleIndex(_, span)
            | Error::BadPatternArity(_, _, span)
            | Error::DuplicateBinding(_, span)
            | Error::RefutablePattern(span)
            | Error::BadInt(_, span)
            | Error::UnconstrainedType(span)
            | Error::CantUnifyAcrossOpen(_, span)
            | Error::BadOpen(_, span)
            | Error::Private(_, span)
            | Error::BadBuiltin(span) => *span,
            Error::UnknownPath(path) => path.span,
        }
    }
}

pub fn type_program(modules: &mut HashMap<Vec<String>, Module>) -> Result<Global, Vec<Error>> {
    let raw_sigs = modules
        .iter()
        .map(|(path, module)| (path.clone(), build_sig(module)))
        .collect();
    let raw_env = Global::new(raw_sigs);
    for (path, module) in modules.iter_mut() {
        let current = Path::new(path.clone(), Span::new(0, 0, 0));
        let uses = build_uses(&module.uses);
        resolve_module(&raw_env, &current, &uses, module);
    }
    let sigs = modules
        .iter()
        .map(|(path, module)| (path.clone(), build_sig(module)))
        .collect();
    let env = Global::new(sigs);
    let errors: Vec<_> = modules
        .iter_mut()
        .flat_map(|(path, module)| {
            let uses = build_uses(&module.uses);
            module
                .funcs
                .iter_mut()
                .map(|func| (path.clone(), uses.clone(), func))
                .collect::<Vec<_>>()
        })
        .filter_map(|(path, uses, (_, func))| {
            let path = Path {
                path,
                span: func.result.span,
            };
            type_function(&path, &uses, func, &env).err()
        })
        .collect();
    if errors.is_empty() {
        Ok(env)
    } else {
        Err(errors)
    }
}

pub type Uses = HashMap<String, (Vec<String>, String)>;

fn build_uses(paths: &[Path]) -> Uses {
    let mut uses = HashMap::new();
    for path in paths {
        if let Some(name) = path.path.last().cloned() {
            let module = path.path[..path.path.len() - 1].to_vec();
            uses.entry(name)
                .or_insert((module, path.path.last().unwrap().clone()));
        }
    }
    uses
}

fn resolve_named(global: &Global, current: &Path, uses: &Uses, path: &mut Path, name: &str) {
    if !path.path.is_empty() {
        return;
    }
    // Local definitions shadow imports, qualified paths bypass both.
    // Probe even for the root module so a local keeps the empty path
    // and `lookup_bare_func` finds it before the import.
    {
        let probe = Path::new(current.path.clone(), path.span);
        if global.get_struct(&probe, name).is_ok()
            || global.get_func(&probe, name).is_ok()
            || global.get_enum(&probe, name).is_ok()
        {
            path.path = current.path.clone();
            return;
        }
    }
    if let Some((module, item)) = uses.get(name) {
        path.path = module.clone();
        let _ = item;
    }
}

fn resolve_type(global: &Global, current: &Path, uses: &Uses, typ: &mut Type) {
    for child in &mut typ.children {
        resolve_type(global, current, uses, child);
    }
    if let TypeKind::Named(path, name) = &mut typ.kind {
        let name = name.clone();
        resolve_named(global, current, uses, path, &name);
    }
}

fn resolve_module(global: &Global, current: &Path, uses: &Uses, module: &mut Module) {
    for strukt in module.structs.values_mut() {
        for field in strukt.fields.values_mut() {
            resolve_type(global, current, uses, field);
        }
    }
    for en in module.enums.values_mut() {
        for variant in en.variants.iter_mut() {
            for payload in variant.payload.iter_mut() {
                resolve_type(global, current, uses, payload);
            }
        }
    }
    for func in module.funcs.values_mut() {
        for (_, typ) in &mut func.args {
            resolve_type(global, current, uses, typ);
        }
        resolve_type(global, current, uses, &mut func.result);
        if let Some(body) = &mut func.body {
            resolve_expr_types(global, current, uses, body);
        }
    }
}

fn resolve_expr_types(global: &Global, current: &Path, uses: &Uses, expr: &mut Expr) {
    match expr {
        Expr::Var(..) | Expr::Literal(..) => {}
        Expr::Func(path, name, _, _) => {
            let name = name.clone();
            resolve_named(global, current, uses, path, &name);
        }
        Expr::Op(_, args, _, _) => {
            for arg in args {
                resolve_expr_types(global, current, uses, arg);
            }
        }
        Expr::Call(func, args, _, _) => {
            resolve_expr_types(global, current, uses, func);
            for arg in args {
                resolve_expr_types(global, current, uses, arg);
            }
        }
        Expr::Block(stmts, tail, _) => {
            for stmt in stmts {
                match stmt {
                    Stmt::Let(_, annot, val) => {
                        if let Some(annot) = annot {
                            resolve_type(global, current, uses, annot);
                        }
                        resolve_expr_types(global, current, uses, val);
                    }
                    Stmt::Set(lval, val) => {
                        resolve_expr_types(global, current, uses, lval);
                        resolve_expr_types(global, current, uses, val);
                    }
                    Stmt::Expr(val) => resolve_expr_types(global, current, uses, val),
                }
            }
            if let Some(tail) = tail {
                resolve_expr_types(global, current, uses, tail);
            }
        }
        Expr::Field(inner, _, _, _) => resolve_expr_types(global, current, uses, inner),
        Expr::Tuple(elems, typ, _) => {
            for elem in elems {
                resolve_expr_types(global, current, uses, elem);
            }
            if let Some(typ) = typ {
                resolve_type(global, current, uses, typ);
            }
        }
        Expr::Match(scrut, arms, typ, _) => {
            resolve_expr_types(global, current, uses, scrut);
            for (_, body) in arms {
                resolve_expr_types(global, current, uses, body);
            }
            if let Some(typ) = typ {
                resolve_type(global, current, uses, typ);
            }
        }
        Expr::Array(_, elems, elem_type, _) => {
            for elem in elems.iter_mut().flatten() {
                resolve_expr_types(global, current, uses, elem);
            }
            if let Some(elem_type) = elem_type {
                resolve_type(global, current, uses, elem_type);
            }
        }
        Expr::Any(inner, _, _) => resolve_expr_types(global, current, uses, inner),
    }
}

fn type_function(
    current: &Path,
    uses: &Uses,
    func: &mut Func,
    global: &Global,
) -> Result<(), Error> {
    if func.is_builtin && (func.is_cor || func.body.is_some()) {
        return Err(Error::BadBuiltin(func.result.span));
    }
    for (_, typ) in &mut func.args {
        resolve_type(global, current, uses, typ);
    }
    resolve_type(global, current, uses, &mut func.result);
    if let Some(body) = &mut func.body {
        resolve_expr_types(global, current, uses, body);
    }
    let mut local = Local::new(func.is_cor, func.result.clone());
    let mut scope = Scope::default();

    for (name, typ) in &func.args {
        scope.set_var(name.clone(), typ.clone());
    }

    local.enter_block();
    if let Some(body) = &mut func.body {
        check_expr(
            body,
            &func.result,
            global,
            current,
            uses,
            &mut local,
            &scope,
        )?;
        let tail = body.get_type();
        local.exit_block(&tail, func.result.span)?;
    }

    let sub = local.solve(func.result.span)?;
    sub.func(func);
    Ok(())
}

impl Display for Error {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Error::UnknownName(name, _) => write!(f, "Unknown name {name}"),
            Error::TypeMismatch(a, b, _) => write!(f, "Expected type {a}, got type {b}"),
            Error::YieldOutsideCor(_) => write!(f, "Yield outside of a coroutine"),
            Error::AwaitOutsideCor(_) => write!(f, "Await outside of a coroutine"),
            Error::BadAwait(typ, _) => write!(f, "Cannot await value of type {typ}"),
            Error::NeedsTypeAnnotation(..) => {
                write!(f, "Expression needs a type annotation")
            }
            Error::BadLValue(..) => {
                write!(f, "Expression is not a valid assignment target")
            }
            Error::BadArraySize(size, _) => write!(f, "Invalid array size {size}"),
            Error::BadTupleIndex(index, _) => write!(f, "Bad tuple index {index}"),
            Error::BadPatternArity(expected, got, _) => {
                write!(
                    f,
                    "Wrong number of fields in pattern: expected {expected}, got {got}"
                )
            }
            Error::DuplicateBinding(name, _) => write!(f, "Duplicate binding {name}"),
            Error::BadInt(typ, _) => write!(f, "Bad integer type {typ}"),
            Error::UnconstrainedType(_) => write!(f, "Type annotation required"),
            Error::UnknownPath(path) => write!(f, "Unknown path {path:?}"),
            Error::CantUnifyAcrossOpen(typ, _) => write!(f, "Cannot unify across open type {typ}"),
            Error::BadOpen(..) => write!(f, "Cannot open expression"),
            Error::Private(name, _) => write!(f, "{name} is private"),
            Error::BadBuiltin(_) => write!(f, "builtin func must have no body"),
            Error::RefutablePattern(_) => write!(f, "refutable pattern in let"),
        }
    }
}
