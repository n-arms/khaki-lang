use std::collections::HashSet;

use crate::{
    ast::{Path, Pattern, Span, Struct, Type, TypeKind},
    typing::{
        Error, Uses,
        env::{Global, Local, Scope},
        sub::Sub,
    },
};

// Duplicate names are rejected before binding, so binding takes the same
// flat params as check_expr and infer_expr.
pub fn check_duplicates(pat: &Pattern) -> Result<(), Error> {
    let mut seen = HashSet::new();
    check_dup(pat, &mut seen)
}

fn check_dup(pat: &Pattern, seen: &mut HashSet<String>) -> Result<(), Error> {
    match pat {
        Pattern::Var(name, span) => {
            if name == "_" {
                return Ok(());
            }
            if !seen.insert(name.clone()) {
                return Err(Error::DuplicateBinding(name.clone(), *span));
            }
            Ok(())
        }
        Pattern::Tuple(elems, _, _)
        | Pattern::Struct(_, elems, _, _)
        | Pattern::Enum(_, _, elems, _, _) => {
            for sub in elems {
                check_dup(sub, seen)?;
            }
            Ok(())
        }
    }
}

pub fn bind_pattern(
    pat: &Pattern,
    typ: Type,
    global: &Global,
    current: &Path,
    uses: &Uses,
    local: &mut Local,
    scope: &mut Scope,
) -> Result<(), Error> {
    match pat {
        Pattern::Enum(..) => Err(Error::UnknownName("enum".into(), typ.span)),
        Pattern::Var(name, _) => {
            if name != "_" {
                scope.set_var(name.clone(), typ);
            }
            Ok(())
        }
        Pattern::Tuple(elems, rest, span) => {
            let mut resolved = typ;
            local.apply_type(&mut resolved);
            match &resolved.kind {
                TypeKind::Tuple => {
                    let children = resolved.children.clone();
                    if *rest {
                        if elems.len() > children.len() {
                            return Err(Error::BadPatternArity(children.len(), elems.len(), *span));
                        }
                    } else if elems.len() != children.len() {
                        return Err(Error::BadPatternArity(children.len(), elems.len(), *span));
                    }
                    for (sub_pat, child) in elems.iter().zip(children.iter()) {
                        bind_pattern(sub_pat, child.clone(), global, current, uses, local, scope)?;
                    }
                    Ok(())
                }
                TypeKind::Unif(_) => {
                    if *rest {
                        return Err(Error::UnconstrainedType(*span));
                    }
                    let mut children = Vec::with_capacity(elems.len());
                    for _ in elems {
                        children.push(local.fresh(*span));
                    }
                    let expected = Type {
                        kind: TypeKind::Tuple,
                        span: *span,
                        children: children.clone(),
                    };
                    local.unify(resolved, expected, *span)?;
                    for (sub_pat, child) in elems.iter().zip(children.iter()) {
                        bind_pattern(sub_pat, child.clone(), global, current, uses, local, scope)?;
                    }
                    Ok(())
                }
                _ => {
                    let mut children = Vec::with_capacity(elems.len());
                    for _ in elems {
                        children.push(local.fresh(*span));
                    }
                    let expected = Type {
                        kind: TypeKind::Tuple,
                        span: *span,
                        children,
                    };
                    local.unify(expected, resolved, *span)?;
                    Ok(())
                }
            }
        }
        Pattern::Struct(name, elems, rest, span) => {
            let (def_path, strukt) = lookup_bare_struct(global, current, uses, name, *span)?;
            let strukt = strukt.clone();
            let mut resolved = typ;
            local.apply_type(&mut resolved);
            let children = match &resolved.kind {
                TypeKind::Named(path, struct_name)
                    if struct_name == name && path.path == def_path.path =>
                {
                    resolved.children.clone()
                }
                TypeKind::Unif(_) => {
                    let mut fresh = Vec::with_capacity(strukt.generics.len());
                    for _ in &strukt.generics {
                        fresh.push(local.fresh(*span));
                    }
                    let expected = Type::named(def_path, name.clone(), fresh.clone(), *span);
                    local.unify(resolved, expected, *span)?;
                    fresh
                }
                _ => {
                    let mut fresh = Vec::with_capacity(strukt.generics.len());
                    for _ in &strukt.generics {
                        fresh.push(local.fresh(*span));
                    }
                    let expected = Type::named(def_path, name.clone(), fresh, *span);
                    return local.unify(expected, resolved, *span);
                }
            };
            let mut sub = Sub::default();
            for (param, arg) in strukt.generics.iter().zip(children.iter()) {
                sub.set_generic(param.clone(), arg.clone());
            }
            let mut fields = Vec::with_capacity(strukt.fields.iter().count());
            for (_, field) in strukt.fields.iter() {
                let mut field = field.clone();
                sub.typ(&mut field);
                fields.push(field);
            }
            if *rest {
                if elems.len() > fields.len() {
                    return Err(Error::BadPatternArity(fields.len(), elems.len(), *span));
                }
            } else if elems.len() != fields.len() {
                return Err(Error::BadPatternArity(fields.len(), elems.len(), *span));
            }
            for (sub_pat, field) in elems.iter().zip(fields.iter()) {
                bind_pattern(sub_pat, field.clone(), global, current, uses, local, scope)?;
            }
            Ok(())
        }
    }
}

fn lookup_bare_struct<'g>(
    global: &'g Global,
    current: &Path,
    uses: &Uses,
    name: &str,
    span: Span,
) -> Result<(Path, &'g Struct), Error> {
    let current_probe = Path::new(current.path.clone(), span);
    if let Ok(strukt) = global.get_struct(&current_probe, name) {
        return Ok((current_probe, strukt));
    }
    if let Some((module, item)) = uses.get(name)
        && let Ok(strukt) = global.get_struct(&Path::new(module.clone(), span), item)
        && (module == &current.path || strukt.is_pub)
    {
        return Ok((Path::new(module.clone(), span), strukt));
    }
    let root = Path::new(vec![], span);
    if current.path != root.path
        && let Ok(strukt) = global.get_struct(&root, name)
        && strukt.is_pub
    {
        return Ok((root, strukt));
    }
    Err(Error::UnknownName(name.to_owned(), span))
}
