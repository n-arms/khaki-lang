use std::collections::HashSet;

use crate::{
    ast::{Enum, Path, Pattern, Span, Struct, Type, TypeKind},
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
        Pattern::Enum(enum_path, variant, elems, rest, span) => {
            let (def_path, en) = resolve_enum_path(global, current, uses, enum_path, *span)?;
            let en = en.clone();
            bind_enum_variant(
                &def_path, &en, variant, elems, *rest, *span, typ, global, current, uses, local,
                scope,
            )?;
            Ok(())
        }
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
            let (def_path, strukt) = match lookup_bare_struct(global, current, uses, name, *span) {
                Ok(found) => found,
                Err(_) => {
                    // Bare `Variant(...)` in the enum's defining module resolves
                    // to that enum's variant (implicit `use Enum::*`).
                    if let Some((enum_path, en, variant)) =
                        lookup_bare_variant(global, current, name, *span)
                    {
                        let en = en.clone();
                        bind_enum_variant(
                            &enum_path, &en, &variant, elems, *rest, *span, typ, global, current,
                            uses, local, scope,
                        )?;
                        return Ok(());
                    }
                    return Err(Error::UnknownName(name.clone(), *span));
                }
            };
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

fn variant_payloads(en: &Enum, variant: &str, span: Span) -> Result<Vec<Type>, Error> {
    en.variants
        .iter()
        .find(|v| v.name == *variant)
        .map(|v| v.payload.clone())
        .ok_or_else(|| Error::UnknownName(variant.to_owned(), span))
}

pub fn resolve_enum_path<'g>(
    global: &'g Global,
    current: &Path,
    uses: &Uses,
    enum_path: &Path,
    span: Span,
) -> Result<(Path, &'g Enum), Error> {
    if enum_path.path.is_empty() {
        return Err(Error::UnknownName(String::new(), span));
    }
    let enum_name = enum_path.path.last().unwrap().clone();
    let module_prefix: Vec<String> = enum_path.path[..enum_path.path.len() - 1].to_vec();
    if module_prefix.is_empty() {
        // Bare `Enum::Variant`: Enum in current, uses, or root.
        let current_probe = Path::new(current.path.clone(), span);
        if let Ok(en) = global.get_enum(&current_probe, &enum_name) {
            return Ok((current_probe, en));
        }
        if let Some((module, item)) = uses.get(&enum_name)
            && let Ok(en) = global.get_enum(&Path::new(module.clone(), span), item)
            && (module == &current.path || en.is_pub)
        {
            return Ok((Path::new(module.clone(), span), en));
        }
        let root = Path::new(vec![], span);
        if current.path != root.path
            && let Ok(en) = global.get_enum(&root, &enum_name)
            && en.is_pub
        {
            return Ok((root, en));
        }
        return Err(Error::UnknownName(enum_name, span));
    }
    // Qualified `mod::Enum::Variant`: module prefix + enum.
    let module_path = Path::new(module_prefix, span);
    match global.get_enum(&module_path, &enum_name) {
        Ok(en) => {
            if module_path.path != current.path && !en.is_pub {
                return Err(Error::Private(enum_name, span));
            }
            Ok((module_path, en))
        }
        Err(_) => Err(Error::UnknownName(enum_name, span)),
    }
}

fn lookup_bare_variant<'g>(
    global: &'g Global,
    current: &Path,
    variant: &str,
    span: Span,
) -> Option<(Path, &'g Enum, String)> {
    let probe = Path::new(current.path.clone(), span);
    let module_sig = global.get_module(&probe).ok()?;
    let mut found = None;
    for en in module_sig.enums.values() {
        if en.variants.iter().any(|v| v.name == variant) {
            if found.is_some() {
                // Ambiguous across enums: force qualification.
                return None;
            }
            found = Some((probe.clone(), en, variant.to_owned()));
        }
    }
    found
}

#[allow(clippy::too_many_arguments)]
fn bind_enum_variant(
    def_path: &Path,
    en: &Enum,
    variant: &str,
    elems: &[Pattern],
    rest: bool,
    span: Span,
    typ: Type,
    global: &Global,
    current: &Path,
    uses: &Uses,
    local: &mut Local,
    scope: &mut Scope,
) -> Result<(), Error> {
    let payloads = variant_payloads(en, variant, span)?;
    let mut resolved = typ;
    local.apply_type(&mut resolved);
    let children = match &resolved.kind {
        TypeKind::Named(path, name) if name == &en.name && path.path == def_path.path => {
            resolved.children.clone()
        }
        TypeKind::Unif(_) => {
            let mut fresh = Vec::with_capacity(en.generics.len());
            for _ in &en.generics {
                fresh.push(local.fresh(span));
            }
            let expected = Type::named(def_path.clone(), en.name.clone(), fresh.clone(), span);
            local.unify(resolved, expected, span)?;
            fresh
        }
        _ => {
            let mut fresh = Vec::with_capacity(en.generics.len());
            for _ in &en.generics {
                fresh.push(local.fresh(span));
            }
            let expected = Type::named(def_path.clone(), en.name.clone(), fresh, span);
            return local.unify(expected, resolved, span);
        }
    };
    let mut sub = Sub::default();
    for (param, arg) in en.generics.iter().zip(children.iter()) {
        sub.set_generic(param.clone(), arg.clone());
    }
    let mut fields: Vec<Type> = payloads
        .into_iter()
        .map(|mut field| {
            sub.typ(&mut field);
            field
        })
        .collect();
    for field in fields.iter_mut() {
        local.apply_type(field);
    }
    if rest {
        if elems.len() > fields.len() {
            return Err(Error::BadPatternArity(fields.len(), elems.len(), span));
        }
    } else if elems.len() != fields.len() {
        return Err(Error::BadPatternArity(fields.len(), elems.len(), span));
    }
    for (sub_pat, field) in elems.iter().zip(fields.iter()) {
        bind_pattern(sub_pat, field.clone(), global, current, uses, local, scope)?;
    }
    Ok(())
}

fn contains_never(typ: &Type) -> bool {
    if matches!(&typ.kind, TypeKind::Primitive(crate::ast::Prim::Never)) {
        return true;
    }
    typ.children.iter().any(contains_never)
}

pub fn single_habitable_variant(
    global: &Global,
    current: &Path,
    uses: &Uses,
    typ: &Type,
    local: &mut Local,
    span: Span,
) -> Result<Option<(Path, Enum, String)>, Error> {
    let mut resolved = typ.clone();
    local.apply_type(&mut resolved);
    let TypeKind::Named(path, name) = &resolved.kind else {
        return Ok(None);
    };
    // Resolve the named type to an enum (bare or qualified).
    let (def_path, en) = if path.path.is_empty() {
        // Bare enum name: current, uses, root.
        let probe = Path::new(current.path.clone(), span);
        if let Ok(en) = global.get_enum(&probe, name) {
            (probe, en.clone())
        } else if let Some((module, item)) = uses.get(name)
            && let Ok(en) = global.get_enum(&Path::new(module.clone(), span), item)
        {
            (Path::new(module.clone(), span), en.clone())
        } else {
            let root = Path::new(vec![], span);
            match global.get_enum(&root, name) {
                Ok(en) => (root, en.clone()),
                Err(_) => return Ok(None),
            }
        }
    } else if path.path.len() == 1 && path.path[0] == *name {
        // Self-path from failed resolution? Treat as bare.
        let probe = Path::new(current.path.clone(), span);
        match global.get_enum(&probe, name) {
            Ok(en) => (probe, en.clone()),
            Err(_) => return Ok(None),
        }
    } else {
        // `Enum` alone as a path (e.g. from `E` where E is enum): the Named
        // path is the module, name is the enum.
        match global.get_enum(path, name) {
            Ok(en) => (path.clone(), en.clone()),
            Err(_) => return Ok(None),
        }
    };
    let _ = &def_path;
    let mut sub = Sub::default();
    for (param, arg) in en.generics.iter().zip(resolved.children.iter()) {
        sub.set_generic(param.clone(), arg.clone());
    }
    let mut habitable = Vec::new();
    for variant in &en.variants {
        let mut payloads = variant.payload.clone();
        for payload in payloads.iter_mut() {
            sub.typ(payload);
            local.apply_type(payload);
        }
        if payloads.iter().all(|payload| !contains_never(payload)) {
            habitable.push(variant.name.clone());
        }
    }
    if habitable.len() == 1 {
        Ok(Some((def_path, en, habitable.into_iter().next().unwrap())))
    } else {
        Ok(None)
    }
}
