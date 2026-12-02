use crate::{
    ast::{
        AnyMeta, Arith, Cmp, Enum, Expr, IntType, Literal, Op, Path, Prim, Span, Stmt, Type,
        TypeKind,
    },
    typing::{
        Error, Uses,
        env::{Global, Local, Scope},
        pattern::{bind_pattern, check_duplicates, resolve_enum_path, single_habitable_variant},
        sub::Sub,
    },
};

pub fn check_expr(
    expr: &mut Expr,
    typ: &Type,
    global: &Global,
    current: &Path,
    uses: &Uses,
    local: &mut Local,
    scope: &Scope,
) -> Result<(), Error> {
    match (expr, &typ.kind) {
        (Expr::Tuple(elems, meta, _), TypeKind::Tuple) if elems.len() == typ.children.len() => {
            for (elem, expected) in elems.iter_mut().zip(typ.children.iter()) {
                check_expr(elem, expected, global, current, uses, local, scope)?;
            }
            *meta = Some(typ.clone());
        }
        (expr, TypeKind::Any(existential)) => {
            let span = expr.span();
            let existential_unif = local.fresh(span);
            let mut sub = Sub::default();
            sub.set_generic(existential.clone(), existential_unif.clone());
            let mut inner_type = typ.children[0].clone();
            sub.typ(&mut inner_type);
            check_expr(expr, &inner_type, global, current, uses, local, scope)?;
            let meta = Some(AnyMeta {
                result: typ.clone(),
                existential: existential_unif,
            });
            *expr = Expr::Any(Box::new(expr.clone()), meta, span);
        }
        (expr, _) => {
            infer_expr(expr, global, current, uses, local, scope)?;
            local.unify(typ.clone(), expr.get_type(), typ.span)?;
        }
    }
    Ok(())
}

pub fn infer_expr(
    expr: &mut Expr,
    global: &Global,
    current: &Path,
    uses: &Uses,
    local: &mut Local,
    scope: &Scope,
) -> Result<(), Error> {
    match expr {
        Expr::Var(name, typ, span) => {
            if let Some((def_path, func)) = lookup_bare_func(global, current, uses, name, *span) {
                let result_type = if func.is_cor {
                    let generics = func
                        .generics
                        .iter()
                        .map(|generic| Type::generic(generic, *span))
                        .collect();
                    Type::cor(
                        def_path.with(name.clone(), *span),
                        "witness".into(),
                        generics,
                        *span,
                    )
                } else {
                    func.result.clone()
                };
                let func_type =
                    Type::func(func.generics.clone(), func.arg_types(), result_type, *span);
                *expr = Expr::Func(def_path, name.clone(), Some(func_type), *span);
            } else {
                *typ = Some(scope.get_var(name, *span)?.clone());
            }
        }
        Expr::Func(path, func_name, meta, span) => {
            if let Some(func_type) = enum_ctor_type(global, current, uses, path, func_name, *span)?
            {
                *meta = Some(func_type);
            } else {
                let (def_path, func) = if path.path.is_empty() {
                    lookup_bare_func(global, current, uses, func_name, *span)
                        .ok_or_else(|| Error::UnknownName(func_name.clone(), *span))?
                } else {
                    let func = lookup_func(global, current, path, func_name, *span)?.clone();
                    (path.clone(), func)
                };
                let path = &def_path;
                let result_type = if func.is_cor {
                    let generics = func
                        .generics
                        .iter()
                        .map(|generic| Type::generic(generic, *span))
                        .collect();
                    Type::cor(
                        path.clone().with(func_name.clone(), *span),
                        func_name.clone(),
                        generics,
                        *span,
                    )
                } else {
                    func.result.clone()
                };
                let func_type =
                    Type::func(func.generics.clone(), func.arg_types(), result_type, *span);
                *meta = Some(func_type);
            }
        }
        Expr::Literal(literal, typ) => match literal {
            Literal::Bool(_, span) => *typ = Some(Type::bool(*span)),
            Literal::Number(_, span) => {
                let unif = local.fresh(*span);
                local.unify_int(unif.clone(), *span);
                *typ = Some(unif)
            }
            Literal::Unit(span) => *typ = Some(Type::unit(*span)),
        },
        Expr::Op(op, args, typ, span) => {
            for arg in args.iter_mut() {
                infer_expr(arg, global, current, uses, local, scope)?;
            }
            *typ = Some(match op {
                Op::Builtin(..) => local.fresh(*span),
                Op::Await => {
                    if !local.is_cor() {
                        return Err(Error::AwaitOutsideCor(*span));
                    }
                    let mut cor_arg = args[0].get_type();
                    local.apply_type(&mut cor_arg);
                    let TypeKind::Cor(path, _) = &cor_arg.kind else {
                        let span = *span;
                        return Err(Error::NeedsTypeAnnotation(expr.clone(), span));
                    };
                    // the Cor type's path is the cor's module (named after the
                    // cor) and its name field is the witness function; the cor
                    // def itself lives in the parent module, keyed by the cor's
                    // own name (the last path component)
                    let cor_name = path.path.last().unwrap();
                    let cor_result = global.get_cor(&path.popped(), cor_name)?;
                    let mut sub = Sub::default();
                    for (name, typ) in cor_result
                        .generics
                        .iter()
                        .zip(cor_arg.children.iter().cloned())
                    {
                        sub.set_generic(name.clone(), typ);
                    }
                    let mut cor_type = cor_result.result.clone();
                    sub.typ(&mut cor_type);
                    cor_type
                }
                Op::Yield => {
                    if !local.is_cor() {
                        return Err(Error::YieldOutsideCor(*span));
                    }
                    Type::unit(*span)
                }
                Op::Return => {
                    // The value must match the enclosing function; the
                    // return itself gets a fresh type so branches unify.
                    let expected = local.return_type();
                    local.unify(expected, args[0].get_type(), *span)?;
                    local.fresh(*span)
                }
                Op::Ref => {
                    ensure_lvalue(&args[0], *span)?;
                    Type::ptr(args[0].get_type(), *span)
                }
                Op::Deref => {
                    let mut arg_type = args[0].get_type();
                    local.apply_type(&mut arg_type);
                    let TypeKind::Primitive(Prim::Ptr) = &arg_type.kind else {
                        let span = *span;
                        return Err(Error::NeedsTypeAnnotation(expr.clone(), span));
                    };

                    arg_type.children[0].clone()
                }
                Op::If => {
                    local.unify(Type::bool(*span), args[0].get_type(), *span)?;
                    local.unify(args[1].get_type(), args[2].get_type(), *span)?;
                    args[1].get_type()
                }
                Op::While => {
                    local.unify(Type::bool(*span), args[0].get_type(), *span)?;
                    Type::unit(*span)
                }
                Op::Constructor(..) => local.fresh(*span),
                Op::SliceIndex => {
                    let mut arg_type = args[0].get_type();
                    local.apply_type(&mut arg_type);
                    local.unify(
                        args[1].get_type(),
                        Type::int(IntType::usize(), *span),
                        *span,
                    )?;
                    if let TypeKind::Named(path, name) = &arg_type.kind
                        && name == "Slice"
                        && path.path == vec!["std".to_owned(), "slice".to_owned()]
                    {
                        *typ = Some(arg_type.children[0].clone());
                        return Ok(());
                    }
                    let result = local.fresh(*span);
                    local.unify(arg_type, Type::slice(result.clone(), *span), *span)?;
                    result
                }
                Op::Arith(Arith::BitNot | Arith::Neg) => {
                    local.unify_int(args[0].get_type(), *span);
                    args[0].get_type()
                }
                Op::Arith(_) => {
                    local.unify(args[0].get_type(), args[1].get_type(), *span)?;
                    local.unify_int(args[0].get_type(), *span);
                    args[0].get_type()
                }
                Op::Cmp(cmp) => {
                    local.unify(args[0].get_type(), args[1].get_type(), *span)?;
                    match cmp {
                        Cmp::Eq | Cmp::Ne => local.unify_int_or_bool(args[0].get_type(), *span),
                        Cmp::Lt | Cmp::Le | Cmp::Gt | Cmp::Ge => {
                            local.unify_int(args[0].get_type(), *span)
                        }
                    }
                    Type::bool(*span)
                }
                Op::Logic(_) => {
                    for arg in args {
                        local.unify(arg.get_type(), Type::bool(*span), *span)?;
                    }
                    Type::bool(*span)
                }
                Op::Open(meta) => {
                    let mut any_type = args[0].get_type();
                    local.apply_type(&mut any_type);
                    let TypeKind::Any(name) = any_type.kind.clone() else {
                        let span = *span;
                        return Err(Error::BadOpen(expr.clone(), span));
                    };
                    let skolemized = local.open(name.clone(), *span);
                    let TypeKind::Generic(_, id) = &skolemized.kind else {
                        unreachable!()
                    };
                    let id = *id;
                    let mut sub = Sub::default();
                    sub.set_generic(name.clone(), skolemized);

                    let mut inner_type = any_type.children[0].clone();
                    sub.typ(&mut inner_type);
                    *meta = Some((name, id));
                    inner_type
                }
            });
        }
        Expr::Call(func, args, meta, span) => {
            infer_expr(func, global, current, uses, local, scope)?;

            let func_type = func.get_type();

            let TypeKind::Func(generic_names) = &func_type.kind else {
                let span = *span;
                return Err(Error::NeedsTypeAnnotation(expr.clone(), span));
            };

            let mut sub = Sub::default();
            let mut generics = Vec::new();
            for name in generic_names {
                let typ = local.fresh(*span);
                sub.set_generic(name.clone(), typ.clone());
                generics.push(typ);
            }

            for (mut expected, arg) in func_type.children.iter().cloned().zip(args.iter_mut()) {
                sub.typ(&mut expected);
                check_expr(arg, &expected, global, current, uses, local, scope)?;
            }
            let mut result_type = func_type.children.last().unwrap().clone();
            sub.typ(&mut result_type);

            *meta = Some((result_type, generics));
        }
        Expr::Block(stmts, result, span) => {
            let span = *span;
            // A trailing `return x;` is the block's tail, so the block
            // takes the return's type instead of Unit.
            if result.is_none()
                && matches!(stmts.last(), Some(Stmt::Expr(expr)) if is_return(expr))
                && let Some(Stmt::Expr(expr)) = stmts.pop()
            {
                *result = Some(Box::new(expr));
            }
            local.enter_block();
            let mut inner = scope.clone();
            for stmt in stmts {
                match stmt {
                    Stmt::Let(pat, annot, expr) => {
                        if let Some(typ) = annot {
                            check_expr(expr, typ, global, current, uses, local, &inner)?;
                        } else {
                            infer_expr(expr, global, current, uses, local, &inner)?;
                        }
                        *annot = Some(expr.get_type());
                        let scrut = expr.get_type();
                        check_duplicates(pat)?;
                        enforce_irrefutable(pat, &scrut, global, current, uses, local)?;
                        bind_pattern(pat, scrut, global, current, uses, local, &mut inner)?;
                    }
                    Stmt::Set(lval, expr) => {
                        infer_expr(lval, global, current, uses, local, &inner)?;
                        ensure_lvalue(lval, span)?;
                        infer_expr(expr, global, current, uses, local, &inner)?;
                        let expr_type = expr.get_type();
                        let span = expr_type.span;
                        local.unify(lval.get_type(), expr_type, span)?;
                    }
                    Stmt::Expr(expr) => {
                        infer_expr(expr, global, current, uses, local, &inner)?;
                        // A discarded return value is Unit; branch tails
                        // keep the fresh type so they unify with siblings.
                        if is_return(expr) {
                            let span = expr.span();
                            local.unify(Type::unit(span), expr.get_type(), span)?;
                        }
                    }
                }
            }
            if let Some(result) = result {
                infer_expr(result, global, current, uses, local, &inner)?;
            }
            let tail = match result {
                Some(tail) => tail.get_type(),
                None => Type::unit(span),
            };
            local.exit_block(&tail, span)?;
        }
        Expr::Field(struct_expr, field_name, typ, span) => {
            infer_expr(struct_expr, global, current, uses, local, scope)?;
            let mut struct_type = struct_expr.get_type();
            local.apply_type(&mut struct_type);
            if let TypeKind::Tuple = &struct_type.kind {
                let index = field_name
                    .parse::<usize>()
                    .map_err(|_| Error::BadTupleIndex(field_name.clone(), *span))?;
                let elem = struct_type
                    .children
                    .get(index)
                    .cloned()
                    .ok_or_else(|| Error::BadTupleIndex(field_name.clone(), *span))?;
                *typ = Some((elem, index));
                return Ok(());
            }
            let TypeKind::Named(struct_path, struct_name) = &struct_type.kind else {
                return Err(Error::NeedsTypeAnnotation(
                    struct_expr.as_ref().clone(),
                    *span,
                ));
            };
            let strukt = lookup_struct(global, current, struct_path, struct_name, *span)?.clone();
            let mut generic_sub = Sub::default();
            for (name, typ) in strukt.generics.iter().zip(&struct_type.children) {
                generic_sub.set_generic(name.clone(), typ.clone());
            }
            if let Some(mut field_type) = strukt.fields.get(&*field_name).cloned() {
                generic_sub.typ(&mut field_type);
                let index = strukt.fields.find_index(&*field_name).unwrap();
                *typ = Some((field_type, index));
            } else {
                return Err(Error::UnknownName(field_name.clone(), *span));
            }
        }
        Expr::Array(size, elems, elem_type, span) => {
            if let Some(elems) = elems {
                if *size != elems.len() {
                    return Err(Error::BadArraySize(*size, *span));
                }
                for elem in elems.iter_mut() {
                    infer_expr(elem, global, current, uses, local, scope)?;
                }
                for pair in elems.windows(2) {
                    let [a, b]: &[Expr; _] = pair.try_into().unwrap();
                    local.unify(a.get_type(), b.get_type(), *span)?;
                }
                if let Some(elem_type) = elem_type {
                    if let Some(first) = elems.first() {
                        local.unify(elem_type.clone(), first.get_type(), *span)?;
                    }
                } else {
                    if let Some(first) = elems.first() {
                        *elem_type = Some(first.get_type());
                    } else {
                        let span = *span;
                        return Err(Error::NeedsTypeAnnotation(expr.clone(), span));
                    }
                }
            } else {
                if elem_type.is_none() {
                    *elem_type = Some(local.fresh(*span));
                }
            }
        }
        Expr::Match(scrut, arms, typ, span) => {
            infer_expr(scrut, global, current, uses, local, scope)?;
            let mut scrut_type = scrut.get_type();
            local.apply_type(&mut scrut_type);
            // Bottom scrutinee: bodies checked without bindings, unified.
            if matches!(&scrut_type.kind, TypeKind::Primitive(Prim::Never)) {
                let result = local.fresh(*span);
                for (pat, body) in arms.iter_mut() {
                    check_duplicates(pat)?;
                    let inner = scope.clone();
                    infer_expr(body, global, current, uses, local, &inner)?;
                    local.unify(result.clone(), body.get_type(), *span)?;
                }
                *typ = Some(result);
                return Ok(());
            }
            let TypeKind::Named(enum_path, enum_name) = &scrut_type.kind else {
                return Err(Error::NeedsTypeAnnotation(scrut.as_ref().clone(), *span));
            };
            let (def_path, en) = match global.get_enum(enum_path, enum_name) {
                Ok(en) => (enum_path.clone(), en.clone()),
                Err(_) => {
                    return Err(Error::NeedsTypeAnnotation(scrut.as_ref().clone(), *span));
                }
            };
            // Map variant -> payload types with scrutinee generics substituted.
            let mut sub = Sub::default();
            for (param, arg) in en.generics.iter().zip(scrut_type.children.iter()) {
                sub.set_generic(param.clone(), arg.clone());
            }
            let result = local.fresh(*span);
            let mut seen: std::collections::HashSet<String> = std::collections::HashSet::new();
            for (pat, body) in arms.iter_mut() {
                check_duplicates(pat)?;
                // Duplicate variant arms are an error; non-exhaustive is allowed (trap).
                if let Some(variant) = match_variant_name(pat, global, current, uses, &en, *span)?
                    && !seen.insert(variant.clone())
                {
                    return Err(Error::DuplicateBinding(variant, *span));
                }
                let mut inner = scope.clone();
                bind_pattern(
                    pat,
                    scrut_type.clone(),
                    global,
                    current,
                    uses,
                    local,
                    &mut inner,
                )?;
                infer_expr(body, global, current, uses, local, &inner)?;
                local.unify(result.clone(), body.get_type(), *span)?;
            }
            let _ = (def_path, sub);
            *typ = Some(result);
            return Ok(());
        }
        Expr::Tuple(elems, typ, span) => {
            let mut children = Vec::with_capacity(elems.len());
            for elem in elems.iter_mut() {
                infer_expr(elem, global, current, uses, local, scope)?;
                children.push(elem.get_type());
            }
            *typ = Some(Type {
                kind: TypeKind::Tuple,
                span: *span,
                children,
            });
        }
        Expr::Any(..) => {
            unreachable!()
        }
    }

    Ok(())
}

fn is_enum_pattern(pat: &crate::ast::Pattern, global: &Global, current: &Path, span: Span) -> bool {
    match pat {
        crate::ast::Pattern::Enum(..) => true,
        crate::ast::Pattern::Struct(name, _, _, _) => {
            let probe = Path::new(current.path.clone(), span);
            if let Ok(module) = global.get_module(&probe) {
                for en in module.enums.values() {
                    if en.variants.iter().any(|v| v.name == *name) {
                        return true;
                    }
                }
            }
            false
        }
        _ => false,
    }
}

fn enforce_irrefutable(
    pat: &crate::ast::Pattern,
    scrut: &Type,
    global: &Global,
    current: &Path,
    uses: &Uses,
    local: &mut Local,
) -> Result<(), Error> {
    if !is_enum_pattern(pat, global, current, scrut.span) {
        return Ok(());
    }
    let span = scrut.span;
    let Some((_, _, habitable)) =
        single_habitable_variant(global, current, uses, scrut, local, span)?
    else {
        return Err(Error::RefutablePattern(span));
    };
    let variant = match pat {
        crate::ast::Pattern::Enum(_, variant, _, _, _) => variant.clone(),
        crate::ast::Pattern::Struct(name, _, _, _) => name.clone(),
        _ => unreachable!(),
    };
    if variant == habitable {
        Ok(())
    } else {
        Err(Error::RefutablePattern(span))
    }
}

fn match_variant_name(
    pat: &crate::ast::Pattern,
    global: &Global,
    current: &Path,
    uses: &Uses,
    en: &Enum,
    span: Span,
) -> Result<Option<String>, Error> {
    match pat {
        crate::ast::Pattern::Var(..) | crate::ast::Pattern::Tuple(..) => Ok(None),
        crate::ast::Pattern::Struct(name, _, _, _) => {
            // Bare `Variant(..)` in match: must be this enum's variant or wildcard struct?
            // If it names a variant of this enum, track it; otherwise leave to
            // bind_pattern for the struct/error path (return None).
            if en.variants.iter().any(|v| v.name == *name) {
                Ok(Some(name.clone()))
            } else {
                Ok(None)
            }
        }
        crate::ast::Pattern::Enum(enum_path, variant, _, _, _) => {
            let (def_path, resolved) = resolve_enum_path(global, current, uses, enum_path, span)?;
            let _ = def_path;
            let _ = resolved;
            Ok(Some(variant.clone()))
        }
    }
}

fn enum_ctor_type(
    global: &Global,
    current: &Path,
    uses: &Uses,
    path: &Path,
    name: &str,
    span: Span,
) -> Result<Option<Type>, Error> {
    // Qualified `Enum::Variant`: path ends with the enum name.
    if !path.path.is_empty() {
        let enum_name = path.path.last().unwrap().clone();
        let module_prefix: Vec<String> = path.path[..path.path.len() - 1].to_vec();
        let (module_path, en) = if module_prefix.is_empty() {
            // `Enum::Variant` with bare enum: current, uses, root.
            let probe = Path::new(current.path.clone(), span);
            if let Ok(en) = global.get_enum(&probe, &enum_name) {
                (probe, en.clone())
            } else if let Some((module, item)) = uses.get(&enum_name)
                && let Ok(en) = global.get_enum(&Path::new(module.clone(), span), item)
            {
                if module != &current.path && !en.is_pub {
                    return Err(Error::Private(enum_name, span));
                }
                (Path::new(module.clone(), span), en.clone())
            } else {
                let root = Path::new(vec![], span);
                match global.get_enum(&root, &enum_name) {
                    Ok(en) => {
                        if !en.is_pub && !current.path.is_empty() {
                            return Err(Error::Private(enum_name, span));
                        }
                        (root, en.clone())
                    }
                    Err(_) => return Ok(None),
                }
            }
        } else {
            let module_path = Path::new(module_prefix, span);
            match global.get_enum(&module_path, &enum_name) {
                Ok(en) => {
                    if module_path.path != current.path && !en.is_pub {
                        return Err(Error::Private(enum_name, span));
                    }
                    (module_path, en.clone())
                }
                Err(_) => return Ok(None),
            }
        };
        if let Some(variant) = en.variants.iter().find(|v| v.name == *name) {
            let result = Type::named(
                module_path,
                en.name.clone(),
                en.generics.iter().map(|g| Type::generic(g, span)).collect(),
                span,
            );
            let func_type = Type::func(en.generics.clone(), variant.payload.clone(), result, span);
            return Ok(Some(func_type));
        }
        return Ok(None);
    }
    // Bare `Variant`: implicit `use Enum::*` in the defining module only.
    let probe = Path::new(current.path.clone(), span);
    let Ok(module) = global.get_module(&probe) else {
        return Ok(None);
    };
    let mut found = None;
    for en in module.enums.values() {
        if en.variants.iter().any(|v| v.name == *name) {
            if found.is_some() {
                return Ok(None);
            }
            found = Some(en.clone());
        }
    }
    if let Some(en) = found {
        let variant = en.variants.iter().find(|v| v.name == *name).unwrap();
        let result = Type::named(
            probe,
            en.name.clone(),
            en.generics.iter().map(|g| Type::generic(g, span)).collect(),
            span,
        );
        let func_type = Type::func(en.generics.clone(), variant.payload.clone(), result, span);
        return Ok(Some(func_type));
    }
    Ok(None)
}

fn lookup_func<'g>(
    global: &'g Global,
    current: &Path,
    path: &Path,
    name: &str,
    span: Span,
) -> Result<&'g crate::typing::sig::FuncDef, Error> {
    let func = global.get_func(path, name)?;
    if path.path != current.path && !func.is_pub {
        return Err(Error::Private(name.to_owned(), span));
    }
    Ok(func)
}

fn lookup_struct<'g>(
    global: &'g Global,
    current: &Path,
    path: &Path,
    name: &str,
    span: Span,
) -> Result<&'g crate::ast::Struct, Error> {
    let strukt = global.get_struct(path, name)?;
    if path.path != current.path && !strukt.is_pub {
        return Err(Error::Private(name.to_owned(), span));
    }
    Ok(strukt)
}

fn lookup_bare_func(
    global: &Global,
    current: &Path,
    uses: &Uses,
    name: &str,
    span: Span,
) -> Option<(Path, crate::typing::sig::FuncDef)> {
    let current_probe = Path::new(current.path.clone(), span);
    if let Ok(func) = global.get_func(&current_probe, name) {
        return Some((current_probe, func.clone()));
    }
    if let Some((module, item)) = uses.get(name)
        && let Ok(func) = global.get_func(&Path::new(module.clone(), span), item)
        && (module == &current.path || func.is_pub)
    {
        return Some((Path::new(module.clone(), span), func.clone()));
    }
    let root = Path::new(vec![], span);
    if let Ok(func) = global.get_func(&root, name)
        && (current.path.is_empty() || func.is_pub)
    {
        return Some((root, func.clone()));
    }
    None
}

fn is_return(expr: &Expr) -> bool {
    matches!(expr, Expr::Op(Op::Return, ..))
}

fn ensure_lvalue(lvalue: &Expr, set_span: Span) -> Result<(), Error> {
    match lvalue {
        Expr::Field(expr, ..) => ensure_lvalue(expr, set_span)?,
        Expr::Var(..) | Expr::Op(Op::Deref | Op::SliceIndex, ..) => {}
        _ => return Err(Error::BadLValue(lvalue.clone(), set_span)),
    }
    Ok(())
}
