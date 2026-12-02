use crate::{
    ast::{
        AnyMeta, Arith, Cmp, Expr, IntType, Literal, Op, Path, Pattern, Prim, Span, Stmt, Struct,
        Type, TypeKind,
    },
    typing::{
        Error, Uses,
        env::{Global, Local, Scope},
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
            let func_type = Type::func(func.generics.clone(), func.arg_types(), result_type, *span);
            *meta = Some(func_type);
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
                        && (path.path.is_empty()
                            || path.path == vec!["std".to_owned(), "slice".to_owned()])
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
                        let mut seen = std::collections::HashSet::new();
                        let mut ctx = PatCtx {
                            global,
                            current,
                            uses,
                            local,
                            scope: &mut inner,
                            seen: &mut seen,
                        };
                        bind_pattern(pat, scrut, &mut ctx)?;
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

struct PatCtx<'a> {
    global: &'a Global,
    current: &'a Path,
    uses: &'a Uses,
    local: &'a mut Local,
    scope: &'a mut Scope,
    seen: &'a mut std::collections::HashSet<String>,
}

fn bind_pattern(pat: &Pattern, typ: Type, ctx: &mut PatCtx) -> Result<(), Error> {
    match pat {
        Pattern::Var(name, _) => {
            if name == "_" {
                return Ok(());
            }
            if !ctx.seen.insert(name.clone()) {
                return Err(Error::DuplicateBinding(name.clone(), pat.span()));
            }
            ctx.scope.set_var(name.clone(), typ);
            Ok(())
        }
        Pattern::Tuple(elems, rest, span) => {
            let mut resolved = typ;
            ctx.local.apply_type(&mut resolved);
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
                        bind_pattern(sub_pat, child.clone(), ctx)?;
                    }
                    Ok(())
                }
                TypeKind::Unif(_) => {
                    if *rest {
                        return Err(Error::UnconstrainedType(*span));
                    }
                    let mut children = Vec::with_capacity(elems.len());
                    for _ in elems {
                        children.push(ctx.local.fresh(*span));
                    }
                    let expected = Type {
                        kind: TypeKind::Tuple,
                        span: *span,
                        children: children.clone(),
                    };
                    ctx.local.unify(resolved, expected, *span)?;
                    for (sub_pat, child) in elems.iter().zip(children.iter()) {
                        bind_pattern(sub_pat, child.clone(), ctx)?;
                    }
                    Ok(())
                }
                _ => {
                    let mut children = Vec::with_capacity(elems.len());
                    for _ in elems {
                        children.push(ctx.local.fresh(*span));
                    }
                    let expected = Type {
                        kind: TypeKind::Tuple,
                        span: *span,
                        children,
                    };
                    ctx.local.unify(expected, resolved, *span)?;
                    Ok(())
                }
            }
        }
        Pattern::Struct(name, elems, rest, span) => {
            let (def_path, strukt) =
                lookup_bare_struct(ctx.global, ctx.current, ctx.uses, name, *span)?;
            let strukt = strukt.clone();
            let mut resolved = typ;
            ctx.local.apply_type(&mut resolved);
            let children = match &resolved.kind {
                TypeKind::Named(path, struct_name)
                    if struct_name == name && path.path == def_path.path =>
                {
                    resolved.children.clone()
                }
                TypeKind::Unif(_) => {
                    let mut fresh = Vec::with_capacity(strukt.generics.len());
                    for _ in &strukt.generics {
                        fresh.push(ctx.local.fresh(*span));
                    }
                    let expected = Type::named(def_path, name.clone(), fresh.clone(), *span);
                    ctx.local.unify(resolved, expected, *span)?;
                    fresh
                }
                _ => {
                    let mut fresh = Vec::with_capacity(strukt.generics.len());
                    for _ in &strukt.generics {
                        fresh.push(ctx.local.fresh(*span));
                    }
                    let expected = Type::named(def_path, name.clone(), fresh, *span);
                    return ctx.local.unify(expected, resolved, *span);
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
                bind_pattern(sub_pat, field.clone(), ctx)?;
            }
            Ok(())
        }
    }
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
