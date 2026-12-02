use std::collections::HashMap;

use crate::{
    ast::{self, IntType, Path, Span, Type, TypeKind},
    ir,
    lower::builder::FuncBuilder,
    typing::{env::Global, sub::Sub},
};

mod builder;
pub mod decor;

#[derive(Clone, Default)]
struct Env {
    vars: HashMap<String, ir::Slot>,
}

impl Env {
    fn get_var(&self, var: &str) -> &ir::Slot {
        &self.vars[var]
    }

    fn set_var(&mut self, var: String, slot: ir::Slot) {
        self.vars.insert(var, slot);
    }
}

pub fn lower_module(module: &ast::Module, global: &Global) -> ir::Module {
    ir::Module {
        structs: module.structs.clone(),
        funcs: module
            .funcs
            .values()
            .filter(|func| !func.is_builtin)
            .map(|func| (func.name.clone(), lower_func(func, global)))
            .collect(),
    }
}

fn lower_func(func: &ast::Func, global: &Global) -> ir::Func {
    let mut fb = FuncBuilder::new();
    let mut env = Env::default();
    let mut args = Vec::new();
    let span = func.result.span;
    for name in &func.generics {
        let slot = fb.slot(witness_type(span), witness_witness());
        let arg = ir::Arg(slot.0.clone(), slot.1.clone(), slot.2.clone());
        env.set_var(generic_name(name, 0), slot.clone());
        args.push(arg.clone());
        fb.push(ir::Instr {
            result: slot,
            value: ir::Value::Arg(arg),
            args: vec![],
            span,
        });
    }
    for (name, typ) in &func.args {
        let witness = lower_witness(typ, &mut fb, &env, global);
        let slot = fb.slot(typ.clone(), witness);
        env.set_var(name.clone(), slot.clone());
        let arg = ir::Arg(slot.0.clone(), slot.1.clone(), slot.2.clone());
        args.push(arg.clone());
        fb.push(ir::Instr {
            result: slot,
            value: ir::Value::Arg(arg),
            args: vec![],
            span,
        })
    }
    let body = func
        .body
        .as_ref()
        .expect("builtin func has no body to lower");
    let result_slot = lower_expr(body, &mut fb, &mut env, global);
    fb.end_block(ir::End::Return(result_slot, func.result.span));
    fb.finish(func.name.clone(), func.is_cor, args, func.result.clone())
}

fn lower_expr(expr: &ast::Expr, fb: &mut FuncBuilder, env: &mut Env, global: &Global) -> ir::Slot {
    let result = expr.get_type();
    let result_witness = lower_witness(&result, fb, env, global);
    match expr {
        ast::Expr::Var(name, _, span) => fb.instr(
            result.clone(),
            result_witness,
            ir::Value::Slot,
            vec![env.get_var(name).clone()],
            *span,
        ),
        ast::Expr::Func(path, func_name, _, span) => fb.instr(
            result,
            result_witness,
            ir::Value::Func(path.clone(), func_name.clone()),
            vec![],
            *span,
        ),
        ast::Expr::Literal(literal, _) => fb.instr(
            result,
            result_witness,
            ir::Value::Literal(literal.clone()),
            vec![],
            literal.span(),
        ),
        ast::Expr::Op(op, args, _, span) => {
            if op == &ast::Op::Ref {
                return lower_lvalue_ref(&args[0], fb, env, global);
            }
            if op == &ast::Op::If {
                let cond_val = lower_expr(&args[0], fb, env, global);
                let then_branch = fb.create_block();
                let else_branch = fb.create_block();
                let finally_branch = fb.create_block();
                let result_slot = fb.instr(
                    result.clone(),
                    result_witness,
                    ir::Value::Undefined,
                    vec![],
                    *span,
                );
                let result_ptr = fb.instr(
                    Type::ptr(result.clone(), *span),
                    pointer_witness(),
                    ir::Value::Ref,
                    vec![result_slot.clone()],
                    *span,
                );
                fb.end_block(ir::End::JumpIf {
                    slot: cond_val,
                    then_branch,
                    else_branch,
                    span: *span,
                });
                fb.start_block(then_branch);
                let then_result = lower_expr(&args[1], fb, env, global);
                let _ = fb.instr(
                    Type::unit(*span),
                    unit_witness(),
                    ir::Value::Store,
                    vec![result_ptr.clone(), then_result],
                    *span,
                );
                fb.end_block(ir::End::Jump(finally_branch, *span));
                fb.start_block(else_branch);
                let else_result = lower_expr(&args[2], fb, env, global);
                let _ = fb.instr(
                    Type::unit(*span),
                    unit_witness(),
                    ir::Value::Store,
                    vec![result_ptr, else_result],
                    *span,
                );
                fb.end_block(ir::End::Jump(finally_branch, *span));
                fb.start_block(finally_branch);

                return result_slot;
            }
            if let ast::Op::Logic(logic) = op
                && matches!(logic, ast::Logic::And | ast::Logic::Or)
            {
                let lhs_val = lower_expr(&args[0], fb, env, global);
                let rhs_branch = fb.create_block();
                let short_branch = fb.create_block();
                let finally_branch = fb.create_block();
                let result_slot = fb.instr(
                    result.clone(),
                    result_witness,
                    ir::Value::Undefined,
                    vec![],
                    *span,
                );
                let result_ptr = fb.instr(
                    Type::ptr(result, *span),
                    pointer_witness(),
                    ir::Value::Ref,
                    vec![result_slot.clone()],
                    *span,
                );
                // && needs RHS only when LHS is true; || only when LHS is false.
                let (then_branch, else_branch) = match logic {
                    ast::Logic::And => (rhs_branch, short_branch),
                    ast::Logic::Or => (short_branch, rhs_branch),
                    ast::Logic::Not => unreachable!(),
                };
                fb.end_block(ir::End::JumpIf {
                    slot: lhs_val,
                    then_branch,
                    else_branch,
                    span: *span,
                });
                fb.start_block(rhs_branch);
                let rhs_val = lower_expr(&args[1], fb, env, global);
                let _ = fb.instr(
                    Type::unit(*span),
                    unit_witness(),
                    ir::Value::Store,
                    vec![result_ptr.clone(), rhs_val],
                    *span,
                );
                fb.end_block(ir::End::Jump(finally_branch, *span));
                fb.start_block(short_branch);
                let short_val = fb.instr(
                    Type::bool(*span),
                    bool_witness(),
                    ir::Value::Literal(ast::Literal::Bool(matches!(logic, ast::Logic::Or), *span)),
                    vec![],
                    *span,
                );
                let _ = fb.instr(
                    Type::unit(*span),
                    unit_witness(),
                    ir::Value::Store,
                    vec![result_ptr, short_val],
                    *span,
                );
                fb.end_block(ir::End::Jump(finally_branch, *span));
                fb.start_block(finally_branch);

                return result_slot;
            }
            if op == &ast::Op::While {
                let cond_branch = fb.create_block();
                let body_branch = fb.create_block();
                let done_branch = fb.create_block();
                fb.end_block(ir::End::Jump(cond_branch, *span));
                fb.start_block(cond_branch);
                let cond_val = lower_expr(&args[0], fb, env, global);
                fb.end_block(ir::End::JumpIf {
                    slot: cond_val,
                    then_branch: body_branch,
                    else_branch: done_branch,
                    span: *span,
                });
                fb.start_block(body_branch);
                lower_expr(&args[1], fb, env, global);
                fb.end_block(ir::End::Jump(cond_branch, *span));
                fb.start_block(done_branch);

                return fb.instr(
                    result,
                    result_witness,
                    ir::Value::Literal(ast::Literal::Unit(*span)),
                    vec![],
                    *span,
                );
            }
            let arg_vals: Vec<_> = args
                .iter()
                .map(|arg| lower_expr(arg, fb, env, global))
                .collect();
            match op {
                ast::Op::Builtin(builtin) => fb.instr(
                    result,
                    result_witness,
                    ir::Value::Op(ir::Op::Builtin(builtin.clone())),
                    arg_vals,
                    *span,
                ),
                ast::Op::Await => {
                    let result = fb.slot(result, result_witness);
                    let await_branch = fb.create_block();
                    let then_branch = fb.create_block();
                    fb.end_block(ir::End::Jump(await_branch, *span));
                    fb.start_block(await_branch);
                    fb.end_block(ir::End::Await {
                        cor_struct: arg_vals[0].clone(),
                        result: result.clone(),
                        then_branch,
                        span: *span,
                    });
                    fb.start_block(then_branch);
                    result
                }
                ast::Op::Yield => {
                    let then_branch = fb.create_block();
                    fb.end_block(ir::End::Yield(then_branch, *span));
                    fb.start_block(then_branch);
                    fb.instr(
                        result,
                        result_witness,
                        ir::Value::Literal(ast::Literal::Unit(*span)),
                        vec![],
                        *span,
                    )
                }
                ast::Op::Return => {
                    // Unwind to the function end; following code lowers
                    // into a dead block that never gets a predecessor.
                    fb.end_block(ir::End::Return(arg_vals[0].clone(), *span));
                    let dead = fb.create_block();
                    fb.start_block(dead);
                    fb.instr(result, result_witness, ir::Value::Undefined, vec![], *span)
                }
                ast::Op::Constructor(..) => {
                    let TypeKind::Named(path, struct_name) = result.kind.clone() else {
                        unreachable!();
                    };
                    fb.instr(
                        result,
                        result_witness,
                        ir::Value::PackStruct(path, struct_name),
                        arg_vals,
                        *span,
                    )
                }
                ast::Op::Deref => {
                    fb.instr(result, result_witness, ir::Value::Load, arg_vals, *span)
                }
                ast::Op::SliceIndex => {
                    let ptr_witness =
                        lower_witness(&Type::ptr(result.clone(), *span), fb, env, global);
                    let size_witness =
                        lower_witness(&Type::int(IntType::usize(), *span), fb, env, global);
                    let backing_ptr = fb.instr(
                        Type::ptr(Type::ptr(result.clone(), *span), *span),
                        ptr_witness.clone(),
                        ir::Value::FieldGet(0, vec![ptr_witness.clone(), size_witness]),
                        vec![arg_vals[0].clone()],
                        *span,
                    );
                    let elem_witness = lower_witness(&result, fb, env, global);
                    let elem_ptr = fb.instr(
                        Type::ptr(result.clone(), *span),
                        ptr_witness,
                        ir::Value::IndexRef(elem_witness),
                        vec![backing_ptr, arg_vals[1].clone()],
                        *span,
                    );
                    fb.instr(
                        result,
                        result_witness,
                        ir::Value::Load,
                        vec![elem_ptr],
                        *span,
                    )
                }
                ast::Op::If | ast::Op::While | ast::Op::Ref => unreachable!(),
                ast::Op::Arith(arith) => fb.instr(
                    result,
                    result_witness,
                    ir::Value::Op(ir::Op::Arith(*arith)),
                    arg_vals,
                    *span,
                ),
                ast::Op::Cmp(cmp) => fb.instr(
                    result,
                    result_witness,
                    ir::Value::Op(ir::Op::Cmp(*cmp)),
                    arg_vals,
                    *span,
                ),
                ast::Op::Logic(ast::Logic::Not) => fb.instr(
                    result,
                    result_witness,
                    ir::Value::Op(ir::Op::Logic(ast::Logic::Not)),
                    arg_vals,
                    *span,
                ),
                ast::Op::Logic(_) => unreachable!("&& and || lower to branches"),
                ast::Op::Open(meta) => {
                    let (name, id) = meta.clone().unwrap();
                    let generic = generic_name(&name, id);
                    let type_slot = fb.instr(
                        witness_type(*span),
                        witness_witness(),
                        ir::Value::FieldGet(1, vec![result_witness.clone(), witness_witness()]),
                        vec![arg_vals[0].clone()],
                        *span,
                    );
                    env.set_var(generic, type_slot);
                    fb.instr(
                        result,
                        result_witness.clone(),
                        ir::Value::FieldGet(0, vec![result_witness]),
                        vec![arg_vals[0].clone()],
                        *span,
                    )
                }
            }
        }
        ast::Expr::Call(func, args, meta, span) => {
            if let Some((variant, union)) =
                enum_ctor_for_call(func, &result, global, fb, env, *span)
            {
                let arg_vals: Vec<_> = args
                    .iter()
                    .map(|arg| lower_expr(arg, fb, env, global))
                    .collect();
                return fb.instr(
                    result,
                    result_witness,
                    ir::Value::PackEnum { variant, union },
                    arg_vals,
                    *span,
                );
            }
            if let ast::Expr::Func(path, name, _, _) = func.as_ref() {
                if path.path == vec!["std".to_owned(), "mem".to_owned()] && name == "transmute" {
                    let arg_vals: Vec<_> = args
                        .iter()
                        .map(|arg| lower_expr(arg, fb, env, global))
                        .collect();
                    return fb.instr(
                        result,
                        result_witness,
                        ir::Value::Op(ir::Op::Builtin("transmute".into())),
                        arg_vals,
                        *span,
                    );
                }
                if path.path == vec!["std".to_owned(), "mem".to_owned()] && name == "witness_of" {
                    for arg in args.iter() {
                        lower_expr(arg, fb, env, global);
                    }
                    let witness = lower_witness(&args[0].get_type(), fb, env, global);
                    return materialize_witness(fb, witness, *span);
                }
            }
            let func_val = lower_expr(func, fb, env, global);
            let (_, generics) = meta.clone().unwrap();
            let witness_args: Vec<_> = generics
                .iter()
                .map(|generic| {
                    let witness = lower_witness(generic, fb, env, global);
                    materialize_witness(fb, witness, *span)
                })
                .collect();
            let arg_vals = args.iter().map(|arg| lower_expr(arg, fb, env, global));

            let mut instr_args = vec![func_val];
            instr_args.extend(witness_args);
            instr_args.extend(arg_vals);

            fb.instr(result, result_witness, ir::Value::Call, instr_args, *span)
        }
        ast::Expr::Block(stmts, expr, span) => {
            let mut inner = env.clone();
            for stmt in stmts {
                match stmt {
                    ast::Stmt::Let(pat, _, value) => {
                        let slot = lower_expr(value, fb, &mut inner, global);
                        bind_pattern(pat, slot, fb, &mut inner, global);
                    }
                    ast::Stmt::Set(lval, value) => {
                        let val_slot = lower_expr(value, fb, &mut inner, global);
                        let lvalue_ptr_slot = lower_lvalue_ref(lval, fb, &mut inner, global);
                        fb.instr(
                            Type::unit(*span),
                            unit_witness(),
                            ir::Value::Store,
                            vec![lvalue_ptr_slot, val_slot],
                            *span,
                        );
                    }
                    ast::Stmt::Expr(value) => {
                        lower_expr(value, fb, &mut inner, global);
                    }
                }
            }
            if let Some(expr) = expr {
                lower_expr(expr, fb, &mut inner, global)
            } else {
                fb.instr(
                    result,
                    result_witness,
                    ir::Value::Literal(ast::Literal::Unit(*span)),
                    vec![],
                    *span,
                )
            }
        }
        ast::Expr::Field(expr, _, meta, span) => {
            let (_, field_index) = meta.clone().unwrap();

            let expr_val = lower_expr(expr, fb, env, global);

            let struct_type = expr_val.1.clone();
            let field_witnesses = match &struct_type.kind {
                TypeKind::Named(struct_path, struct_name) => field_witnesses(
                    &struct_type.children,
                    struct_path,
                    struct_name,
                    fb,
                    env,
                    global,
                    *span,
                ),
                TypeKind::Tuple => struct_type
                    .children
                    .iter()
                    .map(|child| lower_witness(child, fb, env, global))
                    .collect(),
                _ => unreachable!(),
            };
            fb.instr(
                result.clone(),
                result_witness,
                ir::Value::FieldGet(field_index, field_witnesses),
                vec![expr_val],
                *span,
            )
        }
        ast::Expr::Tuple(elems, _, span) => {
            let slots: Vec<_> = elems
                .iter()
                .map(|elem| lower_expr(elem, fb, env, global))
                .collect();
            fb.instr(
                result,
                result_witness,
                ir::Value::PackStruct(Path::new(vec![], *span), "".into()),
                slots,
                *span,
            )
        }
        ast::Expr::Match(scrut, arms, _, span) => {
            lower_match(scrut, arms, &result, result_witness, fb, env, global, *span)
        }
        ast::Expr::Array(size, elems, elem_type, span) => {
            let elem_slots = elems
                .iter()
                .flatten()
                .map(|elem| lower_expr(elem, fb, env, global))
                .collect();
            let elem_type = elem_type.clone().unwrap();
            let array_type = Type {
                kind: TypeKind::Array(*size),
                span: *span,
                children: vec![elem_type.clone()],
            };
            let array_witness = lower_witness(&array_type, fb, env, global);
            let elem_witness = lower_witness(&elem_type, fb, env, global);
            let array = fb.instr(
                array_type.clone(),
                array_witness,
                ir::Value::Array(*size, elem_witness),
                elem_slots,
                *span,
            );
            let array_ptr = fb.instr(
                Type::ptr(elem_type.clone(), *span),
                pointer_witness(),
                ir::Value::RefArray,
                vec![array],
                *span,
            );
            let array_size = fb.instr(
                Type::int(IntType::usize(), *span),
                integer_witness(&IntType::usize()),
                ir::Value::Literal(ast::Literal::Number(size.to_string(), *span)),
                vec![],
                *span,
            );

            fb.instr(
                result,
                result_witness,
                ir::Value::PackStruct(crate::ast::std_slice_path(*span), "Slice".into()),
                vec![array_ptr, array_size],
                *span,
            )
        }
        ast::Expr::Any(expr, any_meta, span) => {
            let expr_val = lower_expr(expr, fb, env, global);
            let any_meta = any_meta.as_ref().unwrap();
            let t_witness = match lower_witness(&any_meta.existential, fb, env, global) {
                ir::Witness::Dynamic(slot) => *slot,
                ir::Witness::Static { size, align } => {
                    let size_val = fb.instr(
                        Type::int(IntType::usize(), *span),
                        integer_witness(&IntType::usize()),
                        ir::Value::Literal(ast::Literal::Number(size.to_string(), *span)),
                        vec![],
                        *span,
                    );
                    let align_val = fb.instr(
                        Type::int(IntType::usize(), *span),
                        integer_witness(&IntType::usize()),
                        ir::Value::Literal(ast::Literal::Number(align.to_string(), *span)),
                        vec![],
                        *span,
                    );
                    fb.instr(
                        witness_type(*span),
                        witness_witness(),
                        ir::Value::PackStruct(crate::ast::std_mem_path(*span), "Witness".into()),
                        vec![size_val, align_val],
                        *span,
                    )
                }
            };
            fb.instr(
                result.clone(),
                result_witness,
                ir::Value::PackStruct(Path::new(vec![], *span), "Any".into()),
                vec![expr_val, t_witness],
                *span,
            )
        }
    }
}

fn bind_pattern(
    pat: &ast::Pattern,
    slot: ir::Slot,
    fb: &mut FuncBuilder,
    env: &mut Env,
    global: &Global,
) {
    match pat {
        ast::Pattern::Var(name, _) => {
            if name != "_" {
                env.set_var(name.clone(), slot);
            }
        }
        ast::Pattern::Tuple(elems, _, span) => {
            let TypeKind::Tuple = &slot.1.kind else {
                unreachable!()
            };
            let children = slot.1.children.clone();
            let witnesses: Vec<_> = children
                .iter()
                .map(|child| lower_witness(child, fb, env, global))
                .collect();
            for (i, sub) in elems.iter().enumerate() {
                let field_type = children[i].clone();
                let field_witness = lower_witness(&field_type, fb, env, global);
                let field_slot = fb.instr(
                    field_type,
                    field_witness,
                    ir::Value::FieldGet(i, witnesses.clone()),
                    vec![slot.clone()],
                    *span,
                );
                bind_pattern(sub, field_slot, fb, env, global);
            }
        }
        ast::Pattern::Struct(name, elems, _, span) => {
            let TypeKind::Named(path, enum_or_struct) = &slot.1.kind else {
                unreachable!()
            };
            // Bare enum variant in defining module lowers like its qualified form.
            if global.get_struct(path, enum_or_struct).is_err()
                && let Ok(en) = global.get_enum(path, enum_or_struct)
            {
                let en = en.clone();
                if en.variants.iter().any(|v| v.name == *name) {
                    bind_enum_payload(
                        &en,
                        name,
                        elems,
                        &slot,
                        &enum_union_witness(&en, &slot.1.children, fb, env, global, *span),
                        fb,
                        env,
                        global,
                        *span,
                    );
                    return;
                }
            }
            let strukt = global.get_struct(path, enum_or_struct).unwrap().clone();
            let mut sub = Sub::default();
            for (param, arg) in strukt.generics.iter().zip(slot.1.children.iter()) {
                sub.set_generic(param.clone(), arg.clone());
            }
            let mut fields = Vec::new();
            for (_, field) in strukt.fields.iter() {
                let mut field = field.clone();
                sub.typ(&mut field);
                fields.push(field);
            }
            let witnesses: Vec<_> = fields
                .iter()
                .map(|field| lower_witness(field, fb, env, global))
                .collect();
            for (i, sub_pat) in elems.iter().enumerate() {
                let field_type = fields[i].clone();
                let field_witness = lower_witness(&field_type, fb, env, global);
                let field_slot = fb.instr(
                    field_type,
                    field_witness,
                    ir::Value::FieldGet(i, witnesses.clone()),
                    vec![slot.clone()],
                    *span,
                );
                bind_pattern(sub_pat, field_slot, fb, env, global);
            }
        }
        ast::Pattern::Enum(enum_path, variant, elems, _, span) => {
            // Irrefutable `let` path: single-habitable checked in typing.
            // Extract the union payload, then bind subpatterns.
            let TypeKind::Named(path, name) = &slot.1.kind else {
                unreachable!()
            };
            let en = global.get_enum(path, name).unwrap().clone();
            let _ = enum_path;
            let mut sub = Sub::default();
            for (param, arg) in en.generics.iter().zip(slot.1.children.iter()) {
                sub.set_generic(param.clone(), arg.clone());
            }
            let variant_def = en.variants.iter().find(|v| v.name == *variant).unwrap();
            let mut payload: Vec<Type> = variant_def.payload.clone();
            for field in payload.iter_mut() {
                sub.typ(field);
            }
            if payload.is_empty() {
                return;
            }
            let union = enum_union_witness(&en, &slot.1.children, fb, env, global, *span);
            if payload.len() == 1 {
                let field_type = payload.into_iter().next().unwrap();
                let field_witness = lower_witness(&field_type, fb, env, global);
                let field_slot = fb.instr(
                    field_type,
                    field_witness,
                    ir::Value::EnumPayload { union },
                    vec![slot.clone()],
                    *span,
                );
                bind_pattern(&elems[0], field_slot, fb, env, global);
                return;
            }
            let tuple_type = Type {
                kind: TypeKind::Tuple,
                span: *span,
                children: payload.clone(),
            };
            let tuple_witness = {
                let fields: Vec<_> = payload
                    .iter()
                    .map(|field| lower_witness(field, fb, env, global))
                    .collect();
                struct_witness(fields, fb, *span)
            };
            let tuple_slot = fb.instr(
                tuple_type,
                tuple_witness,
                ir::Value::EnumPayload { union },
                vec![slot.clone()],
                *span,
            );
            let witnesses: Vec<_> = payload
                .iter()
                .map(|field| lower_witness(field, fb, env, global))
                .collect();
            for (i, sub_pat) in elems.iter().enumerate() {
                let field_type = payload[i].clone();
                let field_witness = lower_witness(&field_type, fb, env, global);
                let field_slot = fb.instr(
                    field_type,
                    field_witness,
                    ir::Value::FieldGet(i, witnesses.clone()),
                    vec![tuple_slot.clone()],
                    *span,
                );
                bind_pattern(sub_pat, field_slot, fb, env, global);
            }
        }
    }
}

fn enum_tag_witness() -> ir::Witness {
    ir::Witness::Static { size: 8, align: 8 }
}

fn union_witness(variants: Vec<ir::Witness>, fb: &mut FuncBuilder, span: Span) -> ir::Witness {
    let align_up = |value: usize, align: usize| value.div_ceil(align) * align;
    if variants.is_empty() {
        return ir::Witness::Static { size: 0, align: 1 };
    }
    if variants
        .iter()
        .all(|w| matches!(w, ir::Witness::Static { .. }))
    {
        let mut max_size = 0usize;
        let mut max_align = 1usize;
        for w in &variants {
            let ir::Witness::Static { size, align } = w else {
                unreachable!()
            };
            max_size = max_size.max(*size);
            max_align = max_align.max(*align);
        }
        return ir::Witness::Static {
            size: align_up(max_size, max_align),
            align: max_align,
        };
    }
    // Dynamic max: union size is max payload size rounded up to max payload align.
    let mut max_size = usize_literal(fb, 0, span);
    let mut max_align = usize_literal(fb, 1, span);
    for field in variants {
        let (size, align) = match field {
            ir::Witness::Static { size, align } => (
                usize_literal(fb, size, span),
                usize_literal(fb, align, span),
            ),
            ir::Witness::Dynamic(slot) => {
                let witnesses = vec![
                    integer_witness(&IntType::usize()),
                    integer_witness(&IntType::usize()),
                ];
                let size = fb.instr(
                    Type::int(IntType::usize(), span),
                    integer_witness(&IntType::usize()),
                    ir::Value::FieldGet(0, witnesses.clone()),
                    vec![slot.as_ref().clone()],
                    span,
                );
                let align = fb.instr(
                    Type::int(IntType::usize(), span),
                    integer_witness(&IntType::usize()),
                    ir::Value::FieldGet(1, witnesses),
                    vec![slot.as_ref().clone()],
                    span,
                );
                (size, align)
            }
        };
        max_size = usize_arith(fb, ast::Arith::Max, max_size, size, span);
        max_align = usize_arith(fb, ast::Arith::Max, max_align, align, span);
    }
    let size = usize_align_up(fb, max_size, max_align.clone(), span);
    let witness_slot = fb.instr(
        witness_type(span),
        witness_witness(),
        ir::Value::PackStruct(crate::ast::std_mem_path(span), "Witness".into()),
        vec![size, max_align],
        span,
    );
    ir::Witness::Dynamic(Box::new(witness_slot))
}

fn payload_witness(
    payload: &[Type],
    fb: &mut FuncBuilder,
    env: &Env,
    global: &Global,
) -> ir::Witness {
    if payload.is_empty() {
        return unit_witness();
    }
    if payload.len() == 1 {
        return lower_witness(&payload[0], fb, env, global);
    }
    let fields: Vec<_> = payload
        .iter()
        .map(|field| lower_witness(field, fb, env, global))
        .collect();
    struct_witness(fields, fb, payload[0].span)
}

fn lower_enum_witness(typ: &Type, fb: &mut FuncBuilder, env: &Env, global: &Global) -> ir::Witness {
    let span = typ.span;
    let TypeKind::Named(path, name) = &typ.kind else {
        unreachable!()
    };
    let en = global.get_enum(path, name).unwrap().clone();
    let mut sub = Sub::default();
    for (param, arg) in en.generics.iter().zip(typ.children.iter()) {
        sub.set_generic(param.clone(), arg.clone());
    }
    let mut variant_witnesses = Vec::with_capacity(en.variants.len());
    for variant in &en.variants {
        let mut payload = variant.payload.clone();
        for field in payload.iter_mut() {
            sub.typ(field);
        }
        variant_witnesses.push(payload_witness(&payload, fb, env, global));
    }
    let union = union_witness(variant_witnesses, fb, span);
    struct_witness(vec![enum_tag_witness(), union], fb, span)
}

fn enum_union_witness(
    en: &crate::ast::Enum,
    children: &[Type],
    fb: &mut FuncBuilder,
    env: &Env,
    global: &Global,
    span: Span,
) -> ir::Witness {
    let mut sub = Sub::default();
    for (param, arg) in en.generics.iter().zip(children.iter()) {
        sub.set_generic(param.clone(), arg.clone());
    }
    let mut variant_witnesses = Vec::with_capacity(en.variants.len());
    for variant in &en.variants {
        let mut payload = variant.payload.clone();
        for field in payload.iter_mut() {
            sub.typ(field);
        }
        variant_witnesses.push(payload_witness(&payload, fb, env, global));
    }
    union_witness(variant_witnesses, fb, span)
}

fn enum_ctor_for_call(
    func: &ast::Expr,
    result: &Type,
    global: &Global,
    fb: &mut FuncBuilder,
    env: &mut Env,
    span: Span,
) -> Option<(usize, ir::Witness)> {
    let ast::Expr::Func(path, name, _, _) = func else {
        return None;
    };
    // Resolve `path:name` to an enum variant.
    let (en, variant_index) = if path.path.is_empty() {
        // Bare `Variant`: search current? Result type names the enum.
        let TypeKind::Named(enum_path, enum_name) = &result.kind else {
            return None;
        };
        let en = global.get_enum(enum_path, enum_name).ok()?.clone();
        let index = en.variants.iter().position(|v| v.name == *name)?;
        (en, index)
    } else {
        let enum_name = path.path.last()?.clone();
        let module_prefix: Vec<String> = path.path[..path.path.len() - 1].to_vec();
        let (module_path, en) = if module_prefix.is_empty() {
            // `Enum::Variant`: enum in result type's module.
            let TypeKind::Named(enum_path, enum_name_) = &result.kind else {
                return None;
            };
            if enum_name_ != &enum_name {
                return None;
            }
            let en = global.get_enum(enum_path, &enum_name).ok()?.clone();
            (enum_path.clone(), en)
        } else {
            let module_path = Path::new(module_prefix, span);
            let en = global.get_enum(&module_path, &enum_name).ok()?.clone();
            (module_path, en)
        };
        let _ = module_path;
        let index = en.variants.iter().position(|v| v.name == *name)?;
        (en, index)
    };
    let union = enum_union_witness(&en, &result.children, fb, env, global, span);
    Some((variant_index, union))
}

#[allow(clippy::too_many_arguments)]
fn lower_match(
    scrut: &ast::Expr,
    arms: &[(ast::Pattern, ast::Expr)],
    result: &Type,
    result_witness: ir::Witness,
    fb: &mut FuncBuilder,
    env: &mut Env,
    global: &Global,
    span: Span,
) -> ir::Slot {
    // Scrutinee evaluated once; tag drives a Switch over variant indices.
    let scrut_slot = lower_expr(scrut, fb, env, global);
    let scrut_type = scrut_slot.1.clone();
    let TypeKind::Named(enum_path, enum_name) = &scrut_type.kind else {
        unreachable!()
    };
    let en = global.get_enum(enum_path, enum_name).unwrap().clone();
    let mut sub = Sub::default();
    for (param, arg) in en.generics.iter().zip(scrut_type.children.iter()) {
        sub.set_generic(param.clone(), arg.clone());
    }
    let union = enum_union_witness(&en, &scrut_type.children, fb, env, global, span);
    let tag_slot = fb.instr(
        Type::int(IntType::usize(), span),
        integer_witness(&IntType::usize()),
        ir::Value::EnumTag,
        vec![scrut_slot.clone()],
        span,
    );
    let result_slot = fb.instr(
        result.clone(),
        result_witness,
        ir::Value::Undefined,
        vec![],
        span,
    );
    let result_ptr = fb.instr(
        Type::ptr(result.clone(), span),
        pointer_witness(),
        ir::Value::Ref,
        vec![result_slot.clone()],
        span,
    );
    // Variant index for each arm; None = wildcard.
    let mut arm_variant: Vec<Option<usize>> = Vec::with_capacity(arms.len());
    for (pat, _) in arms.iter() {
        arm_variant.push(match_variant_index(pat, &en, global, env, span));
    }
    let num_variants = en.variants.len();
    let trap_branch = fb.create_block();
    let finally_branch = fb.create_block();
    let mut branch_for_variant: Vec<_> = Vec::with_capacity(num_variants);
    // First pass: create a block per arm that has a concrete variant.
    let mut arm_block_ids: Vec<Option<crate::ir::BlockId>> = vec![None; arms.len()];
    for (i, variant) in arm_variant.iter().enumerate() {
        if variant.is_some() {
            let id = fb.create_block();
            arm_block_ids[i] = Some(id);
        }
    }
    // Wildcard arm (if any): first Var pattern covers all missing variants.
    let wildcard_idx = arm_variant.iter().position(Option::is_none);
    let wildcard_block = wildcard_idx.map(|_| fb.create_block());
    for (variant_idx, variant_def) in en.variants.iter().enumerate() {
        // Never-payload variants trap even if an arm names them.
        let mut payload = variant_def.payload.clone();
        for field in payload.iter_mut() {
            sub.typ(field);
        }
        let is_never = payload.iter().any(type_contains_never);
        if is_never {
            branch_for_variant.push(trap_branch);
            continue;
        }
        // Arm naming this variant?
        if let Some((arm_i, _)) = arm_variant
            .iter()
            .enumerate()
            .find(|(_, v)| **v == Some(variant_idx))
        {
            branch_for_variant.push(arm_block_ids[arm_i].unwrap());
        } else if let Some(wild) = wildcard_block {
            branch_for_variant.push(wild);
        } else {
            branch_for_variant.push(trap_branch);
        }
    }
    fb.end_block(ir::End::Switch {
        slot: tag_slot,
        branches: branch_for_variant,
        default: trap_branch,
        span,
    });
    // Trap block: unreachable.
    fb.start_block(trap_branch);
    fb.instr(
        Type::unit(span),
        unit_witness(),
        ir::Value::Unreachable,
        vec![],
        span,
    );
    fb.end_block(ir::End::Jump(finally_branch, span));
    // Arm blocks.
    for (arm_i, (pat, body)) in arms.iter().enumerate() {
        let block = if arm_variant[arm_i].is_some() {
            arm_block_ids[arm_i].unwrap()
        } else {
            // Wildcard arm uses its own block (also serves missing variants).
            wildcard_block.unwrap()
        };
        // If this wildcard block was already lowered (shared), skip second lowering.
        // Only the first wildcard arm is supported; extras are unreachable.
        if arm_i != wildcard_idx.unwrap_or(usize::MAX) && arm_variant[arm_i].is_none() {
            continue;
        }
        fb.start_block(block);
        let mut inner = env.clone();
        lower_arm_body(
            pat,
            &en,
            &scrut_slot,
            &union,
            body,
            &result_ptr,
            finally_branch,
            fb,
            &mut inner,
            global,
            span,
        );
    }
    fb.start_block(finally_branch);
    result_slot
}

fn match_variant_index(
    pat: &ast::Pattern,
    en: &crate::ast::Enum,
    _global: &Global,
    _env: &Env,
    _span: Span,
) -> Option<usize> {
    match pat {
        ast::Pattern::Enum(_, variant, _, _, _) => {
            en.variants.iter().position(|v| v.name == *variant)
        }
        ast::Pattern::Struct(name, _, _, _) => {
            // Bare `Variant(..)` for this enum, else wildcard struct (handled as None?).
            // If it names one of this enum's variants, track it; otherwise treat as
            // non-enum (should have failed typing) and trap via None->wildcard? Return None
            // so it lowers as wildcard only if Var; structs that aren't variants are
            // unreachable here. Check global struct table to distinguish.
            if en.variants.iter().any(|v| v.name == *name) {
                en.variants.iter().position(|v| v.name == *name)
            } else {
                None
            }
        }
        ast::Pattern::Var(..) | ast::Pattern::Tuple(..) => None,
    }
}

#[allow(clippy::too_many_arguments)]
fn lower_arm_body(
    pat: &ast::Pattern,
    en: &crate::ast::Enum,
    scrut_slot: &ir::Slot,
    union: &ir::Witness,
    body: &ast::Expr,
    result_ptr: &ir::Slot,
    finally_branch: crate::ir::BlockId,
    fb: &mut FuncBuilder,
    env: &mut Env,
    global: &Global,
    span: Span,
) {
    match pat {
        ast::Pattern::Var(name, _) => {
            if name != "_" {
                env.set_var(name.clone(), scrut_slot.clone());
            }
        }
        ast::Pattern::Enum(_, variant, elems, _, _) => {
            bind_enum_payload(en, variant, elems, scrut_slot, union, fb, env, global, span);
        }
        ast::Pattern::Struct(name, elems, _, _) => {
            if en.variants.iter().any(|v| v.name == *name) {
                bind_enum_payload(en, name, elems, scrut_slot, union, fb, env, global, span);
            } else {
                // Non-enum struct pattern in match (typed as struct): field gets.
                bind_pattern(pat, scrut_slot.clone(), fb, env, global);
                let _ = global;
            }
        }
        ast::Pattern::Tuple(..) => {
            bind_pattern(pat, scrut_slot.clone(), fb, env, global);
        }
    }
    let body_slot = lower_expr(body, fb, env, global);
    fb.instr(
        Type::unit(span),
        unit_witness(),
        ir::Value::Store,
        vec![result_ptr.clone(), body_slot],
        span,
    );
    fb.end_block(ir::End::Jump(finally_branch, span));
}

#[allow(clippy::too_many_arguments)]
fn bind_enum_payload(
    en: &crate::ast::Enum,
    variant: &str,
    elems: &[ast::Pattern],
    scrut_slot: &ir::Slot,
    union: &ir::Witness,
    fb: &mut FuncBuilder,
    env: &mut Env,
    global: &Global,
    span: Span,
) {
    let mut sub = Sub::default();
    for (param, arg) in en.generics.iter().zip(scrut_slot.1.children.iter()) {
        sub.set_generic(param.clone(), arg.clone());
    }
    let variant_def = en.variants.iter().find(|v| v.name == *variant).unwrap();
    let mut payload: Vec<Type> = variant_def.payload.clone();
    for field in payload.iter_mut() {
        sub.typ(field);
    }
    if payload.is_empty() {
        return;
    }
    if payload.len() == 1 {
        let field_type = payload.into_iter().next().unwrap();
        let field_witness = lower_witness(&field_type, fb, env, global);
        let field_slot = fb.instr(
            field_type,
            field_witness,
            ir::Value::EnumPayload {
                union: union.clone(),
            },
            vec![scrut_slot.clone()],
            span,
        );
        bind_pattern(&elems[0], field_slot, fb, env, global);
        return;
    }
    let tuple_type = Type {
        kind: TypeKind::Tuple,
        span,
        children: payload.clone(),
    };
    let tuple_witness = {
        let fields: Vec<_> = payload
            .iter()
            .map(|field| lower_witness(field, fb, env, global))
            .collect();
        struct_witness(fields, fb, span)
    };
    let tuple_slot = fb.instr(
        tuple_type,
        tuple_witness,
        ir::Value::EnumPayload {
            union: union.clone(),
        },
        vec![scrut_slot.clone()],
        span,
    );
    let witnesses: Vec<_> = payload
        .iter()
        .map(|field| lower_witness(field, fb, env, global))
        .collect();
    for (i, sub_pat) in elems.iter().enumerate() {
        let field_type = payload[i].clone();
        let field_witness = lower_witness(&field_type, fb, env, global);
        let field_slot = fb.instr(
            field_type,
            field_witness,
            ir::Value::FieldGet(i, witnesses.clone()),
            vec![tuple_slot.clone()],
            span,
        );
        bind_pattern(sub_pat, field_slot, fb, env, global);
    }
}

fn type_contains_never(typ: &Type) -> bool {
    if matches!(&typ.kind, TypeKind::Primitive(ast::Prim::Never)) {
        return true;
    }
    typ.children.iter().any(type_contains_never)
}

fn witness_type(span: Span) -> Type {
    Type::named(
        crate::ast::std_mem_path(span),
        "Witness".into(),
        vec![],
        span,
    )
}

fn unit_witness() -> ir::Witness {
    ir::Witness::Static { size: 0, align: 1 }
}

fn bool_witness() -> ir::Witness {
    ir::Witness::Static { size: 1, align: 1 }
}

fn pointer_witness() -> ir::Witness {
    ir::Witness::Static { size: 8, align: 8 }
}

fn function_witness() -> ir::Witness {
    ir::Witness::Static { size: 8, align: 8 }
}

fn integer_witness(int_type: &IntType) -> ir::Witness {
    ir::Witness::Static {
        size: int_type.width(),
        align: int_type.width(),
    }
}

fn witness_witness() -> ir::Witness {
    ir::Witness::Static { size: 16, align: 8 }
}

pub fn generic_name(name: &str, id: usize) -> String {
    format!("{name}_{id}")
}

/// Turn a witness into a slot holding a runtime `Witness` value, so it can be
/// passed as a witness-table argument.
fn materialize_witness(fb: &mut FuncBuilder, witness: ir::Witness, span: Span) -> ir::Slot {
    match witness {
        ir::Witness::Dynamic(slot) => *slot,
        ir::Witness::Static { size, align } => {
            let usize_type = Type::int(IntType::usize(), span);
            let usize_witness = integer_witness(&IntType::usize());
            let size_val = fb.instr(
                usize_type.clone(),
                usize_witness.clone(),
                ir::Value::Literal(ast::Literal::Number(size.to_string(), span)),
                vec![],
                span,
            );
            let align_val = fb.instr(
                usize_type,
                usize_witness,
                ir::Value::Literal(ast::Literal::Number(align.to_string(), span)),
                vec![],
                span,
            );
            fb.instr(
                witness_type(span),
                witness_witness(),
                ir::Value::PackStruct(crate::ast::std_mem_path(span), "Witness".into()),
                vec![size_val, align_val],
                span,
            )
        }
    }
}

fn lower_witness(typ: &Type, fb: &mut FuncBuilder, env: &Env, global: &Global) -> ir::Witness {
    let span = typ.span;
    match &typ.kind {
        TypeKind::Func(..) => pointer_witness(),
        TypeKind::Any(..) => {
            let fields = vec![
                lower_witness(&typ.children[0], fb, env, global),
                witness_witness(),
            ];
            struct_witness(fields, fb, span)
        }
        TypeKind::Named(path, name) => {
            if global.get_struct(path, name).is_ok() {
                let field_witnesses =
                    field_witnesses(&typ.children, path, name, fb, env, global, typ.span);
                struct_witness(field_witnesses, fb, span)
            } else {
                lower_enum_witness(typ, fb, env, global)
            }
        }
        TypeKind::Primitive(prim) => match prim {
            ast::Prim::Int(int_type) => ir::Witness::Static {
                size: int_type.width(),
                align: int_type.width(),
            },
            ast::Prim::Bool => ir::Witness::Static { size: 1, align: 1 },
            ast::Prim::Unit | ast::Prim::Never => unit_witness(),
            ast::Prim::Ptr => pointer_witness(),
        },
        TypeKind::Unif(_) => unreachable!(),
        TypeKind::Generic(name, id) => {
            // generic params are witness-table args, keyed by "name_id" so they
            // don't collide with same-named value args
            ir::Witness::Dynamic(Box::new(env.get_var(&generic_name(name, *id)).clone()))
        }
        TypeKind::Tuple => {
            let fields = typ
                .children
                .iter()
                .map(|child| lower_witness(child, fb, env, global))
                .collect();
            struct_witness(fields, fb, span)
        }
        TypeKind::Array(count) => {
            let elem_witness = lower_witness(&typ.children[0], fb, env, global);
            match elem_witness {
                ir::Witness::Static { size, align } => ir::Witness::Static {
                    size: size * count,
                    align,
                },
                ir::Witness::Dynamic(slot) => {
                    let usize_type = Type::int(IntType::usize(), span);
                    let usize_witness = integer_witness(&IntType::usize());
                    let witnesses = vec![usize_witness.clone(), usize_witness.clone()];

                    let size = fb.instr(
                        usize_type.clone(),
                        usize_witness.clone(),
                        ir::Value::FieldGet(0, witnesses.clone()),
                        vec![slot.as_ref().clone()],
                        span,
                    );
                    let align = fb.instr(
                        usize_type.clone(),
                        usize_witness.clone(),
                        ir::Value::FieldGet(1, witnesses),
                        vec![slot.as_ref().clone()],
                        span,
                    );
                    let count = fb.instr(
                        usize_type.clone(),
                        usize_witness.clone(),
                        ir::Value::Literal(ast::Literal::Number(count.to_string(), span)),
                        vec![],
                        span,
                    );
                    let total_size = fb.instr(
                        usize_type,
                        usize_witness,
                        ir::Value::Op(ir::Op::Arith(ast::Arith::Mul)),
                        vec![size, count],
                        span,
                    );
                    let witness_slot = fb.instr(
                        witness_type(span),
                        witness_witness(),
                        ir::Value::PackStruct(crate::ast::std_mem_path(span), "".into()),
                        vec![total_size, align],
                        span,
                    );
                    ir::Witness::Dynamic(Box::new(witness_slot))
                }
            }
        }
        TypeKind::Cor(path, name) => {
            // the cor type's witness is computed by the generated witness function
            // path::name(<generic witnesses>)
            let mut args = Vec::new();
            for child in &typ.children {
                match lower_witness(child, fb, env, global) {
                    ir::Witness::Dynamic(slot) => args.push(*slot),
                    ir::Witness::Static { size, align } => {
                        // materialize a concrete witness as a runtime Witness struct
                        let usize_type = Type::int(IntType::usize(), span);
                        let usize_witness = integer_witness(&IntType::usize());
                        let size_val = fb.instr(
                            usize_type.clone(),
                            usize_witness.clone(),
                            ir::Value::Literal(ast::Literal::Number(size.to_string(), span)),
                            vec![],
                            span,
                        );
                        let align_val = fb.instr(
                            usize_type,
                            usize_witness,
                            ir::Value::Literal(ast::Literal::Number(align.to_string(), span)),
                            vec![],
                            span,
                        );
                        let witness_slot = fb.instr(
                            witness_type(span),
                            witness_witness(),
                            ir::Value::PackStruct(crate::ast::std_mem_path(span), "Witness".into()),
                            vec![size_val, align_val],
                            span,
                        );
                        args.push(witness_slot);
                    }
                }
            }
            let func_type = Type::func(
                vec![],
                vec![witness_type(span); typ.children.len()],
                witness_type(span),
                span,
            );
            let func = fb.instr(
                func_type,
                function_witness(),
                ir::Value::Func(path.clone(), name.clone()),
                vec![],
                span,
            );
            let mut call_args = vec![func];
            call_args.extend(args);
            let witness_slot = fb.instr(
                witness_type(span),
                witness_witness(),
                ir::Value::Call,
                call_args,
                span,
            );
            ir::Witness::Dynamic(Box::new(witness_slot))
        }
    }
}

fn struct_witness(fields: Vec<ir::Witness>, fb: &mut FuncBuilder, span: Span) -> ir::Witness {
    // C struct layout: each field is placed at the next multiple of its own
    // alignment (padding before it), and the struct's total size is rounded up
    // to a multiple of the largest field alignment (trailing padding). The size
    // is therefore order-dependent, so we walk the fields in order.
    let align_up = |value: usize, align: usize| value.div_ceil(align) * align;

    // Empty struct: no fields, so no padding.
    if fields.is_empty() {
        return ir::Witness::Static { size: 0, align: 1 };
    }

    // All fields statically witnessed: compute the layout here, keeping the
    // static fast path (allocas in the function prefix) that callers rely on.
    if fields
        .iter()
        .all(|field| matches!(field, ir::Witness::Static { .. }))
    {
        let mut offset = 0usize;
        let mut max_align = 1usize;
        for field in &fields {
            let ir::Witness::Static { size, align } = field else {
                unreachable!()
            };
            offset = align_up(offset, *align);
            max_align = max_align.max(*align);
            offset += *size;
        }
        return ir::Witness::Static {
            size: align_up(offset, max_align),
            align: max_align,
        };
    }

    // Mixed static/dynamic fields: emit the same C layout as runtime arithmetic
    // over the field witnesses (static ones are just constants for LLVM to
    // fold), then pack the result into a Witness struct. No witness function is
    // involved — the whole layout is computed inline, padding included.
    let mut offset = usize_literal(fb, 0, span);
    let mut max_align = usize_literal(fb, 1, span);
    for field in fields {
        let (size, align) = match field {
            ir::Witness::Static { size, align } => (
                usize_literal(fb, size, span),
                usize_literal(fb, align, span),
            ),
            ir::Witness::Dynamic(slot) => {
                // Witness is { size: i64, align: i64 }: size at field 0, align at field 1.
                let witnesses = vec![
                    integer_witness(&IntType::usize()),
                    integer_witness(&IntType::usize()),
                ];
                let size = fb.instr(
                    Type::int(IntType::usize(), span),
                    integer_witness(&IntType::usize()),
                    ir::Value::FieldGet(0, witnesses.clone()),
                    vec![slot.as_ref().clone()],
                    span,
                );
                let align = fb.instr(
                    Type::int(IntType::usize(), span),
                    integer_witness(&IntType::usize()),
                    ir::Value::FieldGet(1, witnesses),
                    vec![slot.as_ref().clone()],
                    span,
                );
                (size, align)
            }
        };
        // pad the offset up to this field's alignment before placing it
        offset = usize_align_up(fb, offset, align.clone(), span);
        max_align = usize_arith(fb, ast::Arith::Max, max_align, align, span);
        offset = usize_arith(fb, ast::Arith::Add, offset, size, span);
    }
    // trailing padding: the struct's size is a multiple of its max alignment
    let size = usize_align_up(fb, offset, max_align.clone(), span);

    let witness_slot = fb.instr(
        witness_type(span),
        witness_witness(),
        ir::Value::PackStruct(crate::ast::std_mem_path(span), "Witness".into()),
        vec![size, max_align],
        span,
    );
    ir::Witness::Dynamic(Box::new(witness_slot))
}

fn usize_literal(fb: &mut FuncBuilder, n: usize, span: Span) -> ir::Slot {
    fb.instr(
        Type::int(IntType::usize(), span),
        integer_witness(&IntType::usize()),
        ir::Value::Literal(ast::Literal::Number(n.to_string(), span)),
        vec![],
        span,
    )
}

fn usize_arith(
    fb: &mut FuncBuilder,
    op: ast::Arith,
    a: ir::Slot,
    b: ir::Slot,
    span: Span,
) -> ir::Slot {
    fb.instr(
        Type::int(IntType::usize(), span),
        integer_witness(&IntType::usize()),
        ir::Value::Op(ir::Op::Arith(op)),
        vec![a, b],
        span,
    )
}

/// Round `x` up to the next multiple of `align`, the way C padding requires:
/// `(x + a - 1) - ((x + a - 1) % a)`. LLVM folds this down for constant inputs.
fn usize_align_up(fb: &mut FuncBuilder, x: ir::Slot, align: ir::Slot, span: Span) -> ir::Slot {
    let one = usize_literal(fb, 1, span);
    let a_minus_1 = usize_arith(fb, ast::Arith::Sub, align.clone(), one, span);
    let t = usize_arith(fb, ast::Arith::Add, x, a_minus_1, span);
    let r = usize_arith(fb, ast::Arith::Urem, t.clone(), align, span);
    usize_arith(fb, ast::Arith::Sub, t, r, span)
}

fn field_witnesses(
    children: &[Type],
    path: &ast::Path,
    name: &str,
    fb: &mut FuncBuilder,
    env: &Env,
    global: &Global,
    _span: Span,
) -> Vec<ir::Witness> {
    let strukt = global.get_struct(path, name).unwrap();
    let mut sub = Sub::default();
    for (name, typ) in strukt.generics.iter().zip(children) {
        sub.set_generic(name.clone(), typ.clone());
    }

    strukt
        .fields
        .values()
        .map(|field| {
            let mut field = field.clone();
            sub.typ(&mut field);

            lower_witness(&field, fb, env, global)
        })
        .collect()
}

// the resulting slot contains the address of the lvalue, enabling you to write to the lvalue with ptr_set
fn lower_lvalue_ref(
    expr: &ast::Expr,
    fb: &mut FuncBuilder,
    env: &mut Env,
    global: &Global,
) -> ir::Slot {
    let lvalue_type = expr.get_type();
    let span = lvalue_type.span;
    let result = Type::ptr(lvalue_type.clone(), span);
    let result_witness = lower_witness(&result, fb, env, global);
    match expr {
        ast::Expr::Var(name, _, span) => fb.instr(
            result,
            result_witness,
            ir::Value::Ref,
            vec![env.get_var(name).clone()],
            *span,
        ),
        ast::Expr::Op(ast::Op::Deref, args, ..) => lower_expr(&args[0], fb, env, global),
        ast::Expr::Field(expr, _, meta, span) => {
            let struct_type = expr.get_type();
            let field_witnesses = match &struct_type.kind {
                TypeKind::Named(struct_path, struct_name) => field_witnesses(
                    &struct_type.children,
                    struct_path,
                    struct_name,
                    fb,
                    env,
                    global,
                    *span,
                ),
                TypeKind::Tuple => struct_type
                    .children
                    .iter()
                    .map(|child| lower_witness(child, fb, env, global))
                    .collect(),
                _ => unreachable!(),
            };
            let (_, field_index) = meta.as_ref().unwrap();
            let container_ptr = lower_lvalue_ref(expr, fb, env, global);
            fb.instr(
                result,
                result_witness,
                ir::Value::FieldRef(*field_index, field_witnesses),
                vec![container_ptr],
                *span,
            )
        }
        ast::Expr::Op(ast::Op::SliceIndex, args, meta, span) => {
            let slice = lower_expr(&args[0], fb, env, global);
            let index = lower_expr(&args[1], fb, env, global);
            let span = *span;
            let backing_ptr = fb.instr(
                Type::ptr(Type::ptr(lvalue_type, span), span),
                pointer_witness(),
                ir::Value::FieldGet(
                    0,
                    vec![pointer_witness(), integer_witness(&IntType::usize())],
                ),
                vec![slice],
                span,
            );
            let elem_type = meta.as_ref().unwrap();
            let elem_witness = lower_witness(elem_type, fb, env, global);
            fb.instr(
                result,
                result_witness,
                ir::Value::IndexRef(elem_witness),
                vec![backing_ptr, index],
                span,
            )
        }
        ast::Expr::Func(..)
        | ast::Expr::Op(..)
        | ast::Expr::Literal(..)
        | ast::Expr::Call(..)
        | ast::Expr::Array(..)
        | ast::Expr::Tuple(..)
        | ast::Expr::Match(..)
        | ast::Expr::Any(..)
        | ast::Expr::Block(..) => unreachable!(),
    }
}
