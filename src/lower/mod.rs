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
        ast::Expr::Match(..) => {
            unreachable!("enum lowering in 50")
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
        ast::Pattern::Struct(_, elems, _, span) => {
            let TypeKind::Named(path, name) = &slot.1.kind else {
                unreachable!()
            };
            let strukt = global.get_struct(path, name).unwrap().clone();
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
        ast::Pattern::Enum(..) => {
            unreachable!("enum lowering in 50")
        }
    }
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
            let field_witnesses =
                field_witnesses(&typ.children, path, name, fb, env, global, typ.span);
            struct_witness(field_witnesses, fb, span)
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
