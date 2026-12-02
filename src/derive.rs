//! Implement derivation of pre-type checking structs / functions:
//! - structs get getters, setters, constructors
//! - cors get auto generated @struct.cor_name.poll structs + functions
//!   - might have todo's as function bodies? :check_mark:

use std::collections::HashMap;

use crate::{
    ast::{Expr, Func, Module, Op, Path, Struct, Type},
    ord_map::OrdMap,
};

// add Foo.Foo function for each struct Foo
pub fn derive_constructors(module_path: Path, module: &mut Module) {
    for strukt in module.structs.values_mut() {
        let span = strukt.span;
        let (func_args, op_args) = strukt
            .fields
            .iter()
            .map(|(name, typ)| {
                let expr = Expr::Var(name.clone(), None, span);
                ((name.clone(), typ.clone()), expr)
            })
            .unzip();
        let result = Type::named(
            module_path.clone(),
            strukt.name.clone(),
            strukt
                .generics
                .iter()
                .map(|name| Type::generic(name, span))
                .collect(),
            span,
        );

        let body = Expr::Op(Op::Constructor(strukt.name.clone()), op_args, None, span);

        let func = Func {
            name: strukt.name.clone(),
            generics: strukt.generics.clone(),
            args: func_args,
            result,
            is_cor: false,
            is_pub: strukt.is_pub,
            is_builtin: false,
            body: Some(body),
        };

        module.funcs.insert(strukt.name.clone(), func);
    }
}

// add the appropriate cor + cor.poll struct + function for each cor, returning the list of generated structs
pub fn derive_cor_structs(modules: &mut HashMap<Vec<String>, Module>) {
    let mut cor_parts = Vec::new();
    let paths: Vec<Vec<String>> = modules.keys().cloned().collect();
    for parent in &paths {
        for func in modules[parent].funcs.values() {
            if func.is_cor {
                let span = func.result.span;
                let parent_path = Path::new(parent.clone(), span);
                let cor_generic_types: Vec<_> = func
                    .generics
                    .iter()
                    .map(|name| Type::generic(name.clone(), span))
                    .collect();
                let cor_generics = func.generics.clone();
                let cor_type = Type::cor(
                    parent_path.with(func.name.clone(), span),
                    "witness".into(),
                    cor_generic_types,
                    span,
                );
                let cor_func = Func {
                    name: "poll".into(),
                    generics: cor_generics.clone(),
                    args: vec![
                        ("cor".into(), Type::ptr(cor_type, span)),
                        ("result".into(), Type::ptr(func.result.clone(), span)),
                    ],
                    result: Type::bool(span),
                    is_cor: false,
                    is_pub: true,
                    is_builtin: false,
                    body: Some(Expr::Op(Op::Builtin("todo".into()), vec![], None, span)),
                };
                let cor_struct = Struct {
                    name: func.name.clone(),
                    generics: cor_generics,
                    fields: OrdMap::new(),
                    span: func.result.span,
                    is_pub: false,
                };
                cor_parts.push((
                    parent.clone(),
                    func.name.clone(),
                    Module {
                        structs: HashMap::from([(func.name.clone(), cor_struct)]),
                        enums: HashMap::new(),
                        funcs: HashMap::from([(cor_func.name.clone(), cor_func)]),
                        uses: Vec::new(),
                    },
                ));
            }
        }
    }

    for (mut path, name, module) in cor_parts {
        path.push(name);
        modules.insert(path, module);
    }
}
