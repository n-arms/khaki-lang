use std::{collections::HashMap, fs, process::Command};

use crate::{
    ast::{Expr, Func, IntType, Op, Path, Span, Struct, Type},
    derive::{derive_constructors, derive_cor_structs},
    emit::{emit_module, emit_prelude},
    errors::print_errors,
    lower::{decor::decor, lower_module},
    parser::{parse_program, scan_program},
    typing::type_program,
};

mod ast;
mod derive;
mod emit;
mod errors;
mod ir;
mod lower;
mod ord_map;
mod package;
mod parser;
mod typing;

#[derive(Default)]
struct Config {
    /// Parse the input and display the parsed IR
    parse: bool,
    /// Type check the input and display the typed IR
    type_check: bool,
    /// Lower the input and display the lowered IR
    lower: bool,
    /// Emit the input as LLVM IR
    emit: bool,
}

fn compile_and_run(name: &str, source: &str, config: Config) -> Option<i32> {
    let file_id = 0;
    let tokens = scan_program(source).unwrap();
    let parse_result = parse_program(source, &tokens, file_id);
    if parse_result.has_errors() {
        print_errors(
            &[source.to_owned()],
            parse_result
                .errors()
                .map(|e| {
                    let span = e.span();
                    let mut error_text = String::from("Found ");
                    if let Some(found) = e.found() {
                        error_text += &found.to_string();
                    } else {
                        error_text += "EOF"
                    }
                    error_text += " expected ";
                    let expected: Vec<_> =
                        e.expected().map(std::string::ToString::to_string).collect();
                    if expected.is_empty() {
                        error_text += " nothing.";
                    } else if expected.len() == 1 {
                        error_text += &expected[0];
                    } else {
                        error_text += "one of ";
                        error_text += &expected.join(", ");
                    }
                    (error_text, Span::new(file_id, span.start, span.end))
                })
                .collect(),
        );
        return None;
    }
    let mut module = parse_result.unwrap();

    if config.parse {
        dbg!(module);
        return None;
    }

    let span = Span::new(file_id, 0, 0);

    module.structs.insert(
        "Slice".into(),
        Struct {
            name: "Slice".into(),
            span,
            generics: vec!["t".into()],
            fields: [
                ("ptr".into(), Type::ptr(Type::generic("t", span), span)),
                ("length".into(), Type::int(IntType::usize(), span)),
            ]
            .into_iter()
            .collect(),
            is_pub: true,
        },
    );

    module.structs.insert(
        "Witness".into(),
        Struct {
            name: "Witness".into(),
            span,
            generics: vec![],
            fields: [
                ("size".into(), Type::int(IntType::usize(), span)),
                ("align".into(), Type::int(IntType::usize(), span)),
            ]
            .into_iter()
            .collect(),
            is_pub: true,
        },
    );

    module.funcs.insert(
        "ptr_cast".into(),
        Func {
            name: "ptr_cast".into(),
            generics: vec!["t".into(), "u".into()],
            args: vec![("x".into(), Type::ptr(Type::generic("t", span), span))],
            result: Type::ptr(Type::generic("u", span), span),
            is_cor: false,
            is_pub: true,
            is_builtin: false,
            body: Some(Expr::Op(
                Op::Builtin("transmute".into()),
                vec![Expr::Var("x".into(), None, span)],
                None,
                span,
            )),
        },
    );

    module.funcs.insert(
        "size_of".into(),
        Func {
            name: "size_of".into(),
            generics: vec!["t".into()],
            args: vec![("x".into(), Type::generic("t", span))],
            result: Type::int(IntType::usize(), span),
            is_cor: false,
            is_pub: true,
            is_builtin: false,
            body: Some(Expr::Field(
                Box::new(Expr::Op(
                    Op::WitnessOf,
                    vec![Expr::Var("x".into(), None, span)],
                    None,
                    span,
                )),
                "size".into(),
                None,
                span,
            )),
        },
    );

    let mut module_map = HashMap::from([(vec![], module)]);
    for (path, module) in module_map.iter_mut() {
        derive_constructors(Path::new(path.clone(), span), module);
    }
    derive_cor_structs(&mut module_map);
    let type_result = type_program(&mut module_map);
    let global = match type_result {
        Ok(type_result) => type_result,
        Err(errors) => {
            print_errors(
                &[source.to_owned()],
                errors.iter().map(|e| (e.to_string(), e.span())).collect(),
            );
            return None;
        }
    };
    if config.type_check {
        dbg!(&module_map);
        return None;
    }
    let mut ir_map: HashMap<_, _> = module_map
        .iter()
        .map(|(path, module)| (path.clone(), lower_module(module, &global)))
        .collect();
    println!("Before decor: {:?}", ir_map);
    decor(&mut ir_map, &global);
    println!("After decor: {:?}", ir_map);
    if config.lower {
        dbg!(ir_map);
        return None;
    }
    let llvm_modules: Vec<_> = ir_map
        .iter()
        .map(|(path, module)| emit_module(path, module))
        .collect();
    let llvm = llvm_modules.join("\n") + "\n" + &emit_prelude();
    if config.emit {
        dbg!(llvm);
        return None;
    }
    let exe_path = format!("./target/{name}");
    let file_path = format!("./target/{name}.ll");
    fs::write(&file_path, llvm).unwrap();
    let clang_output = Command::new("clang")
        .args(["-mllvm", "-opaque-pointers", &file_path, "-o", &exe_path])
        .output()
        .expect("Failed to run clang");
    assert!(clang_output.status.success());
    let output = Command::new(&exe_path)
        .output()
        .expect("Failed to run compiler exe");
    Some(
        output
            .status
            .code()
            .expect("Compiled exe likely segfaulted"),
    )
}

fn main() {
    let source = r#"
    struct Pair[a, b] {
        a: a
        b: b
    }
    func first(p: Pair[x, y]): x = p.a
    func main(): I32 = True
    "#;

    if let Some(result) = compile_and_run(
        "main",
        source,
        Config {
            ..Default::default()
        },
    ) {
        println!("Exe result: {result}");
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn compile_and_run(name: &str, source: &str, config: Config) -> i32 {
        crate::compile_and_run(name, source, config).unwrap()
    }

    fn compile_and_run_modules(name: &str, sources: Vec<(Vec<String>, &str)>) -> Option<i32> {
        let mut module_map: std::collections::HashMap<Vec<String>, crate::ast::Module> =
            std::collections::HashMap::new();
        for (i, (path, source)) in sources.iter().enumerate() {
            let tokens = scan_program(source).unwrap();
            let module = parse_program(source, &tokens, i).unwrap();
            module_map.insert(path.clone(), module);
        }
        let span = Span::new(0, 0, 0);
        {
            let module = module_map.get_mut(&vec![]).unwrap();
            module.structs.insert(
                "Slice".into(),
                Struct {
                    name: "Slice".into(),
                    span,
                    generics: vec!["t".into()],
                    fields: [
                        ("ptr".into(), Type::ptr(Type::generic("t", span), span)),
                        ("length".into(), Type::int(IntType::usize(), span)),
                    ]
                    .into_iter()
                    .collect(),
                    is_pub: true,
                },
            );
            module.structs.insert(
                "Witness".into(),
                Struct {
                    name: "Witness".into(),
                    span,
                    generics: vec![],
                    fields: [
                        ("size".into(), Type::int(IntType::usize(), span)),
                        ("align".into(), Type::int(IntType::usize(), span)),
                    ]
                    .into_iter()
                    .collect(),
                    is_pub: true,
                },
            );
            module.funcs.insert(
                "ptr_cast".into(),
                Func {
                    name: "ptr_cast".into(),
                    generics: vec!["t".into(), "u".into()],
                    args: vec![("x".into(), Type::ptr(Type::generic("t", span), span))],
                    result: Type::ptr(Type::generic("u", span), span),
                    is_cor: false,
                    is_pub: true,
                    is_builtin: false,
                    body: Some(Expr::Op(
                        Op::Builtin("transmute".into()),
                        vec![Expr::Var("x".into(), None, span)],
                        None,
                        span,
                    )),
                },
            );
            module.funcs.insert(
                "size_of".into(),
                Func {
                    name: "size_of".into(),
                    generics: vec!["t".into()],
                    args: vec![("x".into(), Type::generic("t", span))],
                    result: Type::int(IntType::usize(), span),
                    is_cor: false,
                    is_pub: true,
                    is_builtin: false,
                    body: Some(Expr::Field(
                        Box::new(Expr::Op(
                            Op::WitnessOf,
                            vec![Expr::Var("x".into(), None, span)],
                            None,
                            span,
                        )),
                        "size".into(),
                        None,
                        span,
                    )),
                },
            );
        }
        for (path, module) in module_map.iter_mut() {
            derive_constructors(Path::new(path.clone(), span), module);
        }
        derive_cor_structs(&mut module_map);
        let global = type_program(&mut module_map).ok()?;
        let mut ir_map: std::collections::HashMap<_, _> = module_map
            .iter()
            .map(|(path, module)| (path.clone(), lower_module(module, &global)))
            .collect();
        decor(&mut ir_map, &global);
        let llvm = ir_map
            .iter()
            .map(|(path, module)| emit_module(path, module))
            .collect::<Vec<_>>()
            .join("\n")
            + "\n"
            + &emit_prelude();
        let exe_path = format!("./target/{name}");
        let file_path = format!("./target/{name}.ll");
        fs::write(&file_path, llvm).unwrap();
        let clang_output = Command::new("clang")
            .args(["-mllvm", "-opaque-pointers", &file_path, "-o", &exe_path])
            .output()
            .expect("Failed to run clang");
        assert!(clang_output.status.success());
        let output = Command::new(&exe_path)
            .output()
            .expect("Failed to run compiler exe");
        Some(
            output
                .status
                .code()
                .expect("Compiled exe likely segfaulted"),
        )
    }

    #[test]
    fn int_literal() {
        assert_eq!(
            compile_and_run("int_literal", "func main(): I32 = 3", Config::default()),
            3
        )
    }

    #[test]
    fn set_get_variable() {
        assert_eq!(
            compile_and_run(
                "set_get",
                r#"func main(): I32 = {
                let x = 5;
                set x = 6;
                x
            }"#,
                Config::default()
            ),
            6
        )
    }

    #[test]
    fn call_add1() {
        assert_eq!(
            compile_and_run(
                "add1",
                r#"
                func add1(x: I32): I32 = x + 1
                func main(): I32 = add1(5)
            "#,
                Config::default()
            ),
            6
        )
    }

    #[test]
    fn bit_not() {
        assert_eq!(
            compile_and_run("bit_not", "func main(): I32 = ~(~5)", Config::default()),
            5
        )
    }

    #[test]
    fn pack_unpack() {
        assert_eq!(
            compile_and_run(
                "pack_unpack",
                r#"
                struct Foo {
                    x: I32
                    y: Bool
                }
                func foo(): Foo = Foo(3, 3==4)
                func main(): I32 = foo().x
            "#,
                Config::default()
            ),
            3
        )
    }

    #[test]
    fn array_get() {
        assert_eq!(
            compile_and_run(
                "array_get",
                r#"
                func main(): I32 = {
                    let x = [] { 12, 13, 14 };
                    x[0]
                }
            "#,
                Config::default()
            ),
            12
        );
    }

    #[test]
    fn use_poll() {
        assert_eq!(
            compile_and_run(
                "use_poll",
                r#"
                cor foo(): I32 = 3
                func main(): I32 = {
                    let f = foo();
                    let x = 4;
                    foo::poll(f&, x&);
                    x
                }
                "#,
                Config::default()
            ),
            3
        );
    }

    #[test]
    fn poll_loop() {
        assert_eq!(
            compile_and_run(
                "poll_loop",
                r#"
                cor foo(): I32 = {
                    yield;
                    yield;
                    yield;
                    4
                }
                func main(): I32 = {
                    let i = 0;
                    let result = 0;
                    let f = foo();
                    while !foo::poll(f&, result&) {
                        set i = i + 1;
                    };
                    i + result
                }
                "#,
                Config::default()
            ),
            7
        )
    }

    #[test]
    fn simple_yield_await() {
        assert_eq!(
            compile_and_run(
                "simple_yield_await",
                r#"
                cor foo(): I32 = {
                    yield;
                    4
                }
                cor bar(): I32 = {
                    yield;
                    let f = foo()!;
                    yield;
                    f
                }
                func main(): I32 = {
                    let i = 0;
                    let result = 0;
                    let f = bar();
                    while !bar::poll(f&, result&) {
                        set i = i + 1;
                    };
                    i + result
                }
                "#,
                Config::default()
            ),
            7
        )
    }

    #[test]
    fn generic_pair_fields() {
        assert_eq!(
            compile_and_run(
                "generic_pair_fields",
                r#"
                struct Pair[a, b] {
                    a: a
                    b: b
                }
                func main(): I32 = {
                    let p = Pair(3, 4);
                    set p.a = p.b;
                    set p.b = p.a;
                    p.a + p.b
                }
                "#,
                Config::default()
            ),
            8
        )
    }

    #[test]
    fn i64() {
        assert_eq!(
            compile_and_run(
                "i64",
                r#"
                func main(): I64 = 7
                "#,
                Config::default()
            ),
            7
        )
    }

    #[test]
    fn push_vector() {
        assert_eq!(
            compile_and_run(
                "vector_push",
                r#"
                struct Vector[t] {
                    slice: []t
                    length: U64
                }

                func push[t](v: Vector[t]*, elem: t): U64 = {
                    let index = v*.length;
                    set v*.slice[index] = elem;
                    set v*.length = index + 1;
                    0
                }

                func main(): U64 = {
                    let v = Vector([5]U64 {}, 0);
                    push(v&, 3);
                    push(v&, 1);
                    push(v&, 4);
                    v.slice[1]
                }
                "#,
                Config::default()
            ),
            1
        )
    }

    #[test]
    fn transmute() {
        assert_eq!(
            compile_and_run(
                "transmute",
                r#"
                func main(): I8 = {
                    let x: U64 = 16909060;
                    let slice = Slice(ptr_cast(x&), 4);
                    slice[1]
                }
                "#,
                Config::default()
            ),
            3
        )
    }

    #[test]
    fn dynamic_rtti() {
        assert_eq!(
            compile_and_run(
                "dynamic_rtti",
                r#"
                struct Box[t] { inner: t }
                func main(): U64 = {
                    let b = Box(5);
                    size_of(b)
                }
                "#,
                Config::default()
            ),
            8
        )
    }

    #[test]
    fn ptr_alias() {
        assert_eq!(
            compile_and_run(
                "ptr_alias",
                r#"
                func main(): I32 = {
                    let elems = []I32 { 2, 3, 4, 5 };
                    let snd_ptr = elems[1]&;
                    set snd_ptr* = 7;
                    elems[1]
                }
                "#,
                Config::default()
            ),
            7
        )
    }

    #[test]
    fn arena() {
        assert_eq!(
            compile_and_run(
                "arena",
                r#"
                struct Pair[a, b] {
                    left: a
                    right: b
                }

                struct Arena {
                    bytes: []I8
                    used: U64
                }

                func alloc[t](a: Arena*, value: t): t* = {
                    let value_bytes: Slice[I8] = Slice(ptr_cast(value&), size_of(value));
                    let remaining_arena = Slice(a*.bytes[a*.used]&, a*.bytes.length-a*.used);
                    let i = 0;
                    while i < size_of(value) {
                        set remaining_arena[i] = value_bytes[i];
                        set i = i + 1;
                    };
                    set a*.used = a*.used + size_of(value);
                    ptr_cast(remaining_arena[0]&)
                }

                func main(): I32 = {
                    let p: Pair[I32, I8] = Pair(3, 4);
                    let a = Arena([32] {}, 0);
                    let ptrs = Pair(alloc(a&, p), alloc(a&, 7));
                    ptrs.left*.left + ptrs.right*
                }
                "#,
                Config::default()
            ),
            10
        )
    }

    #[test]
    fn existential() {
        assert_eq!(
            compile_and_run(
                "existential",
                r#"
                struct Task[t] {
                    state: t*
                    op: func(t): Unit
                }

                func run_task(task: any[t] Task[t]): Unit = {
                    let inner = open task;
                    (inner.op)(inner.state*)
                }

                func set_7(x: I32*): Unit = {
                    set x* = 7;
                }

                func main(): I32 = {
                    let s = 0;
                    let s_p = s&;
                    let task = Task(s_p&, set_7);
                    run_task(task);
                    s
                }
                "#,
                Config::default()
            ),
            7
        )
    }

    #[test]
    fn existential_nested_use() {
        assert_eq!(
            compile_and_run(
                "existential_nested",
                r#"
                struct Task[t] {
                    state: t*
                    op: func(t): Unit
                }

                func run_task(task: any[t] Task[t]): Unit = {
                    let inner = open task;
                    {
                        (inner.op)(inner.state*)
                    }
                }

                func set_7(x: I32*): Unit = {
                    set x* = 7;
                }

                func main(): I32 = {
                    let s = 0;
                    let s_p = s&;
                    let task = Task(s_p&, set_7);
                    run_task(task);
                    s
                }
                "#,
                Config::default()
            ),
            7
        )
    }

    #[test]
    fn existential_escape_result() {
        assert!(
            crate::compile_and_run(
                "existential_leak_result",
                r#"
                struct Task[t] {
                    state: t*
                    op: func(t): Unit
                }
                func bad(task: any[t] Task[t]): Unit = {
                    let inner = open task;
                    inner.state*
                }
                func main(): I32 = 0
                "#,
                Config::default()
            )
            .is_none()
        )
    }

    #[test]
    fn existential_escape_outer_unif() {
        assert!(
            crate::compile_and_run(
                "existential_leak_unif",
                r#"
                struct Task[t] {
                    state: t*
                    op: func(t): Unit
                }
                func bad(task: any[t] Task[t]): Unit = {
                    let outer = [1] {};
                    {
                        let inner = open task;
                        set outer[0] = inner.state*
                    }
                }
                func main(): I32 = 0
                "#,
                Config::default()
            )
            .is_none()
        )
    }

    #[test]
    fn field_through_generic_call() {
        assert_eq!(
            compile_and_run(
                "field_through_generic",
                r#"
                struct Foo {
                    x: I32
                }
                func ident[t](x: t): t = x
                func main(): I32 = ident(Foo(3)).x
            "#,
                Config::default()
            ),
            3
        )
    }

    #[test]
    fn await_through_generic_call() {
        assert_eq!(
            compile_and_run(
                "await_through_generic",
                r#"
                cor foo(): I32 = 3
                func ident[t](x: t): t = x
                cor bar(): I32 = ident(foo())!
                func main(): I32 = {
                    let b = bar();
                    let result = 0;
                    bar::poll(b&, result&);
                    result
                }
            "#,
                Config::default()
            ),
            3
        )
    }

    #[test]
    fn empty_array_elem_needs_annotation() {
        assert!(
            crate::compile_and_run(
                "empty_array_elem",
                "func main(): U64 = size_of([5] {})",
                Config::default()
            )
            .is_none()
        )
    }

    #[test]
    fn ptr_cast_target_needs_annotation() {
        assert!(
            crate::compile_and_run(
                "ptr_cast_target",
                r#"
                func main(): U64 = {
                    let x = 0;
                    size_of(ptr_cast(x&)*)
                }
            "#,
                Config::default()
            )
            .is_none()
        )
    }

    #[test]
    fn cross_module_qualified() {
        assert_eq!(
            compile_and_run_modules(
                "cross_qual",
                vec![
                    (vec!["mymod".into()], "pub func add1(x: I32): I32 = x + 1"),
                    (vec![], "func main(): I32 = mymod::add1(5)"),
                ],
            )
            .unwrap(),
            6
        )
    }

    #[test]
    fn cross_module_use() {
        assert_eq!(
            compile_and_run_modules(
                "cross_use",
                vec![
                    (vec!["mymod".into()], "pub func add1(x: I32): I32 = x + 1"),
                    (vec![], "use mymod::add1; func main(): I32 = add1(5)",),
                ],
            )
            .unwrap(),
            6
        )
    }

    #[test]
    fn cross_module_struct() {
        assert_eq!(
            compile_and_run_modules(
                "cross_struct",
                vec![
                    (vec!["mymod".into()], "pub struct Box[t] { inner: t }",),
                    (vec![], "use mymod::Box; func main(): I32 = Box(3).inner",),
                ],
            )
            .unwrap(),
            3
        )
    }

    #[test]
    fn cross_module_private_rejected() {
        assert!(
            compile_and_run_modules(
                "cross_priv",
                vec![
                    (vec!["mymod".into()], "func secret(): I32 = 7"),
                    (vec![], "func main(): I32 = mymod::secret()"),
                ],
            )
            .is_none()
        )
    }
}
