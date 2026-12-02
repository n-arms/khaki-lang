use std::{
    collections::HashMap,
    env, fs,
    path::{Path as FsPath, PathBuf},
    process::Command,
};

use crate::{
    ast::{Module, Path, Span},
    derive::{derive_constructors, derive_cor_structs},
    emit::{emit_module, emit_prelude},
    errors::print_errors,
    lower::{decor::decor, lower_module},
    package::LoadError,
    parser::{parse_program, scan_program},
    typing::type_program,
};

#[cfg(test)]
use crate::parser::parse_diagnostics;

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
    parse: bool,
    type_check: bool,
    lower: bool,
    emit: bool,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Subcommand {
    Build,
    Run,
}

struct Cli {
    subcommand: Subcommand,
    config: Config,
    output: Option<PathBuf>,
    files: Vec<PathBuf>,
    program_args: Vec<String>,
    help: bool,
}

fn usage() -> &'static str {
    "usage: khaki build [options] [files...]\n\
       khaki run [options] [files...] [-- args...]\n\
\n\
       with no files, finds khaki.toml upwards and builds the package.\n\
       one module per file: factorial.khaki is module factorial.\n\
\n\
       options:\n\
         -o, --output <path>  exe output path\n\
         --parse              print parsed modules\n\
         --typecheck          print typed modules\n\
         --lower              print lowered IR\n\
         --emit-llvm          print LLVM and skip clang\n\
         -h, --help           print this help"
}

fn parse_args(args: &[String]) -> Result<Cli, String> {
    if args.len() < 2 {
        return Err("expected build or run".into());
    }
    if args[1] == "-h" || args[1] == "--help" {
        return Ok(Cli {
            subcommand: Subcommand::Build,
            config: Config::default(),
            output: None,
            files: Vec::new(),
            program_args: Vec::new(),
            help: true,
        });
    }
    let subcommand = match args[1].as_str() {
        "build" => Subcommand::Build,
        "run" => Subcommand::Run,
        other => return Err(format!("unknown subcommand {other}")),
    };
    let mut config = Config::default();
    let mut output = None;
    let mut files = Vec::new();
    let mut program_args = Vec::new();
    let mut seen_dashdash = false;
    let mut i = 2;
    while i < args.len() {
        let arg = &args[i];
        if seen_dashdash {
            if subcommand == Subcommand::Run {
                program_args.push(arg.clone());
            } else {
                files.push(PathBuf::from(arg));
            }
            i += 1;
            continue;
        }
        if arg == "--" {
            seen_dashdash = true;
            i += 1;
            continue;
        }
        if arg == "-o" || arg == "--output" {
            i += 1;
            let path = args.get(i).ok_or("--output needs a path".to_string())?;
            output = Some(PathBuf::from(path));
            i += 1;
            continue;
        }
        match arg.as_str() {
            "--parse" => config.parse = true,
            "--typecheck" | "--type-check" => config.type_check = true,
            "--lower" => config.lower = true,
            "--emit-llvm" | "--emit" => config.emit = true,
            "-h" | "--help" => {
                return Ok(Cli {
                    subcommand,
                    config,
                    output,
                    files,
                    program_args,
                    help: true,
                });
            }
            _ if arg.starts_with('-') => return Err(format!("unknown flag {arg}")),
            _ => files.push(PathBuf::from(arg)),
        }
        i += 1;
    }
    Ok(Cli {
        subcommand,
        config,
        output,
        files,
        program_args,
        help: false,
    })
}

const STD_SLICE_SRC: &str = include_str!("../packages/std/src/slice.khaki");
const STD_MEM_SRC: &str = include_str!("../packages/std/src/mem.khaki");
#[cfg(test)]
const ARENA_SRC: &str = include_str!("../packages/arena/src/main.khaki");

fn load_std_into(sources: &mut Vec<String>, map: &mut HashMap<Vec<String>, Module>) {
    for (path, text) in [
        (vec!["std".to_owned(), "slice".to_owned()], STD_SLICE_SRC),
        (vec!["std".to_owned(), "mem".to_owned()], STD_MEM_SRC),
    ] {
        if map.contains_key(&path) {
            continue;
        }
        let file_id = sources.len();
        sources.push(text.to_owned());
        let tokens = scan_program(text).expect("std source scans");
        let parsed = parse_program(text, &tokens, file_id);
        assert!(!parsed.has_errors(), "std source parses");
        map.insert(path, parsed.unwrap());
    }
}

#[derive(Debug)]
enum CheckError {
    Diagnostics(Vec<(String, Span)>),
    Message(String),
}

/// Shared pipeline without filesystem or clang, so unit tests stay light.
/// Returns the LLVM text, or None when a dump flag already printed.
fn check_and_emit(
    modules: &mut HashMap<Vec<String>, Module>,
    config: &Config,
) -> Result<Option<String>, CheckError> {
    if config.parse {
        println!("{modules:#?}");
        return Ok(None);
    }
    let span = Span::new(0, 0, 0);
    for (path, module) in modules.iter_mut() {
        derive_constructors(Path::new(path.clone(), span), module);
    }
    derive_cor_structs(modules);
    let global = type_program(modules).map_err(|errors| {
        CheckError::Diagnostics(
            errors
                .into_iter()
                .map(|e| (e.to_string(), e.span()))
                .collect::<Vec<_>>(),
        )
    })?;
    if config.type_check {
        println!("{modules:#?}");
        return Ok(None);
    }
    let mains = modules
        .values()
        .filter(|m| m.funcs.contains_key("main"))
        .count();
    if mains == 0 {
        return Err(CheckError::Message("no main function found".to_string()));
    }
    if mains > 1 {
        return Err(CheckError::Message(
            "multiple main functions found".to_string(),
        ));
    }
    let mut ir_map: HashMap<_, _> = modules
        .iter()
        .map(|(path, module)| (path.clone(), lower_module(module, &global)))
        .collect();
    decor(&mut ir_map, &global);
    if config.lower {
        println!("{ir_map:#?}");
        return Ok(None);
    }
    let llvm_modules: Vec<_> = ir_map
        .iter()
        .map(|(path, module)| emit_module(path, module))
        .collect();
    let llvm = llvm_modules.join("\n") + "\n" + &emit_prelude();
    if config.emit {
        println!("{llvm}");
        return Ok(None);
    }
    Ok(Some(llvm))
}

fn build_exe(llvm: &str, exe_path: &FsPath, ll_path: &FsPath) -> Result<(), String> {
    for path in [exe_path, ll_path] {
        if let Some(parent) = path.parent()
            && !parent.as_os_str().is_empty()
        {
            fs::create_dir_all(parent).map_err(|e| format!("{}: {e}", parent.display()))?;
        }
    }
    fs::write(ll_path, llvm).map_err(|e| format!("{}: {e}", ll_path.display()))?;
    let output = Command::new("clang")
        .args([
            "-mllvm",
            "-opaque-pointers",
            &ll_path.to_string_lossy(),
            "-o",
            &exe_path.to_string_lossy(),
        ])
        .output()
        .map_err(|e| format!("failed to run clang: {e}"))?;
    if !output.status.success() {
        let stderr = String::from_utf8_lossy(&output.stderr);
        let stdout = String::from_utf8_lossy(&output.stdout);
        return Err(format!("clang failed: {stderr}{stdout}"));
    }
    Ok(())
}

#[cfg(test)]
fn compile_and_run(name: &str, source: &str, config: Config) -> Option<i32> {
    let file_id = 0;
    let tokens = scan_program(source).unwrap();
    let parse_result = parse_program(source, &tokens, file_id);
    if parse_result.has_errors() {
        print_errors(
            &[source.to_owned()],
            parse_diagnostics(file_id, parse_result.errors()),
        );
        return None;
    }
    let module = parse_result.unwrap();
    let mut sources = vec![source.to_owned()];
    let mut module_map = HashMap::from([(vec![], module)]);
    load_std_into(&mut sources, &mut module_map);
    let llvm = match check_and_emit(&mut module_map, &config) {
        Ok(Some(llvm)) => llvm,
        Ok(None) => return None,
        Err(CheckError::Diagnostics(errors)) => {
            print_errors(&sources, errors);
            return None;
        }
        Err(CheckError::Message(message)) => {
            eprintln!("{message}");
            return None;
        }
    };
    let exe_path = PathBuf::from(format!("./target/{name}"));
    let ll_path = PathBuf::from(format!("./target/{name}.ll"));
    build_exe(&llvm, &exe_path, &ll_path).expect("clang failed");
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

type BuildInputs = (Vec<String>, HashMap<Vec<String>, Module>, PathBuf);

fn load_inputs(cli: &Cli, cwd: &FsPath) -> Result<BuildInputs, LoadError> {
    if !cli.files.is_empty() {
        let mut loaded = package::load_files(&cli.files)?;
        load_std_into(&mut loaded.sources, &mut loaded.modules);
        let stem = cli.files[0]
            .file_stem()
            .map(|s| s.to_string_lossy().into_owned())
            .ok_or_else(|| LoadError::Fatal("output needs a file name".to_string()))?;
        let exe = cli.output.clone().unwrap_or_else(|| cwd.join(stem));
        return Ok((loaded.sources, loaded.modules, exe));
    }
    let root = package::find_package_root(cwd).ok_or_else(|| {
        LoadError::Fatal("no files given and no khaki.toml found upwards".to_string())
    })?;
    let mut loaded = package::load_closure(&root)?;
    load_std_into(&mut loaded.sources, &mut loaded.modules);
    let manifest_text =
        fs::read_to_string(root.join("khaki.toml")).map_err(|e| format!("khaki.toml: {e}"))?;
    let manifest = package::parse_manifest(&manifest_text)?;
    let exe = cli
        .output
        .clone()
        .unwrap_or_else(|| root.join("target").join(&manifest.name));
    Ok((loaded.sources, loaded.modules, exe))
}

fn real_main() -> i32 {
    let raw: Vec<String> = env::args().collect();
    let cli = match parse_args(&raw) {
        Ok(cli) => cli,
        Err(error) => {
            eprintln!("{error}\n{}", usage());
            return 2;
        }
    };
    if cli.help {
        println!("{}", usage());
        return 0;
    }
    let cwd = match env::current_dir() {
        Ok(cwd) => cwd,
        Err(error) => {
            eprintln!("cannot read cwd: {error}");
            return 1;
        }
    };
    run_cli(&cli, &cwd)
}

fn run_cli(cli: &Cli, cwd: &FsPath) -> i32 {
    let (sources, mut modules, exe_path) = match load_inputs(cli, cwd) {
        Ok(inputs) => inputs,
        Err(LoadError::Fatal(error)) => {
            eprintln!("{error}");
            return 1;
        }
        Err(LoadError::Parse {
            file,
            sources,
            errors,
        }) => {
            eprintln!("{}:", file.display());
            print_errors(&sources, errors);
            return 1;
        }
    };
    let llvm = match check_and_emit(&mut modules, &cli.config) {
        Ok(Some(llvm)) => llvm,
        Ok(None) => return 0,
        Err(CheckError::Diagnostics(errors)) => {
            print_errors(&sources, errors);
            return 1;
        }
        Err(CheckError::Message(message)) => {
            eprintln!("{message}");
            return 1;
        }
    };
    let is_package = cli.files.is_empty();
    let (exe_path, ll_path) = if cli.subcommand == Subcommand::Run && !is_package {
        let stem = exe_path
            .file_name()
            .map_or_else(|| "khaki-run".into(), |s| s.to_string_lossy().into_owned());
        let temp = env::temp_dir().join(format!("khaki-run-{}-{stem}", std::process::id()));
        let ll = temp.with_extension("ll");
        (temp, ll)
    } else {
        let ll = exe_path.with_extension("ll");
        (exe_path, ll)
    };
    if let Err(error) = build_exe(&llvm, &exe_path, &ll_path) {
        eprintln!("{error}");
        return 1;
    }
    if cli.subcommand == Subcommand::Build {
        return 0;
    }
    match Command::new(&exe_path).args(&cli.program_args).status() {
        Ok(status) => status.code().unwrap_or(1),
        Err(error) => {
            eprintln!("failed to run {}: {error}", exe_path.display());
            1
        }
    }
}

fn main() {
    std::process::exit(real_main());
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
        let mut texts: Vec<String> = Vec::new();
        for (i, (path, source)) in sources.iter().enumerate() {
            let tokens = scan_program(source).unwrap();
            let module = parse_program(source, &tokens, i).unwrap();
            module_map.insert(path.clone(), module);
            texts.push(source.to_string());
        }
        crate::load_std_into(&mut texts, &mut module_map);
        let llvm = crate::check_and_emit(&mut module_map, &crate::Config::default()).ok()??;
        let exe_path = PathBuf::from(format!("./target/{name}"));
        let ll_path = PathBuf::from(format!("./target/{name}.ll"));
        crate::build_exe(&llvm, &exe_path, &ll_path).expect("clang failed");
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
    fn cli_parses_build_files_and_output() {
        let args = vec![
            "khaki".to_string(),
            "build".to_string(),
            "-o".to_string(),
            "out".to_string(),
            "main.khaki".to_string(),
        ];
        let cli = crate::parse_args(&args).unwrap();
        assert!(matches!(cli.subcommand, crate::Subcommand::Build));
        assert_eq!(cli.output, Some(PathBuf::from("out")));
        assert_eq!(cli.files, vec![PathBuf::from("main.khaki")]);
    }

    #[test]
    fn cli_run_splits_program_args() {
        let args = vec![
            "khaki".to_string(),
            "run".to_string(),
            "main.khaki".to_string(),
            "--".to_string(),
            "hello".to_string(),
        ];
        let cli = crate::parse_args(&args).unwrap();
        assert!(matches!(cli.subcommand, crate::Subcommand::Run));
        assert_eq!(cli.files, vec![PathBuf::from("main.khaki")]);
        assert_eq!(cli.program_args, vec!["hello".to_string()]);
    }

    #[test]
    fn cli_rejects_unknown_flag() {
        let args = vec![
            "khaki".to_string(),
            "build".to_string(),
            "--nope".to_string(),
        ];
        assert!(crate::parse_args(&args).is_err());
    }

    #[test]
    fn cli_run_temp_main() {
        let dir = std::env::temp_dir().join(format!("khaki-cli-test-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).unwrap();
        let main = dir.join("main.khaki");
        std::fs::write(
            &main,
            "use std::mem::size_of; func main(): U64 = { let x: I32 = 0; size_of(x) }",
        )
        .unwrap();
        let args = vec![
            "khaki".to_string(),
            "run".to_string(),
            main.display().to_string(),
        ];
        let cli = crate::parse_args(&args).unwrap();
        assert_eq!(crate::run_cli(&cli, &dir), 4);
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn pipeline_builds_llvm_without_clang() {
        let mut sources = vec!["func main(): I32 = 3".to_string()];
        let tokens = scan_program(&sources[0]).unwrap();
        let module = parse_program(&sources[0], &tokens, 0).unwrap();
        let mut modules = HashMap::from([(vec![], module)]);
        crate::load_std_into(&mut sources, &mut modules);
        let llvm = crate::check_and_emit(&mut modules, &crate::Config::default())
            .unwrap()
            .unwrap();
        assert!(llvm.contains("define i32 @main()"));
    }

    #[test]
    fn pipeline_rejects_second_main() {
        let mut sources = Vec::new();
        let mut modules = HashMap::new();
        for (path, text) in [
            (vec!["a".to_string()], "func main(): I32 = 1"),
            (vec!["b".to_string()], "func main(): I32 = 2"),
        ] {
            let id = sources.len();
            sources.push(text.to_string());
            let tokens = scan_program(text).unwrap();
            modules.insert(path, parse_program(text, &tokens, id).unwrap());
        }
        crate::load_std_into(&mut sources, &mut modules);
        assert!(matches!(
            crate::check_and_emit(&mut modules, &crate::Config::default()),
            Err(crate::CheckError::Message(_))
        ));
    }

    #[test]
    fn pipeline_parse_dump_prints_and_skips_emit() {
        let tokens = scan_program("func main(): I32 = 3").unwrap();
        let sources = vec!["func main(): I32 = 3".to_string()];
        let mut modules =
            HashMap::from([(vec![], parse_program(&sources[0], &tokens, 0).unwrap())]);
        let config = crate::Config {
            parse: true,
            ..Default::default()
        };
        assert!(
            crate::check_and_emit(&mut modules, &config)
                .unwrap()
                .is_none()
        );
        let _ = sources;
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
    fn early_return() {
        assert_eq!(
            compile_and_run(
                "early_return",
                r#"
                func early(x: I32): I32 = {
                    if x == 0 { return 1 } else {};
                    x + 1
                }
                func main(): I32 = early(0) + early(5)
            "#,
                Config::default()
            ),
            7
        )
    }

    #[test]
    fn if_without_else() {
        assert_eq!(
            compile_and_run(
                "if_without_else",
                r#"func main(): I32 = {
                let x = 0;
                if True { set x = 3 };
                if False { set x = 5 };
                x
            }"#,
                Config::default()
            ),
            3
        )
    }

    #[test]
    fn then_without_else() {
        assert_eq!(
            compile_and_run(
                "then_without_else",
                r#"
                func set3(x: I32*): Unit = { set x* = 3 }
                func main(): I32 = {
                    let x = 0;
                    if True then set3(x&);
                    x
                }
            "#,
                Config::default()
            ),
            3
        )
    }

    #[test]
    fn else_if_chain() {
        assert_eq!(
            compile_and_run(
                "else_if_chain",
                r#"func main(): I32 = {
                let x = 2;
                if x == 1 { 10 } else if x == 2 { 20 } else { 30 }
            }"#,
                Config::default()
            ),
            20
        )
    }

    #[test]
    fn else_if_no_else() {
        assert_eq!(
            compile_and_run(
                "else_if_no_else",
                r#"func main(): I32 = {
                let x = 0;
                if False { set x = 1 } else if True { set x = 2 };
                x
            }"#,
                Config::default()
            ),
            2
        )
    }

    #[test]
    fn remainder_mixed_signs() {
        assert_eq!(
            compile_and_run(
                "remainder_mixed",
                r#"
                use std::mem::transmute;
                func main(): I64 = {
                    let unsigned: U64 = 17 % 5;
                    let signed: I64 = (0 - 17) % 5;
                    transmute(unsigned) - signed
                }
            "#,
                Config::default()
            ),
            4
        )
    }

    #[test]
    fn signed_shift_right() {
        assert_eq!(
            compile_and_run(
                "signed_shift_right",
                r#"
                func main(): I32 = {
                    let x = -8 >> 1;
                    if x == -4 { 1 } else { 0 }
                }
            "#,
                Config::default()
            ),
            1
        )
    }

    #[test]
    fn bool_equality() {
        assert_eq!(
            compile_and_run(
                "bool_equality",
                r#"
                func main(): I32 = {
                    if (True == True) != (True == False) { 1 } else { 0 }
                }
            "#,
                Config::default()
            ),
            1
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
    fn short_circuit_logic() {
        assert_eq!(
            compile_and_run(
                "short_circuit",
                r#"
                func main(): I32 = {
                    let and_hit = 0;
                    let or_hit = 0;
                    let a = False && { set and_hit = 1; True };
                    let b = True || { set or_hit = 1; True };
                    let c = True && { set and_hit = and_hit + 10; True };
                    let d = False || { set or_hit = or_hit + 10; True };
                    if a {
                        1000
                    } else {
                        if !b {
                            2000
                        } else {
                            if !c {
                                3000
                            } else {
                                if !d {
                                    4000
                                } else {
                                    and_hit + or_hit
                                }
                            }
                        }
                    }
                }
            "#,
                Config::default()
            ),
            20
        )
    }

    #[test]
    fn unary_minus() {
        assert_eq!(
            compile_and_run(
                "unary_minus",
                r#"
                func main(): I32 = {
                    let x = 5;
                    let neg_x = -x;
                    let neg_sum = -(x + 2);
                    neg_x + neg_sum + 19
                }
            "#,
                Config::default()
            ),
            7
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
    fn int_type_names() {
        assert_eq!(
            compile_and_run(
                "int_type_names",
                r#"
                use std::mem::size_of;
                func main(): U64 = {
                    let a: U8 = 3;
                    let b: U16 = 4;
                    let c: U32 = 5;
                    let d: Usize = 6;
                    let e: Isize = 7;
                    size_of(a) + size_of(b) + size_of(c) + size_of(d) + size_of(e)
                }
                "#,
                Config::default()
            ),
            23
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
                use std::slice::Slice;
                use std::mem::ptr_cast;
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
                use std::mem::size_of;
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
                use std::slice::Slice;
                use std::mem::size_of;
                use std::mem::ptr_cast;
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
    fn arena_package() {
        assert_eq!(
            compile_and_run_modules(
                "arena_pkg",
                vec![
                    (vec!["arena".to_owned()], crate::ARENA_SRC),
                    (
                        vec![],
                        r#"
                        use arena::Arena;
                        use arena::fits;
                        use arena::alloc;
                        struct Pair[a, b] {
                            left: a
                            right: b
                        }
                        func main(): I32 = {
                            let a = Arena([16] {}, 0);
                            let p: Pair[I32, I8] = Pair(3, 4);
                            let first = fits(a&, p);
                            let ptrs = Pair(alloc(a&, p), alloc(a&, 7));
                            let sum = ptrs.left*.left + ptrs.right*;
                            if first {
                                if fits(a&, p) {
                                    0 - 1
                                } else {
                                    sum
                                }
                            } else {
                                0 - 2
                            }
                        }
                        "#,
                    ),
                ],
            )
            .unwrap(),
            10
        )
    }

    #[test]
    fn arena_package_loads_as_dep() {
        let dir = std::env::temp_dir().join(format!("khaki-arena-dep-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(dir.join("src")).unwrap();
        let arena = std::fs::canonicalize("packages/arena").unwrap();
        std::fs::write(
            dir.join("khaki.toml"),
            format!(
                "name = \"myapp\"\n[deps]\narena = \"{}\"\n",
                arena.display()
            ),
        )
        .unwrap();
        std::fs::write(
            dir.join("src/main.khaki"),
            "use arena::Arena; use arena::alloc; func main(): I32 = { let a = Arena([8] {}, 0); let p = alloc(a&, 40); p* + 2 }",
        )
        .unwrap();
        let mut loaded = package::load_closure(&dir).unwrap();
        assert!(loaded.modules.contains_key(&vec!["arena".to_owned()]));
        crate::load_std_into(&mut loaded.sources, &mut loaded.modules);
        let llvm = crate::check_and_emit(&mut loaded.modules, &crate::Config::default())
            .unwrap()
            .unwrap();
        let exe_path = PathBuf::from("./target/arena_dep");
        let ll_path = PathBuf::from("./target/arena_dep.ll");
        crate::build_exe(&llvm, &exe_path, &ll_path).expect("clang failed");
        let output = Command::new(&exe_path).output().expect("Failed to run exe");
        assert_eq!(output.status.code(), Some(42));
        let _ = std::fs::remove_dir_all(&dir);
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
    fn tuple_arity_mismatch() {
        assert!(
            crate::compile_and_run(
                "tuple_arity",
                r#"
                func main(): I32 = {
                    let p: (I32, Bool) = (1, True, 2);
                    0
                }
                "#,
                Config::default()
            )
            .is_none()
        )
    }

    #[test]
    fn tuple_elem_mismatch() {
        assert!(
            crate::compile_and_run(
                "tuple_elem",
                r#"
                func main(): I32 = {
                    let p: (I32, Bool) = (1, 2);
                    0
                }
                "#,
                Config::default()
            )
            .is_none()
        )
    }

    #[test]
    fn tuple_bad_index() {
        for (name, source) in [
            ("tuple_oob", "func main(): I32 = { let p = (1, True); p.2 }"),
            (
                "tuple_named",
                "func main(): I32 = { let p = (1, True); p.foo }",
            ),
        ] {
            assert!(crate::compile_and_run(name, source, Config::default()).is_none())
        }
    }

    #[test]
    fn tuple_basic() {
        assert_eq!(
            compile_and_run(
                "tuple_basic",
                r#"
                func main(): I32 = {
                    let p = (3, 4);
                    p.0 + p.1
                }
                "#,
                Config::default()
            ),
            7
        )
    }

    #[test]
    fn tuple_padding() {
        assert_eq!(
            compile_and_run(
                "tuple_padded_read",
                r#"
                func main(): I32 = {
                    let p: (I8, I32) = (1, 2);
                    p.1
                }
                "#,
                Config::default()
            ),
            2
        );
        assert_eq!(
            compile_and_run(
                "tuple_padded_size",
                r#"
                use std::mem::size_of;
                func main(): U64 = {
                    let p: (I8, I32) = (1, 2);
                    size_of(p)
                }
                "#,
                Config::default()
            ),
            8
        )
    }

    #[test]
    fn tuple_nested() {
        assert_eq!(
            compile_and_run(
                "tuple_nested",
                r#"
                func main(): I32 = {
                    let p = (1, (2, 3));
                    p.0 + p.1.0 + p.1.1
                }
                "#,
                Config::default()
            ),
            6
        )
    }

    #[test]
    fn tuple_set() {
        assert_eq!(
            compile_and_run(
                "tuple_set",
                r#"
                func main(): I32 = {
                    let p = (1, 2);
                    set p.0 = 5;
                    p.0 + p.1
                }
                "#,
                Config::default()
            ),
            7
        )
    }

    #[test]
    fn tuple_generic() {
        assert_eq!(
            compile_and_run(
                "tuple_generic",
                r#"
                func mkpair[a, b](x: a, y: b): (a, b) = (x, y)
                func main(): I32 = {
                    let p = mkpair(3, 4);
                    p.0 + p.1
                }
                "#,
                Config::default()
            ),
            7
        )
    }

    #[test]
    fn tuple_destructure() {
        assert_eq!(
            compile_and_run(
                "tuple_destructure",
                r#"
                func main(): I32 = {
                    let (a, b) = (3, 4);
                    a + b
                }
                "#,
                Config::default()
            ),
            7
        )
    }

    #[test]
    fn struct_destructure() {
        assert_eq!(
            compile_and_run(
                "struct_destructure",
                r#"
                struct Pair {
                    x: I32
                    y: I32
                }
                func main(): I32 = {
                    let Pair(a, b) = Pair(3, 4);
                    a + b
                }
                "#,
                Config::default()
            ),
            7
        )
    }

    #[test]
    fn nested_destructure() {
        assert_eq!(
            compile_and_run(
                "nested_destructure",
                r#"
                struct Pair {
                    x: I32
                    y: I32
                }
                func main(): I32 = {
                    let (a, Pair(b, c)) = (1, Pair(2, 3));
                    a + b + c
                }
                "#,
                Config::default()
            ),
            6
        )
    }

    #[test]
    fn destructure_underscore_rest() {
        assert_eq!(
            compile_and_run(
                "destructure_underscore",
                r#"
                func main(): I32 = {
                    let (a, _) = (3, 4);
                    a
                }
                "#,
                Config::default()
            ),
            3
        );
        assert_eq!(
            compile_and_run(
                "destructure_rest",
                r#"
                struct Triple {
                    x: I32
                    y: I32
                    z: I32
                }
                func main(): I32 = {
                    let (a, ..) = (1, 2, 3);
                    let Triple(b, ..) = Triple(4, 5, 6);
                    a + b
                }
                "#,
                Config::default()
            ),
            5
        )
    }

    #[test]
    fn destructure_annotated() {
        assert_eq!(
            compile_and_run(
                "destructure_annotated",
                r#"
                func main(): I32 = {
                    let (a, b): (I32, I32) = (3, 4);
                    a + b
                }
                "#,
                Config::default()
            ),
            7
        )
    }

    #[test]
    fn destructure_rejects_bad() {
        for (name, source) in [
            (
                "destructure_arity",
                "func main(): I32 = { let (a, b) = (1, 2, 3); 0 }",
            ),
            (
                "destructure_dup",
                "func main(): I32 = { let (a, a) = (1, 2); 0 }",
            ),
            (
                "destructure_mismatch",
                "struct Pair { x: I32 y: I32 } func main(): I32 = { let Pair(a, b) = (1, 2); 0 }",
            ),
        ] {
            assert!(crate::compile_and_run(name, source, Config::default()).is_none())
        }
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
                "use std::mem::size_of; func main(): U64 = size_of([5] {})",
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
                use std::mem::size_of;
                use std::mem::ptr_cast;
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
    fn builtin_rejects_body_and_cor() {
        assert!(
            compile_and_run_modules(
                "builtin_body",
                vec![(vec![], "builtin func f(): I32 = 3\nfunc main(): I32 = 0")],
            )
            .is_none()
        );
        assert!(
            compile_and_run_modules(
                "builtin_cor",
                vec![(vec![], "builtin cor f(): I32\nfunc main(): I32 = 0")],
            )
            .is_none()
        );
    }

    #[test]
    fn std_contents() {
        let mut texts = Vec::new();
        let mut map = std::collections::HashMap::new();
        crate::load_std_into(&mut texts, &mut map);
        assert!(map[&vec!["std".to_owned(), "slice".to_owned()]].structs["Slice"].is_pub);
        let mem = &map[&vec!["std".to_owned(), "mem".to_owned()]];
        assert!(mem.structs["Witness"].is_pub);
        assert!(mem.funcs["transmute"].is_builtin);
        assert!(mem.funcs["witness_of"].is_builtin);
        assert!(!mem.funcs["size_of"].is_builtin);
        assert!(!mem.funcs["ptr_cast"].is_builtin);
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
    fn never_forwards() {
        assert_eq!(
            compile_and_run(
                "never_forward",
                r#"
                func ident_never(x: Never): Never = x
                func main(): I32 = 3
            "#,
                Config::default()
            ),
            3
        )
    }

    #[test]
    fn never_in_struct() {
        assert_eq!(
            compile_and_run(
                "never_struct",
                r#"
                struct Box[t] { inner: t }
                func unbox_never(b: Box[Never]): Box[Never] = b
                func main(): I32 = 5
            "#,
                Config::default()
            ),
            5
        )
    }

    #[test]
    fn never_rejects_bool() {
        assert!(
            crate::compile_and_run(
                "never_mismatch",
                r#"
                func ident_never(x: Never): Never = x
                func main(): I32 = {
                    let y = ident_never(True);
                    0
                }
                "#,
                Config::default()
            )
            .is_none()
        )
    }

    #[test]
    fn never_rejects_annotation() {
        assert!(
            crate::compile_and_run(
                "never_annot",
                "func main(): I32 = { let x: Never = True; 0 }",
                Config::default()
            )
            .is_none()
        )
    }

    fn typecheck_source(source: &str) -> Result<(), Vec<String>> {
        let tokens = scan_program(source).unwrap();
        let parse = parse_program(source, &tokens, 0);
        if parse.has_errors() {
            return Err(vec!["parse error".to_owned()]);
        }
        let mut modules = HashMap::from([(vec![], parse.unwrap())]);
        let span = Span::new(0, 0, 0);
        for (path, module) in modules.iter_mut() {
            crate::derive_constructors(Path::new(path.clone(), span), module);
        }
        crate::derive_cor_structs(&mut modules);
        match crate::typing::type_program(&mut modules) {
            Ok(_) => Ok(()),
            Err(errors) => Err(errors.into_iter().map(|e| e.to_string()).collect()),
        }
    }

    #[test]
    fn enum_ctor_checks_payload() {
        assert!(
            typecheck_source(
                "enum Opt[t] { None, Some(t) } func main(): I32 = { let x = Opt::Some(3); 0 }"
            )
            .is_ok()
        );
        assert!(
            typecheck_source(
                "enum Opt[t] { None, Some(t) } func main(): I32 = { let x = Opt::Some(True, 3); 0 }"
            )
            .is_err()
        );
    }

    #[test]
    fn enum_match_binds_payload() {
        assert!(
            typecheck_source(
                "enum Opt[t] { None, Some(t) } func main(): I32 = match Opt::Some(3) { Opt::None => 0, Opt::Some(v) => v }"
            )
            .is_ok()
        );
        assert!(
            typecheck_source(
                "enum Opt[t] { None, Some(t) } func main(): I32 = match Opt::Some(3) { Opt::Some(v) => v, Opt::Some(w) => w }"
            )
            .is_err()
        );
    }

    #[test]
    fn enum_let_single_habitable() {
        assert!(
            typecheck_source(
                "enum Single { Only(I32) } func main(): I32 = { let Single::Only(v) = Single::Only(3); v }"
            )
            .is_ok()
        );
        assert!(
            typecheck_source(
                "enum Two { A, B(I32) } func main(): I32 = { let Two::B(v) = Two::B(3); v }"
            )
            .is_err()
        );
    }

    #[test]
    fn enum_unit_match() {
        assert_eq!(
            compile_and_run(
                "enum_unit",
                r#"
                enum E { A, B }
                func main(): I32 = match E::A() { E::A => 1, E::B => 2 }
            "#,
                Config::default()
            ),
            1
        );
    }

    #[test]
    fn enum_payload_match() {
        assert_eq!(
            compile_and_run(
                "enum_payload",
                r#"
                enum E { A, B(I32, Bool) }
                func main(): I32 = match E::B(3, True) { E::A => 0, E::B(x, y) => { if y { x + 1 } else { 0 } } }
            "#,
                Config::default()
            ),
            4
        );
    }

    #[test]
    fn enum_generic_match() {
        assert_eq!(
            compile_and_run(
                "enum_generic",
                r#"
                enum Opt[t] { None, Some(t) }
                func main(): I32 = match Opt::Some(3) { Opt::None => 0, Opt::Some(v) => v }
            "#,
                Config::default()
            ),
            3
        );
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

    #[test]
    fn local_struct_shadows_import() {
        assert_eq!(
            compile_and_run_modules(
                "local_shadow_struct",
                vec![(
                    vec![],
                    "use std::slice::Slice; struct Slice { x: I32 } func main(): I32 = Slice(3).x",
                ),],
            )
            .unwrap(),
            3
        )
    }

    #[test]
    fn local_func_shadows_import() {
        assert_eq!(
            compile_and_run(
                "local_shadow_func",
                r#"
                use std::mem::size_of;
                func size_of(x: I32): I32 = x + 1
                func main(): I32 = size_of(3)
            "#,
                Config::default()
            ),
            4
        )
    }

    #[test]
    fn array_sugar_needs_no_slice_import() {
        assert_eq!(
            compile_and_run(
                "array_no_import",
                "func main(): I32 = { let x = [] { 7, 8 }; x[1] }",
                Config::default()
            ),
            8
        )
    }

    #[test]
    fn bare_slice_param_needs_import() {
        assert!(
            crate::compile_and_run(
                "bare_slice_param",
                "func get(x: Slice[I32]): I32 = x[0] func main(): I32 = 0",
                Config::default()
            )
            .is_none()
        )
    }
}
