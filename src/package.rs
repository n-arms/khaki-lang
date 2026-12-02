use std::{
    collections::{HashMap, HashSet, VecDeque},
    fs,
    path::{Path as FsPath, PathBuf},
};

use crate::{
    ast::Module,
    parser::{parse_program, scan_program},
};

// Wired in std PR via a CLI entry point.
#[allow(dead_code)]
pub struct Manifest {
    pub name: String,
    pub deps: Vec<(String, PathBuf)>,
}

#[allow(dead_code)]
fn get_string(value: &str) -> Option<String> {
    let value = value.trim();
    if value.len() >= 2 && value.starts_with('"') && value.ends_with('"') {
        Some(value[1..value.len() - 1].to_owned())
    } else {
        None
    }
}

#[allow(dead_code)]
pub fn parse_manifest(text: &str) -> Result<Manifest, String> {
    let mut name: Option<String> = None;
    let mut deps = Vec::new();
    let mut in_deps = false;
    for (i, line) in text.lines().enumerate() {
        let line = line.trim();
        if line.is_empty() || line.starts_with('#') {
            continue;
        }
        if line == "[deps]" {
            in_deps = true;
            continue;
        }
        if line.starts_with('[') {
            return Err(format!("line {}: unknown section {line}", i + 1));
        }
        let (key, value) = line
            .split_once('=')
            .ok_or_else(|| format!("line {}: expected key = value", i + 1))?;
        if in_deps {
            let path = get_string(value.trim())
                .ok_or_else(|| format!("line {}: expected quoted path", i + 1))?;
            deps.push((key.trim().to_owned(), PathBuf::from(path)));
        } else if key.trim() == "name" {
            name = Some(
                get_string(value.trim())
                    .ok_or_else(|| format!("line {}: expected quoted name", i + 1))?,
            );
        } else {
            return Err(format!("line {}: unknown key {}", i + 1, key.trim()));
        }
    }
    Ok(Manifest {
        name: name.ok_or_else(|| "missing package name".to_owned())?,
        deps,
    })
}

#[allow(dead_code)]
fn walk_khaki(dir: &FsPath, out: &mut Vec<PathBuf>) -> std::io::Result<()> {
    for entry in fs::read_dir(dir)? {
        let entry = entry?;
        let path = entry.path();
        if path.is_dir() {
            walk_khaki(&path, out)?;
        } else if path.extension().is_some_and(|e| e == "khaki") {
            out.push(path);
        }
    }
    Ok(())
}

#[allow(dead_code)]
fn module_path(pkg: &str, src_root: &FsPath, file: &FsPath) -> Result<Vec<String>, String> {
    let rel = file
        .strip_prefix(src_root)
        .map_err(|_| format!("{} outside src", file.display()))?;
    let mut parts: Vec<String> = rel
        .components()
        .map(|c| c.as_os_str().to_string_lossy().into_owned())
        .collect();
    let last = parts.pop().ok_or_else(|| "empty file name".to_owned())?;
    let stem = last
        .strip_suffix(".khaki")
        .ok_or_else(|| format!("{last} is not a khaki file"))?;
    if stem == "main" && parts.is_empty() {
        return Ok(vec![pkg.to_owned()]);
    }
    if stem != "main" {
        parts.push(stem.to_owned());
    }
    let mut path = vec![pkg.to_owned()];
    path.extend(parts);
    Ok(path)
}

// Wired in std PR via a CLI entry point.
#[allow(dead_code)]
pub struct Loaded {
    pub sources: Vec<String>,
    pub modules: HashMap<Vec<String>, Module>,
}

#[allow(dead_code)]
pub fn load_closure(root: &FsPath) -> Result<Loaded, String> {
    let mut queue = VecDeque::from([root.to_owned()]);
    let mut seen: HashSet<PathBuf> = HashSet::new();
    let mut sources = Vec::new();
    let mut modules: HashMap<Vec<String>, (Module, usize)> = HashMap::new();
    while let Some(dir) = queue.pop_front() {
        let canonical = fs::canonicalize(&dir).map_err(|e| format!("{}: {e}", dir.display()))?;
        if !seen.insert(canonical.clone()) {
            continue;
        }
        let manifest_text = fs::read_to_string(canonical.join("khaki.toml"))
            .map_err(|e| format!("{}/khaki.toml: {e}", canonical.display()))?;
        let manifest = parse_manifest(&manifest_text).map_err(|e| format!("khaki.toml: {e}"))?;
        for (_, dep) in &manifest.deps {
            queue.push_back(canonical.join(dep));
        }
        let src_root = canonical.join("src");
        if !src_root.is_dir() {
            continue;
        }
        let mut files = Vec::new();
        walk_khaki(&src_root, &mut files).map_err(|e| e.to_string())?;
        files.sort();
        for file in files {
            let path = module_path(&manifest.name, &src_root, &file)
                .map_err(|e| format!("{}: {e}", file.display()))?;
            if modules.contains_key(&path) {
                return Err(format!("duplicate module {}", path.join("::")));
            }
            let text = fs::read_to_string(&file).map_err(|e| format!("{}: {e}", file.display()))?;
            let tokens =
                scan_program(&text).map_err(|_| format!("{}: bad token", file.display()))?;
            let parsed = parse_program(&text, &tokens, sources.len());
            if parsed.has_errors() {
                return Err(format!("{}: parse error", file.display()));
            }
            let module = parsed.unwrap();
            sources.push(text);
            modules.insert(path, (module, sources.len() - 1));
            let _ = &sources;
        }
    }
    Ok(Loaded {
        sources,
        modules: modules
            .into_iter()
            .map(|(path, (module, _))| (path, module))
            .collect(),
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::fs;

    fn pkg_dir(name: &str) -> PathBuf {
        PathBuf::from(format!("./target/pkgtest-{name}"))
    }

    fn write_pkg(name: &str, manifest: &str, files: Vec<(&str, &str)>) {
        let dir = pkg_dir(name);
        let _ = fs::remove_dir_all(&dir);
        fs::create_dir_all(dir.join("src")).unwrap();
        fs::write(dir.join("khaki.toml"), manifest).unwrap();
        for (rel, text) in files {
            let path = dir.join(rel);
            fs::create_dir_all(path.parent().unwrap()).unwrap();
            fs::write(path, text).unwrap();
        }
    }

    #[test]
    fn manifest_round_trip() {
        let m = parse_manifest("name = \"myapp\"\n[deps]\nstd = \"../std\"\n").unwrap();
        assert_eq!(m.name, "myapp");
        assert_eq!(m.deps, vec![("std".into(), PathBuf::from("../std"))]);
    }

    #[test]
    fn manifest_missing_name() {
        assert!(parse_manifest("[deps]\n").is_err());
    }

    #[test]
    fn loads_single_package() {
        write_pkg(
            "single",
            "name = \"myapp\"\n",
            vec![
                (
                    "src/main.khaki",
                    "use myapp::foo; func main(): I32 = foo(1)",
                ),
                ("src/foo.khaki", "pub func foo(x: I32): I32 = x"),
            ],
        );
        let loaded = load_closure(&pkg_dir("single")).unwrap();
        assert!(loaded.modules.contains_key(&vec!["myapp".to_owned()]));
        assert!(
            loaded
                .modules
                .contains_key(&vec!["myapp".into(), "foo".into()])
        );
        assert_eq!(loaded.sources.len(), 2);
    }

    #[test]
    fn loads_dep_closure() {
        write_pkg(
            "dep-lib",
            "name = \"mylib\"\n",
            vec![("src/main.khaki", "pub func helper(x: I32): I32 = x")],
        );
        let lib = std::fs::canonicalize(pkg_dir("dep-lib")).unwrap();
        let manifest = format!("name = \"myapp\"\n[deps]\nmylib = \"{}\"\n", lib.display());
        write_pkg(
            "dep-app",
            &manifest,
            vec![("src/main.khaki", "func main(): I32 = 0")],
        );
        let loaded = load_closure(&pkg_dir("dep-app")).unwrap();
        assert!(loaded.modules.contains_key(&vec!["myapp".to_owned()]));
        assert!(loaded.modules.contains_key(&vec!["mylib".to_owned()]));
    }

    #[test]
    fn rejects_duplicate_module() {
        write_pkg(
            "dup-a",
            "name = \"pkg\"\n",
            vec![("src/main.khaki", "func main(): I32 = 0")],
        );
        write_pkg(
            "dup-b",
            "name = \"pkg\"\n",
            vec![("src/main.khaki", "func main(): I32 = 1")],
        );
        let b_abs = std::fs::canonicalize(pkg_dir("dup-b")).unwrap();
        // app root collides with dep root, both named app
        let app_manifest = format!("name = \"app\"\n[deps]\nother = \"{}\"\n", b_abs.display());
        write_pkg(
            "dup-app",
            &app_manifest,
            vec![("src/main.khaki", "func main(): I32 = 0")],
        );
        let dep_manifest = "name = \"app\"\n";
        fs::write(b_abs.join("khaki.toml"), dep_manifest).unwrap();
        assert!(load_closure(&pkg_dir("dup-app")).is_err());
    }
}
