//! Compiles the engine in `engine/` (a copy made by `bindings/vendor.py`), or links the library that `BARTMACHINE_LIBRARY` names.

use std::env;
use std::fs;
use std::path::{Path, PathBuf};
use std::process::Stdio;

fn main() {
    println!("cargo:rerun-if-env-changed=BARTMACHINE_LIBRARY");
    println!("cargo:rerun-if-changed=build.rs");
    println!("cargo:rerun-if-changed=engine");
    if env::var_os("DOCS_RS").is_some() {
        return; // only the documentation is built there
    }
    match env::var_os("BARTMACHINE_LIBRARY").filter(|path| !path.is_empty()) {
        Some(path) => link_library(Path::new(&path)),
        None => compile(),
    }
}

/// The program must find the library again when it runs: install it where the system looks, or set `LD_LIBRARY_PATH`.
fn link_library(path: &Path) {
    let path = path.canonicalize().unwrap_or_else(|e| panic!("BARTMACHINE_LIBRARY={}: {e}", path.display()));
    let stem = path.file_name().and_then(|n| n.to_str()).expect("BARTMACHINE_LIBRARY is not the path of a library");
    let stem = stem.split('.').next().unwrap();
    let msvc = env::var("CARGO_CFG_TARGET_ENV").as_deref() == Ok("msvc");
    let name = if msvc { stem } else { stem.strip_prefix("lib").unwrap_or(stem) };
    println!("cargo:rerun-if-changed={}", path.display());
    println!("cargo:rustc-link-search=native={}", path.parent().unwrap().display());
    println!("cargo:rustc-link-lib=dylib={name}");
}

fn compile() {
    let engine = PathBuf::from(env::var_os("CARGO_MANIFEST_DIR").unwrap()).join("engine");
    let version = fs::read_to_string(engine.join("VERSION")).unwrap_or_else(|_| {
        panic!(
            "the C++ sources of the engine are missing. In a checkout of the repository, run\n    \
             python3 bindings/vendor.py rust/bartmachine-sys/engine\nor set BARTMACHINE_LIBRARY to the path of a compiled library"
        )
    });
    let mut sources: Vec<PathBuf> = fs::read_dir(engine.join("src"))
        .expect("engine/src")
        .map(|entry| entry.expect("engine/src").path())
        .filter(|path| path.extension().is_some_and(|e| e == "cpp"))
        .collect();
    sources.extend(fs::read_dir(engine.join("cpp")).expect("engine/cpp").map(|entry| entry.expect("engine/cpp").path()).filter(|path| path.extension().is_some_and(|e| e == "cpp")));
    sources.sort();

    let mut build = cc::Build::new();
    build
        .cpp(true)
        .std("c++17")
        // also in debug builds of the program: without optimization the sampler is tens of times slower
        .opt_level(3)
        .debug(false)
        .warnings(false)
        .extra_warnings(false)
        .define("NDEBUG", None)
        .define("BART_VERSION", Some(format!("\"{}\"", version.trim()).as_str()))
        .include(engine.join("src"))
        .include(engine.join("cpp"))
        .include(engine.join("c"))
        .include(engine.join("include"))
        .files(sources)
        .file(engine.join("c/bart_c.cpp"))
        .flag_if_supported("-fvisibility=hidden")
        .flag_if_supported("-Wno-ignored-attributes")
        .flag_if_supported("/bigobj");
    let openmp = env::var_os("CARGO_FEATURE_OPENMP").and_then(|_| openmp(&build));
    if let Some(openmp) = &openmp {
        for flag in openmp.compile {
            build.flag(flag);
        }
    } else if env::var_os("CARGO_FEATURE_OPENMP").is_some() {
        println!("cargo:warning=the C++ compiler has no OpenMP: bartmachine will use one thread, whatever num_threads says");
    }
    build.compile("bart");
    // after the engine, which needs it
    for line in openmp.iter().flat_map(|o| &o.link) {
        println!("cargo:{line}");
    }
}

struct OpenMp {
    compile: &'static [&'static str],
    link: Vec<String>,
}

/// How to compile and link with OpenMP, found by building a program that uses it
fn openmp(build: &cc::Build) -> Option<OpenMp> {
    let compiler = build.get_compiler();
    if compiler.is_like_msvc() {
        return Some(OpenMp { compile: &["/openmp"], link: vec![] });
    }
    let dir = PathBuf::from(env::var_os("OUT_DIR").unwrap());
    let source = dir.join("openmp.cpp");
    fs::write(&source, "int main() {\n  int s = 0;\n#pragma omp parallel for reduction(+ : s)\n  for (int i = 0; i < 9; i++) s += i;\n  return s != 36;\n}\n").ok()?;
    let works = |flags: &[&str], link: &[String]| {
        let mut command = compiler.to_command();
        command.args(flags).arg(&source).arg("-o").arg(dir.join("openmp_program")).args(link);
        command.stdout(Stdio::null()).stderr(Stdio::null()).status().is_ok_and(|s| s.success())
    };
    const USUAL: &[&str] = &["-fopenmp"];
    if works(USUAL, &[]) {
        let name = if compiler.is_like_clang() { "omp" } else { "gomp" };
        let mut link = Vec::new();
        // Rust may link with another compiler, which does not know where this one keeps the library
        let file = compiler.to_command().arg(format!("-print-file-name=lib{name}.so")).output().ok();
        if let Some(file) = file.and_then(|f| String::from_utf8(f.stdout).ok()) {
            if let Some(parent) = Path::new(file.trim()).parent().filter(|p| p.is_absolute()) {
                link.push(format!("rustc-link-search=native={}", parent.display()));
            }
        }
        link.push(format!("rustc-link-lib={name}"));
        return Some(OpenMp { compile: USUAL, link });
    }
    // Apple's clang, with the library of Homebrew
    const APPLE: &[&str] = &["-Xpreprocessor", "-fopenmp"];
    for lib in ["/opt/homebrew/opt/libomp/lib", "/usr/local/opt/libomp/lib"] {
        if Path::new(lib).exists() && works(APPLE, &[format!("-L{lib}"), "-lomp".into()]) {
            return Some(OpenMp { compile: APPLE, link: vec![format!("rustc-link-search=native={lib}"), "rustc-link-lib=omp".into()] });
        }
    }
    None
}
