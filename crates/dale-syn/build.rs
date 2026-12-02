use std::{env, fmt::Write, fs, path::PathBuf};

fn main() {
    // Declaring files to watch turns off Cargo's default of rerunning on any change in the
    // package, so the grammar is declared too.
    println!("cargo::rerun-if-changed=build.rs");
    println!("cargo::rerun-if-changed=src/dl_theory.lalrpop");
    lalrpop::process_src().unwrap();
    std_library();
}

/// Writes `$OUT_DIR/std_theories.rs`: the `StdTheory` of every `std/*.dale`, sorted by name. The
/// loader orders them by their dependencies.
fn std_library() {
    let dir = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap()).join("std");
    // Also reruns when a file is added or removed.
    println!("cargo::rerun-if-changed={}", dir.display());
    let mut files: Vec<(String, PathBuf)> = fs::read_dir(&dir)
        .unwrap_or_else(|e| panic!("{}: {e}", dir.display()))
        .map(|e| e.unwrap().path())
        .filter(|p| p.extension().is_some_and(|x| x == "dale"))
        .map(|p| (p.file_stem().unwrap().to_str().unwrap().to_string(), p))
        .collect();
    files.sort();
    let mut out = String::from("&[\n");
    for (name, path) in &files {
        println!("cargo::rerun-if-changed={}", path.display());
        let path = path.to_str().unwrap();
        writeln!(
            out,
            "    StdTheory {{ name: {name:?}, path: {path:?}, text: include_str!({path:?}) }},"
        )
        .unwrap();
    }
    out.push(']');
    let dest = PathBuf::from(env::var("OUT_DIR").unwrap()).join("std_theories.rs");
    fs::write(dest, out).unwrap();
}
