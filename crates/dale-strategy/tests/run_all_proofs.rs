//! Runs every problem of the problem collection (`problems/` at the root of the workspace), as
//! KeY's `RunAllProofs` does, but without group declarations: where a file lies says what is
//! expected of it.
//!
//! * `provable/`: `.dale` files whose `\problem` the strategy must prove;
//! * `not-provable/`: `.dale` files whose `\problem` it must *not* prove (it gets stuck, or runs
//!   out of steps);
//! * `loadable/`: files that must load. For now that is `.dale` files; proof files are not
//!   supported yet, and any other file fails.
//!
//! Each of the three may hold subfolders, to any depth, which only group the files. Files and
//! folders whose names start with `.` are ignored (e.g. `.gitkeep`).
//!
//! The problems are proved with the theory's own costs ([`CompiledCosts`]), so a problem picks
//! its strategy options with `\settings`, and with the default [`Config`] (at most
//! `Config::default().max_steps` steps). They run in parallel, one problem per worker; all
//! failures are reported together.
//!
//! `problems-pending/` (same layout) holds problems that are expected to become provable but are
//! not yet; run them with `DALE_PROBLEMS_DIR=problems-pending`. `problems-slow/` holds problems
//! that are proved, but take too long for every test run (use a release build).
//!
//! Environment:
//! * `DALE_PROBLEMS`: run only the files whose path (relative to `problems/`) contains this text;
//! * `DALE_PROBLEMS_DIR`: another collection to run instead of `problems/` (relative to the
//!   workspace, e.g. `problems-pending`);
//! * `DALE_PROBLEMS_THREADS`: the number of problems run at once (default: the number of CPUs);
//! * `DALE_PROBLEMS_WORKERS`: the number of workers per problem ([`Config::threads`], default 1);
//! * `DALE_PROBLEMS_VERBOSE`: for a provable problem that is not proved, also print the first
//!   goal the strategy got stuck on.

use std::fmt;
use std::path::{Path, PathBuf};
use std::sync::Mutex;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::time::{Duration, Instant};

use dale_strategy::{CompiledCosts, Config, prove_theory};
use dale_theory::Theory;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Expect {
    Provable,
    NotProvable,
    Loadable,
}

impl Expect {
    const ALL: [Expect; 3] = [Expect::Provable, Expect::NotProvable, Expect::Loadable];

    fn dir(self) -> &'static str {
        match self {
            Expect::Provable => "provable",
            Expect::NotProvable => "not-provable",
            Expect::Loadable => "loadable",
        }
    }
}

struct Case {
    expect: Expect,
    path: PathBuf,
    /// The path relative to the collection, for messages and the filter.
    name: String,
}

/// What happened to a case.
enum Verdict {
    Ok(String),
    Failed(String),
}

impl fmt::Display for Verdict {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Verdict::Ok(s) => write!(f, "ok      {s}"),
            Verdict::Failed(s) => write!(f, "FAILED  {s}"),
        }
    }
}

/// `problems/`, or `DALE_PROBLEMS_DIR`; relative paths are relative to the workspace.
fn collection_dir() -> PathBuf {
    let workspace = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir =
        std::env::var_os("DALE_PROBLEMS_DIR").map_or_else(|| "problems".into(), PathBuf::from);
    let dir = workspace.join(dir);
    dir.canonicalize().unwrap_or(dir)
}

/// The files below `dir`, sorted, skipping hidden files and folders.
fn walk(dir: &Path, out: &mut Vec<PathBuf>) {
    let mut entries: Vec<_> = std::fs::read_dir(dir)
        .unwrap_or_else(|e| panic!("{}: {e}", dir.display()))
        .map(|e| e.unwrap().path())
        .filter(|p| {
            !p.file_name()
                .and_then(|n| n.to_str())
                .is_some_and(|n| n.starts_with('.'))
        })
        .collect();
    entries.sort();
    for p in entries {
        if p.is_dir() {
            walk(&p, out);
        } else {
            out.push(p);
        }
    }
}

fn collect(root: &Path) -> Vec<Case> {
    assert!(root.is_dir(), "no problem collection at {}", root.display());
    // files (such as a README) may sit next to the three folders, but no other folders
    let mut unknown: Vec<String> = std::fs::read_dir(root)
        .unwrap()
        .map(|e| e.unwrap().path())
        .filter(|p| p.is_dir())
        .map(|p| p.file_name().unwrap().to_string_lossy().into_owned())
        .filter(|n| !n.starts_with('.') && !Expect::ALL.iter().any(|x| x.dir() == n))
        .collect();
    unknown.sort();
    assert!(
        unknown.is_empty(),
        "{}: the only folders here may be provable/, not-provable/ and loadable/, not {unknown:?}",
        root.display()
    );
    let filter = std::env::var("DALE_PROBLEMS").ok();
    let mut cases = Vec::new();
    for expect in Expect::ALL {
        let dir = root.join(expect.dir());
        if !dir.is_dir() {
            continue;
        }
        let mut files = Vec::new();
        walk(&dir, &mut files);
        for path in files {
            let name = path
                .strip_prefix(root)
                .unwrap()
                .to_string_lossy()
                .into_owned();
            if filter.as_deref().is_some_and(|f| !name.contains(f)) {
                continue;
            }
            cases.push(Case { expect, path, name });
        }
    }
    cases
}

fn is_dale(path: &Path) -> bool {
    path.extension().is_some_and(|e| e == "dale")
}

fn run(case: &Case) -> Verdict {
    let start = Instant::now();
    let took = |start: Instant| fmt_duration(start.elapsed());
    if !is_dale(&case.path) {
        return Verdict::Failed(match case.expect {
            Expect::Loadable => format!("{}: proof files are not supported yet", case.name),
            _ => format!("{}: not a .dale file", case.name),
        });
    }
    let mut th = match Theory::load(&case.path) {
        Ok(th) => th,
        Err(e) => return Verdict::Failed(format!("{}: does not load\n{e}", case.name)),
    };
    if case.expect == Expect::Loadable {
        return Verdict::Ok(format!("{} (loaded, {})", case.name, took(start)));
    }
    let Some(root) = th.problem.clone() else {
        return Verdict::Failed(format!("{}: has no \\problem", case.name));
    };
    let costs = CompiledCosts::new(&th);
    let cfg = Config {
        stop_on_failure: true,
        threads: std::env::var("DALE_PROBLEMS_WORKERS")
            .ok()
            .and_then(|n| n.parse().ok())
            .unwrap_or(1),
        ..Config::default()
    };
    let out = prove_theory(&mut th, &costs, root, &cfg);
    let how = if out.closed {
        "closed".to_string()
    } else if out.out_of_steps {
        format!("out of steps, {} open goals", out.open())
    } else {
        format!("stuck, {} open goals", out.open())
    };
    let msg = format!(
        "{} ({how}, {} steps, {})",
        case.name,
        out.steps,
        took(start)
    );
    if out.closed == (case.expect == Expect::Provable) {
        Verdict::Ok(msg)
    } else if out.closed {
        Verdict::Failed(format!("{msg}: proved, but expected not to be"))
    } else {
        let mut msg = format!("{msg}: not proved");
        if std::env::var_os("DALE_PROBLEMS_VERBOSE").is_some()
            && let Some(&goal) = out.stuck.first().or(out.tree.open_goals().first())
        {
            // with one worker, the terms of every node live in the theory's pool
            let seq = out.tree.sequent(goal);
            msg += &format!("\n  stuck on: {}", th.pool.show_sequent(th.names(), seq));
        }
        Verdict::Failed(msg)
    }
}

fn fmt_duration(d: Duration) -> String {
    if d.as_secs() >= 1 {
        format!("{:.2}s", d.as_secs_f64())
    } else {
        format!("{}ms", d.as_millis())
    }
}

#[test]
fn run_all_proofs() {
    let root = collection_dir();
    let cases = collect(&root);
    let threads = std::env::var("DALE_PROBLEMS_THREADS")
        .ok()
        .and_then(|n| n.parse().ok())
        .unwrap_or_else(|| std::thread::available_parallelism().map_or(1, |n| n.get()))
        .clamp(1, cases.len().max(1));

    // one problem per worker; the verdicts are kept in the order of the cases
    let next = AtomicUsize::new(0);
    let verdicts: Mutex<Vec<Option<Verdict>>> =
        Mutex::new((0..cases.len()).map(|_| None).collect());
    std::thread::scope(|s| {
        for _ in 0..threads {
            s.spawn(|| {
                loop {
                    let i = next.fetch_add(1, Ordering::Relaxed);
                    let Some(case) = cases.get(i) else { break };
                    // a panic in the prover fails this case, not the whole run
                    let v = std::panic::catch_unwind(|| run(case)).unwrap_or_else(|p| {
                        let msg = p
                            .downcast_ref::<String>()
                            .cloned()
                            .or_else(|| p.downcast_ref::<&str>().map(|s| s.to_string()))
                            .unwrap_or_default();
                        Verdict::Failed(format!("{}: panicked: {msg}", case.name))
                    });
                    eprintln!("{v}");
                    verdicts.lock().unwrap()[i] = Some(v);
                }
            });
        }
    });

    let failed: Vec<String> = verdicts
        .into_inner()
        .unwrap()
        .into_iter()
        .filter_map(|v| match v.unwrap() {
            Verdict::Failed(s) => Some(s),
            Verdict::Ok(_) => None,
        })
        .collect();
    eprintln!(
        "{} problems in {}: {} passed, {} failed",
        cases.len(),
        root.display(),
        cases.len() - failed.len(),
        failed.len()
    );
    assert!(
        failed.is_empty(),
        "{} of {} problems failed:\n{}",
        failed.len(),
        cases.len(),
        failed.join("\n")
    );
}
