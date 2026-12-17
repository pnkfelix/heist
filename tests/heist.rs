//! Heist's tests, one each, for `cargo nextest run`: every test of the
//! shell runners, run by that runner alone, so a test passes exactly when
//! its runner exits 0 and the runners stay what one runs by hand.
//!   editor::NAME       editor/tests/run.sh NAME-test.fx
//!   ui::NAME           editor/tests/ui.sh NAME
//!   ui-trace::NAME     editor/tests/traces.sh NAME (traces/NAME.trace: a session
//!                      recorded, replayed with `--check`)
//!   claude::NAME       editor/tests/claude.sh NAME (claude/NAME/, answers replayed)
//!   s7st::NAME         s7st/tests/run.sh NAME
//!   s7st::prelude      s7st/gen-prelude.py --check
//!   cfa::FILE          cfa/tests/run.sh FILE (NAME.fx or NAME.scm)
//!   combo::FILE        combo/tests/run.sh FILE (NAME.smt2, .cnf, .icnf, .serve or .fx)
//!   kit::NAME          kit/tests/run.sh NAME (NAME-test.fx)
//!   casing::FILE       casing/tests/run.sh FILE (NAME.cs or NAME.fx)
//!   alibi::FILE        alibi/tests/run.sh FILE (NAME.lp, examples/NAME.lp, or a run of
//!                      several files or with options, examples/engineering/NAME,
//!                      options/NAME): alibi against what ratso wrote; own/NAME.alibi:
//!                      alibi against what it wrote before; control/NAME.fx: an FX-26
//!                      program that uses alibi as a library
//!   ratfink::FILE      ratfink/tests/run.sh FILE (NAME.scm or fx26/NAME.fx), with
//!                      combo its solver: no z3 is needed
//!   blueprint::NAME    blueprint/tests/run.sh NAME (examples/NAME.fx: a diagram's SVG)
//!   ring::NAME         ring/tests/run.sh NAME (tests/NAME-test.fx, or examples/NAME.fx: a graph's SVG)
//!   front::NAME        front/tests/unit.sh NAME (NAME-test.fx)
//!   web::NAME          front/tests/web.sh NAME (web/NAME.py: a client of a
//!                      launcher run with --web; needs python3)
//!   ui-web::NAME       editor/tests/web.sh NAME (web/NAME.py: the editor
//!                      through its page's protocol; needs python3)
//!   ui-image::NAME     editor/tests/images.sh NAME (images/NAME.py: an image
//!                      file in the editor, in a pseudo-terminal)
//!   image::NAME        tools/heist-image/tests/run.sh NAME (NAME.py: the
//!                      program that shows an image in a terminal)
//!   conformance::LIB   s7st/conformance/run.sh LIB (its summary all passed);
//!                      the libraries s7st does not have yet, ignored
//! Each needs Fixpt built (`cd fixpt && cargo build --release -p fixpt-cli`).
//! The launchers in bin/ resume a program's heap dump while it is fresh,
//! some 0.03 s a start, and load the program (0.4-1.2 s) when it is not:
//! `bin/heist-dump` remakes them (`bin/heist-compile` does too), and
//! `bin/heist-dump --stale` says which are stale.

use libtest_mimic::{Arguments, Failed, Trial};
use std::path::{Path, PathBuf};
use std::process::Command;

/// R7RS-small's libraries, as conformance/run.sh names them.
const LIBRARIES: &[&str] = &[
    "base", "case-lambda", "char", "complex", "cxr", "eval", "file", "inexact", "lazy", "load",
    "process-context", "read", "repl", "time", "write",
];
/// Those s7st lacks: complex numbers, and inexact's of them.
const NOT_YET: &[&str] = &["complex", "inexact"];

fn heist() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).parent().unwrap().to_path_buf()
}

/// The names of the files in `dir` ending in `suffix`, without it, sorted.
fn names(dir: &Path, suffix: &str) -> Vec<String> {
    let mut v: Vec<String> = std::fs::read_dir(dir)
        .unwrap_or_else(|e| panic!("{}: {e}", dir.display()))
        .filter_map(|e| e.ok()?.file_name().into_string().ok()?.strip_suffix(suffix).map(String::from))
        .collect();
    v.sort();
    v
}

/// Run `cmd`; a failure is its exit status and all it printed.
fn run(mut cmd: Command) -> Result<String, Failed> {
    let out = cmd.output().map_err(|e| format!("{cmd:?}: {e}"))?;
    let text = format!("{}{}", String::from_utf8_lossy(&out.stdout), String::from_utf8_lossy(&out.stderr));
    if out.status.success() { Ok(text) } else { Err(format!("{cmd:?}: {}\n{text}", out.status).into()) }
}

/// The runners are POSIX sh. macOS's `sh` is bash 3.2, which misparses
/// some POSIX forms (a `case` inside `$(…)`, say), so use dash where it
/// is installed: it is what `sh` is on Debian, and it is stricter.
fn script(path: &Path, args: &[&str]) -> Command {
    let shell = if Path::new("/bin/dash").exists() { "/bin/dash" } else { "sh" };
    let mut c = Command::new(shell);
    c.arg(path).args(args);
    c
}

fn main() {
    let args = Arguments::from_args();
    let h = heist();
    let mut trials = Vec::new();

    let editor = h.join("editor/tests");
    for n in names(&editor, "-test.fx") {
        let sh = editor.join("run.sh");
        trials.push(Trial::test(format!("editor::{n}"), move || {
            run(script(&sh, &[&format!("{n}-test.fx")])).map(drop)
        }));
    }
    for n in names(&editor.join("ui"), ".keys") {
        let sh = editor.join("ui.sh");
        trials.push(Trial::test(format!("ui::{n}"), move || run(script(&sh, &[&n])).map(drop)));
    }
    for n in names(&editor.join("traces"), ".trace") {
        let sh = editor.join("traces.sh");
        trials.push(Trial::test(format!("ui-trace::{n}"), move || run(script(&sh, &[&n])).map(drop)));
    }
    let mut chats: Vec<String> = std::fs::read_dir(editor.join("claude"))
        .unwrap_or_else(|e| panic!("editor/tests/claude: {e}"))
        .filter_map(|e| { let e = e.ok()?; e.file_type().ok()?.is_dir().then(|| e.file_name().into_string().ok())? })
        .collect();
    chats.sort();
    for n in chats {
        let sh = editor.join("claude.sh");
        trials.push(Trial::test(format!("claude::{n}"), move || run(script(&sh, &[&n])).map(drop)));
    }

    let s7st = h.join("s7st/tests");
    let mut tests: Vec<String> = names(&s7st, ".scm").into_iter().chain(names(&s7st, ".serve")).collect();
    tests.sort();
    for n in tests {
        let sh = s7st.join("run.sh");
        trials.push(Trial::test(format!("s7st::{n}"), move || run(script(&sh, &[&n])).map(drop)));
    }
    let gen = h.join("s7st/gen-prelude.py");
    trials.push(Trial::test("s7st::prelude", move || {
        let mut c = Command::new("python3");
        c.arg(&gen).arg("--check");
        run(c).map(drop)
    }));

    let cfa = h.join("cfa/tests");
    let mut cfa_tests: Vec<String> = names(&cfa, ".fx").into_iter().map(|n| n + ".fx")
        .chain(names(&cfa, ".scm").into_iter().map(|n| n + ".scm")).collect();
    cfa_tests.sort();
    for n in cfa_tests {
        let sh = cfa.join("run.sh");
        trials.push(Trial::test(format!("cfa::{n}"), move || run(script(&sh, &[&n])).map(drop)));
    }

    let combo = h.join("combo/tests");
    let mut combo_tests: Vec<String> = [".smt2", ".cnf", ".icnf", ".serve", ".fx"].iter()
        .flat_map(|x| names(&combo, x).into_iter().map(move |n| n + x)).collect();
    combo_tests.sort();
    for n in combo_tests {
        let sh = combo.join("run.sh");
        trials.push(Trial::test(format!("combo::{n}"), move || run(script(&sh, &[&n])).map(drop)));
    }

    let casing = h.join("casing/tests");
    let mut casing_tests: Vec<String> = [".cs", ".fx"].iter()
        .flat_map(|x| names(&casing, x).into_iter().map(move |n| n + x)).collect();
    casing_tests.sort();
    for n in casing_tests {
        let sh = casing.join("run.sh");
        trials.push(Trial::test(format!("casing::{n}"), move || run(script(&sh, &[&n])).map(drop)));
    }

    let alibi = h.join("alibi/tests");
    let mut alibi_tests: Vec<String> = names(&alibi, ".lp").into_iter().map(|n| n + ".lp")
        .chain(names(&alibi.join("examples"), ".lp").into_iter().map(|n| format!("examples/{n}.lp")))
        .chain(names(&alibi.join("examples/puzzles"), ".lp").into_iter().map(|n| format!("examples/puzzles/{n}.lp")))
        .chain(names(&alibi.join("examples/engineering"), ".args").into_iter().map(|n| format!("examples/engineering/{n}")))
        .chain(names(&alibi.join("options"), ".args").into_iter().map(|n| format!("options/{n}")))
        .chain(names(&alibi.join("own"), ".alibi").into_iter().map(|n| format!("own/{n}.alibi")))
        .chain(names(&alibi.join("control"), ".fx").into_iter().map(|n| format!("control/{n}.fx")))
        .collect();
    alibi_tests.sort();
    for n in alibi_tests {
        let sh = alibi.join("run.sh");
        trials.push(Trial::test(format!("alibi::{n}"), move || run(script(&sh, &[&n])).map(drop)));
    }

    let ratfink = h.join("ratfink/tests");
    let mut ratfink_tests: Vec<String> = names(&ratfink, ".scm").into_iter().map(|n| n + ".scm")
        .chain(names(&ratfink.join("fx26"), ".fx").into_iter().map(|n| format!("fx26/{n}.fx"))).collect();
    ratfink_tests.sort();
    for n in ratfink_tests {
        let sh = ratfink.join("run.sh");
        trials.push(Trial::test(format!("ratfink::{n}"), move || run(script(&sh, &[&n])).map(drop)));
    }

    let kit = h.join("kit/tests");
    for n in names(&kit, "-test.fx") {
        let sh = kit.join("run.sh");
        trials.push(Trial::test(format!("kit::{n}"), move || run(script(&sh, &[&n])).map(drop)));
    }

    let blueprint = h.join("blueprint");
    for n in names(&blueprint.join("examples"), ".fx") {
        let sh = blueprint.join("tests/run.sh");
        trials.push(Trial::test(format!("blueprint::{n}"), move || run(script(&sh, &[&n])).map(drop)));
    }

    let ring = h.join("ring");
    for n in names(&ring.join("tests"), "-test.fx").into_iter().chain(names(&ring.join("examples"), ".fx")) {
        let sh = ring.join("tests/run.sh");
        trials.push(Trial::test(format!("ring::{n}"), move || run(script(&sh, &[&n])).map(drop)));
    }

    let front = h.join("front/tests");
    for n in names(&front, "-test.fx") {
        let sh = front.join("unit.sh");
        trials.push(Trial::test(format!("front::{n}"), move || run(script(&sh, &[&n])).map(drop)));
    }
    for n in names(&front.join("web"), ".py") {
        let sh = front.join("web.sh");
        trials.push(Trial::test(format!("web::{n}"), move || run(script(&sh, &[&n])).map(drop)));
    }
    let edit_web = h.join("editor/tests");
    for n in names(&edit_web.join("web"), ".py") {
        let sh = edit_web.join("web.sh");
        trials.push(Trial::test(format!("ui-web::{n}"), move || run(script(&sh, &[&n])).map(drop)));
    }

    for n in names(&edit_web.join("images"), ".py") {
        let sh = edit_web.join("images.sh");
        trials.push(Trial::test(format!("ui-image::{n}"), move || run(script(&sh, &[&n])).map(drop)));
    }
    let image = h.join("tools/heist-image/tests");
    for n in names(&image, ".py").into_iter().filter(|n| n != "imagetest") {
        let sh = image.join("run.sh");
        trials.push(Trial::test(format!("image::{n}"), move || run(script(&sh, &[&n])).map(drop)));
    }

    for &lib in LIBRARIES {
        let sh = h.join("s7st/conformance/run.sh");
        let trial = Trial::test(format!("conformance::{lib}"), move || run(script(&sh, &[lib])).map(drop));
        trials.push(trial.with_ignored_flag(NOT_YET.contains(&lib)));
    }

    libtest_mimic::run(&args, trials).exit();
}
