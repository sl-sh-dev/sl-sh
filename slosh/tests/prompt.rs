//! slosh's Lisp prompt on a pseudo-terminal, collecting garbage on every allocation: what Rust
//! code holds between two lines (the last result, the prompt function, the line handler) is
//! only at risk here.

#![cfg(unix)]

#[path = "../../shell/tests/term/mod.rs"]
mod term;
use term::Term;

#[test]
fn prompt_survives_gc_on_every_allocation() {
    // slosh, or PROMPT_TEST_SLOSH (another build, to see this fail without a fix).
    let slosh = std::env::var("PROMPT_TEST_SLOSH")
        .unwrap_or_else(|_| env!("CARGO_BIN_EXE_slosh").to_owned());
    let mut term = Term::start("slosh-gc", "env", &["SLOSH_GC_STRESS=1", &slosh], &[]);
    term.sync();
    // Every key calls the line handler, on top of the last result (here one on the heap).
    term.send("(def __line_handler (let (x (str \"\")) (fn (l) (do (list 1 2) (str x l)))))\r");
    term.sync();
    term.run("(vec 1 (str \"x\" \"y\"))", "[1 \"xy\"]\r\n");
    term.run("(prn \"still\" \"here\")", "stillhere");
    // The line being colored replaces its handler.
    term.send("(set! __line_handler nil)\r");
    term.sync();
    // The data of an error.
    term.run("(get-error (err (mk-err :mine (list 1 2))))", "(1 2)\r\n");
    term.run("(prn \"end\" \"ed\")", "ended");
    term.send("exit\r");
    assert!(term.wait_exit().success());
}
