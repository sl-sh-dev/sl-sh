//! Regression test for the dasm GC pause: `disassemble_value` compiles the
//! form before printing it.  Without a pause across the compile, the churn
//! inside the macro's `comp-time` can sweep the chunk's constants mid-way
//! and the disassembly shows a fragment (one instruction) instead of the
//! whole chunk.

use std::process::{Command, Stdio};

#[test]
fn dasm_disassembles_the_whole_chunk() {
    let dir = tempfile::tempdir().expect("temp dir");
    let config = dir.path().join(".config").join("slosh");
    std::fs::create_dir_all(&config).expect("config dir");
    std::fs::write(config.join("init.slosh"), "").expect("init.slosh");

    let script = r#"(defn churn (n) (if (> n 0) (do (cons 1 2) (churn (- n 1))) nil))
(defmacro m (a) (list 'do (list 'comp-time (list 'churn 60000) nil) (list 'prn "h3f " (list '+ 1 (list '+ a 2)))))
(dasm '(m 3))"#;

    let out = Command::new(env!("CARGO_BIN_EXE_slosh"))
        .arg("-c")
        .arg(script)
        .current_dir(dir.path())
        .env_clear()
        .env(
            "PATH",
            std::env::var_os("PATH").unwrap_or_else(|| "/usr/bin:/bin".into()),
        )
        .env("HOME", dir.path())
        .env("LC_ALL", "C")
        .env("TERM", "dumb")
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .output()
        .expect("run slosh");

    assert!(
        out.status.success(),
        "slosh failed: {}",
        String::from_utf8_lossy(&out.stderr)
    );
    let stdout = String::from_utf8_lossy(&out.stdout);
    let instructions = stdout.lines().filter(|l| l.starts_with("0x")).count();
    assert_eq!(
        instructions, 8,
        "expected the whole chunk disassembled, got:\n{stdout}"
    );
}
