use std::env::consts::{ARCH, OS};
use std::process::Command;

use chrono::prelude::Utc;

#[cfg(debug_assertions)]
const BUILD_TYPE: &str = "debug";
#[cfg(not(debug_assertions))]
const BUILD_TYPE: &str = "release";

fn main() {
    // The git details are left out when git or the repository is not available (a source
    // archive, or a sandboxed build such as nix), rather than failing the build.
    let git = match (get_branch_name(), get_commit_hash()) {
        (Some(branch), Some(hash)) => format!(
            "{branch}:{hash}{}, ",
            if is_working_tree_clean() { "" } else { "+" }
        ),
        _ => String::new(),
    };
    let version_string = format!(
        "{} {} ({}{} build, {} [{}], {} UTC [{}])",
        env!("CARGO_PKG_NAME"),
        env!("CARGO_PKG_VERSION"),
        git,
        BUILD_TYPE,
        OS,
        ARCH,
        Utc::now().format("%b %d %Y, %T"),
        get_rustc_version().unwrap_or_else(|| "rustc unknown".to_string()),
    );

    println!("cargo:rustc-env=VERSION_STRING={}", version_string);
}

/// Run a command in this crate's directory and return its trimmed output, or None if it can't
/// run or fails.
fn command_output(program: &str, args: &[&str]) -> Option<String> {
    let output = Command::new(program)
        .args(args)
        .current_dir(env!("CARGO_MANIFEST_DIR"))
        .output()
        .ok()?;
    if output.status.success() {
        Some(
            String::from_utf8_lossy(&output.stdout)
                .trim_end()
                .to_string(),
        )
    } else {
        None
    }
}

fn get_commit_hash() -> Option<String> {
    // Abbreviated commit hash (use %H for the full hash).
    command_output("git", &["log", "-1", "--pretty=format:%h"])
}

fn get_branch_name() -> Option<String> {
    command_output("git", &["rev-parse", "--abbrev-ref", "HEAD"])
}

fn is_working_tree_clean() -> bool {
    Command::new("git")
        .args(["diff", "--quiet", "--exit-code"])
        .current_dir(env!("CARGO_MANIFEST_DIR"))
        .status()
        .is_ok_and(|status| status.success())
}

fn get_rustc_version() -> Option<String> {
    // Cargo tells build scripts which rustc it uses.
    let rustc = std::env::var("RUSTC").unwrap_or_else(|_| "rustc".to_string());
    command_output(&rustc, &["--version"])
}
