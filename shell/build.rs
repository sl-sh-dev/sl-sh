use std::env::consts::{ARCH, OS};
use std::path::PathBuf;
use std::process::Command;
use std::time::{SystemTime, UNIX_EPOCH};

#[cfg(debug_assertions)]
const BUILD_TYPE: &str = "debug";
#[cfg(not(debug_assertions))]
const BUILD_TYPE: &str = "release";

fn main() {
    // Run again when the commit or the branch changes, so the version names the commit built
    // (it could name one from long before), and when a file of this package changes (cargo's
    // default, which a rerun-if-changed turns off).  Not for the index (git rewrites it often,
    // and each run means a rebuild, the date being new): the + can be out of date for a change
    // made only by staging, or an edit to another crate.
    println!("cargo:rerun-if-changed=.");
    for path in git_paths() {
        println!("cargo:rerun-if-changed={}", path.display());
    }
    println!("cargo:rerun-if-env-changed=SOURCE_DATE_EPOCH");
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
        build_date(),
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

/// The git files that change with the commit or the branch: HEAD and the branch's ref (loose or
/// packed); the ones that exist (cargo runs the script every time for one that doesn't).
fn git_paths() -> Vec<PathBuf> {
    let mut names = vec!["HEAD".to_string(), "packed-refs".into()];
    if let Some(branch) = command_output("git", &["symbolic-ref", "-q", "HEAD"]) {
        names.push(branch);
    }
    names
        .iter()
        .filter_map(|name| command_output("git", &["rev-parse", "--git-path", name]))
        .map(|path| PathBuf::from(env!("CARGO_MANIFEST_DIR")).join(path))
        .filter(|path| path.exists())
        .collect()
}

fn get_commit_hash() -> Option<String> {
    // Abbreviated commit hash (use %H for the full hash).
    command_output("git", &["log", "-1", "--pretty=format:%h"])
}

fn get_branch_name() -> Option<String> {
    command_output("git", &["rev-parse", "--abbrev-ref", "HEAD"])
}

/// No change from HEAD in the working tree or the index (`git diff` alone misses staged
/// changes).
fn is_working_tree_clean() -> bool {
    Command::new("git")
        .args(["diff", "--quiet", "HEAD", "--"])
        .current_dir(env!("CARGO_MANIFEST_DIR"))
        .status()
        .is_ok_and(|status| status.success())
}

fn get_rustc_version() -> Option<String> {
    // Cargo tells build scripts which rustc it uses.
    let rustc = std::env::var("RUSTC").unwrap_or_else(|_| "rustc".to_string());
    command_output(&rustc, &["--version"])
}

/// The build's date and time in UTC ("Dec 12 2026, 14:03:05"): now, or SOURCE_DATE_EPOCH's
/// for a reproducible build.
fn build_date() -> String {
    let secs = std::env::var("SOURCE_DATE_EPOCH")
        .ok()
        .and_then(|secs| secs.trim().parse::<i64>().ok())
        .unwrap_or_else(|| {
            SystemTime::now()
                .duration_since(UNIX_EPOCH)
                .map_or(0, |since| since.as_secs() as i64)
        });
    const MONTHS: [&str; 12] = [
        "Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec",
    ];
    let (days, time) = (secs.div_euclid(86_400), secs.rem_euclid(86_400));
    // Days since 1970-01-01 to a date (Howard Hinnant's civil_from_days).
    let z = days + 719_468;
    let era = z.div_euclid(146_097);
    let doe = z.rem_euclid(146_097);
    let yoe = (doe - doe / 1_460 + doe / 36_524 - doe / 146_096) / 365;
    let doy = doe - (365 * yoe + yoe / 4 - yoe / 100);
    let mp = (5 * doy + 2) / 153;
    let day = doy - (153 * mp + 2) / 5 + 1;
    let month = if mp < 10 { mp + 3 } else { mp - 9 };
    let year = yoe + era * 400 + i64::from(month <= 2);
    format!(
        "{} {day:02} {year}, {:02}:{:02}:{:02}",
        MONTHS[(month - 1) as usize],
        time / 3_600,
        time / 60 % 60,
        time % 60
    )
}
