extern crate sl_liner;

use bridge_macros::sl_sh_fn;
use std::cell::RefCell;
use std::ffi::OsStr;
use std::ffi::OsString;
use std::fmt::Debug;
use std::fs;
use std::fs::{File, create_dir_all};
use std::io::{BufRead, ErrorKind, Write};
use std::path::{Path, PathBuf};
use std::sync::Arc;

pub use sl_compiler::{Reader, compile};

use slvm::opcodes::*;

use compile_state::state::*;
use sl_compiler::reader::*;

use bridge_adapters::add_builtin;
use bridge_types::LooseString;
use builtins::collections::setup_collection_builtins;
use builtins::conversions::add_conv_builtins;
use builtins::fs_meta::add_fs_meta_builtins;
use builtins::fs_temp::add_fs_temp_builtins;
use builtins::io::add_io_builtins;
use builtins::math::add_math_builtins;
use builtins::print::{add_print_builtins, display_value};
use builtins::rand::add_rand_builtins;
use builtins::string::add_str_builtins;
use builtins::{add_global_value, add_misc_builtins};
use sl_liner::vi::AlphanumericAndVariableKeywordRule;
use sl_liner::{ColorClosure, Context, Prompt, keymap};

mod completions;
pub mod debug;
mod liner_rules;
pub mod mode;

pub use sl_compiler::load_eval::load_one_expression;
pub use sl_compiler::load_eval::run_reader;
mod shell_builtins;

use crate::completions::ShellCompleter;
use crate::liner_rules::make_editor_rules;
use crate::mode::Mode;
use crate::shell_builtins::add_shell_builtins;
use debug::*;
use shell::builtins::expand_tilde;
use shell::config::{ScriptMode, get_config};
use shell::platform::{Platform, STDIN_FILENO, Sys};
use sl_compiler::load_eval::{
    BUILTINS, COLORS_LISP_NAME, CORE_LISP_NAME, SLSHRC, SLSHRC_NAME, add_load_builtins,
    apply_callable, load_internal,
};
use sl_compiler::pass1::pass1;
use slvm::float::F56;
use slvm::{INT_BITS, INT_MAX, INT_MIN, VMError, VMResult, Value};

thread_local! {
    /// POSIX-first mode (see shell::config::Config::posix_first): the prompt is $PS1 and every
    /// line typed is a shell command.
    static POSIX_FIRST: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
    // Lisp has run in this process: its open files (buffered) must be closed by the VM, so
    // the last command can't replace the process (see run_command's last).
    static LISP_RAN: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
    /// A trap that StdinScript ran while it waited for input had an error that ends a script
    /// (see run_units).
    static TRAP_ABORTED: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

thread_local! {
    /// Env (job control status, etc) for the shell.
    pub static SHELL_ENV: RefCell<shell::jobs::Jobs> = RefCell::new(shell::jobs::Jobs::new(false));
}

thread_local! {
    /// Env (job control status, etc) for the shell.
    pub static ENV: RefCell<SloshVm> = RefCell::new(new_slosh_vm());
}

const PROMPT_FN: &str = "prompt";

/// The text a prompt or line handler returned.
fn result_text(env: &SloshVm, val: Value) -> String {
    match val {
        Value::StringConst(i) => env.get_interned(i).to_string(),
        Value::String(h) => env.get_string(h).to_string(),
        _ => val.display_value(env),
    }
}

fn get_prompt(env: &mut SloshVm) -> String {
    let i_val = env.intern("__prompt");
    let Some(idx) = env.global_intern_slot(i_val) else {
        return "slosh> ".to_string();
    };
    let prompt = env.get_global(idx);
    if !matches!(prompt, Value::Lambda(_) | Value::Closure(_)) {
        return prompt.display_value(env);
    }
    env.with_scope(|env| match apply_callable(env, prompt, &[]) {
        Ok(val) => result_text(env, val),
        Err(e) => {
            eprintln!("Error getting prompt: {e}");
            "slosh> ".to_string()
        }
    })
}

/// Given a [`SloshVm`] and a String, usually the rc file for slosh, set
/// the *load-path* global variable to facilitate proper loading of scripts.
///
/// It is assumed users will put slosh scripts at the location(s) dictated by
/// *load-path*.
pub fn set_initial_load_path(env: &mut SloshVm, load_paths: Vec<&str>) {
    let mut v = vec![];
    for path in load_paths {
        let p = expand_tilde(PathBuf::from(path));
        let p = p.to_string_lossy();
        let i_path = env.intern(p.as_ref());
        v.push(Value::StringConst(i_path));
    }
    let path = env.alloc_vector(v);
    add_global_value(
        env,
        "*load-path*",
        path,
        "Usage: (set! '*load-path* '(\"/path/one\" \"/path/two\"))

Set the a list of paths to search for loading scripts with the load form.
Paths are a vector and are searched in index order for the file name of
the path to be loaded.

Section: scripting
",
    );
}

fn make_path_dir_if_possible(path: impl AsRef<Path> + Debug) -> Option<PathBuf> {
    if let Ok(f_data) = fs::metadata(path.as_ref()) {
        if f_data.is_dir() {
            Some(path.as_ref().into())
        } else {
            None
        }
    } else {
        // This means provided path doesn't exist (PathBuf::exists(...) just verifies
        // if fs::metadata::<&Path>(...).is_ok()). If there is no HOME dir try to create it
        // to guarantee that there is a $HOME and that it is a directory.
        match create_dir_all(path.as_ref()) {
            Ok(_) => Some(path.as_ref().into()),
            Err(e) => {
                eprintln!(
                    "Path [{:?}] did not point to valid directory nor could that directory be created.: {e}",
                    path
                );
                None
            }
        }
    }
}

/// The shell's $HOME, if it is set and UTF-8.
fn home_var() -> Option<String> {
    shell::vars::get(OsStr::new("HOME")).and_then(|home| home.into_string().ok())
}

fn get_home_dir() -> Option<PathBuf> {
    if let Some(home_dir) = home_var() {
        make_path_dir_if_possible(home_dir)
    } else {
        None
    }
}

pub fn load_test(env: &mut SloshVm) {
    match load_internal(env, "test.slosh") {
        Ok(_) => {}
        Err(err) => eprintln!("ERROR: {err}"),
    }
}

pub fn load_builtins_lisp(env: &mut SloshVm) -> VMResult<()> {
    for (name, _) in BUILTINS.iter() {
        load_internal(env, name)?;
    }
    Ok(())
}

pub fn load_builtins_lisp_less_sloshrc(env: &mut SloshVm) -> VMResult<()> {
    for (name, _) in BUILTINS.iter() {
        if SLSHRC_NAME != *name {
            load_internal(env, name)?;
        }
    }
    Ok(())
}

pub fn load_core(env: &mut SloshVm) {
    match load_internal(env, CORE_LISP_NAME) {
        Ok(_) => {}
        Err(err) => eprintln!("ERROR: {err}"),
    }
}

pub fn load_color(env: &mut SloshVm) {
    match load_internal(env, COLORS_LISP_NAME) {
        Ok(_) => {}
        Err(err) => eprintln!("ERROR: {err}"),
    }
}

fn load_core_slosh() {
    ENV.with(|renv| {
        renv.borrow_mut().with_scope(load_core);
    });
}

/// Expected that the user's init.slosh will be in the user's home directory
/// at `$HOME/.config/slosh/` otherwise the directory structure will be created.
/// Not in a shell started setuid or setgid (see shell::startup::started_privileged).
fn load_sloshrc_inner() {
    if shell::startup::started_privileged() {
        return;
    }
    ENV.with(|renv| {
        renv.borrow_mut().with_scope(|env| load_sloshrc(env, None));
    });
}

/// Usage: (load-rc) | (load-rc "init.slosh)
///
/// Read and eval user's rc file, by default "init.slosh" or a user provided file path
/// found in '$HOME/.config/slosh/'.
///
/// Section: core
#[sl_sh_fn(fn_name = "load-rc", takes_env = true)]
pub fn load_sloshrc(environment: &mut SloshVm, path: Option<LooseString>) {
    if let Some(home_dir) = get_home_dir() {
        let slosh_path = home_dir.join(".config").join("slosh");
        if let Some(slosh_dir) = make_path_dir_if_possible(slosh_path.as_path()) {
            let path = path
                .clone()
                .map(|x| x.to_string())
                .unwrap_or_else(|| SLSHRC_NAME.to_string());
            set_initial_load_path(
                environment,
                vec![slosh_dir.as_os_str().to_string_lossy().as_ref()],
            );
            let init = slosh_dir.join(path);
            if fs::metadata::<&Path>(init.as_ref()).is_err() {
                match File::create::<&Path>(init.as_ref()) {
                    Ok(mut f) => match f.write_all(SLSHRC.as_bytes()) {
                        Ok(_) => {}
                        Err(e) => {
                            eprintln!("error writing default config {:?}: {e}", init.as_path())
                        }
                    },
                    Err(e) => {
                        eprintln!("error creating default config {:?}: {e}", init.as_path())
                    }
                }
            }
            let init = init.as_os_str().to_string_lossy();
            let script = environment.intern(init.as_ref());
            let script = environment.get_interned(script);
            match load_internal(environment, script) {
                Ok(_) => {}
                Err(e) => eprintln!("Failed to load script ({script}): {e}"),
            }
        } else {
            // home doesn't have slosh config dir
            load_internal(environment, SLSHRC_NAME).expect("Fallback init file should be baked in to binary if user lacks `~/.config/slosh directory.");
        }
    } else {
        // no home
        load_internal(environment, SLSHRC_NAME)
            .expect("Fallback init file should be baked in to binary.");
    }
}

fn history_file() -> String {
    share_file("history")
}

/// A file in slosh's share directory (`~/.local/share/slosh`, made if it isn't there): the
/// history files.
pub(crate) fn share_file(name: &str) -> String {
    let mut share_dir = if let Some(mut home) = home_var() {
        if home.ends_with('/') {
            home.push_str(".local/share/slosh");
        } else {
            home.push_str("/.local/share/slosh");
        }
        home
    } else {
        "./.local/share/slosh".to_string()
    };
    if let Err(err) = create_dir_all(&share_dir) {
        eprintln!(
            "WARNING: Unable to create share directory: {}- {}",
            share_dir, err
        );
    }
    share_dir.push('/');
    share_dir.push_str(name);
    share_dir
}

fn get_color_closure() -> Option<ColorClosure> {
    ENV.with(|renv| {
        let mut env = renv.borrow_mut();
        let handler_interned = env.intern("__line_handler");
        let idx = env.global_intern_slot(handler_interned)?;
        let handler = env.get_global(idx);
        if !matches!(handler, Value::Lambda(_) | Value::Closure(_)) {
            return None;
        }
        Some(Box::new(move |input: &str| {
            ENV.with(|renv| {
                renv.borrow_mut().with_scope(|env| {
                    let param = env.alloc_string(input.to_string());
                    env.heap_sticky(param);
                    let res = match apply_callable(env, handler, &[param]) {
                        Ok(val) => result_text(env, val),
                        Err(e) => format!("ERROR {e}"),
                    };
                    env.heap_unsticky(param);
                    res
                })
            })
        }) as ColorClosure)
    })
}

fn get_usage(vm: &mut SloshVm, registers: &[Value]) -> VMResult<Value> {
    if registers.len() > 1 {
        Err(VMError::new_compile(
            "usage: too many args, requires one symbol as an argument",
        ))
    } else {
        match registers.iter().next() {
            None => Err(VMError::new_compile(
                "usage: no args provides, requires one symbol as an argument",
            )),
            Some(sym) => match sym {
                Value::Symbol(i) => match vm.global_intern_slot(*i) {
                    None => Err(VMError::new_compile(
                        "usage: symbol provided is not defined.",
                    )),
                    Some(slot) => {
                        let mut usage = usage(vm, slot, sym);
                        if usage.trim().is_empty() {
                            let docstring_key = vm.intern_static("doc-string");
                            let raw_doc_string = vm
                                .get_global_property(slot, docstring_key)
                                .and_then(|x| match x {
                                    Value::String(h) => Some(vm.get_string(h).to_string()),
                                    Value::StringConst(i) => Some(vm.get_interned(i).to_string()),
                                    _ => None,
                                })
                                // return default empty string and have parse_doc_string handle error if no doc provided.
                                .unwrap_or_default();
                            if let Some(test) = raw_doc_string.trim().lines().next()
                                && test.starts_with("Usage:")
                            {
                                usage = test.to_string();
                            }
                        } else {
                            usage = format!("Usage: {}", usage);
                        }
                        Ok(vm.alloc_string(usage))
                    }
                },
                _ => Err(VMError::new_compile(
                    "usage: requires one symbol as an argument",
                )),
            },
        }
    }
}

pub fn usage(vm: &mut SloshVm, slot: u32, sym: &Value) -> String {
    let name = sym.display_value(vm);
    let mut doc_str = String::new();
    let sym = vm.get_global(slot);
    let args = match sym {
        Value::Lambda(h) => {
            let l = vm.get_lambda(h);
            l.dbg_args.clone()
        }
        Value::Closure(h) => {
            let (l, _h) = vm.get_closure(h);
            l.dbg_args.clone()
        }
        _ => {
            return doc_str;
        }
    };
    if let Some(args) = args {
        doc_str.push('(');
        doc_str.push_str(&name);
        for a in args {
            let arg = vm.get_interned(a);
            doc_str.push(' ');
            doc_str.push_str(arg);
        }
        doc_str.push(')');
    }
    doc_str
}

/// All rust based slosh builtins. These functions only prime the vm w/ new functions
/// and do not have any side-effects.
pub fn set_builtins(env: &mut SloshVm) {
    setup_collection_builtins(env);
    add_print_builtins(env);
    add_load_builtins(env);
    add_str_builtins(env);
    add_misc_builtins(env);
    add_io_builtins(env);
    add_conv_builtins(env);
    add_fs_meta_builtins(env);
    add_fs_temp_builtins(env);
    add_rand_builtins(env);
    add_math_builtins(env);
    add_doc_builtins(env);
}

/// Loads the user's sloshrc file, has side-effects, and sets some important
/// constants in the environment.
pub fn set_environment(env: &mut SloshVm) {
    intern_load_sloshrc(env);

    env.set_named_global("*int-bits*", (INT_BITS as i64).into());
    env.set_named_global("*int-max*", INT_MAX.into());
    env.set_named_global("*int-min*", INT_MIN.into());
    let i = env.intern("ROOT");
    env.set_named_global("*ns*", Value::Symbol(i));
}

pub fn new_slosh_vm_with_builtins() -> SloshVm {
    let mut env = new_slosh_vm();
    env.with_scope(|env| {
        set_builtins(env);
        set_environment(env);
    });
    env
}

fn add_doc_builtins(env: &mut SloshVm) {
    add_builtin(
        env,
        "usage",
        crate::get_usage,
        r#"Usage: (usage 'symbol)

Provides usage information derived from the bytecode. Documentation can also have it's
own usage string provided in the doc string but this function returns what the actual
function's compiled code provides.

Section: core"#,
    );
}

fn export_args(env: &mut SloshVm) {
    let mut v = Vec::new();
    // (Lossy: an argument that isn't UTF-8 must not panic; the shell's $1... are lossy too.)
    for a in std::env::args_os() {
        let s = env.alloc_string(a.to_string_lossy().into_owned());
        v.push(s);
    }
    // We should always have at least one arg, the shell executable, so this should be fine (won't panic).
    let first = if v.is_empty() {
        Value::Nil
    } else {
        v.remove(0)
    };
    let si = env.set_named_global("*shell-exe*", first);
    let key = env.intern("doc-string");
    let s = env.alloc_string(
        r#"Usage: *shell-exe*

A string that contains the executable that is running the script.

Section: shell"#
            .to_string(),
    );
    env.set_global_property(si, key, s);

    let v = env.alloc_vector(v);
    let si = env.set_named_global("*args*", v);
    let s = env.alloc_string(
        r#"Usage: *args*

A vector of the argumants passed to the script.
The first argument will be the name of the script.

Section: shell"#
            .to_string(),
    );
    env.set_global_property(si, key, s);
}

pub fn set_builtins_and_shell_builtins(env: &mut SloshVm) {
    set_builtins(env);
    set_shell_builtins(env);
}

pub fn set_shell_builtins(env: &mut SloshVm) {
    set_environment(env);
    add_shell_builtins(env);

    let uid = Sys::current_uid();
    let euid = Sys::effective_uid();
    let _ = shell::vars::set_exported("UID", &uid.to_string());
    let _ = shell::vars::set_exported("EUID", &euid.to_string());
    bridge_adapters::add_named_global_doc(
        env,
        "*uid*",
        uid.into(),
        r#"Usage: (prn *uid*)

Return system uid as a String.

Section: core

Example:
#t"#,
    );
    bridge_adapters::add_named_global_doc(
        env,
        "*euid*",
        euid.into(),
        r#"Usage: (prn *euid*)

Return effective system uid as a String.

Section: core

Example:
#t"#,
    );
    bridge_adapters::add_named_global_doc(
        env,
        "*last-status*",
        0.into(),
        r#"Usage: (prn *last-status*)

Return last exit code as an Int.

Section: core

Example:
#t"#,
    );
    let val = env.alloc_string("".to_string());
    bridge_adapters::add_named_global_doc(
        env,
        "*last-command*",
        val,
        r#"Usage: (prn *last-command*)

Return last run command as a String.

Section: core

Example:
#t"#,
    );
    bridge_adapters::add_named_global_doc(
        env,
        "*euler*",
        Value::Float(F56::from(std::f64::consts::E)),
        r#"Usage: (prn *euler*)

Float representing euler’s number.

Section: math

Example:
(test::assert-equal 2.718281828459045 *euler*)"#,
    );
    bridge_adapters::add_named_global_doc(
        env,
        "*pi*",
        Value::Float(F56::from(std::f64::consts::PI)),
        r#"Usage: (prn *pi*)

Float representing pi.

Section: math

Example:
(test::assert-equal 3.141592653589793 *pi*)"#,
    );

    // Initialize the HOST variable
    let host: OsString = Sys::gethostname().unwrap_or_else(|| "Operating system hostname is not a string capable of being parsed by native platform???".into());
    let _ = shell::vars::set_exported("HOST", &host.to_string_lossy());
    // ($PWD is set up by shell::startup::init.)
    export_args(env);
}

pub fn run(modify_vm: impl FnOnce(&mut SloshVm)) -> i32 {
    run_slosh(modify_vm)
}

pub fn run_slosh(modify_vm: impl FnOnce(&mut SloshVm)) -> i32 {
    shell::signals::save_startup_signals();
    let mut status = 0;
    if let Some(mut config) = get_config(shell::config::SLOSH_HELP) {
        // slosh's own REPL is interactive whenever stdin is a terminal; POSIX first, stderr
        // must be one too, as for sh (Config::interactive_on_tty).
        config.repl_on_stdin = !config.posix_first();
        SHELL_ENV.with(|jobs| shell::startup::init(&config, &mut jobs.borrow_mut()));
        ENV.with(|renv| {
            renv.borrow_mut().with_scope(|env| {
                env.pause_gc();
                set_builtins(env);
                modify_vm(env);
                set_shell_builtins(env);
                env.unpause_gc();
            });
        });
        let posix_first = config.posix_first();
        POSIX_FIRST.set(posix_first);
        // POSIX first, -c's text and stdin are shell commands.
        let mode = if posix_first {
            config.mode.or(Some(ScriptMode::Posix))
        } else {
            config.mode
        };
        let posix = config
            .script
            .as_deref()
            .zip(config.script_path.as_deref())
            .and_then(|(script, path)| posix_script(script, path, config.mode, config.named_sh));
        // Shell text dies of SIGPIPE, as sh (see default_sigpipe): POSIX first, --posix and
        // POSIX scripts.  Text that mixes Lisp and shell (-c, stdin) switches for each unit
        // (exec_expr_or_run_command); Lisp keeps it ignored, to see a closed pipe as an error.
        // A script operand decides for itself (sh file.slosh runs Lisp).
        let shell_text = match &config.script {
            Some(_) => matches!(posix, Some(Ok(_))),
            None => mode == Some(ScriptMode::Posix),
        };
        if shell_text {
            shell::startup::default_sigpipe();
        }
        if config.command.is_none() && config.script.is_none() {
            // The REPL, or commands from stdin (-s, or stdin is not a terminal).  -s's
            // operands are the positional parameters.
            set_shell_args(shell::shell_arg0(), config.args.clone());
            SHELL_ENV.with(|jobs| jobs.borrow_mut().set_reading_stdin(true));
            if mode != Some(ScriptMode::Posix) {
                load_core_slosh();
            }
            // (POSIX first, stderr must be a terminal too: see Config::interactive_on_tty.)
            if config.interactive_on_tty() {
                if posix_first {
                    // Interactive on the terminal before .profile and $ENV run (as sh).
                    SHELL_ENV.with(|jobs| {
                        let mut jobs = jobs.borrow_mut();
                        shell::startup::interactive_tty(&mut jobs);
                        shell::startup::read_startup_files(config.login, true, &mut jobs)
                    });
                } else {
                    load_sloshrc_inner();
                }
                status = run_shell_tty();
            } else {
                // Not interactive, so no startup file (as sh), unless -i: a script or another
                // program feeding commands must not get init.slosh's output.  -i makes it
                // interactive without a terminal (see interactive_without_terminal), and POSIX
                // first the prompts go to stderr (as sh -i).
                if config.interactive {
                    interactive_without_terminal();
                }
                if posix_first {
                    SHELL_ENV.with(|jobs| {
                        shell::startup::read_startup_files(
                            config.login,
                            config.interactive,
                            &mut jobs.borrow_mut(),
                        )
                    });
                } else if config.interactive {
                    load_sloshrc_inner();
                }
                status = run_units(StdinScript::new(), mode, shell::shell_name());
            }
        } else if let Some(command) = config.command {
            // As sh -c: the operands are $0 (the shell's name without one) and $1 ...
            let mut args = config.args.into_iter();
            let arg0 = args.next().unwrap_or_else(shell::shell_arg0);
            set_shell_args(arg0.clone(), args.collect());
            // Core Lisp but not init.slosh (as sh -c does not read a startup file), unless -i
            // (as bash -i -c reads .bashrc; editors run `$SHELL -i -l -c env` to get the user's
            // environment).  POSIX first, no Lisp: a login shell's profile, and $ENV with -i.
            // -i makes it interactive, as sh -i -c ($- has i).
            if config.interactive {
                interactive_without_terminal();
            }
            if posix_first {
                SHELL_ENV.with(|jobs| {
                    shell::startup::read_startup_files(
                        config.login,
                        config.interactive,
                        &mut jobs.borrow_mut(),
                    )
                });
            } else {
                if mode != Some(ScriptMode::Posix) {
                    load_core_slosh();
                }
                if config.interactive {
                    load_sloshrc_inner();
                }
            }
            // No job control for -c (as in sh): commands stay in slosh's process group.
            // Errors say "$0: line 2: ..." (as bash).
            status = run_units(command.as_bytes(), mode, arg0);
        } else if let Some(file) = posix {
            // A POSIX script (see posix_script) runs as sh runs it: no init.slosh (a login
            // shell's profile, and $ENV with -i, as sh), $0 is its name and its operands are
            // $1 ...
            let file = match file {
                Ok(file) => file,
                Err(status) => return status,
            };
            let script = config.script.unwrap_or_default();
            set_shell_args(script.clone(), config.args);
            SHELL_ENV.with(|jobs| {
                shell::startup::read_startup_files(
                    config.login,
                    config.interactive,
                    &mut jobs.borrow_mut(),
                )
            });
            // No job control for scripts (as in sh): commands stay in slosh's process group.
            shell::set_script_name(Some(script));
            let mut file = file;
            status = SHELL_ENV
                .with(|jobs| shell::posix::exec::run_script(&mut file, &mut jobs.borrow_mut()));
        } else if let Some(script) = config.script {
            load_core_slosh();
            load_sloshrc_inner();
            // No job control for scripts (as in sh): commands stay in slosh's process group.
            status = ENV.with(|renv| {
                let mut env = renv.borrow_mut();
                let scope = env.begin_scope();
                let script = env.intern(&script);
                add_global_value(&mut env, "*run-script*", Value::StringConst(script),
                                 r#"Usage: (prn *run-script*)

                                 If a script is being run, this variable will contain it's name as provided on the CLI.

                                 Section: shell

                                 Example:
                                 (prn *run-script*)
                                 "#
                );
                let script = env.get_interned(script);
                let status = match load_internal(&mut env, script) {
                    Ok(_) => 0,
                    Err(err) => {
                        eprintln!("ERROR: {err}");
                        1
                    }
                };
                env.end_scope(scope);
                status
            });
        }
        // The shell is exiting: its EXIT trap.
        status = SHELL_ENV.with(|jobs| shell::startup::finish(status, &mut jobs.borrow_mut()));
    }
    status
}

/// -i without a terminal (stdin or -c): see shell::startup::interactive_without_terminal.
fn interactive_without_terminal() {
    SHELL_ENV.with(|jobs| shell::startup::interactive_without_terminal(&mut jobs.borrow_mut()));
}

/// The line editor's keys: vi (with slosh's word rule: `-` and `_` are in words) or emacs.
fn set_keys(con: &mut Context, vi_keys: bool) {
    if vi_keys {
        let mut vi = keymap::Vi::new();
        vi.set_keyword_rule(Box::new(AlphanumericAndVariableKeywordRule::new(vec![
            "_", "-",
        ])));
        con.set_keymap(Box::new(vi));
    } else {
        con.set_keymap(Box::new(keymap::Emacs::new()));
    }
}

fn run_shell_tty() -> i32 {
    let mut con = Context::new();
    //con.set_completer(Box::new(FilenameCompleter::new(Some("."))));
    con.set_completer(Box::new(ShellCompleter::new()));
    let posix_first = POSIX_FIRST.get();
    con.set_editor_rules(if posix_first {
        liner_rules::make_posix_editor_rules()
    } else {
        make_editor_rules()
    });
    // vi keys unless the startup files or the command line chose emacs (set -o emacs);
    // `set -o vi` and `set -o emacs` at the prompt switch them.
    let mut vi_keys = SHELL_ENV.with(|jobs| {
        let mut jobs = jobs.borrow_mut();
        if !jobs.option(shell::options::Opt::Emacs) {
            jobs.set_option(shell::options::Opt::Vi, true);
        }
        jobs.option(shell::options::Opt::Vi)
    });
    set_keys(&mut con, vi_keys);

    let history = history_file();
    if let Err(e) = con.history.set_file_name_and_load_history(history) {
        eprintln!("Error loading history: {e}");
    }
    // An interactive shell on a terminal has job control (POSIX first, set up before the
    // startup files already).
    SHELL_ENV.with(|jobs| {
        let mut jobs = jobs.borrow_mut();
        if !jobs.interactive() {
            shell::startup::interactive_tty(&mut jobs);
        }
    });
    let mut status = 0;
    let mut input_errors = 0;
    let mut eofs = 0;
    let mut next_line = 1;
    let mut commands = 1;
    loop {
        SHELL_ENV.with(|jobs| {
            let mut jobs = jobs.borrow_mut();
            // Traps of signals that came while Lisp ran.
            shell::traps::run_pending(&mut jobs);
            jobs.reap_procs();
            if jobs.option(shell::options::Opt::Vi) != vi_keys {
                vi_keys = !vi_keys;
                set_keys(&mut con, vi_keys);
            }
        });
        // The prompt's own commands ($sh "git ...") aren't traced by set -x.
        let xtrace = SHELL_ENV.with(|jobs| {
            let mut jobs = jobs.borrow_mut();
            let on = jobs.option(shell::options::Opt::Xtrace);
            jobs.set_option(shell::options::Opt::Xtrace, false);
            on
        });
        // Anything still kept here stays for the session: some Rust code needs a scope.
        debug_assert_eq!(ENV.with(|env| env.borrow().kept_values()), 0);
        // POSIX first the prompt is $PS1 (sh's), else init.slosh's.
        let prompt = if posix_first {
            // ! in $PS1: the number of this command (history may drop a repeated line).
            let number = commands;
            SHELL_ENV.with(|jobs| {
                shell::startup::prompt(
                    shell::startup::PromptKind::Primary,
                    number,
                    &mut jobs.borrow_mut(),
                )
            })
        } else {
            ENV.with(|env| get_prompt(&mut env.borrow_mut()))
        };
        let color = if posix_first {
            None
        } else {
            get_color_closure()
        };
        SHELL_ENV.with(|jobs| {
            let mut jobs = jobs.borrow_mut();
            if xtrace && !jobs.option(shell::options::Opt::Xtrace) {
                jobs.set_option(shell::options::Opt::Xtrace, true);
            }
        });
        let res = match shell::run::editing(|| con.read_line(Prompt::from(prompt), color)) {
            Ok(input) => {
                input_errors = 0;
                eofs = 0;
                input
            }
            Err(err) => match err.kind() {
                // Ctrl-D: exit with the last status, as sh does (but see ignore_eof).
                ErrorKind::UnexpectedEof => {
                    if SHELL_ENV.with(|jobs| {
                        let mut jobs = jobs.borrow_mut();
                        shell::startup::ignore_eof(&jobs, &mut eofs) || !jobs.may_leave()
                    }) {
                        continue;
                    }
                    break;
                }
                ErrorKind::Interrupted => {
                    // Ctrl-C (read as a key): an INT trap runs, as for the signal in bash.
                    shell::signals::note_ctrl_c();
                    continue;
                }
                _ => {
                    // Usually can just restore the tty and be back in action, but don't spin
                    // forever if the input is gone (the terminal closed, for instance).
                    input_errors += 1;
                    if input_errors > 3 {
                        eprintln!("Error on input: {err}, exiting.");
                        status = 1;
                        break;
                    }
                    SHELL_ENV.with(|jobs| {
                        jobs.borrow_mut().restore_terminal();
                    });
                    eprintln!("Error on input: {err}");
                    continue;
                }
            },
        };

        // Traps of signals that came while the line was read (liner reads on after them).
        SHELL_ENV.with(|jobs| shell::traps::run_pending(&mut jobs.borrow_mut()));
        // $LINENO counts the lines typed (as bash, empty ones too), from the line this one
        // starts on.
        let line = next_line;
        next_line += res.lines().count().max(1);
        if res.is_empty() {
            continue;
        }

        con.history.push(&res).expect("Failed to push history.");
        commands += 1;
        shell::set_lineno(line);
        status = if posix_first {
            run_command(&res, false).0
        } else {
            exec_expr_or_run_command(&res, status, false).0
        };
    }
    status
}

/// Run some input as Lisp or as a shell command, as mode::classify decides.  Returns the
/// status of the shell command; for Lisp, 1 on an error, otherwise status unchanged.
/// Run res as Lisp or a shell command (mode::classify).  Returns the status, and true if it was
/// a shell command that ends a script (see run_command).
fn exec_expr_or_run_command(res: &str, status: i32, last: bool) -> (i32, bool) {
    let mode = ENV.with(|env| mode::classify(res, &mut env.borrow_mut()));
    // Not at the prompt: SIGPIPE ends shell text, as sh, and is an error for Lisp (see
    // run_slosh).
    let script = !SHELL_ENV.with(|jobs| jobs.borrow().interactive());
    if script {
        SHELL_ENV.with(|jobs| {
            let mut jobs = jobs.borrow_mut();
            if matches!(mode, Mode::Lisp) {
                shell::startup::ignore_sigpipe(&mut jobs);
            } else {
                shell::startup::shell_sigpipe(&mut jobs);
            }
        });
    }
    match mode {
        Mode::Lisp => {
            LISP_RAN.set(true);
            // A Lisp error is status 1, otherwise the status of the last shell command stays.
            if ENV.with(|env| exec_expression(res.to_string(), &mut env.borrow_mut())) {
                (status, false)
            } else {
                (1, false)
            }
        }
        Mode::Posix { .. } if mode::only_comments(res) => (status, false),
        Mode::Posix { lisp_error } => {
            let (status, syntax_error) = run_command(res, last && !LISP_RAN.get());
            if status == 127
                && let Some(err) = lisp_error
            {
                // Probably a Lisp mistake (a misspelled function), say why it ran as a command.
                eprintln!(
                    "{}: this ran as a shell command because it is not valid Lisp: {err}",
                    shell::msg_prefix()
                );
            }
            (status, syntax_error)
        }
    }
}

/// Run a shell command.  Returns its status, and true if a script should end there: a syntax
/// error (status 2), or an error that ends a non-interactive shell (POSIX 2.8.1: an expansion
/// or assignment error, a special built-in's error; see Jobs::take_aborted).
///
/// last: it is the last thing the shell does (the end of -c's text), so a program it runs
/// replaces the shell instead of being forked (see shell::posix::exec::run_program_last).
fn run_command(res: &str, last: bool) -> (i32, bool) {
    let (status, syntax_error) = SHELL_ENV.with(|jobs| {
        let mut jobs = jobs.borrow_mut();
        jobs.take_aborted();
        let result = if last {
            shell::posix::exec::run_text_last(res, &mut jobs)
                .map_err(|err| std::io::Error::new(ErrorKind::InvalidInput, err))
        } else {
            shell::run::run_one_command(res, &mut jobs)
        };
        match result {
            Ok(status) => (status, jobs.take_aborted()),
            Err(err) => {
                eprintln!("{}: {err}", shell::msg_prefix());
                (2, err.kind() == ErrorKind::InvalidInput)
            }
        }
    });
    ENV.with(|env| {
        env.borrow_mut().with_scope(|env| {
            env.set_named_global("*last-status*", status.into());
            let res = env.alloc_string(res.to_string());
            env.set_named_global("*last-command*", res);
        });
    });
    (status, syntax_error)
}

/// Set `$0` and the positional parameters.
fn set_shell_args(arg0: String, positional: Vec<String>) {
    SHELL_ENV.with(|jobs| jobs.borrow_mut().set_args(arg0, positional));
}

/// If script is a POSIX script (shell::config::script_mode: the flag, its `#!` line or a .sh
/// name), its file, opened at fd 10 or above (as dash does) so the script's own redirections
/// of fds 3-9 (exec 3>file) don't meet it; or the status to exit with if it can't be opened
/// (127 if it doesn't exist, 126 otherwise, as sh).  None for a Lisp script.  A file that can't
/// be read and gives no sign of being POSIX is left to the Lisp loader, which reports it.
fn posix_script(
    script: &str,
    path: &std::path::Path,
    flag: Option<ScriptMode>,
    named_sh: bool,
) -> Option<Result<File, i32>> {
    use std::io::Seek;
    // (path: script as given, which need not be UTF-8.)
    let file = File::open(path).and_then(|file| {
        // A directory opens, but can't be read.
        if file.metadata()?.is_dir() {
            Err(std::io::Error::new(
                ErrorKind::IsADirectory,
                "Is a directory",
            ))
        } else {
            Ok(file)
        }
    });
    let mut first_line = String::new();
    // The #! line is only looked at without a flag, and only in a file that can be read again
    // from the start: what is read from a pipe (/dev/stdin, <(...)) would be lost.
    if flag.is_none()
        && let Ok(mut file) = file.as_ref()
        && file.stream_position().is_ok()
    {
        // The first line only, from the first 256 bytes (a binary file has no newline).
        let mut head = [0u8; 256];
        let n = std::io::Read::read(&mut file, &mut head).unwrap_or(0);
        let line = head[..n].split(|&b| b == b'\n').next().unwrap_or_default();
        first_line = String::from_utf8_lossy(line).into_owned();
        if file.seek(std::io::SeekFrom::Start(0)).is_err() {
            first_line.clear();
        }
    }
    // A directory is no script of either kind (126, as sh).
    let is_dir = file
        .as_ref()
        .is_err_and(|err| err.kind() == ErrorKind::IsADirectory);
    // A program is no script of either kind either (126, as bash), rather than the Lisp
    // reader's "Bad UTF-8" or the shell's syntax errors.
    if let Ok(file) = file.as_ref()
        && shell::input::is_binary(file)
    {
        eprintln!(
            "{}: {script}: cannot execute binary file",
            shell::shell_name()
        );
        return Some(Err(126));
    }
    if !is_dir
        && shell::config::script_mode(script, first_line.trim_end(), flag, named_sh)
            != ScriptMode::Posix
    {
        return None;
    }
    let file = match file {
        Ok(file) => file,
        Err(err) => {
            eprintln!(
                "{}: {script}: {}",
                shell::shell_name(),
                shell::error_reason(&err)
            );
            return Some(Err(if err.kind() == ErrorKind::NotFound {
                127
            } else {
                126
            }));
        }
    };
    use shell::platform::FromFileDesc;
    let fd = file.into();
    let fd = match Sys::dup_fd_high(fd) {
        Ok(high) => {
            let _ = Sys::close_fd(fd);
            high
        }
        Err(_) => fd,
    };
    Some(Ok(unsafe { File::from_file_desc(fd) }))
}

/// Where run_units reads script text from.
trait ScriptSource: BufRead {
    /// Called before a unit runs: give back what was read past it (see StdinScript).
    fn sync(&mut self) {}

    /// Is this input typed, or piped in (stdin, not -c's text)?  An interactive shell writes its
    /// prompts before reading such input.
    fn prompts(&self) -> bool {
        false
    }

    /// Is everything read (only blanks are left)?  Then the unit about to run is the last
    /// thing the shell does (see shell::posix::exec::run_program_last).  Only known for text
    /// that is all there (-c's).
    fn at_end(&mut self) -> bool {
        false
    }

    /// The text not read yet, if it is all there (-c's): a unit's end can be found in it
    /// (see rest_of_command).
    fn rest(&self) -> Option<&[u8]> {
        None
    }
}

impl ScriptSource for &[u8] {
    fn at_end(&mut self) -> bool {
        self.iter().all(u8::is_ascii_whitespace)
    }

    fn rest(&self) -> Option<&[u8]> {
        Some(self)
    }
}

/// Is unit shell text (not Lisp) in this mode?
fn shell_unit(unit: &str, mode: Option<ScriptMode>) -> bool {
    match mode {
        Some(ScriptMode::Posix) => true,
        Some(ScriptMode::Lisp) => false,
        None => !mode::starts_as_lisp(unit.trim()),
    }
}

/// unit is an incomplete shell command and rest is the text after it: how many bytes of rest
/// complete it, or None if that isn't known (then the lines are read and checked one at a
/// time).  The command's end is looked for in a window of rest that doubles while the command
/// needs more, so a long command (a big here-document) isn't parsed again after every line.
fn rest_of_command(
    unit: &str,
    rest: &[u8],
    mode: Option<ScriptMode>,
    line: usize,
) -> Option<usize> {
    if !shell_unit(unit, mode) {
        return None;
    }
    let mut want = unit.len().max(4096);
    loop {
        // Whole lines only.
        let cut = match rest[want.min(rest.len())..]
            .iter()
            .position(|&b| b == b'\n')
        {
            Some(at) => want.min(rest.len()) + at + 1,
            None => rest.len(),
        };
        let eof = cut == rest.len();
        let more = std::str::from_utf8(&rest[..cut]).ok()?;
        let window = format!("{unit}{more}");
        let len = SHELL_ENV
            .with(|jobs| shell::posix::exec::command_line_len(&window, line, eof, &jobs.borrow()));
        match len {
            Ok(Some(used)) if used > unit.len() => return Some(used - unit.len()),
            Ok(None) if !eof => want = cut * 2,
            _ => return None,
        }
    }
}

/// stdin as the script, read the way sh reads it so that a command in the script that reads
/// stdin gets the rest of the script (`sh -c read` reads the next line): a file is read in
/// blocks, and before each unit runs the file offset is moved back to the end of the unit; a
/// pipe can't be moved back, so it is read one byte at a time.
struct StdinScript {
    file: std::mem::ManuallyDrop<File>,
    seekable: bool,
    buf: Vec<u8>,
    pos: usize,
}

impl StdinScript {
    fn new() -> Self {
        use std::io::Seek;
        use std::os::fd::FromRawFd;
        // ManuallyDrop: stdin must stay open when this goes away.
        let mut file = std::mem::ManuallyDrop::new(unsafe { File::from_raw_fd(0) });
        let seekable = file.stream_position().is_ok();
        Self {
            file,
            seekable,
            buf: Vec::new(),
            pos: 0,
        }
    }
}

impl std::io::Read for StdinScript {
    fn read(&mut self, out: &mut [u8]) -> std::io::Result<usize> {
        let available = self.fill_buf()?;
        let n = available.len().min(out.len());
        out[..n].copy_from_slice(&available[..n]);
        self.consume(n);
        Ok(n)
    }
}

impl BufRead for StdinScript {
    fn fill_buf(&mut self) -> std::io::Result<&[u8]> {
        use std::io::Read;
        if self.pos >= self.buf.len() {
            self.buf.resize(if self.seekable { 8192 } else { 1 }, 0);
            self.pos = 0;
            match self.file.read(&mut self.buf) {
                Ok(n) => self.buf.truncate(n),
                Err(err) => {
                    self.buf.clear();
                    // A trapped signal came while the shell waited for more of its input (a
                    // pipe, a FIFO): its command runs now (see run_pending_at_read; an error
                    // in it that ends a script is noted for run_units).  read_until then
                    // reads again.
                    if err.kind() == ErrorKind::Interrupted
                        && shell::signals::pending_trap().is_some()
                    {
                        SHELL_ENV.with(|jobs| {
                            if let Ok(mut jobs) = jobs.try_borrow_mut()
                                && shell::traps::run_pending_at_read(&mut jobs)
                            {
                                jobs.take_aborted();
                                TRAP_ABORTED.set(true);
                            }
                        });
                    }
                    return Err(err);
                }
            }
        }
        Ok(&self.buf[self.pos..])
    }

    fn consume(&mut self, amt: usize) {
        self.pos = (self.pos + amt).min(self.buf.len());
    }
}

impl ScriptSource for StdinScript {
    fn prompts(&self) -> bool {
        true
    }

    fn sync(&mut self) {
        use std::io::{Seek, SeekFrom};
        let left = self.buf.len() - self.pos;
        if self.seekable && left > 0 {
            let _ = self.file.seek(SeekFrom::Current(-(left as i64)));
        }
        self.buf.clear();
        self.pos = 0;
    }
}

/// Run script text (from `slosh -c`, stdin or a POSIX script) one unit at a time.  Lines are
/// collected until they make a complete unit (balanced Lisp, or a complete shell command), then
/// the unit runs as Lisp or a shell command: as mode says (--posix, --lisp, a POSIX script),
/// else as mode::classify decides.  So multi-line Lisp forms, shell commands continued with
/// `\`, `|` or an open quote, and Lisp and shell lines mixed together all work.  Returns the
/// status of the last shell command.
///
/// name is the script's, for error messages ("name: line 3: ..."), and the lines of each unit
/// are counted (`$LINENO`, see shell::set_script_name).
///
/// An interactive shell (-i without a terminal) goes on after a syntax error, runs traps
/// between commands, and POSIX first writes $PS1 and $PS2 to stderr before each line, as sh -i.
fn run_units(mut input: impl ScriptSource, mode: Option<ScriptMode>, name: String) -> i32 {
    let mut status = 0;
    let mut unit = String::new();
    let mut line = Vec::new();
    // The line the next line read is, and the line the unit started on.
    let mut next_line = 1;
    let mut unit_line = 1;
    let interactive = SHELL_ENV.with(|jobs| jobs.borrow().interactive());
    let prompts = interactive && POSIX_FIRST.get() && input.prompts();
    // What a shell command that needs more lines waits for (see shell::posix::parse::Ending).
    let mut waiting: Option<shell::posix::parse::Wait> = None;
    // A shell command read a line at a time (see shell::posix::parse::LineByLine).
    let mut lines = shell::posix::parse::LineByLine::default();
    let mut commands = 1;
    // End-of-file in a row that set -o ignoreeof ignored (see shell::startup::ignore_eof).
    let mut eofs = 0;
    shell::set_script_name(Some(name));
    loop {
        if interactive {
            SHELL_ENV.with(|jobs| shell::traps::run_pending(&mut jobs.borrow_mut()));
        }
        if prompts {
            use shell::startup::PromptKind;
            let kind = if unit.is_empty() {
                PromptKind::Primary
            } else {
                PromptKind::Continuation
            };
            let prompt = SHELL_ENV
                .with(|jobs| shell::startup::prompt(kind, commands, &mut jobs.borrow_mut()));
            let mut err = std::io::stderr();
            let _ = err.write_all(prompt.as_bytes());
            let _ = err.flush();
        }
        line.clear();
        // Read bytes, not a String: a line that is not UTF-8 (a Latin-1 comment, say) must not
        // end the script.
        match input.read_until(b'\n', &mut line) {
            // slosh -i with ignoreeof: end-of-file between units is ignored (10 times).
            Ok(0)
                if interactive
                    && input.prompts()
                    && unit.trim().is_empty()
                    && SHELL_ENV
                        .with(|jobs| shell::startup::ignore_eof(&jobs.borrow(), &mut eofs)) => {}
            Ok(0) => break,
            Ok(_) => eofs = 0,
            Err(err) if err.kind() == ErrorKind::Interrupted => continue,
            // Its input was closed (`exec <&-` in a script read from stdin): the end of it, as
            // bash.
            Err(err) if shell::input::input_closed(&err) => break,
            Err(err) => {
                eprintln!(
                    "{}: error reading input: {}",
                    shell::msg_prefix(),
                    shell::error_reason(&err)
                );
                status = 2;
                break;
            }
        }
        // A trap that ran while this line was awaited (see StdinScript) had an error that ends
        // a script: the line doesn't run.
        let trap_error = TRAP_ABORTED
            .take()
            .then(|| SHELL_ENV.with(|jobs| jobs.borrow().last_status()));
        if let Some(trap_status) = trap_error
            && !interactive
        {
            status = trap_status;
            break;
        }
        if unit.is_empty() {
            unit_line = next_line;
        }
        next_line += 1;
        // A NUL byte is dropped, as sh does.
        let text = shell::posix::exec::without_nuls(String::from_utf8_lossy(&line).into_owned());
        unit.push_str(&text);
        // A line that can't end what the command waits for (a here-document's delimiter, a
        // quote, a line continuation): still incomplete, so don't check the whole unit again.
        if let Some(wait) = &mut waiting {
            if !wait.line_may_end(&text) {
                continue;
            }
            waiting = None;
        }
        let (complete, wait) = unit_complete_by_line(&unit, mode, &mut lines);
        if !complete {
            waiting = wait.filter(|_| shell_unit(&unit, mode));
            // With the rest of the text there, take the rest of the command at once.
            let Some(extra) = input
                .rest()
                .and_then(|rest| rest_of_command(&unit, rest, mode, unit_line))
            else {
                continue;
            };
            let rest = input.rest().unwrap_or_default();
            let more = shell::posix::exec::without_nuls(
                String::from_utf8_lossy(&rest[..extra]).into_owned(),
            );
            next_line += more.matches('\n').count();
            unit.push_str(&more);
            input.consume(extra);
            waiting = None;
        }
        input.sync();
        SHELL_ENV.with(|jobs| {
            jobs.borrow_mut().reap_procs();
        });
        if !unit.trim().is_empty() {
            let syntax_error;
            shell::set_lineno(unit_line);
            if SHELL_ENV.with(|jobs| jobs.borrow().option(shell::options::Opt::Verbose)) {
                shell::posix::exec::verbose(&unit);
            }
            let last = input.at_end();
            let mut text = unit.trim_end_matches(['\n', '\r']).to_string();
            if text.ends_with('\\') {
                // A line continuation (`}\` and an empty line): keep a newline (not a CR).
                text.push('\n');
            }
            (status, syntax_error) = run_unit(&text, status, mode, last);
            commands += 1;
            // As in sh, a syntax error or an error such as ${x?} ends a script (not an
            // interactive shell).
            if syntax_error && !interactive {
                unit.clear();
                break;
            }
        }
        unit.clear();
        lines.reset();
    }
    // Run what is left at the end: it is incomplete (the parser reports the line where it
    // ends), or complete only with aliases the completeness check doesn't know.
    if !unit.trim().is_empty() {
        shell::set_lineno(unit_line);
        // With its last newline: an unexpected end is after it, on the next line (as bash).
        let mut text = unit.trim_end_matches(['\n', '\r']).to_string();
        if unit.ends_with('\n') {
            text.push('\n');
        }
        status = run_unit(&text, status, mode, true).0;
    }
    SHELL_ENV.with(|jobs| {
        jobs.borrow_mut().reap_procs();
    });
    status
}

/// unit_complete, for a unit read a line at a time: a shell command is checked with lines
/// (shell::posix::parse::LineByLine), so a long one isn't parsed again in full for each line.
/// If it isn't complete, also what the shell text waits for (see shell::posix::parse::Ending).
fn unit_complete_by_line(
    unit: &str,
    mode: Option<ScriptMode>,
    lines: &mut shell::posix::parse::LineByLine,
) -> (bool, Option<shell::posix::parse::Wait>) {
    let either = mode.is_none() && !shell_unit(unit, mode);
    if either {
        // A `(` line, Lisp or shell (see mode::input_complete): balanced Lisp ends it, else
        // the shell text as below, so a long shell command isn't parsed again for every line.
        if mode::lisp_balanced(unit.trim()) {
            lines.reset();
            return (true, None);
        }
    } else if !shell_unit(unit, mode) {
        return (unit_complete(unit, mode), None);
    }
    // (The text shell_completeness checks; for a shell unit, unit_complete is that it is not
    // Incomplete.)
    let text = unit.trim_start();
    let more = SHELL_ENV.with(|jobs| match jobs.try_borrow() {
        Ok(jobs) => lines.still_incomplete(text, &|name| jobs.get_alias(name)),
        Err(_) => lines.still_incomplete(text, &|_| None),
    });
    if let Some(ending) = more {
        return (false, ending.wait());
    }
    let (completeness, ending) = mode::shell_completeness_ending(text);
    lines.parsed(text, &ending);
    let incomplete = completeness == shell::posix::Completeness::Incomplete;
    // (Shell text that needs more isn't a whole `((...))` either.)
    let complete = !incomplete && (!either || unit_complete(unit, mode));
    (complete, ending.wait())
}

/// Is a unit of script text complete (see run_units)?
fn unit_complete(unit: &str, mode: Option<ScriptMode>) -> bool {
    match mode {
        None => mode::input_complete(unit),
        Some(ScriptMode::Lisp) => unit.trim().is_empty() || mode::lisp_balanced(unit.trim()),
        // Trailing blanks matter ("ls \ " is complete), so check the text as written.
        Some(ScriptMode::Posix) => {
            mode::shell_completeness(unit.trim_start()) != shell::posix::Completeness::Incomplete
        }
    }
}

/// Run a unit of script text (see run_units): returns the status, and true if it was a shell
/// command with a syntax error.  last: it is the last thing the shell does (see
/// ScriptSource::at_end).
fn run_unit(unit: &str, status: i32, mode: Option<ScriptMode>, last: bool) -> (i32, bool) {
    match mode {
        None => exec_expr_or_run_command(unit, status, last),
        Some(ScriptMode::Posix) => run_command(unit, last),
        Some(ScriptMode::Lisp) => {
            LISP_RAN.set(true);
            if ENV.with(|env| exec_expression(unit.to_string(), &mut env.borrow_mut())) {
                (status, false)
            } else {
                (1, false)
            }
        }
    }
}

fn read_expression_to_list(res: String, env: &mut SloshVm) -> Result<Vec<Value>, ReadError> {
    let reader = Reader::from_string(res, env, "", 1, 0);
    reader.collect()
}

/// After a Lisp error: the debugger (it reads commands from the terminal) only at the
/// interactive prompt.  -c text, stdin and scripts go on (or stop) without it.
fn debug_if_interactive(env: &mut SloshVm) {
    let interactive = SHELL_ENV.with(|jobs| jobs.borrow().interactive());
    if interactive && Sys::is_tty(STDIN_FILENO) {
        debug(env);
    }
}

/// Read, compile and run Lisp text, printing each non-nil result.  Errors are printed to
/// stderr; returns false if there was one.  A form that fails to compile stops the rest, one
/// that fails while running does not.
fn exec_expression(res: String, env: &mut SloshVm) -> bool {
    env.with_scope(|env| exec_expression_inner(res, env))
}

fn exec_expression_inner(res: String, env: &mut SloshVm) -> bool {
    let exps = read_expression_to_list(res, env);
    match exps {
        Ok(exps) => {
            // The not-yet-run forms live only in this Rust-local Vec; they
            // are not GC roots, so a collect during an early form's run swept
            // them and the next form's handle died ("Handle N is not a
            // vector!" when pass1 reads it).  Sticky them all for the
            // duration, balanced on every exit path.
            for exp in &exps {
                env.heap_sticky(*exp);
            }
            let mut ok = true;
            // A scope for each form.  The forms themselves are held by the one around it.
            let scope = env.begin_scope();
            for exp in &exps {
                env.end_scope(scope);
                let exp = *exp;
                let line_num = env.line_num();
                let mut state = CompileState::new_state(PROMPT_FN, line_num, None);
                // The compiled constants live only in this Rust-local state
                // until exec_unrooted_chunk below sticks them for the run,
                // and compilation allocates (macro expansions, comp-time
                // inner execs): the sites that run user code during a compile
                // guard the chunk's constants with a sticky Guard (the
                // compiler's gc_guard) rather than pausing GC across the
                // whole compile.
                let p1 = pass1(env, &mut state, exp);
                if let Err(e) = p1 {
                    eprintln!("Compile error (pass1), line {}: {}", env.line_num(), e);
                    ok = false;
                    break;
                }
                let comp = compile(env, &mut state, exp, 0);
                if let Err(e) = comp {
                    if e.key == "compile" || e.key == "read" {
                        eprintln!("Compile error, line {}: {}", env.line_num(), e);
                        ok = false;
                        break;
                    } else {
                        eprintln!("Comp Time ERROR: {}", e.display(env));
                        if let Some(err_frame) = env.err_frame() {
                            let line = err_frame.current_line().unwrap_or(0);
                            eprintln!(
                                "{} line: {} ip: {:#010x}",
                                err_frame.chunk.file_name,
                                line,
                                err_frame.current_offset()
                            );
                        }
                        debug_if_interactive(env);
                        ok = false;
                        break;
                    }
                }
                if let Err(e) = state.chunk.encode0(RET, env.own_line()) {
                    eprintln!(
                        "Compile error (failed to add return...), line {}: {}",
                        env.line_num(),
                        e
                    );
                    ok = false;
                    break;
                }
                let chunk = Arc::new(state.chunk.clone());
                // Run through exec_unrooted_chunk: the chunk's constants (the
                // lambdas defined by this form) are only reachable from the
                // Rust-local chunk until the run sticks them, and a top-level
                // loop that allocates is enough to collect mid-run and sweep
                // one the later forms still need ("Handle N is not a
                // lambda!").
                match sl_compiler::load_eval::exec_unrooted_chunk(env, chunk.clone()) {
                    Ok(res) => {
                        // (Not println!: it panics on a closed pipe.)
                        if !res.is_nil()
                            && let Err(err) =
                                writeln!(std::io::stdout(), "{}", display_value(env, res))
                        {
                            eprintln!("ERROR: writing the result: {}", shell::error_reason(&err));
                            ok = false;
                            break;
                        }
                    }
                    Err(err) => {
                        eprintln!("ERROR: {}", err.display(env));
                        if let Some(err_frame) = env.err_frame() {
                            let line = err_frame.current_line().unwrap_or(0);
                            eprintln!(
                                "{} line: {} ip: {:#010x}",
                                err_frame.chunk.file_name,
                                line,
                                err_frame.current_offset()
                            );
                        }
                        debug_if_interactive(env);
                        ok = false;
                    }
                }
            }
            for exp in &exps {
                env.heap_unsticky(*exp);
            }
            ok
        }
        Err(err) => {
            eprintln!("Reader error: {err}");
            false
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    use crate::{ENV, set_initial_load_path};
    use compiler_test_utils::exec;
    use slvm::{Value, from_i56};
    use std::fs::{File, create_dir_all};
    use std::io::Write;
    use std::ops::DerefMut;
    use temp_env;
    use tempfile::TempDir;

    #[test]
    fn test_load_path_no_home() {
        // create home dir
        let tmp_dir = TempDir::with_prefix("test_load_path").unwrap();
        let home_dir = tmp_dir.path().to_str();
        let home_path = home_dir.unwrap().to_string();

        let tmp_0 = tmp_dir.path().join("tmp_0");
        let tmp_1 = tmp_dir.path().join("tmp_1");
        {
            // create a dir with an add fcn that adds 1 in  add.slosh
            create_dir_all(tmp_0.clone()).unwrap();
            let file_0 = tmp_0.as_path().join("add.slosh");
            let mut file_0 = File::create(file_0).unwrap();
            writeln!(file_0, "(def add (fn (x) (+ 1 x)))").unwrap();
            File::flush(&mut file_0).unwrap();

            // create a dir with an add fcn that adds 2 in add.slosh
            create_dir_all(tmp_1.clone()).unwrap();
            let file_1 = tmp_1.as_path().join("add.slosh");
            let mut file_1 = File::create(file_1).unwrap();
            writeln!(file_1, "(def add (fn (x) (+ 2 x)))").unwrap();
            File::flush(&mut file_1).unwrap();
        }

        let v = temp_env::with_var("HOME", home_dir, || {
            ENV.with(|env| {
                let mut vm = env.borrow_mut();
                set_builtins_and_shell_builtins(vm.deref_mut());
                set_initial_load_path(
                    vm.deref_mut(),
                    vec![
                        &home_path,
                        tmp_0.to_str().unwrap().as_ref(),
                        tmp_1.to_str().unwrap().as_ref(),
                    ],
                );
                _ = exec(vm.deref_mut(), "(load \"add.slosh\")");
                let v = exec(vm.deref_mut(), "(add 1)");
                match v {
                    Value::Int(i) => from_i56(&i),
                    _ => {
                        panic!("Value should be an integer");
                    }
                }
            })
        });
        assert_eq!(v, 2i64);
    }

    #[test]
    fn test_exec_expression_forms_survive_gc() {
        // For -c/stdin text, the not-yet-run forms
        // lived only in a Rust-local Vec; a collect during an early form's run
        // swept them and the next form's handle died ("Handle N is not a
        // vector!" when pass1 read it).  The churn form forces collects mid-run;
        // the third form must still compile and evaluate.
        let tmp_dir = TempDir::with_prefix("test_exec_gc").unwrap();
        let home_dir = tmp_dir.path().to_str();
        let ok = temp_env::with_var("HOME", home_dir, || {
            let mut vm = new_slosh_vm_with_builtins();
            exec_expression(
                "(def churn (fn (n) (if (> n 0) (do (list 1 (str n) (fn () n)) (churn (- n 1))) nil))) (churn 5000) (+ 1 2)".to_string(),
                &mut vm,
            )
        });
        assert!(ok);
    }

    #[test]
    fn test_exec_expression_chunk_constants_survive_gc() {
        // For -c text, the run used env.execute, which does not stick the
        // chunk's constants: a top-level loop that allocates is enough to
        // collect mid-run and sweep the lambda constant compiled earlier in
        // the same form ("Handle N is not a lambda!" when (f 1) runs).  The
        // run now goes through exec_unrooted_chunk, which sticks the
        // constants for the duration of the run.
        let tmp_dir = TempDir::with_prefix("test_exec_gc2").unwrap();
        let home_dir = tmp_dir.path().to_str();
        let ok = temp_env::with_var("HOME", home_dir, || {
            let mut vm = new_slosh_vm_with_builtins();
            exec_expression(
                "(def w (fn (n) nil)) (do (def i 0) (while (< i 3000) (str i \"-\" i) (set! i (+ i 1))) (def f (fn (x) (+ x 1))) (if (= (f 1) 2) 1 (/ 1 0)))".to_string(),
                &mut vm,
            )
        });
        assert!(ok);
    }

    #[test]
    fn test_calls_do_not_grow_the_heap() {
        // The GC was paused while a call frame was allocated, so code that only makes calls never
        // collected: every frame stayed (90 bytes a call).
        let tmp_dir = TempDir::with_prefix("test_call_frames").unwrap();
        temp_env::with_var("HOME", tmp_dir.path().to_str(), || {
            let mut vm = new_slosh_vm_with_builtins();
            let calls = "(def f (fn (n) n)) (def i 0) (while (< i 100000) (f i) (set! i (+ i 1)))";
            assert!(exec_expression(calls.to_string(), &mut vm));
            let live = vm.live_objects();
            assert!(live < 20_000, "{live} objects after 100,000 calls");
        });
    }

    #[test]
    fn test_call_frame_allocation_keeps_arguments() {
        // Allocating the frame of a call can collect: its arguments (the continuation call/cc makes
        // among them) and the rest list must survive.
        let tmp_dir = TempDir::with_prefix("test_frame_args").unwrap();
        temp_env::with_var("HOME", tmp_dir.path().to_str(), || {
            let mut vm = new_slosh_vm_with_builtins();
            vm.set_gc_stress(true);
            for code in [
                "(if (= (call/cc (fn (k) (k (str \"a\" \"b\")))) \"ab\") 1 (/ 1 0))",
                r#"(def f (fn (a & c) (list a c)))
                   (if (= (str (f (str 1 2) (str 3) (str 4))) "(\"12\" (\"3\" \"4\"))") 1 (/ 1 0))"#,
                r#"(def g (fn (x) (fn (a & c) (list x a c))))
                   (if (= (str ((g (str 0)) (str 1 2) (str 3))) "(\"0\" \"12\" (\"3\"))") 1 (/ 1 0))"#,
            ] {
                assert!(exec_expression(code.to_string(), &mut vm), "{code}");
            }
        });
    }

    #[test]
    fn test_running_lisp_keeps_nothing() {
        // What the exec loop allocates belongs to the registers: keeping it too would hold every
        // object a loop makes.  Nor may a top-level entry point leave anything kept.
        fn kept(vm: &mut SloshVm, _registers: &[Value]) -> VMResult<Value> {
            Ok((vm.kept_values() as i64).into())
        }
        let tmp_dir = TempDir::with_prefix("test_kept").unwrap();
        temp_env::with_var("HOME", tmp_dir.path().to_str(), || {
            let mut vm = new_slosh_vm_with_builtins();
            vm.with_scope(|vm| {
                load_core(vm);
                add_builtin(vm, "kept", kept, "");
            });
            assert_eq!(vm.kept_values(), 0);
            for code in [
                "(list 1 2)",
                "`(1 ,@(list 2 3) 4)",
                "(vec 1 2)",
                "{:a 1}",
                "(make-hash)",
                "(cons 1 2)",
                "(str 1 2)",
                "((fn (& rest) rest) 1 2 3)",
                "(let ([a & b] '(1 2 3)) b)",
                "(let (x 1) (let (f (fn () (set! x (+ x 1)))) (f) x))",
                "(call/cc (fn (k) (k (list 1 2))))",
                "(get-error (/ 1 0))",
                "(get-error (err (mk-err :mine (list 1 2))))",
                "(eval '(list 1 2))",
                "(apply list '(1 2))",
                "(get (vec 1 2) 9)",
                "(get (list 1 2) 9)",
                "(get {:a 1} :b)",
                "(get \"abc\" 9)",
                "(str-split \",\" \"a,b\")",
            ] {
                // One form: each form of the text has a scope of its own.
                let test = format!(
                    "(do (def start (kept)) (def i 0) (while (< i 5) {code} (set! i (+ i 1)))
                         (if (= start (kept)) nil (/ 1 0)))"
                );
                assert!(exec_expression(test, &mut vm), "kept something: {code}");
                assert_eq!(vm.kept_values(), 0, "left something kept: {code}");
            }
            assert!(!exec_expression(
                "(err (mk-err :mine (list 1 2)))".into(),
                &mut vm
            ));
            assert!(!exec_expression("(list 1 (ns))".into(), &mut vm));
            get_prompt(&mut vm);
            assert_eq!(vm.kept_values(), 0);
        });
    }

    #[test]
    fn test_last_result_is_a_root() {
        // At the prompt the last result stays in the bottom register.  It was not marked, so it
        // was swept, and then marked as live once a call (the prompt or the line handler) put its
        // registers above it: "An empty object can not be live!".
        let tmp_dir = TempDir::with_prefix("test_last_result").unwrap();
        temp_env::with_var("HOME", tmp_dir.path().to_str(), || {
            let mut vm = new_slosh_vm_with_builtins();
            exec(
                &mut vm,
                "(def handler (fn () (do (list 1 2) (str \"a\" \"b\"))))",
            );
            assert!(exec_expression("(vec 1 2)".to_string(), &mut vm));
            vm.collect_and_live_objects().unwrap();
            vm.set_gc_stress(true);
            let slot = vm.intern("handler");
            let slot = vm.global_intern_slot(slot).unwrap();
            let Value::Lambda(h) = vm.get_global(slot) else {
                panic!("not a lambda")
            };
            let handler = vm.get_lambda(h);
            assert!(vm.do_call(handler, &[], None).is_ok());
        });
    }

    #[test]
    fn test_load_does_not_leak_the_loaded_script() {
        // Every load used to leave its wrapper sticky for the session: the
        // wrapper keeps every function and quoted list in the file alive, and
        // the leak grows with every load (reloading a file while editing it is
        // normal).  The compile pause covers the window until the enclosing
        // chunk runs, so the wrapper's sticky is not needed; the live count
        // after a forced collection must not grow per load.
        let tmp_dir = TempDir::with_prefix("test_load_leak").unwrap();
        let home_dir = tmp_dir.path().to_str();
        temp_env::with_var("HOME", home_dir, || {
            let mut vm = new_slosh_vm_with_builtins();
            load_core(&mut vm);
            let script = tmp_dir.path().join("leak.slosh");
            std::fs::write(
                &script,
                "(defn l1-a (x) (+ x 1))\n(defn l1-b (x) (* x 2))\n(defn l1-c (x) (- x 3))\n",
            )
            .unwrap();
            let path = script.to_str().unwrap();
            let loads = (0..100)
                .map(|_| format!("(load \"{path}\")"))
                .collect::<Vec<_>>()
                .join("\n");
            let baseline = vm.collect_and_live_objects().unwrap();
            assert!(exec_expression(loads.clone(), &mut vm));
            let after100 = vm.collect_and_live_objects().unwrap();
            assert!(exec_expression(loads, &mut vm));
            let after200 = vm.collect_and_live_objects().unwrap();
            // Measured: 4 objects per load leaked with the wrapper stuck (400
            // per 100 loads); without the leak the count grows once (a few
            // interned strings for the path) and then stays flat.
            assert!(
                after100 <= baseline + 16,
                "the first 100 loads leaked: baseline {baseline}, after100 {after100}"
            );
            assert!(
                after200 <= after100 + 4,
                "the loads leaked per-load: after100 {after100}, after200 {after200}"
            );
        });
    }

    #[test]
    fn test_destructured_fns_do_not_leak() {
        // The reader desugars a vector arg pattern [a b] into (vec a b); mk_state
        // resolves that into a fresh literal vector and sticks it (see
        // resolve_destruct_containers).  pass1's fn arm calls mk_state and throws
        // the state away without destructuring, so those literals used to stay
        // sticky for the rest of the session - one per fn with a destructured arg
        // list, more for nested fns.  pass1 now releases them (see
        // release_destructure_patterns); compile_fn sticks and releases its own
        // when it destructures.
        let tmp_dir = TempDir::with_prefix("test_destructured_leak").unwrap();
        let home_dir = tmp_dir.path().to_str();
        temp_env::with_var("HOME", home_dir, || {
            let mut vm = new_slosh_vm_with_builtins();
            load_core(&mut vm);
            // Plain fns: each def keeps one live lambda, the legitimate baseline.
            for i in 0..100 {
                assert!(exec_expression(format!("(defn n{i} (a b) a)"), &mut vm));
            }
            let after_plain = vm.collect_and_live_objects().unwrap();
            // Destructured fns must not leak past that baseline: the resolved
            // literals are released, so this grows by the same ~1 per def.  Before
            // the fix it grew by 2 (the lambda plus a stuck literal).
            for i in 0..100 {
                assert!(exec_expression(format!("(defn d{i} ([a b]) a)"), &mut vm));
            }
            let after_destructured = vm.collect_and_live_objects().unwrap();
            assert!(
                after_destructured <= after_plain + 100 + 16,
                "destructured fns leaked past the plain baseline: after_plain {after_plain}, after_destructured {after_destructured}"
            );
            // Nested fns: the outer and inner lambdas are both live (the inner is
            // held by the outer chunk's constants), so ~2 per def is legitimate;
            // neither pattern may leak.
            for i in 0..100 {
                assert!(exec_expression(
                    format!("(defn e{i} ([a b]) (fn ([x y]) (+ x y)))"),
                    &mut vm
                ));
            }
            let after_nested = vm.collect_and_live_objects().unwrap();
            assert!(
                after_nested <= after_destructured + 200 + 16,
                "nested destructured fns leaked: after_destructured {after_destructured}, after_nested {after_nested}"
            );
            // Eval'd fns are discarded, so nothing legitimate stays live: the count
            // must not grow at all.  This is the sharpest check - before the fix it
            // grew by 2 per eval.
            for _ in 0..100 {
                assert!(exec_expression(
                    "(eval '(fn ([a b]) a))".to_string(),
                    &mut vm
                ));
            }
            let after_eval = vm.collect_and_live_objects().unwrap();
            assert!(
                after_eval <= after_nested + 16,
                "eval'd destructured fns leaked: after_nested {after_nested}, after_eval {after_eval}"
            );
        });
    }

    #[test]
    fn test_with_ns_error_restores_namespace() {
        // with-ns is scoped: it sets the namespace for its body and restores
        // it afterwards.  The namespace is VM state that outlives an aborted
        // chunk, so a compile error in the body must restore it too - the REPL
        // compiles each line separately and carries on after an error, so a
        // leaked namespace would misresolve every symbol that follows.
        let tmp_dir = TempDir::with_prefix("test_with_ns").unwrap();
        let home_dir = tmp_dir.path().to_str();
        temp_env::with_var("HOME", home_dir, || {
            let mut vm = new_slosh_vm_with_builtins();
            load_core(&mut vm);
            let before = vm.env().get_namespace().name().to_string();
            // (ns) with no argument fails to compile inside the with-ns body.
            let _ = exec_expression("(with-ns leaked-ns (ns))".to_string(), &mut vm);
            let after = vm.env().get_namespace().name().to_string();
            assert_eq!(
                before, after,
                "with-ns left the namespace set after a compile error in its body"
            );
        });
    }

    #[test]
    fn test_macro_error_does_not_leave_gc_paused() {
        // The `?` on the macro expansion in compile_list used to skip the
        // unpause_gc, leaving GC paused for the rest of the session (the heap
        // then grows without bound: the next handle measured 21022 after a
        // 20k-step churn, against 765 without the error).
        let tmp_dir = TempDir::with_prefix("test_macro_gc").unwrap();
        let home_dir = tmp_dir.path().to_str();
        temp_env::with_var("HOME", home_dir, || {
            let mut vm = new_slosh_vm_with_builtins();
            load_core(&mut vm);
            // defmacro lives in core.slosh; the body errors at runtime (/ 1 0).
            assert!(exec_expression(
                "(defmacro bad (x) (/ 1 0))".to_string(),
                &mut vm
            ));
            // Expanding `bad` errors; the failure must not leak the pause.
            assert!(!exec_expression("(bad 1)".to_string(), &mut vm));
            assert_eq!(vm.gc_paused(), 0);
        });
    }

    #[test]
    fn test_comp_time_inside_do_keeps_earlier_lambdas() {
        // A comp-time form inside a `do` ran its inner chunk while the
        // enclosing chunk's constants - the lambdas compiled earlier in the
        // same form - were unrooted, because the enclosing chunk cannot run
        // until the form is fully compiled.  A collect inside the churn swept
        // them and (f1 1) then died with "not a lambda!".  The compile pause
        // in exec_expression now covers the inner exec.
        let tmp_dir = TempDir::with_prefix("test_comptime_gc").unwrap();
        let home_dir = tmp_dir.path().to_str();
        temp_env::with_var("HOME", home_dir, || {
            let mut vm = new_slosh_vm_with_builtins();
            // exec_expression (the `slosh -c` path) now pauses GC across
            // pass1/compile, so the comp-time form's inner exec runs inside
            // that window; before the fix it compiled with GC active and the
            // churn swept the lambdas.
            assert!(exec_expression(
                "(def churn (fn (n) (if (> n 0) (do (list 1 (str n) (fn () n)) (churn (- n 1))) nil)))"
                    .to_string(),
                &mut vm
            ));
            assert!(exec_expression("(def f1 nil)".to_string(), &mut vm));
            assert!(exec_expression(
                "(do (set! f1 (fn (x) (+ x 1))) (comp-time (churn 5000) nil))".to_string(),
                &mut vm
            ));
            assert!(exec_expression("(churn 5000)".to_string(), &mut vm));
            // Without the fix (f1 1) panics ("not a lambda"); if the lambda
            // survives with a wrong value, (/ 1 0) turns that into a failure.
            assert!(exec_expression(
                "(if (= (f1 1) 2) 1 (/ 1 0))".to_string(),
                &mut vm
            ));
        });
    }

    #[test]
    fn test_apply_special_quoted_args_survive_gc() {
        // apply_callable's Special branch built the quoted form out of
        // unrooted pairs - a collect during the construction (inside
        // quote_list's allocs or alloc_list_ro) could sweep them, leaving
        // eval_exp compiling dead handles.  This could not be reproduced
        // deterministically, so stress the path under churn and check the
        // result each round; a wrong result (/ 1 0) fails the round.
        let tmp_dir = TempDir::with_prefix("test_apply_gc").unwrap();
        let home_dir = tmp_dir.path().to_str();
        temp_env::with_var("HOME", home_dir, || {
            let mut vm = new_slosh_vm_with_builtins();
            assert!(exec_expression(
                "(def churn (fn (n) (if (> n 0) (do (list 1 (str n) (fn () n)) (churn (- n 1))) nil)))"
                    .to_string(),
                &mut vm
            ));
            for _ in 0..20 {
                // churn fills the heap so the apply's allocs land right at a
                // collect boundary.
                assert!(exec_expression(
                    "(do (churn 500) (if (not (= (len (apply do (list (list 1 2)))) 2)) (/ 1 0)) nil)"
                        .to_string(),
                    &mut vm
                ));
                assert!(exec_expression(
                    "(do (churn 500) (if (not (= (car (apply do (list (list 1) (list 2)))) 2)) (/ 1 0)) nil)"
                        .to_string(),
                    &mut vm
                ));
            }
            // The construction windows must be balanced.
            assert_eq!(vm.gc_paused(), 0);
        });
    }
}
